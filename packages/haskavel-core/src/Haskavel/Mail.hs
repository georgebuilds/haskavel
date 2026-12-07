module Haskavel.Mail (
  -- * Validated addresses, headers, and errors
  MailAddress,
  unMailAddress,
  mkMailAddress,
  formatNamedAddress,
  MailError (..),
  validateMailHeader,
  validateMailMessage,
  mkMailMessage,

  -- * Typed render context, Mailable class, and template renderers
  MailRenderContext (..),
  mkMailRenderContext,
  mailUrlRenderer,
  Mailable (..),
  renderMailableChecked,
  renderHtmlMail,
  renderTextMail,
  renderTextUrlMail,

  -- * Local development capture sink and log redaction
  CapturedMailMeta (..),
  redactSensitiveQueryParams,
  fileCaptureMailer,
  mailerFromConfig,
  listCapturedMail,
  readCapturedMailMeta,

  -- * Development-only /_dev/mail preview sub-application
  devMailPreviewApp,
  devMailPreviewMount,

  -- * Strict transactional mail handoff (never inside TxM)
  MailSendJobV1 (..),
  mailQueueName,
  mailJobTypeName,
  mailPayloadVersionV1,
  enqueueMailTx,
  enqueueMailOnQueueTx,
  enqueueMailableTx,
  decodeMailSendJob,
  relayQueuedMailOnce,
  sendMailAfterCommit,
  runTxWithPostCommitMail,
  sendMailM,
  sendMailableM,

  -- * Re-exported core capability records
  MailMessage (..),
  Mailer (..),
  logCaptureMailer,
) where

import Control.Exception (
  Exception,
  IOException,
  SomeAsyncException,
  SomeException,
  fromException,
  onException,
  throwIO,
  try,
 )
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT (..), asks, runReaderT)
import Crypto.Hash (SHA256 (..), hashWith)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace, ord, toLower)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TB
import Data.Time (NominalDiffTime, UTCTime, defaultTimeLocale, formatTime)
import Data.Word (Word64)
import Database.Persist.Sql (PersistValue (..), Single (..), SqlBackend, rawExecute, rawSql)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Config (
  AppEnvMode (..),
  CoreConfig (..),
  MailConfig (..),
  MailDriverMode (..),
  QueueConfig (..),
 )
import Haskavel.Core.App (AppEnv (..), AppM)
import Haskavel.Data (transaction)
import Haskavel.Data.Tx (TxM)
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), TxEnv (..), TxM (..))
import Haskavel.Extension (MountedWai)
import Haskavel.Jobs.Types (JobId (..))
import Haskavel.Routing (mountWai)
import Haskavel.Services (
  Clock (..),
  LogLevel (LogInfo),
  Logger,
  MailMessage (..),
  Mailer (..),
  logCaptureMailer,
  logWithClock,
  redactSensitiveQueryParams,
 )
import Network.HTTP.Types (
  hContentType,
  methodGet,
  methodHead,
  status200,
  status404,
  status405,
 )
import Network.HTTP.Types.URI (renderQueryText)
import Network.Wai qualified as Wai
import System.Directory (
  canonicalizePath,
  createDirectoryIfMissing,
  doesDirectoryExist,
  doesFileExist,
  listDirectory,
  removeFile,
  renameFile,
 )
import System.FilePath (dropTrailingPathSeparator, splitDirectories, (</>))
import Text.Blaze.Html (Html, toHtml)
import Text.Blaze.Html.Renderer.Utf8 qualified as BlazeUtf8
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Hamlet (HtmlUrl)

-- * Validated addresses, headers, and errors

-- | Opaque validated email address guaranteed free of CRLF, NUL, and whitespace.
newtype MailAddress = MailAddress {unMailAddress :: Text}
  deriving stock (Eq, Ord, Show)

unMailAddress :: MailAddress -> Text
unMailAddress (MailAddress addr) = addr

data MailError
  = InvalidMailAddress !Text
  | HeaderInjectionDetected !Text !Text
  | EmptyRecipientList
  | BlankMailSubject
  | EmptyMailBody !Text
  | MailCaptureIoError !Text
  | MailEnvelopeDecodeError !Text
  | MailExternalDriverNotWired !Text
  deriving stock (Eq, Show)

instance Exception MailError

hasControlChar :: Text -> Bool
hasControlChar = T.any (\c -> let code = ord c in code < 0x20 || code == 0x7f)

validateMailHeader :: Text -> Text -> Either MailError Text
validateMailHeader fieldName raw
  | T.any (\c -> c == '\r' || c == '\n') raw =
      Left (HeaderInjectionDetected fieldName "CR/LF newline detected in header value")
  | T.any (== '\0') raw =
      Left (HeaderInjectionDetected fieldName "NUL byte detected in header value")
  | hasControlChar raw =
      Left (HeaderInjectionDetected fieldName "ASCII control character detected in header value")
  | otherwise = Right raw

mkMailAddress :: Text -> Either MailError MailAddress
mkMailAddress raw = do
  _ <- validateMailHeader "address" raw
  let trimmed = T.strip raw
  if T.null trimmed
    then Left (InvalidMailAddress "Email address must not be blank")
    else
      if T.length trimmed > 254
        then Left (InvalidMailAddress "Email address exceeds 254 characters")
        else
          if T.any isSpace trimmed
            then Left (InvalidMailAddress ("Email address must not contain whitespace: " <> trimmed))
            else
              if T.any (\c -> c == '<' || c == '>') trimmed
                then Left (InvalidMailAddress ("Email address must not contain angle brackets: " <> trimmed))
                else case T.splitOn "@" trimmed of
                  [localPart, domainPart]
                    | not (T.null localPart)
                    , T.length localPart <= 64
                    , not (T.null domainPart)
                    , "." `T.isInfixOf` domainPart
                    , all (not . T.null) (T.splitOn "." domainPart) ->
                        Right (MailAddress trimmed)
                  _ -> Left (InvalidMailAddress ("Invalid email address format: " <> trimmed))

formatNamedAddress :: Text -> MailAddress -> Either MailError Text
formatNamedAddress displayName addr = do
  _ <- validateMailHeader "FromName" displayName
  let trimmed = T.strip displayName
  if T.null trimmed
    then Right (unMailAddress addr)
    else
      let escaped = T.replace "\"" "\\\"" (T.replace "\\" "\\\\" trimmed)
       in Right ("\"" <> escaped <> "\" <" <> unMailAddress addr <> ">")

validateFromHeader :: Text -> Either MailError Text
validateFromHeader rawFrom = do
  _ <- validateMailHeader "From" rawFrom
  let trimmed = T.strip rawFrom
  if T.null trimmed
    then Left (InvalidMailAddress "From header must not be blank")
    else
      if T.isSuffixOf ">" trimmed && "<" `T.isInfixOf` trimmed
        then
          let (beforeWithLt, afterLt) = T.breakOnEnd "<" trimmed
              displayPart = T.strip (T.dropEnd 1 beforeWithLt)
              addrPart = T.dropEnd 1 afterLt
           in if T.any (\c -> c == '<' || c == '>') displayPart
                then Left (InvalidMailAddress ("Malformed named From header: " <> trimmed))
                else do
                  _ <- mkMailAddress addrPart
                  Right trimmed
        else do
          _ <- mkMailAddress trimmed
          Right trimmed

validateMailMessage :: MailMessage -> Either MailError MailMessage
validateMailMessage msg = do
  when (null msg.mailTo) (Left EmptyRecipientList)
  normalizedTo <-
    traverse
      (\recipient -> validateMailHeader "To" recipient *> fmap unMailAddress (mkMailAddress recipient))
      msg.mailTo
  normalizedFrom <- traverse validateFromHeader msg.mailFrom
  _ <- validateMailHeader "Subject" msg.mailSubject
  when (T.null (T.strip msg.mailSubject)) (Left BlankMailSubject)
  forM_ msg.mailIdempotencyKey $ \key -> do
    _ <- validateMailHeader "Idempotency-Key" key
    pure ()
  when (LBS.null msg.mailHtmlBody) (Left (EmptyMailBody "html"))
  when (T.null (T.strip msg.mailTextBody)) (Left (EmptyMailBody "text"))
  Right
    MailMessage
      { mailTo = normalizedTo
      , mailFrom = normalizedFrom
      , mailSubject = msg.mailSubject
      , mailHtmlBody = msg.mailHtmlBody
      , mailTextBody = msg.mailTextBody
      , mailIdempotencyKey = msg.mailIdempotencyKey
      }

mkMailMessage ::
  [MailAddress] ->
  Maybe Text ->
  Text ->
  LazyByteString ->
  Text ->
  Maybe Text ->
  Either MailError MailMessage
mkMailMessage recipients mFrom subject htmlBody textBody mIdemKey =
  validateMailMessage
    MailMessage
      { mailTo = map unMailAddress recipients
      , mailFrom = mFrom
      , mailSubject = subject
      , mailHtmlBody = htmlBody
      , mailTextBody = textBody
      , mailIdempotencyKey = mIdemKey
      }

-- * Typed render context, Mailable class, and template renderers

{- | Pure application context passed to every Mailable renderer so templates
never hard-code localhost, raw origins, or From addresses.
-}
data MailRenderContext = MailRenderContext
  { appName :: !Text
  , appBaseUrl :: !Text
  , defaultFromAddress :: !MailAddress
  , defaultFromName :: !Text
  , buildAbsoluteUrl :: !(Text -> [(Text, Text)] -> Text)
  }

mkMailRenderContext :: CoreConfig -> Either MailError MailRenderContext
mkMailRenderContext cfg = do
  fromAddr <- mkMailAddress cfg.mail.mailFromAddress
  fromName <- validateMailHeader "FromName" cfg.mail.mailFromName
  let origin = T.dropWhileEnd (== '/') cfg.appBaseUrl
      buildUrl relPath queryParams =
        let normalizedPath =
              if "/" `T.isPrefixOf` relPath
                then relPath
                else "/" <> relPath
            base = origin <> normalizedPath
         in case queryParams of
              [] -> base
              pairs ->
                let hasQuery = "?" `T.isInfixOf` normalizedPath
                    rendered =
                      TE.decodeUtf8Lenient
                        ( LBS.toStrict
                            ( Builder.toLazyByteString
                                (renderQueryText (not hasQuery) [(k, Just v) | (k, v) <- pairs])
                            )
                        )
                 in if hasQuery then base <> "&" <> rendered else base <> rendered
  Right
    MailRenderContext
      { appName = cfg.appName
      , appBaseUrl = origin
      , defaultFromAddress = fromAddr
      , defaultFromName = fromName
      , buildAbsoluteUrl = buildUrl
      }

class Mailable a where
  renderMailable :: MailRenderContext -> a -> MailMessage

renderMailableChecked :: Mailable a => MailRenderContext -> a -> Either MailError MailMessage
renderMailableChecked ctx value = validateMailMessage (renderMailable ctx value)

{- | Renders a Hamlet HtmlUrl template into UTF-8 LazyByteString using a plain
route renderer function over typed application routes.
-}
renderHtmlMail :: HtmlUrl url -> (url -> [(Text, Text)] -> Text) -> LazyByteString
renderHtmlMail tpl renderFn = BlazeUtf8.renderHtml (tpl renderFn)

{- | Normalizes a plain-text companion body by converting CRLF/CR to LF,
trimming trailing horizontal whitespace on each line, and stripping leading
or trailing blank lines while preserving internal paragraph breaks.
-}
renderTextMail :: Text -> Text
renderTextMail raw =
  let unified = T.replace "\r" "\n" (T.replace "\r\n" "\n" raw)
      cleanedLines = map (T.dropWhileEnd (\c -> c == ' ' || c == '\t')) (T.splitOn "\n" unified)
      dropLeadingBlank = dropWhile T.null
      trimmed = reverse (dropLeadingBlank (reverse (dropLeadingBlank cleanedLines)))
   in T.intercalate "\n" trimmed

{- | Evaluates a Shakespeare textFile / stextUrl template against the same typed
URL renderer used by renderHtmlMail.
-}
renderTextUrlMail ::
  ((url -> [(Text, Text)] -> Text) -> TB.Builder) ->
  (url -> [(Text, Text)] -> Text) ->
  Text
renderTextUrlMail tpl renderFn =
  renderTextMail (TL.toStrict (TB.toLazyText (tpl renderFn)))

{- | Lifts a typed route path function (backed by Servant links) into
Shakespeare's (url -> [(Text, Text)] -> Text) renderer.
-}
mailUrlRenderer :: MailRenderContext -> (url -> Text) -> (url -> [(Text, Text)] -> Text)
mailUrlRenderer ctx toPath route queryParams = ctx.buildAbsoluteUrl (toPath route) queryParams

-- * Local development capture sink and log redaction

data CapturedMailMeta = CapturedMailMeta
  { captureId :: !Text
  , capturedAt :: !UTCTime
  , captureTo :: ![Text]
  , captureFrom :: !(Maybe Text)
  , captureSubject :: !Text
  , captureIdempotencyKey :: !(Maybe Text)
  , captureHtmlBytes :: !Int64
  , captureTextBytes :: !Int64
  , captureHtmlFile :: !FilePath
  , captureTextFile :: !FilePath
  }
  deriving stock (Eq, Show)

instance ToJSON CapturedMailMeta where
  toJSON m =
    object
      [ "captureId" .= m.captureId
      , "capturedAt" .= m.capturedAt
      , "from" .= m.captureFrom
      , "htmlBytes" .= m.captureHtmlBytes
      , "htmlFile" .= m.captureHtmlFile
      , "idempotencyKey" .= m.captureIdempotencyKey
      , "subject" .= m.captureSubject
      , "textBytes" .= m.captureTextBytes
      , "textFile" .= m.captureTextFile
      , "to" .= m.captureTo
      ]

instance FromJSON CapturedMailMeta where
  parseJSON = withObject "CapturedMailMeta" $ \o ->
    CapturedMailMeta
      <$> o .: "captureId"
      <*> o .: "capturedAt"
      <*> o .: "to"
      <*> o .:? "from"
      <*> o .: "subject"
      <*> o .:? "idempotencyKey"
      <*> o .: "htmlBytes"
      <*> o .: "textBytes"
      <*> o .: "htmlFile"
      <*> o .: "textFile"

isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum c = isAsciiLower c || isAsciiUpper c || isDigit c

isValidCaptureId :: Text -> Bool
isValidCaptureId cid =
  not (T.null cid)
    && T.length cid <= 128
    && T.all (\c -> isAsciiAlphaNum c || c == '-' || c == '_') cid

padZero6 :: Word64 -> Text
padZero6 n =
  let s = T.pack (show n)
      padLen = max 0 (6 - T.length s)
   in T.replicate padLen "0" <> s

buildCaptureId :: UTCTime -> Word64 -> MailMessage -> Int64 -> Int64 -> Text
buildCaptureId now seqNum msg htmlLen textLen =
  let tsPart = T.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
      seqPart = padZero6 seqNum
      hashInput =
        TE.encodeUtf8 $
          T.intercalate
            "|"
            [ T.intercalate "," msg.mailTo
            , msg.mailSubject
            , maybe "" id msg.mailIdempotencyKey
            , T.pack (show htmlLen)
            , T.pack (show textLen)
            ]
      digestHex =
        T.map toLower (TE.decodeUtf8Lenient (convertToBase Base16 (hashWith SHA256 hashInput)))
      hash8 = T.take 8 digestHex
   in tsPart <> "-" <> seqPart <> "-" <> hash8

atomicWriteLazy :: FilePath -> FilePath -> LazyByteString -> IO ()
atomicWriteLazy tmpPath finalPath content = do
  let cleanup = do
        _ <- try @IOException (removeFile tmpPath)
        pure ()
  (LBS.writeFile tmpPath content >> renameFile tmpPath finalPath) `onException` cleanup

fileCaptureMailer :: Clock -> Logger -> FilePath -> IO Mailer
fileCaptureMailer clock logger captureDir = do
  seqRef <- newIORef (0 :: Word64)
  pure
    Mailer
      { sendMail = \msg -> do
          validMsg <- either throwIO pure (validateMailMessage msg)
          now <- clock.nowUtc
          seqNum <- atomicModifyIORef' seqRef (\n -> let !n' = n + 1 in (n', n'))
          let htmlBytes = validMsg.mailHtmlBody
              textBytes = TE.encodeUtf8 validMsg.mailTextBody
              htmlLen = LBS.length htmlBytes
              textLen = fromIntegral (BS.length textBytes)
              cid = buildCaptureId now seqNum validMsg htmlLen textLen
              cidStr = T.unpack cid
              htmlFileName = cidStr <> ".html"
              textFileName = cidStr <> ".txt"
              jsonFileName = cidStr <> ".json"
              meta =
                CapturedMailMeta
                  { captureId = cid
                  , capturedAt = now
                  , captureTo = validMsg.mailTo
                  , captureFrom = validMsg.mailFrom
                  , captureSubject = validMsg.mailSubject
                  , captureIdempotencyKey = validMsg.mailIdempotencyKey
                  , captureHtmlBytes = htmlLen
                  , captureTextBytes = textLen
                  , captureHtmlFile = htmlFileName
                  , captureTextFile = textFileName
                  }
          ioRes <- try @IOException $ do
            createDirectoryIfMissing True captureDir
            atomicWriteLazy
              (captureDir </> ("." <> cidStr <> ".html.tmp"))
              (captureDir </> htmlFileName)
              htmlBytes
            atomicWriteLazy
              (captureDir </> ("." <> cidStr <> ".txt.tmp"))
              (captureDir </> textFileName)
              (LBS.fromStrict textBytes)
            atomicWriteLazy
              (captureDir </> ("." <> cidStr <> ".json.tmp"))
              (captureDir </> jsonFileName)
              (Aeson.encode meta)
          case ioRes of
            Left ioErr -> throwIO (MailCaptureIoError (T.pack (show ioErr)))
            Right () ->
              logWithClock
                clock
                logger
                LogInfo
                Nothing
                "mail.captured"
                ( Map.fromList
                    [ ("captureDir", Aeson.toJSON captureDir)
                    , ("captureId", Aeson.toJSON cid)
                    , ("from", Aeson.toJSON validMsg.mailFrom)
                    , ("htmlBytes", Aeson.toJSON htmlLen)
                    , ("idempotencyKey", Aeson.toJSON validMsg.mailIdempotencyKey)
                    , ("subject", Aeson.toJSON (redactSensitiveQueryParams validMsg.mailSubject))
                    , ("textBytes", Aeson.toJSON textLen)
                    , ("to", Aeson.toJSON validMsg.mailTo)
                    ]
                )
      }

mailerFromConfig :: MailConfig -> Clock -> Logger -> IO Mailer
mailerFromConfig mailCfg clock logger =
  case mailCfg.mailDriver of
    MailLog ->
      let base = logCaptureMailer logger
       in pure
            Mailer
              { sendMail = \msg -> do
                  validMsg <- either throwIO pure (validateMailMessage msg)
                  base.sendMail validMsg
              }
    MailCaptureDir dir -> fileCaptureMailer clock logger dir
    MailExternal driverName ->
      throwIO (MailExternalDriverNotWired driverName)

readCapturedMailMeta :: FilePath -> Text -> IO (Either MailError CapturedMailMeta)
readCapturedMailMeta captureDir cid
  | not (isValidCaptureId cid) =
      pure (Left (MailCaptureIoError ("Invalid capture ID: " <> cid)))
  | otherwise = do
      let jsonPath = captureDir </> (T.unpack cid <> ".json")
      readRes <- try @IOException (BS.readFile jsonPath)
      case readRes of
        Left ioErr -> pure (Left (MailCaptureIoError (T.pack (show ioErr))))
        Right bytes ->
          case Aeson.eitherDecodeStrict' bytes of
            Left decErr -> pure (Left (MailEnvelopeDecodeError (T.pack decErr)))
            Right meta -> pure (Right meta)

listCapturedMail :: FilePath -> IO [CapturedMailMeta]
listCapturedMail captureDir = do
  exists <- doesDirectoryExist captureDir
  if not exists
    then pure []
    else do
      entries <- listDirectory captureDir
      let captureIds =
            [ T.pack (take (length name - 5) name)
            | name <- entries
            , not ("." `isPrefixOf` name)
            , ".json" `T.isSuffixOf` T.pack name
            ]
      metas <-
        catMaybes
          <$> traverse
            (\cid -> either (const Nothing) Just <$> readCapturedMailMeta captureDir cid)
            captureIds
      pure (sortOn (\m -> (Down m.capturedAt, Down m.captureId)) metas)

-- * Development-only /_dev/mail preview sub-application

devMailPreviewMount :: AppEnvMode -> FilePath -> Maybe MountedWai
devMailPreviewMount Development captureDir =
  Just (mountWai ["_dev", "mail"] "dev-mail-preview" (devMailPreviewApp Development captureDir))
devMailPreviewMount _ _ = Nothing

hasUnsafeRawPath :: ByteString -> Bool
hasUnsafeRawPath raw =
  let lower = T.toLower (TE.decodeUtf8Lenient raw)
   in any
        (`T.isInfixOf` lower)
        ["..", "%2e", "%2f", "%5c", "\\", "%00", "\0"]

resolveCaptureFileSafe :: FilePath -> Text -> String -> IO (Maybe FilePath)
resolveCaptureFileSafe captureDir cid ext
  | not (isValidCaptureId cid) = pure Nothing
  | otherwise = do
      dirExists <- doesDirectoryExist captureDir
      if not dirExists
        then pure Nothing
        else do
          let candidate = captureDir </> (T.unpack cid <> ext)
          fileExists <- doesFileExist candidate
          if not fileExists
            then pure Nothing
            else do
              canonRoot <- canonicalizePath captureDir
              canonTarget <- canonicalizePath candidate
              let rootParts = splitDirectories (dropTrailingPathSeparator canonRoot)
                  targetParts = splitDirectories (dropTrailingPathSeparator canonTarget)
              if rootParts `isPrefixOf` targetParts && length targetParts > length rootParts
                then pure (Just canonTarget)
                else pure Nothing

devMailPreviewApp :: AppEnvMode -> FilePath -> Wai.Application
devMailPreviewApp mode captureDir req respond
  | mode /= Development =
      respond (Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found")
  | Wai.requestMethod req `notElem` [methodGet, methodHead] =
      respond
        (Wai.responseLBS status405 [(hContentType, "text/plain; charset=utf-8")] "Method Not Allowed")
  | hasUnsafeRawPath (Wai.rawPathInfo req) =
      respond (Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found")
  | otherwise =
      let isHead = Wai.requestMethod req == methodHead
          reply st hdrs body =
            respond (Wai.responseLBS st hdrs (if isHead then LBS.empty else body))
          notFound = reply status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found"
       in case Wai.pathInfo req of
            [] -> do
              metas <- listCapturedMail captureDir
              reply
                status200
                [ (hContentType, "text/html; charset=utf-8")
                , ("X-Content-Type-Options", "nosniff")
                ]
                (BlazeUtf8.renderHtml (renderDevMailIndexHtml metas))
            [cid] -> do
              mMeta <- either (const Nothing) Just <$> readCapturedMailMeta captureDir cid
              mTxtPath <- resolveCaptureFileSafe captureDir cid ".txt"
              case (mMeta, mTxtPath) of
                (Just meta, Just txtPath) -> do
                  txtBytes <- BS.readFile txtPath
                  let txtBody = TE.decodeUtf8Lenient txtBytes
                  reply
                    status200
                    [ (hContentType, "text/html; charset=utf-8")
                    , ("X-Content-Type-Options", "nosniff")
                    ]
                    (BlazeUtf8.renderHtml (renderDevMailDetailHtml meta txtBody))
                _ -> notFound
            [cid, "html"] -> do
              mHtmlPath <- resolveCaptureFileSafe captureDir cid ".html"
              case mHtmlPath of
                Nothing -> notFound
                Just htmlPath -> do
                  htmlBytes <- if isHead then pure LBS.empty else LBS.fromStrict <$> BS.readFile htmlPath
                  reply
                    status200
                    [ (hContentType, "text/html; charset=utf-8")
                    ,
                      ( "Content-Security-Policy"
                      , "sandbox; default-src 'none'; style-src 'unsafe-inline'; img-src data: https:;"
                      )
                    , ("X-Content-Type-Options", "nosniff")
                    , ("X-Frame-Options", "SAMEORIGIN")
                    ]
                    htmlBytes
            [cid, "text"] -> do
              mTxtPath <- resolveCaptureFileSafe captureDir cid ".txt"
              case mTxtPath of
                Nothing -> notFound
                Just txtPath -> do
                  txtBytes <- if isHead then pure LBS.empty else LBS.fromStrict <$> BS.readFile txtPath
                  reply
                    status200
                    [ (hContentType, "text/plain; charset=utf-8")
                    , ("X-Content-Type-Options", "nosniff")
                    ]
                    txtBytes
            [cid, "json"] -> do
              mJsonPath <- resolveCaptureFileSafe captureDir cid ".json"
              case mJsonPath of
                Nothing -> notFound
                Just jsonPath -> do
                  jsonBytes <- if isHead then pure LBS.empty else LBS.fromStrict <$> BS.readFile jsonPath
                  reply
                    status200
                    [ (hContentType, "application/json; charset=utf-8")
                    , ("X-Content-Type-Options", "nosniff")
                    ]
                    jsonBytes
            _ -> notFound

renderDevMailIndexHtml :: [CapturedMailMeta] -> Html
renderDevMailIndexHtml metas =
  H.docTypeHtml $ do
    H.head $ do
      H.meta H.! A.charset "utf-8"
      H.title "Local Mail Capture - /_dev/mail"
    H.body $ do
      H.h1 "Local Mail Capture (Development Only)"
      if null metas
        then H.p "No emails captured yet."
        else H.table $ do
          H.thead $
            H.tr $ do
              H.th "Captured At"
              H.th "To"
              H.th "Subject"
              H.th "Idempotency Key"
              H.th "Links"
          H.tbody $
            forM_ metas $ \m ->
              let detailUrl = "/_dev/mail/" <> m.captureId
               in H.tr $ do
                    H.td (toHtml (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" m.capturedAt))
                    H.td (toHtml (T.intercalate ", " m.captureTo))
                    H.td $ H.a H.! A.href (H.toValue detailUrl) $ toHtml m.captureSubject
                    H.td (toHtml (maybe "-" id m.captureIdempotencyKey))
                    H.td $ do
                      H.a H.! A.href (H.toValue detailUrl) $ "Preview"
                      " | "
                      H.a H.! A.href (H.toValue (detailUrl <> "/html")) $ "HTML"
                      " | "
                      H.a H.! A.href (H.toValue (detailUrl <> "/text")) $ "Text"
                      " | "
                      H.a H.! A.href (H.toValue (detailUrl <> "/json")) $ "JSON"

renderDevMailDetailHtml :: CapturedMailMeta -> Text -> Html
renderDevMailDetailHtml meta txtBody =
  let baseUrl = "/_dev/mail/" <> meta.captureId
   in H.docTypeHtml $ do
        H.head $ do
          H.meta H.! A.charset "utf-8"
          H.title (toHtml (meta.captureSubject <> " - /_dev/mail"))
        H.body $ do
          H.p $ H.a H.! A.href "/_dev/mail" $ "Back to captured mail"
          H.h1 (toHtml meta.captureSubject)
          H.dl $ do
            H.dt "Capture ID"
            H.dd (toHtml meta.captureId)
            H.dt "To"
            H.dd (toHtml (T.intercalate ", " meta.captureTo))
            H.dt "From"
            H.dd (toHtml (maybe "-" id meta.captureFrom))
            H.dt "Idempotency Key"
            H.dd (toHtml (maybe "-" id meta.captureIdempotencyKey))
          H.p $ do
            H.a H.! A.href (H.toValue (baseUrl <> "/html")) $ "Raw HTML"
            " | "
            H.a H.! A.href (H.toValue (baseUrl <> "/text")) $ "Raw Text"
            " | "
            H.a H.! A.href (H.toValue (baseUrl <> "/json")) $ "Metadata JSON"
          H.h2 "HTML Preview (Sandboxed)"
          H.iframe
            H.! A.src (H.toValue (baseUrl <> "/html"))
            H.! A.sandbox ""
            H.! A.title "HTML email preview"
            H.! A.style "width:100%;min-height:420px;border:1px solid #cbd5e1;"
            $ mempty
          H.h2 "Plain-Text Body"
          H.pre (toHtml txtBody)

-- * Strict transactional mail handoff (never inside TxM)

mailQueueName :: Text
mailQueueName = "mail"

mailJobTypeName :: Text
mailJobTypeName = "mail.send"

mailPayloadVersionV1 :: Int
mailPayloadVersionV1 = 1

data MailSendJobV1 = MailSendJobV1
  { jobType :: !Text
  , payloadVersion :: !Int
  , idempotencyKey :: !(Maybe Text)
  , mailTo :: ![Text]
  , mailFrom :: !(Maybe Text)
  , mailSubject :: !Text
  , mailHtmlBodyUtf8 :: !Text
  , mailTextBody :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON MailSendJobV1 where
  toJSON j =
    object
      [ "idempotencyKey" .= j.idempotencyKey
      , "jobType" .= j.jobType
      , "mailFrom" .= j.mailFrom
      , "mailHtmlBodyUtf8" .= j.mailHtmlBodyUtf8
      , "mailSubject" .= j.mailSubject
      , "mailTextBody" .= j.mailTextBody
      , "mailTo" .= j.mailTo
      , "payloadVersion" .= j.payloadVersion
      ]

instance FromJSON MailSendJobV1 where
  parseJSON = withObject "MailSendJobV1" $ \o ->
    MailSendJobV1
      <$> o .: "jobType"
      <*> o .: "payloadVersion"
      <*> o .:? "idempotencyKey"
      <*> o .: "mailTo"
      <*> o .:? "mailFrom"
      <*> o .: "mailSubject"
      <*> o .: "mailHtmlBodyUtf8"
      <*> o .: "mailTextBody"

decodeMailSendJob :: Aeson.Value -> Either MailError MailMessage
decodeMailSendJob val =
  case Aeson.fromJSON @MailSendJobV1 val of
    Aeson.Error err -> Left (MailEnvelopeDecodeError (T.pack err))
    Aeson.Success env
      | env.jobType /= mailJobTypeName ->
          Left (MailEnvelopeDecodeError ("Unexpected mail jobType: " <> env.jobType))
      | env.payloadVersion /= mailPayloadVersionV1 ->
          Left
            ( MailEnvelopeDecodeError
                ("Unsupported mail payloadVersion: " <> T.pack (show env.payloadVersion))
            )
      | otherwise ->
          validateMailMessage
            MailMessage
              { mailTo = env.mailTo
              , mailFrom = env.mailFrom
              , mailSubject = env.mailSubject
              , mailHtmlBody = LBS.fromStrict (TE.encodeUtf8 env.mailHtmlBodyUtf8)
              , mailTextBody = env.mailTextBody
              , mailIdempotencyKey = env.idempotencyKey
              }

enqueueMailTx :: MailMessage -> TxM (Either MailError JobId)
enqueueMailTx = enqueueMailOnQueueTx mailQueueName

enqueueMailableTx :: Mailable a => MailRenderContext -> a -> TxM (Either MailError JobId)
enqueueMailableTx ctx value = enqueueMailTx (renderMailable ctx value)

enqueueMailOnQueueTx :: Text -> MailMessage -> TxM (Either MailError JobId)
enqueueMailOnQueueTx queueName msg =
  case validateMailMessage msg of
    Left err -> pure (Left err)
    Right validMsg ->
      case TE.decodeUtf8' (LBS.toStrict validMsg.mailHtmlBody) of
        Left utf8Err ->
          pure (Left (MailEnvelopeDecodeError ("Invalid UTF-8 HTML body: " <> T.pack (show utf8Err))))
        Right htmlUtf8 ->
          let envelope =
                MailSendJobV1
                  { jobType = mailJobTypeName
                  , payloadVersion = mailPayloadVersionV1
                  , idempotencyKey = validMsg.mailIdempotencyKey
                  , mailTo = validMsg.mailTo
                  , mailFrom = validMsg.mailFrom
                  , mailSubject = validMsg.mailSubject
                  , mailHtmlBodyUtf8 = htmlUtf8
                  , mailTextBody = validMsg.mailTextBody
                  }
              payloadBytes = LBS.toStrict (Aeson.encode envelope)
              payloadText = TE.decodeUtf8Lenient payloadBytes
           in TxM . ReaderT $ \txEnv ->
                case txEnv.backendHandle of
                  TxPostgres conn -> enqueueMailPostgres conn queueName payloadBytes validMsg.mailIdempotencyKey
                  TxSqlite -> enqueueMailSqlite txEnv queueName payloadText validMsg.mailIdempotencyKey

enqueueMailPostgres ::
  PG.Connection ->
  Text ->
  ByteString ->
  Maybe Text ->
  IO (Either MailError JobId)
enqueueMailPostgres conn queueName payloadBytes mIdemKey = do
  inserted <-
    PG.query
      conn
      "INSERT INTO job_queue (queue_name, job_type, payload_version, payload, idempotency_key) \
      \VALUES (?, 'mail.send', 1, ?::jsonb, ?) \
      \ON CONFLICT (idempotency_key) WHERE idempotency_key IS NOT NULL DO NOTHING \
      \RETURNING id"
      (queueName, payloadBytes, mIdemKey) ::
      IO [Only Int64]
  case inserted of
    [Only jid] -> pure (Right (JobId (T.pack (show jid))))
    _ ->
      case mIdemKey of
        Nothing ->
          pure (Left (MailCaptureIoError "INSERT INTO job_queue returned no id"))
        Just key -> do
          existing <-
            PG.query
              conn
              "SELECT id FROM job_queue WHERE idempotency_key = ? LIMIT 1"
              (Only key) ::
              IO [Only Int64]
          case existing of
            [Only jid] -> pure (Right (JobId (T.pack (show jid))))
            _ ->
              pure
                ( Left
                    ( MailCaptureIoError
                        ("Failed to resolve deduplicated job_queue id for key: " <> key)
                    )
                )

enqueueMailSqlite ::
  TxEnv ->
  Text ->
  Text ->
  Maybe Text ->
  IO (Either MailError JobId)
enqueueMailSqlite txEnv queueName payloadText mIdemKey =
  flip runReaderT txEnv.sqlBackend $ do
    rawExecute
      "INSERT INTO job_queue (queue_name, job_type, payload_version, payload, idempotency_key) \
      \VALUES (?, 'mail.send', 1, ?, ?) \
      \ON CONFLICT (idempotency_key) WHERE idempotency_key IS NOT NULL DO NOTHING"
      [ PersistText queueName
      , PersistText payloadText
      , maybe PersistNull PersistText mIdemKey
      ]
    rows <-
      case mIdemKey of
        Just key ->
          rawSql
            "SELECT id FROM job_queue WHERE idempotency_key = ? LIMIT 1"
            [PersistText key] ::
            ReaderT SqlBackend IO [Single Int64]
        Nothing ->
          rawSql "SELECT last_insert_rowid()" [] :: ReaderT SqlBackend IO [Single Int64]
    case rows of
      [Single jid] -> pure (Right (JobId (T.pack (show jid))))
      _ -> pure (Left (MailCaptureIoError "Failed to resolve job_queue id in SQLite"))

data ClaimedMailRow = ClaimedMailRow
  { claimedId :: !Int64
  , claimedPayloadText :: !Text
  , claimedAttempts :: !Int
  , claimedMaxAttempts :: !Int
  , claimedLockOwner :: !Text
  }

mintMailRelayLockOwner :: IO Text
mintMailRelayLockOwner = do
  raw <- getRandomBytes 8 :: IO ByteString
  pure ("mail-relay-" <> TE.decodeUtf8Lenient (convertToBase Base16 raw))

claimNextMailJobTx :: NominalDiffTime -> TxM (Either () (Maybe ClaimedMailRow))
claimNextMailJobTx leaseSeconds = TxM . ReaderT $ \txEnv -> do
  lockOwner <- mintMailRelayLockOwner
  let leaseSecsDouble :: Double
      leaseSecsDouble = max 1.0 (realToFrac leaseSeconds)
      leaseModifier :: Text
      leaseModifier = "+" <> T.pack (show (ceiling leaseSecsDouble :: Int)) <> " seconds"
  case txEnv.backendHandle of
    TxPostgres conn -> do
      _ <-
        PG.execute_
          conn
          "UPDATE job_queue \
          \SET status = 'failed', \
          \    failed_at = now(), \
          \    locked_at = NULL, \
          \    locked_by = NULL, \
          \    lease_expires_at = NULL, \
          \    last_error = COALESCE(last_error, '{\"error\":\"Mail relay lease expired after reaching max_attempts\"}'::jsonb), \
          \    updated_at = now() \
          \WHERE queue_name = 'mail' \
          \  AND job_type = 'mail.send' \
          \  AND status = 'locked' \
          \  AND lease_expires_at IS NOT NULL \
          \  AND lease_expires_at <= now() \
          \  AND attempts >= max_attempts"
      rows <-
        PG.query
          conn
          "WITH next_job AS ( \
          \  SELECT id FROM job_queue \
          \  WHERE queue_name = 'mail' \
          \    AND job_type = 'mail.send' \
          \    AND ( \
          \      (status IN ('queued', 'retry') AND run_at <= now()) \
          \      OR (status = 'locked' AND lease_expires_at IS NOT NULL AND lease_expires_at <= now() AND attempts < max_attempts) \
          \    ) \
          \  ORDER BY \
          \    CASE WHEN status = 'locked' THEN 0 ELSE 1 END ASC, \
          \    COALESCE(lease_expires_at, run_at) ASC, \
          \    id ASC \
          \  LIMIT 1 \
          \  FOR UPDATE SKIP LOCKED \
          \) \
          \UPDATE job_queue \
          \SET status = 'locked', \
          \    attempts = job_queue.attempts + 1, \
          \    locked_at = now(), \
          \    locked_by = ?, \
          \    lease_expires_at = now() + make_interval(secs => ?), \
          \    updated_at = now() \
          \FROM next_job \
          \WHERE job_queue.id = next_job.id \
          \RETURNING job_queue.id, job_queue.payload::text, job_queue.attempts, job_queue.max_attempts"
          (lockOwner, leaseSecsDouble) ::
          IO [(Int64, Text, Int, Int)]
      case rows of
        [(jid, payloadTxt, att, maxAtt)] ->
          pure (Right (Just (ClaimedMailRow jid payloadTxt att maxAtt lockOwner)))
        _ -> pure (Right Nothing)
    TxSqlite ->
      flip runReaderT txEnv.sqlBackend $ do
        rawExecute
          "UPDATE job_queue \
          \SET status = 'failed', \
          \    failed_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), \
          \    locked_at = NULL, \
          \    locked_by = NULL, \
          \    lease_expires_at = NULL, \
          \    last_error = COALESCE(last_error, '{\"error\":\"Mail relay lease expired after reaching max_attempts\"}'), \
          \    updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
          \WHERE queue_name = 'mail' \
          \  AND job_type = 'mail.send' \
          \  AND status = 'locked' \
          \  AND lease_expires_at IS NOT NULL \
          \  AND lease_expires_at <= strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
          \  AND attempts >= max_attempts"
          []
        rows <-
          rawSql
            "SELECT id, payload, attempts, max_attempts \
            \FROM job_queue \
            \WHERE queue_name = 'mail' \
            \  AND job_type = 'mail.send' \
            \  AND ( \
            \    (status IN ('queued', 'retry') AND run_at <= strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) \
            \    OR (status = 'locked' AND lease_expires_at IS NOT NULL AND lease_expires_at <= strftime('%Y-%m-%dT%H:%M:%fZ', 'now') AND attempts < max_attempts) \
            \  ) \
            \ORDER BY \
            \  CASE WHEN status = 'locked' THEN 0 ELSE 1 END ASC, \
            \  COALESCE(lease_expires_at, run_at) ASC, \
            \  id ASC \
            \LIMIT 1"
            [] ::
            ReaderT SqlBackend IO [(Single Int64, Single Text, Single Int, Single Int)]
        case rows of
          [(Single jid, Single payloadTxt, Single att, Single maxAtt)] -> do
            let nextAtt = att + 1
            rawExecute
              "UPDATE job_queue \
              \SET status = 'locked', \
              \    attempts = ?, \
              \    locked_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), \
              \    locked_by = ?, \
              \    lease_expires_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now', ?), \
              \    updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
              \WHERE id = ?"
              [ PersistInt64 (fromIntegral nextAtt)
              , PersistText lockOwner
              , PersistText leaseModifier
              , PersistInt64 jid
              ]
            pure (Right (Just (ClaimedMailRow jid payloadTxt nextAtt maxAtt lockOwner)))
          _ -> pure (Right Nothing)

markMailJobCompletedTx :: Int64 -> Text -> TxM (Either () ())
markMailJobCompletedTx jid lockOwner = TxM . ReaderT $ \txEnv ->
  case txEnv.backendHandle of
    TxPostgres conn -> do
      _ <-
        PG.execute
          conn
          "UPDATE job_queue \
          \SET status = 'completed', \
          \    completed_at = now(), \
          \    locked_at = NULL, \
          \    locked_by = NULL, \
          \    lease_expires_at = NULL, \
          \    last_error = NULL, \
          \    updated_at = now() \
          \WHERE id = ? AND status = 'locked' AND locked_by = ?"
          (jid, lockOwner)
      pure (Right ())
    TxSqlite ->
      flip runReaderT txEnv.sqlBackend $ do
        rawExecute
          "UPDATE job_queue \
          \SET status = 'completed', \
          \    completed_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), \
          \    locked_at = NULL, \
          \    locked_by = NULL, \
          \    lease_expires_at = NULL, \
          \    last_error = NULL, \
          \    updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
          \WHERE id = ? AND status = 'locked' AND locked_by = ?"
          [PersistInt64 jid, PersistText lockOwner]
        pure (Right ())

computeMailBackoffSeconds :: Int -> NominalDiffTime -> NominalDiffTime -> Double
computeMailBackoffSeconds attempt baseSecs maxSecs =
  let safeBase = max 1.0 (realToFrac baseSecs :: Double)
      safeMax = max safeBase (realToFrac maxSecs :: Double)
      shiftN = max 0 (min 20 (attempt - 1))
      factor = fromIntegral ((2 :: Integer) ^ shiftN)
   in min safeMax (safeBase * factor)

markMailJobFailureTx ::
  Int64 -> Text -> Int -> Int -> NominalDiffTime -> NominalDiffTime -> Text -> TxM (Either () ())
markMailJobFailureTx jid lockOwner attempts maxAttempts baseBackoff maxBackoff errMsg =
  let isTerminal = attempts >= maxAttempts
      nextStatus :: Text
      nextStatus = if isTerminal then "failed" else "retry"
      backoffSecs :: Double
      backoffSecs = computeMailBackoffSeconds attempts baseBackoff maxBackoff
      sqliteBackoffMod :: Text
      sqliteBackoffMod = "+" <> T.pack (show (ceiling backoffSecs :: Int)) <> " seconds"
      errJsonBytes = LBS.toStrict (Aeson.encode (object ["error" .= errMsg]))
      errJsonText = TE.decodeUtf8Lenient errJsonBytes
   in TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            _ <-
              PG.execute
                conn
                "UPDATE job_queue \
                \SET status = ?, \
                \    last_error = ?::jsonb, \
                \    locked_at = NULL, \
                \    locked_by = NULL, \
                \    lease_expires_at = NULL, \
                \    run_at = CASE WHEN ? THEN run_at ELSE now() + make_interval(secs => ?) END, \
                \    failed_at = CASE WHEN ? THEN now() ELSE failed_at END, \
                \    updated_at = now() \
                \WHERE id = ? AND status = 'locked' AND locked_by = ?"
                (nextStatus, errJsonBytes, isTerminal, backoffSecs, isTerminal, jid, lockOwner)
            pure (Right ())
          TxSqlite ->
            flip runReaderT txEnv.sqlBackend $ do
              rawExecute
                "UPDATE job_queue \
                \SET status = ?, \
                \    last_error = ?, \
                \    locked_at = NULL, \
                \    locked_by = NULL, \
                \    lease_expires_at = NULL, \
                \    run_at = CASE WHEN ? THEN run_at ELSE strftime('%Y-%m-%dT%H:%M:%fZ', 'now', ?) END, \
                \    failed_at = CASE WHEN ? THEN strftime('%Y-%m-%dT%H:%M:%fZ', 'now') ELSE failed_at END, \
                \    updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
                \WHERE id = ? AND status = 'locked' AND locked_by = ?"
                [ PersistText nextStatus
                , PersistText errJsonText
                , PersistBool isTerminal
                , PersistText sqliteBackoffMod
                , PersistBool isTerminal
                , PersistInt64 jid
                , PersistText lockOwner
                ]
              pure (Right ())

relayQueuedMailOnce :: AppM (Either MailError (Maybe JobId))
relayQueuedMailOnce = do
  qCfg <- asks ((.queue) . (.config))
  claimedRes <- transaction (claimNextMailJobTx qCfg.queueLeaseSeconds)
  case claimedRes of
    Left () -> pure (Right Nothing)
    Right Nothing -> pure (Right Nothing)
    Right (Just row) -> do
      let decoded =
            case Aeson.eitherDecodeStrict' @Aeson.Value (TE.encodeUtf8 row.claimedPayloadText) of
              Left parseErr -> Left (MailEnvelopeDecodeError (T.pack parseErr))
              Right val -> decodeMailSendJob val
      case decoded of
        Left mailErr -> do
          _ <-
            transaction
              ( markMailJobFailureTx
                  row.claimedId
                  row.claimedLockOwner
                  row.claimedAttempts
                  row.claimedMaxAttempts
                  qCfg.queueBackoffBaseSeconds
                  qCfg.queueBackoffMaxSeconds
                  (T.pack (show mailErr))
              )
          pure (Left mailErr)
        Right msg -> do
          mailer <- asks (.mailer)
          sendRes <- liftIO (try @SomeException (mailer.sendMail msg))
          case sendRes of
            Right () -> do
              _ <- transaction (markMailJobCompletedTx row.claimedId row.claimedLockOwner)
              pure (Right (Just (JobId (T.pack (show row.claimedId)))))
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> liftIO (throwIO ex)
              | otherwise -> do
                  let errTxt = T.pack (show ex)
                      mailErr =
                        case fromException @MailError ex of
                          Just me -> me
                          Nothing -> MailCaptureIoError errTxt
                  _ <-
                    transaction
                      ( markMailJobFailureTx
                          row.claimedId
                          row.claimedLockOwner
                          row.claimedAttempts
                          row.claimedMaxAttempts
                          qCfg.queueBackoffBaseSeconds
                          qCfg.queueBackoffMaxSeconds
                          errTxt
                      )
                  pure (Left mailErr)

sendMailAfterCommit ::
  TxM (Either e (a, [MailMessage])) ->
  AppM (Either e a)
sendMailAfterCommit txAction = do
  res <- transaction txAction
  case res of
    Left err -> pure (Left err)
    Right (val, msgs) -> do
      traverse_ sendMailM msgs
      pure (Right val)

runTxWithPostCommitMail ::
  Mailable m =>
  MailRenderContext ->
  TxM (Either e (a, [m])) ->
  AppM (Either e a)
runTxWithPostCommitMail ctx txAction = do
  res <- transaction txAction
  case res of
    Left err -> pure (Left err)
    Right (val, mailables) -> do
      traverse_ (sendMailableM ctx) mailables
      pure (Right val)

sendMailM :: MailMessage -> AppM ()
sendMailM msg =
  case validateMailMessage msg of
    Left err -> liftIO (throwIO err)
    Right validMsg -> do
      mailer <- asks (.mailer)
      liftIO (mailer.sendMail validMsg)

sendMailableM :: Mailable m => MailRenderContext -> m -> AppM ()
sendMailableM ctx value = sendMailM (renderMailable ctx value)
