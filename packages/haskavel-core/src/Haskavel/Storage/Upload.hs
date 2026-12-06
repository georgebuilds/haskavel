module Haskavel.Storage.Upload (
  UploadPolicy (..),
  defaultAttachmentUploadPolicy,
  UploadError (..),
  UploadedFile (..),
  ParsedMultipartUpload (..),
  uploadErrorToMessage,
  sanitizeOriginalFilename,
  contentDispositionAttachment,
  canonicalExtensionForMime,
  sniffMimeFromHeader,
  validateMimeAndMagic,
  generateObjectKey,
  parseStreamingUpload,
) where

import Control.Exception (
  Exception,
  Handler (..),
  SomeAsyncException,
  SomeException,
  catches,
  fromException,
  onException,
  throwIO,
  try,
 )
import Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit, ord, toLower)
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Haskavel.Core.Lifecycle (BodyTooLargeException)
import Haskavel.Services (
  ObjectKey,
  Storage (..),
  StorageError (..),
  StoredObjectMeta (..),
  mkObjectKey,
 )
import Network.Mime (defaultMimeLookup)
import Network.Wai qualified as Wai
import Network.Wai.Parse (
  FileInfo (..),
  RequestParseException (..),
  defaultParseRequestBodyOptions,
  getRequestBodyType,
  parseRequestBodyEx,
  setMaxRequestFileSize,
  setMaxRequestFilesSize,
  setMaxRequestKeyLength,
  setMaxRequestNumFiles,
  setMaxRequestParmsSize,
 )
import Numeric (showHex)

data UploadPolicy = UploadPolicy
  { maxFileSizeBytes :: !Int64
  , maxRequestEnvelope :: !Int64
  , maxFilesPerRequest :: !Int
  , allowedMimeTypes :: !(Set Text)
  , requireMagicByteMatch :: !Bool
  }
  deriving stock (Eq, Show)

defaultAttachmentUploadPolicy :: UploadPolicy
defaultAttachmentUploadPolicy =
  UploadPolicy
    { maxFileSizeBytes = 5 * 1024 * 1024
    , maxRequestEnvelope = 10 * 1024 * 1024
    , maxFilesPerRequest = 1
    , allowedMimeTypes =
        Set.fromList
          [ "image/png"
          , "image/jpeg"
          , "image/webp"
          , "application/pdf"
          , "text/plain"
          ]
    , requireMagicByteMatch = True
    }

data UploadError
  = -- | observedBytes, maxFileSizeBytes
    UploadTooLarge !Int64 !Int64
  | -- | rejected normalized MIME type
    UploadDisallowedMime !Text
  | -- | declaredMime, detectedMime
    UploadMimeSpoofed !Text !Text
  | -- | expected field name (also returned for 0-byte files)
    UploadMissingFile !Text
  | -- | maxFilesPerRequest exceeded
    UploadTooManyFiles !Int
  | -- | underlying Storage capability error
    UploadStorageFailure !StorageError
  deriving stock (Eq, Show)

data UploadedFile = UploadedFile
  { uploadedFieldName :: !Text
  , uploadedObjectKey :: !ObjectKey
  , uploadedOriginalFilename :: !Text
  , uploadedContentType :: !Text
  , uploadedByteSize :: !Int64
  , uploadedSha256Hex :: !Text
  }
  deriving stock (Eq, Show)

data ParsedMultipartUpload = ParsedMultipartUpload
  { multipartParams :: !(Map Text Text)
  , multipartFile :: !UploadedFile
  }
  deriving stock (Eq, Show)

newtype UploadAbortException = UploadAbortException UploadError
  deriving stock (Eq, Show)

instance Exception UploadAbortException

uploadErrorToMessage :: UploadError -> Text
uploadErrorToMessage err =
  case err of
    UploadTooLarge _ maxBytes ->
      "Uploaded file exceeds the maximum allowed size (" <> formatSizeLabel maxBytes <> ")."
    UploadDisallowedMime mime ->
      "Unsupported file type (" <> mime <> "). Allowed types: PNG, JPEG, WebP, PDF, and plain text."
    UploadMimeSpoofed declared detected ->
      "File content (" <> detected <> ") does not match declared type (" <> declared <> ")."
    UploadMissingFile _ ->
      "Please select a non-empty file to upload."
    UploadTooManyFiles maxFiles ->
      "At most " <> T.pack (show maxFiles) <> " file may be uploaded per request."
    UploadStorageFailure _ ->
      "Unable to store the uploaded file right now. Please try again."
  where
    formatSizeLabel n
      | n >= 1024 * 1024 && n `mod` (1024 * 1024) == 0 =
          T.pack (show (n `div` (1024 * 1024))) <> " MiB"
      | n >= 1024 && n `mod` 1024 == 0 =
          T.pack (show (n `div` 1024)) <> " KiB"
      | otherwise = T.pack (show n) <> " bytes"

normalizeMime :: Text -> Text
normalizeMime =
  T.toLower . T.strip . T.takeWhile (/= ';')

sanitizeOriginalFilename :: Text -> Text
sanitizeOriginalFilename raw =
  let segments = T.split (\c -> c == '/' || c == '\\') raw
      lastSeg =
        case reverse segments of
          (s : _) -> s
          [] -> ""
      withoutControls = T.filter (\c -> let code = ord c in code >= 0x20 && code /= 0x7f) lastSeg
      collapsedWs = T.unwords (T.words withoutControls)
      noLeadingDots = T.dropWhile (== '.') collapsedWs
      cleaned = T.strip (T.take 200 noLeadingDots)
   in if T.null cleaned then "attachment" else cleaned

contentDispositionAttachment :: Text -> ByteString
contentDispositionAttachment rawName =
  let safeName = sanitizeOriginalFilename rawName
      asciiFallbackRaw =
        T.map
          ( \c ->
              if isAscii c && ord c >= 0x20 && ord c <= 0x7e && c `notElem` ['"', '\\', ';', '\r', '\n']
                then c
                else '_'
          )
          safeName
      asciiFallback =
        if T.null (T.strip asciiFallbackRaw) || T.all (== '_') asciiFallbackRaw
          then "attachment"
          else asciiFallbackRaw
      utf8Bytes = TE.encodeUtf8 safeName
      rfc5987Encoded = LBS.toStrict (Builder.toLazyByteString (foldMap encodeRfc5987Byte (BS.unpack utf8Bytes)))
   in "attachment; filename=\""
        <> TE.encodeUtf8 asciiFallback
        <> "\"; filename*=UTF-8''"
        <> rfc5987Encoded
  where
    encodeRfc5987Byte :: Word8 -> Builder.Builder
    encodeRfc5987Byte b
      | isAttrChar b = Builder.word8 b
      | otherwise =
          let hi = b `div` 16
              lo = b `mod` 16
           in Builder.char7 '%'
                <> Builder.string7 (map toUpperAscii (showHex hi ""))
                <> Builder.string7 (map toUpperAscii (showHex lo ""))
    toUpperAscii c
      | c >= 'a' && c <= 'f' = toEnum (fromEnum c - 32)
      | otherwise = c
    isAttrChar :: Word8 -> Bool
    isAttrChar b =
      let c = toEnum (fromIntegral b)
       in isAsciiLower c
            || isAsciiUpper c
            || isDigit c
            || c `elem` ['!', '#', '$', '&', '+', '-', '.', '^', '_', '`', '|', '~']

canonicalExtensionForMime :: Text -> Maybe Text
canonicalExtensionForMime rawMime =
  case normalizeMime rawMime of
    "image/png" -> Just "png"
    "image/jpeg" -> Just "jpg"
    "image/webp" -> Just "webp"
    "application/pdf" -> Just "pdf"
    "text/plain" -> Just "txt"
    _ -> Nothing

sniffMimeFromHeader :: ByteString -> Maybe Text
sniffMimeFromHeader raw
  | BS.null raw = Nothing
  | pngSig `BS.isPrefixOf` raw = Just "image/png"
  | jpegSig `BS.isPrefixOf` raw = Just "image/jpeg"
  | BS.length raw >= 12
      && BS.take 4 raw == "RIFF"
      && BS.take 4 (BS.drop 8 raw) == "WEBP" =
      Just "image/webp"
  | "%PDF-" `BS.isPrefixOf` raw = Just "application/pdf"
  | "MZ" `BS.isPrefixOf` raw = Just "application/x-msdownload"
  | elfSig `BS.isPrefixOf` raw = Just "application/x-executable"
  | any (`BS.isPrefixOf` raw) machOSigs = Just "application/x-mach-binary"
  | zipSig `BS.isPrefixOf` raw = Just "application/zip"
  | isHtmlPrefix lowerTrimmed = Just "text/html"
  | isSvgPrefix lowerTrimmed = Just "image/svg+xml"
  | isXmlPrefix lowerTrimmed = Just "application/xml"
  | isSafePlainText raw = Just "text/plain"
  | otherwise = Nothing
  where
    pngSig = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]
    jpegSig = BS.pack [0xFF, 0xD8, 0xFF]
    elfSig = BS.pack [0x7F, 0x45, 0x4C, 0x46]
    zipSig = BS.pack [0x50, 0x4B, 0x03, 0x04]
    machOSigs =
      [ BS.pack [0xFE, 0xED, 0xFA, 0xCE]
      , BS.pack [0xFE, 0xED, 0xFA, 0xCF]
      , BS.pack [0xCE, 0xFA, 0xED, 0xFE]
      , BS.pack [0xCF, 0xFA, 0xED, 0xFE]
      , BS.pack [0xCA, 0xFE, 0xBA, 0xBE]
      ]
    utf8Bom = BS.pack [0xEF, 0xBB, 0xBF]
    withoutBom = maybe raw id (BS.stripPrefix utf8Bom raw)
    trimmedAscii = BS.dropWhile (\b -> b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D) withoutBom
    lowerTrimmed = BS.map asciiLowerByte trimmedAscii
    asciiLowerByte b
      | b >= 0x41 && b <= 0x5A = b + 32
      | otherwise = b
    isHtmlPrefix bs =
      any
        (`BS.isPrefixOf` bs)
        ["<!doctype", "<html", "<script", "<head", "<body", "<iframe", "<!--", "<img"]
    isSvgPrefix bs =
      "<svg" `BS.isPrefixOf` bs
        || ("<?xml" `BS.isPrefixOf` bs && "<svg" `BS.isInfixOf` bs)
    isXmlPrefix bs =
      "<?xml" `BS.isPrefixOf` bs

isSafePlainText :: ByteString -> Bool
isSafePlainText bs
  | BS.null bs = False
  | BS.any isForbiddenControlByte bs = False
  | otherwise =
      case TE.decodeUtf8' bs of
        Right _ -> True
        Left _
          | BS.length bs >= headerWindowSize ->
              -- A 512-byte boundary slice may split a multi-byte UTF-8 sequence at the very end.
              any (\dropN -> isRight (TE.decodeUtf8' (BS.take (BS.length bs - dropN) bs))) [1, 2, 3]
          | otherwise -> False
  where
    isForbiddenControlByte :: Word8 -> Bool
    isForbiddenControlByte b =
      b == 0x00 || b == 0x7F || (b < 0x20 && b /= 0x09 && b /= 0x0A && b /= 0x0D)
    isRight (Right _) = True
    isRight (Left _) = False

headerWindowSize :: Int
headerWindowSize = 512

validateMimeAndMagic :: UploadPolicy -> Text -> Text -> ByteString -> Either UploadError Text
validateMimeAndMagic policy declaredRawMime sanitizedFilename headerBytes = do
  let normalizedDeclared = normalizeMime declaredRawMime
      candidateMime =
        if T.null normalizedDeclared || normalizedDeclared == "application/octet-stream"
          then normalizeMime (TE.decodeUtf8Lenient (defaultMimeLookup sanitizedFilename))
          else normalizedDeclared
  if not (Set.member candidateMime policy.allowedMimeTypes)
    then Left (UploadDisallowedMime candidateMime)
    else
      if not policy.requireMagicByteMatch
        then Right candidateMime
        else case sniffMimeFromHeader headerBytes of
          Just detected
            | detected == candidateMime -> Right candidateMime
            | otherwise -> Left (UploadMimeSpoofed candidateMime detected)
          Nothing -> Left (UploadMimeSpoofed candidateMime "application/octet-stream")

generateObjectKey :: Text -> Text -> IO ObjectKey
generateObjectKey prefix verifiedMime = do
  randBytes <- getRandomBytes 16 :: IO ByteString
  let hexText = T.map toLower (TE.decodeUtf8Lenient (convertToBase Base16 randBytes))
      cleanPrefix = T.dropWhileEnd (== '/') (T.dropWhile (== '/') (T.strip prefix))
      ext = maybe "bin" id (canonicalExtensionForMime verifiedMime)
      rawKey =
        if T.null cleanPrefix
          then hexText <> "." <> ext
          else cleanPrefix <> "/" <> hexText <> "." <> ext
  case mkObjectKey rawKey of
    Right key -> pure key
    Left err -> ioError (userError ("generateObjectKey produced invalid key: " <> show err))

readHeaderWindow :: Int -> IO ByteString -> IO (ByteString, Bool)
readHeaderWindow targetBytes popper = go 0 []
  where
    go seen acc
      | seen >= targetBytes = pure (BS.concat (reverse acc), False)
      | otherwise = do
          chunk <- popper
          if BS.null chunk
            then pure (BS.concat (reverse acc), True)
            else go (seen + BS.length chunk) (chunk : acc)

parseStreamingUpload ::
  Storage ->
  UploadPolicy ->
  Text ->
  (Text -> IO ObjectKey) ->
  Wai.Request ->
  IO (Either UploadError ParsedMultipartUpload)
parseStreamingUpload storage policy expectedField mkKey req =
  case getRequestBodyType req of
    Nothing -> pure (Left (UploadMissingFile expectedField))
    Just _ -> do
      storedKeysRef <- newIORef ([] :: [ObjectKey])
      seenFilesRef <- newIORef (0 :: Int)
      let cleanupStored = do
            keys <- atomicModifyIORef' storedKeysRef (\ks -> ([], ks))
            for_ keys (\k -> do _ <- try @SomeException (storage.storageDelete k); pure ())
          opts =
            setMaxRequestFileSize (max 1 policy.maxRequestEnvelope)
              . setMaxRequestFilesSize (max 1 policy.maxRequestEnvelope)
              . setMaxRequestNumFiles (max 1 policy.maxFilesPerRequest)
              . setMaxRequestParmsSize 65536
              . setMaxRequestKeyLength 512
              $ defaultParseRequestBodyOptions
          backEnd paramNameBs fileInfo popper = do
            fileIdx <- atomicModifyIORef' seenFilesRef (\n -> let !n' = n + 1 in (n', n'))
            if fileIdx > policy.maxFilesPerRequest
              then throwIO (UploadAbortException (UploadTooManyFiles policy.maxFilesPerRequest))
              else do
                let fieldName = TE.decodeUtf8Lenient paramNameBs
                if fieldName /= expectedField
                  then do
                    -- Drain unexpected file field without storing it.
                    drainPopper popper
                    pure Nothing
                  else do
                    (prefixBytes, hitEof) <- readHeaderWindow headerWindowSize popper
                    if BS.null prefixBytes
                      then throwIO (UploadAbortException (UploadMissingFile expectedField))
                      else do
                        let sanitizedName = sanitizeOriginalFilename (TE.decodeUtf8Lenient fileInfo.fileName)
                            declaredMime = TE.decodeUtf8Lenient fileInfo.fileContentType
                        case validateMimeAndMagic policy declaredMime sanitizedName prefixBytes of
                          Left mimeErr -> throwIO (UploadAbortException mimeErr)
                          Right verifiedMime ->
                            if fromIntegral (BS.length prefixBytes) > policy.maxFileSizeBytes
                              then
                                throwIO
                                  ( UploadAbortException
                                      (UploadTooLarge (fromIntegral (BS.length prefixBytes)) policy.maxFileSizeBytes)
                                  )
                              else do
                                objKey <- mkKey verifiedMime
                                prefixRef <- newIORef (Just prefixBytes)
                                observedRef <- newIORef (0 :: Int64)
                                let chunkProducer = do
                                      mFirst <- atomicModifyIORef' prefixRef (\m -> (Nothing, m))
                                      chunk <- case mFirst of
                                        Just firstBytes -> pure firstBytes
                                        Nothing -> if hitEof then pure BS.empty else popper
                                      whenNonEmpty chunk $
                                        modifyIORef' observedRef (+ fromIntegral (BS.length chunk))
                                      pure chunk
                                putRes <- storage.storagePutStream objKey policy.maxFileSizeBytes chunkProducer
                                case putRes of
                                  Left (StorageLimitExceeded lim) -> do
                                    obs <- readIORef observedRef
                                    throwIO (UploadAbortException (UploadTooLarge (max obs (lim + 1)) lim))
                                  Left stErr ->
                                    throwIO (UploadAbortException (UploadStorageFailure stErr))
                                  Right meta -> do
                                    modifyIORef' storedKeysRef (objKey :)
                                    pure $
                                      Just
                                        UploadedFile
                                          { uploadedFieldName = fieldName
                                          , uploadedObjectKey = meta.storedObjectKey
                                          , uploadedOriginalFilename = sanitizedName
                                          , uploadedContentType = verifiedMime
                                          , uploadedByteSize = meta.storedByteSize
                                          , uploadedSha256Hex = meta.storedSha256Hex
                                          }
          runParse = do
            (rawParams, rawFiles) <- parseRequestBodyEx opts backEnd req
            let paramMap =
                  Map.fromList
                    [ (TE.decodeUtf8Lenient k, TE.decodeUtf8Lenient v)
                    | (k, v) <- rawParams
                    ]
                uploadedList = [uf | (_, fi) <- rawFiles, Just uf <- [fi.fileContent]]
            case uploadedList of
              [] -> do
                cleanupStored
                pure (Left (UploadMissingFile expectedField))
              [singleFile] ->
                pure
                  ( Right
                      ParsedMultipartUpload
                        { multipartParams = paramMap
                        , multipartFile = singleFile
                        }
                  )
              _ -> do
                cleanupStored
                pure (Left (UploadTooManyFiles policy.maxFilesPerRequest))
      ( runParse
          `catches` [ Handler $ \(UploadAbortException uploadErr) -> do
                        cleanupStored
                        pure (Left uploadErr)
                    , Handler $ \(rpe :: RequestParseException) -> do
                        cleanupStored
                        case rpe of
                          MaxFileNumberExceeded _ -> pure (Left (UploadTooManyFiles policy.maxFilesPerRequest))
                          _ -> pure (Left (UploadMissingFile expectedField))
                    , Handler $ \(ex :: SomeException) -> do
                        cleanupStored
                        case (fromException @SomeAsyncException ex, fromException @BodyTooLargeException ex) of
                          (Just _, _) -> throwIO ex
                          (_, Just _) -> throwIO ex
                          _ ->
                            if "too large" `T.isInfixOf` T.toLower (T.pack (show ex))
                              then pure (Left (UploadTooLarge (policy.maxFileSizeBytes + 1) policy.maxFileSizeBytes))
                              else pure (Left (UploadMissingFile expectedField))
                    ]
        )
        `onException` cleanupStored
  where
    whenNonEmpty bs act = if BS.null bs then pure () else act
    drainPopper popper = do
      c <- popper
      if BS.null c then pure () else drainPopper popper
