{- |
Module      : Haskavel.Driver.S3
Description : Optional MIT streaming S3 and MinIO Storage driver for Haskavel.
License     : MIT

Implements 'Haskavel.Services.Storage' over @minio-hs@ and @conduit@ with
bounded streaming uploads, incomplete multipart abort cleanup, TLS and prefix
validation guards, and @storage:s3-status@ / @storage:s3-check@ CLI probes.
-}
module Haskavel.Driver.S3 (
  S3Config (..),
  parseS3Config,
  parseS3ConfigForMode,
  resolveS3ObjectName,
  normalizeEndpointForSsl,
  validateS3PathStyle,
  buildConnectInfo,
  redactS3SecretsFromText,
  newS3Storage,
  checkS3BucketReachable,
  s3Extension,
  s3ExtensionWithConfig,
  s3DriverVersion,
) where

import Conduit (ConduitT, (.|))
import Conduit qualified as C
import Control.Exception (Exception, SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Crypto.Hash (Context, SHA256, hashFinalize, hashInit, hashUpdate)
import Data.Aeson (Encoding, ToJSON (..), Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.Aeson.KeyMap qualified as KM
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isSpace, ord)
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  loadConfigSource,
  renderConfigErrors,
 )
import Haskavel.Config.Secret (Secret, eqSecretText, exposeSecret, mkSecret)
import Haskavel.Core.Lifecycle (
  BodyTooLargeException,
  ResourceScope,
  raceWithDeadline,
  registerCleanup,
 )
import Haskavel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Haskavel.Services (
  ObjectKey,
  Storage (..),
  StorageError (..),
  StoredObjectMeta (..),
  mkObjectKey,
  unObjectKey,
 )
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), responseStatus)
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (status404)
import Network.Minio (
  AccessKey (..),
  ConnectInfo,
  CredentialValue (..),
  Minio,
  MinioConn,
  MinioErr (..),
  ServiceErr (NoSuchBucket, NoSuchKey),
  bucketExists,
  defaultGetObjectOptions,
  defaultPutObjectOptions,
  getObject,
  gorObjectStream,
  mkMinioConn,
  putObject,
  removeIncompleteUpload,
  removeObject,
  runMinioWith,
  setCreds,
  setRegion,
  statObject,
 )
import Network.Wai qualified as Wai
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)

data S3Config = S3Config
  { s3Endpoint :: !Text
  , s3Region :: !Text
  , s3Bucket :: !Text
  , s3AccessKey :: !(Secret Text)
  , s3SecretKey :: !(Secret Text)
  , s3UseSsl :: !Bool
  , s3PathStyle :: !Bool
  , s3KeyPrefix :: !(Maybe Text)
  }
  deriving stock (Show)

instance Eq S3Config where
  a == b =
    a.s3Endpoint == b.s3Endpoint
      && a.s3Region == b.s3Region
      && a.s3Bucket == b.s3Bucket
      && eqSecretText a.s3AccessKey b.s3AccessKey
      && eqSecretText a.s3SecretKey b.s3SecretKey
      && a.s3UseSsl == b.s3UseSsl
      && a.s3PathStyle == b.s3PathStyle
      && a.s3KeyPrefix == b.s3KeyPrefix

s3DriverVersion :: Text
s3DriverVersion = "haskavel-driver-s3/0.2.0.0"

{- | Internal abort signal raised inside the bounded ConduitT source so minio-hs
aborts before completeMultipartUpload executes.
-}
newtype S3LimitAbortException = S3LimitAbortException Int64
  deriving stock (Eq, Show)

instance Exception S3LimitAbortException

newtype S3StreamReadException = S3StreamReadException Text
  deriving stock (Eq, Show)

instance Exception S3StreamReadException

hasControlChar :: Text -> Bool
hasControlChar = T.any (\c -> let code = ord c in code < 0x20 || code == 0x7f)

mkS3Err :: ConfigErrorKind -> Text -> ConfigSourceKind -> Text -> Text -> Bool -> ConfigError
mkS3Err kind key srcKind expected msg redacted =
  ConfigError
    { errKind = kind
    , errKey = key
    , errSource = srcKind
    , errExpected = expected
    , errMessage = msg
    , errRedacted = redacted
    }

inferAppEnvMode :: ConfigSource -> AppEnvMode
inferAppEnvMode src =
  case src.lookupConfigKey "APP_ENV" of
    Just (_, raw) ->
      case T.toLower (T.strip raw) of
        "production" -> Production
        "test" -> Test
        _ -> Development
    Nothing -> Development

parseBoolText :: Text -> ConfigSourceKind -> Text -> Either ConfigError Bool
parseBoolText key kind raw =
  case T.toLower (T.strip raw) of
    "true" -> Right True
    "1" -> Right True
    "yes" -> Right True
    "false" -> Right False
    "0" -> Right False
    "no" -> Right False
    other ->
      Left
        ( mkS3Err
            InvalidEnvValue
            key
            kind
            "true | false | 1 | 0 | yes | no"
            ("Invalid boolean value for " <> key <> ": " <> T.pack (show other))
            False
        )

parseOptBool :: Text -> Bool -> ConfigSource -> Either ConfigError (Bool, Maybe ConfigSourceKind)
parseOptBool key defVal src =
  case src.lookupConfigKey key of
    Nothing -> Right (defVal, Nothing)
    Just (kind, raw) -> (,Just kind) <$> parseBoolText key kind raw

parseEndpoint :: ConfigSource -> Either ConfigError (Text, Bool, ConfigSourceKind)
parseEndpoint src =
  case src.lookupConfigKey "S3_ENDPOINT" of
    Nothing ->
      Left
        ( mkS3Err
            MissingEnvVar
            "S3_ENDPOINT"
            SourceProcessEnv
            "http:// or https:// endpoint URL with non-empty host"
            "Missing required S3_ENDPOINT environment variable"
            False
        )
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkS3Err
                InvalidEnvValue
                "S3_ENDPOINT"
                kind
                "http:// or https:// endpoint URL without control characters"
                "S3_ENDPOINT must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.dropWhileEnd (== '/') (T.strip raw)
           in case parseScheme trimmed of
                Nothing ->
                  Left
                    ( mkS3Err
                        InvalidEnvValue
                        "S3_ENDPOINT"
                        kind
                        "http:// or https:// endpoint URL with non-empty host"
                        ("S3_ENDPOINT must start with http:// or https://, got " <> T.pack (show trimmed))
                        False
                    )
                Just (isHttps, rest) ->
                  let hostPart = T.takeWhile (\c -> c /= '/' && c /= ':') rest
                   in if T.null hostPart || T.any isSpace rest
                        then
                          Left
                            ( mkS3Err
                                InvalidEnvValue
                                "S3_ENDPOINT"
                                kind
                                "http:// or https:// endpoint URL with non-empty host"
                                ("S3_ENDPOINT must contain a valid non-empty host, got " <> T.pack (show trimmed))
                                False
                            )
                        else Right (trimmed, isHttps, kind)
  where
    parseScheme txt
      | Just rest <- T.stripPrefix "https://" txt = Just (True, rest)
      | Just rest <- T.stripPrefix "http://" txt = Just (False, rest)
      | otherwise = Nothing

parseRegion :: ConfigSource -> Either ConfigError Text
parseRegion src =
  case src.lookupConfigKey "S3_REGION" of
    Nothing ->
      Left
        ( mkS3Err
            MissingEnvVar
            "S3_REGION"
            SourceProcessEnv
            "non-blank AWS/MinIO region identifier"
            "Missing required S3_REGION environment variable"
            False
        )
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkS3Err
                InvalidEnvValue
                "S3_REGION"
                kind
                "non-blank AWS/MinIO region identifier"
                "S3_REGION must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if T.null trimmed || T.any isSpace trimmed
                then
                  Left
                    ( mkS3Err
                        InvalidEnvValue
                        "S3_REGION"
                        kind
                        "non-blank AWS/MinIO region identifier"
                        "S3_REGION must be a non-blank region identifier without whitespace"
                        False
                    )
                else Right trimmed

parseBucket :: ConfigSource -> Either ConfigError Text
parseBucket src =
  case src.lookupConfigKey "S3_BUCKET" of
    Nothing ->
      Left
        ( mkS3Err
            MissingEnvVar
            "S3_BUCKET"
            SourceProcessEnv
            "bucket name (3..63 characters, no spaces or slashes)"
            "Missing required S3_BUCKET environment variable"
            False
        )
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkS3Err
                InvalidEnvValue
                "S3_BUCKET"
                kind
                "bucket name (3..63 characters, no spaces or slashes)"
                "S3_BUCKET must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
              len = T.length trimmed
           in if len < 3
                || len > 63
                || T.any (\c -> isSpace c || c == '/' || c == '\\') trimmed
                then
                  Left
                    ( mkS3Err
                        InvalidEnvValue
                        "S3_BUCKET"
                        kind
                        "bucket name (3..63 characters, no spaces or slashes)"
                        ("Invalid S3_BUCKET value: " <> T.pack (show trimmed))
                        False
                    )
                else Right trimmed

parseRequiredSecret :: Text -> ConfigSource -> Either ConfigError (Secret Text)
parseRequiredSecret key src =
  case src.lookupConfigKey key of
    Nothing ->
      Left
        ( mkS3Err
            MissingEnvVar
            key
            SourceProcessEnv
            "non-blank secret credential"
            ("Missing required " <> key <> " environment variable")
            True
        )
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed || hasControlChar raw
            then
              Left
                ( mkS3Err
                    InvalidEnvValue
                    key
                    kind
                    "non-blank secret credential"
                    (key <> " must not be blank or contain control characters (value redacted)")
                    True
                )
            else Right (mkSecret trimmed)

parseKeyPrefix :: ConfigSource -> Either ConfigError (Maybe Text)
parseKeyPrefix src =
  case src.lookupConfigKey "S3_KEY_PREFIX" of
    Nothing -> Right Nothing
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkS3Err
                InvalidEnvValue
                "S3_KEY_PREFIX"
                kind
                "relative key prefix valid under mkObjectKey rules"
                "S3_KEY_PREFIX must not contain NUL bytes or control characters"
                False
            )
      | otherwise ->
          let strippedOuter = T.dropWhile (== '/') (T.dropWhileEnd (== '/') (T.strip raw))
           in if T.null strippedOuter
                then Right Nothing
                else case mkObjectKey strippedOuter of
                  Left (InvalidObjectKey msg) ->
                    Left
                      ( mkS3Err
                          InvalidEnvValue
                          "S3_KEY_PREFIX"
                          kind
                          "relative key prefix valid under mkObjectKey rules"
                          ("Invalid S3_KEY_PREFIX: " <> msg)
                          False
                      )
                  Left otherErr ->
                    Left
                      ( mkS3Err
                          InvalidEnvValue
                          "S3_KEY_PREFIX"
                          kind
                          "relative key prefix valid under mkObjectKey rules"
                          ("Invalid S3_KEY_PREFIX: " <> T.pack (show otherErr))
                          False
                      )
                  Right validKey -> Right (Just (unObjectKey validKey))

normalizeEndpointForSsl :: Bool -> Text -> Text
normalizeEndpointForSsl useSsl rawEndpoint =
  let trimmed = T.dropWhileEnd (== '/') (T.strip rawEndpoint)
      withoutScheme =
        case T.stripPrefix "https://" trimmed of
          Just rest -> rest
          Nothing ->
            case T.stripPrefix "http://" trimmed of
              Just rest -> rest
              Nothing -> trimmed
   in (if useSsl then "https://" else "http://") <> withoutScheme

extractEndpointHost :: Text -> Text
extractEndpointHost normalizedEndpoint =
  let withoutScheme =
        case T.stripPrefix "https://" normalizedEndpoint of
          Just rest -> rest
          Nothing ->
            case T.stripPrefix "http://" normalizedEndpoint of
              Just rest -> rest
              Nothing -> normalizedEndpoint
      authority = T.takeWhile (\c -> c /= '/' && c /= '?') withoutScheme
   in case T.uncons authority of
        Just ('[', _) -> authority
        _ -> fst (T.breakOn ":" authority)

isAwsS3EndpointHost :: Text -> Bool
isAwsS3EndpointHost host =
  let lower = T.toLower (T.strip host)
   in lower == "amazonaws.com" || ".amazonaws.com" `T.isSuffixOf` lower

{- | Checks whether @S3_PATH_STYLE@ can be honored on the wire by @minio-hs 1.7.0@.
@minio-hs@ uses virtual-hosted style for AWS @*.amazonaws.com@ endpoints with dot-free
bucket names, and path style for all non-AWS endpoints (MinIO, Cloudflare R2, custom S3)
or AWS buckets containing periods.
-}
validateS3PathStyle :: Text -> Text -> Bool -> Either Text ()
validateS3PathStyle normalizedEndpoint bucket pathStyle =
  let host = extractEndpointHost normalizedEndpoint
      isAws = isAwsS3EndpointHost host
      hasDots = "." `T.isInfixOf` bucket
   in if not pathStyle && not isAws
        then
          Left
            ( "S3_PATH_STYLE=false (virtual-hosted style) is only supported by minio-hs on AWS *.amazonaws.com endpoints; set S3_PATH_STYLE=true for "
                <> host
            )
        else
          if not pathStyle && isAws && hasDots
            then
              Left
                "S3_PATH_STYLE=false cannot be used with bucket names containing periods on AWS S3; set S3_PATH_STYLE=true or use a dot-free bucket name"
            else
              if pathStyle && isAws && not hasDots
                then
                  Left
                    "minio-hs uses virtual-hosted style for dot-free buckets on AWS *.amazonaws.com endpoints; set S3_PATH_STYLE=false"
                else Right ()

parseS3Config :: ConfigSource -> Either [ConfigError] S3Config
parseS3Config src = parseS3ConfigForMode (inferAppEnvMode src) src

parseS3ConfigForMode :: AppEnvMode -> ConfigSource -> Either [ConfigError] S3Config
parseS3ConfigForMode mode src =
  let eEndpoint = parseEndpoint src
      eRegion = parseRegion src
      eBucket = parseBucket src
      eAccess = parseRequiredSecret "S3_ACCESS_KEY_ID" src
      eSecret = parseRequiredSecret "S3_SECRET_ACCESS_KEY" src
      eExplicitSsl =
        case src.lookupConfigKey "S3_USE_SSL" of
          Nothing -> Right Nothing
          Just (kind, raw) -> (\b -> Just (b, kind)) <$> parseBoolText "S3_USE_SSL" kind raw
      eAllowInsecure = parseOptBool "S3_ALLOW_INSECURE_HTTP" False src
      eExplicitPathStyle =
        case src.lookupConfigKey "S3_PATH_STYLE" of
          Nothing -> Right Nothing
          Just (kind, raw) -> (\b -> Just (b, kind)) <$> parseBoolText "S3_PATH_STYLE" kind raw
      ePrefix = parseKeyPrefix src
      fieldErrs =
        toListErr eEndpoint
          <> toListErr eRegion
          <> toListErr eBucket
          <> toListErr eAccess
          <> toListErr eSecret
          <> toListErr eExplicitSsl
          <> toListErr eAllowInsecure
          <> toListErr eExplicitPathStyle
          <> toListErr ePrefix
      effectiveUseSsl =
        case (eExplicitSsl, eEndpoint) of
          (Right (Just (b, _)), _) -> Just b
          (Right Nothing, Right (_, schemeSsl, _)) -> Just schemeSsl
          _ -> Nothing
      allowInsecure = either (const False) fst eAllowInsecure
      prodGuardErrs =
        case (mode, effectiveUseSsl) of
          (Production, Just False)
            | not allowInsecure ->
                let (errKeyName, srcKind) =
                      case eExplicitSsl of
                        Right (Just (False, k)) -> ("S3_USE_SSL", k)
                        _ ->
                          case eEndpoint of
                            Right (_, _, k) -> ("S3_ENDPOINT", k)
                            Left _ -> ("S3_ENDPOINT", SourceProcessEnv)
                 in [ mkS3Err
                        UnsafeProductionDefault
                        errKeyName
                        srcKind
                        "https:// endpoint and S3_USE_SSL=true (or S3_ALLOW_INSECURE_HTTP=true)"
                        "Refusing insecure HTTP S3 transport in Production unless S3_ALLOW_INSECURE_HTTP=true"
                        False
                    ]
          _ -> []
      pathStyleErrs =
        case (eEndpoint, eBucket, effectiveUseSsl, eExplicitPathStyle) of
          (Right (endpoint, _, _), Right bucket, Just useSsl, Right (Just (explicitStyle, kind))) ->
            let normEp = normalizeEndpointForSsl useSsl endpoint
             in case validateS3PathStyle normEp bucket explicitStyle of
                  Right () -> []
                  Left errMsg ->
                    [ mkS3Err
                        InvalidEnvValue
                        "S3_PATH_STYLE"
                        kind
                        "true for non-AWS endpoints or dotted AWS buckets; false for dot-free AWS *.amazonaws.com buckets"
                        errMsg
                        False
                    ]
          _ -> []
      allErrs = fieldErrs <> prodGuardErrs <> pathStyleErrs
   in case ( eEndpoint
           , eRegion
           , eBucket
           , eAccess
           , eSecret
           , eExplicitSsl
           , eAllowInsecure
           , eExplicitPathStyle
           , ePrefix
           ) of
        ( Right (endpoint, schemeSsl, _)
          , Right region
          , Right bucket
          , Right accessKey
          , Right secretKey
          , Right mExplicitSsl
          , Right _
          , Right mExplicitPathStyle
          , Right mPrefix
          )
            | null allErrs ->
                let useSsl = maybe schemeSsl fst mExplicitSsl
                    normalizedEndpoint = normalizeEndpointForSsl useSsl endpoint
                    host = extractEndpointHost normalizedEndpoint
                    defaultPathStyle = not (isAwsS3EndpointHost host) || "." `T.isInfixOf` bucket
                    pathStyle = maybe defaultPathStyle fst mExplicitPathStyle
                 in Right
                      S3Config
                        { s3Endpoint = normalizedEndpoint
                        , s3Region = region
                        , s3Bucket = bucket
                        , s3AccessKey = accessKey
                        , s3SecretKey = secretKey
                        , s3UseSsl = useSsl
                        , s3PathStyle = pathStyle
                        , s3KeyPrefix = mPrefix
                        }
        _ -> Left allErrs
  where
    toListErr :: Either ConfigError a -> [ConfigError]
    toListErr = either (: []) (const [])

-- | Prefixes a validated ObjectKey with optional s3KeyPrefix without mutating ObjectKey.
resolveS3ObjectName :: S3Config -> ObjectKey -> Text
resolveS3ObjectName cfg key =
  case cfg.s3KeyPrefix of
    Nothing -> unObjectKey key
    Just prefix -> prefix <> "/" <> unObjectKey key

redactS3SecretsFromText :: S3Config -> Text -> Text
redactS3SecretsFromText cfg txt =
  let scrub needle s = if T.null needle then s else T.replace needle "<REDACTED>" s
   in scrub (exposeSecret cfg.s3SecretKey) (scrub (exposeSecret cfg.s3AccessKey) txt)

buildConnectInfo :: S3Config -> ConnectInfo
buildConnectInfo cfg =
  let creds =
        CredentialValue
          { cvAccessKey = AccessKey (exposeSecret cfg.s3AccessKey)
          , cvSecretKey = fromString (T.unpack (exposeSecret cfg.s3SecretKey))
          , cvSessionToken = Nothing
          }
      endpoint = normalizeEndpointForSsl cfg.s3UseSsl cfg.s3Endpoint
      -- Keep cfg.s3PathStyle aligned with minio-hs addressing rules (validated by validateS3PathStyle).
      _ = cfg.s3PathStyle
      baseConn = fromString (T.unpack endpoint)
   in setCreds creds (setRegion cfg.s3Region baseConn)

-- | Maps both XML NoSuchKey (GET) and bare HTTP 404 (HEAD / statObject) to missing-object status.
isNotFoundMinioErr :: MinioErr -> Bool
isNotFoundMinioErr err =
  case err of
    MErrService NoSuchKey -> True
    MErrHTTP (HttpExceptionRequest _ (StatusCodeException resp _)) ->
      responseStatus resp == status404
    _ -> False

renderMinioErr :: S3Config -> MinioErr -> Text
renderMinioErr cfg err =
  redactS3SecretsFromText cfg $
    case err of
      MErrService NoSuchKey -> "S3 object not found (NoSuchKey)"
      MErrService NoSuchBucket -> "S3 bucket not found (NoSuchBucket)"
      MErrService svcErr -> "S3 service error: " <> T.pack (show svcErr)
      MErrHTTP httpErr -> "S3 HTTP error: " <> T.pack (show httpErr)
      MErrIO ioErr -> "S3 IO error: " <> T.pack (show ioErr)
      MErrValidation valErr -> "S3 validation error: " <> T.pack (show valErr)

emptySha256Hex :: Text
emptySha256Hex =
  TE.decodeUtf8Lenient (convertToBase Base16 (hashFinalize (hashInit :: Context SHA256)))

{- | Streaming put over minio-hs with strict byte accounting, incremental SHA-256,
and immediate abort + incomplete multipart upload cleanup on StorageLimitExceeded.
-}
s3PutStreamImpl ::
  MinioConn ->
  S3Config ->
  ObjectKey ->
  Int64 ->
  IO ByteString ->
  IO (Either StorageError StoredObjectMeta)
s3PutStreamImpl conn cfg key maxBytes nextChunk
  | maxBytes <= 0 = pure (Left (StorageLimitExceeded 0))
  | otherwise = do
      let s3Key = resolveS3ObjectName cfg key
      firstRes <- try @SomeException nextChunk
      case firstRes of
        Left ex
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | Just (_ :: BodyTooLargeException) <- fromException ex -> throwIO ex
          | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
        Right firstChunk
          | BS.null firstChunk -> do
              emptyUpload <-
                try @SomeException $
                  runMinioWith
                    conn
                    (putObject cfg.s3Bucket s3Key (pure ()) (Just 0) defaultPutObjectOptions)
              case emptyUpload of
                Left ex
                  | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
                  | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
                Right (Left minioErr) ->
                  pure (Left (StorageBackendError (renderMinioErr cfg minioErr)))
                Right (Right ()) ->
                  pure
                    ( Right
                        StoredObjectMeta
                          { storedObjectKey = key
                          , storedByteSize = 0
                          , storedSha256Hex = emptySha256Hex
                          }
                    )
          | fromIntegral (BS.length firstChunk) > maxBytes ->
              pure (Left (StorageLimitExceeded maxBytes))
          | otherwise -> do
              stateRef <- newIORef (0 :: Int64, hashInit :: Context SHA256)
              let processChunk :: ByteString -> ConduitT () ByteString Minio ()
                  processChunk chunk = do
                    (seen, hashCtx) <- liftIO (readIORef stateRef)
                    let !nextTotal = seen + fromIntegral (BS.length chunk)
                    if nextTotal > maxBytes
                      then liftIO (throwIO (S3LimitAbortException maxBytes))
                      else do
                        let !nextCtx = hashUpdate hashCtx chunk
                        liftIO (writeIORef stateRef (nextTotal, nextCtx))
                        C.yield chunk
                  boundedSource :: ConduitT () ByteString Minio ()
                  boundedSource = do
                    processChunk firstChunk
                    loop
                    where
                      loop = do
                        chunk <- liftIO nextChunk
                        if BS.null chunk
                          then pure ()
                          else do
                            processChunk chunk
                            loop
              uploadRes <-
                try @SomeException $
                  runMinioWith
                    conn
                    (putObject cfg.s3Bucket s3Key boundedSource Nothing defaultPutObjectOptions)
              case uploadRes of
                Left ex
                  | Just (_ :: SomeAsyncException) <- fromException ex -> do
                      void $ try @SomeException (runMinioWith conn (removeIncompleteUpload cfg.s3Bucket s3Key))
                      throwIO ex
                  | Just (_ :: BodyTooLargeException) <- fromException ex -> do
                      void $ try @SomeException (runMinioWith conn (removeIncompleteUpload cfg.s3Bucket s3Key))
                      throwIO ex
                  | Just (S3LimitAbortException lim) <- fromException ex -> do
                      void $ try @SomeException (runMinioWith conn (removeIncompleteUpload cfg.s3Bucket s3Key))
                      pure (Left (StorageLimitExceeded lim))
                  | otherwise -> do
                      void $ try @SomeException (runMinioWith conn (removeIncompleteUpload cfg.s3Bucket s3Key))
                      pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
                Right (Left minioErr) -> do
                  void $ try @SomeException (runMinioWith conn (removeIncompleteUpload cfg.s3Bucket s3Key))
                  pure (Left (StorageBackendError (renderMinioErr cfg minioErr)))
                Right (Right ()) -> do
                  (totalBytes, finalCtx) <- readIORef stateRef
                  let hexDigest = TE.decodeUtf8Lenient (convertToBase Base16 (hashFinalize finalCtx))
                  pure
                    ( Right
                        StoredObjectMeta
                          { storedObjectKey = key
                          , storedByteSize = totalBytes
                          , storedSha256Hex = hexDigest
                          }
                    )

newS3Storage :: ResourceScope -> S3Config -> IO Storage
newS3Storage scope cfg = do
  let normalizedEndpoint = normalizeEndpointForSsl cfg.s3UseSsl cfg.s3Endpoint
  case validateS3PathStyle normalizedEndpoint cfg.s3Bucket cfg.s3PathStyle of
    Left errMsg -> ioError (userError (T.unpack errMsg))
    Right () -> pure ()
  mgr <- newTlsManager
  conn <- mkMinioConn (buildConnectInfo cfg) mgr
  registerCleanup scope "driver-s3.storage" (conn `seq` pure ())
  pure
    Storage
      { storagePut = \key content -> do
          let s3Key = resolveS3ObjectName cfg key
              len = fromIntegral (BS.length content) :: Int64
              src = if BS.null content then pure () else C.yield content
          res <-
            try @SomeException $
              runMinioWith conn (putObject cfg.s3Bucket s3Key src (Just len) defaultPutObjectOptions)
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
            Right (Left minioErr) -> pure (Left (StorageBackendError (renderMinioErr cfg minioErr)))
            Right (Right ()) -> pure (Right ())
      , storagePutStream = s3PutStreamImpl conn cfg
      , storageGet = \key -> do
          let s3Key = resolveS3ObjectName cfg key
          res <-
            try @SomeException $
              runMinioWith conn $ do
                objResp <- getObject cfg.s3Bucket s3Key defaultGetObjectOptions
                LBS.toStrict <$> C.runConduit (gorObjectStream objResp .| C.sinkLazy)
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
            Right (Left err)
              | isNotFoundMinioErr err -> pure (Left (ObjectNotFound key))
              | otherwise -> pure (Left (StorageBackendError (renderMinioErr cfg err)))
            Right (Right bytes) -> pure (Right bytes)
      , storageGetStream = \key consume -> do
          let s3Key = resolveS3ObjectName cfg key
          statRes <-
            try @SomeException $
              runMinioWith conn (statObject cfg.s3Bucket s3Key defaultGetObjectOptions)
          case statRes of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
            Right (Left err)
              | isNotFoundMinioErr err -> pure (Left (ObjectNotFound key))
              | otherwise -> pure (Left (StorageBackendError (renderMinioErr cfg err)))
            Right (Right _) -> do
              let streamingBody :: Wai.StreamingBody
                  streamingBody sendChunk flush = do
                    streamRes <-
                      runMinioWith conn $ do
                        objResp <- getObject cfg.s3Bucket s3Key defaultGetObjectOptions
                        C.runConduit $
                          gorObjectStream objResp
                            .| C.mapM_C (\chunk -> liftIO (sendChunk (Builder.byteString chunk) >> flush))
                    case streamRes of
                      Left minioErr -> throwIO (S3StreamReadException (renderMinioErr cfg minioErr))
                      Right () -> flush
              Right <$> consume streamingBody
      , storageDelete = \key -> do
          let s3Key = resolveS3ObjectName cfg key
          res <-
            try @SomeException $
              runMinioWith conn (removeObject cfg.s3Bucket s3Key)
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
            Right (Left err)
              | isNotFoundMinioErr err -> pure (Right ())
              | otherwise -> pure (Left (StorageBackendError (renderMinioErr cfg err)))
            Right (Right ()) -> pure (Right ())
      , storageExists = \key -> do
          let s3Key = resolveS3ObjectName cfg key
          res <-
            try @SomeException $
              runMinioWith conn (statObject cfg.s3Bucket s3Key defaultGetObjectOptions)
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure (Left (StorageBackendError (redactS3SecretsFromText cfg (T.pack (show ex)))))
            Right (Left err)
              | isNotFoundMinioErr err -> pure (Right False)
              | otherwise -> pure (Left (StorageBackendError (renderMinioErr cfg err)))
            Right (Right _) -> pure (Right True)
      }

checkS3BucketReachable :: NominalDiffTime -> S3Config -> IO (Either Text Bool)
checkS3BucketReachable timeout cfg = do
  let normalizedEndpoint = normalizeEndpointForSsl cfg.s3UseSsl cfg.s3Endpoint
  case validateS3PathStyle normalizedEndpoint cfg.s3Bucket cfg.s3PathStyle of
    Left errMsg -> pure (Left errMsg)
    Right () -> do
      let probe = do
            mgr <- newTlsManager
            conn <- mkMinioConn (buildConnectInfo cfg) mgr
            runMinioWith conn (bucketExists cfg.s3Bucket)
      res <- try @SomeException (raceWithDeadline timeout probe)
      case res of
        Left ex
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise -> pure (Left (redactS3SecretsFromText cfg (T.pack (show ex))))
        Right Nothing ->
          pure (Left ("S3 connectivity probe exceeded timeout of " <> T.pack (show timeout)))
        Right (Just (Left (MErrService NoSuchBucket))) -> pure (Right False)
        Right (Just (Left minioErr)) -> pure (Left (renderMinioErr cfg minioErr))
        Right (Just (Right exists)) -> pure (Right exists)

encodeCanonicalValue :: Value -> Encoding
encodeCanonicalValue val =
  case val of
    Object obj ->
      Encoding.pairs (foldMap (\(k, v) -> Encoding.pair k (encodeCanonicalValue v)) (KM.toAscList obj))
    Array arr ->
      Encoding.list encodeCanonicalValue (toList arr)
    other ->
      toEncoding other

writeCanonicalJson :: ToJSON a => a -> IO ()
writeCanonicalJson val = do
  LBS.hPutStr stdout (Encoding.encodingToLazyByteString (encodeCanonicalValue (toJSON val)) <> "\n")
  hFlush stdout

writeCliJsonError :: Text -> Value -> IO ()
writeCliJsonError errCode details =
  writeCanonicalJson
    ( Aeson.object
        [ "details" .= details
        , "error" .= errCode
        , "schemaVersion" .= (1 :: Int)
        ]
    )

parseFlagJsonOnly :: [Text] -> Either Text Bool
parseFlagJsonOnly args =
  case args of
    [] -> Right False
    ["--json"] -> Right True
    _ -> Left ("Unsupported arguments: " <> T.unwords args <> " (expected optional --json)")

resolveLiveS3Config :: IO (Either [ConfigError] S3Config)
resolveLiveS3Config = do
  srcRes <- loadConfigSource Nothing
  pure (srcRes >>= parseS3Config)

runS3StatusCommand :: IO (Either [ConfigError] S3Config) -> [Text] -> IO ExitCode
runS3StatusCommand loadCfg args =
  case parseFlagJsonOnly args of
    Left usageErr -> do
      let asJson = "--json" `elem` args
      if asJson
        then writeCliJsonError "InvalidUsage" (Aeson.object ["message" .= usageErr])
        else TIO.hPutStrLn stderr usageErr
      pure (ExitFailure 2)
    Right asJson -> do
      cfgRes <- loadCfg
      case cfgRes of
        Left errs -> do
          if asJson
            then
              writeCliJsonError
                "InvalidS3Config"
                (Aeson.object ["message" .= renderConfigErrors errs])
            else TIO.hPutStrLn stderr (renderConfigErrors errs)
          pure (ExitFailure 2)
        Right cfg -> do
          if asJson
            then
              writeCanonicalJson
                ( Aeson.object
                    [ "bucket" .= cfg.s3Bucket
                    , "driverVersion" .= s3DriverVersion
                    , "endpoint" .= cfg.s3Endpoint
                    , "keyPrefix" .= cfg.s3KeyPrefix
                    , "pathStyle" .= cfg.s3PathStyle
                    , "region" .= cfg.s3Region
                    , "schemaVersion" .= (1 :: Int)
                    , "useSsl" .= cfg.s3UseSsl
                    ]
                )
            else
              TIO.putStrLn
                ( s3DriverVersion
                    <> " endpoint="
                    <> cfg.s3Endpoint
                    <> " region="
                    <> cfg.s3Region
                    <> " bucket="
                    <> cfg.s3Bucket
                    <> " useSsl="
                    <> T.pack (show cfg.s3UseSsl)
                    <> " pathStyle="
                    <> T.pack (show cfg.s3PathStyle)
                    <> maybe "" (" keyPrefix=" <>) cfg.s3KeyPrefix
                )
          pure ExitSuccess

runS3CheckCommand :: IO (Either [ConfigError] S3Config) -> [Text] -> IO ExitCode
runS3CheckCommand loadCfg args =
  case parseFlagJsonOnly args of
    Left usageErr -> do
      let asJson = "--json" `elem` args
      if asJson
        then writeCliJsonError "InvalidUsage" (Aeson.object ["message" .= usageErr])
        else TIO.hPutStrLn stderr usageErr
      pure (ExitFailure 2)
    Right asJson -> do
      cfgRes <- loadCfg
      case cfgRes of
        Left errs -> do
          if asJson
            then
              writeCliJsonError
                "InvalidS3Config"
                (Aeson.object ["message" .= renderConfigErrors errs])
            else TIO.hPutStrLn stderr (renderConfigErrors errs)
          pure (ExitFailure 2)
        Right cfg -> do
          probeRes <- checkS3BucketReachable 10 cfg
          case probeRes of
            Right True -> do
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "bucket" .= cfg.s3Bucket
                        , "bucketExists" .= True
                        , "endpoint" .= cfg.s3Endpoint
                        , "ok" .= True
                        , "region" .= cfg.s3Region
                        , "schemaVersion" .= (1 :: Int)
                        , "useSsl" .= cfg.s3UseSsl
                        ]
                    )
                else
                  TIO.putStrLn
                    ( "S3 bucket check OK: endpoint="
                        <> cfg.s3Endpoint
                        <> " region="
                        <> cfg.s3Region
                        <> " bucket="
                        <> cfg.s3Bucket
                    )
              pure ExitSuccess
            Right False -> do
              let msg = "Bucket does not exist: " <> cfg.s3Bucket
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "bucket" .= cfg.s3Bucket
                        , "bucketExists" .= False
                        , "endpoint" .= cfg.s3Endpoint
                        , "error" .= msg
                        , "ok" .= False
                        , "region" .= cfg.s3Region
                        , "schemaVersion" .= (1 :: Int)
                        , "useSsl" .= cfg.s3UseSsl
                        ]
                    )
                else TIO.hPutStrLn stderr ("S3 bucket check FAILED: " <> msg)
              pure (ExitFailure 1)
            Left errMsg -> do
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "bucket" .= cfg.s3Bucket
                        , "bucketExists" .= False
                        , "endpoint" .= cfg.s3Endpoint
                        , "error" .= errMsg
                        , "ok" .= False
                        , "region" .= cfg.s3Region
                        , "schemaVersion" .= (1 :: Int)
                        , "useSsl" .= cfg.s3UseSsl
                        ]
                    )
                else TIO.hPutStrLn stderr ("S3 bucket check FAILED: " <> errMsg)
              pure (ExitFailure 1)

conditionalS3ExtConfig :: ConfigSource -> Either [ConfigError] ()
conditionalS3ExtConfig src =
  case src.lookupConfigKey "STORAGE_DRIVER" of
    Just (_, raw)
      | T.toLower (T.strip raw) == "s3" -> () <$ parseS3Config src
    _ -> Right ()

mkS3Extension :: IO (Either [ConfigError] S3Config) -> Extension
mkS3Extension loadCfg =
  (emptyExtension "driver-s3")
    { extConfig = conditionalS3ExtConfig
    , extCommands =
        [ CliCommand
            { cmdName = "storage:s3-status"
            , cmdSummary =
                "Print configured S3 endpoint, region, bucket, and TLS flags without exposing credentials"
            , cmdRun = runS3StatusCommand loadCfg
            }
        , CliCommand
            { cmdName = "storage:s3-check"
            , cmdSummary = "Verify S3/MinIO connectivity and bucket reachability within a bounded timeout"
            , cmdRun = runS3CheckCommand loadCfg
            }
        ]
    }

s3Extension :: Extension
s3Extension = mkS3Extension resolveLiveS3Config

s3ExtensionWithConfig :: S3Config -> Extension
s3ExtensionWithConfig cfg = mkS3Extension (pure (Right cfg))
