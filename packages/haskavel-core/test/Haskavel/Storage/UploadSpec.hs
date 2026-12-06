module Haskavel.Storage.UploadSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isHexDigit)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Services (
  Storage (..),
  localDiskStorage,
  unObjectKey,
 )
import Haskavel.Storage.Upload (
  ParsedMultipartUpload (..),
  UploadError (..),
  UploadPolicy (..),
  UploadedFile (..),
  canonicalExtensionForMime,
  contentDispositionAttachment,
  defaultAttachmentUploadPolicy,
  generateObjectKey,
  parseStreamingUpload,
  sanitizeOriginalFilename,
  sniffMimeFromHeader,
  validateMimeAndMagic,
 )
import Network.HTTP.Types (hContentType, methodPost)
import Network.Wai qualified as Wai
import Network.Wai.Test (defaultRequest)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

validPngBytes :: ByteString
validPngBytes = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x00, 0x00, 0x00, 0x0D]

validJpegBytes :: ByteString
validJpegBytes = BS.pack [0xFF, 0xD8, 0xFF, 0xE0, 0x00, 0x10, 0x4A, 0x46, 0x49, 0x46]

validWebpBytes :: ByteString
validWebpBytes = "RIFF\x24\x00\x00\x00WEBPVP8 "

validPdfBytes :: ByteString
validPdfBytes = "%PDF-1.7\n1 0 obj\n<<>>\nendobj\n"

buildMultipartRequest ::
  ByteString -> [(ByteString, Maybe (ByteString, ByteString), ByteString)] -> IO Wai.Request
buildMultipartRequest boundary parts = do
  let renderPart (name, mFile, content) =
        "--"
          <> boundary
          <> "\r\n"
          <> case mFile of
            Nothing ->
              "Content-Disposition: form-data; name=\"" <> name <> "\"\r\n\r\n" <> content <> "\r\n"
            Just (fname, mime) ->
              "Content-Disposition: form-data; name=\""
                <> name
                <> "\"; filename=\""
                <> fname
                <> "\"\r\nContent-Type: "
                <> mime
                <> "\r\n\r\n"
                <> content
                <> "\r\n"
      fullBody = BS.concat (map renderPart parts) <> "--" <> boundary <> "--\r\n"
      chunks = splitEvery 64 fullBody
  chunksRef <- newIORef chunks
  let nextChunk =
        atomicModifyIORef' chunksRef $ \xs ->
          case xs of
            [] -> ([], BS.empty)
            (c : cs) -> (cs, c)
  pure $
    Wai.setRequestBodyChunks nextChunk $
      defaultRequest
        { Wai.requestMethod = methodPost
        , Wai.requestHeaders = [(hContentType, "multipart/form-data; boundary=" <> boundary)]
        , Wai.requestBodyLength = Wai.ChunkedBody
        }
  where
    splitEvery n bs
      | BS.null bs = []
      | otherwise = let (h, t) = BS.splitAt n bs in h : splitEvery n t

spec :: Spec
spec = describe "Haskavel.Storage.Upload" $ do
  it
    "ST-05: sanitizes traversal, NUL, and CRLF filenames and builds safe RFC 5987 Content-Disposition"
    $ do
      sanitizeOriginalFilename "../../evil\r\nSet-Cookie: x.png" `shouldBe` "evilSet-Cookie: x.png"
      sanitizeOriginalFilename "C:\\Windows\\System32\\cmd.exe" `shouldBe` "cmd.exe"
      sanitizeOriginalFilename "../../etc/passwd\0.png" `shouldBe` "passwd.png"
      sanitizeOriginalFilename ".env" `shouldBe` "env"
      sanitizeOriginalFilename "..." `shouldBe` "attachment"
      T.length (sanitizeOriginalFilename (T.replicate 300 "x")) `shouldBe` 200

      let hdr = contentDispositionAttachment "../../evil\r\nSet-Cookie: \"x\";.png"
      hdr `shouldSatisfy` BS.isPrefixOf "attachment; filename=\""
      hdr `shouldSatisfy` BS.isInfixOf "filename*=UTF-8''"
      BS.any (\b -> b == 0x0D || b == 0x0A || b == 0x00) hdr `shouldBe` False

      let unicodeHdr = contentDispositionAttachment "report café.pdf"
      unicodeHdr `shouldSatisfy` BS.isInfixOf "filename*=UTF-8''report%20caf%C3%A9.pdf"

  it "sniffs magic bytes for PNG, JPEG, WebP, PDF, and UTF-8 text/plain and rejects spoofs" $ do
    sniffMimeFromHeader validPngBytes `shouldBe` Just "image/png"
    sniffMimeFromHeader validJpegBytes `shouldBe` Just "image/jpeg"
    sniffMimeFromHeader validWebpBytes `shouldBe` Just "image/webp"
    sniffMimeFromHeader validPdfBytes `shouldBe` Just "application/pdf"
    sniffMimeFromHeader (TE.encodeUtf8 "Hello, UTF-8 café!\nLine 2\tOK\r\n")
      `shouldBe` Just "text/plain"
    sniffMimeFromHeader "RIFF\x24\x00\x00\x00WAVEfmt " `shouldBe` Nothing

    let policy = defaultAttachmentUploadPolicy
    validateMimeAndMagic policy "image/png" "a.png" validPngBytes `shouldBe` Right "image/png"
    validateMimeAndMagic policy "image/jpeg; charset=binary" "a.jpg" validJpegBytes
      `shouldBe` Right "image/jpeg"
    validateMimeAndMagic policy "application/octet-stream" "notes.txt" "hello plain text"
      `shouldBe` Right "text/plain"

    -- Disallowed MIME types
    validateMimeAndMagic policy "text/html" "x.html" "<html></html>"
      `shouldBe` Left (UploadDisallowedMime "text/html")
    validateMimeAndMagic policy "image/svg+xml" "x.svg" "<svg></svg>"
      `shouldBe` Left (UploadDisallowedMime "image/svg+xml")
    validateMimeAndMagic policy "application/x-msdownload" "x.exe" "MZ\x90\x00"
      `shouldBe` Left (UploadDisallowedMime "application/x-msdownload")

    -- Spoofed magic bytes
    validateMimeAndMagic policy "image/png" "evil.png" "MZ\x90\x00fake-pe-binary"
      `shouldBe` Left (UploadMimeSpoofed "image/png" "application/x-msdownload")
    validateMimeAndMagic policy "image/png" "xss.png" "<html><script>alert(1)</script></html>"
      `shouldBe` Left (UploadMimeSpoofed "image/png" "text/html")
    validateMimeAndMagic policy "text/plain" "xss.txt" "<html><script>alert(1)</script></html>"
      `shouldBe` Left (UploadMimeSpoofed "text/plain" "text/html")
    validateMimeAndMagic policy "text/plain" "bin.txt" "MZ\x90\x00\x03"
      `shouldBe` Left (UploadMimeSpoofed "text/plain" "application/x-msdownload")

    -- L-09: XML and HTML comment/tag prefixes are never sniffed as text/plain (even when <svg> is past byte 512)
    sniffMimeFromHeader
      (BS.take 512 ("<?xml version=\"1.0\"?>" <> BS8.replicate 600 ' ' <> "<svg></svg>"))
      `shouldBe` Just "application/xml"
    sniffMimeFromHeader "<!-- comment --><script>alert(1)</script>" `shouldBe` Just "text/html"
    sniffMimeFromHeader "<iframe src=\"x\"></iframe>" `shouldBe` Just "text/html"
    sniffMimeFromHeader "<body>hi</body>" `shouldBe` Just "text/html"
    sniffMimeFromHeader "<head><title>x</title></head>" `shouldBe` Just "text/html"

  it "generates CSPRNG object keys using canonical MIME extension only" $ do
    canonicalExtensionForMime "image/png" `shouldBe` Just "png"
    canonicalExtensionForMime "image/jpeg" `shouldBe` Just "jpg"
    canonicalExtensionForMime "image/webp" `shouldBe` Just "webp"
    canonicalExtensionForMime "application/pdf" `shouldBe` Just "pdf"
    canonicalExtensionForMime "text/plain" `shouldBe` Just "txt"
    canonicalExtensionForMime "text/html" `shouldBe` Nothing

    key1 <- generateObjectKey "attachments/42" "image/png"
    key2 <- generateObjectKey "attachments/42" "image/png"
    key1 `shouldSatisfy` (/= key2)
    let t1 = unObjectKey key1
    t1 `shouldSatisfy` T.isPrefixOf "attachments/42/"
    t1 `shouldSatisfy` T.isSuffixOf ".png"
    let hexPart = T.drop (T.length "attachments/42/") (T.dropEnd 4 t1)
    T.length hexPart `shouldBe` 32
    T.all isHexDigit hexPart `shouldBe` True

  it
    "streams valid multipart uploads directly into localDiskStorage and rejects invalid uploads cleanly"
    $ do
      withSystemTempDirectory "lh-upload-spec" $ \rootDir -> do
        storage <- localDiskStorage rootDir
        let policy = defaultAttachmentUploadPolicy {maxFileSizeBytes = 256}
            mkKey = generateObjectKey "attachments/11"

        -- Valid multipart upload
        reqOk <-
          buildMultipartRequest
            "----UploadSpecBoundary"
            [ ("_token", Nothing, "csrf-val")
            , ("attachment", Just ("../../nested/photo.png", "image/png"), validPngBytes)
            ]
        resOk <- parseStreamingUpload storage policy "attachment" mkKey reqOk
        case resOk of
          Left err -> expectationFailure ("Expected Right upload, got: " <> show err)
          Right ParsedMultipartUpload {multipartParams, multipartFile = uf} -> do
            Map.lookup "_token" multipartParams `shouldBe` Just "csrf-val"
            uf.uploadedOriginalFilename `shouldBe` "photo.png"
            uf.uploadedContentType `shouldBe` "image/png"
            uf.uploadedByteSize `shouldBe` fromIntegral (BS.length validPngBytes)
            unObjectKey uf.uploadedObjectKey `shouldSatisfy` T.isPrefixOf "attachments/11/"
            unObjectKey uf.uploadedObjectKey `shouldSatisfy` T.isSuffixOf ".png"
            storage.storageGet uf.uploadedObjectKey >>= (`shouldBe` Right validPngBytes)

        -- Oversized file (> 256 bytes)
        let bigPng = validPngBytes <> BS8.replicate 300 'x'
        reqBig <-
          buildMultipartRequest
            "----UploadSpecBig"
            [("attachment", Just ("big.png", "image/png"), bigPng)]
        resBig <- parseStreamingUpload storage policy "attachment" mkKey reqBig
        case resBig of
          Left (UploadTooLarge obs lim) -> do
            lim `shouldBe` 256
            obs `shouldSatisfy` (> 256)
          other -> expectationFailure ("Expected UploadTooLarge, got: " <> show other)

        -- Spoofed PNG rejected before touching disk
        reqSpoof <-
          buildMultipartRequest
            "----UploadSpecSpoof"
            [("attachment", Just ("evil.png", "image/png"), "MZ\x90\x00not-a-png")]
        resSpoof <- parseStreamingUpload storage policy "attachment" mkKey reqSpoof
        resSpoof `shouldBe` Left (UploadMimeSpoofed "image/png" "application/x-msdownload")

        -- Empty 0-byte file rejected
        reqEmpty <-
          buildMultipartRequest
            "----UploadSpecEmpty"
            [("attachment", Just ("empty.txt", "text/plain"), BS.empty)]
        resEmpty <- parseStreamingUpload storage policy "attachment" mkKey reqEmpty
        resEmpty `shouldBe` Left (UploadMissingFile "attachment")

        -- Multi-file request (> maxFilesPerRequest = 1) rejected
        reqMulti <-
          buildMultipartRequest
            "----UploadSpecMulti"
            [ ("attachment", Just ("one.png", "image/png"), validPngBytes)
            , ("attachment", Just ("two.png", "image/png"), validPngBytes)
            ]
        resMulti <- parseStreamingUpload storage policy "attachment" mkKey reqMulti
        resMulti `shouldBe` Left (UploadTooManyFiles 1)
