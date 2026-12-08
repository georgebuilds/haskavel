module Haskavel.Storage.ImageSpec (spec) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Int (Int64)
import Data.Word (Word8)
import Haskavel.Storage.Image (
  ImageDimensionError (..),
  ImageDimensionLimits (..),
  ImageDimensions (..),
  ImageFormat (..),
  defaultImageDimensionLimits,
  imageFormatMime,
  maxImageHeaderBytes,
  renderImageDimensionError,
  sniffImageDimensions,
  sniffImageDimensionsWith,
 )
import Test.Hspec (Spec, describe, it, shouldBe)

pngSignature :: ByteString
pngSignature = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

png :: Int64 -> Int64 -> ByteString
png width height =
  pngSignature
    <> word32BE 13
    <> "IHDR"
    <> word32BE width
    <> word32BE height
    <> BS.replicate 5 0

jpegWithSof :: Word8 -> Int -> Int -> ByteString
jpegWithSof marker width height =
  BS.pack [0xFF, 0xD8]
    <> BS.pack [0xFF, 0xE0, 0x00, 0x04, 0x00, 0x00]
    <> BS.pack [0xFF, marker, 0x00, 0x11, 0x08]
    <> word16BE (fromIntegral height)
    <> word16BE (fromIntegral width)
    <> BS.replicate 12 0

webpVp8x :: Int -> Int -> ByteString
webpVp8x width height =
  riffHeader
    <> "VP8X"
    <> word32LE 10
    <> BS.replicate 4 0
    <> word24LE (fromIntegral width - 1)
    <> word24LE (fromIntegral height - 1)

webpVp8l :: Int -> Int -> ByteString
webpVp8l width height =
  let bits =
        (fromIntegral width - 1)
          .|. ((fromIntegral height - 1) `shiftL` 14)
   in riffHeader
        <> "VP8L"
        <> word32LE 5
        <> BS.pack [0x2F]
        <> word32LE bits

webpVp8 :: Int -> Int -> ByteString
webpVp8 width height =
  riffHeader
    <> "VP8 "
    <> word32LE 10
    <> BS.pack [0x00, 0x00, 0x00, 0x9D, 0x01, 0x2A]
    <> word16LE (fromIntegral width)
    <> word16LE (fromIntegral height)

riffHeader :: ByteString
riffHeader = "RIFF" <> word32LE 0 <> "WEBP"

word16BE :: Int64 -> ByteString
word16BE value =
  BS.pack
    [ byteAt 8
    , byteAt 0
    ]
  where
    byteAt shift = fromIntegral ((value `shiftR` shift) .&. 0xFF)

word16LE :: Int64 -> ByteString
word16LE value =
  BS.pack
    [ byteAt 0
    , byteAt 8
    ]
  where
    byteAt shift = fromIntegral ((value `shiftR` shift) .&. 0xFF)

word24LE :: Int64 -> ByteString
word24LE value =
  BS.pack
    [ byteAt 0
    , byteAt 8
    , byteAt 16
    ]
  where
    byteAt shift = fromIntegral ((value `shiftR` shift) .&. 0xFF)

word32BE :: Int64 -> ByteString
word32BE value =
  BS.pack
    [ byteAt 24
    , byteAt 16
    , byteAt 8
    , byteAt 0
    ]
  where
    byteAt shift = fromIntegral ((value `shiftR` shift) .&. 0xFF)

word32LE :: Int64 -> ByteString
word32LE value =
  BS.pack
    [ byteAt 0
    , byteAt 8
    , byteAt 16
    , byteAt 24
    ]
  where
    byteAt shift = fromIntegral ((value `shiftR` shift) .&. 0xFF)

spec :: Spec
spec = describe "Haskavel.Storage.Image (IM-01..IM-16)" $ do
  it "reads PNG IHDR dimensions" $ do
    sniffImageDimensions (png 1 1)
      `shouldBe` Right (ImageDimensions ImagePng 1 1)
    sniffImageDimensions (png 1920 1080)
      `shouldBe` Right (ImageDimensions ImagePng 1920 1080)

  it "rejects truncated or malformed PNG headers" $ do
    sniffImageDimensions (BS.take 23 (png 10 10))
      `shouldBe` Left (ImageDimensionTruncated "image/png" "truncated IHDR")
    sniffImageDimensions (pngSignature <> word32BE 12 <> "IHDR" <> word32BE 10 <> word32BE 10)
      `shouldBe` Left (ImageDimensionInvalid "image/png" "IHDR length must be 13 bytes")
    sniffImageDimensions
      (pngSignature <> word32BE 13 <> "JHDR" <> word32BE 10 <> word32BE 10 <> BS.replicate 5 0)
      `shouldBe` Left (ImageDimensionInvalid "image/png" "IHDR is missing")
    sniffImageDimensions (png 0 10)
      `shouldBe` Left (ImageDimensionInvalid "image/png" "width and height must both be positive")

  it "reads JPEG SOF0, SOF1, and SOF2 dimensions while skipping APP segments" $ do
    sniffImageDimensions (jpegWithSof 0xC0 640 480)
      `shouldBe` Right (ImageDimensions ImageJpeg 640 480)
    sniffImageDimensions (jpegWithSof 0xC1 1024 768)
      `shouldBe` Right (ImageDimensions ImageJpeg 1024 768)
    sniffImageDimensions (jpegWithSof 0xC2 300 200)
      `shouldBe` Right (ImageDimensions ImageJpeg 300 200)

  it "rejects JPEG streams without a supported SOF or with truncated segments" $ do
    sniffImageDimensions (BS.pack [0xFF, 0xD8, 0xFF, 0xDA])
      `shouldBe` Left (ImageDimensionInvalid "image/jpeg" "scan started before a supported SOF")
    sniffImageDimensions (BS.pack [0xFF, 0xD8, 0xFF, 0xC0, 0x00, 0x11, 0x08])
      `shouldBe` Left (ImageDimensionTruncated "image/jpeg" "truncated SOF segment")
    sniffImageDimensions (BS.pack [0xFF, 0xD8, 0xFF, 0xE0, 0x00])
      `shouldBe` Left (ImageDimensionTruncated "image/jpeg" "truncated segment length")

  it "reads WebP VP8X, VP8L, and VP8 lossy dimensions" $ do
    sniffImageDimensions (webpVp8x 800 600)
      `shouldBe` Right (ImageDimensions ImageWebp 800 600)
    sniffImageDimensions (webpVp8l 64 32)
      `shouldBe` Right (ImageDimensions ImageWebp 64 32)
    sniffImageDimensions (webpVp8 320 240)
      `shouldBe` Right (ImageDimensions ImageWebp 320 240)

  it "skips unknown WebP chunks with RIFF padding" $ do
    let withJunk =
          riffHeader
            <> "JUNK"
            <> word32LE 5
            <> BS8.pack "abcde"
            <> BS.pack [0]
            <> "VP8X"
            <> word32LE 10
            <> BS.replicate 4 0
            <> word24LE 799
            <> word24LE 599
    sniffImageDimensions withJunk
      `shouldBe` Right (ImageDimensions ImageWebp 800 600)

  it "rejects truncated WebP chunks and invalid signatures" $ do
    sniffImageDimensions (riffHeader <> "VP8L" <> word32LE 5 <> BS.replicate 5 0)
      `shouldBe` Left (ImageDimensionInvalid "image/webp" "VP8L signature is missing")
    sniffImageDimensions (riffHeader <> "VP8 ")
      `shouldBe` Left (ImageDimensionInvalid "image/webp" "missing VP8, VP8L, or VP8X chunk")
    sniffImageDimensions (riffHeader <> "VP8X" <> word32LE 10 <> BS.replicate 4 0)
      `shouldBe` Left (ImageDimensionTruncated "image/webp" "truncated VP8X canvas")
    sniffImageDimensions (riffHeader <> "JUNK" <> word32LE 0xFFFFFFFF <> BS.replicate 4 0)
      `shouldBe` Left (ImageDimensionTruncated "image/webp" "truncated chunk before image dimensions")

  it "rejects empty and unsupported payloads" $ do
    sniffImageDimensions BS.empty `shouldBe` Left ImageDimensionEmpty
    sniffImageDimensions "GIF89a\x01\x00\x01\x00" `shouldBe` Left ImageDimensionUnsupported

  it "enforces the default 8192-pixel cap" $ do
    sniffImageDimensions (png 8192 8192)
      `shouldBe` Right (ImageDimensions ImagePng 8192 8192)
    sniffImageDimensions (png 8193 100)
      `shouldBe` Left (ImageDimensionExceeded "image/png" 8193 100 8192 8192)
    sniffImageDimensions (webpVp8x 9000 100)
      `shouldBe` Left (ImageDimensionExceeded "image/webp" 9000 100 8192 8192)

  it "honours custom caps and rejects invalid limits" $ do
    let limits = ImageDimensionLimits {maxImageWidth = 100, maxImageHeight = 50}
    sniffImageDimensionsWith limits (png 100 50)
      `shouldBe` Right (ImageDimensions ImagePng 100 50)
    sniffImageDimensionsWith limits (png 101 50)
      `shouldBe` Left (ImageDimensionExceeded "image/png" 101 50 100 50)
    sniffImageDimensionsWith limits {maxImageHeight = 0} (png 1 1)
      `shouldBe` Left ImageDimensionLimitsInvalid

  it "reports a bounded header window and stable MIME values" $ do
    maxImageHeaderBytes `shouldBe` 65_536
    imageFormatMime ImagePng `shouldBe` "image/png"
    imageFormatMime ImageJpeg `shouldBe` "image/jpeg"
    imageFormatMime ImageWebp `shouldBe` "image/webp"
    defaultImageDimensionLimits
      `shouldBe` ImageDimensionLimits {maxImageWidth = 8192, maxImageHeight = 8192}

  it "renders actionable non-secret error messages" $ do
    renderImageDimensionError ImageDimensionEmpty
      `shouldBe` "Uploaded image is empty."
    renderImageDimensionError (ImageDimensionTruncated "image/png" "truncated IHDR")
      `shouldBe` "The image/png header is truncated (truncated IHDR)."
    renderImageDimensionError (ImageDimensionExceeded "image/png" 9000 1 8192 8192)
      `shouldBe` "The image/png dimensions 9000x1 exceed the maximum allowed 8192x8192 pixels."
