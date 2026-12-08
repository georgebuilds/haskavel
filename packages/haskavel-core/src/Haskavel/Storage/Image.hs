{- |
Module      : Haskavel.Storage.Image
Description : Decoder-free PNG, JPEG, and WebP dimension sniffing for upload safety.
License     : MIT

Reads image dimensions directly from PNG @IHDR@, JPEG @SOF0@/@SOF1@/@SOF2@,
and WebP @VP8 @ / @VP8L@ / @VP8X@ headers without decoding pixels or linking
image codecs. Upload pipelines can reject oversized, truncated, or malformed
images before any bytes reach durable storage.
-}
module Haskavel.Storage.Image (
  ImageFormat (..),
  imageFormatMime,
  ImageDimensions (..),
  ImageDimensionLimits (..),
  defaultImageDimensionLimits,
  ImageDimensionError (..),
  renderImageDimensionError,
  maxImageHeaderBytes,
  sniffImageDimensions,
  sniffImageDimensionsWith,
) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T

-- | Supported decoder-free image formats.
data ImageFormat
  = ImagePng
  | ImageJpeg
  | ImageWebp
  deriving stock (Eq, Show)

-- | Canonical MIME type for a supported image format.
imageFormatMime :: ImageFormat -> Text
imageFormatMime format =
  case format of
    ImagePng -> "image/png"
    ImageJpeg -> "image/jpeg"
    ImageWebp -> "image/webp"

-- | Decoded image dimensions in pixels.
data ImageDimensions = ImageDimensions
  { imageDimensionsFormat :: !ImageFormat
  , imageDimensionsWidth :: !Int
  , imageDimensionsHeight :: !Int
  }
  deriving stock (Eq, Show)

-- | Decode-safety caps enforced before an image reaches the media pipeline.
data ImageDimensionLimits = ImageDimensionLimits
  { maxImageWidth :: !Int
  , maxImageHeight :: !Int
  }
  deriving stock (Eq, Show)

-- | 8192 by 8192 pixels, matching common decode-safety ceilings.
defaultImageDimensionLimits :: ImageDimensionLimits
defaultImageDimensionLimits =
  ImageDimensionLimits
    { maxImageWidth = 8_192
    , maxImageHeight = 8_192
    }

-- | Maximum prefix bytes required to locate any supported dimension header.
maxImageHeaderBytes :: Int
maxImageHeaderBytes = 65_536

-- | Structured dimension-sniffing failures.
data ImageDimensionError
  = ImageDimensionEmpty
  | ImageDimensionUnsupported
  | ImageDimensionTruncated !Text !Text
  | ImageDimensionInvalid !Text !Text
  | ImageDimensionLimitsInvalid
  | ImageDimensionExceeded !Text !Int64 !Int64 !Int !Int
  deriving stock (Eq, Show)

-- | Human-readable error text suitable for validation messages.
renderImageDimensionError :: ImageDimensionError -> Text
renderImageDimensionError err =
  case err of
    ImageDimensionEmpty -> "Uploaded image is empty."
    ImageDimensionUnsupported ->
      "Expected a PNG, JPEG, or WebP image header."
    ImageDimensionTruncated format reason ->
      "The " <> format <> " header is truncated (" <> reason <> ")."
    ImageDimensionInvalid format reason ->
      "The " <> format <> " header is invalid (" <> reason <> ")."
    ImageDimensionLimitsInvalid ->
      "Image dimension limits must both be positive."
    ImageDimensionExceeded format width height maxWidth maxHeight ->
      "The "
        <> format
        <> " dimensions "
        <> T.pack (show width)
        <> "x"
        <> T.pack (show height)
        <> " exceed the maximum allowed "
        <> T.pack (show maxWidth)
        <> "x"
        <> T.pack (show maxHeight)
        <> " pixels."

-- | Reads dimensions with the default 8192 by 8192 pixel cap.
sniffImageDimensions :: ByteString -> Either ImageDimensionError ImageDimensions
sniffImageDimensions = sniffImageDimensionsWith defaultImageDimensionLimits

{- | Reads dimensions with caller-supplied caps. The input only needs to include
the complete dimension-bearing header, not the pixel data.
-}
sniffImageDimensionsWith ::
  ImageDimensionLimits ->
  ByteString ->
  Either ImageDimensionError ImageDimensions
sniffImageDimensionsWith limits raw
  | limits.maxImageWidth < 1 || limits.maxImageHeight < 1 =
      Left ImageDimensionLimitsInvalid
  | BS.null raw = Left ImageDimensionEmpty
  | otherwise =
      case detectImageFormat raw of
        Nothing -> Left ImageDimensionUnsupported
        Just format ->
          parseForFormat format raw >>= enforceLimitsWith limits format

detectImageFormat :: ByteString -> Maybe ImageFormat
detectImageFormat raw
  | pngSignature `BS.isPrefixOf` raw = Just ImagePng
  | BS.pack [0xFF, 0xD8] `BS.isPrefixOf` raw = Just ImageJpeg
  | BS.length raw >= 12
      && BS.take 4 raw == "RIFF"
      && BS.take 4 (BS.drop 8 raw) == "WEBP" =
      Just ImageWebp
  | otherwise = Nothing

parseForFormat :: ImageFormat -> ByteString -> Either ImageDimensionError (Int64, Int64)
parseForFormat format raw =
  case format of
    ImagePng -> parsePng raw
    ImageJpeg -> parseJpeg raw
    ImageWebp -> parseWebp raw

enforceLimitsWith ::
  ImageDimensionLimits ->
  ImageFormat ->
  (Int64, Int64) ->
  Either ImageDimensionError ImageDimensions
enforceLimitsWith limits format (width, height)
  | width < 1 || height < 1 =
      Left (ImageDimensionInvalid mime "width and height must both be positive")
  | width > fromIntegral limits.maxImageWidth
      || height > fromIntegral limits.maxImageHeight =
      Left
        ( ImageDimensionExceeded
            mime
            width
            height
            limits.maxImageWidth
            limits.maxImageHeight
        )
  | width > fromIntegral (maxBound :: Int) || height > fromIntegral (maxBound :: Int) =
      Left (ImageDimensionInvalid mime "dimensions exceed the platform Int range")
  | otherwise =
      Right
        ImageDimensions
          { imageDimensionsFormat = format
          , imageDimensionsWidth = fromIntegral width
          , imageDimensionsHeight = fromIntegral height
          }
  where
    mime = imageFormatMime format

pngSignature :: ByteString
pngSignature = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

parsePng :: ByteString -> Either ImageDimensionError (Int64, Int64)
parsePng raw
  | BS.length raw < 24 = truncated "image/png" "truncated IHDR"
  | u32BE raw 8 /= 13 = invalid "image/png" "IHDR length must be 13 bytes"
  | BS.take 4 (BS.drop 12 raw) /= "IHDR" = invalid "image/png" "IHDR is missing"
  | otherwise = Right (u32BE raw 16, u32BE raw 20)

parseJpeg :: ByteString -> Either ImageDimensionError (Int64, Int64)
parseJpeg raw
  | BS.length raw < 2 = truncated "image/jpeg" "missing SOI signature"
  | otherwise = scan 2
  where
    len = BS.length raw
    scan pos
      | pos >= len = invalid "image/jpeg" "missing SOF0, SOF1, or SOF2"
      | BS.index raw pos /= 0xFF = invalid "image/jpeg" "expected a JPEG marker"
      | otherwise =
          let markerPos = skipFill (pos + 1)
           in if markerPos >= len
                then truncated "image/jpeg" "truncated JPEG marker"
                else
                  let marker = BS.index raw markerPos
                      segment = markerPos + 1
                   in case marker of
                        0xD8 -> scan segment
                        0x01 -> scan segment
                        m
                          | m >= 0xD0 && m <= 0xD7 -> scan segment
                        0xD9 -> invalid "image/jpeg" "end of image before a supported SOF"
                        0xDA -> invalid "image/jpeg" "scan started before a supported SOF"
                        0xC0 -> parseSof segment
                        0xC1 -> parseSof segment
                        0xC2 -> parseSof segment
                        0x00 -> invalid "image/jpeg" "unexpected stuffed byte outside scan data"
                        _ -> skipSegment segment

    skipFill i
      | i < len && BS.index raw i == 0xFF = skipFill (i + 1)
      | otherwise = i

    skipSegment segment
      | segment + 2 > len = truncated "image/jpeg" "truncated segment length"
      | otherwise =
          let segmentLen = u16BE raw segment
           in if segmentLen < 2
                then invalid "image/jpeg" "segment length is smaller than 2"
                else
                  if segment + fromIntegral segmentLen > len
                    then truncated "image/jpeg" "truncated segment before SOF"
                    else scan (segment + fromIntegral segmentLen)

    parseSof segment
      | segment + 2 > len = truncated "image/jpeg" "truncated SOF segment length"
      | otherwise =
          let segmentLen = u16BE raw segment
           in if segmentLen < 7
                then invalid "image/jpeg" "SOF segment is shorter than 7 bytes"
                else
                  if segment + fromIntegral segmentLen > len
                    then truncated "image/jpeg" "truncated SOF segment"
                    else Right (u16BE raw (segment + 5), u16BE raw (segment + 3))

parseWebp :: ByteString -> Either ImageDimensionError (Int64, Int64)
parseWebp raw
  | BS.length raw < 12 = truncated "image/webp" "truncated RIFF header"
  | otherwise = scan 12
  where
    len = BS.length raw
    scan pos
      | pos + 8 > len = invalid "image/webp" "missing VP8, VP8L, or VP8X chunk"
      | otherwise =
          let chunkSize = u32LE raw (pos + 4)
              dataPos = pos + 8
              chunkType = BS.take 4 (BS.drop pos raw)
           in case chunkType of
                "VP8 " -> parseLossy dataPos chunkSize
                "VP8L" -> parseLossless dataPos chunkSize
                "VP8X" -> parseExtended dataPos chunkSize
                _ ->
                  if chunkSize > fromIntegral (maxBound :: Int)
                    then invalid "image/webp" "chunk is too large"
                    else
                      if chunkSize > fromIntegral (len - dataPos)
                        then truncated "image/webp" "truncated chunk before image dimensions"
                        else
                          let padding = if odd chunkSize then 1 else 0
                           in scan (dataPos + fromIntegral chunkSize + padding)

    parseLossy dataPos chunkSize
      | chunkSize < 10 || dataPos + 10 > len =
          truncated "image/webp" "truncated VP8 frame header"
      | BS.index raw dataPos .&. 1 /= 0 =
          invalid "image/webp" "VP8 key-frame start code is missing"
      | BS.take 3 (BS.drop (dataPos + 3) raw) /= BS.pack [0x9D, 0x01, 0x2A] =
          invalid "image/webp" "VP8 key-frame start code is missing"
      | otherwise =
          Right
            ( u16LE raw (dataPos + 6) .&. 0x3FFF
            , u16LE raw (dataPos + 8) .&. 0x3FFF
            )

    parseLossless dataPos chunkSize
      | chunkSize < 5 || dataPos + 5 > len =
          truncated "image/webp" "truncated VP8L header"
      | BS.index raw dataPos /= 0x2F =
          invalid "image/webp" "VP8L signature is missing"
      | otherwise =
          let bits = u32LE raw (dataPos + 1)
              width = (bits .&. 0x3FFF) + 1
              height = ((bits `shiftR` 14) .&. 0x3FFF) + 1
           in Right (width, height)

    parseExtended dataPos chunkSize
      | chunkSize < 10 || dataPos + 10 > len =
          truncated "image/webp" "truncated VP8X canvas"
      | otherwise =
          Right
            ( u24LE raw (dataPos + 4) + 1
            , u24LE raw (dataPos + 7) + 1
            )

truncated :: Text -> Text -> Either ImageDimensionError a
truncated format reason = Left (ImageDimensionTruncated format reason)

invalid :: Text -> Text -> Either ImageDimensionError a
invalid format reason = Left (ImageDimensionInvalid format reason)

u16BE :: ByteString -> Int -> Int64
u16BE raw pos =
  fromIntegral (BS.index raw pos) `shiftL` 8
    .|. fromIntegral (BS.index raw (pos + 1))

u16LE :: ByteString -> Int -> Int64
u16LE raw pos =
  fromIntegral (BS.index raw pos)
    .|. fromIntegral (BS.index raw (pos + 1)) `shiftL` 8

u24LE :: ByteString -> Int -> Int64
u24LE raw pos =
  fromIntegral (BS.index raw pos)
    .|. fromIntegral (BS.index raw (pos + 1)) `shiftL` 8
    .|. fromIntegral (BS.index raw (pos + 2)) `shiftL` 16

u32BE :: ByteString -> Int -> Int64
u32BE raw pos =
  fromIntegral (BS.index raw pos) `shiftL` 24
    .|. fromIntegral (BS.index raw (pos + 1)) `shiftL` 16
    .|. fromIntegral (BS.index raw (pos + 2)) `shiftL` 8
    .|. fromIntegral (BS.index raw (pos + 3))

u32LE :: ByteString -> Int -> Int64
u32LE raw pos =
  fromIntegral (BS.index raw pos)
    .|. fromIntegral (BS.index raw (pos + 1)) `shiftL` 8
    .|. fromIntegral (BS.index raw (pos + 2)) `shiftL` 16
    .|. fromIntegral (BS.index raw (pos + 3)) `shiftL` 24
