-- | The EXIF orientation of a JPEG, read from the head of the file.
--
-- "Data.FileCache.ImageIO" used to ask JuicyPixels for this, which
-- decodes every pixel of the image before it gives up the metadata:
-- half a second and gigabytes of allocation for a photograph, once
-- for each size of each image that was built.  The tag is in the
-- first few kilobytes.

module Data.FileCache.Exif
  ( exifOrientation
  ) where

import Control.Monad (guard)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString.Lazy as BS
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import Data.Word (Word8)

-- | The value of the orientation tag (0x0112) in the first image file
-- directory of a JPEG's EXIF segment, if it has one and it is a
-- SHORT, as the standard says it is: 1 for an image that is already
-- upright, 2 to 8 for the seven ways it can be turned or mirrored.
-- Nothing of the file past its header segments is looked at.
exifOrientation :: BS.ByteString -> Maybe Int
exifOrientation bs = do
  guard (bytes 0 2 bs == [0xFF, 0xD8])
  segments (BS.drop 2 bs)
  where
    segments :: BS.ByteString -> Maybe Int
    segments s =
      case bytes 0 2 s of
        -- Any number of 0xFF may come before a marker.
        [0xFF, 0xFF] -> segments (BS.drop 1 s)
        [0xFF, marker]
          -- The image itself, or the end of it: the header is over.
          | marker == 0xDA || marker == 0xD9 -> Nothing
          -- Markers that stand alone.
          | marker == 0x01 || (marker >= 0xD0 && marker <= 0xD7) -> segments (BS.drop 2 s)
          | otherwise -> do
              [hi, lo] <- Just (bytes 2 2 s)
              let len = fromIntegral hi `shiftL` 8 .|. fromIntegral lo :: Int64
              guard (len >= 2)
              let body = BS.take (len - 2) (BS.drop 4 s)
              case marker == 0xE1 && bytes 0 6 body == [0x45, 0x78, 0x69, 0x66, 0, 0] of
                True -> tiff (BS.drop 6 body)
                False -> segments (BS.drop (2 + len) s)
        _ -> Nothing

    -- The EXIF data is a TIFF file: a byte order, 42, and where the
    -- first directory is.  A directory is a count and that many
    -- twelve byte entries: tag, type, count, value.
    tiff :: BS.ByteString -> Maybe Int
    tiff t = do
      big <- case bytes 0 2 t of
               [0x49, 0x49] -> Just False
               [0x4D, 0x4D] -> Just True
               _ -> Nothing
      let word16 :: Int64 -> Maybe Int
          word16 at = case bytes at 2 t of
            [a, b] | big -> Just (fromIntegral a `shiftL` 8 .|. fromIntegral b)
                   | otherwise -> Just (fromIntegral b `shiftL` 8 .|. fromIntegral a)
            _ -> Nothing
          word32 :: Int64 -> Maybe Int64
          word32 at = case bytes at 4 t of
            [a, b, c, d] | big -> Just (number [a, b, c, d])
                         | otherwise -> Just (number [d, c, b, a])
            _ -> Nothing
          number = foldl (\n x -> n `shiftL` 8 .|. fromIntegral x) 0
      guard . (== 42) =<< word16 2
      directory <- word32 4
      count <- word16 directory
      listToMaybe
        [ value
        | i <- [0 .. fromIntegral count - 1]
        , let entry = directory + 2 + 12 * i
        , word16 entry == Just 0x0112
        , word16 (entry + 2) == Just 3
        , Just value <- [word16 (entry + 8)] ]

    bytes :: Int64 -> Int64 -> BS.ByteString -> [Word8]
    bytes at n = BS.unpack . BS.take n . BS.drop at
