{-# LANGUAGE CPP #-}

-- | The MD5 checksum of a file's contents, in hex: what names an
-- original in the cache and is kept with every cached file.
--
-- On the server this was pureMD5's, which is Haskell and takes its
-- time over a photograph; cryptohash-md5 is C and gives the same
-- digest.  The client has no use for it and keeps the Haskell one,
-- which needs nothing built from C.

module Data.FileCache.MD5
  ( md5Hex
  ) where

import qualified Data.ByteString.Lazy as BS (ByteString)
import Data.Text (Text)
import qualified Data.Text as T (pack)
#if __GHCJS__ || defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH)
import Data.Digest.Pure.MD5 (md5)
#else
import qualified Crypto.Hash.MD5 as MD5 (hashlazy)
import qualified Data.ByteString as B (unpack)
import Numeric (showHex)
#endif

-- | Thirty-two lower case hex digits.
md5Hex :: BS.ByteString -> Text
#if __GHCJS__ || defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH)
md5Hex = T.pack . show . md5
#else
md5Hex = T.pack . concatMap byte . B.unpack . MD5.hashlazy
  where
    byte b = case showHex b "" of
      [c] -> ['0', c]
      cs -> cs
#endif
