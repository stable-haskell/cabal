-- | SHA256 through the platform crypto library.
module Crypto.Hash.SHA256 (hash, hashlazy) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Foreign.C.Types (CSize (..), CUChar)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import System.IO.Unsafe (unsafePerformIO)

foreign import ccall "mhs_sha256.h cabal_sha256" c_SHA256 :: Ptr CUChar -> CSize -> Ptr CUChar -> IO (Ptr CUChar)

hashlazy :: LBS.ByteString -> BS.ByteString
hashlazy = hash . LBS.toStrict

sha256DigestSize :: Int
sha256DigestSize = 32

-- | One-shot SHA256 over a strict 'BS.ByteString', via the statically
-- linked system libcrypto (see the 'foreign import' above).
hash :: BS.ByteString -> BS.ByteString
hash input = unsafePerformIO $
  BS.useAsCStringLen input $ \(ptr, len) ->
    allocaBytes sha256DigestSize $ \out -> do
      result <- c_SHA256 (castPtr ptr) (fromIntegral len) (castPtr out)
      if result == nullPtr
        then ioError (userError "SHA256 failed")
        else BS.packCStringLen (castPtr out, sha256DigestSize)
{-# NOINLINE hash #-}
