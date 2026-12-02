{-# LANGUAGE ForeignFunctionInterface #-}

module GHC.Fingerprint (Fingerprint (..), fingerprintData, fingerprintString) where

import Control.Exception (bracket)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.Word (Word64, Word8)
import Foreign.Marshal.Array (allocaArray, withArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekElemOff, poke)
import Numeric (showHex)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import System.IO.Error (catchIOError)
import System.IO.MD5 (MD5CheckSum, md5File)
import System.IO.Unsafe (unsafePerformIO)

data Fingerprint = Fingerprint !Word64 !Word64 deriving (Eq, Ord)

instance Show Fingerprint where
  show (Fingerprint a b) = hex a ++ hex b
    where
      hex w = let digits = showHex w "" in replicate (16 - length digits) '0' ++ digits

foreign import ccall "md5Array" c_md5Array :: Ptr Word8 -> Ptr Word64 -> Int -> IO ()

fingerprintData :: Ptr Word8 -> Int -> IO Fingerprint
fingerprintData ptr len = hashBuffer `catchIOError` \_ -> BS.pack <$> mapM (peekElemOff ptr) [0 .. len - 1] >>= md5TempFile
  where
    hashBuffer = allocaArray 2 $ \out -> do
      c_md5Array ptr out len
      fromDigestBytes <$> mapM (peekElemOff (castPtr out)) [0 .. 15]

-- | Fallback: spill the input to a temporary file and hash the file with
-- the runtime's file hashing ('System.IO.MD5.md5File').
md5TempFile :: BS.ByteString -> IO Fingerprint
md5TempFile bs = do
  tmpdir <- getTemporaryDirectory
  bracket
    (openTempFile tmpdir "cabal-md5")
    (\(path, h) -> (hClose h `catchIOError` \_ -> pure ()) >> removeFile path)
    ( \(path, h) -> do
        BS.hPut h bs
        hClose h
        mcs <- md5File path
        case mcs of
          Nothing -> ioError (userError "GHC.Fingerprint.fingerprintData: md5File failed")
          Just cs -> checksumToFingerprint cs
    )

-- | Convert a runtime checksum to a 'Fingerprint' by reading out its 16
-- digest bytes in order.
checksumToFingerprint :: MD5CheckSum -> IO Fingerprint
checksumToFingerprint cs =
  allocaArray 16 $ \out -> do
    poke (castPtr out) cs
    fromDigestBytes <$> mapM (peekElemOff out) [0 .. 15]

-- | Split 16 digest bytes into two big-endian words, matching the word
-- order 'GHC.Fingerprint' exposes through 'showMD5'.
fromDigestBytes :: [Word8] -> Fingerprint
fromDigestBytes ws =
  case splitAt 8 ws of
    (hi, lo) -> Fingerprint (fromBE hi) (fromBE lo)
  where
    fromBE = foldl (\a b -> a * 256 + fromIntegral b) 0

fingerprintString :: String -> Fingerprint
fingerprintString str = unsafePerformIO (withArray bytes (\ptr -> fingerprintData ptr (length bytes)))
  where
    bytes = concatMap w32be str
    w32be c = [byte 24, byte 16, byte 8, byte 0]
      where
        byte s = fromIntegral ((ord c `shiftR` s) .&. 0xff)
