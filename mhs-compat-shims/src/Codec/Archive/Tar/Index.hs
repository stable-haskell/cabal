{-# LANGUAGE CPP #-}

-- | Read a tar entry by block offset.
module Codec.Archive.Tar.Index (FormatError (..), hReadEntry, nextEntryOffset) where

import Codec.Archive.Tar.Entry (Entry (..), EntryContent (..), TarPath (..))
import Codec.Archive.Tar.Internal (FormatError (..), mkContent, parseHeader)
import Control.Exception (throwIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Word (Word32)
#ifdef __MHS__
import Data.Int (Int64)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)
import System.IO (Handle, SeekMode (AbsoluteSeek))
import System.IO.Internal (BFILE, withHandleAny)

foreign import ccall "mhs_handle.h mhs_handle_seek"
  c_handleSeek :: Ptr BFILE -> CInt -> Int64 -> IO CInt

hSeek :: Handle -> SeekMode -> Integer -> IO ()
hSeek h mode off =
  withHandleAny h $ \p ->
    throwErrnoIfMinus1_ "hSeek" $
      c_handleSeek p (fromIntegral (fromEnum mode)) (fromIntegral off)

#else
import System.IO (Handle, SeekMode (AbsoluteSeek), hSeek)
#endif

-- | Read a single entry at the given 512-byte block offset.
--
-- Throws 'FormatError' on parse failure.
hReadEntry :: Handle -> Word32 -> IO Entry
hReadEntry h blockNo = do
  hSeek h AbsoluteSeek (fromIntegral blockNo * 512)
  hdr <- readExactly h 512
  (rawName, size, typeCode, perms, mtime) <- either throwIO return (parseHeader hdr)
  body <- readExactlyChunks h size
  return (Entry (TarPath rawName) (mkContent typeCode (LBS.fromChunks body) size) perms mtime)

-- | The block offset of the entry following the given one.
nextEntryOffset :: Entry -> Word32 -> Word32
nextEntryOffset entry blockNo = blockNo + 1 + contentBlocks
  where
    contentBlocks = fromIntegral ((contentSize + 511) `div` 512)
    contentSize :: Int
    contentSize = case entryContent entry of
      NormalFile content _ -> fromIntegral (LBS.length content)
      OtherEntryType _ content _ -> fromIntegral (LBS.length content)
      Directory -> 0

readExactly :: Handle -> Int -> IO BS.ByteString
readExactly h n = BS.concat <$> readExactlyChunks h n

readExactlyChunks :: Handle -> Int -> IO [BS.ByteString]
readExactlyChunks _ n | n <= 0 = return []
readExactlyChunks h n = do
  chunk <- BS.hGet h n
  if BS.null chunk
    then throwIO (FormatError "short tar archive")
    else (chunk :) <$> readExactlyChunks h (n - BS.length chunk)
