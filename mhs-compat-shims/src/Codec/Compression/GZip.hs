-- | Gzip streams via the system gzip program.
module Codec.Compression.GZip (compress, decompress) where

import Control.Exception (bracket, throwIO)
import qualified Data.ByteString as BS
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Distribution.Compat.Internal.MhsProcess
  ( CapturedOutputs (..)
  , StagedInput (BinaryInput)
  , mhsCapture
  , readCapturedText
  )
import System.Exit (ExitCode (..))
import System.IO.Unsafe (unsafePerformIO)

-- | Compress without embedding a file name or timestamp.
compress :: ByteString -> ByteString
compress bytes = unsafePerformIO (runGzip ["-n", "-c"] bytes)
{-# NOINLINE compress #-}

-- | Decompress a gzip stream. Invalid input raises an IO exception when forced.
decompress :: ByteString -> ByteString
decompress bytes = unsafePerformIO (runGzip ["-dc"] bytes)
{-# NOINLINE decompress #-}

runGzip :: [String] -> ByteString -> IO ByteString
runGzip args input =
  bracket
    (mhsCapture "gzip" args Nothing Nothing (BinaryInput input))
    (capturedRelease . snd)
    ( \(code, captured) -> case code of
        ExitSuccess -> LBS.fromStrict <$> BS.readFile (capturedOutPath captured)
        ExitFailure n -> do
          err <- readCapturedText (capturedErrPath captured)
          throwIO $
            userError $
              unwords ("gzip" : args)
                ++ " failed with exit code "
                ++ show n
                ++ (if null err then "" else ": " ++ err)
    )
