{-# LANGUAGE CPP #-}

-- | Lazy byte strings with file I/O compatible with MicroHs.
module Distribution.Client.Compat.ByteString.Lazy
  ( module Lazy
  , hGetContents
  , readFile
  ) where

import Data.ByteString.Lazy as Lazy hiding (hGetContents, readFile)
import Prelude hiding (readFile)
#ifdef __MHS__
import qualified Data.ByteString as Strict
#else
import Data.ByteString.Lazy (hGetContents, readFile)
#endif

#ifdef __MHS__
import System.IO (Handle)

-- The MicroHs lazy reader calls the unimplemented strict hGetSome.
-- Its strict reader uses binary I/O and closes the handle at EOF.
hGetContents :: Handle -> IO ByteString
hGetContents handle = fromStrict <$> Strict.hGetContents handle

readFile :: FilePath -> IO ByteString
readFile path = fromStrict <$> Strict.readFile path
#endif
