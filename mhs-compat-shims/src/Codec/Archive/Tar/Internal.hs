{-# LANGUAGE CPP #-}

-- | Shared tar header parser.
module Codec.Archive.Tar.Internal (FormatError (..), decodeName, parseHeader, mkContent) where

import Codec.Archive.Tar.Entry (EntryContent (..), EpochTime, Permissions, TypeCode)
import Control.Exception (Exception)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSChar8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (digitToInt)
import qualified Data.Text as Text
#ifdef __MHS__
import qualified Data.Text.Encoding.Error as Text (decodeUtf8With)
#else
import qualified Data.Text.Encoding as Text (decodeUtf8With)
#endif
import Data.Text.Encoding.Error (lenientDecode)
import System.FilePath ((</>))

-- | Failure to parse a tar archive.
data FormatError = FormatError String
  deriving (Show)

instance Exception FormatError

mkContent :: TypeCode -> LBS.ByteString -> Int -> EntryContent
mkContent typeCode body size
  | typeCode == '0' || typeCode == '\0' = NormalFile body size
  | typeCode == '5' = Directory
  | otherwise = OtherEntryType typeCode body size

decodeName :: BS.ByteString -> FilePath
decodeName = Text.unpack . Text.decodeUtf8With lenientDecode

-- | Parse a 512-byte ustar header block into
-- (path, size, type code, permissions, modification time).
parseHeader :: BS.ByteString -> Either FormatError (FilePath, Int, TypeCode, Permissions, EpochTime)
parseHeader blk
  | BS.length blk < 512 = Left (FormatError "short tar header")
  | otherwise = do
      size <- parseNumberField blk 124 12
      mode <- parseNumberField blk 100 8
      mtime <- parseNumberField blk 136 12
      let name = fieldString 0 100
          prefix = fieldString 345 155
          typeCode = if BS.index blk 156 == 0 then '\0' else BSChar8.index blk 156
          path
            | null prefix = name
            | otherwise = prefix </> name
      return (path, size, typeCode, mode `mod` 4096, fromIntegral mtime)
  where
    fieldString off len =
      decodeName (BS.takeWhile (/= 0) (BS.take len (BS.drop off blk)))

-- | Parse an octal (or base-256) numeric header field.
parseNumberField :: BS.ByteString -> Int -> Int -> Either FormatError Int
parseNumberField blk off len = parseField (BS.take len (BS.drop off blk))
  where
    parseField raw
      | BS.null raw = Right 0
      | BS.head raw >= 0x80 = Right (base256 (BS.tail raw))
      | otherwise =
          let s = filter (/= ' ') (BSChar8.unpack (BS.takeWhile (/= 0) raw))
           in if null s
                then Right 0
                else
                  if all (`elem` ("01234567" :: String)) s
                    then Right (foldl (\a c -> a * 8 + digitToInt c) 0 s)
                    else Left (FormatError "bad tar numeric field")

base256 :: BS.ByteString -> Int
base256 = BS.foldl' (\a b -> a * 256 + fromIntegral b) 0
