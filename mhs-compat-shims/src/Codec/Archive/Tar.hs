-- | Read and write uncompressed tar archives and invoke the system tar
-- program for directory archives.
module Codec.Archive.Tar
  ( Entry
  , Entries (..)
  , FormatError (..)
  , read
  , foldEntries
  , foldlEntries
  , write
  , extractTarGzFile
  , createTarGzFile
  ) where

import Prelude hiding (read)

import Codec.Archive.Tar.Entry
import Codec.Archive.Tar.Internal (FormatError (..), decodeName, mkContent, parseHeader)
import Control.Exception (bracket, throw, throwIO)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSChar8
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Distribution.Compat.Internal.MhsProcess
  ( CapturedOutputs (..)
  , MhsRedirect (MhsInherit)
  , StagedInput (NoInput)
  , mhsCapture
  , mhsSpawn
  , mhsWait
  , readCapturedText
  )
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, normalise, splitDirectories)

-- | A (possibly partial) sequence of tar entries.
data Entries e
  = Next Entry (Entries e)
  | Done
  | Fail e
  deriving (Show)

-- | Fold over a sequence of entries.
foldEntries :: (Entry -> a -> a) -> a -> (e -> a) -> Entries e -> a
foldEntries next done failure = go
  where
    go (Next e es) = next e (go es)
    go Done = done
    go (Fail e) = failure e

-- | Strict left fold over a sequence of entries. On a malformed entry
-- the partial accumulator is returned together with the error.
foldlEntries :: (a -> Entry -> a) -> a -> Entries e -> Either (e, a) a
foldlEntries f = go
  where
    go acc (Next e es) = go (f acc e) es
    go acc Done = Right acc
    go acc (Fail e) = Left (e, acc)

-- | Read the entries of an uncompressed tar archive, lazily in the
-- spine of the resulting 'Entries' structure.
read :: LBS.ByteString -> Entries FormatError
read = go Nothing
  where
    go _longName bs
      | LBS.null bs = Done
      | isZeroBlock (LBS.take 512 bs) = Done
      | LBS.length bs < 512 = Fail (FormatError "short tar archive")
      | otherwise = case parseHeader (BS.concat (LBS.toChunks (LBS.take 512 bs))) of
          Left err -> Fail err
          Right (rawName, size, typeCode, perms, mtime) ->
            let body = LBS.take (fromIntegral size) (LBS.drop 512 bs)
                rest = dropPadding size (LBS.drop (512 + fromIntegral size) bs)
             in if LBS.length body < fromIntegral size
                  then Fail (FormatError "short tar entry")
                  else case typeCode of
                    -- GNU long name: the body is the path of the next entry.
                    'L' -> go (Just (normaliseLongName body)) rest
                    -- GNU long linkname: irrelevant for reading, skip it.
                    'K' -> go Nothing rest
                    _ ->
                      let name = fromMaybe rawName _longName
                       in Next (Entry (TarPath name) (mkContent typeCode body size) perms mtime) (go Nothing rest)

-- | Skip @size@ bytes of content plus padding to a 512-byte boundary.
dropPadding :: Int -> LBS.ByteString -> LBS.ByteString
dropPadding size bs = LBS.drop (fromIntegral padding) bs
  where
    padding = (512 - size `mod` 512) `mod` 512

normaliseLongName :: LBS.ByteString -> FilePath
normaliseLongName = normalise . decodeName . LBS.toStrict . LBS.takeWhile (/= 0)

isZeroBlock :: LBS.ByteString -> Bool
isZeroBlock = LBS.all (== 0)

-------------------------------------------------------------------------------
-- Pure tar writer
-------------------------------------------------------------------------------

-- | Serialise entries to an uncompressed tar archive, terminated by two
-- zero blocks as usual. Paths that do not fit the ustar name/prefix
-- fields are stored with a GNU longname (@L@) entry, which 'read'
-- understands.
write :: [Entry] -> ByteString
write entries = LBS.concat (map putEntry entries ++ [LBS.replicate 1024 0])

putEntry :: Entry -> ByteString
putEntry entry = LBS.concat (longHeader ++ [hdr, content, pad])
  where
    (typeCode, content) = case entryContent entry of
      NormalFile c _ -> ('0', c)
      Directory -> ('5', LBS.empty)
      OtherEntryType t c _ -> (t, c)
    size = fromIntegral (LBS.length content) :: Int
    rawName = fromTarPath (entryTarPath entry)
    -- Directory entries are stored with a trailing slash.
    -- NOTE: 'last' is NonEmpty-specialised in this Prelude, so compare
    -- the final character via 'drop' instead.
    name = case entryContent entry of
      Directory | not (null rawName) && drop (length rawName - 1) rawName /= "/" -> rawName ++ "/"
      _ -> rawName
    (prefix, shortName, longHeader) = encodeName name
    hdr = LBS.fromStrict (encodeHeader shortName prefix size (entryPermissions entry) (entryTime entry) typeCode)
    pad = LBS.replicate (fromIntegral ((512 - size `mod` 512) `mod` 512)) 0

-- | Split a path for the ustar name/prefix fields, falling back to a GNU
-- longname entry. Returns @(prefix, name, extraHeaders)@.
encodeName :: FilePath -> (BS.ByteString, BS.ByteString, [ByteString])
encodeName path
  | BS.length name <= 100 = (BS.empty, name, [])
  | Just (prefix, base) <- splitUstarName name = (prefix, base, [])
  | otherwise =
      let content = LBS.fromStrict (BS.snoc name 0)
          longSize = BS.length name + 1
          placeholder = BSChar8.pack "././@LongLink"
          hdr = LBS.fromStrict (encodeHeader placeholder BS.empty longSize 0 0 'L')
          pad = LBS.replicate (fromIntegral ((512 - longSize `mod` 512) `mod` 512)) 0
       in (BS.empty, placeholder, [LBS.concat [hdr, content, pad]])
  where
    name = Text.encodeUtf8 (Text.pack path)

-- | Split a long path at a @/@ so that the prefix fits in 155 bytes and
-- the remainder in 100 bytes, preferring the longest such prefix.
splitUstarName :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
splitUstarName name =
  listToMaybe
    [ (BS.take i name, BS.drop (i + 1) name)
    | i <- reverse (BSChar8.elemIndices '/' name)
    , i > 0
    , i <= 155
    , let restLength = BS.length name - i - 1
    , restLength > 0
    , restLength <= 100
    ]

-- | Encode a single 512-byte ustar header block.
encodeHeader :: BS.ByteString -> BS.ByteString -> Int -> Permissions -> EpochTime -> TypeCode -> BS.ByteString
encodeHeader name prefix size perms mtime typeCode =
  BS.concat [BS.take 148 raw, chkField, BS.drop 156 raw]
  where
    raw =
      BS.concat
        [ padField name 100
        , octalField 8 (toInteger perms)
        , octalField 8 0 -- uid
        , octalField 8 0 -- gid
        , octalField 12 (toInteger size)
        , octalField 12 (toInteger mtime)
        , BS.replicate 8 32 -- checksum placeholder
        , BSChar8.singleton typeCode
        , BS.replicate 100 0 -- linkname
        , BSChar8.pack "ustar\0" <> BSChar8.pack "00"
        , BS.replicate 64 0 -- uname, gname
        , octalField 8 0 -- devmajor
        , octalField 8 0 -- devminor
        , padField prefix 155
        , BS.replicate 12 0
        ]
    chk = BS.foldl' (\acc byte -> acc + toInteger byte) 0 raw
    chkField = octalField 7 chk <> BSChar8.singleton ' '

-- | A NUL-padded byte field of the given width.
padField :: BS.ByteString -> Int -> BS.ByteString
padField s w = s <> BS.replicate (w - BS.length s) 0

-- | An octal numeric field of the given width, NUL-terminated.
octalField :: Int -> Integer -> BS.ByteString
octalField w v
  | length s >= w = throw (FormatError "tar numeric field exceeds header width")
  | otherwise = BSChar8.pack (replicate (w - 1 - length s) '0' ++ s ++ "\0")
  where
    s = toOctal v

-- | Render a non-negative number in octal.
toOctal :: Integer -> String
toOctal n
  | n < 0 = throw (FormatError "negative tar numeric field")
  | n == 0 = "0"
  | otherwise = reverse (go n)
  where
    go 0 = []
    go x = "01234567" !! fromIntegral (x `mod` 8) : go (x `div` 8)

-------------------------------------------------------------------------------
-- External @tar@ for packing and unpacking
-------------------------------------------------------------------------------

-- | Unpack a @.tar.gz@ file into a destination directory, checking for
-- tarbombs: every entry must live under the expected subdirectory, and
-- no entry may be absolute or contain @..@.
extractTarGzFile
  :: FilePath
  -- ^ Destination directory
  -> FilePath
  -- ^ Expected subdir (to check for tarbombs)
  -> FilePath
  -- ^ Tarball
  -> IO ()
extractTarGzFile dir expected tar = do
  names <- lines <$> listTar tar
  mapM_ (checkEntry expected) names
  createDirectoryIfMissing True dir
  callTar ["-xzf", tar, "-C", dir]

-- | Create a @.tar.gz@ file from a directory, relative to a base directory.
createTarGzFile
  :: FilePath
  -- ^ Full Tarball path
  -> FilePath
  -- ^ Base directory
  -> FilePath
  -- ^ Directory to archive, relative to base dir
  -> IO ()
createTarGzFile tar base dir =
  callTar ["-czf", tar, "-C", base, dir]

listTar :: FilePath -> IO String
listTar archive =
  bracket
    (mhsCapture "tar" ["-tzf", archive] Nothing Nothing NoInput)
    (capturedRelease . snd)
    ( \(code, captured) -> case code of
        ExitSuccess -> readCapturedText (capturedOutPath captured)
        ExitFailure _ -> readCapturedText (capturedErrPath captured) >>= tarError code
    )

callTar :: [String] -> IO ()
callTar args = do
  child <- mhsSpawn "tar" args Nothing Nothing MhsInherit MhsInherit MhsInherit [] []
  code <- mhsWait child
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> tarError code (unwords args)

tarError :: ExitCode -> String -> IO a
tarError code message = throwIO (userError ("tar: " ++ show code ++ ": " ++ message))

checkEntry :: FilePath -> FilePath -> IO ()
checkEntry expected rawName = do
  let name = stripTrailingSlash (stripDotSlash (normalise rawName))
  when (null name || isAbsolute name || (".." `elem` splitDirectories name)) $
    throwIO (userError ("tar entry is not a safe relative path: " ++ show rawName))
  unless (name == expected || (expected ++ "/") `isPrefixOf` name) $
    throwIO (userError ("tar entry outside expected directory " ++ show expected ++ ": " ++ show rawName))

stripDotSlash :: FilePath -> FilePath
stripDotSlash name
  | "./" `isPrefixOf` name = stripDotSlash (drop 2 name)
  | otherwise = name

stripTrailingSlash :: FilePath -> FilePath
stripTrailingSlash name
  | "/" `isSuffixOf` name && length name > 1 = stripTrailingSlash (take (length name - 1) name)
  | otherwise = name
