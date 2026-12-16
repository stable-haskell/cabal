{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry (entryTime)
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Exception (evaluate, try)
import Control.Monad (unless)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Binary qualified as Binary
import Data.Binary.Get qualified as Get
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as LBS
import Data.List (isInfixOf)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LazyText
import GHC.Clock qualified as Clock
import GHC.Environment qualified as Env
import Hackage.Security.Client qualified as Sec
import Network.URI qualified as URI

check :: String -> Bool -> IO ()
check name passed = unless passed (fail name)

main :: IO ()
main = do
  testBinary
  testTar
  testGzip
  testClock
  testEnvironment
  testURI
  check "SHA256 of abc" $
    Base16.encode (SHA256.hashlazy "abc")
      == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  unsupported <- try (Sec.withUnsupportedRepository (\_ -> pure ()))
  case unsupported of
    Left err -> check "secure repositories fail with a diagnostic" (Sec.unsupportedRepositoryMessage `isInfixOf` show (err :: IOError))
    Right () -> fail "secure repository callback succeeded"
  putStrLn "compatibility tests passed"

testBinary :: IO ()
testBinary = do
  let input = LBS.pack [1, 2, 3, 4]
      exact = do
        Get.skip 1
        inner <- Get.isolate 2 (Get.bytesRead <* Get.skip 2)
        outer <- Get.bytesRead
        pure (inner, outer)
  case Get.runGetOrFail exact input of
    Right (rest, 3, (0, 3)) -> check "isolate remainder" (rest == LBS.pack [4])
    _ -> fail "isolate offset"
  case Get.runGetOrFail (Get.skip 1 >> Get.isolate 2 Get.getWord8) input of
    Left (rest, 2, _) -> check "isolate failure remainder" (rest == LBS.pack [3, 4])
    _ -> fail "isolate accepted underconsumption"
  let invalidUtf8 = Binary.encode (BS.pack [0xc0, 0x80])
  case Get.runGetOrFail (Binary.get :: Get.Get Text.Text) invalidUtf8 of
    Left _ -> pure ()
    Right _ -> fail "strict Text accepted invalid UTF-8"
  case Get.runGetOrFail (Binary.get :: Get.Get LazyText.Text) invalidUtf8 of
    Left _ -> pure ()
    Right _ -> fail "lazy Text accepted invalid UTF-8"

testTar :: IO ()
testTar = do
  let paths = ["pkg/λ.txt", replicate 50 'λ' ++ "/λ.txt", "pkg/" ++ replicate 60 'λ']
  entries <- mapM (fmap (`Tar.fileEntry` "payload") . either fail pure . Tar.toTarPath False) paths
  let archive = Tar.write entries
      decoded = Tar.foldEntries (:) [] (error . show) (Tar.read archive)
  check "tar preserves UTF-8 paths" (map Tar.entryPath decoded == paths)
  check "tar preserves entry permissions" (map Tar.entryPermissions decoded == map Tar.entryPermissions entries)
  case decoded of
    first : _ -> do
      let header = LBS.take 512 archive
          storedChecksum = LBS.take 6 (LBS.drop 148 header)
          checksum = LBS.foldl' (\acc b -> acc + fromIntegral b) (8 * 32) (LBS.take 148 header <> LBS.drop 156 header)
          fromOctal = LBS.foldl' (\acc digit -> acc * 8 + fromIntegral digit - 48) (0 :: Int)
      check "tar checksum uses UTF-8 header bytes" (fromOctal storedChecksum == checksum)
      negative <- try (evaluate (LBS.length (Tar.write [first{entryTime = -1}])))
      case negative of
        Left (_ :: Tar.FormatError) -> pure ()
        Right _ -> fail "tar accepted negative modification time"
    [] -> fail "tar returned no entries"

testGzip :: IO ()
testGzip = do
  let input = LBS.pack [0 .. 255]
      compressed = GZip.compress input
  check "gzip round-trips all byte values" (GZip.decompress compressed == input)
  result <- try (evaluate (LBS.length (GZip.decompress (LBS.take 12 compressed))))
  case result of
    Left (_ :: IOError) -> pure ()
    Right _ -> fail "gzip accepted a truncated stream"

testClock :: IO ()
testClock = do
  t <- Clock.getMonotonicTime
  check "monotonic clock is non-negative" (t >= 0)

testEnvironment :: IO ()
testEnvironment = do
  args <- Env.getFullArgs
  check "full args is a list" (length args >= 0)

testURI :: IO ()
testURI = do
  let url = "http://user:secret@example.com:8080/path?q=1#frag"
  case URI.parseURI url of
    Nothing -> fail "URI parses"
    Just uri -> do
      -- Show redacts the password like upstream network-uri.
      check "Show URI redacts password" $
        show uri == "http://user:...@example.com:8080/path?q=1#frag"
      -- uriToString id preserves credentials (real fetch path).
      check "uriToString id preserves userinfo" $
        URI.uriToString id uri "" == url
      -- The callback transforms userinfo, not path/query/fragment.
      check "uriToString maps userinfo only" $
        URI.uriToString (const "REDACTED@") uri ""
          == "http://REDACTED@example.com:8080/path?q=1#frag"
  case URI.parseURI "http://user@example.com/path" of
    Nothing -> fail "URI without password parses"
    Just uri ->
      check "Show URI without password is unchanged" $
        show uri == "http://user@example.com/path"
