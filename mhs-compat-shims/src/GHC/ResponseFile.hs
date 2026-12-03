module GHC.ResponseFile (escapeArgs, unescapeArgs, expandResponse, getArgsWithResponseFiles) where

import Data.Char (isSpace)
import Data.List (foldl')
import System.Environment (getArgs)

getArgsWithResponseFiles :: IO [String]
getArgsWithResponseFiles = expandResponse =<< getArgs

expandResponse :: [String] -> IO [String]
expandResponse = expandArgs 100
  where
    expandArgs :: Int -> [String] -> IO [String]
    expandArgs remaining = fmap concat . traverse (expand remaining)

    expand remaining ('@' : path@(_ : _))
      | remaining <= 0 = ioError (userError ("Response file nesting limit exceeded at " ++ path))
      | otherwise = readFile path >>= expandArgs (remaining - 1) . unescapeArgs
    expand _ arg = pure [arg]

-- | Given a list of strings, concatenate them into a single string with
-- escaping of certain characters, and the addition of a newline between
-- each string. The escaping is done by adding a single backslash character
-- before any whitespace, single quote, double quote, or backslash
-- character. Unescaped whitespace (in this case, newline) is part of this
-- \"transport\" format to indicate the end of the previous string and the
-- start of a new string.
--
-- While 'unescapeArgs' allows using quoting (i.e. convenient escaping of
-- many characters) by having matching sets of single- or double-quotes,
-- 'escapeArgs' does not use the quoting mechanism, and thus will always
-- escape any whitespace, quotes, and backslashes.
--
-- > escapeArgs ["hello \"world\""] == "hello\\ \\\"world\\\"\n"
escapeArgs :: [String] -> String
escapeArgs = unlines . map escapeArg

-- | Given a string of concatenated strings, separate each by removing a
-- layer of /quoting/ and\/or /escaping/ of certain characters.
--
-- These characters are: any whitespace, single quote, double quote, and
-- the backslash character. The backslash character always escapes (i.e.
-- passes through without further consideration) the character which
-- follows. Characters can also be escaped in blocks by quoting (i.e.
-- surrounding the blocks with matching pairs of either single- or
-- double-quotes which are not themselves escaped).
--
-- Any whitespace which appears outside of either of the quoting and
-- escaping mechanisms, is interpreted as having been added by this special
-- concatenation process to designate where the boundaries are between the
-- original, un-concatenated list of strings. These added whitespace
-- characters are removed from the output.
--
-- > unescapeArgs "hello\\ \\\"world\\\"\n" == ["hello \"world\""]
unescapeArgs :: String -> [String]
unescapeArgs = filter (not . null) . unescape

escapeArg :: String -> String
escapeArg = reverse . foldl' escape []

escape :: String -> Char -> String
escape cs c
  | isSpace c || c == '\\' || c == '\'' || c == '"' = c : '\\' : cs -- n.b., our caller must reverse the result
  | otherwise = c : cs

data Quoting = NoneQ | SngQ | DblQ

unescape :: String -> [String]
unescape args = reverse (map reverse (go args NoneQ False [] []))
  where
    -- n.b., the order of these cases matters; these are cribbed from gcc
    -- case 1: end of input
    go [] _ _ a as = a : as
    -- case 2: back-slash escape in progress
    go (c : cs) q True a as = go cs q False (c : a) as
    -- case 3: no back-slash escape in progress, but got a back-slash
    go (c : cs) q False a as
      | c == '\\' = go cs q True a as
    -- case 4: single-quote escaping in progress
    go (c : cs) SngQ False a as
      | c == '\'' = go cs NoneQ False a as
      | otherwise = go cs SngQ False (c : a) as
    -- case 5: double-quote escaping in progress
    go (c : cs) DblQ False a as
      | c == '"' = go cs NoneQ False a as
      | otherwise = go cs DblQ False (c : a) as
    -- case 6: no escaping is in progress
    go (c : cs) NoneQ False a as
      | isSpace c = go cs NoneQ False [] (a : as)
      | c == '\'' = go cs SngQ False a as
      | c == '"' = go cs DblQ False a as
      | otherwise = go cs NoneQ False (c : a) as
