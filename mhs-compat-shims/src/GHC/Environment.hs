module GHC.Environment (getFullArgs) where

import System.Environment (getArgs)

-- | MicroHs has no RTS argument stripping, so 'getArgs' already returns
-- the full command line. Used by @cabal bench\/test\/run@ to detect
-- @+RTS@ for diagnostics only.
getFullArgs :: IO [String]
getFullArgs = getArgs
