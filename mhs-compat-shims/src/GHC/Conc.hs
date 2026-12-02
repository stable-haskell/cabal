module GHC.Conc (getNumProcessors) where

-- MicroHs runs Haskell code on one processor.
getNumProcessors :: IO Int
getNumProcessors = pure 1
