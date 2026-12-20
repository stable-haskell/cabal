module Hackage.Security.Util.Path (Absolute, Path (..)) where

data Absolute

newtype Path root = Path FilePath
