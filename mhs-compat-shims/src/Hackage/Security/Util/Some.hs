{-# LANGUAGE ExistentialQuantification #-}

module Hackage.Security.Util.Some (Some (..)) where

-- | A value whose type argument is hidden.
data Some f = forall a. Some (f a)
