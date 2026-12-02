{-# LANGUAGE CPP #-}
{-# LANGUAGE Trustworthy #-}

-- | This module does two things:
--
-- * Acts as a compatibility layer, like @base-compat@.
--
-- * Provides commonly used imports.
{- FOURMOLU_DISABLE -}
module Distribution.Compat.Prelude
  ( -- * Prelude

  --
  -- Prelude is re-exported, following is hidden:
      module BasePrelude

    -- * Common type-classes
  , Semigroup (..)
  , Typeable
  , TypeRep
  , typeRep
  , Data
#ifdef __MHS__
  , Generic (..)
#else
  , Generic
#endif
  , Generically (..)
  , NFData (..)
  , Binary (..)
  , Structured (..)
  , Alternative (..)
  , MonadPlus (..)
  , IsString (..)

    -- * Some types
  , Map
  , Set
  , NonEmptySet
  , Identity (..)
  , Proxy (..)
  , Const (..)
  , Void

    -- * Data.Either
  , partitionEithers

    -- * Data.Maybe
  , catMaybes
  , mapMaybe
  , fromMaybe
  , maybeToList
  , listToMaybe
  , isNothing
  , isJust

    -- * Data.List
  , unfoldr
  , isPrefixOf
  , isSuffixOf
  , intercalate
  , intersperse
  , sort
  , sortBy
  , nub
  , nubBy
  , partition
  , dropWhileEnd

    -- * Data.List.NonEmpty
  , NonEmpty ((:|))
  , nonEmpty
#ifndef __MHS__
  , foldl1
  , foldr1
#endif
  , head
  , tail
  , last
  , init

    -- * Data.Foldable
#ifdef __MHS__
  , Foldable (..)
#else
  , Foldable
  , foldMap
  , foldr
  , null
  , length
  , foldl'
  , toList
#endif
  , find
  , traverse_
  , for_
  , any
  , all

    -- * Data.Traversable
  , Traversable
  , traverse
  , sequenceA
  , for

    -- * Data.Function
  , on

    -- * Data.Ord
  , comparing

    -- * Control.Arrow
  , first

    -- * Control.Monad
  , liftM
  , liftM2
  , unless
  , when
  , ap
  , void
  , foldM
  , filterM
  , join
  , guard

    -- * Control.Exception
  , catch
  , throwIO
  , evaluate
  , Exception (..)
  , IOException
  , SomeException (..)
  , tryIO
  , catchIO
  , catchExit

    -- * Control.DeepSeq
  , deepseq
  , force

    -- * Data.Char
  , isSpace
  , isDigit
  , isUpper
  , isAlpha
  , isAlphaNum
  , chr
  , ord
  , toLower
  , toUpper

    -- * Data.Void
  , absurd
  , vacuous

    -- * Data.Word & Data.Int
  , Word
  , Word8
  , Word16
  , Word32
  , Word64
  , Int8
  , Int16
  , Int32
  , Int64

    -- * Text.PrettyPrint
  , (<<>>)
  , (Disp.<+>)

    -- * System.Exit
  , ExitCode (..)
  , exitWith
  , exitSuccess
  , exitFailure

    -- * Text.Read
  , readMaybe

    -- * Debug.Trace (as deprecated functions)
  , trace
  , traceShow
  , traceShowId
  , traceM
  , traceShowM
  ) where
{- FOURMOLU_ENABLE -}

-- We also could hide few partial function
{- FOURMOLU_DISABLE -}
import Prelude                       as BasePrelude hiding
    ( mapM, mapM_, sequence, any, all, head, tail, last, init
    -- partial functions
    , read
    , foldr1, foldl1
    , Word
    -- We hide them, as we import only some members
    , Traversable, traverse, sequenceA
    , Foldable(..)
    )
{- FOURMOLU_ENABLE -}
#ifdef __MHS__
import Data.Foldable (Foldable (..), all, any, find, for_, traverse_)
import Data.Traversable (Traversable (..), for)
#else
import Data.Foldable as BasePrelude (elem, foldl, maximum, minimum, product, sum)

-- AMP
import Data.Foldable
  ( Foldable (foldMap, foldr, toList)
  , all
  , any
  , find
  , foldl'
  , for_
  , length
  , null
  , traverse_
  )
import Data.Traversable (Traversable (sequenceA, traverse), for)

import qualified Data.Foldable1
#endif

-- Extra exports
import Control.Applicative (Alternative (..), Const (..))
import Control.Arrow (first)
import Control.DeepSeq (NFData (..), deepseq, force)
import Control.Exception (Exception (..), IOException, SomeException (..), catch, evaluate, throwIO)
import Control.Monad (MonadPlus (..), ap, filterM, foldM, guard, join, liftM, liftM2, unless, void, when)
import Data.Char (chr, isAlpha, isAlphaNum, isDigit, isSpace, isUpper, ord, toLower, toUpper)
import Data.Data (Data)
import Data.Either (partitionEithers)
import Data.Function (on)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List (dropWhileEnd, intercalate, intersperse, isPrefixOf, isSuffixOf, nub, nubBy, partition, sort, sortBy, unfoldr)
import Data.List.NonEmpty (NonEmpty ((:|)), head, init, last, nonEmpty, tail)
import Data.Map (Map)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (comparing)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.String (IsString (..))
import Data.Typeable (TypeRep, Typeable, typeRep)
import Data.Void (Void, absurd, vacuous)
import Data.Word (Word, Word16, Word32, Word64, Word8)
import Distribution.Compat.Binary (Binary (..))
import GHC.Generics (Generic (..), Generically (..))
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import Text.Read (readMaybe)

import qualified Text.PrettyPrint as Disp

import Distribution.Compat.Exception
import Distribution.Compat.NonEmptySet (NonEmptySet)
import Distribution.Utils.Structured (Structured (..))

import qualified Debug.Trace

#ifdef __MHS__
-- | Re-export the MicroHs compatibility instances (see
-- 'Distribution.Compat.MhsInstances') so that every module importing
-- this 'Prelude' can derive 'Data' over sets and maps.
import Distribution.Compat.MhsInstances ()
#endif

-- | New name for 'Text.PrettyPrint.<>'
(<<>>) :: Disp.Doc -> Disp.Doc -> Disp.Doc
(<<>>) = (Disp.<>)

#ifdef __MHS__
default Foldable ([])
default Traversable ([])
default IsString (String)
#else
{-# INLINE foldr1 #-}
foldr1 :: (a -> a -> a) -> NonEmpty a -> a
foldr1 = Data.Foldable1.foldr1

{-# INLINE foldl1 #-}
foldl1 :: (a -> a -> a) -> NonEmpty a -> a
foldl1 = Data.Foldable1.foldl1
#endif

-------------------------------------------------------------------------------
-- Trace
-------------------------------------------------------------------------------

-- Functions from Debug.Trace
-- but with DEPRECATED pragma, so -Werror will scream on them.

trace :: String -> a -> a
trace = Debug.Trace.trace
{-# DEPRECATED trace "Don't leave me in the code" #-}

{- FOURMOLU_DISABLE -}
traceShowId :: Show a => a -> a
traceShowId x = Debug.Trace.traceShow x x
{- FOURMOLU_ENABLE -}
{-# DEPRECATED traceShowId "Don't leave me in the code" #-}

{- FOURMOLU_DISABLE -}
traceShow :: Show a => a -> b -> b
traceShow = Debug.Trace.traceShow
{- FOURMOLU_ENABLE -}
{-# DEPRECATED traceShow "Don't leave me in the code" #-}

{- FOURMOLU_DISABLE -}
traceM :: Applicative f => String -> f ()
#ifdef __MHS__
-- MicroHs's 'Debug.Trace.traceM' needs 'Monad', so define the more
-- general 'Applicative' version via 'trace'.
traceM s = trace s (pure ())
#else
traceM = Debug.Trace.traceM
#endif
{- FOURMOLU_ENABLE -}
{-# DEPRECATED traceM "Don't leave me in the code" #-}

{- FOURMOLU_DISABLE -}
traceShowM :: (Show a, Applicative f) => a -> f ()
#ifdef __MHS__
-- MicroHs's 'Debug.Trace' has no 'traceShowM', and its 'traceM'
-- needs 'Monad', so go through 'trace' directly.
traceShowM x = Debug.Trace.trace (show x) (pure ())
#else
traceShowM = Debug.Trace.traceShowM
#endif
{- FOURMOLU_ENABLE -}
{-# DEPRECATED traceShowM "Don't leave me in the code" #-}
