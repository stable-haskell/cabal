module Text.EditDistance
  ( EditCosts (..)
  , defaultEditCosts
  , levenshteinDistance
  , restrictedDamerauLevenshteinDistance
  ) where

import Data.List (foldl', scanl')

data EditCosts = EditCosts
  { deletionCost :: Int
  , insertionCost :: Int
  , substitutionCost :: Int
  , transpositionCost :: Int
  }

defaultEditCosts :: EditCosts
defaultEditCosts = EditCosts 1 1 1 1

levenshteinDistance :: EditCosts -> String -> String -> Int
levenshteinDistance = distance False

restrictedDamerauLevenshteinDistance :: EditCosts -> String -> String -> Int
restrictedDamerauLevenshteinDistance = distance True

distance :: Bool -> EditCosts -> String -> String -> Int
distance transpose costs source target = last finalRow
  where
    initial = scanl' (+) 0 (map (const (insertionCost costs)) target)
    (_, _, _, finalRow) = foldl' advance (Nothing, initial, 0, initial) source

    advance (previousChar, olderRow, previousFirst, previousRow) x =
      (Just x, previousRow, first, row)
      where
        row = first : rest first Nothing target previousRow olderRow
        first = previousFirst + deletionCost costs
        rest left previousTarget (y : ys) (diagonal : above : remaining) older =
          let replacement = diagonal + if x == y then 0 else substitutionCost costs
              ordinary = min replacement (min (left + insertionCost costs) (above + deletionCost costs))
              current = case older of
                twoBack : _
                  | transpose && previousChar == Just y && previousTarget == Just x ->
                      min ordinary (twoBack + transpositionCost costs)
                _ -> ordinary
              nextOlder = case previousTarget of
                Nothing -> older
                Just _ -> drop 1 older
           in current : rest current (Just y) ys (above : remaining) nextOlder
        rest _ _ _ _ _ = []
