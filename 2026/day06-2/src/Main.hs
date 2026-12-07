-- Copyright 2022 Google LLC.
-- SPDX-License-Identifier: Apache-2.0
-- #region language extensions
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-x-partial #-}

-- #endregion

module Main where

-- #region imports

import Control.Arrow (Arrow (first, second), (***), (>>>))
import Control.Lens (at, each, folded, isn't, ix, traversed, (%~), (&), (.~), (?~), (^.), (^..), (^?), _1, _2, _3, _4)
import Control.Lens.Extras (is)
import Control.Monad (forM_, unless, when, guard)
import qualified Data.Array as A
import qualified Data.Array.Unboxed as UA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Functor ((<&>))
import Data.Generics.Labels ()
import qualified Data.Graph.Inductive as G
import Data.Graph.Inductive.PatriciaTree (Gr)
import Data.List (elemIndex, sort, sortOn, permutations)
import Data.List.Split (chunksOf, splitOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromJust)
import Data.MemoTrie
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as MUV
import Debug.Trace (trace, traceShow, traceShowId)
import GHC.Generics (Generic)
import Linear (V2 (..), _x, _y)
import Safe hiding (at)
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Pretty.Simple (pPrint, pShow)
import Text.Regex.PCRE ((=~))
import Util
import Data.List (foldl')

type Input = [(Int, [Int])]

type Output = Input

main :: IO ()
main = readFile "input" >>= print . solve . parse

parse :: String -> Input
parse = map parseLine . lines
 where
  parseLine (splitOn "-" -> [read -> x, map read . splitOn "," -> xs]) = (x, xs)
  parseLine _ = error "parse error"

type G = Map Int [Int]

toGraph :: Input -> G
toGraph input = M.unionsWith (<>) (map toMap input)
  where
    toMap (x, xs) = M.fromList ((x, xs) : [(y, [x]) | y <- xs])


id1 = V2 47 30
id2 = V2 29 59
id3 = V2 56 35

neighbors :: Num a => V2 a -> [V2 a]
neighbors v = [v + V2 1 0, v - V2 1 0, v + V2 0 1, v - V2 0 1]

data SearchState = SearchState
  { coordsToId :: !(Map (V2 Int) Int)
  , idToCoords :: !(Map Int (V2 Int))
  } deriving (Show)

emptySt = SearchState mempty mempty

insertSt :: Int -> V2 Int -> SearchState -> SearchState
insertSt i v (SearchState m1 m2) =
  SearchState (M.insert v i m1) (M.insert i v m2)

insertManySt :: [(Int, V2 Int)] -> SearchState -> SearchState
insertManySt entries st = foldl' (\st (i, v) -> insertSt i v st) st entries

validExt :: Int -> V2 Int -> SearchState -> Bool
--validExt i v st | traceShow (i,v,st) False = undefined
validExt i v st =
  case idToCoords st M.!? i of
    Just v' -> v == v'
    Nothing -> case coordsToId st M.!? v of
      Just i' -> i == i'
      Nothing -> True

initSearchState = emptySt & insertSt 1 id1 & insertSt 2 id2 & insertSt 3 id3

allDiff [] = True
allDiff (x:xs) = notElem x xs && allDiff xs

--solve :: Input -> Output
solve input = (go initSearchState [1] & head & idToCoords) M.! 2026
  where
    g = toGraph input
    go st [] = pure st
    go st (i:is) = do
      let v = idToCoords st M.! i
      let vs = neighbors v
      let js = g M.! i
      ext <- sequence [[(j, v) | v <- vs, validExt j v st] | j <- js]
      guard (allDiff (map snd ext))
      go (insertManySt ext st) (is <> [j | (j, _) <- ext, M.notMember j (idToCoords st)])
