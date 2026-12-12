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
import Control.Monad (forM_, unless, when)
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
import Data.List (elemIndex, foldl', sort, sortOn)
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

-- #endregion

-- #region regex parsing
{-
import Text.Regex.Pcre2 (regex)

parseRegex :: String -> [Int]
parseRegex = map parseLine . T.lines . T.pack
 where
   toInt = read . T.unpack
   parseLine [regex|some example regex: (?<x>\d+)|] = toInt x
-}
-- #endregion

data Cond = CTrue | CGt Int | CLt Int
  deriving (Show)
data Stmt = Add Int Cond | Sub Int Cond
  deriving (Show)

type Input = [Stmt]

main :: IO ()
main = readFile "input" >>= print . solve . parse

parse :: String -> Input
parse = map parseLine . lines
 where
  parseLine (words -> ("acc" : "=" : "acc" : "+" : (read -> i) : (parseCond -> c))) = Add i c
  parseLine (words -> ("acc" : "=" : (read -> i) : "-" : "acc" : (parseCond -> c))) = Sub i c
  parseLine l = error ("parseLine " <> show l)

  parseCond [] = CTrue
  parseCond ["if", "acc", "<", read -> i] = CLt i
  parseCond ["if", "acc", ">", read -> i] = CGt i
  parseCond l = error ("parseCond " <> show l)

type IVs = [(Int, Int)]

insert (a, b) [] = [(a, b)]
insert (a, b) ((c, d) : is)
  | c < b = error "what"
  | b + 1 == c = (a, d) : is
  | otherwise = (a, b) : (c, d) : is

union [] js = js
union is [] = is
union ((a, b) : is) ((c, d) : js)
  | b < c = (a, b) `insert` union is ((c, d) : js)
  | d < a = (c, d) `insert` union ((a, b) : is) js
  | otherwise =
      if b < d
        then is `union` ((min a c, d) : js)
        else ((min a c, b) : is) `union` js

inter :: IVs -> IVs -> IVs
inter [] js = []
inter is [] = []
inter ((a, b) : is) ((c, d) : js) =
  let e = max a c
      f = min b d
      rest = if b < d then inter is ((c, d) : js) else inter ((a, b) : is) js
   in if e <= f then (e, f) `insert` rest else rest

inject i = [(i, i)]

le i = [(minBound, i)]
ge i = [(i, maxBound)]

timesNeg1 :: IVs -> IVs
timesNeg1 is = reverse [(-b, -a) | (a, b) <- is]

addAll is d = [(a + d, b + d) | (a, b) <- is]

pre :: Stmt -> IVs -> IVs
pre (Add b CTrue) a = addAll a (-b)
pre (Add b (CLt c)) a = inter (le (c - 1)) (addAll a (-b)) `union` inter (ge c) a
pre (Add b (CGt c)) a = inter (ge (c + 1)) (addAll a (-b)) `union` inter (le c) a
pre (Sub b CTrue) a = addAll (timesNeg1 a) b
pre (Sub b (CLt c)) a = inter (le (c - 1)) (addAll (timesNeg1 a) b) `union` inter (ge c) a
pre (Sub b (CGt c)) a = inter (ge (c + 1)) (addAll (timesNeg1 a) b) `union` inter (le c) a

count :: IVs -> Int
count [] = 0
count ((a, b) : is) = (b - a + 1) + count is

inverse :: [Stmt] -> Int -> IVs
inverse input i = foldr pre (inject i) input

solve input = inverse input 2026 & count
