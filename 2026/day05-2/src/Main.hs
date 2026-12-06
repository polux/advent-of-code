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
import Data.List (elemIndex, sort, sortOn)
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

type Input = String

type Output = Input

main :: IO ()
main = readFile "input" >>= print . solve . parse

data Op = Nat Int | Times Int | Div Int | Subst Int Int | Oct | Bksp
  deriving (Show)

-- parse :: String -> Input
parse str = str & tail & init & init & splitOn "] [" & map parseInstr
 where
  parseInstr "oct" = Oct
  parseInstr "bksp" = Bksp
  parseInstr ('*' : (read -> n)) = Times n
  parseInstr ('/' : (read -> n)) = Div n
  parseInstr (ints -> [n]) = Nat n
  parseInstr (ints -> [n, m]) = Subst n m
  parseInstr s = error ("parse error " <> s)

apply n (Nat d) = n * 10 + d
apply n (Times m) = n * m
apply n (Div m) = n `div` m
apply n (Subst d1 d2) = digits0 n & map (\d -> if d == d1 then d2 else d) & fromDigits
 where
  digits0 0 = [0]
  digits0 n = digits n
apply n Oct = toOct n
apply n Bksp = n `div` 10

toOct :: Int -> Int
toOct = go
 where
  go 0 = 0
  go n = let (q, r) = n `divMod` 8 in r + 10 * go q

-- solve :: Input -> Output
solve input = dfs S.empty [0] & sum
 where
  neighbors n = [apply n i | i <- input] & filter (<= 9999)
  dfs seen [] = seen
  dfs seen (i : is) =
    let ns = neighbors i & filter (`S.notMember` seen)
     in dfs (foldr S.insert seen ns) (ns ++ is)
