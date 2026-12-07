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
import Data.List (elemIndex, sort, sortOn, (\\), intercalate)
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
import Math.LinearEquationSolver
import Safe hiding (at)
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Pretty.Simple (pPrint, pShow)
import Text.Regex.PCRE ((=~))
import Util
import System.Process
import System.IO (hGetContents)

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

data Loc = At (V2 Int) | From (V2 Int) String | Between String String
  deriving (Eq, Ord, Show)
type Input = [(String, Loc)]

exampleInput =
  [ ("A", Between "X" "B")
  , ("A", At (V2 2 0))
  , ("C", From (V2 1 2) "B")
  , ("C", At (V2 1 1))
  , ("D", At (V2 0 0))
  , ("D", At (V2 1 0))
  ]

main :: IO ()
main = readFile "input" >>= solve . parse >>= putStrLn
--main = solve exampleInput >>= putStrLn

parse :: String -> Input
parse = map (parseLine . words) . lines
 where
  parseLine [a, "is", "at", ints -> [x, y]] = (a, At (V2 x y))
  parseLine [a, "is", ints -> [x, y], "from", b] = (a, From (V2 x y) b)
  parseLine [a, "is", "between", b, "and", c] = (a, Between b c)
  parseLine s = error ("parse error " <> show s)

vars (At _) = S.empty
vars (From _ x) = S.singleton x
vars (Between x y) = S.fromList [x, y]

entryVars (x, rhs) = S.insert x (vars rhs)

--solve preInput = pure (S.fromList preInput S.\\ S.fromList input)
solve input = solveIO -- map (zip allVars) <$> solveIntegerLinearEqsAll Z3 1 matrix vec
 where
  solveIO = do
    writeFile "/tmp/octave_prog" octaveProgram
    (_, Just hout, _, _) <- createProcess (proc "octave" ["--quiet", "/tmp/octave_prog"]) { std_out = CreatePipe }
    hGetContents hout

  octaveProgram = "format long g; M = ["<> intercalate ";" (map (intercalate "," . map show) matrix) <>"]; v = ["<> intercalate ";" (map show vec) <>"]; disp(M \\ v)"

  allVecs = S.unions (map entryVars input) & S.toList
  allVars = concat [[vec <> "_x", vec <> "_y"] | vec <- allVecs]
  matrix = map (map fromIntegral . fst) rows
  vec = map (fromIntegral . snd) rows
  rows = concatMap rowFor input
  rowFor (a, At (V2 x y)) = [(map setx allVars, x), (map sety allVars, y)]
   where
    setx v
      | v == a <> "_x" = 1
      | otherwise = 0
    sety v
      | v == a <> "_y" = 1
      | otherwise = 0
  rowFor (a, From (V2 dx dy) b) = [(map setx allVars, dx), (map sety allVars, dy)]
   where
    setx v
      | v == a <> "_x" = 1
      | v == b <> "_x" = -1
      | otherwise = 0
    sety v
      | v == a <> "_y" = 1
      | v == b <> "_y" = -1
      | otherwise = 0
  rowFor (a, Between b c) = [(map setx allVars, 0), (map sety allVars, 0)]
   where
    setx v
      | v == a <> "_x" = 2
      | v == b <> "_x" = -1
      | v == c <> "_x" = -1
      | otherwise = 0
    sety v
      | v == a <> "_y" = 2
      | v == b <> "_y" = -1
      | v == c <> "_y" = -1
      | otherwise = 0