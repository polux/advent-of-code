-- Copyright 2022 Google LLC.
-- SPDX-License-Identifier: Apache-2.0
-- #region language extensions
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
{-# OPTIONS_GHC -Wno-x-partial #-}

-- #endregion

module Main where

-- #region imports

import Control.Arrow (Arrow (first, second), (***), (>>>))
import Control.Lens (at, each, folded, isn't, ix, traversed, (%~), (&), (.~), (?~), (^.), (^..), (^?), _1, _2, _3, _4)
import Control.Lens.Extras (is)
import Control.Monad (forM_, replicateM, unless, when)
import qualified Data.Array as A
import qualified Data.Array.Unboxed as UA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.Generics.Labels ()
import qualified Data.Graph.Inductive as G
import Data.Graph.Inductive.PatriciaTree (Gr)
import Data.List (elemIndex, sort, sortOn, transpose)
import Data.List.Split (chunksOf, splitOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromJust, fromMaybe)
import Data.MemoTrie
import Data.SBV
import Data.SBV.Dynamic (CV (CV), CVal (CInteger))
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
import System.Console.Pretty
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

type Piece = UA.Array (V2 Int) Char
type Problem = (V2 Int, [Int])
type Input = (Vector Piece, [Problem])

type Output = Input

main :: IO ()
main = readFile "example" >>= solvePb . parse

solveSimple :: Input -> Int
solveSimple (defs, pbs) = sum [solvePbSimple pb | pb <- pbs]
 where
  counts = [length [() | '#' <- UA.elems def] | def <- toList defs]
  solvePbSimple (V2 w h, freqs) = if count freqs > w * h then 0 else 1
  count freqs = sum (zipWith (*) counts freqs)

-- Z3 solution without "cheating": too slow

showPiece :: Piece -> String
showPiece = unlines . listFromArray2D

flipPiece :: Piece -> Piece
flipPiece = arrayFromList2D . map reverse . listFromArray2D

transPiece :: Piece -> Piece
transPiece = arrayFromList2D . transpose . listFromArray2D

rot90 :: Piece -> Piece
rot90 = transPiece . flipPiece

variants :: Piece -> Set Piece
variants p = S.fromList (rots ++ fliprots)
 where
  rots = take 4 (iterate rot90 p)
  fliprots = take 4 (iterate rot90 (flipPiece p))

parse :: String -> Input
parse (splitOn "\n\n" -> blocks) = (V.fromList $ map parsePiece (init blocks), map parseProblem (lines (last blocks)))
 where
  parsePiece (lines -> (_ : rows)) = arrayFromList2D rows
  parseProblem (ints -> (w : h : is)) = (V2 w h, is)

type Board = A.Array (V2 Int) SWord8

variantAtConstraint :: Board -> Piece -> Int -> V2 Int -> SBool
variantAtConstraint board p pid (V2 x0 y0) =
  sAnd
    [ board A.! V2 (fromIntegral (x0 + dx)) (fromIntegral (y0 + dy)) `op` fromIntegral pid
    | (V2 dx dy, c) <- UA.assocs p
    , let op = if c == '#' then (.==) else (./=)
    ]

variantConstraints :: Board -> Piece -> Int -> SBool
variantConstraints board p pid =
  sOr [variantAtConstraint board p pid (V2 x y) | x <- [0 .. w - pw], y <- [0 .. h - ph]]
 where
  (V2 w h) = arraySize board
  (V2 pw ph) = arraySize p

pieceConstraints :: Board -> Piece -> Int -> SBool
pieceConstraints board p pid = do
  sOr [variantConstraints board v pid | v <- toList (variants p)]

piecesConstraints :: Board -> [Piece] -> SBool
piecesConstraints board ps =
  sAnd [pieceConstraints board p pid | (p, pid) <- zip ps [1 ..]]

numCellsConstraints :: Vector Piece -> Board -> [Int] -> SBool
numCellsConstraints defs board freqs =
  sum
    [ ite (board UA.! V2 x y .== 0) (0 :: SInteger) 1
    | x <- [0 .. w - 1]
    , y <- [0 .. h - 1]
    ]
    .== fromIntegral numCells
 where
  (V2 w h) = arraySize board
  counts = [length [() | '#' <- UA.elems def] | def <- toList defs]
  numCells = sum (zipWith (*) counts freqs)

problemConstraints :: Vector Piece -> Problem -> Symbolic SBool
problemConstraints defs (boardDims@(V2 w h), freqs) = do
  board <- sboard
  pure (piecesConstraints board ps .&& numCellsConstraints defs board freqs)
 where
  ps = concat (zipWith expand [0 ..] freqs)
  expand i c = replicate c (defs V.! i)
  sboard = arrayFromList2D <$> sequence [srow y | y <- [0 .. h - 1]]
  srow y = sequence [free ("v_" <> show x <> "_" <> show y) | x <- [0 .. w - 1]]

extractColor :: Problem -> SatResult -> (Int -> Int -> Int)
extractColor (_, freqs) satRes x y =
  case getModelValue @_ @Word8 ("v_" <> show x <> "_" <> show y) satRes of
    Just (fromIntegral -> n) -> n
    _ -> 0

-- solve :: Input -> Output
solvePb (defs, pbs) = forM_ pbs $ \pb -> do
  print pb
  res <- satWith defaultSMTCfg{verbose = False} (problemConstraints defs pb)
  putStrLn $
    if modelExists res
      then
        let (V2 w h, _) = pb
            colorAt = extractColor pb res
         in unlines [concat [showColored (colorAt x y) | x <- [0 .. w - 1]] | y <- [0 .. h - 1]]
      else
        "unsat"
 where
  showColored i = colorize Background (Prelude.toEnum i) (show i)