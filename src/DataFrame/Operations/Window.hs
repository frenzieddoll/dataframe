{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Cumulative scans and ranking operators.  These produce a column the
same length as the input, in original row order — they are not
reductions, so they live outside the 'Agg' DSL and operate at the
'DataFrame' level instead.

Each helper takes the source column name and the name for the derived
column.  Pandas analogues: @cumsum@, @cumprod@, @cummax@, @cummin@,
@rank@.

Null-handling: nullable columns are currently rejected.  Use 'impute'
or 'fillForward' to drop the @Maybe@ wrapper first.
-}
module DataFrame.Operations.Window (
    cumsum,
    cumprod,
    cummax,
    cummin,
    rank,
    RankMethod (..),
) where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as VU

import Control.Exception (throw)
import Data.List (sortOn)
import Data.Type.Equality (TestEquality (..), type (:~:) (Refl))
import DataFrame.Errors (DataFrameException (..))
import DataFrame.Internal.Column (Column (..))
import DataFrame.Internal.DataFrame (DataFrame (..), columnIndices, getColumn)
import DataFrame.Operations.Core (insertUnboxedVector)
import Type.Reflection (typeRep)

-- | Running sum.  Pandas: @df["x"].cumsum()@.
cumsum :: T.Text -> T.Text -> DataFrame -> DataFrame
cumsum = scanNumeric "cumsum" (+) 0 (+) 0

-- | Running product.  Pandas: @df["x"].cumprod()@.
cumprod :: T.Text -> T.Text -> DataFrame -> DataFrame
cumprod = scanNumeric "cumprod" (*) 1 (*) 1

-- | Running maximum.  Pandas: @df["x"].cummax()@.
cummax :: T.Text -> T.Text -> DataFrame -> DataFrame
cummax = scanNumeric "cummax" max minBound max (-(1 / 0))

-- | Running minimum.  Pandas: @df["x"].cummin()@.
cummin :: T.Text -> T.Text -> DataFrame -> DataFrame
cummin = scanNumeric "cummin" min maxBound min (1 / 0)

{- | Inner scan engine.  Pattern-matches the source column's element
type ('Int' or 'Double') to pick a concrete operator and seed, then
emits a same-shaped unboxed column via 'VU.postscanl'.
-}
scanNumeric ::
    T.Text ->
    (Int -> Int -> Int) ->
    Int ->
    (Double -> Double -> Double) ->
    Double ->
    T.Text ->
    T.Text ->
    DataFrame ->
    DataFrame
scanNumeric opName fI seedI fD seedD src dst df = case getColumn src df of
    Nothing -> throw (columnNotFound src df)
    Just (UnboxedColumn (Just _) _) ->
        throw (InternalException (opName <> ": null cells are not yet supported; impute first"))
    Just (UnboxedColumn Nothing (v :: VU.Vector a)) ->
        case testEquality (typeRep @a) (typeRep @Int) of
            Just Refl ->
                insertUnboxedVector dst (VU.postscanl' fI seedI v) df
            Nothing -> case testEquality (typeRep @a) (typeRep @Double) of
                Just Refl ->
                    insertUnboxedVector dst (VU.postscanl' fD seedD v) df
                Nothing -> throw (numericMismatch opName src)
    Just _ -> throw (numericMismatch opName src)

columnNotFound :: T.Text -> DataFrame -> DataFrameException
columnNotFound name df =
    ColumnsNotFoundException [name] "Window" (M.keys (columnIndices df))

numericMismatch :: T.Text -> T.Text -> DataFrameException
numericMismatch _opName _src =
    InternalException
        "cumulative ops support only non-nullable Int / Double columns"

-- | How to assign rank to tied values.  Mirrors pandas @method=@.
data RankMethod
    = -- | Lowest rank in the tied group.
      MethodMin
    | -- | Highest rank in the tied group.
      MethodMax
    | -- | Average rank of the tied group.  Returns 'Double' regardless.
      MethodAverage
    | -- | Dense ranks (no gaps).  1, 2, 3 even with ties.
      MethodDense
    deriving (Eq, Show)

{- | Rank the values of a numeric column.  Output is 'Double' (so it
can carry the average-tie method).  Smaller values rank lower; ties
follow the chosen 'RankMethod'.
-}
rank :: RankMethod -> T.Text -> T.Text -> DataFrame -> DataFrame
rank method src dst df = case getColumn src df of
    Nothing -> throw (columnNotFound src df)
    Just (UnboxedColumn (Just _) _) ->
        throw (InternalException "rank: null cells are not yet supported; impute first")
    Just (UnboxedColumn Nothing (v :: VU.Vector a)) ->
        case testEquality (typeRep @a) (typeRep @Int) of
            Just Refl ->
                let ranks = computeRanks method (VU.toList (VU.map fromIntegral v :: VU.Vector Double))
                 in insertUnboxedVector dst (VU.fromList ranks) df
            Nothing -> case testEquality (typeRep @a) (typeRep @Double) of
                Just Refl ->
                    let ranks = computeRanks method (VU.toList v)
                     in insertUnboxedVector dst (VU.fromList ranks) df
                Nothing -> throw (numericMismatch "rank" src)
    Just _ -> throw (numericMismatch "rank" src)

{- | Pure ranking core.  Sorts paired (index, value), walks the sorted
list to assign a rank to each original index based on 'RankMethod'.
-}
computeRanks :: RankMethod -> [Double] -> [Double]
computeRanks method xs =
    let n = length xs
        indexed = zip [0 :: Int ..] xs
        sorted = sortOn snd indexed
        grouped = L.groupBy (\a b -> snd a == snd b) sorted
        assigned :: Int -> Int -> [[(Int, Double)]] -> [(Int, Double)]
        assigned _ _ [] = []
        assigned !startRank !denseRank (group : rest) =
            let size = length group
                rankValue = case method of
                    MethodMin -> fromIntegral startRank
                    MethodMax -> fromIntegral (startRank + size - 1)
                    MethodAverage ->
                        let total = startRank + (startRank + size - 1)
                         in fromIntegral total / 2.0
                    MethodDense -> fromIntegral denseRank
                tagged = map (\(i, _) -> (i, rankValue)) group
                nextStart = case method of
                    MethodDense -> startRank + size
                    _ -> startRank + size
                nextDense = denseRank + 1
             in tagged ++ assigned nextStart nextDense rest
        ranked = assigned 1 1 grouped
        ordered = sortOn fst ranked
     in if n == 0 then [] else map snd ordered
