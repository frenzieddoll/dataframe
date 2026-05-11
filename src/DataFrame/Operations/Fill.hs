{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Forward-fill, backward-fill, linear interpolation, and an extended
@dropna@ for nullable columns.

These complement the existing 'DataFrame.Operations.Transformations.impute'
helpers: 'impute' substitutes a single value, while the helpers here
honour position (carry the previous valid value, or interpolate
across two endpoints).
-}
module DataFrame.Operations.Fill (
    fillForward,
    fillBackward,
    interpolateLinear,
    dropna,
    DropnaPolicy (..),
) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector as VB
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM

import Control.Exception (throw)
import Control.Monad (when)
import Control.Monad.ST (runST)
import Data.Type.Equality (TestEquality (..), type (:~:) (Refl))
import Data.Word (Word8)
import DataFrame.Errors (DataFrameException (..))
import DataFrame.Internal.Column (
    Bitmap,
    Column (..),
    bitmapTestBit,
    buildBitmapFromValid,
 )
import DataFrame.Internal.DataFrame (DataFrame (..), columnIndices, getColumn)
import DataFrame.Operations.Aggregation (selectIndices)
import DataFrame.Operations.Core (insertColumn)
import Type.Reflection (typeRep)

data FillDir = FillForward | FillBackward

{- | Replace each null cell with the most recent earlier non-null
value.  Leading nulls — those with no predecessor — stay null, so the
output remains a nullable column.  Pandas: @df["x"].ffill()@.
-}
fillForward :: T.Text -> DataFrame -> DataFrame
fillForward name df = case getColumn name df of
    Nothing -> throw (colNotFound name df "fillForward")
    Just col -> insertColumn name (fillColumn FillForward col) df

{- | Replace each null cell with the next later non-null value.
Trailing nulls stay null.  Pandas: @df["x"].bfill()@.
-}
fillBackward :: T.Text -> DataFrame -> DataFrame
fillBackward name df = case getColumn name df of
    Nothing -> throw (colNotFound name df "fillBackward")
    Just col -> insertColumn name (fillColumn FillBackward col) df

{- | Linearly interpolate null cells using the nearest valid endpoints
on either side.  Restricted to 'Int' / 'Double' columns; 'Int'
columns are widened to 'Double' on the way out.  Leading and trailing
nulls — without two surrounding endpoints — stay null.  Pandas:
@df["x"].interpolate()@.
-}
interpolateLinear :: T.Text -> DataFrame -> DataFrame
interpolateLinear name df = case getColumn name df of
    Nothing -> throw (colNotFound name df "interpolateLinear")
    Just col -> insertColumn name (interpolateColumn col) df

{- | Generic positional fill for a single column.  Non-nullable
columns return unchanged (the operation is a no-op).
-}
fillColumn :: FillDir -> Column -> Column
fillColumn _ col@(BoxedColumn Nothing _) = col
fillColumn _ col@(UnboxedColumn Nothing _) = col
fillColumn dir (BoxedColumn (Just bm) v) =
    let !n = VB.length v
        (validity, lastValid) = fillScan dir bm n
        out = VB.generate n $ \i ->
            let src = case lastValid VU.!? i of
                    Just k | k >= 0 -> k
                    _ -> i
             in VB.unsafeIndex v src
        bm' =
            if VU.any (== 0) validity
                then Just (buildBitmapFromValid validity)
                else Nothing
     in BoxedColumn bm' out
fillColumn dir (UnboxedColumn (Just bm) v) =
    let !n = VU.length v
        (validity, lastValid) = fillScan dir bm n
        out = VU.generate n $ \i ->
            let src = case lastValid VU.!? i of
                    Just k | k >= 0 -> k
                    _ -> i
             in VU.unsafeIndex v src
        bm' =
            if VU.any (== 0) validity
                then Just (buildBitmapFromValid validity)
                else Nothing
     in UnboxedColumn bm' out

{- | Walk the bitmap in the direction implied by 'FillDir' and emit
two vectors: an updated @Word8@ validity mask, and a "source index"
vector @lastValid@ where @lastValid[i] = j@ means cell @i@ should
borrow its value from cell @j@ (or @-1@ if no neighbour was found).
-}
fillScan :: FillDir -> Bitmap -> Int -> (VU.Vector Word8, VU.Vector Int)
fillScan dir bm n = runST $ do
    validityMv <- VUM.unsafeNew n
    sourceMv <- VUM.unsafeNew n
    let walk f0 step iEnd = do
            let go !i !lastSeen
                    | i == iEnd = pure ()
                    | otherwise = do
                        let valid = bitmapTestBit bm i
                            newLast = if valid then i else lastSeen
                        VUM.unsafeWrite sourceMv i newLast
                        VUM.unsafeWrite validityMv i (if valid || newLast >= 0 then 1 else 0)
                        go (i + step) newLast
            go f0 (-1 :: Int)
    case dir of
        FillForward -> walk 0 1 n
        FillBackward -> walk (n - 1) (-1) (-1)
    validity <- VU.unsafeFreeze validityMv
    source <- VU.unsafeFreeze sourceMv
    pure (validity, source)

{- | Concrete numeric interpolation.  Pulls the underlying 'Double'
data (widening 'Int' columns) and walks the bitmap; null runs between
two valid endpoints are linearly blended, runs without two endpoints
are kept null.
-}
interpolateColumn :: Column -> Column
interpolateColumn col@(BoxedColumn _ _) = col
interpolateColumn col@(UnboxedColumn Nothing _) = col
interpolateColumn (UnboxedColumn (Just bm) (v :: VU.Vector a)) =
    case testEquality (typeRep @a) (typeRep @Double) of
        Just Refl -> interpolateDouble bm v
        Nothing -> case testEquality (typeRep @a) (typeRep @Int) of
            Just Refl ->
                interpolateDouble bm (VU.map fromIntegral v :: VU.Vector Double)
            Nothing ->
                throw
                    ( InternalException
                        "interpolateLinear: only Int / Double columns supported"
                    )

interpolateDouble :: Bitmap -> VU.Vector Double -> Column
interpolateDouble bm v = runST $ do
    let !n = VU.length v
    outMv <- VUM.unsafeNew n
    validMv <- VUM.unsafeNew n
    let go !i =
            when (i < n) $ do
                if bitmapTestBit bm i
                    then do
                        VUM.unsafeWrite outMv i (VU.unsafeIndex v i)
                        VUM.unsafeWrite validMv i 1
                        go (i + 1)
                    else do
                        -- find next valid index
                        let findNext !j
                                | j >= n = j
                                | bitmapTestBit bm j = j
                                | otherwise = findNext (j + 1)
                            nextValid = findNext (i + 1)
                            prevValid = findPrev (i - 1)
                        if prevValid < 0 || nextValid >= n
                            then do
                                VUM.unsafeWrite outMv i 0
                                VUM.unsafeWrite validMv i 0
                                go (i + 1)
                            else do
                                let lo = VU.unsafeIndex v prevValid
                                    hi = VU.unsafeIndex v nextValid
                                    span_ = fromIntegral (nextValid - prevValid) :: Double
                                    offset = fromIntegral (i - prevValid) :: Double
                                    interp = lo + (hi - lo) * (offset / span_)
                                VUM.unsafeWrite outMv i interp
                                VUM.unsafeWrite validMv i 1
                                go (i + 1)
        findPrev !j
            | j < 0 = -1
            | bitmapTestBit bm j = j
            | otherwise = findPrev (j - 1)
    go 0
    validity <- VU.unsafeFreeze validMv
    out <- VU.unsafeFreeze outMv
    pure $
        if VU.any (== 0) validity
            then UnboxedColumn (Just (buildBitmapFromValid validity)) out
            else UnboxedColumn Nothing out

-- ---------------------------------------------------------------------
-- dropna
-- ---------------------------------------------------------------------

{- | How aggressively 'dropna' culls rows. -}
data DropnaPolicy
    = -- | Drop a row if /any/ of the considered columns is null.  Pandas: @how='any'@.
      DropAny
    | -- | Drop a row only if /all/ considered columns are null.  Pandas: @how='all'@.
      DropAll
    | -- | Drop a row if it has fewer than @n@ non-null cells across the considered columns.  Pandas: @thresh=n@.
      DropThresh !Int
    deriving (Eq, Show)

{- | Drop rows that violate a null-count policy.  When @subset@ is
empty, all columns participate; otherwise only the named ones are
inspected.  Output preserves the original row order.

This generalises the existing 'filterAllJust' / 'filterAllNothing'
helpers, which only support the all-or-nothing extremes and assume
every column participates.
-}
dropna :: DropnaPolicy -> [T.Text] -> DataFrame -> DataFrame
dropna policy subset df =
    let cols = case subset of
            [] -> M.keys (columnIndices df)
            xs -> xs
        ncols = length cols
        n = fst (dataframeDimensions df)
        nullChecks = map (\c -> nullMaskOfColumn (getColumn c df)) cols
        keepRow i =
            let nullsHere = length [() | f <- nullChecks, f i]
                nonNulls = ncols - nullsHere
             in case policy of
                    DropAny -> nullsHere == 0
                    DropAll -> nullsHere < ncols
                    DropThresh k -> nonNulls >= k
        keptIdx = VU.fromList [i | i <- [0 .. n - 1], keepRow i]
     in selectIndices keptIdx df

-- | Return a function that, given row index, reports whether the cell is null.
nullMaskOfColumn :: Maybe Column -> Int -> Bool
nullMaskOfColumn Nothing = const True
nullMaskOfColumn (Just (BoxedColumn Nothing _)) = const False
nullMaskOfColumn (Just (UnboxedColumn Nothing _)) = const False
nullMaskOfColumn (Just (BoxedColumn (Just bm) v)) = \i ->
    i >= VB.length v || not (bitmapTestBit bm i)
nullMaskOfColumn (Just (UnboxedColumn (Just bm) v)) = \i ->
    i >= VU.length v || not (bitmapTestBit bm i)

colNotFound :: T.Text -> DataFrame -> T.Text -> DataFrameException
colNotFound name df callSite =
    ColumnsNotFoundException [name] callSite (M.keys (columnIndices df))
