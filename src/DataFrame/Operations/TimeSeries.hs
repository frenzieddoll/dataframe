{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Lagged-column and rolling-window operations.

Restricted to 'Int' / 'Double' non-nullable source columns; output is
either a same-type column with shifted-out slots marked null, or
(for 'diff' / 'pctChange') a 'Double' nullable column.

The fully time-aware verbs ('resample', 'mergeAsof', tz-aware
arithmetic) belong in a follow-up pass: they need a typed time-index
abstraction (currently 'Day' / 'UTCTime' / 'LocalTime' are treated
as opaque boxed cells with no ordering invariant).
-}
module DataFrame.Operations.TimeSeries (
    shift,
    diff,
    pctChange,
    rollingSum,
    rollingMean,
    rollingMin,
    rollingMax,
) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector as VB
import qualified Data.Vector.Unboxed as VU

import Control.Exception (throw)
import Data.Type.Equality (TestEquality (..), type (:~:) (Refl))
import DataFrame.Errors (DataFrameException (..))
import DataFrame.Internal.Column (
    Column (..),
    Columnable,
    fromMaybeVec,
 )
import DataFrame.Internal.DataFrame (DataFrame (..), columnIndices, getColumn)
import DataFrame.Operations.Core (insertColumn)
import Data.Typeable (Typeable)
import Type.Reflection (typeRep)

{- | Shift the column down by @n@ rows when @n > 0@, up by @-n@ when
@n < 0@.  Shifted-out cells become null, so the output column is
@Maybe a@.  pandas: @df["x"].shift(n)@.

Restricted to non-nullable 'Int' or 'Double' columns; impute or
'fillForward' first if the source already has nulls.
-}
shift :: Int -> T.Text -> T.Text -> DataFrame -> DataFrame
shift n src dst df = case getColumn src df of
    Nothing -> throw (colNotFound src df "shift")
    Just (UnboxedColumn (Just _) _) ->
        throw
            (InternalException "shift: nullable source not yet supported")
    Just (UnboxedColumn Nothing (v :: VU.Vector a)) ->
        case testEquality (typeRep @a) (typeRep @Int) of
            Just Refl -> insertColumn dst (shiftUnboxed n v) df
            Nothing -> case testEquality (typeRep @a) (typeRep @Double) of
                Just Refl -> insertColumn dst (shiftUnboxed n v) df
                Nothing ->
                    throw (numericMismatch "shift" src)
    Just _ -> throw (numericMismatch "shift" src)

shiftUnboxed ::
    forall a. (VU.Unbox a, Columnable a) => Int -> VU.Vector a -> Column
shiftUnboxed n v =
    let !len = VU.length v
        cell i =
            let src = i - n
             in if src < 0 || src >= len
                    then Nothing
                    else Just (VU.unsafeIndex v src)
     in fromMaybeVec @a (VB.generate len cell)

{- | Discrete first difference: @out[i] = src[i] - src[i-1]@.  The
first row (@i = 0@) is null.  pandas: @df["x"].diff()@.

Output is a 'Maybe Double' column regardless of whether the source is
'Int' or 'Double' (matching pandas' upcasting behaviour).
-}
diff :: T.Text -> T.Text -> DataFrame -> DataFrame
diff src dst df = case getColumn src df of
    Nothing -> throw (colNotFound src df "diff")
    Just (UnboxedColumn (Just _) _) ->
        throw (InternalException "diff: nullable source not yet supported")
    Just (UnboxedColumn Nothing (v :: VU.Vector a)) ->
        case asDoubles @a v of
            Nothing -> throw (numericMismatch "diff" src)
            Just ds ->
                let n = VU.length ds
                    cell i
                        | i == 0 = Nothing
                        | otherwise =
                            Just
                                ( VU.unsafeIndex ds i - VU.unsafeIndex ds (i - 1)
                                )
                 in insertColumn dst (fromMaybeVec @Double (VB.generate n cell)) df
    Just _ -> throw (numericMismatch "diff" src)

{- | Percentage change: @out[i] = (src[i] - src[i-1]) / src[i-1]@.
Row 0 is null.  Division by zero produces @+/-Infinity@ — consumers
should clamp or filter as appropriate.  pandas: @df["x"].pct_change()@.
-}
pctChange :: T.Text -> T.Text -> DataFrame -> DataFrame
pctChange src dst df = case getColumn src df of
    Nothing -> throw (colNotFound src df "pctChange")
    Just (UnboxedColumn (Just _) _) ->
        throw (InternalException "pctChange: nullable source not yet supported")
    Just (UnboxedColumn Nothing (v :: VU.Vector a)) ->
        case asDoubles @a v of
            Nothing -> throw (numericMismatch "pctChange" src)
            Just ds ->
                let n = VU.length ds
                    cell i
                        | i == 0 = Nothing
                        | otherwise =
                            let prev = VU.unsafeIndex ds (i - 1)
                                cur = VU.unsafeIndex ds i
                             in Just ((cur - prev) / prev)
                 in insertColumn dst (fromMaybeVec @Double (VB.generate n cell)) df
    Just _ -> throw (numericMismatch "pctChange" src)

-- ---------------------------------------------------------------------
-- Rolling window aggregates
-- ---------------------------------------------------------------------

{- | Rolling sum over a fixed-size window of @n@ rows.

@out[i]@ is the sum of @src[i-n+1 .. i]@ when @i >= n - 1@, and
'Nothing' otherwise.  pandas: @df["x"].rolling(n).sum()@.

Source must be a non-nullable 'Int' or 'Double' column; result is a
'Maybe Double' column (so the under-filled head rows can carry
nulls without forcing a sentinel value).
-}
rollingSum :: Int -> T.Text -> T.Text -> DataFrame -> DataFrame
rollingSum = rollingFold "rollingSum" (+) 0 id

-- | Rolling mean.  pandas: @.rolling(n).mean()@.
rollingMean :: Int -> T.Text -> T.Text -> DataFrame -> DataFrame
rollingMean n =
    rollingFold "rollingMean" (+) 0 (/ fromIntegral n) n

-- | Rolling minimum.  pandas: @.rolling(n).min()@.
rollingMin :: Int -> T.Text -> T.Text -> DataFrame -> DataFrame
rollingMin = rollingFold "rollingMin" min (1 / 0) id

-- | Rolling maximum.  pandas: @.rolling(n).max()@.
rollingMax :: Int -> T.Text -> T.Text -> DataFrame -> DataFrame
rollingMax = rollingFold "rollingMax" max (-(1 / 0)) id

{- | Inner engine: combiner @f@ + seed @z@ + post-processor @finish@
applied to the @n@-element window ending at row @i@.  The naive
@O(n*window)@ approach is fine for moderate windows; specialised
linear-time variants for sum / mean (running sum) and min / max
(deque) can be slotted in later without changing the API.
-}
rollingFold ::
    T.Text ->
    (Double -> Double -> Double) ->
    Double ->
    (Double -> Double) ->
    Int ->
    T.Text ->
    T.Text ->
    DataFrame ->
    DataFrame
rollingFold opName f z finish window src dst df
    | window < 1 =
        throw
            (InternalException (opName <> ": window size must be >= 1"))
    | otherwise = case getColumn src df of
        Nothing -> throw (colNotFound src df opName)
        Just (UnboxedColumn (Just _) _) ->
            throw
                ( InternalException
                    (opName <> ": nullable source not yet supported")
                )
        Just (UnboxedColumn Nothing (v :: VU.Vector a)) ->
            case asDoubles @a v of
                Nothing -> throw (numericMismatch opName src)
                Just ds ->
                    let n = VU.length ds
                        cell i
                            | i < window - 1 = Nothing
                            | otherwise =
                                let lo = i - window + 1
                                    folded = foldWindow lo i ds
                                 in Just (finish folded)
                        foldWindow lo hi xs =
                            let go !k !acc
                                    | k > hi = acc
                                    | otherwise =
                                        go (k + 1) (f acc (VU.unsafeIndex xs k))
                             in go lo z
                     in insertColumn dst (fromMaybeVec @Double (VB.generate n cell)) df
        Just _ -> throw (numericMismatch opName src)

-- ---------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------

{- | Widen 'Int' or 'Double' vectors to 'Double' so the shift / diff /
rolling kernels can share one implementation.  Returns 'Nothing' for
types we do not handle, so the caller can raise a clean error. -}
asDoubles ::
    forall a.
    (VU.Unbox a, Typeable a) =>
    VU.Vector a ->
    Maybe (VU.Vector Double)
asDoubles v = case testEquality (typeRep @a) (typeRep @Double) of
    Just Refl -> Just v
    Nothing -> case testEquality (typeRep @a) (typeRep @Int) of
        Just Refl -> Just (VU.map fromIntegral v)
        Nothing -> Nothing

numericMismatch :: T.Text -> T.Text -> DataFrameException
numericMismatch op _src =
    InternalException
        ( op
            <> ": only non-nullable Int / Double columns are supported"
        )

colNotFound :: T.Text -> DataFrame -> T.Text -> DataFrameException
colNotFound name df callSite =
    ColumnsNotFoundException [name] callSite (M.keys (columnIndices df))
