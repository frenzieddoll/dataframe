{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
'duplicated' and 'dropDuplicates' — extended versions of the existing
'distinct' helper.  'distinct' is the special case of
@'dropDuplicates' 'KeepFirst' []@.
-}
module DataFrame.Operations.Duplicates (
    duplicated,
    dropDuplicates,
    KeepPolicy (..),
) where

import qualified Data.Text as T
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM

import Control.Monad (forM_)
import Control.Monad.ST (runST)
import DataFrame.Internal.DataFrame (DataFrame (..), GroupedDataFrame (..))
import DataFrame.Internal.Grouping (groupBy)
import DataFrame.Operations.Aggregation (selectIndices)
import DataFrame.Operations.Core (columnNames, insertUnboxedVector)

-- | Which row of each duplicate group to retain.
data KeepPolicy
    = -- | Keep the first occurrence; drop the rest.  pandas: @keep='first'@.
      KeepFirst
    | -- | Keep the last occurrence.  pandas: @keep='last'@.
      KeepLast
    | -- | Drop every row that appears more than once.  pandas: @keep=False@.
      KeepNone
    deriving (Eq, Show)

{- | Remove duplicate rows.  When @subset@ is empty, all columns
participate in the equality check (matching 'distinct'); otherwise
only the named columns determine identity.  The retained row of each
duplicate group is selected by 'KeepPolicy'.  Output preserves
original row order.
-}
dropDuplicates :: KeepPolicy -> [T.Text] -> DataFrame -> DataFrame
dropDuplicates policy subset df =
    let cols = case subset of
            [] -> columnNames df
            xs -> xs
        Grouped _ _ vis offs _ = groupBy cols df
        ngroups = max 0 (VU.length offs - 1)
        kept = pickPerGroup policy vis offs ngroups
        sortedKept = VU.modify sortMV kept
     in selectIndices sortedKept df
  where
    sortMV mv = do
        let n = VUM.length mv
        -- small in-place insertion sort: ngroups is usually small relative to
        -- total rows, and we just need original-order preservation.
        let go !i
                | i >= n = pure ()
                | otherwise = do
                    let inner !j
                            | j <= 0 = pure ()
                            | otherwise = do
                                a <- VUM.unsafeRead mv (j - 1)
                                b <- VUM.unsafeRead mv j
                                if a > b
                                    then do
                                        VUM.unsafeWrite mv (j - 1) b
                                        VUM.unsafeWrite mv j a
                                        inner (j - 1)
                                    else pure ()
                    inner i
                    go (i + 1)
        go 1

{- | Return a 'Bool' column @name@ that is 'True' on rows that are
duplicates under 'KeepPolicy'.  Storage is an unboxed @Int@ (0/1) so
the result fits the existing column kinds; cast / cmp as needed.
-}
duplicated :: T.Text -> KeepPolicy -> [T.Text] -> DataFrame -> DataFrame
duplicated dst policy subset df =
    let cols = case subset of
            [] -> columnNames df
            xs -> xs
        Grouped _ _ vis offs _ = groupBy cols df
        ngroups = max 0 (VU.length offs - 1)
        n = fst (dataframeDimensions df)
        mask = buildMask policy vis offs ngroups n
     in insertUnboxedVector dst mask df

{- | For each duplicate group, choose exactly one row index per the
'KeepPolicy' (or none, for 'KeepNone').
-}
pickPerGroup ::
    KeepPolicy -> VU.Vector Int -> VU.Vector Int -> Int -> VU.Vector Int
pickPerGroup policy vis offs ngroups = runST $ do
    -- Worst case: every group contributes one row.
    mv <- VUM.unsafeNew ngroups
    writtenRef <- VUM.unsafeNew 1
    VUM.unsafeWrite writtenRef 0 0
    forM_ [0 .. ngroups - 1] $ \g -> do
        let lo = VU.unsafeIndex offs g
            hi = VU.unsafeIndex offs (g + 1)
            size = hi - lo
            picked = case policy of
                KeepFirst ->
                    Just (sliceMin vis lo hi)
                KeepLast ->
                    Just (sliceMax vis lo hi)
                KeepNone
                    | size == 1 -> Just (VU.unsafeIndex vis lo)
                    | otherwise -> Nothing
        case picked of
            Nothing -> pure ()
            Just row -> do
                w <- VUM.unsafeRead writtenRef 0
                VUM.unsafeWrite mv w row
                VUM.unsafeWrite writtenRef 0 (w + 1)
    finalW <- VUM.unsafeRead writtenRef 0
    VU.unsafeFreeze (VUM.slice 0 finalW mv)

{- | Linear-scan minimum of @valueIndices[lo..hi)@.  Group sizes are
expected to be small relative to the full frame, so a linear scan
beats sorting. -}
sliceMin :: VU.Vector Int -> Int -> Int -> Int
sliceMin vis lo hi =
    let go !i !best
            | i >= hi = best
            | otherwise =
                let v = VU.unsafeIndex vis i
                 in go (i + 1) (if v < best then v else best)
     in go (lo + 1) (VU.unsafeIndex vis lo)

sliceMax :: VU.Vector Int -> Int -> Int -> Int
sliceMax vis lo hi =
    let go !i !best
            | i >= hi = best
            | otherwise =
                let v = VU.unsafeIndex vis i
                 in go (i + 1) (if v > best then v else best)
     in go (lo + 1) (VU.unsafeIndex vis lo)

{- | Emit a length-@n@ unboxed @Int@ mask (0/1) where each row is
flagged according to 'KeepPolicy'.
-}
buildMask ::
    KeepPolicy -> VU.Vector Int -> VU.Vector Int -> Int -> Int -> VU.Vector Int
buildMask policy vis offs ngroups n = runST $ do
    mv <- VUM.unsafeNew n
    VUM.set mv 0
    forM_ [0 .. ngroups - 1] $ \g -> do
        let lo = VU.unsafeIndex offs g
            hi = VU.unsafeIndex offs (g + 1)
            size = hi - lo
        case policy of
            KeepFirst ->
                if size > 1
                    then
                        let keep = sliceMin vis lo hi
                         in forM_ [lo .. hi - 1] $ \k -> do
                                let row = VU.unsafeIndex vis k
                                if row == keep
                                    then pure ()
                                    else VUM.unsafeWrite mv row 1
                    else pure ()
            KeepLast ->
                if size > 1
                    then
                        let keep = sliceMax vis lo hi
                         in forM_ [lo .. hi - 1] $ \k -> do
                                let row = VU.unsafeIndex vis k
                                if row == keep
                                    then pure ()
                                    else VUM.unsafeWrite mv row 1
                    else pure ()
            KeepNone ->
                if size > 1
                    then forM_ [lo .. hi - 1] $ \k -> do
                        let row = VU.unsafeIndex vis k
                        VUM.unsafeWrite mv row 1
                    else pure ()
    VU.unsafeFreeze mv
