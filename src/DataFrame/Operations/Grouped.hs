{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Group-aware verbs that the existing 'aggregate' / 'Expr.over' surface
does not cover:

  * 'transformBy'  — like @aggregate@ but broadcasts each result back
                      to the original row count.  Pandas: @gb.transform(...)@.
  * 'groupFilter'  — keep only the rows of groups whose aggregate
                      satisfies a predicate.  Pandas: @gb.filter(...)@.
  * 'groupHead'    — first N rows of every group.  Pandas: @gb.head(n)@.
  * 'groupTail'    — last N rows of every group.  Pandas: @gb.tail(n)@.
  * 'groupNth'     — Nth row of every group (0-indexed).  Pandas: @gb.nth(n)@.
  * 'cumcount'     — within-group running 0-based index.  Pandas:
                      @gb.cumcount()@.
-}
module DataFrame.Operations.Grouped (
    transformBy,
    groupFilter,
    groupHead,
    groupTail,
    groupNth,
    cumcount,
) where

import qualified Data.Text as T
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM

import Control.Monad.ST (runST)
import DataFrame.Internal.DataFrame (DataFrame (..), GroupedDataFrame (..))
import DataFrame.Internal.Expression (Expr (..), NamedExpr, UExpr (..))
import DataFrame.Internal.Grouping (groupBy)
import DataFrame.Operations.Aggregation (selectIndices)
import DataFrame.Operations.Core (insertUnboxedVector)
import DataFrame.Operations.Subset (filterWhere)
import DataFrame.Operations.Transformations (derive)

{- | Compute one aggregate per group and broadcast it back to every row.

@
  transformBy ["country"] [("avg", F.mean (F.col \@Double "amount") `as` "ignored")] df
@

is equivalent to repeatedly calling

@
  derive name (Over keys inner)
@

once per @(name, UExpr inner)@ in @aggs@.  All original columns and
the original row order survive.
-}
transformBy :: [T.Text] -> [NamedExpr] -> DataFrame -> DataFrame
transformBy keys aggs df0 =
    foldl
        ( \df (name, UExpr (expr :: Expr a)) ->
            derive name (Over keys expr) df
        )
        df0
        aggs

{- | Keep only rows whose containing /group/ satisfies the predicate.

The predicate is a boolean 'Expr' that may reference aggregations of
the group's columns; it is evaluated once per group via 'Over' and
broadcast back to every member row.  Rows of groups that evaluate to
'False' (or whose predicate would have been 'False' on every member)
are dropped.  pandas: @gb.filter(...)@.
-}
groupFilter :: [T.Text] -> Expr Bool -> DataFrame -> DataFrame
groupFilter keys predicate = filterWhere (Over keys predicate)

-- ---------------------------------------------------------------------
-- Positional within-group selectors
-- ---------------------------------------------------------------------

{- | Keep the first @n@ rows of every group, preserving original row order. -}
groupHead :: Int -> [T.Text] -> DataFrame -> DataFrame
groupHead n keys df =
    let positions = withinGroupPositions keys df
        keep i p =
            i `seq`
                p < n
        keptIdx =
            VU.fromList
                [ i
                | i <- [0 .. fst (dataframeDimensions df) - 1]
                , keep i (VU.unsafeIndex positions i)
                ]
     in selectIndices keptIdx df

{- | Keep the last @n@ rows of every group, preserving original row order. -}
groupTail :: Int -> [T.Text] -> DataFrame -> DataFrame
groupTail n keys df =
    let positions = withinGroupPositions keys df
        sizes = groupSizes keys df
        Grouped _ _ _ _ rtg = groupBy keys df
        keptIdx =
            VU.fromList
                [ i
                | i <- [0 .. fst (dataframeDimensions df) - 1]
                , let g = VU.unsafeIndex rtg i
                      p = VU.unsafeIndex positions i
                      sz = VU.unsafeIndex sizes g
                 , p >= sz - n
                ]
     in selectIndices keptIdx df

{- | Keep the @n@-th row of every group (0-indexed).  Groups with
fewer than @n + 1@ rows contribute nothing. -}
groupNth :: Int -> [T.Text] -> DataFrame -> DataFrame
groupNth n keys df =
    let positions = withinGroupPositions keys df
        keptIdx =
            VU.fromList
                [ i
                | i <- [0 .. fst (dataframeDimensions df) - 1]
                , VU.unsafeIndex positions i == n
                ]
     in selectIndices keptIdx df

{- | Add an 'Int' column named @dst@ whose value at row @i@ is the
0-based position of @i@ within its group.  pandas: @gb.cumcount()@. -}
cumcount :: T.Text -> [T.Text] -> DataFrame -> DataFrame
cumcount dst keys df =
    let positions = withinGroupPositions keys df
     in insertUnboxedVector dst positions df

-- ---------------------------------------------------------------------
-- Internals
-- ---------------------------------------------------------------------

{- | Build a length-@n@ vector @pos@ where @pos[i]@ is the 0-based
position of row @i@ within its group.  Performed in a single pass
over @rowToGroup@. -}
withinGroupPositions :: [T.Text] -> DataFrame -> VU.Vector Int
withinGroupPositions keys df = runST $ do
    let Grouped _ _ _ offs rtg = groupBy keys df
        ngroups = max 0 (VU.length offs - 1)
        n = fst (dataframeDimensions df)
    countersMv <- VUM.replicate ngroups (0 :: Int)
    posMv <- VUM.unsafeNew n
    let loop !i
            | i >= n = pure ()
            | otherwise = do
                let g = VU.unsafeIndex rtg i
                cur <- VUM.unsafeRead countersMv g
                VUM.unsafeWrite posMv i cur
                VUM.unsafeWrite countersMv g (cur + 1)
                loop (i + 1)
    loop 0
    VU.unsafeFreeze posMv

{- | Length-@ngroups@ vector of group sizes, computed from the
'offsets' field of 'groupBy'. -}
groupSizes :: [T.Text] -> DataFrame -> VU.Vector Int
groupSizes keys df =
    let Grouped _ _ _ offs _ = groupBy keys df
        ngroups = max 0 (VU.length offs - 1)
     in VU.generate ngroups $ \g ->
            VU.unsafeIndex offs (g + 1) - VU.unsafeIndex offs g
