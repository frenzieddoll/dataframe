{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Wide ⇄ long reshapers and one-hot encoding.

  * 'melt'       — wide → long.  Value columns are stacked into a
                    single long column; id columns are replicated.
                    Pandas: @pd.melt@.
  * 'explode'    — list-valued column → one row per list element,
                    other columns broadcast.  Pandas: @df.explode@.
  * 'getDummies' — one-hot encoding for a non-null 'Text' column.
                    Pandas: @pd.get_dummies@.
-}
module DataFrame.Operations.Reshape (
    melt,
    explode,
    getDummies,
    pivotSum,
) where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Vector as VB
import qualified Data.Vector.Unboxed as VU

import Control.Exception (throw)
import DataFrame.Errors (DataFrameException (..))
import DataFrame.Internal.Column (
    Column (..),
    Columnable,
    atIndicesStable,
    concatColumns,
    fromList,
    toList,
 )
import DataFrame.Internal.DataFrame (DataFrame (..), columnIndices, getColumn)
import DataFrame.Operations.Core (
    columnNames,
    fromNamedColumns,
    insertColumn,
 )

{- | Stack a set of "value" columns into a single long column.  All
value columns must share an element type; if they don't, group them
by type and call 'melt' once per group.

@
  melt idCols valueCols df
@

produces a frame with columns

@
  idCols ++ ["variable", "value"]
@

and @nRows df * length valueCols@ rows.  When @valueCols@ is empty,
defaults to "every column not in @idCols@".
-}
melt :: [T.Text] -> [T.Text] -> DataFrame -> DataFrame
melt idCols valueCols0 df =
    let allCols = columnNames df
        valueCols = case valueCols0 of
            [] -> [c | c <- allCols, c `notElem` idCols]
            xs -> xs
        n = fst (dataframeDimensions df)
        k = length valueCols
        -- Row layout: for source row i we emit k rows (one per value col).
        -- Output row r = i*k + j  ↦  input row i, value col j.
        rowIdx = VU.fromList [r `Prelude.div` k | r <- [0 .. n * k - 1]]
        idColsExpanded =
            [ (c, atIndicesStable rowIdx (lookupCol c))
            | c <- idCols
            ]
        lookupCol c = case getColumn c df of
            Just col -> col
            Nothing -> throw (colNotFound c df "melt")
        variableValues = concat (replicate n valueCols)
        variableCol = fromList variableValues
        -- For each source row i, gather (col0[i], col1[i], ...,
        -- col_{k-1}[i]) and concat them in order.  Doing it via
        -- atIndicesStable lets concatColumns handle the per-cell type
        -- consistency check.
        valueCol =
            buildValueColumn n k valueCols (map lookupCol valueCols)
     in fromNamedColumns
            ( idColsExpanded
                ++ [("variable", variableCol), ("value", valueCol)]
            )

buildValueColumn :: Int -> Int -> [T.Text] -> [Column] -> Column
buildValueColumn _ _ _ [] = fromList ([] :: [Int])
buildValueColumn n _ _ cols =
    -- Build the value column by gathering, for each row i, one cell
    -- per source column.  Concatenate the per-row Columns top-down.
    let perRow i =
            case map (atIndicesStable (VU.singleton i)) cols of
                [] -> fromList ([] :: [Int])
                (s : ss) ->
                    case foldlEither concatColumns s ss of
                        Left e -> throw e
                        Right c -> c
        firstRow = perRow 0
        restRows = map perRow [1 .. n - 1]
     in case foldlEither concatColumns firstRow restRows of
            Left e -> throw e
            Right c -> c
  where
    foldlEither ::
        (a -> b -> Either e a) -> a -> [b] -> Either e a
    foldlEither _ acc [] = Right acc
    foldlEither f acc (x : xs) = case f acc x of
        Left e -> Left e
        Right acc' -> foldlEither f acc' xs

{- | One row per list element.  The named column must contain @[a]@
values; every other column has its row duplicated @length xs@ times,
and empty lists drop the row entirely.  The element type @a@ must be
chosen at the call site via type application:

@
  D.explode \@T.Text "tags" df
@
-}
explode :: forall a. (Columnable a) => T.Text -> DataFrame -> DataFrame
explode col df = case getColumn col df of
    Nothing -> throw (colNotFound col df "explode")
    Just c ->
        let lists = toList @[a] c
            n = length lists
            paired = [(i, x) | (i, xs) <- zip [0 .. n - 1] lists, x <- xs]
            gatherIdx = VU.fromList (map fst paired)
            explodedValues = fromList (map snd paired)
            otherNames = filter (/= col) (columnNames df)
            otherCols =
                [ ( c'
                  , atIndicesStable
                        gatherIdx
                        ( case getColumn c' df of
                            Just inner -> inner
                            Nothing -> error "unreachable: column lookup just succeeded"
                        )
                  )
                | c' <- otherNames
                ]
         in fromNamedColumns (otherCols ++ [(col, explodedValues)])

{- | Create one 'Bool' indicator column per distinct value of @src@.

@
  getDummies "color" df
@

drops the source column and inserts indicator columns named
@"<source>_<value>"@.  Restricted to non-null 'Text' columns; coerce
or impute first if your data is nullable.
-}
getDummies :: T.Text -> DataFrame -> DataFrame
getDummies src df = case getColumn src df of
    Nothing -> throw (colNotFound src df "getDummies")
    Just col -> case asTextValues col of
        Nothing ->
            throw
                ( InternalException
                    ( "getDummies: column "
                        <> src
                        <> " must be a non-nullable Text column"
                    )
                )
        Just values ->
            let categories = uniqueText values
                base = dropColumn src df
                addIndicator acc v =
                    let name = src <> "_" <> v
                        mask =
                            VU.fromList
                                [ x == v
                                | x <- VB.toList values
                                ]
                     in insertColumn
                            name
                            (UnboxedColumn Nothing mask)
                            acc
             in foldl addIndicator base categories

{- | Long → wide pivot with a numeric sum aggregator.

@
  pivotSum idxCols namesCol valuesCol df
@

groups rows by the @idxCols@ tuple, pivots @namesCol@'s distinct
values into separate output columns, and fills each cell with the
sum of the matching rows' @valuesCol@ ('Double'-typed).  Missing
@(index, name)@ combinations become 0.

This is a deliberately narrow Phase-3 pivot — the full
@pivot_table@ (arbitrary aggregator, nullable output, multi-value
columns) needs a follow-up pass for the type-level plumbing around
nullable columns of arbitrary 'Columnable' types.  For everything
that fits "sum of doubles," this is the verb.
-}
pivotSum :: [T.Text] -> T.Text -> T.Text -> DataFrame -> DataFrame
pivotSum idxCols namesCol valuesCol df =
    let n = fst (dataframeDimensions df)
        names =
            case getColumn namesCol df of
                Nothing -> throw (colNotFound namesCol df "pivotSum")
                Just c -> toList @T.Text c
        values =
            case getColumn valuesCol df of
                Nothing -> throw (colNotFound valuesCol df "pivotSum")
                Just c -> toList @Double c
        idxValues =
            [ ( c
              , case getColumn c df of
                    Nothing -> throw (colNotFound c df "pivotSum")
                    Just col -> col
              )
            | c <- idxCols
            ]
        -- Hashable index tuple = list of show'd cells per row.
        indexKey i =
            [ showCell col i
            | (_, col) <- idxValues
            ]
        rows = zip3 [0 .. n - 1] names values
        -- Sum into Map (indexKey, name) → Double.
        cellMap =
            foldl
                ( \acc (i, nm, v) ->
                    M.insertWith (+) (indexKey i, nm) v acc
                )
                M.empty
                rows
        uniqueIndices =
            firstAppearance
                [ indexKey i
                | i <- [0 .. n - 1]
                ]
        uniqueNames = uniqueText (VB.fromList names)
        -- Build id columns: pick first source row for each unique index
        -- tuple and gather.
        indexToRow =
            firstRowPerIndex (zip [0 .. n - 1] (map indexKey [0 .. n - 1]))
        gatherIdx =
            VU.fromList
                [ M.findWithDefault 0 ik indexToRow
                | ik <- uniqueIndices
                ]
        idIndicatorCols =
            [ (c, atIndicesStable gatherIdx col)
            | (c, col) <- idxValues
            ]
        valueColsByName =
            [ ( nm
              , UnboxedColumn Nothing $
                    VU.fromList
                        [ M.findWithDefault 0.0 (ik, nm) cellMap
                        | ik <- uniqueIndices
                        ]
              )
            | nm <- uniqueNames
            ]
     in fromNamedColumns (idIndicatorCols ++ valueColsByName)

{- | Render one cell of a column as a 'String' for use as a Map key.
This is intentionally generic; we don't need the rendering to round-
trip, just to be distinct for distinct values.  Trades speed for
type-erasure simplicity. -}
showCell :: Column -> Int -> String
showCell (BoxedColumn _ v) i = show (v VB.! i)
showCell (UnboxedColumn _ v) i = show (v VU.! i)

firstAppearance :: (Ord a) => [a] -> [a]
firstAppearance xs =
    let dedup _ [] = []
        dedup seen (x : rest)
            | S.member x seen = dedup seen rest
            | otherwise = x : dedup (S.insert x seen) rest
     in dedup S.empty xs

firstRowPerIndex :: (Ord k) => [(Int, k)] -> M.Map k Int
firstRowPerIndex =
    foldl
        ( \acc (i, k) -> M.insertWith (\_ existing -> existing) k i acc
        )
        M.empty

uniqueText :: VB.Vector T.Text -> [T.Text]
uniqueText vs =
    let dedup _ [] = []
        dedup seen (x : xs)
            | S.member x seen = dedup seen xs
            | otherwise = x : dedup (S.insert x seen) xs
     in dedup S.empty (VB.toList vs)

asTextValues :: Column -> Maybe (VB.Vector T.Text)
asTextValues col@(BoxedColumn Nothing _) =
    Just (VB.fromList (toList @T.Text col))
asTextValues _ = Nothing

{- | O(n) Drop a column from a frame.  Kept local so this module
doesn't depend on 'DataFrame.Operations.Subset.exclude' just to nuke
one column. -}
dropColumn :: T.Text -> DataFrame -> DataFrame
dropColumn name df =
    let idx = columnIndices df
     in case M.lookup name idx of
            Nothing -> df
            Just i ->
                let cols =
                        VB.fromList
                            [ columns df VB.! j
                            | j <- [0 .. VB.length (columns df) - 1]
                            , j /= i
                            ]
                    keptNames =
                        [ n
                        | (n, k) <- L.sortOn snd (M.toList idx)
                        , k /= i
                        ]
                    newIdx = M.fromList (zip keptNames [0 ..])
                    (rows, _) = dataframeDimensions df
                 in df
                        { columns = cols
                        , columnIndices = newIdx
                        , dataframeDimensions = (rows, length keptNames)
                        }

colNotFound :: T.Text -> DataFrame -> T.Text -> DataFrameException
colNotFound name df callSite =
    ColumnsNotFoundException [name] callSite (M.keys (columnIndices df))
