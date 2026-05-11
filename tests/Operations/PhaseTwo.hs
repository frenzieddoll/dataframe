{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | HUnit tests for the Phase 2 additions: string ops, cumulative
-- scans, rank, fill / interpolate, dropna, dropDuplicates, duplicated.
module Operations.PhaseTwo (tests) where

import qualified Data.Text as T
import qualified Data.Vector.Unboxed as VU
import qualified DataFrame as D
import qualified DataFrame.Functions as F
import qualified DataFrame.Internal.Column as DI
import qualified DataFrame.Internal.DataFrame as DI

import Test.HUnit

-- ---------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------

intCol :: T.Text -> D.DataFrame -> [Int]
intCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Int c

doubleCol :: T.Text -> D.DataFrame -> [Double]
doubleCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Double c

maybeDoubleCol :: T.Text -> D.DataFrame -> [Maybe Double]
maybeDoubleCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @(Maybe Double) c

boolFromExpr :: T.Text -> D.Expr Bool -> D.DataFrame -> [Bool]
boolFromExpr alias expr df = case DI.getColumn alias (D.derive alias expr df) of
    Nothing -> error ("missing column: " <> T.unpack alias)
    Just c -> DI.toList @Bool c

-- ---------------------------------------------------------------------
-- String ops
-- ---------------------------------------------------------------------

stringDf :: D.DataFrame
stringDf =
    D.fromNamedColumns
        [ ("s", DI.fromList ([" Hello", "world", "Haskell ", "halo"] :: [T.Text]))]

stringContains :: Test
stringContains =
    TestLabel "contains" $ TestCase $
        assertEqual
            "contains \"ll\""
            [True, False, True, False]
            (boolFromExpr "out" (F.contains "ll" (F.col @T.Text "s")) stringDf)

stringStartsWith :: Test
stringStartsWith =
    TestLabel "startsWith" $ TestCase $
        assertEqual
            "startsWith \"ha\" (case-sensitive)"
            [False, False, False, True]
            ( boolFromExpr
                "out"
                (F.startsWith "ha" (F.col @T.Text "s"))
                stringDf
            )

stringStrip :: Test
stringStrip =
    TestLabel "textStrip" $ TestCase $
        assertEqual
            "trim leading/trailing whitespace"
            ["Hello", "world", "Haskell", "halo"]
            ( let
                df' = D.derive "out" (F.textStrip (F.col @T.Text "s")) stringDf
                col = case DI.getColumn "out" df' of
                    Nothing -> error "out missing"
                    Just c -> DI.toList @T.Text c
               in
                col
            )

stringLength :: Test
stringLength =
    TestLabel "textLength" $ TestCase $
        assertEqual
            "textLength"
            [6, 5, 8, 4]
            ( let
                df' = D.derive "out" (F.textLength (F.col @T.Text "s")) stringDf
                col = case DI.getColumn "out" df' of
                    Nothing -> error "out missing"
                    Just c -> DI.toList @Int c
               in
                col
            )

-- ---------------------------------------------------------------------
-- Cumulative scans & rank
-- ---------------------------------------------------------------------

cumsumScalar :: Test
cumsumScalar =
    TestLabel "cumsum_int" $ TestCase $ do
        let df =
                D.fromNamedColumns [("x", DI.fromList ([1, 2, 3, 4] :: [Int]))]
            out = D.cumsum "x" "x_cum" df
        assertEqual "cumsum" [1, 3, 6, 10] (intCol "x_cum" out)

cumprodScalar :: Test
cumprodScalar =
    TestLabel "cumprod_double" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [("x", DI.fromList ([1.0, 2.0, 3.0, 4.0] :: [Double]))]
            out = D.cumprod "x" "x_cum" df
        assertEqual "cumprod" [1.0, 2.0, 6.0, 24.0] (doubleCol "x_cum" out)

cummaxScalar :: Test
cummaxScalar =
    TestLabel "cummax_int" $ TestCase $ do
        let df =
                D.fromNamedColumns [("x", DI.fromList ([3, 1, 4, 1, 5] :: [Int]))]
            out = D.cummax "x" "x_cum" df
        assertEqual "cummax" [3, 3, 4, 4, 5] (intCol "x_cum" out)

rankDense :: Test
rankDense =
    TestLabel "rank_dense" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [("x", DI.fromList ([3.0, 1.0, 4.0, 1.0, 5.0] :: [Double]))]
            out = D.rank D.MethodDense "x" "x_r" df
        assertEqual "dense rank" [2.0, 1.0, 3.0, 1.0, 4.0] (doubleCol "x_r" out)

rankAverage :: Test
rankAverage =
    TestLabel "rank_average" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [("x", DI.fromList ([1.0, 2.0, 2.0, 3.0] :: [Double]))]
            out = D.rank D.MethodAverage "x" "x_r" df
        assertEqual "avg rank" [1.0, 2.5, 2.5, 4.0] (doubleCol "x_r" out)

-- ---------------------------------------------------------------------
-- Fill / interpolate
-- ---------------------------------------------------------------------

ffillSimple :: Test
ffillSimple =
    TestLabel "fillForward_basic" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [("x", DI.fromList ([Just 1.0, Nothing, Nothing, Just 4.0, Nothing] :: [Maybe Double]))]
            out = D.fillForward "x" df
        assertEqual
            "ffill"
            [Just 1.0, Just 1.0, Just 1.0, Just 4.0, Just 4.0]
            (maybeDoubleCol "x" out)

bfillSimple :: Test
bfillSimple =
    TestLabel "fillBackward_basic" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [("x", DI.fromList ([Nothing, Just 2.0, Nothing, Just 4.0, Nothing] :: [Maybe Double]))]
            out = D.fillBackward "x" df
        assertEqual
            "bfill — trailing null stays null"
            [Just 2.0, Just 2.0, Just 4.0, Just 4.0, Nothing]
            (maybeDoubleCol "x" out)

interpolateBasic :: Test
interpolateBasic =
    TestLabel "interpolateLinear" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [("x", DI.fromList ([Just 1.0, Nothing, Nothing, Just 4.0] :: [Maybe Double]))]
            out = D.interpolateLinear "x" df
        assertEqual
            "interp 1..4 → 1, 2, 3, 4"
            [Just 1.0, Just 2.0, Just 3.0, Just 4.0]
            (maybeDoubleCol "x" out)

dropnaAny :: Test
dropnaAny =
    TestLabel "dropna_any" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("a", DI.fromList ([Just 1, Nothing, Just 3] :: [Maybe Int]))
                    , ("b", DI.fromList ([Just 10, Just 20, Nothing] :: [Maybe Int]))
                    ]
            out = D.dropna D.DropAny [] df
        assertEqual "rows after DropAny" 1 (D.nRows out)

dropnaThresh :: Test
dropnaThresh =
    TestLabel "dropna_thresh" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("a", DI.fromList ([Just 1, Nothing, Just 3] :: [Maybe Int]))
                    , ("b", DI.fromList ([Just 10, Just 20, Nothing] :: [Maybe Int]))
                    ]
            out = D.dropna (D.DropThresh 2) [] df
        assertEqual "rows after DropThresh 2" 1 (D.nRows out)

-- ---------------------------------------------------------------------
-- duplicated / dropDuplicates
-- ---------------------------------------------------------------------

dupDfA :: D.DataFrame
dupDfA =
    D.fromNamedColumns
        [ ("k", DI.fromList (["a", "b", "a", "c", "b"] :: [T.Text]))
        , ("v", DI.fromList ([1, 2, 1, 3, 4] :: [Int]))
        ]

dropDupFirst :: Test
dropDupFirst =
    TestLabel "dropDuplicates_first" $ TestCase $ do
        let out = D.dropDuplicates D.KeepFirst ["k"] dupDfA
        assertEqual "rows" 3 (D.nRows out)
        -- The first occurrence of each k is rows 0, 1, 3.
        let ks = case DI.getColumn "k" out of
                Nothing -> error "k missing"
                Just c -> DI.toList @T.Text c
        assertEqual "ks" ["a", "b", "c"] ks

dropDupNone :: Test
dropDupNone =
    TestLabel "dropDuplicates_none" $ TestCase $ do
        let out = D.dropDuplicates D.KeepNone ["k"] dupDfA
        -- Only row with k="c" survives (singleton group).
        assertEqual "rows" 1 (D.nRows out)

duplicatedMark :: Test
duplicatedMark =
    TestLabel "duplicated_mark" $ TestCase $ do
        let out = D.duplicated "is_dup" D.KeepFirst ["k"] dupDfA
            mask = case DI.getColumn "is_dup" out of
                Nothing -> error "is_dup missing"
                Just c -> DI.toList @Int c
        -- Row 2 (second "a") and row 4 (second "b") are duplicates.
        assertEqual "mask" [0, 0, 1, 0, 1] mask

-- ---------------------------------------------------------------------

tests :: [Test]
tests =
    [ stringContains
    , stringStartsWith
    , stringStrip
    , stringLength
    , cumsumScalar
    , cumprodScalar
    , cummaxScalar
    , rankDense
    , rankAverage
    , ffillSimple
    , bfillSimple
    , interpolateBasic
    , dropnaAny
    , dropnaThresh
    , dropDupFirst
    , dropDupNone
    , duplicatedMark
    ]

-- Silence unused-import warnings for helpers we may add in follow-ups.
_unused :: VU.Vector Int
_unused = VU.empty
