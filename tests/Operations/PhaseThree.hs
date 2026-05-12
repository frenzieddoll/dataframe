{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | HUnit tests for the Phase 3 reshape additions: melt, explode,
-- getDummies, pivotSum.
module Operations.PhaseThree (tests) where

import qualified Data.List as L
import qualified Data.Text as T
import qualified DataFrame as D
import qualified DataFrame.Internal.Column as DI
import qualified DataFrame.Internal.DataFrame as DI

import Test.HUnit

textCol :: T.Text -> D.DataFrame -> [T.Text]
textCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @T.Text c

intCol :: T.Text -> D.DataFrame -> [Int]
intCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Int c

doubleCol :: T.Text -> D.DataFrame -> [Double]
doubleCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Double c

boolCol :: T.Text -> D.DataFrame -> [Bool]
boolCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Bool c

-- ---------------------------------------------------------------------
-- melt
-- ---------------------------------------------------------------------

meltBasic :: Test
meltBasic =
    TestLabel "melt_basic" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("id", DI.fromList (["A", "B"] :: [T.Text]))
                    , ("x", DI.fromList ([1, 2] :: [Int]))
                    , ("y", DI.fromList ([10, 20] :: [Int]))
                    ]
            out = D.melt ["id"] ["x", "y"] df
        assertEqual "rows" 4 (D.nRows out)
        assertEqual "ids" ["A", "A", "B", "B"] (textCol "id" out)
        assertEqual "variable" ["x", "y", "x", "y"] (textCol "variable" out)
        assertEqual "value" [1, 10, 2, 20] (intCol "value" out)

meltDefaultValueCols :: Test
meltDefaultValueCols =
    TestLabel "melt_default_value_cols" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("id", DI.fromList (["A"] :: [T.Text]))
                    , ("x", DI.fromList ([1] :: [Int]))
                    , ("y", DI.fromList ([10] :: [Int]))
                    ]
            out = D.melt ["id"] [] df
        assertEqual "rows" 2 (D.nRows out)
        assertEqual "variable" ["x", "y"] (textCol "variable" out)

-- ---------------------------------------------------------------------
-- explode
-- ---------------------------------------------------------------------

explodeInts :: Test
explodeInts =
    TestLabel "explode_int_lists" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("id", DI.fromList (["A", "B", "C"] :: [T.Text]))
                    , ("xs", DI.fromList ([[1, 2, 3], [], [4]] :: [[Int]]))
                    ]
            out = D.explode @Int "xs" df
        assertEqual "rows" 4 (D.nRows out)
        assertEqual "ids broadcast" ["A", "A", "A", "C"] (textCol "id" out)
        assertEqual "xs flattened" [1, 2, 3, 4] (intCol "xs" out)

-- ---------------------------------------------------------------------
-- getDummies
-- ---------------------------------------------------------------------

dummiesBasic :: Test
dummiesBasic =
    TestLabel "getDummies_basic" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("color", DI.fromList (["red", "blue", "red", "green"] :: [T.Text]))
                    , ("v", DI.fromList ([1, 2, 3, 4] :: [Int]))
                    ]
            out = D.getDummies "color" df
        -- source column dropped
        case DI.getColumn "color" out of
            Just _ -> assertFailure "color column should be dropped"
            Nothing -> pure ()
        -- three indicator columns inserted, plus v
        assertEqual
            "indicator cols present"
            (L.sort ["v", "color_red", "color_blue", "color_green"])
            (L.sort (D.columnNames out))
        assertEqual "color_red mask" [True, False, True, False] (boolCol "color_red" out)
        assertEqual "color_blue mask" [False, True, False, False] (boolCol "color_blue" out)

-- ---------------------------------------------------------------------
-- pivotSum
-- ---------------------------------------------------------------------

pivotSumBasic :: Test
pivotSumBasic =
    TestLabel "pivotSum_basic" $ TestCase $ do
        let df =
                D.fromNamedColumns
                    [ ("region", DI.fromList (["W", "W", "E", "E", "W"] :: [T.Text]))
                    , ("product", DI.fromList (["a", "b", "a", "b", "a"] :: [T.Text]))
                    , ( "sales"
                      , DI.fromList ([10.0, 20.0, 5.0, 7.0, 3.0] :: [Double])
                      )
                    ]
            out = D.pivotSum ["region"] "product" "sales" df
        assertEqual "row count = #unique regions" 2 (D.nRows out)
        -- The unique product names define new columns.
        assertEqual
            "columns present"
            (L.sort ["region", "a", "b"])
            (L.sort (D.columnNames out))
        -- W: a = 10+3 = 13, b = 20.  E: a = 5, b = 7.
        let regions = textCol "region" out
            aVals = doubleCol "a" out
            bVals = doubleCol "b" out
            paired = L.sort (zip3 regions aVals bVals)
        assertEqual "pivot cells" [("E", 5.0, 7.0), ("W", 13.0, 20.0)] paired

-- ---------------------------------------------------------------------

tests :: [Test]
tests =
    [ meltBasic
    , meltDefaultValueCols
    , explodeInts
    , dummiesBasic
    , pivotSumBasic
    ]
