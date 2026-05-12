{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | HUnit tests for the Phase 4 group-aware verbs.
module Operations.PhaseFour (tests) where

import qualified Data.Text as T
import qualified DataFrame as D
import qualified DataFrame.Functions as F
import qualified DataFrame.Internal.Column as DI
import qualified DataFrame.Internal.DataFrame as DI

import DataFrame.Operators
import Test.HUnit

intCol :: T.Text -> D.DataFrame -> [Int]
intCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Int c

doubleCol :: T.Text -> D.DataFrame -> [Double]
doubleCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @Double c

textCol :: T.Text -> D.DataFrame -> [T.Text]
textCol name df = case DI.getColumn name df of
    Nothing -> error ("missing column: " <> T.unpack name)
    Just c -> DI.toList @T.Text c

sampleDf :: D.DataFrame
sampleDf =
    D.fromNamedColumns
        [ ("k", DI.fromList (["a", "a", "a", "b", "b", "c"] :: [T.Text]))
        , ("v", DI.fromList ([1, 2, 3, 10, 20, 100] :: [Int]))
        ]

-- ---------------------------------------------------------------------
-- transformBy
-- ---------------------------------------------------------------------

transformByGroupMean :: Test
transformByGroupMean =
    TestLabel "transformBy_group_mean" $ TestCase $ do
        let out =
                D.transformBy
                    ["k"]
                    ["kmean" .= F.mean (F.col @Int "v")]
                    sampleDf
        -- Mean per group: a=2.0, b=15.0, c=100.0.  Same row order.
        assertEqual "kmean broadcast" 6 (D.nRows out)
        assertEqual
            "kmean values follow original row order"
            [2.0, 2.0, 2.0, 15.0, 15.0, 100.0]
            (doubleCol "kmean" out)
        -- Original columns survive
        assertEqual "k preserved" ["a", "a", "a", "b", "b", "c"] (textCol "k" out)

-- ---------------------------------------------------------------------
-- groupFilter
-- ---------------------------------------------------------------------

groupFilterKeepsAboveSum :: Test
groupFilterKeepsAboveSum =
    TestLabel "groupFilter_sum_threshold" $ TestCase $ do
        -- Group sums: a=6, b=30, c=100.  Drop the group whose sum < 10.
        let out =
                D.groupFilter
                    ["k"]
                    (F.sum (F.col @Int "v") .>. F.lit (10 :: Int))
                    sampleDf
        -- Only groups b (sum=30) and c (sum=100) survive: 3 rows.
        assertEqual "rows kept" 3 (D.nRows out)
        assertEqual
            "ks kept (in original order)"
            ["b", "b", "c"]
            (textCol "k" out)

-- ---------------------------------------------------------------------
-- groupHead / groupTail / groupNth / cumcount
-- ---------------------------------------------------------------------

groupHeadTwo :: Test
groupHeadTwo =
    TestLabel "groupHead_2" $ TestCase $ do
        let out = D.groupHead 2 ["k"] sampleDf
        -- a's first 2 = rows 0,1; b's first 2 = rows 3,4; c only has 1.
        assertEqual "rows" 5 (D.nRows out)
        assertEqual "ks" ["a", "a", "b", "b", "c"] (textCol "k" out)
        assertEqual "vs" [1, 2, 10, 20, 100] (intCol "v" out)

groupTailOne :: Test
groupTailOne =
    TestLabel "groupTail_1" $ TestCase $ do
        let out = D.groupTail 1 ["k"] sampleDf
        -- a last = row 2 (v=3); b last = row 4 (v=20); c last = row 5 (v=100).
        assertEqual "rows" 3 (D.nRows out)
        assertEqual "ks" ["a", "b", "c"] (textCol "k" out)
        assertEqual "vs" [3, 20, 100] (intCol "v" out)

groupNthZero :: Test
groupNthZero =
    TestLabel "groupNth_0" $ TestCase $ do
        let out = D.groupNth 0 ["k"] sampleDf
        assertEqual "rows" 3 (D.nRows out)
        assertEqual "ks" ["a", "b", "c"] (textCol "k" out)
        assertEqual "vs" [1, 10, 100] (intCol "v" out)

groupNthOutOfRange :: Test
groupNthOutOfRange =
    TestLabel "groupNth_out_of_range_drops_groups" $ TestCase $ do
        -- nth=2 → a has v=3, b has no third row, c neither.
        let out = D.groupNth 2 ["k"] sampleDf
        assertEqual "rows" 1 (D.nRows out)
        assertEqual "ks" ["a"] (textCol "k" out)

cumcountBasic :: Test
cumcountBasic =
    TestLabel "cumcount_basic" $ TestCase $ do
        let out = D.cumcount "ord" ["k"] sampleDf
        -- Within-group 0-based index, preserving original row order.
        assertEqual "rows" 6 (D.nRows out)
        assertEqual "ord" [0, 1, 2, 0, 1, 0] (intCol "ord" out)

-- ---------------------------------------------------------------------

tests :: [Test]
tests =
    [ transformByGroupMean
    , groupFilterKeepsAboveSum
    , groupHeadTwo
    , groupTailOne
    , groupNthZero
    , groupNthOutOfRange
    , cumcountBasic
    ]
