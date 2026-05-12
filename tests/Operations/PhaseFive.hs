{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | HUnit tests for Phase 5 lag / rolling operations.
module Operations.PhaseFive (tests) where

import qualified Data.Text as T
import qualified DataFrame as D
import qualified DataFrame.Internal.Column as DI
import qualified DataFrame.Internal.DataFrame as DI

import Test.HUnit

maybeIntCol :: T.Text -> D.DataFrame -> [Maybe Int]
maybeIntCol name df = case DI.getColumn name df of
    Nothing -> error ("missing: " <> T.unpack name)
    Just c -> DI.toList @(Maybe Int) c

maybeDoubleCol :: T.Text -> D.DataFrame -> [Maybe Double]
maybeDoubleCol name df = case DI.getColumn name df of
    Nothing -> error ("missing: " <> T.unpack name)
    Just c -> DI.toList @(Maybe Double) c

-- ---------------------------------------------------------------------
-- shift
-- ---------------------------------------------------------------------

shiftForward :: Test
shiftForward =
    TestLabel "shift_forward_1" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([1, 2, 3, 4] :: [Int]))]
            out = D.shift 1 "x" "x_lag" df
        assertEqual
            "shift 1 puts a Nothing on top"
            [Nothing, Just 1, Just 2, Just 3]
            (maybeIntCol "x_lag" out)

shiftBackward :: Test
shiftBackward =
    TestLabel "shift_backward_1" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([1, 2, 3, 4] :: [Int]))]
            out = D.shift (-1) "x" "x_lead" df
        assertEqual
            "shift -1 puts a Nothing at the bottom"
            [Just 2, Just 3, Just 4, Nothing]
            (maybeIntCol "x_lead" out)

-- ---------------------------------------------------------------------
-- diff / pctChange
-- ---------------------------------------------------------------------

diffBasic :: Test
diffBasic =
    TestLabel "diff_basic" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([10, 13, 15, 14] :: [Int]))]
            out = D.diff "x" "x_d" df
        assertEqual
            "diff"
            [Nothing, Just 3.0, Just 2.0, Just (-1.0)]
            (maybeDoubleCol "x_d" out)

pctChangeBasic :: Test
pctChangeBasic =
    TestLabel "pctChange_basic" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([10.0, 12.0, 9.0] :: [Double]))]
            out = D.pctChange "x" "x_pct" df
        let got = maybeDoubleCol "x_pct" out
        assertEqual "head is null" Nothing (head got)
        case got !! 1 of
            Just v
                | abs (v - 0.2) < 1e-9 -> pure ()
                | otherwise -> assertFailure ("expected 0.2, got " <> show v)
            Nothing -> assertFailure "row 1 should be Just"
        case got !! 2 of
            Just v
                | abs (v - (-0.25)) < 1e-9 -> pure ()
                | otherwise -> assertFailure ("expected -0.25, got " <> show v)
            Nothing -> assertFailure "row 2 should be Just"

-- ---------------------------------------------------------------------
-- rolling
-- ---------------------------------------------------------------------

rollingSumWindow3 :: Test
rollingSumWindow3 =
    TestLabel "rollingSum_3" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([1.0, 2.0, 3.0, 4.0, 5.0] :: [Double]))]
            out = D.rollingSum 3 "x" "rs" df
        assertEqual
            "first two rows null; 1+2+3=6, 2+3+4=9, 3+4+5=12"
            [Nothing, Nothing, Just 6.0, Just 9.0, Just 12.0]
            (maybeDoubleCol "rs" out)

rollingMeanWindow2 :: Test
rollingMeanWindow2 =
    TestLabel "rollingMean_2" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([2.0, 4.0, 6.0, 8.0] :: [Double]))]
            out = D.rollingMean 2 "x" "rm" df
        assertEqual
            "rolling mean of 2"
            [Nothing, Just 3.0, Just 5.0, Just 7.0]
            (maybeDoubleCol "rm" out)

rollingMinMaxIntInput :: Test
rollingMinMaxIntInput =
    TestLabel "rollingMin_max_int_widens" $ TestCase $ do
        let df = D.fromNamedColumns [("x", DI.fromList ([3, 1, 4, 1, 5] :: [Int]))]
            mins = D.rollingMin 3 "x" "rmin" df
            maxs = D.rollingMax 3 "x" "rmax" df
        assertEqual
            "rolling min of width 3 over [3,1,4,1,5]"
            [Nothing, Nothing, Just 1.0, Just 1.0, Just 1.0]
            (maybeDoubleCol "rmin" mins)
        assertEqual
            "rolling max of width 3"
            [Nothing, Nothing, Just 4.0, Just 4.0, Just 5.0]
            (maybeDoubleCol "rmax" maxs)

-- ---------------------------------------------------------------------

tests :: [Test]
tests =
    [ shiftForward
    , shiftBackward
    , diffBasic
    , pctChangeBasic
    , rollingSumWindow3
    , rollingMeanWindow2
    , rollingMinMaxIntInput
    ]
