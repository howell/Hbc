{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Hbc.Scraper (decode, CsvData, readDataPoints)
import Hbc.Weekly

import Control.Monad.Except (runExceptT)
import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Lazy (ByteString)
import qualified Data.Vector as V
import Data.Vector ((!?))
import qualified Data.Map.Strict as M

import Test.Framework (defaultMain, Test)
import Test.Framework.Providers.HUnit (testCase)
import Test.HUnit (Assertion, assertFailure, assertBool, (@?=))

-- The consolidated WPSR sample (week ending 5/15/2026), saved at the project root.
fixture :: FilePath
fixture = "wpsr.csv"

loadCsv :: IO CsvData
loadCsv = do
    raw <- BL.readFile fixture
    res <- runExceptT (decode raw)
    case res of
        Left e    -> error ("Failed to decode " ++ fixture ++ ": " ++ e)
        Right csv -> return csv

main :: IO ()
main = defaultMain tests

tests :: [Test]
tests =
    [ testCase "header row located by stub_1"   testHeaderFound
    , testCase "report week date in header"      testDate
    , testCase "known sourcekeys -> values"      testValues
    , testCase "config parses into data points"  testConfigParses
    ]

testHeaderFound :: Assertion
testHeaderFound = do
    csv <- loadCsv
    case findHeaderIndex csv of
        Nothing -> assertFailure "no header row whose first cell is stub_1"
        Just i  -> assertBool "header index is non-negative" (i >= 0)

testDate :: Assertion
testDate = do
    csv <- loadCsv
    case findHeaderIndex csv of
        Nothing -> assertFailure "no header row"
        Just i  -> (csv !? i >>= (!? valueColumn)) @?= Just "5/15/26"

testValues :: Assertion
testValues = do
    csv <- loadCsv
    case findHeaderIndex csv of
        Nothing -> assertFailure "no header row"
        Just i  -> do
            let m = buildSeriesMap (V.drop (i + 1) csv)
                look :: ByteString -> Maybe ByteString
                look k = M.lookup k m >>= (!? valueColumn)
            look "WCRFPUS2" @?= Just "13,702"   -- U.S. crude field production
            look "WCRRIUS2" @?= Just "16,319"   -- crude oil inputs to refineries
            look "WPULEUS3" @?= Just "91.6"     -- refinery % utilization

testConfigParses :: Assertion
testConfigParses = do
    res <- runExceptT (readDataPoints "weekly_data.csv" readDataPoint)
    case res of
        Left e   -> assertFailure ("config parse failed: " ++ e)
        Right ds -> assertBool "at least 70 data points parsed" (length ds >= 70)
