{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Hbc.Scraper (decode, CsvData)
import Hbc.Weekly

import Control.Monad.Except (runExceptT)
import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Lazy (ByteString)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M

import Test.Framework (defaultMain, Test)
import Test.Framework.Providers.HUnit (testCase)
import Test.HUnit (Assertion, assertFailure, assertBool, (@?=))

-- Fixtures, saved at the project root from EIA's test release
-- (https://irtest.eia.gov/wpsr, week ending 11/27/2026):
--   psw02.2.csv, psw01.2.csv       the modernized files the bot reads
--   weekly_expected_2026-11-27.csv expected bot output, built independently
--                                  from the legacy table*.csv files in that
--                                  release's wpsr_legacy.zip
golden :: FilePath
golden = "weekly_expected_2026-11-27.csv"

loadCsv :: FilePath -> IO CsvData
loadCsv fp = do
    raw <- BL.readFile fp
    res <- runExceptT (decode raw)
    either (\e -> error ("Failed to decode " ++ fp ++ ": " ++ e)) return res

loadFiles :: IO [(FilePath, CsvData)]
loadFiles = mapM (\f -> (,) f <$> loadCsv f) wpsrFiles

loadConfig :: IO [DataPoint]
loadConfig = do
    res <- runExceptT (readConfig "weekly_data.csv")
    either (\e -> error ("config parse failed: " ++ e)) return res

main :: IO ()
main = defaultMain tests

tests :: [Test]
tests =
    [ testCase "output matches legacy tables (golden)" testGolden
    , testCase "only Weekly rows are indexed"           testWeeklyOnly
    , testCase "missing series are all reported"        testMissing
    , testCase "mixed report weeks are rejected"        testMixedWeeks
    , testCase "missing header column is reported"      testBadHeader
    , testCase "dates formatted m/d/yy"                 testFormatDate
    , testCase "values formatted like legacy tables"    testFormatValue
    , testCase "config parses into 75 data points"      testConfigParses
    , testCase "config rows without a Label are named"  testBlankLabels
    ]

testGolden :: Assertion
testGolden = do
    files    <- loadFiles
    dps      <- loadConfig
    expected <- BL.readFile golden
    case renderWeekly dps files of
        Left e    -> assertFailure e
        Right out -> out @?= expected

testWeeklyOnly :: Assertion
testWeeklyOnly = do
    csv <- loadCsv "psw02.2.csv"
    case buildSeriesMap csv of
        Left e  -> assertFailure e
        Right m -> do
            -- The file also carries a 4-Week row (14050.0) for this series.
            fmap obsValue (M.lookup "WCRFPUS2" m) @?= Just "14088.0"
            fmap obsDate  (M.lookup "WCRFPUS2" m) @?= Just "2026-11-27"

testMissing :: Assertion
testMissing = do
    files <- loadFiles
    let dps = [ DataPoint "WCRFPUS2" "ok", DataPoint "NOPE_1" "x", DataPoint "NOPE_2" "y" ]
    case renderWeekly dps files of
        Right _ -> assertFailure "expected an error for unknown series"
        Left e  -> assertBool e ("NOPE_1" `isInfixOf` e && "NOPE_2" `isInfixOf` e)

testMixedWeeks :: Assertion
testMixedWeeks = do
    let m = M.fromList [ ("A", Observation "2026-11-27" "1.0" "percent" "")
                       , ("B", Observation "2026-11-20" "1.0" "percent" "") ]
    case reportDate m [DataPoint "A" "a", DataPoint "B" "b"] of
        Right d -> assertFailure ("expected an error, got " ++ show d)
        Left _  -> return ()

testBadHeader :: Assertion
testBadHeader = do
    csv <- either error id <$> runExceptT (decode "Date,Key,Value\n2026-11-27,X,1.0\n")
    case buildSeriesMap csv of
        Right _ -> assertFailure "expected an error for a missing Sourcekey column"
        Left e  -> assertBool e ("Sourcekey" `isInfixOf` e)

testFormatDate :: Assertion
testFormatDate = do
    formatDate "2026-11-27" @?= Just "11/27/26"
    formatDate "2027-01-06" @?= Just "1/6/27"
    formatDate "2026-11-27x" @?= Nothing
    formatDate "11/27/26"   @?= Nothing

testFormatValue :: Assertion
testFormatValue = do
    let fv :: ByteString -> ByteString -> ByteString -> ByteString
        fv v u flag = formatValue (Observation "2026-11-27" v u flag)
        kbd = "thousand barrels per day"
    fv "17405.0"   kbd "" @?= "17,405"
    fv "492.0"     kbd "" @?= "492"
    fv "0.0"       kbd "" @?= "0"
    fv "-98.0"     kbd "" @?= "-98"
    fv "-4241.0"   kbd "" @?= "-4,241"
    fv "1234567.0" kbd "" @?= "1,234,567"
    fv "18431.0" "thousand barrels per calendar day" "" @?= "18,431"
    fv "422194.0"  "thousand barrels" "" @?= "422.194"
    fv "339.0"     "thousand barrels" "" @?= "0.339"
    fv "218820.0"  "thousand barrels" "" @?= "218.820"
    fv "97.8"      "percent" "" @?= "97.8"
    fv "90.0"      "percent" "" @?= "90.0"
    fv ""          kbd "W"    @?= "W"
    fv "NA"        kbd ""     @?= "NA"

testConfigParses :: Assertion
testConfigParses = do
    dps <- loadConfig
    length dps @?= 75

testBlankLabels :: Assertion
testBlankLabels = do
    let config = BL.intercalate "\n"
            [ "Description,Label,\"Table #\",Row"
            , "\"Crude production, U.S.\",WCRFPUS2,1,22"   -- line 2: fine
            , "Ethanol imports PADD 1,,9,448"              -- line 3: blank Label
            , "Spaces only,  ,9,449"                       -- line 4: blank Label
            , "Description and nothing else"               -- line 5: no Label column
            , ",,,"                                        -- line 6: empty row
            ]
    csv <- either error id <$> runExceptT (decode config)
    case parseConfig csv of
        Right dps -> assertFailure ("expected an error, got " ++ show dps)
        Left e    -> do
            assertBool e ("4 rows have no Label" `isInfixOf` e)
            assertBool e ("line 3: Ethanol imports PADD 1" `isInfixOf` e)
            assertBool e ("line 4: Spaces only" `isInfixOf` e)
            assertBool e ("line 5: Description and nothing else" `isInfixOf` e)
            assertBool e ("line 6: (empty row; delete it)" `isInfixOf` e)
            assertBool e (not ("line 2" `isInfixOf` e))
    -- With every Label present the same shape parses.
    ok <- either error id <$> runExceptT (decode "Description,Label\nA,WCRFPUS2\nB,WCRRIUS2\n")
    parseConfig ok @?= Right [DataPoint "WCRFPUS2" "A", DataPoint "WCRRIUS2" "B"]
