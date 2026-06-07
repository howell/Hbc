{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
module Hbc.Weekly (
                   runBot
                   -- exposed for testing
                 , DataPoint(..)
                 , SeriesMap
                 , findHeaderIndex
                 , buildSeriesMap
                 , getResults
                 , readDataPoint
                 , valueColumn
                 , sourcekeyColumn
                  ) where

import Hbc.Scraper

import Control.Monad.Except

import qualified Data.Vector as V
import Data.Vector (Vector, (!?))
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)

import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Lazy (ByteString)

-- As of June 10, 2026 EIA publishes the Weekly Petroleum Status Report as a
-- single consolidated CSV instead of the old per-table files (table1.csv, ...).
-- The file is one "long" table: a few preamble lines, a header row whose first
-- cell is "stub_1", then one row per series. Each data row carries its EIA
-- series id ("sourcekey") and the current report week's value, so we look data
-- points up by sourcekey rather than by (table #, row index).
--
-- Test/sample URL: https://irtest.eia.gov/wpsr/wpsr.csv
wpsrURL :: String
wpsrURL = "https://ir.eia.gov/wpsr/wpsr.csv"

-- Column indices (0-based) within a data row of the consolidated file.
--   0 stub_1, 1 stub_2, 2 current-week value, 3 prior week, 4 wow change,
--   5 year-ago, 6 yoy change, 7 sourcekey, 8 sourcekey_desc, 9 units
valueColumn, sourcekeyColumn :: Int
valueColumn     = 2
sourcekeyColumn = 7

data DataPoint = DataPoint { dpSourcekey   :: !ByteString
                           , dpDescription :: !ByteString
                           } deriving (Eq, Show)

type SeriesMap = Map ByteString (Vector ByteString)

-- Locate the header row by its first cell ("stub_1"); robust to the number of
-- preamble lines above it.
findHeaderIndex :: CsvData -> Maybe Int
findHeaderIndex = V.findIndex (\r -> (r !? 0) == Just "stub_1")

-- Build sourcekey -> row map from the data rows (everything below the header).
buildSeriesMap :: CsvData -> SeriesMap
buildSeriesMap = V.foldl' insertRow M.empty
  where
    insertRow !acc !row = case row !? sourcekeyColumn of
        Just k | not (BL.null k) -> M.insert k row acc
        _                        -> acc

getResult :: SeriesMap -> DataPoint -> Either String ResultColumn
getResult !m !d@(DataPoint { dpSourcekey = k, dpDescription = desc }) =
    case M.lookup k m >>= (!? valueColumn) of
        Just v  -> Right (ResultColumn k desc v)
        Nothing -> Left ("Couldn't find data point: " ++ show d)

getResults :: SeriesMap -> [DataPoint] -> Either String [ResultColumn]
getResults !m = mapM (getResult m)

runBot :: FilePath -> GetData ()
runBot fpath = do
        !dataPoints <- readDataPoints "weekly_data.csv" readDataPoint
        !raw        <- getURL wpsrURL
        !csv        <- decode raw
        !hdrIdx     <- maybe (throwError "Could not find header row (stub_1)")
                             return (findHeaderIndex csv)
        !date       <- maybe (throwError "Could not find date")
                             return (csv !? hdrIdx >>= (!? valueColumn))
        let !seriesMap = buildSeriesMap (V.drop (hdrIdx + 1) csv)
        !result     <- exceptT (getResults seriesMap dataPoints)
        let !out = BL.intercalate "\n" (getOutRows date result)
        liftIO (BL.writeFile fpath out)

-- Config row: Description, Label(=sourcekey), [Table #], [Row].
-- The old Table #/Row columns are ignored; only Description + sourcekey are used.
readDataPoint :: Vector ByteString -> Maybe DataPoint
readDataPoint row = do
        desc <- row !? 0
        key  <- row !? 1
        return (DataPoint key desc)
