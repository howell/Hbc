{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
module Hbc.Weekly (
                   runBot
                 , productionBaseURL
                 , testBaseURL
                 , wpsrFiles
                 , renderWeekly
                   -- exposed for testing
                 , DataPoint(..)
                 , Observation(..)
                 , SeriesMap
                 , buildSeriesMap
                 , getResults
                 , reportDate
                 , formatDate
                 , formatValue
                 , readConfig
                 , parseConfig
                  ) where

import Hbc.Scraper

import Control.Monad.Except
import Data.Char (isSpace, toLower)
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe)
import Data.String (fromString)
import Text.Printf (printf)

import qualified Data.Vector as V
import Data.Vector ((!?))
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)

import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.ByteString.Lazy (ByteString)
import Data.Attoparsec.ByteString.Lazy (parse, maybeResult, endOfInput)
import Data.Attoparsec.ByteString.Char8 (Parser, decimal, double, char)

-- EIA's modernized Weekly Petroleum Status Report replaces the legacy
-- table1..9.csv files with "long" CSVs holding one row per (series, frequency):
--
--   Release_Date,Date,Description,Sourcekey,Frequency,Value,Units,Suppression_Flag
--   2026-12-02,2026-11-27,Weekly U.S. Field Production ...,WCRFPUS2,Weekly,14088.0,thousand barrels per day,
--
-- In production from December 9, 2026; the only format from January 13, 2027.
-- psw02.2.csv (Table 2: every series, by region) has all configured series
-- except U.S. Renewable Fuels/Oxygenate Plant production
-- (W_EPOOXR_YPT_NUS_MBBLD), which is only in psw01.2.csv (Table 1). Both are
-- fetched; earlier files in 'wpsrFiles' win when a series is in more than one.
productionBaseURL :: String
productionBaseURL = "https://ir.eia.gov/wpsr"

-- EIA's test site; serves files only during announced test windows.
testBaseURL :: String
testBaseURL = "https://irtest.eia.gov/wpsr"

wpsrFiles :: [FilePath]
wpsrFiles = ["psw02.2.csv", "psw01.2.csv"]

data DataPoint = DataPoint { dpSourcekey   :: !ByteString
                           , dpDescription :: !ByteString
                           } deriving (Eq, Show)

-- One series' current-week ("Weekly" frequency) row.
data Observation = Observation { obsDate  :: !ByteString  -- week ending, yyyy-mm-dd
                               , obsValue :: !ByteString
                               , obsUnits :: !ByteString
                               , obsFlag  :: !ByteString  -- Suppression_Flag
                               } deriving (Eq, Show)

type SeriesMap = Map ByteString Observation

-- Index a file's Weekly rows by sourcekey. Columns are found by header name,
-- so a reordering (or added columns) on EIA's side doesn't break the lookup.
buildSeriesMap :: CsvData -> Either String SeriesMap
buildSeriesMap csv = do
        hdr    <- maybe (Left "file is empty") Right (csv !? 0)
        let col name = maybe (Left ("no " ++ show name ++ " column in header"))
                             Right (V.elemIndex name hdr)
        iDate  <- col "Date"
        iKey   <- col "Sourcekey"
        iFreq  <- col "Frequency"
        iValue <- col "Value"
        iUnits <- col "Units"
        let iFlag   = V.elemIndex "Suppression_Flag" hdr
            field i r = fromMaybe BL.empty (r !? i)
            obs r = Observation (field iDate r) (field iValue r) (field iUnits r)
                                (maybe BL.empty (`field` r) iFlag)
        return $ M.fromList [ (field iKey r, obs r)
                            | r <- V.toList (V.drop 1 csv)
                            , field iFreq r == "Weekly"
                            , not (BL.null (field iKey r)) ]

-- All configured series must be present; report every missing one at once.
getResults :: SeriesMap -> [DataPoint] -> Either String [ResultColumn]
getResults m dps = case [ d | d <- dps, M.notMember (dpSourcekey d) m ] of
        []      -> Right [ ResultColumn k desc (formatValue o)
                         | DataPoint k desc <- dps, Just o <- [M.lookup k m] ]
        missing -> Left ("Series not found in EIA files: " ++
                         intercalate ", " (nub (map (BLC.unpack . dpSourcekey) missing)))

-- The single week-ending date shared by every configured series, as m/d/yy.
-- Refuses to mix weeks (e.g. one file already updated, the other not).
reportDate :: SeriesMap -> [DataPoint] -> Either String ByteString
reportDate m dps = case nub [ obsDate o | d <- dps, Just o <- [M.lookup (dpSourcekey d) m] ] of
        [d] -> maybe (Left ("Unrecognized date: " ++ show d)) Right (formatDate d)
        []  -> Left "No data points configured"
        ds  -> Left ("Series are from different weeks: " ++ show ds)

-- "2026-11-27" -> "11/27/26", the date style of the legacy files.
formatDate :: ByteString -> Maybe ByteString
formatDate s = do
        (y, mo, d) <- maybeResult (parse ymd s)
        return (fromString (printf "%d/%d/%02d" mo d (y `mod` 100 :: Int)))
  where
    ymd :: Parser (Int, Int, Int)
    ymd = (,,) <$> decimal <* char '-' <*> decimal <* char '-' <*> decimal <* endOfInput

-- Render a value the way the legacy table*.csv files (and so earlier bot
-- output) did: stocks in million barrels to 3 decimals, percentages to 1
-- decimal, rates (thousand barrels per day) as whole numbers with thousands
-- separators. A non-numeric value is passed through; an empty one becomes
-- its suppression flag, if any.
formatValue :: Observation -> ByteString
formatValue o = case maybeResult (parse (double <* endOfInput) (obsValue o)) of
        Nothing | BL.null (obsValue o) -> obsFlag o
                | otherwise            -> obsValue o
        Just v  -> fromString $ case map toLower (BLC.unpack (obsUnits o)) of
            "thousand barrels" -> printf "%.3f" (v / 1000)
            "percent"          -> printf "%.1f" v
            _                  -> withCommas (round v)

withCommas :: Integer -> String
withCommas n
        | n < 0     = '-' : withCommas (negate n)
        | otherwise = reverse (intercalate "," (groupsOf3 (reverse (show n))))
  where
    groupsOf3 [] = []
    groupsOf3 s  = let (a, b) = splitAt 3 s in a : groupsOf3 b

-- Pure core: config + named, decoded files (in priority order) ->
-- (report week as m/d/yy, output CSV).
weeklyReport :: [DataPoint] -> [(FilePath, CsvData)] -> Either String (ByteString, ByteString)
weeklyReport dps files = do
        maps   <- forM files $ \(name, csv) ->
                      either (\e -> Left (name ++ ": " ++ e)) Right (buildSeriesMap csv)
        let !m = M.unions maps
        result <- getResults m dps
        date   <- reportDate m dps
        return (date, BL.intercalate "\n" (getOutRows date result))

renderWeekly :: [DataPoint] -> [(FilePath, CsvData)] -> Either String ByteString
renderWeekly dps files = snd <$> weeklyReport dps files

-- Fetch, write the output CSV to fpath, and return the report week (m/d/yy).
runBot :: String -> FilePath -> GetData ByteString
runBot baseURL fpath = do
        !dataPoints   <- readConfig "weekly_data.csv"
        !sheets       <- getSpreadsheets [ (f, baseURL ++ "/" ++ f) | f <- wpsrFiles ]
        let named = [ (f, csv) | f <- wpsrFiles, Just csv <- [M.lookup f sheets] ]
        (!date, !out) <- exceptT (weeklyReport dataPoints named)
        liftIO (BL.writeFile fpath out)
        return date

-- Read the config file: Description, Label(=sourcekey), [Table #], [Row].
-- The legacy Table #/Row columns are ignored; only Description + sourcekey are used.
readConfig :: FilePath -> GetData [DataPoint]
readConfig fp = do
        raw <- liftIO (BL.readFile fp)
        csv <- decode raw
        exceptT (either (\e -> Left (fp ++ ": " ++ e)) Right (parseConfig csv))

-- The decoded config, header row included. Every row needs a Label, since
-- that is what its series is looked up by. Rows without one are named by
-- line: a blank cell is easy to miss when comparing two files by eye, and
-- older copies of weekly_data.csv (from the table/row-based bot) have several.
-- Lines are counted in CSV records, which is the file's line number unless
-- the file contains completely blank lines.
parseConfig :: CsvData -> Either String [DataPoint]
parseConfig csv = case [ complaint n row | (n, row) <- rows, isBlank (label row) ] of
        []  -> Right [ DataPoint (label row) (desc row) | (_, row) <- rows ]
        bad -> Left (intercalate "\n" (summary (length bad) : bad))
  where
    rows      = zip [2 :: Int ..] (drop 1 (V.toList csv))
    desc row  = fromMaybe BL.empty (row !? 0)
    label row = fromMaybe BL.empty (row !? 1)
    isBlank   = BLC.all isSpace
    summary n = (if n == 1 then "1 row has" else show n ++ " rows have")
                ++ " no Label (the EIA series code, 2nd column):"
    complaint n row
        | V.all isBlank row = line n ++ "(empty row; delete it)"
        | otherwise         = line n ++ BLC.unpack (desc row)
    line n = "    line " ++ show n ++ ": "
