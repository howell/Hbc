-- Run the weekly bot against locally saved EIA files (psw02.2.csv,
-- psw01.2.csv in the current directory) and print the output CSV.
import Hbc.Scraper (decode, readDataPoints, GetData, exceptT)
import Hbc.Weekly

import Control.Monad (forM)
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = do
    result <- runExceptT run
    case result of
        Left e  -> putStrLn ("ERROR: " ++ e)
        Right _ -> return ()

run :: GetData ()
run = do
    files <- forM wpsrFiles $ \f -> do
        raw <- liftIO (BL.readFile f)
        csv <- decode raw
        return (f, csv)
    dps <- readDataPoints "weekly_data.csv" readDataPoint
    out <- exceptT (renderWeekly dps files)
    liftIO (BL.putStr out)
