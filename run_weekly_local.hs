import Hbc.Scraper (decode, readDataPoints, getOutRows, GetData, exceptT)
import Hbc.Weekly

import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector as V
import Data.Vector ((!?))

main :: IO ()
main = do
    result <- runExceptT run
    case result of
        Left e  -> putStrLn ("ERROR: " ++ e)
        Right _ -> return ()

run :: GetData ()
run = do
    raw     <- liftIO (BL.readFile "wpsr.csv")
    csv     <- decode raw
    hdrIdx  <- maybe (throwError "no stub_1 header row") return (findHeaderIndex csv)
    date    <- maybe (throwError "no date in header") return (csv !? hdrIdx >>= (!? valueColumn))
    let m = buildSeriesMap (V.drop (hdrIdx + 1) csv)
    dps     <- readDataPoints "weekly_data.csv" readDataPoint
    results <- exceptT (getResults m dps)
    liftIO (BL.putStr (BL.intercalate "\n" (getOutRows date results)))
