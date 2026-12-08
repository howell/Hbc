-- Production build: EIA's live release site.
module Main (main) where

import Hbc.Weekly (productionBaseURL)
import Hbc.Weekly.Run (weeklyMain)

main :: IO ()
main = weeklyMain productionBaseURL "0 Weekly Bot Output.csv" "0 Weekly Bot Log.txt"
