-- Test build: EIA's test site, which serves files only during announced test
-- windows. Writes a separate output file so test data never overwrites
-- production output.
module Main (main) where

import Hbc.Weekly (testBaseURL)
import Hbc.Weekly.Run (weeklyMain)

main :: IO ()
main = weeklyMain testBaseURL "0 Weekly Bot Output (TEST).csv"
                  "0 Weekly Bot Log (TEST).txt"
