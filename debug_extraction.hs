import Hbc.Monthly
import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Lazy.Char8 (unpack)
import Text.HTML.TagSoup

main = do
  html <- BL.readFile "eia_sample_page.html"
  let tags = parseTags (unpack html)
  
  putStrLn "=== DEBUGGING ACTUAL EXTRACTIONS ==="
  
  case extractTable tags of
    Nothing -> putStrLn "No table extracted"
    Just (headers, rows) -> do
      putStrLn $ "Headers: " ++ show headers
      putStrLn "\nRows with extracted data:"
      mapM_ debugRow (zip [0..] rows)
      
      -- Test specific extractions
      putStrLn "\n=== SPECIFIC TESTS ==="
      let testCases = [ ("U.S.", "Stock Change")
                      , ("U.S.", "Exports") 
                      , ("PADD 1", "Adjust- ments")
                      , ("PADD 1", "Ending Stocks")
                      ]
      mapM_ (testExtraction html) testCases

debugRow (i, row) = do
  case row of
    (rowName:values) -> do
      putStrLn $ "Row " ++ show i ++ " (" ++ rowName ++ "): " ++ show (take 6 values)
    _ -> putStrLn $ "Row " ++ show i ++ ": malformed"

testExtraction html (rowName, colName) = do
  let result = parseHtmlTable html rowName colName
  putStrLn $ rowName ++ " / " ++ colName ++ ": " ++ show (fmap unpack result)