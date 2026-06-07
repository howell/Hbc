import Hbc.Monthly
import qualified Data.ByteString.Lazy as BL
main = do
  html <- BL.readFile "eia_sample_page.html"
  let result1 = parseHtmlTable html "U.S." "Stock Change"
  let result2 = parseHtmlTable html "U.S." "Exports"
  putStrLn $ "U.S. Stock Change: " ++ show result1
  putStrLn $ "U.S. Exports: " ++ show result2
