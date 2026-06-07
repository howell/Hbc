import Hbc.Monthly
import Hbc.Scraper (getURL)
import Control.Monad.Except

main :: IO ()
main = do
    putStrLn "Testing single data point extraction..."
    -- Use parseHtmlTable directly to debug
    result <- runExceptT $ do
        html <- getURL "https://www.eia.gov/dnav/pet/pet_sum_snd_a_EPOOXE_mbbl_m_cur.htm"
        let parseResult = parseHtmlTable html "U.S." "Ending Stocks"
        case parseResult of
            Nothing -> do
                liftIO $ putStrLn "ERROR: parseHtmlTable returned Nothing"
                throwError "parseHtmlTable failed"
            Just value -> do
                liftIO $ putStrLn $ "SUCCESS: " ++ show value
                return value
    
    case result of
        Left e -> putStrLn $ "Final error: " ++ e
        Right value -> putStrLn $ "Final success: " ++ show value