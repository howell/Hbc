-- | Entry point shared by the weekly executables (weekly, weekly-test).
module Hbc.Weekly.Run (weeklyMain) where

import Hbc.Weekly (runBot)

import Control.Exception (Handler(..), IOException, catches)
import Control.Lens ((^.))
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString.Char8 as BC
import Network.HTTP.Client (HttpException(..), HttpExceptionContent(..),
                            host, path, secure)
import qualified Network.Wreq as W
import System.Environment (getArgs)
import System.Exit (exitFailure)

-- | Fetch EIA's weekly files from @defaultURL@ (or the first command-line
-- argument, if one is given) and write the bot output to @outFile@.
weeklyMain :: String -> FilePath -> IO ()
weeklyMain defaultURL outFile = do
        args <- getArgs
        let baseURL = case args of
                          (b:_) -> b
                          []    -> defaultURL
        putStrLn ("Fetching weekly data from " ++ baseURL)
        result <- runExceptT (runBot baseURL outFile)
                    `catches` [ Handler (return . Left . httpError)
                              , Handler (\e -> return (Left (show (e :: IOException)))) ]
        case result of
            Left e  -> putStrLn ("Error: " ++ e) >> exitFailure
            Right _ -> putStrLn ("Success! Wrote " ++ show outFile)

httpError :: HttpException -> String
httpError (InvalidUrlException url why) = "Invalid URL " ++ show url ++ ": " ++ why
httpError (HttpExceptionRequest req content) = case content of
        StatusCodeException resp _ ->
            let code = resp ^. W.responseStatus . W.statusCode
            in "EIA returned HTTP " ++ show code ++ " for " ++ url ++
               (if code `elem` [403, 404] then notPublished else "")
        other -> "Could not fetch " ++ url ++ ": " ++ show other
  where
    url = (if secure req then "https://" else "http://")
          ++ BC.unpack (host req) ++ BC.unpack (path req)
    notPublished = ". The file isn't published right now: EIA serves release"
                ++ " files only during release windows, and test-site files"
                ++ " only during announced test windows."
