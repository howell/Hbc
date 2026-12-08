-- | Entry point shared by the weekly executables (weekly, weekly-test).
module Hbc.Weekly.Run (weeklyMain) where

import Hbc.Weekly (runBot)

import Control.Exception (Handler(..), IOException, SomeException, catches, try)
import Control.Lens ((^.))
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import Network.HTTP.Client (HttpException(..), HttpExceptionContent(..),
                            host, path, secure)
import qualified Network.Wreq as W
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode(AppendMode), hPutStrLn, hSetEncoding, utf8, withFile)

-- | Fetch EIA's weekly files from @defaultURL@ (or the first command-line
-- argument, if one is given) and write the bot output to @outFile@ in the
-- working folder.
--
-- Everything printed is also appended, timestamped, to @logName@ in the
-- folder containing the executable. A double-clicked console program's window
-- closes as soon as it exits, so the log is where to look when a run fails;
-- it sits next to the executable so it is in the same place however the
-- program was launched.
weeklyMain :: String -> FilePath -> FilePath -> IO ()
weeklyMain defaultURL outFile logName = do
        exe  <- getExecutablePath
        let logFile = takeDirectory exe </> logName
            say     = logLine logFile
        args <- getArgs
        cwd  <- either (const "(unknown)") id <$> tryIO getCurrentDirectory
        let baseURL = case args of
                          (b:_) -> b
                          []    -> defaultURL
        say ("---- Started " ++ exe)
        say ("Working folder: " ++ cwd)
        say ("Fetching weekly data from " ++ baseURL)
        result <- runExceptT (runBot baseURL outFile)
                    `catches` [ Handler (return . Left . httpError)
                              , Handler (\e -> return (Left (show (e :: IOException))))
                              , Handler (\e -> return (Left ("Unexpected error: "
                                                  ++ show (e :: SomeException)))) ]
        case result of
            Left e     -> do say ("Error: " ++ e)
                             putStrLn ("Log file: " ++ logFile)
                             exitFailure
            Right week -> do say ("Success! Wrote " ++ (cwd </> outFile)
                                  ++ " for week ending " ++ BLC.unpack week)
                             putStrLn ("Log file: " ++ logFile)

-- Print a message and append it, timestamped, to the log file. Logging must
-- never be the reason a run fails, so a failure to write either is ignored.
logLine :: FilePath -> String -> IO ()
logLine logFile msg = do
        _ <- tryIO (putStrLn msg)
        _ <- tryIO $ do
            now <- getZonedTime
            let stamp = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S %z" now
            withFile logFile AppendMode $ \h -> do
                hSetEncoding h utf8
                hPutStrLn h (stamp ++ "  " ++ msg)
        return ()

tryIO :: IO a -> IO (Either IOException a)
tryIO = try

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
