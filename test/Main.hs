{-# LANGUAGE OverloadedStrings #-}

-- | Live test: needs GARMIN_API_KEY in the environment; skipped without it.
-- Decodes the activity list, then the detail of each activity, and fails if
-- anything does not decode.
module Main (main) where

import Control.Monad (forM)
import Data.Garmin.API
import Data.Garmin.Activity
import Data.Garmin.Client
import qualified Data.Text as T
import System.Environment (lookupEnv)
import System.Exit (die)

label :: ActivityDetail -> String
label (IsRun _) = "run"
label (IsWalk _) = "walk"
label (IsHike _) = "hike"
label (IsYoga _) = "yoga"
label (IsRide _) = "ride"
label (Other _) = "other"

main :: IO ()
main = lookupEnv "GARMIN_API_KEY" >>= maybe (putStrLn "GARMIN_API_KEY unset; skipping") go
  where
    go key = do
      token <- fetchToken (T.pack key) >>= either (die . ("token: " <>) . show) pure
      acts <- fetchActivities token 20 >>= either (die . ("activities: " <>) . show) pure
      putStrLn ("list: decoded " <> show (length acts) <> " activities")
      ds <- forM acts $ \a ->
        fetchDetail token (activityId a)
          >>= either (\e -> die ("detail " <> show (activityId a) <> ": " <> show e)) pure
      mapM_ (putStrLn . label) ds
      case [r | IsRun r <- ds] of
        (r : _) -> print r
        [] -> putStrLn "(no run in the sample)"
