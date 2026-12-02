module GHC.Environment (getFullArgs) where

import System.Environment (getArgs, getProgName)

getFullArgs :: IO [String]
getFullArgs = (:) <$> getProgName <*> getArgs
