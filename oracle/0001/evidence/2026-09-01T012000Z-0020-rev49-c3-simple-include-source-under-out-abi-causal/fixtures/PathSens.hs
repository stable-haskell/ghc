-- SPDX-License-Identifier: Apache-2.0
-- Reduced from time-1.15 Data.Format parseReader/formatShow (CallStack/SrcLoc class @ -O)
module PathSens (
    parseReader,
    formatShow,
    Format (..),
) where

import Control.Monad.Fail
import Text.ParserCombinators.ReadP
import Prelude hiding (fail)

parseReader :: MonadFail m => ReadP t -> String -> m t
parseReader readp s =
    case [t | (t, "") <- readP_to_S readp s] of
        [t] -> return t
        [] -> fail $ "no parse of " ++ show s
        _ -> fail $ "multiple parses of " ++ show s

data Format t = MkFormat
    { formatShowM :: t -> Maybe String
    , formatReadP :: ReadP t
    }

formatShow :: Format t -> t -> String
formatShow fmt t =
    case formatShowM fmt t of
        Just str -> str
        Nothing -> error "formatShow: bad value"
