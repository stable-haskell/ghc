-- MicroHs has no GHC.Show.  Stage1 pretty-printing only needs
-- showMultiLineString.  The bodies match GHC.Internal.Show so Hs
-- string literals keep GHC's escape and line-break shape.
module GHC.Show (showMultiLineString) where

import Data.Char (showLitChar)

showMultiLineString :: String -> [String]
showMultiLineString str = go '"' str
  where
    go ch s = case break (== '\n') s of
                (l, _:s'@(_:_)) -> (ch : showLitString l "\\n\\") : go '\\' s'
                (l, "\n")       -> [ch : showLitString l "\\n\""]
                (l, _)          -> [ch : showLitString l "\""]

showLitString :: String -> ShowS
showLitString []         s = s
showLitString ('"' : cs) s = showString "\\\"" (showLitString cs s)
showLitString (c   : cs) s = showLitChar c (showLitString cs s)
