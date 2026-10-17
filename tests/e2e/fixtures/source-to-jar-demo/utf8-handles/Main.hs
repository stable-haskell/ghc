-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Char (ord)
import System.IO (hFlush, hSetEncoding, stdin, stdout, utf8)

-- UTF-8 handles demo (RED-UNVERIFIED until leased qualification):
-- stdin is explicitly switched to UTF-8, one newline-terminated line
-- carrying U+00E9 U+03BB U+1F600 (codepoints 233, 955, 128512) is read,
-- its codepoints are verified exactly (anything else raises
-- "utf8:codepoint-mismatch", nonzero exit), and the same line is
-- echoed back through explicitly UTF-8 stdout followed by hFlush.
-- Expected run: stdin bytes C3 A9 CE BB F0 9F 98 80 0A (9B),
-- exact stdout 9B, empty stderr, exit 0.
main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  line <- getLine
  if map ord line /= [233, 955, 128512]
    then error "utf8:codepoint-mismatch"
    else do
      putStrLn line
      hFlush stdout
