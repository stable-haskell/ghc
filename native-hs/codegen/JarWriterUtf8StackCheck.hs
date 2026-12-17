-- SPDX-License-Identifier: Apache-2.0
-- | INV-QUAL-007 triad for 'JarWriter.decodeNameBytes' stack safety.
--
-- Regression: decoding the 17,387,607 ASCII bytes of the extracted
-- @hs/ghc-internal/GHC/Internal/Types.link.json@ entry from a real
-- @boot.jar@ overflowed at @+RTS -K64m@ (succeeded at @-K512m@):
-- forcing the decoded string walked one thunk chain per character.
-- Every check below fully forces its decoded value.
--
-- Positive (+): the extracted ASCII entry byte-for-byte, plus a
-- multi-MB input repeating one literal boundary block (every UTF-8
-- width edge interleaved with distinct ASCII markers). The block
-- bytes and the expected 'Char's are listed separately and literally,
-- never derived by reimplementing UTF-8 encoding in the test.
--
-- Negative (-): malformed sequences at the END of a 2,000,000-byte
-- valid prefix refuse with the exact production messages, including
-- the @jar writer: @ prefix added by @refuseUnless@.
--
-- Runnable with the pinned GHC and an extracted Types.link.json:
--
-- > ghc -O1 -Wall -Werror -Wincomplete-patterns -rtsopts \
-- >   -inative-hs/codegen \
-- >   native-hs/codegen/JarWriterUtf8StackCheck.hs -o /tmp/utf8check
-- > /tmp/utf8check +RTS -K64m -RTS <extracted-entry-bytes-file>
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as Char8
import Data.Char (chr)
import JarWriter (decodeNameBytes)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

die :: String -> IO a
die name = do
  hPutStrLn stderr ("FAIL: " ++ name)
  exitFailure

check :: String -> Bool -> IO ()
check name cond = unless cond (die name)

expectEq :: Eq a => String -> a -> a -> IO ()
expectEq name want got = check name (got == want)

-- | Every UTF-8 width-edge scalar, interleaved with ASCII markers
-- @a@..@h@ so a dropped, duplicated, or reordered scalar fails.
expectedBlock :: String
expectedBlock =
  [ chr 0x7f, 'a', chr 0x80, 'b', chr 0x7ff, 'c', chr 0x800, 'd'
  , chr 0xd7ff, 'e', chr 0xe000, 'f', chr 0xffff, 'g'
  , chr 0x10000, 'h', chr 0x10ffff
  ]

-- | The same block as literal UTF-8 bytes (32 bytes), listed
-- independently of 'expectedBlock':
-- U+007F, a, U+0080, b, U+07FF, c, U+0800, d, U+D7FF, e, U+E000, f,
-- U+FFFF, g, U+10000, h, U+10FFFF.
blockBytes :: BS.ByteString
blockBytes =
  BS.pack
    [ 0x7f, 0x61, 0xc2, 0x80, 0x62, 0xdf, 0xbf, 0x63
    , 0xe0, 0xa0, 0x80, 0x64, 0xed, 0x9f, 0xbf, 0x65
    , 0xee, 0x80, 0x80, 0x66, 0xef, 0xbf, 0xbf, 0x67
    , 0xf0, 0x90, 0x80, 0x80, 0x68, 0xf4, 0x8f, 0xbf, 0xbf
    ]

extractedBytes :: Int
extractedBytes = 17387607

longPrefixBytes :: Int
longPrefixBytes = 2000000

smallChecks :: IO ()
smallChecks = do
  expectEq "empty decodes to empty" (Right "") (decodeNameBytes BS.empty)
  expectEq "boundary block scalars in order"
    (Right expectedBlock) (decodeNameBytes blockBytes)

fileChecks :: FilePath -> IO ()
fileChecks path = do
  bytes <- BS.readFile path
  expectEq "extracted entry byte count" extractedBytes (BS.length bytes)
  decoded <- case decodeNameBytes bytes of
    Right s -> return s
    Left e -> die ("extracted entry refused: " ++ e)
  check "extracted entry is pure ASCII" (all (< '\128') decoded)
  expectEq "extracted entry Char8 round-trip exact" bytes (Char8.pack decoded)
  expectEq "extracted entry Char8 unpack exact" (Char8.unpack bytes) decoded
  expectEq "extracted entry char count" extractedBytes (length decoded)

multiMbChecks :: IO ()
multiMbChecks = do
  let reps = 150000 :: Int
      expected = concat (replicate reps expectedBlock)
      bytes = BS.concat (replicate reps blockBytes)
  check "multi-MB fixture exceeds 4 MB" (BS.length bytes > 4000000)
  expectEq "multi-MB scalars in order, every scalar"
    (Right expected) (decodeNameBytes bytes)

-- | All messages carry the @jar writer: @ prefix: the invalid-lead
-- cases are produced literally in @decodeAt@, the rest go through
-- @refuseUnless@ (JarWriter.hs:144), which adds it.
negativeChecks :: IO ()
negativeChecks = do
  let prefix = BS.replicate longPrefixBytes 0x61
      malformed = "jar writer: zip reader: malformed entry name"
      cases =
        [ ("invalid lead 0xff at end", [0xff], malformed)
        , ("stray continuation 0x80 at end", [0x80], malformed)
        , ("overlong lead 0xc0 at end", [0xc0, 0x80], malformed)
        , ("lead 0xf5 at end", [0xf5, 0x80, 0x80, 0x80], malformed)
        , ("non-continuation after 0xc2 at end", [0xc2, 0x41], malformed)
        , ("truncated 2-byte at end", [0xc2]
          , "jar writer: zip reader: truncated entry name")
        , ("truncated 3-byte at end", [0xe1, 0x80]
          , "jar writer: zip reader: truncated entry name")
        , ("surrogate U+D800 at end", [0xed, 0xa0, 0x80]
          , "jar writer: zip reader: surrogate entry name")
        , ("overlong 3-byte at end", [0xe0, 0x80, 0x80]
          , "jar writer: zip reader: overlong entry name")
        , ("out-of-range U+110000 at end", [0xf4, 0x90, 0x80, 0x80]
          , "jar writer: zip reader: out-of-range entry name")
        , ("overlong 4-byte at end", [0xf0, 0x80, 0x80, 0x80]
          , "jar writer: zip reader: out-of-range entry name")
        ]
  forM_ cases $ \(name, tailBytes, msg) ->
    expectEq ("refuses: " ++ name) (Left msg)
      (decodeNameBytes (prefix `BS.append` BS.pack tailBytes))

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> do
      smallChecks
      putStrLn "small positives done"
      fileChecks path
      putStrLn "extracted-entry regression done"
      multiMbChecks
      putStrLn "multi-MB positive done"
      negativeChecks
      putStrLn "malformed-at-end negatives done"
      putStrLn "all checks passed"
    _ -> do
      hPutStrLn stderr
        "usage: JarWriterUtf8StackCheck <extracted-entry-bytes-file>"
      exitFailure
