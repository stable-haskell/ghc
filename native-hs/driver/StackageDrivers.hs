-- SPDX-License-Identifier: Apache-2.0
-- | Bundled standalone conformance drivers ('DriverSuite' origin). Used only
-- when an upstream @test-suite@ stanza's dependencies fall outside the
-- available package set; upstream stanzas are always preferred and the
-- origin is recorded per suite ('INV-TEST-002').
module StackageDrivers
  ( driverFor
  , driverNames
  , driverNameSet
  , hasDriver
  , nubOrd
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- Note [B3 Stackage Driver Perf]
--   Driver lookup was already a 'Map.lookup' (O(log N)); the batch
--   additionally ships a strict membership 'Set' for O(log N) caller
--   probes without materializing source text, plus an order-preserving
--   'nubOrd'. Deterministic contents and order are unchanged. Zero
--   new flags, zero benchmark-specific paths.

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

drivers :: Map.Map String String
drivers = Map.fromList
  [ ("filepath", unlines
      [ "module Main (main) where"
      , "import System.FilePath ((</>), takeFileName, takeExtension, splitFileName)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let p = \"foo\" </> \"bar.txt\""
      , "  check (takeFileName p == \"bar.txt\") \"takeFileName\""
      , "  check (takeExtension p == \".txt\") \"takeExtension\""
      , "  check (fst (splitFileName p) == \"foo/\") \"splitFileName\""
      , "  putStrLn \"DRIVER PASS filepath\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("os-string", unlines
      [ "module Main (main) where"
      , "import System.OsString (encodeFS, decodeFS)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  fs <- encodeFS \"foo/bar.txt\""
      , "  s <- decodeFS fs"
      , "  check (s == \"foo/bar.txt\") \"roundtrip\""
      , "  putStrLn \"DRIVER PASS os-string\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("pretty", unlines
      [ "module Main (main) where"
      , "import Text.PrettyPrint (Doc, render, text, (<+>), vcat)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let d :: Doc"
      , "      d = vcat [text \"hello\" <+> text \"world\", text \"bye\"]"
      , "  check (render d == \"hello world\\nbye\") \"render\""
      , "  putStrLn \"DRIVER PASS pretty\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("xhtml", unlines
      [ "module Main (main) where"
      , "import Text.XHtml (renderHtml, paragraph, stringToHtml, Html)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let h :: Html"
      , "      h = paragraph (stringToHtml \"hi\")"
      , "      r = renderHtml h"
      , "  check (not (null r)) \"nonempty\""
      , "  putStrLn \"DRIVER PASS xhtml\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("stm", unlines
      [ "module Main (main) where"
      , "import Control.Concurrent.STM (atomically, newTVarIO, readTVarIO, writeTVar)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  v <- newTVarIO (0 :: Int)"
      , "  atomically (writeTVar v 42)"
      , "  x <- readTVarIO v"
      , "  check (x == 42) \"tvar\""
      , "  putStrLn \"DRIVER PASS stm\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("exceptions", unlines
      -- NOTE: the handler is a top-level binding, never a pattern type
      -- signature in a lambda: the source-based JVM frontend rejects
      -- @\\(_ :: Boom)@ (GHC-74097) while native GHC accepts it, and the
      -- driver must parse identically on both legs.
      [ "module Main (main) where"
      , "import Control.Monad.Catch (catch, throwM, Exception)"
      , "import System.Exit (exitFailure)"
      , "data Boom = Boom deriving (Show)"
      , "instance Exception Boom"
      , "handler :: Boom -> IO String"
      , "handler _ = return \"caught\""
      , "main :: IO ()"
      , "main = do"
      , "  r <- catch (throwM Boom >> return \"no\") handler"
      , "  check (r == \"caught\") \"catch\""
      , "  putStrLn \"DRIVER PASS exceptions\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("parsec", unlines
      [ "module Main (main) where"
      , "import Text.Parsec (parse, char, many1, eof, digit)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (parse (many1 digit) \"\" \"123\" == Right \"123\") \"digits\""
      , "  check (either (const True) (const False) (parse (many1 digit >> eof) \"\" \"12a\")) \"trailing\""
      , "  check (parse (char 'a') \"\" \"a\" == Right 'a') \"char\""
      , "  putStrLn \"DRIVER PASS parsec\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("transformers", unlines
      [ "module Main (main) where"
      , "import Control.Monad.Trans.Identity (IdentityT (..), runIdentityT)"
      , "import Data.Functor.Identity (Identity (..))"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (runIdentity (runIdentityT (IdentityT (Identity (1 :: Int)))) == 1) \"identityT\""
      , "  putStrLn \"DRIVER PASS transformers\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("mtl", unlines
      [ "module Main (main) where"
      , "import Control.Monad.State (evalState, get, put)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (evalState (put (1 :: Int) >> get) 0 == 1) \"state\""
      , "  putStrLn \"DRIVER PASS mtl\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("array", unlines
      [ "module Main (main) where"
      , "import Data.Array (listArray, (!), elems, bounds)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let a = listArray (0, 2) [10, 20, 30 :: Int]"
      , "  check (a ! 1 == 20) \"index\""
      , "  check (elems a == [10, 20, 30]) \"elems\""
      , "  check (bounds a == (0, 2)) \"bounds\""
      , "  putStrLn \"DRIVER PASS array\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("deepseq", unlines
      [ "module Main (main) where"
      , "import Control.DeepSeq (force, NFData)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (force [1, 2, 3 :: Int] == [1, 2, 3]) \"force\""
      , "  check (force (Just (40 + 2 :: Int)) == Just 42) \"rnf\""
      , "  putStrLn \"DRIVER PASS deepseq\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("containers", unlines
      [ "module Main (main) where"
      , "import qualified Data.Map.Strict as Map"
      , "import qualified Data.Set as Set"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let m = Map.fromList [(1, 'a'), (2, 'b')]"
      , "  check (Map.lookup 2 m == Just 'b') \"map\""
      , "  check (Set.size (Set.fromList [1, 1, 2 :: Int]) == 2) \"set\""
      , "  putStrLn \"DRIVER PASS containers\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("bytestring", unlines
      [ "module Main (main) where"
      , "import qualified Data.ByteString as B"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let b = B.pack [104, 105]"
      , "  check (B.length b == 2) \"length\""
      , "  check (B.unpack (B.reverse b) == [105, 104]) \"reverse\""
      , "  putStrLn \"DRIVER PASS bytestring\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("binary", unlines
      [ "module Main (main) where"
      , "import Data.Binary (encode, decode)"
      , "import qualified Data.ByteString.Lazy as L"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let bs = encode (42 :: Int)"
      , "  check (L.length bs == 8) \"int-bytes\""
      , "  check (decode bs == (42 :: Int)) \"roundtrip\""
      , "  putStrLn \"DRIVER PASS binary\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("time", unlines
      [ "module Main (main) where"
      , "import Data.Time (fromGregorian, toGregorian, addDays)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let d = fromGregorian 2026 11 23"
      , "  check (toGregorian d == (2026, 11, 23)) \"gregorian\""
      , "  check (toGregorian (addDays 1 d) == (2026, 11, 24)) \"addDays\""
      , "  putStrLn \"DRIVER PASS time\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("tar", unlines
      [ "module Main (main) where"
      , "import qualified Codec.Archive.Tar as Tar"
      , "import qualified Data.ByteString.Lazy as L"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let bs = Tar.write Tar.Done"
      , "  check (L.length bs == 0) \"empty-tar\""
      , "  let ok = case Tar.read bs of { Tar.Done -> True; _ -> False }"
      , "  check ok \"read\""
      , "  putStrLn \"DRIVER PASS tar\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("base16-bytestring", unlines
      [ "module Main (main) where"
      , "import qualified Data.ByteString.Base16 as B16"
      , "import qualified Data.ByteString as B"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (B16.encode (B.pack [222, 173]) == B.pack [100, 101, 97, 100]) \"encode\""
      , "  check (B16.decode (B.pack [100, 101, 97, 100]) == Right (B.pack [222, 173])) \"decode\""
      , "  putStrLn \"DRIVER PASS base16-bytestring\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("base64-bytestring", unlines
      [ "module Main (main) where"
      , "import qualified Data.ByteString.Base64 as B64"
      , "import qualified Data.ByteString as B"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let e = B64.encode (B.pack [104, 105])"
      , "  check (B64.decode e == Right (B.pack [104, 105])) \"roundtrip\""
      , "  putStrLn \"DRIVER PASS base64-bytestring\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("edit-distance", unlines
      [ "module Main (main) where"
      , "import Text.EditDistance (levenshteinDistance, defaultEditCosts)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (levenshteinDistance defaultEditCosts \"kitten\" \"sitting\" == 3) \"kitten\""
      , "  check (levenshteinDistance defaultEditCosts \"\" \"\" == 0) \"empty\""
      , "  putStrLn \"DRIVER PASS edit-distance\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("zlib", unlines
      [ "module Main (main) where"
      , "import qualified Codec.Compression.GZip as GZip"
      , "import qualified Data.ByteString.Lazy.Char8 as LC"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  let msg = LC.pack \"hello conformance world\""
      , "  check (GZip.decompress (GZip.compress msg) == msg) \"roundtrip\""
      , "  putStrLn \"DRIVER PASS zlib\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("Diff", unlines
      [ "module Main (main) where"
      , "import Data.Algorithm.Diff (Diff (..), getDiff)"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (getDiff \"a\" \"a\" == [Both 'a' 'a']) \"identical\""
      , "  check (getDiff \"a\" \"b\" /= []) \"different-nonempty\""
      , "  check (not (null (getDiff \"kitten\" \"sitting\"))) \"kitten\""
      , "  putStrLn \"DRIVER PASS Diff\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  , ("regex-tdfa", unlines
      [ "module Main (main) where"
      , "import Text.Regex.TDFA ((=~))"
      , "import System.Exit (exitFailure)"
      , "main :: IO ()"
      , "main = do"
      , "  check (((\"abc\" :: String) =~ \"b\") :: Bool) \"match\""
      , "  check (not (((\"abc\" :: String) =~ \"z\") :: Bool)) \"nomatch\""
      , "  check ((((\"aab\" :: String) =~ \"a+\") :: String) == \"aa\") \"extract\""
      , "  putStrLn \"DRIVER PASS regex-tdfa\""
      , "check :: Bool -> String -> IO ()"
      , "check True _ = return ()"
      , "check False w = putStrLn (\"DRIVER FAIL \" ++ w) >> exitFailure"
      ])
  ]

-- | Bundled driver source for a package, if one exists.
driverFor :: String -> Maybe String
driverFor = (`Map.lookup` drivers)

-- | Packages with a bundled driver.
driverNames :: [String]
driverNames = Map.keys drivers

-- | Strict membership probe over bundled driver names (see Note [B3
-- Stackage Driver Perf]): O(log N) without materializing source.
driverNameSet :: Set.Set String
driverNameSet = Map.keysSet drivers

-- | Whether a bundled driver exists for a package.
hasDriver :: String -> Bool
hasDriver = (`Set.member` driverNameSet)
