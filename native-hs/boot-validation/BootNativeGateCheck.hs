-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Automatic native boot gate controls: the CONNECTED caller entry
-- 'gateAutomaticBootFiles' over real bounded strict-UTF8 snapshots, plus
-- the pure gate and the reuse predicate.
--
-- Hashing is a caller-supplied stub over the captured snapshot bytes
-- ('stubHasher'): the digest compared against each entry is always
-- computed over the exact bytes the gate then validates, so the controls
-- prove the same-bytes binding plumbing (a stale or foreign digest
-- refuses even when the bytes are schema-valid). The stub is NOT a
-- hash qualification: real-207 proof stays with the installed
-- @sha256sum@ provider run under a Root strict window, and the
-- schema-valid positives below are synthetic binding checks, explicitly
-- not full-207 evidence.
--
-- Positive cover is an actual schema-valid fixture pair, not the vacuous
-- empty index: 'valid-boot-doc.json' is the byte-exact full-pipeline
-- document from the committed 'BootFullValidationCheck' construction (all
-- ten boot stages pass against the bound object schema), and
-- 'valid-boot-schema.json' parses to that same schema. The malformed and
-- noncanonical refusal fixtures are the existing committed files. Size
-- boundaries, oversize, invalid UTF-8, digest mismatch, hasher failure,
-- ordered first-failure (earlier-invalid versus later-missing-or-oversize)
-- and later-stage semantic refusals are generated in an owned scratch
-- directory at runtime; nothing here is producer evidence and no
-- corpus-wide qualification is claimed.
--
-- Usage: boot-native-gate-check [FIXTURE_DIR]
-- FIXTURE_DIR defaults to native-hs/boot-native-gate-fixtures (repo
-- root relative). No fixture is executed; file bytes feed the bounded
-- read exactly like the installed driver snapshot.
--
-- Strict pinned GHC -Wall -Werror, base, bytestring, directory and
-- filepath, with -i boot-validation, jstg-input, jstg-validate,
-- jstg-reader.
module Main (main) where

import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeDocument (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  , checkBootReuse
  , gateAutomaticBoot
  , gateAutomaticBootFiles
  , renderBootNativeReceipt
  )
import BoundedInput (BoundedInput (..), readBoundedInput)
import qualified Data.ByteString as BS
import Control.Exception (bracket, onException)
import Control.Monad (unless)
import Data.List (isInfixOf)
import Jstg.Json (JVal (..), parseJson)
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

requireRight :: String -> Either String a -> IO a
requireRight _label (Right value) = pure value
requireRight label (Left why) = ioError (userError (label ++ ": " ++ why))

isRefused :: BootNativeReceipt -> Bool
isRefused (BootNativeRefused _) = True
isRefused _ = False

refusalText :: BootNativeReceipt -> String
refusalText (BootNativeRefused reasons) = unwords reasons
refusalText _ = ""

-- | Test reuse context: the bound pipeline identity with caller-bound
-- tool, profile and dependency labels. Drift controls below vary exactly
-- one field at a time.
testContext :: JVal -> Integer -> BootNativeContext
testContext schema cap = BootNativeContext
  { nativeContextSchema = schema
  , nativeContextCap = cap
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "test-tool"
  , nativeContextProfile = "test-profile"
  , nativeContextDependencies = ["dep-a", "dep-b"]
  }

-- | Caller-supplied byte hasher over the captured snapshot bytes: a pure
-- function of the exact bytes handed to it, standing in for the
-- installed digest provider. Because the gate hashes the snapshot it
-- validates, a stub defined over those same bytes proves the binding
-- plumbing: change the bytes and the previously true digest mismatches.
stubHash :: BS.ByteString -> String
stubHash bytes = "stub:" ++ show (BS.unpack bytes)

stubHasher :: BS.ByteString -> IO (Either String String)
stubHasher bytes = pure (Right (stubHash bytes))

-- | Entry digest bound to the current file bytes: read first, hash what
-- was read, exactly like the driver binds the index digest to the
-- captured snapshot.
stubEntry :: FilePath -> IO (FilePath, String)
stubEntry path = do
  bytes <- BS.readFile path
  pure (path, stubHash bytes)

-- | Schema snapshot read: bounded read plus JSON parse, mirroring the
-- installed schema binding (separate 1 MiB schema cap, unchanged).
loadGateSchema :: FilePath -> IO JVal
loadGateSchema path = do
  input <- readBoundedInput 1048576 path
  case input of
    Left failure -> ioError (userError ("schema snapshot refused: " ++ show failure))
    Right bounded -> case parseJson (decodedText bounded) of
      Left failure -> ioError (userError ("schema parse refused: " ++ failure))
      Right schema -> pure schema

-- | Reserve a unique marker atomically, then create a fresh sibling directory
-- while that marker still excludes collisions. The bracket removes only the
-- directory this invocation created; it never probes or deletes a fixed path.
withOwnedScratch :: (FilePath -> IO a) -> IO a
withOwnedScratch = bracket acquire removeDirectoryRecursive
  where
    acquire = do
      tmp <- getTemporaryDirectory
      (marker, handle) <- openTempFile tmp "boot-native-gate-check-"
      hClose handle `onException` removeFile marker
      let scratch = marker ++ ".dir"
      createDirectory scratch `onException` removeFile marker
      removeFile marker `onException` removeDirectoryRecursive scratch
      return scratch

-- | Actual schema-valid positive through the connected entry: the real
-- fixture pair validates, the receipt carries the exact context and
-- bindings, and the connected entry matches the pure gate over the same
-- snapshot. Synthetic binding check only, not full-207 proof.
positiveRows :: FilePath -> JVal -> IO ()
positiveRows dir schema = do
  let docPath = dir </> "valid-boot-doc.json"
  raw <- BS.readFile docPath
  let cap = toInteger (BS.length raw)
  input <- readBoundedInput cap docPath
  snapshot <- case input of
    Left failure -> ioError (userError ("valid doc snapshot refused: " ++ show failure))
    Right bounded -> pure bounded
  assert "snapshot preserves the exact fixture bytes" (byteCount snapshot == BS.length raw)
  entry <- stubEntry docPath
  let ctx = testContext schema cap
      entries = [entry]
  receipt <- gateAutomaticBootFiles stubHasher ctx entries
  assert "actual schema-valid fixture validates through the connected entry"
    (receipt == BootNativeValidated ctx entries)
  assert "connected entry matches the pure gate over the same snapshot"
    (receipt == gateAutomaticBoot ctx [BootNativeDocument docPath (snd entry) snapshot])
  again <- gateAutomaticBootFiles stubHasher ctx entries
  assert "same input gives the same receipt" (again == receipt)
  bindings <- requireRight "validated receipt renders its bindings"
    (renderBootNativeReceipt receipt)
  assert "rendered bindings match the validated receipt" (bindings == entries)
  -- A stale digest refuses although the bytes are schema-valid: the old
  -- hash-then-reopen shape would have validated these same bytes under
  -- the old hash, so this leg proves the same-bytes binding.
  stale <- gateAutomaticBootFiles stubHasher ctx [(docPath, "stub:stale-digest")]
  assert "stale digest refuses although the bytes are schema-valid"
    (isRefused stale
      && "digest mismatch" `isInfixOf` refusalText stale
      && docPath `isInfixOf` refusalText stale)
  emptyZero <- gateAutomaticBootFiles stubHasher (testContext schema 0) []
  emptyMax <- gateAutomaticBootFiles stubHasher (testContext schema bootNativeCapMax) []
  assert "cap endpoints 0 and 16MiB admit the empty index"
    (emptyZero == BootNativeValidated (testContext schema 0) []
      && emptyMax == BootNativeValidated (testContext schema bootNativeCapMax) [])

-- | Refusal axes through the connected entry over the existing committed
-- fixtures: canonical preflight, digest mismatch, hasher failure,
-- first-failure order, out-of-range caps refusing before any document
-- opens, and refused receipts rendering Left.
refusalRows :: FilePath -> JVal -> IO ()
refusalRows dir schema = do
  let malformedPath = dir </> "malformed-doc.json"
      noncanonicalPath = dir </> "noncanonical-doc.json"
      ctx = testContext schema 1048576
  malformedEntry <- stubEntry malformedPath
  noncanonicalEntry <- stubEntry noncanonicalPath
  malformed <- gateAutomaticBootFiles stubHasher ctx [malformedEntry]
  noncanonical <- gateAutomaticBootFiles stubHasher ctx [noncanonicalEntry]
  assert "malformed fixture refuses at canonical preflight"
    (isRefused malformed
      && "canonical" `isInfixOf` refusalText malformed
      && malformedPath `isInfixOf` refusalText malformed)
  assert "noncanonical fixture refuses at canonical"
    (isRefused noncanonical
      && "canonical" `isInfixOf` refusalText noncanonical
      && noncanonicalPath `isInfixOf` refusalText noncanonical)
  firstMalformed <- gateAutomaticBootFiles stubHasher ctx [malformedEntry, noncanonicalEntry]
  firstNoncanonical <- gateAutomaticBootFiles stubHasher ctx [noncanonicalEntry, malformedEntry]
  assert "first refusal wins in document order"
    (malformedPath `isInfixOf` refusalText firstMalformed
      && noncanonicalPath `isInfixOf` refusalText firstNoncanonical)
  badHigh <- gateAutomaticBootFiles stubHasher
    (testContext schema (bootNativeCapMax + 1)) [(dir </> "absent.json", "d")]
  badLow <- gateAutomaticBootFiles stubHasher
    (testContext schema (-1)) [(dir </> "absent.json", "d")]
  assert "cap above 16MiB refuses before any document opens"
    (isRefused badHigh && "cap" `isInfixOf` refusalText badHigh)
  assert "negative cap refuses before any document opens"
    (isRefused badLow && "cap" `isInfixOf` refusalText badLow)
  assert "foreign validator refuses before any document opens"
    (let foreignCtx = (testContext schema 1048576) { nativeContextValidator = "other-validator" }
     in case gateAutomaticBoot foreignCtx [] of
       BootNativeRefused reasons -> "validator" `isInfixOf` unwords reasons
       BootNativeValidated _ _ -> False)
  assert "refused receipt renders Left with a nonempty reason"
    (case renderBootNativeReceipt malformed of
      Left why -> not (null why)
      Right _ -> False)
  failing <- gateAutomaticBootFiles (\_ -> pure (Left "stub hasher down")) ctx [malformedEntry]
  assert "hasher failure is an input refusal naming the path"
    (isRefused failing
      && malformedPath `isInfixOf` refusalText failing
      && "input" `isInfixOf` refusalText failing)

-- | Input axes through the connected entry over owned scratch files:
-- missing, oversize, exact byte boundary, invalid UTF-8, digest
-- mismatch on schema-valid bytes, ordered first-failure (an
-- earlier-invalid document reports before a later missing or oversize
-- input), and a semantic refusal past the canonical stage.
inputRows :: FilePath -> FilePath -> JVal -> IO ()
inputRows scratch dir schema = do
  let ctx = testContext schema 1048576
      absent = scratch </> "absent.json"
  malformedEntry <- stubEntry (dir </> "malformed-doc.json")
  missing <- gateAutomaticBootFiles stubHasher ctx [(absent, "d")]
  assert "missing document is an input refusal naming the path"
    (isRefused missing
      && absent `isInfixOf` refusalText missing
      && "input" `isInfixOf` refusalText missing)
  writeFile (scratch </> "oversize.json") "null"
  over <- gateAutomaticBootFiles stubHasher (testContext schema 3) [(scratch </> "oversize.json", "d")]
  assert "oversize document is an input refusal naming the path"
    (isRefused over
      && (scratch </> "oversize.json") `isInfixOf` refusalText over
      && "input" `isInfixOf` refusalText over)
  raw <- BS.readFile (scratch </> "oversize.json")
  let size = toInteger (BS.length raw)
  exact <- gateAutomaticBootFiles stubHasher (testContext schema size) [(scratch </> "oversize.json", stubHash raw)]
  short <- gateAutomaticBootFiles stubHasher (testContext schema (size - 1)) [(scratch </> "oversize.json", "d")]
  assert "exact byte size reads: the refusal is semantic, not input"
    (isRefused exact
      && "canonical" `isInfixOf` refusalText exact
      && not ("input" `isInfixOf` refusalText exact))
  assert "one byte under refuses at the bounded read"
    (isRefused short && "input" `isInfixOf` refusalText short)
  BS.writeFile (scratch </> "binary.json") (BS.pack [0xFF, 0xFE, 0x00])
  bad <- gateAutomaticBootFiles stubHasher ctx [(scratch </> "binary.json", "d")]
  assert "non-UTF8 document is an input refusal naming the path"
    (isRefused bad
      && (scratch </> "binary.json") `isInfixOf` refusalText bad
      && "input" `isInfixOf` refusalText bad)
  writeFile (scratch </> "semantic.json") "0"
  semBytes <- BS.readFile (scratch </> "semantic.json")
  sem <- gateAutomaticBootFiles stubHasher ctx [(scratch </> "semantic.json", stubHash semBytes)]
  assert "canonical scalar reaches later semantic validation"
    (isRefused sem && not ("canonical" `isInfixOf` refusalText sem))
  shortCircuit <- gateAutomaticBootFiles stubHasher ctx [(absent, "d1"), malformedEntry]
  assert "input refusal wins by position before later documents"
    (isRefused shortCircuit && absent `isInfixOf` refusalText shortCircuit)
  -- A replacement validating under a foreign digest: schema-valid bytes
  -- from the committed fixture refuse on the digest, never validate.
  validBytes <- BS.readFile (dir </> "valid-boot-doc.json")
  let replacedPath = scratch </> "replaced.json"
  BS.writeFile replacedPath validBytes
  replaced <- gateAutomaticBootFiles stubHasher ctx [(replacedPath, "stub:foreign-digest")]
  assert "schema-valid bytes with a foreign digest refuse on the digest"
    (isRefused replaced
      && "digest mismatch" `isInfixOf` refusalText replaced
      && replacedPath `isInfixOf` refusalText replaced)
  kept <- gateAutomaticBootFiles stubHasher ctx [(replacedPath, stubHash validBytes)]
  assert "same bytes with the true digest validate"
    (kept == BootNativeValidated ctx [(replacedPath, stubHash validBytes)])
  -- Ordered refusal: an earlier-invalid document reports before a later
  -- missing or oversize input (per-document semantics, not
  -- read-all-then-validate).
  writeFile (scratch </> "invalid-first.json") "0"
  firstBytes <- BS.readFile (scratch </> "invalid-first.json")
  let firstEntry = (scratch </> "invalid-first.json", stubHash firstBytes)
      widePath = scratch </> "wide-second.json"
  writeFile widePath "null"
  wideBytes <- BS.readFile widePath
  orderMissing <- gateAutomaticBootFiles stubHasher ctx [firstEntry, (absent, "d")]
  assert "earlier-invalid beats later-missing"
    (isRefused orderMissing
      && (scratch </> "invalid-first.json") `isInfixOf` refusalText orderMissing
      && not (absent `isInfixOf` refusalText orderMissing))
  orderWide <- gateAutomaticBootFiles stubHasher (testContext schema 3)
    [firstEntry, (widePath, stubHash wideBytes)]
  assert "earlier-invalid beats later-oversize"
    (isRefused orderWide
      && (scratch </> "invalid-first.json") `isInfixOf` refusalText orderWide
      && not (widePath `isInfixOf` refusalText orderWide))
  missingFirst <- gateAutomaticBootFiles stubHasher ctx [(absent, "d"), firstEntry]
  assert "earlier-missing still wins by position"
    (isRefused missingFirst && absent `isInfixOf` refusalText missingFirst)

-- | Reuse invalidation over every exact context field plus the bindings:
-- any drift revalidates, refused receipts never reuse, and a
-- hand-reconstructed receipt with a foreign context is never trusted.
reuseRows :: JVal -> IO ()
reuseRows schema = do
  let cap = 1048576
      ctx = testContext schema cap
      bindings = [("a", "digest-a"), ("b", "digest-b")]
      validated = BootNativeValidated ctx bindings
  assert "validated receipt reuses for identical context and bindings"
    (checkBootReuse validated ctx bindings)
  assert "changed schema breaks reuse"
    (not (checkBootReuse validated (testContext (JObj [("const", JNull)]) cap) bindings))
  assert "changed cap breaks reuse"
    (not (checkBootReuse validated (testContext schema (cap + 1)) bindings))
  assert "changed validator breaks reuse"
    (not (checkBootReuse validated (ctx { nativeContextValidator = "other-validator" }) bindings))
  assert "changed tool breaks reuse"
    (not (checkBootReuse validated (ctx { nativeContextTool = "other-tool" }) bindings))
  assert "changed profile breaks reuse"
    (not (checkBootReuse validated (ctx { nativeContextProfile = "other-profile" }) bindings))
  assert "changed dependencies break reuse"
    (not (checkBootReuse validated (ctx { nativeContextDependencies = ["dep-a"] }) bindings))
  assert "changed digest breaks reuse"
    (not (checkBootReuse validated ctx [("a", "digest-changed"), ("b", "digest-b")]))
  assert "reordered bindings break reuse"
    (not (checkBootReuse validated ctx [("b", "digest-b"), ("a", "digest-a")]))
  assert "dropped binding breaks reuse"
    (not (checkBootReuse validated ctx [("a", "digest-a")]))
  assert "added binding breaks reuse"
    (not (checkBootReuse validated ctx (bindings ++ [("c", "digest-c")])))
  assert "refused receipt never reuses"
    (not (checkBootReuse (BootNativeRefused ["stale refusal"]) ctx bindings))
  assert "reconstructed receipt with a foreign context never reuses"
    (not (checkBootReuse (BootNativeValidated (testContext (JObj []) 0) []) ctx bindings))

main :: IO ()
main = do
  args <- getArgs
  let dir = case args of
        (fixtureDir : _) -> fixtureDir
        [] -> "native-hs/boot-native-gate-fixtures"
  schema <- loadGateSchema (dir </> "valid-boot-schema.json")
  positiveRows dir schema
  refusalRows dir schema
  withOwnedScratch (\scratch -> inputRows scratch dir schema)
  reuseRows schema
  putStrLn "BootNativeGateCheck: automatic-boot gate checks passed"
