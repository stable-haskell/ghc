-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Automatic native boot gate controls: hand-built inputs through the
-- committed 'gateAutomaticBoot' entry, covering the validated receipt,
-- every refusal axis (malformed, noncanonical, ordering, cap policy)
-- and the reuse predicate. The refusal-model schema placeholder is
-- synthetic and refusals below never depend on the verdict it would
-- give a real JSTG document; nothing here is producer evidence and no
-- corpus-wide qualification is claimed.
--
-- Usage: boot-native-gate-check [FIXTURE_DIR]
-- FIXTURE_DIR defaults to native-hs/boot-native-gate-fixtures (repo
-- root relative) and holds malformed-doc.json and
-- noncanonical-doc.json. No fixture is executed; file bytes are fed as
-- caller-read document text, exactly the contract the gate documents.
--
-- Strict pinned GHC -Wall -Werror, base, bytestring, directory and
-- filepath, with -i boot-validation, jstg-input, jstg-validate,
-- jstg-reader.
module Main (main) where

import BootNativeGate
  ( BootNativeDocument (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , checkBootReuse
  , gateAutomaticBoot
  , renderBootNativeReceipt
  )
import Control.Monad (unless)
import Data.List (isInfixOf)
import Jstg.Json (JVal (..))
import System.Environment (getArgs)
import System.FilePath ((</>)

-- | Refusal-model schema placeholder: synthetic outcomes below never
-- depend on the verdict it would give a real JSTG document.
schema :: JVal
schema = JObj [("const", JNull)]

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

requireRight :: String -> Either String a -> IO a
requireRight label (Right value) = pure value
requireRight label (Left why) = ioError (userError (label ++ ": " ++ why))

isRefused :: BootNativeReceipt -> Bool
isRefused (BootNativeRefused _) = True
isRefused _ = False

refusalText :: BootNativeReceipt -> String
refusalText (BootNativeRefused reasons) = unwords reasons
refusalText _ = ""

fixtureDoc :: FilePath -> String -> String -> BootNativeDocument
fixtureDoc path digest text = BootNativeDocument path digest text

positiveRows :: IO ()
positiveRows = do
  assert "empty automatic index validates with no bindings"
    (gateAutomaticBoot schema 1048576 [] == BootNativeValidated [])
  assert "cap endpoints 0 and 16MiB admit the empty index"
    (gateAutomaticBoot schema 0 [] == BootNativeValidated []
      && gateAutomaticBoot schema bootNativeCapMax [] == BootNativeValidated [])
  bindings <- requireRight "validated receipt renders its bindings"
    (renderBootNativeReceipt (BootNativeValidated [("a", "digest-a")]))
  assert "rendered bindings match the validated receipt" (bindings == [("a", "digest-a")])
  assert "validated receipt reuses for identical bindings"
    (checkBootReuse (BootNativeValidated [("a", "digest-a")]) [("a", "digest-a")])
  assert "same input gives the same receipt"
    (gateAutomaticBoot schema 1048576 []
      == gateAutomaticBoot schema 1048576 [])

refusalRows :: FilePath -> String -> String -> IO ()
refusalRows dir malformed noncanonical = do
  let malformedPath = dir </> "malformed-doc.json"
      noncanonicalPath = dir </> "noncanonical-doc.json"
      malformedReceipt = gateAutomaticBoot schema 1048576
        [fixtureDoc malformedPath "digest-malformed" malformed]
      noncanonicalReceipt = gateAutomaticBoot schema 1048576
        [fixtureDoc noncanonicalPath "digest-noncanonical" noncanonical]
  assert "malformed fixture refuses at canonical preflight"
    (isRefused malformedReceipt
      && "canonical" `isInfixOf` refusalText malformedReceipt
      && malformedPath `isInfixOf` refusalText malformedReceipt)
  assert "noncanonical fixture refuses at canonical"
    (isRefused noncanonicalReceipt
      && "canonical" `isInfixOf` refusalText noncanonicalReceipt
      && noncanonicalPath `isInfixOf` refusalText noncanonicalReceipt)
  assert "first refusal wins in document order"
    (malformedPath `isInfixOf` refusalText
      (gateAutomaticBoot schema 1048576
        [ fixtureDoc malformedPath "digest-a" malformed
        , fixtureDoc noncanonicalPath "digest-b" noncanonical
        ])
      && noncanonicalPath `isInfixOf` refusalText
      (gateAutomaticBoot schema 1048576
        [ fixtureDoc noncanonicalPath "digest-b" noncanonical
        , fixtureDoc malformedPath "digest-a" malformed
        ]))
  assert "cap above 16MiB refuses before any document"
    (isRefused (gateAutomaticBoot schema (bootNativeCapMax + 1) []))
  assert "negative cap refuses before any document"
    (isRefused (gateAutomaticBoot schema (-1) []))
  assert "refused receipt renders Left with a nonempty reason"
    (let rendered = renderBootNativeReceipt malformedReceipt
     in isLeft rendered
       && case rendered of
         Left why -> not (null why)
         Right _ -> False)

reuseRows :: IO ()
reuseRows = do
  let validated = BootNativeValidated [("a", "digest-a"), ("b", "digest-b")]
  assert "changed digest breaks reuse"
    (not (checkBootReuse validated [("a", "digest-changed"), ("b", "digest-b")]))
  assert "reordered bindings break reuse"
    (not (checkBootReuse validated [("b", "digest-b"), ("a", "digest-a")]))
  assert "dropped binding breaks reuse"
    (not (checkBootReuse validated [("a", "digest-a")]))
  assert "refused receipt never reuses"
    (not (checkBootReuse (BootNativeRefused ["stale refusal"]) [("a", "digest-a")]))

main :: IO ()
main = do
  args <- getArgs
  let dir = case args of
        (fixtureDir : _) -> fixtureDir
        [] -> "native-hs/boot-native-gate-fixtures"
  malformed <- readFile (dir </> "malformed-doc.json")
  noncanonical <- readFile (dir </> "noncanonical-doc.json")
  positiveRows
  refusalRows dir malformed noncanonical
  reuseRows
  putStrLn "BootNativeGateCheck: automatic-boot gate checks passed"
