-- SPDX-License-Identifier: Apache-2.0
-- | Focused legs for the installer-owned persisted native boot-validation
-- receipt: exact-keys render\/parse round-trip, every malformed class
-- refuses, relative-path resolution binds the current index directory,
-- escapes refuse, refused receipts never mint, and the stored context
-- carries 'checkBootReuse' exactly (drift refuses).
--
-- Pure legs only: no provider, no hashing, no fixtures, no builds. The
-- real-207 same-bytes proof stays with the installed @sha256sum@ provider
-- run under a Root strict window; these legs prove the format contract,
-- never corpus-wide qualification.
--
-- Usage: boot-native-receipt-check
--
-- Strict pinned GHC -Wall -Werror, base, bytestring, directory, filepath,
-- text and unix, with -i boot-validation, installed-resources, jstg-input,
-- jstg-validate, boot-canonical-json and jstg-reader.
module Main (main) where

import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  , checkBootReuse
  )
import BootNativeReceipt
  ( PersistedBootNativeReceipt (..)
  , isHexSha256
  , mintPersistedReceipt
  , parseBootNativeReceipt
  , persistedContextAndBindings
  , renderBootNativeReceiptJson
  )
import Control.Monad (unless)
import Data.List (isInfixOf)
import InstalledResources (schemaSha256)

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

requireRight :: String -> Either String a -> IO a
requireRight _label (Right value) = pure value
requireRight label (Left why) = ioError (userError (label ++ ": " ++ why))

requireLeft :: String -> Either String a -> IO String
requireLeft _label (Left why) = pure why
requireLeft label (Right _) = ioError (userError (label ++ ": unexpected acceptance"))

shaA :: String
shaA = replicate 64 'a'

shaB :: String
shaB = replicate 64 'b'

shaC :: String
shaC = replicate 64 'c'

shaD :: String
shaD = replicate 64 'd'

-- | Minimal schema text that parses (never evidence: the gate binds the
-- real pinned schema bytes; this only exercises the text plumbing).
schemaText :: String
schemaText = "{\"type\": \"object\"}"

validReceipt :: PersistedBootNativeReceipt
validReceipt = PersistedBootNativeReceipt
  { persistedCap = bootNativeCapMax
  , persistedValidator = bootNativeValidatorId
  , persistedTool = "/nix/store/java-home/bin/java"
  , persistedProfile = "[(\"source_profile\", \"stable-ghc-9.14\")]"
  , persistedSchemaSha256 = schemaSha256
  , persistedIndexSha256 = shaA
  , persistedFrontendSha256 = shaB
  , persistedSchemaText = schemaText
  , persistedDependencies = [shaC, shaD]
  , persistedDocs = [("docs/a.jstg.json", shaA), ("docs/b.jstg.json", shaB)]
  }

validText :: String
validText = renderBootNativeReceiptJson validReceipt

-- | Replace the first exact occurrence (test-only fixture surgery).
replaceOnce :: String -> String -> String -> String
replaceOnce _ _ [] = []
replaceOnce needle replacement haystack@(first : rest)
  | startsWith needle haystack = replacement ++ drop (length needle) haystack
  | otherwise = first : replaceOnce needle replacement rest
  where
    startsWith [] _ = True
    startsWith _ [] = False
    startsWith (x : xs) (y : ys) = x == y && startsWith xs ys

main :: IO ()
main = do
  -- Round-trip: render then parse is the identity, and the rendered text
  -- carries the versioned tag plus every strict binding exactly once.
  parsed <- requireRight "round-trip" (parseBootNativeReceipt "receipt" validText)
  assert "round-trip identity" (parsed == validReceipt)
  assert "tag rendered" ("\"manifest\": \"boot-native-receipt/1\"" `isInfixOf` validText)
  assert "cap rendered" ("\"cap\": 16777216" `isInfixOf` validText)
  assert "validator rendered" (bootNativeValidatorId `isInfixOf` validText)
  assert "re-render stable" (renderBootNativeReceiptJson parsed == validText)

  -- Malformed classes refuse (each falls back to full validation upstream).
  _ <- requireLeft "wrong tag" (parseBootNativeReceipt "r" (replaceOnce "boot-native-receipt/1" "boot-native-receipt/2" validText))
  _ <- requireLeft "extra field" (parseBootNativeReceipt "r" (replaceOnce "\"cap\":" "\"extra\": 1,\n  \"cap\":" validText))
  _ <- requireLeft "missing field" (parseBootNativeReceipt "r" (replaceOnce "  \"tool\": \"/nix/store/java-home/bin/java\",\n" "" validText))
  _ <- requireLeft "bad validator" (parseBootNativeReceipt "r" (replaceOnce bootNativeValidatorId "other-validator" validText))
  _ <- requireLeft "cap out of range" (parseBootNativeReceipt "r" (replaceOnce "\"cap\": 16777216" "\"cap\": 16777217" validText))
  _ <- requireLeft "cap negative" (parseBootNativeReceipt "r" (replaceOnce "\"cap\": 16777216" "\"cap\": -1" validText))
  _ <- requireLeft "bad index sha" (parseBootNativeReceipt "r" (replaceOnce ("\"index_sha256\": \"" ++ shaA ++ "\"") "\"index_sha256\": \"xyz\"" validText))
  _ <- requireLeft "bad schema sha" (parseBootNativeReceipt "r" (replaceOnce ("\"schema_sha256\": \"" ++ schemaSha256 ++ "\"") ("\"schema_sha256\": \"" ++ shaA ++ "\"") validText))
  _ <- requireLeft "absolute doc path" (parseBootNativeReceipt "r" (replaceOnce "\"path\": \"docs/a.jstg.json\"" "\"path\": \"/abs/a.jstg.json\"" validText))
  _ <- requireLeft "escaping doc path" (parseBootNativeReceipt "r" (replaceOnce "\"path\": \"docs/a.jstg.json\"" "\"path\": \"../a.jstg.json\"" validText))
  _ <- requireLeft "duplicate docs" (parseBootNativeReceipt "r" (replaceOnce "\"path\": \"docs/b.jstg.json\"" "\"path\": \"docs/a.jstg.json\"" validText))
  _ <- requireLeft "empty docs" (parseBootNativeReceipt "r" (removeRow rowB (removeRow rowA validText)))
  _ <- requireLeft "empty deps" (parseBootNativeReceipt "r" (replaceOnce depB "" (replaceOnce depA "" validText)))
  _ <- requireLeft "bad schema text" (parseBootNativeReceipt "r" (replaceOnce "\"schema_text\": \"{\\\"type\\\": \\\"object\\\"}\"" "\"schema_text\": \"{oops\"" validText))
  _ <- requireLeft "doc row extra key" (parseBootNativeReceipt "r" (replaceOnce "{\"path\":" "{\"extra\": 1, \"path\":" validText))
  _ <- requireLeft "trailing garbage" (parseBootNativeReceipt "r" (validText ++ "x"))
  _ <- requireLeft "top-level array" (parseBootNativeReceipt "r" "[]")

  -- Resolution binds the CURRENT index directory; escapes refuse.
  (storedCtx, storedBindings) <-
    requireRight "resolve" (persistedContextAndBindings parsed "/prefix/share/ghc-jvm")
  assert "resolved under index dir"
    (storedBindings == [("/prefix/share/ghc-jvm/docs/a.jstg.json", shaA), ("/prefix/share/ghc-jvm/docs/b.jstg.json", shaB)])
  assert "stored cap carried" (nativeContextCap storedCtx == bootNativeCapMax)
  assert "stored validator carried" (nativeContextValidator storedCtx == bootNativeValidatorId)

  -- The stored context carries checkBootReuse exactly: identical fresh
  -- inputs accept, any drift (tool here) refuses.
  let freshCtx = storedCtx
      freshBindings = storedBindings
  assert "exact reuse accepts" (checkBootReuse (BootNativeValidated storedCtx storedBindings) freshCtx freshBindings)
  assert "tool drift refuses"
    (not (checkBootReuse (BootNativeValidated storedCtx storedBindings) (freshCtx { nativeContextTool = "/other/java" }) freshBindings))
  assert "binding drift refuses"
    (not (checkBootReuse (BootNativeValidated storedCtx storedBindings) freshCtx [("/prefix/share/ghc-jvm/docs/a.jstg.json", shaC), ("/prefix/share/ghc-jvm/docs/b.jstg.json", shaB)]))
  assert "refused never reuses" (not (checkBootReuse (BootNativeRefused ["x"]) freshCtx freshBindings))
  -- Dependency-universe skew refuses: a receipt minted against a
  -- different install tree (an envelope pair present at use but absent
  -- at mint, or any added/missing/reordered dependency snapshot) never
  -- reuses; the gate falls back to full validation upstream. Order is
  -- significant: the stored list compares exactly.
  assert "extra dep snapshot refuses"
    (not (checkBootReuse (BootNativeValidated storedCtx storedBindings) (freshCtx { nativeContextDependencies = nativeContextDependencies freshCtx ++ [shaA] }) freshBindings))
  assert "missing dep snapshot refuses"
    (not (checkBootReuse (BootNativeValidated storedCtx storedBindings) (freshCtx { nativeContextDependencies = drop 1 (nativeContextDependencies freshCtx) }) freshBindings))
  assert "reordered dep snapshots refuse"
    (not (checkBootReuse (BootNativeValidated storedCtx storedBindings) (freshCtx { nativeContextDependencies = reverse (nativeContextDependencies freshCtx) }) freshBindings))

  -- Minting: a refused receipt never mints; bindings escaping the mint
  -- index directory never mint.
  _ <- requireLeft "refused never mints"
    (mintPersistedReceipt "/idx" (BootNativeRefused ["boom"]) schemaText shaA shaB)
  _ <- requireLeft "escaping binding never mints"
    (mintPersistedReceipt "/idx"
      (BootNativeValidated storedCtx [("/elsewhere/a.jstg.json", shaA)])
      schemaText shaA shaB)
  minted <- requireRight "mint"
    (mintPersistedReceipt "/prefix/share/ghc-jvm"
      (BootNativeValidated storedCtx storedBindings)
      schemaText shaA shaB)
  assert "mint round-trips" (minted == validReceipt)

  -- Hex predicate never empty-accepts.
  assert "hex accepts" (isHexSha256 shaA)
  assert "hex refuses short" (not (isHexSha256 "abc"))
  assert "hex refuses upper" (not (isHexSha256 (map toUpperHex shaA)))
  assert "hex refuses empty" (not (isHexSha256 ""))
  putStrLn "boot-native-receipt-check: 38 legs passed"
  where
    toUpperHex c
      | c >= 'a' && c <= 'f' = toEnum (fromEnum c - 32)
      | otherwise = c
    rowA = "    {\"path\": \"docs/a.jstg.json\", \"sha256\": \"" ++ shaA ++ "\"},\n"
    rowB = "    {\"path\": \"docs/b.jstg.json\", \"sha256\": \"" ++ shaB ++ "\"}\n"
    removeRow row = replaceOnce row ""
    depA = "    \"" ++ shaC ++ "\",\n"
    depB = "    \"" ++ shaD ++ "\"\n"
