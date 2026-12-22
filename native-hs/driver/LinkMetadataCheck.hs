-- SPDX-License-Identifier: Apache-2.0
-- | Self-check for 'LinkMetadata'.
--
-- Roundtrip vectors (decode then re-encode must be byte-exact) plus
-- cross-checks against the independent Java reader behavior (read-only
-- reference, never edited): 'ghcjvm.rts.Json' canonical rules,
-- 'ghcjvm.rts.Linker' manifest validation, 'ghcjvm.compiler.Codegen'
-- writer shapes, and the 'PruneRegressionCheck' reference bytes.
--
-- The embedded accept manifest mirrors @fixtures/Main.link.json@
-- field-for-field (see @fixtures/PROVENANCE.txt@). With no arguments the
-- embedded vectors run; each @FILE@ argument additionally runs the file
-- leg (decode must succeed and re-encode byte-exactly). Exit non-zero on
-- any unexpected verdict.
--
-- Intended intake run (from the repository root):
-- @ghc --make -Wall -package bytestring -inative-hs/driver
-- native-hs/driver/LinkMetadataCheck.hs -o /tmp/lmcheck@
-- then @\/tmp\/lmcheck
-- native-hs/driver/fixtures-link-metadata/Main.link.json@.
module Main (main) where

import LinkMetadata
  ( Binding (..)
  , BindingKind (..)
  , Identity (..)
  , Manifest (..)
  , decodeManifest
  , decodeManifestChecked
  , decodeManifestCheckedBytes
  , encodeManifest
  , hasDuplicateBindings
  , parseCanonical
  , parseCanonicalBytes
  , renderCanonical
  )
import qualified Data.ByteString as BS
import Data.Char (ord)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ verdicts

pass :: String -> IO Int
pass label = do
  putStrLn ("PASS " ++ label)
  return 0

refuse :: String -> IO Int
refuse label = do
  hPutStrLn stderr ("FAIL " ++ label)
  return 1

-- | Accept vector: decode must succeed, the shape predicate must hold,
-- and re-encoding must reproduce the input bytes exactly.
checkRoundtrip :: String -> String -> (Manifest -> Bool) -> IO Int
checkRoundtrip label input shaped =
  case decodeManifest input of
    Left err -> refuse (label ++ " refused: " ++ err)
    Right manifest
      | encodeManifest manifest /= input ->
          refuse (label ++ " re-encode differs from input")
      | not (shaped manifest) ->
          refuse (label ++ " unexpected decoded shape")
      | otherwise -> pass (label ++ " accepted with byte-exact roundtrip")

-- | Accept vector without byte equality (duplicate-merge cases).
checkAcceptShape :: String -> String -> (Manifest -> Bool) -> IO Int
checkAcceptShape label input shaped =
  case decodeManifest input of
    Left err -> refuse (label ++ " refused: " ++ err)
    Right manifest
      | not (shaped manifest) -> refuse (label ++ " unexpected decoded shape")
      | otherwise -> pass (label ++ " accepted")

-- | Refuse vector: the input must be canonically framed (so it reaches
-- model validation) yet refused by the model rules. A vector that fails
-- to parse is reported as a broken vector, never as a pass.
checkRefuseDoc :: String -> String -> IO Int
checkRefuseDoc label input =
  case parseCanonical input of
    Left err -> refuse (label ++ " broken vector, parse failed: " ++ err)
    Right _ ->
      case decodeManifest input of
        Left _ -> pass (label ++ " refused")
        Right manifest ->
          refuse (label ++ " accepted: " ++ show (length (manifestBindings manifest)))

-- | Canonical-JSON accept vector (framing layer only).
checkCanonAccept :: String -> String -> IO Int
checkCanonAccept label input =
  case parseCanonical input of
    Left err -> refuse (label ++ " refused: " ++ err)
    Right _ -> pass (label ++ " parsed")

-- | Canonical-JSON refuse vector (framing layer only).
checkCanonRefuse :: String -> String -> IO Int
checkCanonRefuse label input =
  case parseCanonical input of
    Left _ -> pass (label ++ " refused")
    Right _ -> refuse (label ++ " parsed")

-- | Canonical-JSON refuse vector with one exact expected diagnostic
-- (pins error precedence after a plain run and on schema-like keys).
checkCanonExactError :: String -> String -> String -> IO Int
checkCanonExactError label input expected =
  case parseCanonical input of
    Left err
      | err == expected -> pass (label ++ " refused with preserved diagnostic")
      | otherwise -> refuse (label ++ " diagnostic differs: " ++ err ++ " /= " ++ expected)
    Right _ -> refuse (label ++ " parsed")

-- | Canonical roundtrip vector: parsing and rendering reproduces the
-- input bytes exactly, so every decoded key spelling is pinned.
checkCanonRoundtrip :: String -> String -> IO Int
checkCanonRoundtrip label input =
  case parseCanonical input of
    Left err -> refuse (label ++ " refused: " ++ err)
    Right val
      | renderCanonical val /= input -> refuse (label ++ " re-render differs")
      | otherwise -> pass (label ++ " parsed with byte-exact roundtrip")

-- | Checked accept vector: both decoders agree, the flag is exactly
-- @encodeManifest m == input@ (and the expected verdict), and the
-- shape predicate holds.
checkChecked :: String -> String -> Bool -> (Manifest -> Bool) -> IO Int
checkChecked label input expected shaped =
  case (decodeManifest input, decodeManifestChecked input) of
    (Right manifest, Right (checked, canonical))
      | checked /= manifest ->
          refuse (label ++ " checked manifest differs from decodeManifest")
      | canonical /= expected ->
          refuse (label ++ " canonical flag differs from expected verdict")
      | canonical /= (encodeManifest manifest == input) ->
          refuse (label ++ " canonical flag disagrees with re-encoding")
      | not (shaped manifest) -> refuse (label ++ " unexpected decoded shape")
      | otherwise -> pass (label ++ " checked verdict matches re-encoding")
    (Left err, Left checkedErr)
      | err == checkedErr -> refuse (label ++ " refused: " ++ err)
      | otherwise -> refuse (label ++ " checked error differs: " ++ checkedErr)
    _ -> refuse (label ++ " decodeManifest and decodeManifestChecked disagree")

-- | Checked refuse vector: both decoders refuse with the identical
-- error text, preserving cold diagnostics.
checkCheckedSameError :: String -> String -> IO Int
checkCheckedSameError label input =
  case (decodeManifest input, decodeManifestChecked input) of
    (Left err, Left checkedErr)
      | err == checkedErr -> pass (label ++ " refused with identical error")
      | otherwise ->
          refuse (label ++ " checked error differs: " ++ checkedErr ++ " /= " ++ err)
    _ -> refuse (label ++ " was not refused identically by both decoders")

-- | Checked refuse vector with one exact expected diagnostic.
checkCheckedExactError :: String -> String -> String -> IO Int
checkCheckedExactError label input expected =
  case (decodeManifest input, decodeManifestChecked input) of
    (Left err, Left checkedErr)
      | err == expected && checkedErr == expected ->
          pass (label ++ " refused with preserved diagnostic")
      | otherwise ->
          refuse (label ++ " diagnostic differs: " ++ checkedErr ++ " /= " ++ expected)
    _ -> refuse (label ++ " was not refused identically by both decoders")

-- | Direct 'hasDuplicateBindings' verdict over constructed bindings.
checkDupBindings :: String -> [Binding] -> Bool -> IO Int
checkDupBindings label bindings expected
  | hasDuplicateBindings bindings == expected = pass (label ++ " duplicate verdict")
  | otherwise = refuse (label ++ " unexpected duplicate verdict")

-- ------------------------------------------------------------ bytes parity

-- | Pack an ASCII vector as bytes (callers guard on ASCII first).
bytesOf :: String -> BS.ByteString
bytesOf s = BS.pack (map (fromIntegral . ord) s)

isAsciiText :: String -> Bool
isAsciiText s = all (\c -> ord c < 128) s

-- | Differential parity: the ASCII ByteString client of the one
-- grammar must return exactly the 'String' client's result (value or
-- diagnostic) and exactly the checked decoder's result on the same
-- document. Non-ASCII vectors use the String client by design.
checkBytesParity :: String -> String -> IO Int
checkBytesParity label input
  | not (isAsciiText input) =
      pass (label ++ " bytes parity skipped (non-ASCII)")
  | parseCanonical input == parseCanonicalBytes (bytesOf input)
      && decodeManifestCheckedBytes (bytesOf input)
        == decodeManifestChecked input =
        pass (label ++ " bytes parity")
  | otherwise =
      refuse (label ++ " bytes parity differs: string="
        ++ show (parseCanonical input)
        ++ " bytes=" ++ show (parseCanonicalBytes (bytesOf input)))

-- | Byte-level refuse vector with one exact expected diagnostic.
checkBytesExactRefuse :: String -> BS.ByteString -> String -> IO Int
checkBytesExactRefuse label input expected =
  case parseCanonicalBytes input of
    Left err
      | err == expected -> pass (label ++ " refused with preserved diagnostic")
      | otherwise -> refuse (label ++ " diagnostic differs: " ++ err)
    Right _ -> refuse (label ++ " parsed")

-- ------------------------------------------------------------ doc builders

-- | Minimal canonical shell; empty fragments render as @[]@.
mkDoc :: String -> String -> String -> String -> String -> String -> String
mkDoc unit modName bindings ctors defs statics =
  "{\"bindings\":[" ++ bindings ++ "],\"class\":\"c\",\"constructors\":["
    ++ ctors ++ "],\"format\":\"ghc-jvm-link\",\"imports\":[],\"module\":\""
    ++ modName ++ "\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":["
    ++ defs ++ "],\"statics\":[" ++ statics ++ "],\"unit\":\"" ++ unit
    ++ "\",\"version\":3}"

-- | Canonical identity value.
mkIdent :: String -> String -> String -> String -> String -> String
mkIdent entity unit modName name ns =
  "{\"entity\":\"" ++ entity ++ "\",\"module\":\"" ++ modName ++ "\",\"name\":\""
    ++ name ++ "\",\"ns\":\"" ++ ns ++ "\",\"unit\":\"" ++ unit ++ "\"}"

-- | Canonical identity value with optional @ord@\/@parent@, spliced in
-- sorted key position (after @ns@, before @unit@).
mkIdentOP :: String -> String -> String -> String -> String -> Maybe Int -> Maybe String -> String
mkIdentOP entity unit modName name ns ordVal parentVal =
  "{\"entity\":\"" ++ entity ++ "\",\"module\":\"" ++ modName ++ "\",\"name\":\""
    ++ name ++ "\",\"ns\":\"" ++ ns ++ "\"" ++ ordFrag ++ parentFrag
    ++ ",\"unit\":\"" ++ unit ++ "\"}"
  where
    ordFrag =
      case ordVal of
        Nothing -> ""
        Just n -> ",\"ord\":" ++ show n
    parentFrag =
      case parentVal of
        Nothing -> ""
        Just p -> ",\"parent\":\"" ++ p ++ "\""

-- | The reference accept manifest: mirrors @fixtures/Main.link.json@
-- field-for-field (provenance: @fixtures/PROVENANCE.txt@).
fixtureBytes :: String
fixtureBytes =
  "{\"bindings\":[{\"id\":{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\",\"refs\":[{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"static\",\"ns\":\"v\",\"unit\":\"main\"},{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"leaf\",\"ns\":\"v\",\"unit\":\"main\"},{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"Pair\",\"ns\":\"d\",\"unit\":\"main\"}]},{\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"leaf\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\",\"refs\":[]},{\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"static\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"static\",\"refs\":[]},{\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"dead\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\",\"refs\":[]}],\"class\":\"hs/main/Main\",\"constructors\":[{\"field_reps\":[\"lifted\"],\"id\":{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"Pair\",\"ns\":\"d\",\"unit\":\"main\"},\"tag\":1}],\"format\":\"ghc-jvm-link\",\"imports\":[{\"arg_reps\":[\"lifted\"],\"arity\":1,\"id\":{\"entity\":\"binding\",\"module\":\"Unused\",\"name\":\"slot\",\"ns\":\"v\",\"unit\":\"main\"},\"result_reps\":[\"lifted\"]}],\"module\":\"Main\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[{\"args\":[{\"kind\":\"binding\",\"static\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"leaf\",\"ns\":\"v\",\"unit\":\"main\"}}],\"con\":{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"Pair\",\"ns\":\"d\",\"unit\":\"main\"},\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"static\",\"ns\":\"v\",\"unit\":\"main\"}},{\"args\":[{\"word\":\"7\"}],\"con\":{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"Pair\",\"ns\":\"d\",\"unit\":\"main\"},\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"dead\",\"ns\":\"v\",\"unit\":\"main\"}}],\"statics\":[{\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"static\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"static\"}],\"unit\":\"main\",\"version\":3}"

-- | Full shell with explicit envelope fields (for version\/format\/abi
-- negatives); @version@ is the raw number text.
mkDocV :: String -> String -> String -> String -> String -> String -> String -> String -> String -> String
mkDocV format version abi unit modName bindings ctors defs statics =
  "{\"bindings\":[" ++ bindings ++ "],\"class\":\"c\",\"constructors\":["
    ++ ctors ++ "],\"format\":\"" ++ format ++ "\",\"imports\":[],\"module\":\""
    ++ modName ++ "\",\"rts_abi\":\"" ++ abi ++ "\",\"static_defs\":["
    ++ defs ++ "],\"statics\":[" ++ statics ++ "],\"unit\":\"" ++ unit
    ++ "\",\"version\":" ++ version ++ "}"

-- | Every binding kind plus every static-arg shape, all canonical.
kindsBytes :: String
kindsBytes =
  "{\"bindings\":[{\"arg_reps\":[\"lifted\"],\"arity\":1,\"id\":"
    ++ mkIdent "binding" "u2" "Kinds" "f" "v"
    ++ ",\"kind\":\"function\",\"label\":7,\"refs\":["
    ++ mkIdent "binding" "u2" "Kinds" "c" "v" ++ ","
    ++ mkIdent "constructor" "u2" "Kinds" "K" "d"
    ++ "],\"result_reps\":[\"lifted\"]},{\"id\":"
    ++ mkIdent "binding" "u2" "Kinds" "c" "v"
    ++ ",\"kind\":\"caf\",\"label\":3,\"refs\":[]},{\"bytes\":\"00ff\",\"id\":"
    ++ mkIdent "binding" "u2" "Kinds" "a" "v"
    ++ ",\"kind\":\"addr\",\"refs\":[]},{\"id\":"
    ++ mkIdent "binding" "u2" "Kinds" "r" "v"
    ++ ",\"kind\":\"refused\",\"refs\":[],\"refusal\":\"boom\"}],"
    ++ "\"class\":\"hs/kinds/Kinds\",\"constructors\":[{\"field_reps\":[\"lifted\",\"word\"],\"id\":"
    ++ mkIdent "constructor" "u2" "Kinds" "K" "d"
    ++ ",\"tag\":2}],\"format\":\"ghc-jvm-link\",\"imports\":[{\"arg_reps\":[],\"arity\":0,\"id\":"
    ++ mkIdent "binding" "u2" "Imp" "i1" "v"
    ++ ",\"result_reps\":[]},{\"arg_reps\":[\"lifted\"],\"arity\":1,\"id\":"
    ++ mkIdent "binding" "u2" "Imp" "i2" "v"
    ++ "}],\"module\":\"Kinds\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[{\"args\":[{\"word\":\"7\"},{\"null_addr\":true},{\"label\":\"sym\"},{\"kind\":\"addr\",\"static\":"
    ++ mkIdent "binding" "u2" "Kinds" "a" "v"
    ++ "}],\"con\":"
    ++ mkIdent "constructor" "u2" "Kinds" "K" "d" ++ ",\"id\":"
    ++ mkIdent "binding" "u2" "Kinds" "s" "v"
    ++ "}],\"statics\":[{\"id\":"
    ++ mkIdent "binding" "u2" "Kinds" "s" "v"
    ++ ",\"kind\":\"static\"}],\"unit\":\"u2\",\"version\":3}"

-- | The H0 root-main exception: @:Main.main@ carried by a home-unit
-- @main@ manifest must be accepted.
rootMainBytes :: String
rootMainBytes =
  mkDoc "main" "Main" rootBinding "" "" ""
  where
    rootBinding =
      "{\"id\":" ++ mkIdent "binding" "main" ":Main" "main" "v"
        ++ ",\"kind\":\"static\",\"refs\":[]}"

-- | Regression (+): a non-@main@ home unit's manifest carrying its
-- own unit's @:Main.main@ must be accepted (the multi-home-unit
-- target-file-path shape: unit @p1-0@, module @Main@). Before the
-- fix this refused with "binding :Main.main is declared in module
-- Main but names module :Main". The qualified identity is retained
-- verbatim, never collapsed to @main@.
rootMainQualifiedBytes :: String
rootMainQualifiedBytes =
  mkDoc "p1-0" "Main" rootBinding "" "" ""
  where
    rootBinding =
      "{\"id\":" ++ mkIdent "binding" "p1-0" ":Main" "main" "v"
        ++ ",\"kind\":\"static\",\"refs\":[]}"

-- | Two identical constructor descriptions merge; conflicting ones refuse.
ctorDupBytes :: String
ctorDupBytes = mkDoc "u" "M" staticBinding (ctor ++ "," ++ ctor) "" ""

ctorConflictBytes :: String
ctorConflictBytes = mkDoc "u" "M" staticBinding (ctor ++ "," ++ ctor2) "" ""

staticBinding :: String
staticBinding =
  "{\"id\":" ++ mkIdent "binding" "u" "M" "s" "v"
    ++ ",\"kind\":\"static\",\"refs\":[]}"

ctor :: String
ctor =
  "{\"field_reps\":[\"lifted\"],\"id\":"
    ++ mkIdent "constructor" "u" "M" "K" "d" ++ ",\"tag\":1}"

ctor2 :: String
ctor2 =
  "{\"field_reps\":[\"lifted\"],\"id\":"
    ++ mkIdent "constructor" "u" "M" "K" "d" ++ ",\"tag\":2}"

-- | Method accessor with identity @parent@ (real CString-O1 writer shape,
-- e.g. @getConst@ in @Const@): @parent@ must decode and re-encode
-- byte-exactly on both the binding id and its refs.
parentBytes :: String
parentBytes =
  mkDoc "u" "M" parentBinding "" "" ""
  where
    parentBinding =
      "{\"id\":" ++ mkIdentOP "binding" "u" "M" "getConst" "f" Nothing (Just "Const")
        ++ ",\"kind\":\"function\",\"refs\":["
        ++ mkIdentOP "binding" "u" "M" "unConst" "f" Nothing (Just "Const") ++ "]}"

-- | Numbered worker with identity @ord@ (real writer shape, e.g. @lvl12@
-- with @ord@ 0): @ord@ must decode and re-encode byte-exactly.
ordBytes :: String
ordBytes =
  mkDoc "u" "M" ordBinding "" "" ""
  where
    ordBinding =
      "{\"id\":" ++ mkIdentOP "binding" "u" "M" "lvl12" "v" (Just 0) Nothing
        ++ ",\"kind\":\"function\",\"refs\":[]}"

-- | Import row without @arity@: the @Linker@ refuses it at link time.
importMissingArity :: String
importMissingArity =
  "{\"bindings\":[],\"class\":\"c\",\"constructors\":[],\"format\":\"ghc-jvm-link\",\"imports\":[{\"arg_reps\":[],\"id\":"
    ++ mkIdent "binding" "u" "M" "i" "v"
    ++ "}],\"module\":\"M\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[],\"statics\":[],\"unit\":\"u\",\"version\":3}"

-- | Manifest without the @bindings@ array.
missingBindings :: String
missingBindings =
  "{\"class\":\"c\",\"constructors\":[],\"format\":\"ghc-jvm-link\",\"imports\":[],\"module\":\"M\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[],\"statics\":[],\"unit\":\"u\",\"version\":3}"

-- | Total trailing-character drop for mutant vectors that splice an extra
-- key by removing the closing brace of a builder document. On every
-- non-empty input this keeps the exact 'init' bytes; the unexpected empty
-- input maps to @""@, which fails 'parseCanonical' so 'checkRefuseDoc'
-- reports a broken vector (a loud refusal) instead of crashing.
dropTrailing :: String -> String
dropTrailing [] = []
dropTrailing xs = take (length xs - 1) xs

-- ------------------------------------------------------------ vectors

-- | Model refuse vectors. Each must be canonically framed (so it reaches
-- model validation) yet refused by the model rules; the helper enforces
-- both legs, so a malformed vector fails loudly instead of passing.
negDocs :: [(String, String)]
negDocs =
  [ ("version-2-stale", mkDocV "ghc-jvm-link" "2" "ghc-jvm-rts-0.4-draft" "u" "M" "" "" "" "")
  , ("bad-format", mkDocV "other" "3" "ghc-jvm-rts-0.4-draft" "u" "M" "" "" "" "")
  , ("bad-abi", mkDocV "ghc-jvm-link" "3" "ghc-jvm-rts-0.0" "u" "M" "" "" "" "")
  , ("missing-bindings", missingBindings)
  , ("binding-missing-id", mkDoc "u" "M" "{\"kind\":\"static\",\"refs\":[]}" "" "" "")
  , ("binding-missing-refs", mkDoc "u" "M" ("{\"id\":" ++ sIdent ++ ",\"kind\":\"static\"}") "" "" "")
  , ("duplicate-binding", mkDoc "u" "M" (staticBinding ++ "," ++ staticBinding) "" "" "")
  , ("ctor-conflict", ctorConflictBytes)
  , ("unknown-top-key", dropTrailing (mkDoc "u" "M" "" "" "" "") ++ ",\"zzz\":1}")
  , ("unknown-binding-key", mkDoc "u" "M" ("{\"id\":" ++ sIdent ++ ",\"kind\":\"static\",\"refs\":[],\"zzz\":1}") "" "" "")
  , ("unknown-identity-key", mkDoc "u" "M" ("{\"id\":" ++ dropTrailing sIdent ++ ",\"zzz\":\"v\"}" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("identity-parent-number", mkDoc "u" "M" ("{\"id\":" ++ badParentIdent ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("identity-ord-string", mkDoc "u" "M" ("{\"id\":" ++ badOrdIdent ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("identity-parent-plus-unknown-key", mkDoc "u" "M" ("{\"id\":" ++ parentUnknownIdent ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("module-mismatch", mkDoc "u" "M" ("{\"id\":" ++ mkIdent "binding" "u" "Other" "s" "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-wrong-unit", mkDoc "other" "Main" ("{\"id\":" ++ mkIdent "binding" "main" ":Main" "main" "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-foreign-main-unit", mkDoc "p1-0" "Main" ("{\"id\":" ++ mkIdent "binding" "main" ":Main" "main" "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-foreign-other-unit", mkDoc "p1-0" "Main" ("{\"id\":" ++ mkIdent "binding" "p2-0" ":Main" "main" "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-constructor-entity", mkDoc "p1-0" "Main" ("{\"id\":" ++ mkIdent "constructor" "p1-0" ":Main" "main" "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-with-parent", mkDoc "p1-0" "Main" ("{\"id\":" ++ mkIdentOP "binding" "p1-0" ":Main" "main" "v" Nothing (Just "C") ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-with-ord", mkDoc "p1-0" "Main" ("{\"id\":" ++ mkIdentOP "binding" "p1-0" ":Main" "main" "v" (Just 0) Nothing ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("rootmain-wrong-ns", mkDoc "p1-0" "Main" ("{\"id\":" ++ mkIdent "binding" "p1-0" ":Main" "main" "d" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("unknown-kind", mkDoc "u" "M" ("{\"id\":" ++ sIdent ++ ",\"kind\":\"thunk\",\"refs\":[]}") "" "" "")
  , ("unknown-entity", mkDoc "u" "M" ("{\"id\":" ++ mkIdent "type" "u" "M" "s" "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" "")
  , ("static-arg-mixed", mkDoc "u" "M" "" "" ("{\"args\":[{\"kind\":\"binding\",\"word\":\"1\"}],\"con\":" ++ kIdent ++ ",\"id\":" ++ sIdent ++ "}") "")
  , ("null-addr-false", mkDoc "u" "M" "" "" ("{\"args\":[{\"null_addr\":false}],\"con\":" ++ kIdent ++ ",\"id\":" ++ sIdent ++ "}") "")
  , ("import-missing-arity", importMissingArity)
  , ("addr-bad-hex", mkDoc "u" "M" ("{\"bytes\":\"0g\",\"id\":" ++ sIdent ++ ",\"kind\":\"addr\",\"refs\":[]}") "" "" "")
  , ("addr-odd-hex", mkDoc "u" "M" ("{\"bytes\":\"abc\",\"id\":" ++ sIdent ++ ",\"kind\":\"addr\",\"refs\":[]}") "" "" "")
  , ("statics-missing-kind", mkDoc "u" "M" "" "" "" ("{\"id\":" ++ sIdent ++ "}"))
  , ("top-array", "[1,2]")
  ]
  where
    sIdent = mkIdent "binding" "u" "M" "s" "v"
    kIdent = mkIdent "constructor" "u" "M" "K" "d"
    badParentIdent =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"s\",\"ns\":\"v\",\"parent\":1,\"unit\":\"u\"}"
    badOrdIdent =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"s\",\"ns\":\"v\",\"ord\":\"0\",\"unit\":\"u\"}"
    parentUnknownIdent =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"s\",\"ns\":\"v\",\"parent\":\"C\",\"unit\":\"u\",\"zzz\":1}"

deep :: Int -> String
deep n = replicate n '[' ++ "0" ++ replicate n ']'

canonAccepts :: [(String, String)]
canonAccepts =
  [ ("empty-object", "{}")
  , ("empty-array", "[]")
  , ("empty-string", "\"\"")
  , ("plain-long-string", "\"" ++ replicate 300 'a' ++ "\"")
  , ("zero", "0")
  , ("max-int", "2147483647")
  , ("string", "\"a\"")
  , ("control-escape", "\"\\u001f\"")
  , ("true", "true")
  , ("false", "false")
  , ("small-object", "{\"a\":1}")
  , ("depth-128", deep 128)
  , ("schema-near-miss-keys", "{\"arg\":0,\"binding\":0,\"constr\":0,\"ids\":0,\"nam\":0,\"stati\":0,\"zzz\":0}")
  , ("schema-prefix-keys", "{\"con\":0,\"constructors\":0,\"id\":0,\"ids\":0,\"static\":0,\"static_defs\":0,\"statics\":0}")
  , ("mixed-unknown-schema-order", "{\"aaa\":0,\"id\":0,\"name\":0,\"zzzz\":0}")
  , ("plain-string-space-and-del", "\" " ++ ['\x7f'] ++ "\"")
  , ("plain-string-punct", "\"a,b:c{}[]\"")
  , ("number-array-boundaries", "[0,10,2147483647]")
  , ("number-single-zero-exponent-free", "[0]")
  , ("empty-key", "{\"\":0}")
  , ("non-ascii-string", "\"caf" ++ ['\xe9'] ++ "\"")
  , ("non-ascii-key", "{\"" ++ ['\xe9'] ++ "\":0}")
  ]

-- | Every fixed manifest schema key in canonical (sorted) order, plus
-- near-miss unknown keys: rendering must reproduce the input exactly,
-- pinning each recognized spelling and the generic fallback alike.
schemaKeyRoundtrips :: [(String, String)]
schemaKeyRoundtrips =
  [ ("schema-all-keys", "{\"arg_reps\":0,\"args\":0,\"arity\":0,\"bindings\":0,\"bytes\":0,\"class\":0,\"con\":0,\"constructors\":0,\"dead_end\":0,\"entity\":0,\"field_reps\":0,\"format\":0,\"forwarded\":0,\"id\":0,\"imports\":0,\"kind\":0,\"label\":0,\"module\":0,\"name\":0,\"ns\":0,\"null_addr\":0,\"ord\":0,\"parent\":0,\"refs\":0,\"refusal\":0,\"result_reps\":0,\"rts_abi\":0,\"static\":0,\"static_defs\":0,\"statics\":0,\"tag\":0,\"unit\":0,\"version\":0,\"word\":0}")
  , ("schema-near-miss-keys-rt", "{\"arg\":0,\"binding\":0,\"constr\":0,\"ids\":0,\"nam\":0,\"stati\":0,\"zzz\":0}")
  , ("schema-prefix-keys-rt", "{\"con\":0,\"constructors\":0,\"id\":0,\"ids\":0,\"static\":0,\"static_defs\":0,\"statics\":0}")
  , ("mixed-unknown-schema-order-rt", "{\"aaa\":0,\"id\":0,\"name\":0,\"zzzz\":0}")
  , ("schema-escaped-unknown-key", "{\"a\\u001fb\":0,\"id\":0}")
  , ("number-boundaries-rt", "[0,10,2147483647]")
  , ("plain-string-punct-rt", "\"a,b:c{}[]\"")
  , ("plain-string-space-del-rt", "\" " ++ ['\x7f'] ++ "\"")
  , ("empty-key-rt", "{\"\":0,\"id\":0}")
  , ("non-ascii-string-rt", "\"caf" ++ ['\xe9'] ++ "\"")
  ]

canonRefuses :: [(String, String)]
canonRefuses =
  [ ("empty-input", "")
  , ("space", " ")
  , ("lbrace", "{")
  , ("lone-bracket", "[")
  , ("trailing-comma", "{\"a\":1,}")
  , ("unsorted-keys", "{\"b\":1,\"a\":1}")
  , ("duplicate-key", "{\"a\":1,\"a\":2}")
  , ("leading-zero", "01")
  , ("negative", "-1")
  , ("fraction", "1.5")
  , ("exponent", "1e3")
  , ("too-big", "2147483648")
  , ("huge", "99999999999")
  , ("null", "null")
  , ("bad-escape", "\"\\n\"")
  , ("unterminated-string", "\"abc")
  , ("raw-newline", "\"a\nb\"")
  , ("trailing-space", "{\"a\":1} ")
  , ("byte-order-mark", "\xFEFF{}")
  , ("unclosed-array", "[1,2")
  , ("bare-word", "tru")
  , ("missing-colon", "{\"a\"}")
  , ("zero-leading-value", "{\"a\":01}")
  , ("uppercase-escape", "\"\\u00AB\"")
  , ("non-control-escape", "\"\\u0041\"")
  , ("stray-brace", "}")
  , ("missing-comma", "{\"a\":1\"b\":2}")
  , ("depth-129", deep 129)
  , ("raw-control-after-plain", "\"abc" ++ ['\x01'] ++ "\"")
  , ("bad-escape-after-plain", "\"abc\\n\"")
  , ("unterminated-after-plain", "\"abcdef")
  , ("unterminated-escape-after-plain", "\"abc\\")
  , ("truncated-unicode-after-plain", "\"abc\\u00")
  , ("eleven-digit-number", "21474836470")
  , ("leading-zero-with-fraction", "01.5")
  , ("range-with-exponent", "2147483648e3")
  , ("raw-control-at-string-start", "\"" ++ ['\x01'] ++ "abc\"")
  ]

-- | Exact diagnostics after a plain run and on schema-like keys
-- (error precedence preserved through the generic fallback).
canonExactRefuses :: [(String, String, String)]
canonExactRefuses =
  [ ("canon-duplicate-schema-key", "{\"id\":1,\"id\":2}", "V1.1: duplicate key \"id\"")
  , ("canon-unsorted-schema-after-unknown", "{\"zzz\":1,\"id\":2}", "V1.1: keys not sorted at \"id\"")
  , ("canon-unsorted-unknown-after-schema", "{\"id\":1,\"aaa\":2}", "V1.1: keys not sorted at \"aaa\"")
  , ("canon-bad-escape-in-schema-like-key", "{\"arg\\n\":1}", "V1.1: non-canonical escape \\n")
  , ("canon-noncontrol-unicode-in-schema-like-key", "{\"arg\\u0041\":1}", "V1.1: escaped a character that is not a control character")
  , ("canon-unterminated-schema-like-key", "{\"arg_reps", "V1.1: unterminated string")
  , ("canon-raw-control-in-schema-like-key", "{\"ar" ++ ['\x01'] ++ "g\":1}", "V1.1: raw control character in string")
  , ("canon-raw-control-after-plain", "\"abc" ++ ['\x01'] ++ "def\"", "V1.1: raw control character in string")
  , ("canon-bad-escape-after-plain", "\"abc\\n\"", "V1.1: non-canonical escape \\n")
  , ("canon-noncontrol-unicode-after-plain", "\"abc\\u0041\"", "V1.1: escaped a character that is not a control character")
  , ("canon-uppercase-unicode-after-plain", "\"abc\\u00AB\"", "V1.1: only \\u00xx escapes of control characters are canonical")
  , ("canon-truncated-unicode-after-plain", "\"abc\\u00\"", "V1.1: only \\u00xx escapes of control characters are canonical")
  , ("canon-unterminated-escape-after-plain", "\"abc\\", "V1.1: unterminated escape")
  , ("canon-unterminated-after-plain", "\"abcdef", "V1.1: unterminated string")
  , ("canon-leading-zero-before-fraction", "01.5", "V1.1: leading zero")
  , ("canon-fraction-before-range", "2147483648.5", "V1.1: fraction or exponent")
  , ("canon-fraction-before-length", "99999999999e3", "V1.1: fraction or exponent")
  , ("canon-ten-digit-range", "9999999999", "V1.1: number out of range")
  , ("canon-eleven-digit-range", "10000000000", "V1.1: number out of range")
  , ("canon-raw-control-at-string-start", "\"" ++ ['\x01'] ++ "abc\"", "V1.1: raw control character in string")
  , ("canon-plain-then-bracket-unterminated", "\"abc]", "V1.1: unterminated string")
  , ("canon-trailing-after-object", "{\"a\":1}x", "V1.1: trailing input at offset 7")
  , ("canon-trailing-after-number", "12x", "V1.1: trailing input at offset 2")
  , ("canon-missing-close-after-empty-key", "{\"\":0", "V1.1: expected ',' or '}'")
  , ("canon-escaped-key-unsorted", "{\"b\":1,\"a\\u001f\":2}", "V1.1: keys not sorted at \"a\x1f\"")
  ]

-- ------------------------------------------ decodeManifestChecked vectors

-- | Adversarial same-name binding (fixed module @M@, static kind).
advBinding :: String -> String -> String -> Maybe Int -> Maybe String -> String
advBinding name unit ns ordVal parentVal =
  "{\"id\":" ++ mkIdentOP "binding" unit "M" name ns ordVal parentVal
    ++ ",\"kind\":\"static\",\"refs\":[]}"

advDoc :: String -> String -> String
advDoc b1 b2 = mkDoc "u" "M" (b1 ++ "," ++ b2) "" "" ""

-- | Same name, differing in exactly one identity field: never a dup.
advDocs :: [(String, String)]
advDocs =
  [ ("checked-adv-parent", advDoc (advBinding "s" "u" "v" Nothing (Just "C")) (advBinding "s" "u" "v" Nothing (Just "D")))
  , ("checked-adv-ordinal", advDoc (advBinding "s" "u" "v" (Just 0) Nothing) (advBinding "s" "u" "v" (Just 1) Nothing))
  , ("checked-adv-namespace", advDoc (advBinding "s" "u" "v" Nothing Nothing) (advBinding "s" "u" "d" Nothing Nothing))
  , ("checked-adv-unit", advDoc (advBinding "s" "u" "v" Nothing Nothing) (advBinding "s" "u2" "v" Nothing Nothing))
  , ("checked-adv-name-spelling", advDoc (advBinding "s" "u" "v" Nothing Nothing) (advBinding "S" "u" "v" Nothing Nothing))
  ]

notDupShaped :: Manifest -> Bool
notDupShaped m =
  length (manifestBindings m) == 2
    && not (hasDuplicateBindings (manifestBindings m))

-- | Canonical-flag triad for the structural (no-rebuild) checked
-- decoder: @checkChecked@ independently requires the flag to equal
-- @encodeManifest m == input@, so these vectors pin the flag to the
-- canonical encoder on every normalisation path. Regression: an
-- identical duplicate constructor row is the one lossy decode step
-- (flag @False@ even beside a @dead_end@ promotion); positives: the
-- @dead_end@\/@forwarded@ promotions and absent\/empty @bytes@
-- re-encode verbatim (flag @True@); negatives below pin the exact
-- refusal when a marker or extra field is out of place.
canonFlagIdent :: String
canonFlagIdent = mkIdent "binding" "u" "M" "s" "v"

deadEndCafBytes :: String
deadEndCafBytes =
  mkDoc "u" "M"
    ("{\"dead_end\":true,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"caf\",\"label\":3,\"refs\":[]}")
    "" "" ""

forwardedBytes :: String
forwardedBytes =
  mkDoc "u" "M"
    ("{\"arg_reps\":[\"lifted\"],\"arity\":2,\"forwarded\":true,\"id\":" ++ canonFlagIdent
      ++ ",\"kind\":\"function\",\"label\":5,\"refs\":[]}")
    "" "" ""

addrNoBytes :: String
addrNoBytes =
  mkDoc "u" "M"
    ("{\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"addr\",\"refs\":[]}") "" "" ""

addrEmptyBytes :: String
addrEmptyBytes =
  mkDoc "u" "M"
    ("{\"bytes\":\"\",\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"addr\",\"refs\":[]}") "" "" ""

plainCafBytes :: String
plainCafBytes =
  mkDoc "u" "M"
    ("{\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"caf\",\"refs\":[]}") "" "" ""

deadEndDupCtorBytes :: String
deadEndDupCtorBytes =
  mkDoc "u" "M"
    ("{\"dead_end\":true,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"caf\",\"label\":3,\"refs\":[]}")
    (ctor ++ "," ++ ctor) "" ""

singleKindShaped :: BindingKind -> Manifest -> Bool
singleKindShaped expected m =
  case manifestBindings m of
    [b] -> bindingKind b == expected
    _ -> False

addrBytesShaped :: Maybe String -> Manifest -> Bool
addrBytesShaped expected m =
  case manifestBindings m of
    [b] -> bindingKind b == KindAddr && bindingBytes b == expected
    _ -> False

deadEndDupCtorShaped :: Manifest -> Bool
deadEndDupCtorShaped m =
  singleKindShaped KindBottomCaf m && length (manifestConstructors m) == 1

canonFlagRefuses :: [(String, String, String)]
canonFlagRefuses =
  [ ("checked-dead-end-on-function"
    , mkDoc "u" "M" ("{\"dead_end\":true,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"function\",\"refs\":[]}") "" "" ""
    , "binding: unknown key \"dead_end\"")
  , ("checked-dead-end-false"
    , mkDoc "u" "M" ("{\"dead_end\":false,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"caf\",\"label\":3,\"refs\":[]}") "" "" ""
    , "binding: \"dead_end\" must be true when present")
  , ("checked-dead-end-no-label"
    , mkDoc "u" "M" ("{\"dead_end\":true,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"caf\",\"refs\":[]}") "" "" ""
    , "binding: \"dead_end\" requires \"label\"")
  , ("checked-forwarded-with-result"
    , mkDoc "u" "M" ("{\"arg_reps\":[\"lifted\"],\"arity\":1,\"forwarded\":true,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"function\",\"label\":5,\"refs\":[],\"result_reps\":[\"lifted\"]}") "" "" ""
    , "binding: forwarded forbids result_reps")
  , ("checked-forwarded-false"
    , mkDoc "u" "M" ("{\"forwarded\":false,\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"function\",\"refs\":[]}") "" "" ""
    , "binding: \"forwarded\" must be true when present")
  , ("checked-bytes-on-function"
    , mkDoc "u" "M" ("{\"bytes\":\"00\",\"id\":" ++ canonFlagIdent ++ ",\"kind\":\"function\",\"refs\":[]}") "" "" ""
    , "binding: unknown key \"bytes\"")
  , ("checked-ctor-conflict-reps"
    , mkDoc "u" "M" "" (ctor ++ "," ++ ctorReps2) "" ""
    , "constructor " ++ mkIdent "constructor" "u" "M" "K" "d" ++ " is described two different ways")
  ]
  where
    ctorReps2 =
      "{\"field_reps\":[\"word\"],\"id\":"
        ++ mkIdent "constructor" "u" "M" "K" "d" ++ ",\"tag\":1}"

-- | Name spliced with a raw JSON escape (malformed vectors keep the
-- exact bytes @mkIdent@ inserts between the quotes).
escapeNameDoc :: String -> String
escapeNameDoc rawName =
  mkDoc "u" "M" ("{\"id\":" ++ mkIdent "binding" "u" "M" rawName "v" ++ ",\"kind\":\"static\",\"refs\":[]}") "" "" ""

badEscapeDocs :: [(String, String)]
badEscapeDocs =
  map (\(label, raw) -> (label, escapeNameDoc raw))
    [ ("checked-bad-escape-short", "s\\n")
    , ("checked-bad-escape-noncontrol", "s\\u0041")
    , ("checked-bad-escape-uppercase", "s\\u00AB")
    , ("checked-bad-escape-supplementary", "s\\ud83d\\ude00")
    , ("checked-bad-escape-truncated", "s\\u00")
    , ("checked-bad-escape-unknown", "s\\t")
    ]

-- | Canonical escapes plus a raw supplementary character in a name:
-- @\"@, @\\@ and @\\u001f@ escape, emoji stays raw.
escapeNameBytes :: String
escapeNameBytes =
  mkDoc "u" "M" "{\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"s\\\"\\\\\\u001f\x1F600\",\"ns\":\"v\",\"unit\":\"u\"},\"kind\":\"static\",\"refs\":[]}" "" "" ""

escapeNameShaped :: Manifest -> Bool
escapeNameShaped m =
  case manifestBindings m of
    [b] -> identName (bindingId b) == "s\"\\\x1f\x1F600"
    _ -> False

-- | Long plain runs exercise the generic string parser; the mixed
-- form then falls through to escape handling and must reproduce the
-- identical decoded name and byte-exact re-encoding.
longPlainName :: String
longPlainName = replicate 300 'a'

longPlainBytes :: String
longPlainBytes = escapeNameDoc longPlainName

longPlainShaped :: Manifest -> Bool
longPlainShaped m =
  case manifestBindings m of
    [b] -> identName (bindingId b) == longPlainName
    _ -> False

longMixedName :: String
longMixedName =
  replicate 120 'x' ++ "\"\\" ++ ['\x1f'] ++ replicate 40 'y' ++ ['\x1F600']

longMixedBytes :: String
longMixedBytes =
  escapeNameDoc (replicate 120 'x' ++ "\\\"" ++ "\\\\" ++ "\\u001f" ++ replicate 40 'y' ++ ['\x1F600'])

longMixedShaped :: Manifest -> Bool
longMixedShaped m =
  case manifestBindings m of
    [b] -> identName (bindingId b) == longMixedName
    _ -> False

-- | Manifest-level exact diagnostics for malformed strings after a
-- plain run: both decoders refuse with the parse diagnostic verbatim.
plainRunExactRefuses :: [(String, String, String)]
plainRunExactRefuses =
  [ ("checked-raw-control-after-plain"
    , escapeNameDoc ("abc" ++ ['\x01'] ++ "def")
    , "V1.1: raw control character in string")
  , ("checked-bad-escape-after-long-plain"
    , escapeNameDoc (replicate 80 'a' ++ "\\n")
    , "V1.1: non-canonical escape \\n")
  , ("checked-truncated-unicode-after-plain"
    , escapeNameDoc ("abc\\u00")
    , "V1.1: only \\u00xx escapes of control characters are canonical")
  ]

testBinding :: Identity -> Binding
testBinding ident = Binding ident [] KindStatic Nothing Nothing Nothing Nothing Nothing Nothing

baseTestIdent :: Identity
baseTestIdent = Identity "binding" "u" "M" "s" "v" Nothing Nothing

baseTestBinding :: Binding
baseTestBinding = testBinding baseTestIdent

withTestIdent :: (Identity -> Identity) -> Binding
withTestIdent f = testBinding (f baseTestIdent)

-- | Cold diagnostics name the first repeated key in original order
-- (legacy scan), not the first duplicate in sorted order.
coldDupDocs :: [(String, String, String)]
coldDupDocs =
  [ ("checked-cold-dup-xyx", doc (xB ++ "," ++ yB ++ "," ++ xB), expected "x1")
  , ("checked-cold-dup-yxy", doc (yB ++ "," ++ xB ++ "," ++ yB), expected "y1")
  ]
  where
    xB = advBinding "x1" "u" "v" Nothing Nothing
    yB = advBinding "y1" "u" "v" Nothing Nothing
    doc bs = mkDoc "u" "M" bs "" "" ""
    expected name = "duplicate binding " ++ mkIdent "binding" "u" "M" name "v"

dupBindingChecks :: [IO Int]
dupBindingChecks =
  [ checkDupBindings "dup-empty" [] False
  , checkDupBindings "dup-single" [baseTestBinding] False
  , checkDupBindings "dup-exact-pair" [baseTestBinding, baseTestBinding] True
  , checkDupBindings "dup-nonadjacent" [baseTestBinding, otherBinding, baseTestBinding] True
  , checkDupBindings "dup-distinct-name" [baseTestBinding, withTestIdent (\i -> i { identName = "t" })] False
  , checkDupBindings "dup-name-spelling" [baseTestBinding, withTestIdent (\i -> i { identName = "S" })] False
  , checkDupBindings "dup-diff-parent" [baseTestBinding, withTestIdent (\i -> i { identParent = Just "C" })] False
  , checkDupBindings "dup-diff-ordinal" [baseTestBinding, withTestIdent (\i -> i { identOrd = Just 0 })] False
  , checkDupBindings "dup-diff-namespace" [baseTestBinding, withTestIdent (\i -> i { identNs = "d" })] False
  , checkDupBindings "dup-diff-unit" [baseTestBinding, withTestIdent (\i -> i { identUnit = "u2" })] False
  , checkDupBindings "dup-diff-module" [baseTestBinding, withTestIdent (\i -> i { identModule = "Other" })] False
  , checkDupBindings "dup-diff-entity" [baseTestBinding, withTestIdent (\i -> i { identEntity = "constructor" })] False
  ]
  where
    otherBinding = withTestIdent (\i -> i { identName = "other" })

runChecked :: IO Int
runChecked = do
  results <- sequence (checkedAccepts ++ checkedRefuses ++ dupBindingChecks)
  return (sum results)
  where
    checkedAccepts =
      [ checkChecked "checked-fixture" fixtureBytes True fixtureShaped
      , checkChecked "checked-minimal" (mkDoc "u" "M" "" "" "" "") True emptyShaped
      , checkChecked "checked-all-kinds" kindsBytes True kindsShaped
      , checkChecked "checked-ident-parent" parentBytes True parentShaped
      , checkChecked "checked-ident-ord" ordBytes True ordShaped
      , checkChecked "checked-ident-plain" (mkDoc "u" "M" staticBinding "" "" "") True plainShaped
      , checkChecked "checked-escape-supplementary-name" escapeNameBytes True escapeNameShaped
      , checkChecked "checked-long-plain-name" longPlainBytes True longPlainShaped
      , checkChecked "checked-long-mixed-escape-name" longMixedBytes True longMixedShaped
      , checkChecked "checked-ctor-dup-merge" ctorDupBytes False (\m -> length (manifestConstructors m) == 1)
      , checkChecked "checked-dead-end-caf" deadEndCafBytes True (singleKindShaped KindBottomCaf)
      , checkChecked "checked-forwarded-function" forwardedBytes True (singleKindShaped KindForwardFunction)
      , checkChecked "checked-addr-no-bytes" addrNoBytes True (addrBytesShaped Nothing)
      , checkChecked "checked-addr-empty-bytes" addrEmptyBytes True (addrBytesShaped (Just ""))
      , checkChecked "checked-plain-caf" plainCafBytes True (singleKindShaped KindCaf)
      , checkChecked "checked-dead-end-dup-ctor" deadEndDupCtorBytes False deadEndDupCtorShaped
      ]
        ++ map (\(label, doc) -> checkChecked label doc True notDupShaped) advDocs
    checkedRefuses =
      map (\(label, doc) -> checkCheckedSameError ("checked-same-error-" ++ label) doc) (negDocs ++ canonRefuses)
        ++ map (\(label, doc) -> checkCheckedSameError label doc) badEscapeDocs
        ++ [ checkCheckedExactError "checked-duplicate-binding"
               (mkDoc "u" "M" (staticBinding ++ "," ++ staticBinding) "" "" "")
               "duplicate binding {\"entity\":\"binding\",\"module\":\"M\",\"name\":\"s\",\"ns\":\"v\",\"unit\":\"u\"}"
           ]
        ++ map (\(label, doc, err) -> checkCheckedExactError label doc err) coldDupDocs
        ++ map (\(label, doc, err) -> checkCheckedExactError label doc err) plainRunExactRefuses
        ++ map (\(label, doc, err) -> checkCheckedExactError label doc err) canonFlagRefuses

-- ------------------------------------------------------------ driver

fixtureShaped :: Manifest -> Bool
fixtureShaped m =
  manifestModule m == "Main"
    && manifestUnit m == "main"
    && length (manifestBindings m) == 4
    && length (manifestImports m) == 1
    && length (manifestStatics m) == 1
    && length (manifestConstructors m) == 1
    && length (manifestStaticDefs m) == 2

emptyShaped :: Manifest -> Bool
emptyShaped m =
  null (manifestBindings m)
    && null (manifestImports m)
    && null (manifestStatics m)
    && null (manifestConstructors m)
    && null (manifestStaticDefs m)

kindsShaped :: Manifest -> Bool
kindsShaped m =
  manifestModule m == "Kinds"
    && length (manifestBindings m) == 4
    && length (manifestImports m) == 2
    && length (manifestStatics m) == 1
    && length (manifestConstructors m) == 1
    && length (manifestStaticDefs m) == 1

parentShaped :: Manifest -> Bool
parentShaped m =
  case manifestBindings m of
    [b] ->
      identParent (bindingId b) == Just "Const"
        && identOrd (bindingId b) == Nothing
        && map identParent (bindingRefs b) == [Just "Const"]
    _ -> False

ordShaped :: Manifest -> Bool
ordShaped m =
  case manifestBindings m of
    [b] ->
      identOrd (bindingId b) == Just 0
        && identParent (bindingId b) == Nothing
    _ -> False

plainShaped :: Manifest -> Bool
plainShaped m =
  case manifestBindings m of
    [b] ->
      identOrd (bindingId b) == Nothing
        && identParent (bindingId b) == Nothing
    _ -> False

runEmbedded :: IO Int
runEmbedded = do
  checked <- runChecked
  results <- sequence (accepts ++ negChecks ++ canon ++ bytesParity)
  return (sum results + checked)
  where
    accepts =
      [ checkRoundtrip "fixture" fixtureBytes fixtureShaped
      , checkRoundtrip "minimal" (mkDoc "u" "M" "" "" "" "") emptyShaped
      , checkRoundtrip "rootmain-exception" rootMainBytes (\m -> length (manifestBindings m) == 1)
      , checkRoundtrip "rootmain-qualified-unit" rootMainQualifiedBytes (\m -> length (manifestBindings m) == 1 && map (identUnit . bindingId) (manifestBindings m) == ["p1-0"] && map (identModule . bindingId) (manifestBindings m) == [":Main"])
      , checkAcceptShape "ctor-identical-dup-merges" ctorDupBytes (\m -> length (manifestConstructors m) == 1)
      , checkRoundtrip "all-kinds-and-arg-shapes" kindsBytes kindsShaped
      , checkRoundtrip "ident-parent-preserved" parentBytes parentShaped
      , checkRoundtrip "ident-ord-preserved" ordBytes ordShaped
      , checkRoundtrip "ident-plain-absent" (mkDoc "u" "M" staticBinding "" "" "") plainShaped
      ]
    negChecks = map (uncurry checkRefuseDoc) negDocs
    canon =
      map (uncurry checkCanonAccept) canonAccepts
        ++ map (uncurry checkCanonRefuse) canonRefuses
        ++ map (\(label, doc, err) -> checkCanonExactError label doc err) canonExactRefuses
        ++ map (uncurry checkCanonRoundtrip) schemaKeyRoundtrips
    -- Differential parity over every embedded vector: accepts,
    -- model refuses, canonical accepts/refuses and exact diagnostics
    -- must agree between the String and ASCII ByteString clients of
    -- the one grammar.
    bytesParity =
      map (\(label, doc) -> checkBytesParity ("bytes-parity-" ++ label) doc)
        (canonAccepts ++ canonRefuses ++ schemaKeyRoundtrips ++ negDocs
          ++ map (\(label, doc, _) -> (label, doc)) canonExactRefuses
          ++ [ ("fixture", fixtureBytes)
             , ("kinds", kindsBytes)
             , ("root-main", rootMainBytes)
             , ("root-main-qualified", rootMainQualifiedBytes)
             , ("ctor-dup", ctorDupBytes)
             , ("ctor-conflict", ctorConflictBytes)
             , ("parent", parentBytes)
             , ("ord", ordBytes)
             , ("import-missing-arity", importMissingArity)
             , ("missing-bindings", missingBindings)
             ])
        ++ [ checkBytesExactRefuse "bytes-bom"
               (BS.pack [0xEF, 0xBB, 0xBF, 123, 125])
               "V1.1: byte-order mark"
           , checkBytesExactRefuse "bytes-non-ascii"
               (BS.pack [34, 0xC3, 0xA9, 34])
               "V1.1: non-ASCII byte in canonical ASCII input"
           , checkBytesExactRefuse "bytes-trailing"
               (BS.pack [123, 125, 120])
               "V1.1: trailing input at offset 2"
           ]

-- | File leg: decode must succeed and re-encoding must reproduce the
-- file bytes exactly (any accepted file is canonical by construction).
runFile :: FilePath -> IO Int
runFile path = do
  content <- readFile path
  raw <- BS.readFile path
  case decodeManifest content of
    Left err -> refuse ("file " ++ path ++ " refused: " ++ err)
    Right manifest
      | encodeManifest manifest /= content ->
          refuse ("file " ++ path ++ " re-encode differs")
      | decodeManifestChecked content /= Right (manifest, True) ->
          refuse ("file " ++ path ++ " canonical encoding check disagrees")
      | BS.all (< 128) raw
          && decodeManifestCheckedBytes raw /= Right (manifest, True) ->
          refuse ("file " ++ path ++ " bytes canonical encoding check disagrees")
      | otherwise ->
          pass ("file " ++ path ++ " accepted with byte-exact roundtrip")

main :: IO ()
main = do
  args <- getArgs
  embedded <- runEmbedded
  fileResults <- mapM runFile args
  let failures = embedded + sum fileResults
  if failures /= 0
    then do
      hPutStrLn stderr (show failures ++ " link-metadata check(s) failed")
      exitFailure
    else putStrLn "LinkMetadataCheck: all checks passed"
