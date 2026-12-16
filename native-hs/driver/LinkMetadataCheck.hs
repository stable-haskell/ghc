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
-- @ghc --make -Wall -inative-hs/driver
-- native-hs/driver/LinkMetadataCheck.hs -o /tmp/lmcheck@
-- then @\/tmp\/lmcheck
-- native-hs/driver/fixtures-link-metadata/Main.link.json@.
module Main (main) where

import LinkMetadata
  ( Binding (..)
  , Identity (..)
  , Manifest (..)
  , decodeManifest
  , encodeManifest
  , parseCanonical
  )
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
  , ("zero", "0")
  , ("max-int", "2147483647")
  , ("string", "\"a\"")
  , ("control-escape", "\"\\u001f\"")
  , ("true", "true")
  , ("false", "false")
  , ("small-object", "{\"a\":1}")
  , ("depth-128", deep 128)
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
  ]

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
  results <- sequence (accepts ++ negChecks ++ canon)
  return (sum results)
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

-- | File leg: decode must succeed and re-encoding must reproduce the
-- file bytes exactly (any accepted file is canonical by construction).
runFile :: FilePath -> IO Int
runFile path = do
  content <- readFile path
  case decodeManifest content of
    Left err -> refuse ("file " ++ path ++ " refused: " ++ err)
    Right manifest
      | encodeManifest manifest /= content ->
          refuse ("file " ++ path ++ " re-encode differs")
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
