-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'Validate' slice (base only).
--
-- Usage: @ValidateCheck@ runs the embedded vectors; exit non-zero on
-- any unexpected verdict. @ValidateCheck --dump DIR@ writes one
-- @.json@ file per vector for the read-only oracle-agreement leg
-- (the committed Python oracle is only ever executed, never modified).
-- @ValidateCheck FILE...@ prints one verdict class per real document.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
-- The JSON layer is the committed 'Jstg.Json' module (imported
-- read-only); this slice owns no parser fork.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..), validateDoc, validateJson)
import Jstg.Json (parseJson)

-- | Minimal envelope; @BODY@ splices the per-vector bindings array.
-- 'envelopeRequires' splices the @requires@ feature list too (the
-- oracle's V2.5 feature gate needs @vec@ listed for vector reps).
envelope :: String -> String
envelope bindings = envelopeRequires bindings "[]"

envelopeRequires :: String -> String -> String
envelopeRequires bindings requires =
  "{\"bindings\":" ++ bindings
    ++ ",\"constructors\":[],\"externals\":[],\"format\":\"jstg\""
    ++ ",\"interface\":{\"hash\":\"0123456789abcdef0123456789abcdef\",\"imports\":[]}"
    ++ ",\"module\":{\"name\":\"M\",\"unit\":\"main\"},\"opt\":\"O1\",\"opt_flags\":[]"
    ++ ",\"producer\":{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}"
    ++ ",\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
    ++ "\"profile_id\":\"p\",\"source_profile\":\"s\",\"word_bits\":64}"
    ++ ",\"requires\":" ++ requires ++ ",\"tycons\":[],\"version\":\"2.2-draft\"}"

scalarBind :: String -> String -> String
scalarBind = scalarBindMod "M"

-- | Same binder identity as 'scalarBind' with reordered id keys (unit
-- first, entity last). Key order must not affect identity: paired with
-- the canonical order this twin is still the SAME full identity, so
-- the pair stays refused. Without key-order normalization this
-- boundary would wrongly pass.
scalarBindReordered :: String -> String -> String
scalarBindReordered name reps =
  "{\"binder\":{\"exported\":true,"
    ++ "\"id\":{\"unit\":\"main\",\"ns\":\"v\",\"name\":\""
    ++ name ++ "\",\"module\":\"M\",\"entity\":\"binding\"},\"reps\":" ++ reps ++ "},"
    ++ "\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"number\","
    ++ "\"type\":\"int\",\"value\":\"1\"}},\"ccs\":\"dont-care\",\"free\":[],"
    ++ "\"kind\":\"closure\",\"update\":\"reentrant\"}}"

-- | Closure bind entry with an explicit binder module. The runMainIO
-- wrapper shape -- the same @name@ under distinct modules (e.g.
-- @Main@ vs @:Main@) -- is two identities, not a duplicate.
scalarBindMod :: String -> String -> String -> String
scalarBindMod modName name reps =
  "{\"binder\":{\"exported\":true,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"" ++ modName ++ "\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":" ++ reps ++ "},"
    ++ "\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"number\","
    ++ "\"type\":\"int\",\"value\":\"1\"}},\"ccs\":\"dont-care\",\"free\":[],"
    ++ "\"kind\":\"closure\",\"update\":\"reentrant\"}}"

stringItem :: String
stringItem =
  "{\"binder\":{\"exported\":false,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"str1\","
    ++ "\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"bytes\":\"\","
    ++ "\"kind\":\"string\"}"

-- | Bind-item keys in canonical (sorted) order: binds, kind, rec.
bindItem :: String -> String -> String
bindItem rec binds =
  "{\"binds\":[" ++ binds ++ "],\"kind\":\"bind\",\"rec\":" ++ rec ++ "}"

acceptScalar :: String
acceptScalar =
  envelope
    ("[" ++ bindItem "false" (scalarBind "plusOne" "[\"lifted\"]")
      ++ "," ++ stringItem ++ "]")

-- | A @con@ rhs bind entry (keys in canonical sorted order).
conBind :: String -> String
conBind name =
  "{\"binder\":{\"exported\":true,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},"
    ++ "\"rhs\":{\"args\":[],\"ccs\":\"current\","
    ++ "\"con\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\","
    ++ "\"ns\":\"d\",\"unit\":\"main\"},\"kind\":\"con\"}}"

-- | Rewrite the single @scalarBind@ closure rhs inside a document.
withRhs :: String -> String -> String
withRhs rhs doc =
  replaceOnce "\"kind\":\"closure\",\"update\":\"reentrant\"}" rhs doc

-- | Closure bind entry with explicit update, ccs, args and optional
-- segments, emitted in canonical sorted key order: @deadEnd@ is @""@
-- or @,"dead_end":true@ (sorted between @ccs@ and @free@), @typeReps@
-- is @""@ or a @,"type_reps":[...]@ suffix (sorted after @kind@).
closureBind :: String -> String -> String -> String -> String -> String -> String
closureBind name update ccs args deadEnd typeReps =
  "{\"binder\":{\"exported\":true,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},"
    ++ "\"rhs\":{\"args\":" ++ args ++ ",\"body\":{\"e\":\"lit\",\"lit\":{"
    ++ "\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}},\"ccs\":\""
    ++ ccs ++ "\"" ++ deadEnd ++ ",\"free\":[],\"kind\":\"closure\""
    ++ typeReps ++ ",\"update\":\"" ++ update ++ "\"}}"

-- | A valid closure @args@ element (local binder identity).
closureArg :: String
closureArg =
  "{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]}"

-- | (vector name, expected class, document). Expected class is one of
-- @"pass"@, @"fail"@, @"uncovered"@. The duplicate vectors pin the
-- traversal-first report order;
-- See Note [W163 duplicate-binder scale] in Validate.
vectors :: [(String, String, String)]
vectors =
  [ ("accept-empty", "pass", envelope "[]")
  , ("accept-scalar", "pass", acceptScalar)
  , ("missing-field", "fail", dropField acceptScalar)
  , ("wrong-type", "fail", envelope "{}")
  , ("bad-reps", "fail", envelope ("[" ++ bindItem "false" (scalarBind "plusOne" "[\"int128\"]") ++ "]"))
  , ("dup-name", "uncovered", envelope ("[" ++ bindItem "true" (scalarBind "plusOne" "[\"lifted\"]" ++ "," ++ scalarBind "plusOne" "[\"lifted\"]") ++ "]"))
  , ("dup-name-distinct-module", "pass", envelope ("[" ++ bindItem "true" (scalarBindMod "Main" "main" "[\"lifted\"]" ++ "," ++ scalarBindMod ":Main" "main" "[\"lifted\"]") ++ "]"))
  , ("dup-full-identity-reordered-keys", "uncovered", envelope ("[" ++ bindItem "true" (scalarBind "plusOne" "[\"lifted\"]" ++ "," ++ scalarBindReordered "plusOne" "[\"lifted\"]") ++ "]"))
  , ("uncovered-kind", "uncovered", envelope "[{\"kind\":\"data\"}]")
  , ("uncovered-rhs", "uncovered", envelope ("[" ++ bindItem "false" "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"t\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"kind\":\"thunk\"}}" ++ "]"))
  , ("accept-vec", "pass", envelopeRequires ("[" ++ bindItem "false" (scalarBind "vdot" "[\"vec:4:float\"]") ++ "]") "[\"vec\"]")
  , ("bad-vec-zero", "fail", envelope ("[" ++ bindItem "false" (scalarBind "v" "[\"vec:02:int8\"]") ++ "]"))
  , ("accept-etc", "pass", acceptEtc)
  , ("bad-iface-hash", "fail", replaceOnce "\"hash\":\"0123456789abcdef0123456789abcdef\"" "\"hash\":\"xyz\"" acceptScalar)
  , ("bad-producer", "fail", replaceOnce "\"producer\":{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}" "\"producer\":{\"frontend\":\"ghc\"}" acceptScalar)
  , ("bad-profile-bits", "fail", replaceOnce "\"word_bits\":64" "\"word_bits\":32" acceptScalar)
  , ("dup-opt-flags", "fail", replaceOnce "\"opt_flags\":[]" "\"opt_flags\":[\"O2\",\"O2\"]" acceptScalar)
  , ("bad-requires", "fail", replaceOnce "\"requires\":[]" "\"requires\":[\"nope\"]" acceptScalar)
  , ("dup-requires", "fail", replaceOnce "\"requires\":[]" "\"requires\":[\"vec\",\"vec\"]" acceptScalar)
  , ("bad-external", "fail", replaceOnce "\"externals\":[]" ("\"externals\":[" ++ extMissingArity ++ "]") acceptScalar)
  , ("bad-constructor", "fail", replaceOnce "\"constructors\":[]" ("\"constructors\":[" ++ conBoth ++ "]") acceptScalar)
  , ("accept-closure-full", "pass", acceptClosureFull)
  , ("accept-closure-edge", "pass", acceptClosureEdge)
  , ("bad-closure-update", "fail", withRhs "\"kind\":\"closure\",\"update\":\"nope\"}" acceptScalar)
  , ("bad-closure-ccs", "fail", replaceOnce "\"ccs\":\"dont-care\"" "\"ccs\":\"bogus\"" acceptScalar)
  , ("bad-closure-missing", "fail", replaceOnce ",\"free\":[]" "" acceptScalar)
  , ("bad-closure-extra", "fail", withRhs "\"kind\":\"closure\",\"update\":\"reentrant\",\"zzz\":1}" acceptScalar)
  , ("bad-closure-dead-end", "fail", replaceOnce "\"free\":[]" "\"dead_end\":false,\"free\":[]" acceptScalar)
  , ("bad-closure-type-reps", "fail", withRhs "\"kind\":\"closure\",\"type_reps\":[\"int128\"],\"update\":\"reentrant\"}" acceptScalar)
  , ("bad-closure-free-type", "fail", replaceOnce "\"free\":[]" "\"free\":{}" acceptScalar)
  , ("accept-con", "pass", acceptCon)
  , ("accept-con-ticks", "pass", acceptConTicks)
  , ("bad-con-missing", "fail", replaceOnce ",\"con\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"}" "" acceptCon)
  , ("bad-con-extra", "fail", replaceOnce "\"kind\":\"con\"}" "\"kind\":\"con\",\"zzz\":1}" acceptCon)
  , ("bad-con-ccs", "fail", replaceOnce "\"ccs\":\"current\"" "\"ccs\":\"bogus\"" acceptCon)
  , ("bad-con-ticks-empty", "fail", replaceOnce "\"kind\":\"con\"}" "\"kind\":\"con\",\"ticks\":[]}" acceptCon)
  , ("bad-con-ticks-member", "fail", replaceOnce "\"kind\":\"con\"}" "\"kind\":\"con\",\"ticks\":[\"prof\",\"nope\"]}" acceptCon)
  ]

-- | R-CLOSURE pass shape: non-default @update@\/@ccs@, the optional
-- @type_reps@ key, and the optional @dead_end@ key (which the oracle
-- admits only on a reentrant closure with arguments).
acceptClosureFull :: String
acceptClosureFull =
  envelope ("[" ++ bindItem "false" (closureBind "fUp" "updatable" "caf" "[]" "" ",\"type_reps\":[\"lifted\"]")
    ++ "," ++ bindItem "false" (closureBind "fDe" "reentrant" "caf" ("[" ++ closureArg ++ "]") ",\"dead_end\":true" "")
    ++ "]")

-- | R-CLOSURE boundary shape: the remaining @update@ enum members
-- (@jumped-to@, @single-entry@) and the remaining @ccs@ member
-- (@singleton@, which the oracle gates on the @profiling@ feature)
-- across two binds in one recursive item (a non-recursive group
-- holds exactly one bind).
acceptClosureEdge :: String
acceptClosureEdge =
  envelopeRequires ("[" ++ bindItem "true" (closureBind "e1" "jumped-to" "singleton" "[]" "" ""
    ++ "," ++ closureBind "e2" "single-entry" "dont-care" "[]" "" "") ++ "]") "[\"profiling\"]"

-- | R-CONRHS pass shape: a @con@ rhs bind whose constructor is
-- declared (tycon @T@\/constructor @C@ from the shared pass shape).
acceptCon :: String
acceptCon =
  replaceOnce (stringItem ++ "]") (stringItem ++ "," ++ bindItem "false" (conBind "k1") ++ "]") acceptEtc

-- | R-CONRHS @ticks@ shape: all four tick kinds on one bind plus the
-- @minItems: 1@ single-element boundary on a second bind (the oracle
-- gates @ticks@ on the @ticks@ feature).
acceptConTicks :: String
acceptConTicks =
  replaceOnce "\"kind\":\"con\"}" "\"kind\":\"con\",\"ticks\":[\"prof\"]}"
    (replaceOnce "\"kind\":\"con\"}" "\"kind\":\"con\",\"ticks\":[\"prof\",\"hpc\",\"breakpoint\",\"source\"]}"
      (replaceOnce "\"requires\":[]" "\"requires\":[\"ticks\"]"
        (replaceOnce (stringItem ++ "]") (stringItem ++ "," ++ bindItem "true" (conBind "k1" ++ "," ++ conBind "k2") ++ "]") acceptEtc)))

-- | R-TYC/R-CON pass shape: a tycon with one constructor ref plus the
-- matching constructor entry (keys in canonical sorted order).
acceptEtc :: String
acceptEtc =
  replaceOnce "\"tycons\":[]" ("\"tycons\":[" ++ tyconT ++ "]")
    (replaceOnce "\"constructors\":[]" ("\"constructors\":[" ++ conC ++ "]") acceptScalar)

tyconT :: String
tyconT =
  "{\"constructors\":[{\"id\":{\"entity\":\"constructor\",\"module\":\"M\","
    ++ "\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"},\"tag\":1}],"
    ++ "\"id\":{\"entity\":\"tycon\",\"module\":\"M\",\"name\":\"T\",\"ns\":\"t\","
    ++ "\"unit\":\"main\"}}"

conC :: String
conC =
  "{\"field_reps\":[],\"id\":{\"entity\":\"constructor\",\"module\":\"M\","
    ++ "\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"},\"rep_arity\":0,"
    ++ "\"tag\":1,\"tycon\":{\"entity\":\"tycon\",\"module\":\"M\",\"name\":\"T\","
    ++ "\"ns\":\"t\",\"unit\":\"main\"}}"

-- | R-EXT fail shape: external entry missing required @arity@.
extMissingArity :: String
extMissingArity =
  "{\"details\":\"primop\",\"id\":{\"entity\":\"binding\",\"module\":\"M\","
    ++ "\"name\":\"f\",\"ns\":\"v\",\"unit\":\"main\"},\"lf\":\"function\"}"

-- | R-CON fail shape: @oneOf@ violated (both @field_reps@ and @unboxed@).
conBoth :: String
conBoth =
  "{\"field_reps\":[],\"id\":{\"entity\":\"constructor\",\"module\":\"M\","
    ++ "\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"},\"rep_arity\":0,"
    ++ "\"tag\":1,\"tycon\":{\"entity\":\"tycon\",\"module\":\"M\",\"name\":\"T\","
    ++ "\"ns\":\"t\",\"unit\":\"main\"},\"unboxed\":\"tuple\"}"

-- | Remove the @"format":"jstg"@ pair (first occurrence) to simulate a
-- missing required field.
dropField :: String -> String
dropField = replaceOnce ",\"format\":\"jstg\"" ""

replaceOnce :: String -> String -> String -> String
replaceOnce _ _ [] = ""
replaceOnce needle repl hay@(c : cs)
  | take (length needle) hay == needle = repl ++ drop (length needle) hay
  | otherwise = c : replaceOnce needle repl cs

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

runChecks :: IO Bool
runChecks = do
  results <- mapM check vectors
  return (or results)
  where
    check (name, want, doc) =
      case validateJson doc of
        v | verdictClass v == want -> do
          putStrLn ("PASS " ++ name ++ " -> " ++ show v)
          return False
        v -> do
          hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ " got " ++ show v)
          return True

dumpVectors :: FilePath -> IO ()
dumpVectors dir = mapM_ dump vectors
  where
    dump (name, _, doc) = writeFile (dir ++ "/" ++ name ++ ".json") doc

printFileVerdict :: FilePath -> IO Bool
printFileVerdict path = do
  content <- readFile path
  let verdict = case parseJson content of
        Left err -> Fail ("json syntax: " ++ err)
        Right val -> validateDoc val
  putStrLn (verdictClass verdict ++ ": " ++ path)
  case verdict of
    Fail _ -> return True
    _ -> return False

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump", dir] -> dumpVectors dir
    [] -> do
      bad <- runChecks
      if bad then exitFailure else return ()
    ("--dump" : _) -> do
      hPutStrLn stderr "usage: ValidateCheck [--dump DIR] | [FILE...]"
      exitFailure
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else return ()
