-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'Composer' wiring (base only).
--
-- Usage: @ComposerCheck@ runs the embedded vectors; exit non-zero on
-- any unexpected verdict. @ComposerCheck --dump DIR@ writes one
-- @.json@ document per vector for the read-only oracle-agreement leg
-- (the committed Python oracle @jstg2\/validate.py@ against
-- @schemas\/jstg-v2.schema.json@ is only ever executed, never
-- modified). @ComposerCheck FILE...@ prints one verdict class per
-- real document, exiting non-zero on any 'Fail' ('Uncovered' is not a
-- pass and never an error here).
--
-- Positive vectors are full documents whose closure bodies, case
-- scrutinees, let bindings and constructor args are verbatim
-- fragments of real pinned exported documents
-- (@touch-O0@, @readword8-O0@, @datatag-small-O0@, @datatag-large-O0@,
-- @eqaddr-O1@, @noduplicate-O0@, as cited per vector); negative
-- vectors are wrong-shape mutants of those fragments (each refused by
-- exactly the slice the composer dispatches to); out-of-slice vectors
-- are the shapes the composition explicitly defers (each 'Uncovered',
-- never a pass). The untouched Python\/schema oracle is the
-- read-only reference every vector is derived from.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Composer (validateComposed)
import Jstg.Json (parseJson)
import Validate (Verdict (..))

-- | Minimal envelope; @BINDINGS@ splices the per-vector bindings array.
envelope :: String -> String
envelope bindings =
  "{\"bindings\":" ++ bindings
    ++ ",\"constructors\":[],\"externals\":[],\"format\":\"jstg\""
    ++ ",\"interface\":{\"hash\":\"0123456789abcdef0123456789abcdef\",\"imports\":[]}"
    ++ ",\"module\":{\"name\":\"M\",\"unit\":\"main\"},\"opt\":\"O1\",\"opt_flags\":[]"
    ++ ",\"producer\":{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}"
    ++ ",\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
    ++ "\"profile_id\":\"p\",\"source_profile\":\"s\",\"word_bits\":64}"
    ++ ",\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}"

-- | Top-level binder head for @NAME@ with @REPS@.
topBinder :: String -> String -> String
topBinder name reps =
  "{\"exported\":true,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":" ++ reps ++ "}"

-- | Bind-item keys in canonical (sorted) order: binds, kind, rec.
bindItem :: String -> String -> String
bindItem rec binds =
  "{\"binds\":[" ++ binds ++ "],\"kind\":\"bind\",\"rec\":" ++ rec ++ "}"

-- | One top-level @binds@ entry pairing a binder name with an @RHS@.
topEntry :: String -> String -> String
topEntry name rhs =
  "{\"binder\":" ++ topBinder name "[\"lifted\"]" ++ ",\"rhs\":" ++ rhs ++ "}"

-- | Closure @RHS@ with @ARGS@, @FREE@ and @BODY@.
closureRhs :: String -> String -> String -> String
closureRhs args free body =
  "{\"args\":" ++ args ++ ",\"body\":" ++ body
    ++ ",\"ccs\":\"dont-care\",\"free\":" ++ free
    ++ ",\"kind\":\"closure\",\"update\":\"reentrant\"}"

-- | Local variable leaf (expression slice R-IDENT territory).
localVar :: String -> Int -> String
localVar name ord = "{\"var\":" ++ localIdent name ord ++ "}"

-- | Bare local identity (closure @free@ elements are identities, not
-- @arg@s: schema @$defs\/closure@).
localIdent :: String -> Int -> String
localIdent name ord =
  "{\"entity\":\"binding\",\"name\":\"" ++ name
    ++ "\",\"ns\":\"v\",\"ord\":" ++ show ord ++ "}"

-- | Real pinned @app@ body: @touch-O0@ barrier application.
pinnedAppBody :: String
pinnedAppBody =
  "{\"args\":[" ++ localVar "n" 0 ++ "],\"e\":\"app\","
    ++ "\"fun\":{\"entity\":\"binding\",\"module\":\"TouchExec\","
    ++ "\"name\":\"barrier\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}}"

-- | Real pinned @case@ body: @datatag-small-O0@ @mk@ body (default
-- plus @lit@ alts over a @prim int@ scrutinee).
pinnedCaseBody :: String
pinnedCaseBody =
  "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":["
    ++ "{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":{"
    ++ "\"arg_reps\":[],\"args\":[],\"con\":{\"entity\":\"constructor\","
    ++ "\"module\":\"GHC.Internal.Types\",\"name\":\"False\",\"ns\":\"d\","
    ++ "\"unit\":\"ghc-internal\"},\"e\":\"con\"}},"
    ++ "{\"binders\":[],\"con\":{\"c\":\"lit\",\"lit\":{\"l\":\"number\","
    ++ "\"type\":\"int\",\"value\":\"0\"}},\"rhs\":{\"arg_reps\":[],\"args\":[],"
    ++ "\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\","
    ++ "\"name\":\"True\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"e\":\"con\"}}],"
    ++ "\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"ds\",\"ns\":\"v\","
    ++ "\"ord\":0},\"reps\":[\"int\"]},\"e\":\"case\","
    ++ "\"scrut\":{\"args\":[],\"e\":\"app\",\"fun\":"
    ++ "{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}}"

-- | Real pinned @let@ body: @datatag-large-O0@ entry fragment (one
-- closure bind over an @app@ body).
pinnedLetBody :: String
pinnedLetBody =
  "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\","
    ++ "\"name\":\"entry_sat\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},"
    ++ "\"rhs\":{\"args\":[],\"body\":{\"args\":[" ++ localVar "n" 0 ++ "],"
    ++ "\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"DataTagBig6\","
    ++ "\"name\":\"mk\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}},"
    ++ "\"ccs\":\"current\",\"free\":[" ++ localIdent "n" 0
    ++ "],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],"
    ++ "\"update\":\"updatable\"}}],"
    ++ "\"body\":{\"args\":[" ++ localVar "entry_sat" 0 ++ "],\"e\":\"app\","
    ++ "\"fun\":{\"entity\":\"binding\",\"module\":\"DataTagBig6\","
    ++ "\"name\":\"tag\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}},"
    ++ "\"e\":\"let\",\"rec\":false}"

-- | Real pinned @con@ rhs: @datatag-large-O0@ nullary constructor
-- with one variable argument.
pinnedConRhs :: String
pinnedConRhs =
  "{\"args\":[" ++ localVar "n" 0 ++ "],\"ccs\":\"current\","
    ++ "\"con\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\","
    ++ "\"ns\":\"d\",\"unit\":\"main\"},\"kind\":\"con\"}"

-- | (vector name, expected class, document). Expected class is one of
-- @"pass"@, @"fail"@, @"uncovered"@.
vectors :: [(String, String, String)]
vectors =
  [ -- Composed passes: each dispatches pinned fragments through the
    -- envelope, the closure-args\/free legs, and nested bodies.
    ("pos-doc-app", "pass",
      envelope ("[" ++ bindItem "false" (topEntry "fApp" (closureRhs "[]" "[]" pinnedAppBody)) ++ "]"))
  , ("pos-doc-case", "pass",
      envelope ("[" ++ bindItem "false" (topEntry "fCase" (closureRhs "[]" "[]" pinnedCaseBody)) ++ "]"))
  , ("pos-doc-let", "pass",
      envelope ("[" ++ bindItem "false" (topEntry "fLet" (closureRhs "[]" "[]" pinnedLetBody)) ++ "]"))
  , ("pos-doc-con", "pass",
      envelope ("[" ++ bindItem "false" (topEntry "kCon" pinnedConRhs) ++ "]"))
  , ("pos-doc-args-free", "pass",
      envelope ("[" ++ bindItem "false"
        (topEntry "fAF"
          (closureRhs
            "[{\"id\":{\"entity\":\"binding\",\"name\":\"a\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}]"
            "[{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}]"
            "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}")) ++ "]"))
  , ("pos-doc-nested-case-let", "pass",
      envelope ("[" ++ bindItem "false"
        (topEntry "fNest"
          (closureRhs "[]" "[]"
            ("{\"alt_type\":{\"t\":\"poly\"},\"alts\":[{\"binders\":[],"
              ++ "\"con\":{\"c\":\"default\"},\"rhs\":" ++ pinnedLetBody ++ "}],"
              ++ "\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\","
              ++ "\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\","
              ++ "\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}"))) ++ "]"))
  -- Composed refusals: each is refused by exactly the dispatched slice.
  , ("neg-closure-arg-global", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "fBadArg"
          (closureRhs
            "[{\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"g\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}]"
            "[]"
            "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}")) ++ "]"))
  , ("neg-closure-free-empty-name", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "fBadFree"
          (closureRhs "[]"
            "[{\"entity\":\"binding\",\"name\":\"\",\"ns\":\"v\",\"ord\":0}]"
            "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}")) ++ "]"))
  , ("neg-body-app-extra-key", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "fBadBody"
          (closureRhs "[]" "[]"
            ("{\"args\":[],\"e\":\"app\",\"fun\":"
              ++ "{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"zzz\":1}"))) ++ "]"))
  , ("neg-con-arg-both", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "kBadArg"
          ("{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"n\","
            ++ "\"ns\":\"v\",\"ord\":0},\"lit\":{\"l\":\"null-addr\"}}],"
            ++ "\"ccs\":\"current\","
            ++ "\"con\":{\"entity\":\"constructor\",\"module\":\"M\","
            ++ "\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"},\"kind\":\"con\"}")) ++ "]"))
  , ("neg-nested-scrut-fail", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "fBadScrut"
          (closureRhs "[]" "[]"
            ("{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],"
              ++ "\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\","
              ++ "\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\","
              ++ "\"scrut\":{\"args\":[],\"e\":\"app\",\"fun\":"
              ++ "{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},"
              ++ "\"zzz\":1}}"))) ++ "]"))
  , ("neg-let-body-deep-fail", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "fBadLet"
          (closureRhs "[]" "[]"
            ("{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\","
              ++ "\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},"
              ++ "\"rhs\":{\"args\":[],\"body\":{\"args\":[],\"e\":\"app\","
              ++ "\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\","
              ++ "\"ord\":0},\"zzz\":1},\"ccs\":\"dont-care\",\"free\":[],"
              ++ "\"kind\":\"closure\",\"update\":\"reentrant\"}}],"
              ++ "\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},"
              ++ "\"e\":\"let\",\"rec\":false}"))) ++ "]"))
  , ("neg-top-bad-rep", "fail",
      envelope ("[" ++ bindItem "false"
        ("{\"binder\":" ++ topBinder "fRep" "[\"int128\"]"
          ++ ",\"rhs\":" ++ closureRhs "[]" "[]" "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}" ++ "}") ++ "]"))
  -- Tick is wired: a well-formed envelope over a passing body passes.
  , ("pos-tick-body", "pass",
      envelope ("[" ++ bindItem "false"
        (topEntry "fTick"
          (closureRhs "[]" "[]"
            ("{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},"
              ++ "\"e\":\"tick\",\"tick\":\"prof\"}"))) ++ "]"))
  -- A bad tick kind refuses even when the body would pass.
  , ("neg-tick-body-bad-kind", "fail",
      envelope ("[" ++ bindItem "false"
        (topEntry "fTickBad"
          (closureRhs "[]" "[]"
            ("{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},"
              ++ "\"e\":\"tick\",\"tick\":\"bogus\"}"))) ++ "]"))
  -- Composition defers: each stays 'Uncovered', never a pass.
  , ("unc-dup-name", "uncovered",
      envelope ("[" ++ bindItem "false" (topEntry "fDup" (closureRhs "[]" "[]" "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}"))
        ++ "," ++ bindItem "false" (topEntry "fDup" (closureRhs "[]" "[]" "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}")) ++ "]"))
  , ("unc-body-unknown-e", "uncovered",
      envelope ("[" ++ bindItem "false"
        (topEntry "fSeq" (closureRhs "[]" "[]" "{\"e\":\"seq\",\"x\":1}")) ++ "]"))
  , ("unc-rhs-unknown-kind", "uncovered",
      envelope ("[" ++ bindItem "false" (topEntry "fThunk" "{\"kind\":\"thunk\"}") ++ "]"))
  ]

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
      case parseJson doc of
        Left err -> do
          hPutStrLn stderr ("BADFIXTURE " ++ name ++ ": " ++ err)
          return True
        Right val ->
          case validateComposed val of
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
        Right val -> validateComposed val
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
      hPutStrLn stderr "usage: ComposerCheck [--dump DIR] | [FILE...]"
      exitFailure
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else return ()
