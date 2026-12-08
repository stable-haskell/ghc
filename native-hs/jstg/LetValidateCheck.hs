-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'LetValidate' slice (base only).
--
-- Usage: @LetValidateCheck@ runs the embedded vectors; exit non-zero
-- on any unexpected verdict. @LetValidateCheck FILE...@ prints one
-- verdict class per fragment file (the owned corpus under
-- @fixtures/let/@), exiting non-zero on any 'Fail'.
--
-- Positive vectors are verbatim fragments of real pinned exported
-- documents (@tests\/primops\/fixtures\/datatag-large-O0.jstg.json@,
-- @touch-O0.jstg.json@) plus small schema-derived positives for the
-- @let-no-escape@\/@rec@\/@vec@-rep shapes no pinned fragment covers;
-- negative vectors are wrong-shape mutants of those fragments (each
-- refused); out-of-slice vectors are the non-let @e@ shapes the slice
-- explicitly defers (each 'Uncovered', never a pass). The untouched
-- Python\/schema oracle (@jstg2\/validate.py@ against
-- @schemas\/jstg-v2.schema.json@) is the read-only reference every
-- vector is derived from: each vector name cites the oracle fixture
-- or schema definition it mirrors.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import LetValidate (validateLet)
import Jstg.Json (parseJson)
import Validate (Verdict (..))

-- | (vector name, expected class, document). Expected class is one of
-- @"pass"@, @"fail"@, @"uncovered"@.
vectors :: [(String, String, String)]
vectors =
  [ -- Real pinned fragments (datatag-large-O0, touch-O0).
    ("pos-let-closure-datatag", "pass", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"entry_sat\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"DataTagBig6\",\"name\":\"mk\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}},\"ccs\":\"current\",\"free\":[{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],\"update\":\"updatable\"}}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"entry_sat\",\"ns\":\"v\",\"ord\":0}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"DataTagBig6\",\"name\":\"tag\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}},\"e\":\"let\",\"rec\":false}")
  , ("pos-let-con-touch", "pass", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"barrier_sat\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}],\"ccs\":\"current\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"kind\":\"con\"}}],\"body\":{\"alt_type\":{\"arity\":0,\"t\":\"multi\"},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"data\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"(##)\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}},\"rhs\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}}],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"ds\",\"ns\":\"v\",\"ord\":0},\"reps\":[]},\"e\":\"case\",\"scrut\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"barrier_sat\",\"ns\":\"v\",\"ord\":0}},{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"touch#\"},\"result_reps\":[]}},\"e\":\"let\",\"rec\":false}")
  -- Schema-derived positives ($defs/letExpr e enum, rec, vec reps, parentRule).
  , ("pos-let-noescape-rec", "pass", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"odd\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let-no-escape\",\"rec\":true}")
  , ("pos-let-vec-rep", "pass", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"v\",\"ns\":\"v\",\"ord\":2},\"reps\":[\"vec:4:float\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"single-entry\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("pos-let-parent-f", "pass", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"f\",\"ord\":3,\"parent\":\"p\"},\"reps\":[]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"caf\",\"free\":[],\"kind\":\"closure\",\"update\":\"jumped-to\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  -- Wrong-shape mutants (each refused; mirrors the named oracle fixture).
  , ("neg-let-empty-binds", "fail", "{\"binds\":[],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-missing-rec", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\"}")
  , ("neg-let-rec-string", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":\"false\"}")
  , ("neg-let-extra-key", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false,\"zzz\":1}")
  , ("neg-let-binds-nonarray", "fail", "{\"binds\":{},\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-binder-global-id", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-binder-bad-rep", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"int128\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-binder-f-missing-parent", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"f\",\"ord\":3},\"reps\":[]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-rhs-unknown-kind", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"kind\":\"thunk\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-rhs-closure-bad-update", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"once\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-rhs-closure-bad-ccs", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"everywhere\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-con-bad-con", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"ccs\":\"current\",\"con\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"con\"}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-con-ticks-empty", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"ccs\":\"current\",\"con\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"},\"kind\":\"con\",\"ticks\":[]}}],\"body\":{\"e\":\"lit\"},\"e\":\"let\",\"rec\":false}")
  , ("neg-let-body-array", "fail", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\"},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":[],\"e\":\"let\",\"rec\":false}")
  , ("neg-let-nonobject", "fail", "[1]")
  -- Out-of-slice shapes (each Uncovered, never a pass).
  , ("unc-app", "uncovered", "{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}")
  , ("unc-case", "uncovered", "{\"e\":\"case\"}")
  , ("unc-unknown-kind", "uncovered", "{\"e\":\"seq\",\"x\":1}")
  , ("unc-missing-e", "uncovered", "{\"body\":{\"e\":\"lit\"}}")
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
          case validateLet val of
            v | verdictClass v == want -> do
              putStrLn ("PASS " ++ name ++ " -> " ++ show v)
              return False
            v -> do
              hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ " got " ++ show v)
              return True

printFileVerdict :: FilePath -> IO Bool
printFileVerdict path = do
  content <- readFile path
  let verdict = case parseJson content of
        Left err -> Fail ("json syntax: " ++ err)
        Right val -> validateLet val
  putStrLn (verdictClass verdict ++ ": " ++ path)
  case verdict of
    Fail _ -> return True
    _ -> return False

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      bad <- runChecks
      if bad then exitFailure else return ()
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else return ()
