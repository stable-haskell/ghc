-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'ExprValidate' slice (base only).
--
-- Usage: @ExprValidateCheck@ runs the embedded vectors; exit non-zero
-- on any unexpected verdict. @ExprValidateCheck FILE...@ prints one
-- verdict class per fragment file (the owned corpus under
-- @fixtures/expr/@), exiting non-zero on any 'Fail'. The file's
-- selector comes from its basename prefix: @expr-@, @arg-@, @lit-@,
-- @op-@, @ident-@, or @binder-@.
--
-- Positive vectors are verbatim fragments of real pinned exported
-- documents (@tests\/primops\/fixtures\/touch-O0.jstg.json@,
-- @readword8-O0.jstg.json@, @datatag-large-O0.jstg.json@); negative
-- vectors are wrong-shape mutants of those fragments (each refused);
-- out-of-slice vectors are the recursive shapes the slice explicitly
-- defers (each 'Uncovered', never a pass). The untouched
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
import ExprValidate (validateArg, validateExpr, validateIdentity, validateLit, validateLocalBinder, validateOp)
import Jstg.Json (JVal, parseJson)
import Validate (Verdict (..))

-- | Which slice function a vector exercises.
data Selector = SExpr | SArg | SLit | SOp | SIdent | SBinder
  deriving (Eq, Show)

apply :: Selector -> JVal -> Verdict
apply SExpr = validateExpr
apply SArg = validateArg
apply SLit = validateLit
apply SOp = validateOp
apply SIdent = validateIdentity
apply SBinder = validateLocalBinder

-- | (vector name, selector, expected class, document). Expected class
-- is one of @"pass"@, @"fail"@, @"uncovered"@.
vectors :: [(String, Selector, String, String)]
vectors =
  [ -- Real pinned fragments (touch-O0, readword8-O0, datatag-large-O0).
    ("pos-app-empty", SExpr, "pass", "{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}")
  , ("pos-app-global-fun", SExpr, "pass", "{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}},{\"var\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"TouchExec\",\"name\":\"barrier\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}}")
  , ("pos-op-touch", SExpr, "pass", "{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"barrier_sat\",\"ns\":\"v\",\"ord\":0}},{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"touch#\"},\"result_reps\":[]}")
  , ("pos-op-plus", SExpr, "pass", "{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"entry_sat\",\"ns\":\"v\",\"ord\":1}},{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"+#\"},\"result_reps\":[\"int\"]}")
  , ("pos-lit-string", SExpr, "pass", "{\"e\":\"lit\",\"lit\":{\"bytes\":\"61626364\",\"l\":\"string\"}}")
  , ("pos-con-empty", SExpr, "pass", "{\"arg_reps\":[],\"args\":[],\"con\":{\"entity\":\"constructor\",\"module\":\"DataTagBig6\",\"name\":\"B0\",\"ns\":\"d\",\"unit\":\"main\"},\"e\":\"con\"}")
  , ("pos-var-local", SArg, "pass", "{\"var\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}")
  , ("pos-var-internal", SArg, "pass", "{\"var\":{\"entity\":\"binding\",\"module\":\"TouchExec\",\"name\":\"$trModule1\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"}}")
  , ("pos-var-global", SArg, "pass", "{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}")
  , ("pos-litarg-number", SArg, "pass", "{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}")
  , ("pos-binder-int", SBinder, "pass", "{\"id\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}")
  , ("pos-binder-empty-reps", SBinder, "pass", "{\"id\":{\"entity\":\"binding\",\"name\":\"void\",\"ns\":\"v\",\"ord\":0},\"reps\":[]}")
  , ("pos-free-local", SIdent, "pass", "{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}")
  -- Schema-derived positives ($defs/lit, $defs/op, parentRule).
  , ("pos-lit-number-neg", SLit, "pass", "{\"l\":\"number\",\"type\":\"int64\",\"value\":\"-9223372036854775808\"}")
  , ("pos-lit-char", SLit, "pass", "{\"l\":\"char\",\"value\":\"65\"}")
  , ("pos-lit-float", SLit, "pass", "{\"bits\":\"40490fdb\",\"l\":\"float\"}")
  , ("pos-lit-double", SLit, "pass", "{\"bits\":\"4005bf0995aaf789\",\"l\":\"double\"}")
  , ("pos-lit-null-addr", SLit, "pass", "{\"l\":\"null-addr\"}")
  , ("pos-lit-rubbish", SLit, "pass", "{\"l\":\"rubbish\",\"reps\":[\"lifted\"]}")
  , ("pos-lit-label", SLit, "pass", "{\"l\":\"label\",\"name\":\"f_info\",\"what\":\"function\"}")
  , ("pos-op-primcall", SOp, "pass", "{\"k\":\"primcall\",\"label\":\"foo\",\"unit\":\"libfoo\"}")
  , ("pos-op-foreign-dynamic", SOp, "pass", "{\"conv\":\"ccall\",\"k\":\"foreign\",\"safety\":\"safe\",\"target\":\"dynamic\"}")
  , ("pos-op-foreign-static", SOp, "pass", "{\"conv\":\"capi\",\"is_function\":true,\"k\":\"foreign\",\"label\":\"hs_putc\",\"safety\":\"unsafe\",\"target\":\"static\"}")
  , ("pos-ident-parent", SIdent, "pass", "{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"f\",\"ord\":3,\"parent\":\"p\"}")
  -- Wrong-shape mutants (each refused; mirrors the named oracle fixture).
  , ("neg-lit-leading-zero", SLit, "fail", "{\"l\":\"number\",\"type\":\"int\",\"value\":\"01\"}")
  , ("neg-lit-unknown-kind", SLit, "fail", "{\"l\":\"bigint\",\"value\":\"1\"}")
  , ("neg-lit-char-negative", SLit, "fail", "{\"l\":\"char\",\"value\":\"-1\"}")
  , ("neg-lit-float-bits", SLit, "fail", "{\"bits\":\"40490fd\",\"l\":\"float\"}")
  , ("neg-lit-number-bad-type", SLit, "fail", "{\"l\":\"number\",\"type\":\"int128\",\"value\":\"1\"}")
  , ("neg-lit-string-odd-hex", SLit, "fail", "{\"bytes\":\"abc\",\"l\":\"string\"}")
  , ("neg-lit-extra-key", SLit, "fail", "{\"l\":\"null-addr\",\"zzz\":1}")
  , ("neg-arg-both", SArg, "fail", "{\"lit\":{\"l\":\"null-addr\"},\"var\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}")
  , ("neg-arg-empty", SArg, "fail", "{}")
  , ("neg-arg-extra-key", SArg, "fail", "{\"var\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"zzz\":1}")
  , ("neg-arg-bad-var", SArg, "fail", "{\"var\":{\"entity\":\"binding\",\"name\":\"\",\"ns\":\"v\",\"ord\":0}}")
  , ("neg-op-primop-empty-name", SOp, "fail", "{\"k\":\"primop\",\"name\":\"\"}")
  , ("neg-op-primcall-missing-unit", SOp, "fail", "{\"k\":\"primcall\",\"label\":\"foo\"}")
  , ("neg-op-foreign-bad-conv", SOp, "fail", "{\"conv\":\"fastcall\",\"k\":\"foreign\",\"safety\":\"safe\",\"target\":\"dynamic\"}")
  , ("neg-op-dynamic-with-label", SOp, "fail", "{\"conv\":\"ccall\",\"k\":\"foreign\",\"label\":\"f\",\"safety\":\"safe\",\"target\":\"dynamic\"}")
  , ("neg-op-unknown-kind", SOp, "fail", "{\"k\":\"llvm\",\"name\":\"x\"}")
  , ("neg-app-extra-key", SExpr, "fail", "{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"zzz\":1}")
  , ("neg-app-fun-constructor", SExpr, "fail", "{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"}}")
  , ("neg-con-missing-arg-reps", SExpr, "fail", "{\"args\":[],\"con\":{\"entity\":\"constructor\",\"module\":\"DataTagBig6\",\"name\":\"B0\",\"ns\":\"d\",\"unit\":\"main\"},\"e\":\"con\"}")
  , ("neg-con-binding-con", SExpr, "fail", "{\"arg_reps\":[],\"args\":[],\"con\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"},\"e\":\"con\"}")
  , ("neg-expr-nonobject", SExpr, "fail", "[1]")
  , ("neg-ident-parent-mismatch", SIdent, "fail", "{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":3,\"parent\":\"p\"}")
  , ("neg-ident-f-missing-parent", SIdent, "fail", "{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"f\",\"ord\":3}")
  , ("neg-binder-global-id", SBinder, "fail", "{\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}")
  , ("neg-binder-bad-rep", SBinder, "fail", "{\"id\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int128\"]}")
  -- Out-of-slice recursive shapes (each Uncovered, never a pass).
  , ("unc-case", SExpr, "uncovered", "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}}")
  , ("unc-let", SExpr, "uncovered", "{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"let\",\"rec\":false}")
  , ("unc-tick", SExpr, "uncovered", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("unc-unknown-kind", SExpr, "uncovered", "{\"e\":\"seq\",\"x\":1}")
  , ("unc-missing-e", SExpr, "uncovered", "{\"lit\":{\"l\":\"null-addr\"}}")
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
    check (name, sel, want, doc) =
      case parseJson doc of
        Left err -> do
          hPutStrLn stderr ("BADFIXTURE " ++ name ++ ": " ++ err)
          return True
        Right val ->
          case apply sel val of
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
        Right val -> apply (selectorFor path) val
  putStrLn (verdictClass verdict ++ ": " ++ path)
  case verdict of
    Fail _ -> return True
    _ -> return False

-- | Selector from a fixture basename prefix (@arg-foo.json@ uses
-- 'validateArg'); anything else uses 'validateExpr'.
selectorFor :: FilePath -> Selector
selectorFor path
  | take 4 base == "arg-" = SArg
  | take 4 base == "lit-" = SLit
  | take 3 base == "op-" = SOp
  | take 6 base == "ident-" = SIdent
  | take 7 base == "binder-" = SBinder
  | otherwise = SExpr
  where
    base = reverse (takeWhile (/= '/') (reverse path))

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
