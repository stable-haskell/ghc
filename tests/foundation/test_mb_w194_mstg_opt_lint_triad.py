#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w194-09 MSTG optimizer + lint fail-closed hardening triad (INV-QUAL-007).

Hardens the ``mstg-multibackend`` optimizer (``native-hs/mstg/MstgOpt.hs``)
and its ``MstgLint`` boundary (``native-hs/mstg/MstgLint.hs``) across
optimization passes: free-variable capture, non-total primop folding,
PrimRep drift, and case-binder shadowing all fail closed, while GHC 9.8.4
and 9.14 both compile ``-Wall -Werror`` clean
(``import qualified Data.List (foldl')`` + ``Data.List.foldl'``).

Pre-fix defects (one per subject, all in the owned guard paths):

* ``substArgs`` substituted a case-alt binder with a constructor argument
  even when a binder between the case and the occurrence rebound the
  replacement variable: ``MVar a`` under an inner binder for ``y`` became
  ``MVar y`` and was captured. The linted pipeline refused the enclosing
  shadowing pre-pass, but direct pass use (or ``envLint = False``)
  miscompiled silently.
* The peephole folded unboxed primops regardless of the node's declared
  result context: a ``+#`` over ``int`` literals carrying ``reps [word]``
  or a result tycon was baked into a ``NumberLit "int"``, so a drifted
  context became a literal with a different lane assignment.
* The six ``MstgOpt``-local passes (peephole, single-entry-selector,
  virtual-con, TMC, worker-tier, charge-coalesce) had no malformed-input
  guard: applied directly, they rewrote shadowed or rep-drifted modules
  instead of returning them unchanged like every ``MstgOptGeneral`` pass.
* ``MstgLint`` accepted case-alternative shapes the evaluator refuses
  (``MDefaultAlt`` with two binders, ``MLitAlt`` with binders) and
  heterogeneous number-literal primop operands (``+#`` over ``int`` and
  ``word``), so drifted producers reached the backends unchallenged.

Fix (owned paths only): ``substArgs`` returns ``Maybe MstgExpr`` and
reports ``Nothing`` the moment a replacement variable is rebound at an
occurrence site, so ``foldKnown`` abandons the fold and keeps the case;
``foldContextOk`` gates every literal fold on an agreeing result context
(empty ``reps`` or exactly the produced lane, no result tycon); every
local pass returns malformed modules unchanged; ``lintAlt`` refuses
wide DEFAULT/literal binder shapes with the evaluator's own wording;
and ``lintExpr`` refuses heterogeneous ``MPrimOp`` number-literal
operands. Well-formed modules fold exactly as before (``21 +# 21`` still
folds to ``42``).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: pins the new contracts in source -- ``Maybe``-valued
  ``substArgs`` with the rebound-replacement ``Nothing`` checks,
  ``foldContextOk``/``repsOk``, the six ``malformedBinderInput`` pass
  guards, and the three new lint refusal texts. Excising any gate fails
  here while the fixed tree is green.
* positive (+): a pinned-GHC probe drives the real ``lintErrors``,
  ``runMstgPipeline`` and every local pass over well-formed modules
  (clean lint, ``Right`` pipeline, ``21 +# 21`` folds to ``42``,
  unknown primops ride through unfolded, fresh-ordinal shadowing stays
  legal). Both modules build ``-Wall -Werror`` clean.
* negative (-): non-canonical literals (``""``, ``"+1"``, ``"00"``,
  ``"-0"``) never fold, drifted result contexts (``reps [word]``,
  ``tycon Just``) never bake into literals, heterogeneous literal
  operands are lint-refused, capture-shaped and shadowed/drifted modules
  are pipeline-refused with the ``input:`` scope prefix, every local
  pass (and the unlinted pipeline) returns them unchanged, and wide
  DEFAULT/literal alternative shapes are lint-refused.

Portability: the probe is pure Haskell (``base`` + ``containers`` only)
compiled with ``ghc --make -O0 -Wall -Werror`` under
``nix develop --offline``. Link steps carry ``-optl-lcrypto`` on Linux
per the foundation-harness rule (``sys.platform.startswith('linux')``);
macOS needs no such flag.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
JSTG = ROOT / "native-hs" / "jstg"

LINT_SRC = MSTG / "MstgLint.hs"
OPT_SRC = MSTG / "MstgOpt.hs"

STRICT_FLAGS = ["-O0", "-Wall", "-Werror"]

PROBE_SRC = r"""module Main where

import Data.List (isInfixOf, isPrefixOf)
import MstgAst
import MstgLint
import MstgOpt

gIdent :: String -> MstgIdent
gIdent n = MstgIdent (Just "probe") (Just "Probe") "v" n Nothing Nothing

lIdent :: String -> Integer -> MstgIdent
lIdent n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

gBinder :: String -> [MstgRep] -> MstgBinder
gBinder n reps = MstgBinder (gIdent n) reps Nothing

lBinder :: String -> Integer -> [MstgRep] -> MstgBinder
lBinder n o reps = MstgBinder (lIdent n o) reps Nothing

intR :: MstgRep
intR = MstgRep "int"

wordR :: MstgRep
wordR = MstgRep "word"

tyT :: MstgIdent
tyT = MstgIdent (Just "probe") (Just "Probe") "v" "T" Nothing Nothing

conC :: MstgIdent
conC = MstgIdent (Just "probe") (Just "Probe") "v" "C" Nothing Nothing

mkMod :: [MstgItem] -> MstgModule
mkMod items =
  MstgModule
    { mstgUnit = "probe"
    , mstgName = "Probe"
    , mstgTarget = "jvm25"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = [MstgDataCon conC tyT 1 1 (FieldReps [intR])]
    , mstgTyCons = [MstgTyCon tyT [(conC, 1)]]
    , mstgExternals = []
    , mstgItems = items
    }

mkTop :: String -> MstgExpr -> MstgItem
mkTop n body = MBindGroup False [MstgBind (gBinder n []) (MThunk body)]

litInt :: String -> MstgArg
litInt t = MLitArg (NumberLit "int" t)

litWord :: String -> MstgArg
litWord t = MLitArg (NumberLit "word" t)

mkPrim :: String -> [MstgArg] -> [MstgRep] -> Maybe MstgIdent -> MstgExpr
mkPrim op args reps tycon = MOp (MPrimOp op) args reps tycon

-- Well-formed: 21 +# 21 folds to 42 through the real pipeline.
cleanMod :: MstgModule
cleanMod = mkMod [mkTop "f" (mkPrim "+#" [litInt "21", litInt "21"] [intR] Nothing)]

-- Result context drifts from the literals: the fold must not bake it in.
repsDriftMod :: MstgModule
repsDriftMod = mkMod [mkTop "f" (mkPrim "+#" [litInt "21", litInt "21"] [wordR] Nothing)]

tyconMod :: MstgModule
tyconMod = mkMod [mkTop "f" (mkPrim "+#" [litInt "21", litInt "21"] [intR] (Just tyT))]

-- Non-canonical spellings never fold.
badLitMod :: MstgModule
badLitMod =
  mkMod
    [ mkTop name (mkPrim "+#" [litInt spelling, litInt "1"] [intR] Nothing)
    | (name, spelling) <- [("b00", "00"), ("bneg0", "-0"), ("bplus", "+1"), ("bempty", "")]
    ]

-- Unknown primops ride through unfolded.
unknownMod :: MstgModule
unknownMod = mkMod [mkTop "f" (mkPrim "frob#" [litInt "3", litInt "4"] [intR] Nothing)]

-- Heterogeneous literal operands are ill-typed.
heteroMod :: MstgModule
heteroMod = mkMod [mkTop "f" (mkPrim "+#" [litInt "1", litWord "2"] [intR] Nothing)]

-- Well-formed: same name shadowed with a fresh ordinal stays legal.
freshMod :: MstgModule
freshMod = mkMod [mkTop "f" outer]
  where
    outer =
      MLet
        False
        [MstgBind (lBinder "x" 0 []) (MThunk (MLit (NumberLit "int" "1")))]
        (MLet
           False
           [MstgBind (lBinder "x" 1 []) (MThunk (MLit (NumberLit "int" "2")))]
           (MVar (lIdent "x" 1)))

-- Malformed: inner binder reuses the enclosing identity (same ord).
shadowMod :: MstgModule
shadowMod = mkMod [mkTop "f" outer]
  where
    outer =
      MLet
        False
        [MstgBind (lBinder "x" 0 []) (MThunk (MLit (NumberLit "int" "1")))]
        (MLet
           False
           [MstgBind (lBinder "x" 0 []) (MThunk (MLit (NumberLit "int" "2")))]
           (MVar (lIdent "x" 0)))

-- Malformed: one identity, two concrete rep declarations.
driftMod :: MstgModule
driftMod = mkMod [mkTop "f" body]
  where
    body =
      MLet
        False
        [MstgBind (lBinder "s" 1 []) (MThunk (MLit (NumberLit "int" "0")))]
        (MCase
           (MVar (lIdent "s" 1))
           (lBinder "c" 3 [])
           (MAlgAlt tyT)
           [ MstgAlt (MDataAlt conC) [lBinder "x" 2 [intR]] (MVar (lIdent "x" 2))
           , MstgAlt (MDataAlt conC) [lBinder "x" 2 [wordR]] (MVar (lIdent "x" 2))
           ])

-- Capture-shaped: the replacement y is rebound inside the alt body, so
-- the known-constructor fold must be abandoned and the case preserved.
captureMod :: MstgModule
captureMod = mkMod [mkTop "f" outer]
  where
    y = lIdent "y" 1
    a = lBinder "a" 2 [intR]
    outer =
      MLet
        False
        [MstgBind (lBinder "y" 1 []) (MThunk (MLit (NumberLit "int" "9")))]
        (MCase
           (MCon conC [MVarArg y])
           (lBinder "c" 3 [])
           (MAlgAlt tyT)
           [MstgAlt (MDataAlt conC) [a] inner])
    inner =
      MLet
        False
        [MstgBind (lBinder "y" 1 []) (MThunk (MLit (NumberLit "int" "7")))]
        (MVar (binderIdent a))

-- DEFAULT binding two variables: the evaluator refuses it.
default2Mod :: MstgModule
default2Mod = mkMod [mkTop "f" outer]
  where
    outer =
      MLet
        False
        [MstgBind (lBinder "s" 0 []) (MThunk (MLit (NumberLit "int" "0")))]
        (MCase
           (MVar (lIdent "s" 0))
           (lBinder "c" 1 [])
           (MAlgAlt tyT)
           [MstgAlt MDefaultAlt [lBinder "d1" 2 [], lBinder "d2" 3 []] (MVar (lIdent "c" 1))])

-- Literal alternative binding a variable: the evaluator refuses it.
litBindMod :: MstgModule
litBindMod = mkMod [mkTop "f" outer]
  where
    outer =
      MLet
        False
        [MstgBind (lBinder "s" 0 []) (MThunk (MLit (NumberLit "int" "0")))]
        (MCase
           (MVar (lIdent "s" 0))
           (lBinder "c" 1 [])
           (MAlgAlt tyT)
           [MstgAlt (MLitAlt (NumberLit "int" "0")) [lBinder "l1" 2 []] (MVar (lIdent "c" 1))])

-- Self-scrutinee: the case binder occurs free in its own scrutinee, so
-- the fold must be skipped even under direct (unlinted) pass use.
selfScrutMod :: MstgModule
selfScrutMod = mkMod [mkTop "f" body]
  where
    s = lIdent "s" 0
    a = lBinder "a" 1 [intR]
    body =
      MCase
        (MCon conC [MVarArg s])
        (lBinder "s" 0 [])
        (MAlgAlt tyT)
        [MstgAlt (MDataAlt conC) [a] (MVar (binderIdent a))]

env :: MstgOptEnv
env = defaultOptEnv jvm25Profile

envNoLint :: MstgOptEnv
envNoLint = (defaultOptEnv jvm25Profile) {envLint = False}

hasSub :: String -> [LintError] -> Bool
hasSub needle errs = any (\(LintError _ m) -> needle `isInfixOf` m) errs

applyPass :: MstgToDo -> MstgModule -> MstgModule
applyPass (MstgPass _ f) mm = f env mm

localsUnchanged :: MstgModule -> Bool
localsUnchanged mm =
  applyPass passPeephole mm == mm
    && applyPass passSingleEntrySelector mm == mm
    && applyPass passVirtualCon mm == mm
    && applyPass passTmc mm == mm
    && applyPass passWorkerTier mm == mm
    && applyPass passChargeCoalesce mm == mm

pipeTag :: Either [LintError] MstgModule -> String
pipeTag res = case res of
  Right _ -> "RIGHT"
  Left errs
    | all (\(LintError s _) -> "input:" `isPrefixOf` s) errs -> "LEFT-INPUT"
    | otherwise -> "LEFT-OTHER"

kindOf :: MstgExpr -> String
kindOf expr = case expr of
  MLit (NumberLit t v) -> "LIT-" ++ t ++ "-" ++ v
  MOp (MPrimOp op) _ _ _ -> "MOP-" ++ op
  MCase {} -> "CASE"
  MLet {} -> "LET"
  _ -> "OTHER"

topKind :: MstgModule -> String
topKind mm = case mstgItems mm of
  [MBindGroup _ [MstgBind _ (MThunk body)]] -> kindOf body
  _ -> "SHAPE-CHANGED"

pipeKind :: MstgModule -> String
pipeKind mm = case runMstgPipeline env defaultPipeline mm of
  Left _ -> "LEFT"
  Right mm2 -> "RIGHT-" ++ topKind mm2

peepKind :: MstgModule -> String
peepKind mm = topKind (applyPass passPeephole mm)

badLitStays :: Int
badLitStays =
  length
    [ ()
    | MBindGroup _ [MstgBind _ (MThunk body)] <- mstgItems (applyPass passPeephole badLitMod)
    , "MOP-" `isPrefixOf` kindOf body
    ]

main :: IO ()
main = do
  putStrLn ("clean-lint:" ++ show (length (lintErrors cleanMod)))
  putStrLn ("fresh-lint:" ++ show (length (lintErrors freshMod)))
  putStrLn ("fold:" ++ topKind (case runMstgPipeline env [passPeephole] cleanMod of Right mm -> mm; Left _ -> cleanMod))
  putStrLn ("pipe-clean:" ++ pipeTag (runMstgPipeline env defaultPipeline cleanMod))
  putStrLn ("repsdrift-kind:" ++ peepKind repsDriftMod)
  putStrLn ("repsdrift-pipe:" ++ pipeKind repsDriftMod)
  putStrLn ("tycon-kind:" ++ peepKind tyconMod)
  putStrLn ("tycon-pipe:" ++ pipeKind tyconMod)
  putStrLn ("badlit-stays:" ++ show badLitStays)
  putStrLn ("badlit-lint:" ++ show (length (lintErrors badLitMod)))
  putStrLn ("badlit-pipe:" ++ pipeTag (runMstgPipeline env defaultPipeline badLitMod))
  putStrLn ("unknownop-kind:" ++ peepKind unknownMod)
  putStrLn ("unknownop-pipe:" ++ pipeKind unknownMod)
  let heteroErrs = lintErrors heteroMod
  putStrLn ("hetero-lint:" ++ show (length heteroErrs))
  putStrLn ("hetero-has-disagree:" ++ show (hasSub "primop literal operand types disagree" heteroErrs))
  putStrLn ("hetero-pipe:" ++ pipeTag (runMstgPipeline env defaultPipeline heteroMod))
  putStrLn ("hetero-kind:" ++ peepKind heteroMod)
  let shErrs = lintErrors shadowMod
  putStrLn ("shadow-lint:" ++ show (length shErrs))
  putStrLn ("shadow-has-shadow:" ++ show (hasSub "shadow" shErrs))
  putStrLn ("pipe-shadow:" ++ pipeTag (runMstgPipeline env defaultPipeline shadowMod))
  putStrLn ("locals-shadow-unchanged:" ++ show (localsUnchanged shadowMod))
  let drErrs = lintErrors driftMod
  putStrLn ("drift-lint:" ++ show (length drErrs))
  putStrLn ("drift-has-drift:" ++ show (hasSub "drift" drErrs))
  putStrLn ("pipe-drift:" ++ pipeTag (runMstgPipeline env defaultPipeline driftMod))
  putStrLn ("locals-drift-unchanged:" ++ show (localsUnchanged driftMod))
  let capErrs = lintErrors captureMod
  putStrLn ("capture-lint:" ++ show (length capErrs))
  putStrLn ("capture-has-shadow:" ++ show (hasSub "shadow" capErrs))
  putStrLn ("pipe-capture:" ++ pipeTag (runMstgPipeline env defaultPipeline captureMod))
  putStrLn ("locals-capture-unchanged:" ++ show (localsUnchanged captureMod))
  putStrLn ("nolint-capture-unchanged:" ++ show (runMstgPipeline envNoLint defaultPipeline captureMod == Right captureMod))
  let d2Errs = lintErrors default2Mod
  putStrLn ("default2-lint:" ++ show (length d2Errs))
  putStrLn ("default2-has-default:" ++ show (hasSub "default alternative binds at most one" d2Errs))
  putStrLn ("pipe-default2:" ++ pipeTag (runMstgPipeline env defaultPipeline default2Mod))
  let lbErrs = lintErrors litBindMod
  putStrLn ("litbind-lint:" ++ show (length lbErrs))
  putStrLn ("litbind-has-litbind:" ++ show (hasSub "literal alternative binds no variables" lbErrs))
  putStrLn ("pipe-litbind:" ++ pipeTag (runMstgPipeline env defaultPipeline litBindMod))
  putStrLn ("selfscrut-peep-kind:" ++ peepKind selfScrutMod)
  putStrLn ("selfscrut-pipe:" ++ pipeTag (runMstgPipeline env defaultPipeline selfScrutMod))
"""


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _nix_ghc(args: list[str], **kwargs):
    ghc = shutil.which("ghc")
    cmd = [ghc, *args] if ghc else ["nix", "develop", "--offline", "--command", "ghc", *args]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=280,
        **kwargs,
    )


def _build_probe(workdir: Path) -> Path:
    (workdir / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
    binary = workdir / "probe"
    obj_dir = workdir / "obj"
    obj_dir.mkdir(exist_ok=True)
    proc = _nix_ghc(
        [
            "--make",
            *STRICT_FLAGS,
            "-hide-all-packages",
            "-package", "base",
            "-package", "containers",
            "-i" + str(MSTG),
            "-i" + str(JSTG),
            "-main-is", "Main",
            str(workdir / "Probe.hs"),
            "-outputdir", str(obj_dir),
            "-o", str(binary),
            *_ghc_link_opts(),
        ]
    )
    if proc.returncode != 0:
        raise AssertionError(
            "probe -Wall -Werror build failed:\n"
            + proc.stdout[-4000:]
            + "\n"
            + proc.stderr[-4000:]
        )
    return binary


_PROBE_CACHE: dict[str, str] | None = None


def _probe_lines() -> dict[str, str]:
    global _PROBE_CACHE
    if _PROBE_CACHE is not None:
        return _PROBE_CACHE
    with tempfile.TemporaryDirectory(prefix="w194-mstg-opt-lint-") as tmp:
        binary = _build_probe(Path(tmp))
        proc = subprocess.run(
            [str(binary)],
            capture_output=True,
            text=True,
            timeout=120,
        )
    if proc.returncode != 0:
        raise AssertionError("probe failed:\n" + proc.stderr[-2000:])
    out: dict[str, str] = {}
    for line in proc.stdout.splitlines():
        if ":" in line:
            key, _, value = line.partition(":")
            out[key] = value
    _PROBE_CACHE = out
    return out


def _code_without_comments(path: Path) -> str:
    lines = [
        line
        for line in path.read_text(encoding="utf-8").splitlines()
        if line.strip() and not line.lstrip().startswith("--")
    ]
    return "\n".join(lines)


def _code_without_comments_or_strings(path: Path) -> str:
    code = _code_without_comments(path)
    return re.sub(r'"[^"]*"', '""', code)


class RegressionContractTest(unittest.TestCase):
    """Pin the capture / fold-context / lint-shape fail-closed contracts."""

    def _lint(self) -> str:
        return LINT_SRC.read_text(encoding="utf-8")

    def _opt(self) -> str:
        return OPT_SRC.read_text(encoding="utf-8")

    def test_opt_imports_malformed_guard(self) -> None:
        src = self._opt()
        self.assertIn(
            "import MstgLint (LintError (..), lintErrors, malformedBinderInput)",
            src,
        )

    def test_local_passes_guard_malformed_inputs(self) -> None:
        src = self._opt()
        # All six MstgOpt-local passes fail closed on shadowing/rep drift.
        self.assertGreaterEqual(src.count("malformedBinderInput mm = mm"), 6)

    def test_subst_avoids_capture(self) -> None:
        src = self._opt()
        self.assertIn(
            "substArgs :: [(MstgIdent, MstgArg)] -> MstgExpr -> Maybe MstgExpr",
            src,
        )
        # Every variable-for-variable substitution refuses a rebound
        # replacement: occurrence, function position, argument, and
        # closure free list.
        self.assertIn("| v2 `Set.member` blocked -> Nothing", src)
        self.assertGreaterEqual(
            src.count("| v2 `Set.member` blocked2 -> Nothing"), 3
        )
        self.assertIn("abandon the fold", src)

    def test_fold_context_gate(self) -> None:
        src = self._opt()
        self.assertIn("foldContextOk", src)
        self.assertIn("repsOk want", src)
        self.assertIn("reps == [MstgRep want]", src)

    def test_lint_alt_shape_refusals(self) -> None:
        src = self._lint()
        self.assertIn("default alternative binds at most one variable", src)
        self.assertIn("literal alternative binds no variables", src)

    def test_lint_primop_operand_agreement(self) -> None:
        src = self._lint()
        self.assertIn("primop literal operand types disagree", src)

    def test_qualified_foldl_prime_everywhere(self) -> None:
        for path in (LINT_SRC, OPT_SRC):
            src = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')", src)
            self.assertIn("Data.List.foldl'", src)
            # No unqualified foldl' import that breaks GHC 9.8.4 -Werror.
            self.assertNotRegex(src, r"import Data\.List \([^)]*foldl'")

    def test_no_partial_prelude(self) -> None:
        for path in (LINT_SRC, OPT_SRC):
            code = _code_without_comments_or_strings(path)
            for word in ("head", "tail", "init", "last", "fromJust", "read"):
                self.assertIsNone(
                    re.search(r"\b%s\b" % word, code),
                    "%s: partial %r in code" % (path.name, word),
                )
            self.assertNotIn("!!", code)

    def test_no_benchmark_specialcasing(self) -> None:
        # Added lines only: the fix diff carries no benchmark-harness or
        # symbol-name special-casing.
        diff_args = ["git", "diff", "--unified=0", "--",
                     "native-hs/mstg/MstgLint.hs",
                     "native-hs/mstg/MstgOpt.hs"]
        proc = subprocess.run(
            diff_args,
            capture_output=True,
            text=True,
            cwd=str(ROOT),
            timeout=120,
        )
        if not proc.stdout.strip():
            # Post-commit: inspect the most recent commit touching the files.
            rev = subprocess.run(
                ["git", "log", "-n", "1", "--format=%H", "--",
                 "native-hs/mstg/MstgLint.hs",
                 "native-hs/mstg/MstgOpt.hs"],
                capture_output=True, text=True, cwd=str(ROOT), timeout=60,
            ).stdout.strip()
            if rev:
                proc = subprocess.run(
                    ["git", "diff", "--unified=0", f"{rev}~1", rev, "--",
                     "native-hs/mstg/MstgLint.hs",
                     "native-hs/mstg/MstgOpt.hs"],
                    capture_output=True, text=True, cwd=str(ROOT), timeout=120,
                )
        added = "\n".join(
            line[1:]
            for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        )
        self.assertTrue(added.strip(), "expected a non-empty fix diff")
        for needle in ("nofib", "criterion", "tasty-bench", "weigh",
                       "gauge", "benchmark"):
            self.assertNotIn(needle, added.lower())


class PositiveExerciseTest(unittest.TestCase):
    """Well-formed modules commute cleanly through the real passes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _probe_lines()

    def test_clean_module_lints_quiet(self) -> None:
        self.assertEqual(self.out.get("clean-lint"), "0")

    def test_fresh_ordinal_shadow_stays_legal(self) -> None:
        self.assertEqual(self.out.get("fresh-lint"), "0")

    def test_peephole_still_folds(self) -> None:
        self.assertEqual(self.out.get("fold"), "LIT-int-42")

    def test_pipeline_accepts_clean_module(self) -> None:
        self.assertEqual(self.out.get("pipe-clean"), "RIGHT")

    def test_unknown_primop_rides_through(self) -> None:
        self.assertEqual(self.out.get("unknownop-kind"), "MOP-frob#")
        self.assertEqual(self.out.get("unknownop-pipe"), "RIGHT-MOP-frob#")


class NegativeRefusalTest(unittest.TestCase):
    """Capture, drift, bad literals and wide alt shapes fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _probe_lines()

    def test_drifted_result_context_never_folds(self) -> None:
        self.assertEqual(self.out.get("repsdrift-kind"), "MOP-+#")
        self.assertEqual(self.out.get("repsdrift-pipe"), "RIGHT-MOP-+#")
        self.assertEqual(self.out.get("tycon-kind"), "MOP-+#")
        self.assertEqual(self.out.get("tycon-pipe"), "RIGHT-MOP-+#")

    def test_noncanonical_literals_never_fold(self) -> None:
        self.assertEqual(self.out.get("badlit-stays"), "4")
        self.assertEqual(self.out.get("badlit-lint"), "4")
        self.assertEqual(self.out.get("badlit-pipe"), "LEFT-INPUT")

    def test_heterogeneous_operands_refused(self) -> None:
        self.assertEqual(self.out.get("hetero-lint"), "1")
        self.assertEqual(self.out.get("hetero-has-disagree"), "True")
        self.assertEqual(self.out.get("hetero-pipe"), "LEFT-INPUT")
        self.assertEqual(self.out.get("hetero-kind"), "MOP-+#")

    def test_shadow_is_refused(self) -> None:
        self.assertTrue(int(self.out.get("shadow-lint", "0")) >= 1)
        self.assertEqual(self.out.get("shadow-has-shadow"), "True")
        self.assertEqual(self.out.get("pipe-shadow"), "LEFT-INPUT")
        self.assertEqual(self.out.get("locals-shadow-unchanged"), "True")

    def test_drift_is_refused(self) -> None:
        self.assertTrue(int(self.out.get("drift-lint", "0")) >= 1)
        self.assertEqual(self.out.get("drift-has-drift"), "True")
        self.assertEqual(self.out.get("pipe-drift"), "LEFT-INPUT")
        self.assertEqual(self.out.get("locals-drift-unchanged"), "True")

    def test_capture_fold_abandoned(self) -> None:
        self.assertTrue(int(self.out.get("capture-lint", "0")) >= 1)
        self.assertEqual(self.out.get("capture-has-shadow"), "True")
        self.assertEqual(self.out.get("pipe-capture"), "LEFT-INPUT")
        self.assertEqual(self.out.get("locals-capture-unchanged"), "True")
        # The guard fires without any lint: the unlinted pipeline also
        # returns the capture-shaped module byte-for-byte unchanged.
        self.assertEqual(self.out.get("nolint-capture-unchanged"), "True")

    def test_wide_alt_shapes_refused(self) -> None:
        self.assertEqual(self.out.get("default2-lint"), "1")
        self.assertEqual(self.out.get("default2-has-default"), "True")
        self.assertEqual(self.out.get("pipe-default2"), "LEFT-INPUT")
        self.assertEqual(self.out.get("litbind-lint"), "1")
        self.assertEqual(self.out.get("litbind-has-litbind"), "True")
        self.assertEqual(self.out.get("pipe-litbind"), "LEFT-INPUT")

    def test_self_scrutinee_case_preserved(self) -> None:
        self.assertEqual(self.out.get("selfscrut-peep-kind"), "CASE")
        self.assertEqual(self.out.get("selfscrut-pipe"), "LEFT-INPUT")

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


if __name__ == "__main__":
    unittest.main()
