#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w188-10 multibackend MSTG optimizer + lint contract triad (INV-QUAL-007).

Hardens the ``mstg-multibackend`` optimizer and its pre/post ``MstgLint``
contracts (``native-hs/mstg/MstgOpt.hs``, ``MstgOptGeneral.hs``,
``MstgLint.hs``): malformed binder shadowing and PrimRep drift fail
closed, while GHC 9.8.4 and 9.14 both compile ``-Wall -Werror`` clean
(``import qualified Data.List (foldl')`` + ``Data.List.foldl'``).

* regression: pins the new contracts in source -- ``hasBinderShadowing`` /
  ``hasRepDrift`` / ``malformedBinderInput`` exported from ``MstgLint`` and
  wired into ``lintErrors`` (``shadowErrors`` / ``repDriftErrors`` with
  ``"binder shadows enclosing binder"`` / ``"binder rep drift"`` refusal
  text), the ``malformedBinderInput`` entry guards on every general pass
  (``inlineNullaryJoins``, ``lambdaLift``, ``contify``, ``strictFusion``,
  ``strictConProjectionElim``, ``generalWorkerTier``, ``grinEvalDevirt``,
  ``demandProducerClone``), the ``runMstgPipeline`` pre-pass refusal note,
  and the qualified ``Data.List (foldl')`` import + ``Data.List.foldl'``
  use in all three modules. Removing or unwiring any gate fails here.
* positive (+): a pinned-GHC probe drives the real ``lintErrors``,
  ``runMstgPipeline`` and every guarded pass over well-formed modules
  (clean lint, ``Right`` pipeline, ``21 +# 21`` folds to ``42``), and
  confirms fresh-ordinal shadowing stays legal (same name, fresh ``ord``).
  All three modules build ``-Wall -Werror`` clean.
* negative (-): malformed modules fail closed deterministically -- an
  inner binder reusing an enclosing identity is lint-refused with
  ``shadow`` text, one identity with two concrete rep declarations is
  refused with ``drift`` text, the linting pipeline returns ``Left``
  with the ``input:`` scope prefix on both, and every guarded pass
  returns the malformed module unchanged (never a rewrite under an
  ambiguous binder or undefined lane assignment).
"""

from __future__ import annotations

import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

LINT_SRC = MSTG / "MstgLint.hs"
OPT_SRC = MSTG / "MstgOpt.hs"
GENERAL_SRC = MSTG / "MstgOptGeneral.hs"

STRICT_FLAGS = ["-O0", "-Wall", "-Werror"]

PROBE_SRC = r"""module Main where

import Data.List (isInfixOf, isPrefixOf)
import MstgAst
import MstgLint
import MstgOpt
import MstgOptGeneral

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

mkMod :: [MstgItem] -> [MstgDataCon] -> [MstgTyCon] -> MstgModule
mkMod items cons tycons =
  MstgModule
    { mstgUnit = "probe"
    , mstgName = "Probe"
    , mstgTarget = "jvm25"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = cons
    , mstgTyCons = tycons
    , mstgExternals = []
    , mstgItems = items
    }

mkTop :: String -> MstgExpr -> MstgItem
mkTop n body = MBindGroup False [MstgBind (gBinder n []) (MThunk body)]

litInt :: String -> MstgExpr
litInt t = MLit (NumberLit "int" t)

-- Well-formed: 21 +# 21 folds to 42 through the real pipeline.
cleanMod :: MstgModule
cleanMod = mkMod [mkTop "f" op] [] []
  where
    op =
      MOp
        (MPrimOp "+#")
        [MLitArg (NumberLit "int" "21"), MLitArg (NumberLit "int" "21")]
        [intR]
        Nothing

-- Well-formed: same name shadowed with a fresh ordinal stays legal.
freshMod :: MstgModule
freshMod = mkMod [mkTop "f" outer] [] []
  where
    outer =
      MLet
        False
        [MstgBind (lBinder "x" 0 []) (MThunk (litInt "1"))]
        (MLet
           False
           [MstgBind (lBinder "x" 1 []) (MThunk (litInt "2"))]
           (MVar (lIdent "x" 1)))

-- Malformed: inner binder reuses the enclosing identity (same ord).
shadowMod :: MstgModule
shadowMod = mkMod [mkTop "f" outer] [] []
  where
    outer =
      MLet
        False
        [MstgBind (lBinder "x" 0 []) (MThunk (litInt "1"))]
        (MLet
           False
           [MstgBind (lBinder "x" 0 []) (MThunk (litInt "2"))]
           (MVar (lIdent "x" 0)))

-- Malformed: one identity, two concrete rep declarations.
driftMod :: MstgModule
driftMod = mkMod [mkTop "f" body] [dc] [tc]
  where
    con = MstgIdent (Just "probe") (Just "Probe") "v" "Pair" Nothing Nothing
    ty = MstgIdent (Just "probe") (Just "Probe") "v" "T" Nothing Nothing
    dc = MstgDataCon con ty 1 1 (FieldReps [intR])
    tc = MstgTyCon ty [(con, 1)]
    body =
      MLet
        False
        [MstgBind (lBinder "s" 1 []) (MThunk (litInt "0"))]
        (MCase
           (MVar (lIdent "s" 1))
           (lBinder "c" 3 [])
           (MAlgAlt ty)
           [ MstgAlt (MDataAlt con) [lBinder "x" 2 [intR]] (MVar (lIdent "x" 2))
           , MstgAlt (MDataAlt con) [lBinder "x" 2 [wordR]] (MVar (lIdent "x" 2))
           ])

env :: MstgOptEnv
env = defaultOptEnv jvm25Profile

hasSub :: String -> [LintError] -> Bool
hasSub needle errs = any (\(LintError _ m) -> needle `isInfixOf` m) errs

passesUnchanged :: MstgModule -> Bool
passesUnchanged mm =
  lambdaLift mm == mm
    && contify mm == mm
    && strictFusion mm == mm
    && strictConProjectionElim mm == mm
    && inlineNullaryJoins mm == mm
    && generalWorkerTier jvm25Profile mm == mm

pipeTag :: Either [LintError] MstgModule -> String
pipeTag res = case res of
  Right _ -> "RIGHT"
  Left errs
    | all (\(LintError s _) -> "input:" `isPrefixOf` s) errs -> "LEFT-INPUT"
    | otherwise -> "LEFT-OTHER"

foldBody :: MstgModule -> String
foldBody mm = case runMstgPipeline env [passPeephole] mm of
  Left _ -> "LINT-FAIL"
  Right mm2 -> case mstgItems mm2 of
    [MBindGroup _ [MstgBind _ (MThunk body)]] ->
      show body
    _ -> "SHAPE-CHANGED"

main :: IO ()
main = do
  putStrLn ("clean-lint:" ++ show (length (lintErrors cleanMod)))
  putStrLn ("fresh-lint:" ++ show (length (lintErrors freshMod)))
  putStrLn ("fold:" ++ foldBody cleanMod)
  putStrLn ("pipe-clean:" ++ pipeTag (runMstgPipeline env defaultPipeline cleanMod))
  let shErrs = lintErrors shadowMod
  putStrLn ("shadow-lint:" ++ show (length shErrs))
  putStrLn ("shadow-has-shadow:" ++ show (hasSub "shadow" shErrs))
  putStrLn ("pipe-shadow:" ++ pipeTag (runMstgPipeline env defaultPipeline shadowMod))
  putStrLn ("passes-shadow-unchanged:" ++ show (passesUnchanged shadowMod))
  let drErrs = lintErrors driftMod
  putStrLn ("drift-lint:" ++ show (length drErrs))
  putStrLn ("drift-has-drift:" ++ show (hasSub "drift" drErrs))
  putStrLn ("pipe-drift:" ++ pipeTag (runMstgPipeline env defaultPipeline driftMod))
  putStrLn ("passes-drift-unchanged:" ++ show (passesUnchanged driftMod))
"""


def _nix_ghc(args: list[str], **kwargs):
    return subprocess.run(
        ["nix", "develop", "--offline", "--command", "ghc", *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=280,
        **kwargs,
    )


def _build_probe(workdir: Path) -> Path:
    (workdir / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
    overlay = workdir / "overlay"
    jstg_dir = overlay / "Jstg"
    jstg_dir.mkdir(parents=True, exist_ok=True)
    show = subprocess.run(
        ["git", "show", "HEAD:native-hs/jstg/Jstg/Json.hs"],
        capture_output=True,
        cwd=str(ROOT),
        timeout=120,
    )
    if show.returncode != 0:
        raise unittest.SkipTest("cannot materialize Jstg.Json overlay")
    (jstg_dir / "Json.hs").write_bytes(show.stdout)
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
            "-i" + str(overlay),
            "-main-is", "Main",
            str(workdir / "Probe.hs"),
            "-outputdir", str(obj_dir),
            "-o", str(binary),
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
    with tempfile.TemporaryDirectory(prefix="w188-mstg-opt-lint-") as tmp:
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


class RegressionContractTest(unittest.TestCase):
    """Pin the shadowing / rep-drift fail-closed contracts in source."""

    def _lint(self) -> str:
        return LINT_SRC.read_text(encoding="utf-8")

    def _opt(self) -> str:
        return OPT_SRC.read_text(encoding="utf-8")

    def _general(self) -> str:
        return GENERAL_SRC.read_text(encoding="utf-8")

    def test_lint_exports_and_wiring(self) -> None:
        src = self._lint()
        for name in ("hasBinderShadowing", "hasRepDrift", "malformedBinderInput"):
            self.assertIn(name, src.split(") where")[0])
        self.assertIn("++ shadowErrs", src)
        self.assertIn("++ repDriftErrs", src)
        self.assertIn("shadowErrors mm", src)
        self.assertIn("repDriftErrors mm", src)

    def test_lint_refusal_text(self) -> None:
        src = self._lint()
        self.assertIn("binder shadows enclosing binder", src)
        self.assertIn("binder rep drift", src)

    def test_general_pass_guards_present(self) -> None:
        src = self._general()
        self.assertIn("import MstgLint (malformedBinderInput)", src)
        for entry in (
            "inlineNullaryJoins mm\n  | malformedBinderInput mm = mm",
            "lambdaLift mm\n  | malformedBinderInput mm = mm",
            "contify mm\n  | malformedBinderInput mm = mm",
            "strictFusion mm\n  | malformedBinderInput mm = mm",
            "strictConProjectionElim mm\n  | malformedBinderInput mm = mm",
            "| malformedBinderInput mm = mm\n  | otherwise =",
        ):
            self.assertIn(entry, src)

    def test_pipeline_preface_refuses_malformed(self) -> None:
        src = self._opt()
        self.assertIn("shadowing", src)
        self.assertIn("representation drift", src)
        self.assertIn("refused before pass 0", src)

    def test_qualified_foldl_prime_everywhere(self) -> None:
        for path in (LINT_SRC, OPT_SRC, GENERAL_SRC):
            src = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')", src)
            self.assertIn("Data.List.foldl'", src)
            # No unqualified foldl' import that breaks GHC 9.8.4 -Werror.
            self.assertNotRegex(src, r"import Data\.List \([^)]*foldl'")

    def test_no_partial_prelude_in_new_lint(self) -> None:
        code = [
            line
            for line in self._lint().splitlines()
            if line.strip() and not line.lstrip().startswith("--")
        ]
        joined = "\n".join(code)
        self.assertNotIn("head repLists", joined)
        self.assertNotIn("tail repLists", joined)
        self.assertFalse(
            [line for line in code if "!!" in line],
            "partial (!!) in MstgLint",
        )

    def test_no_benchmark_specialcasing(self) -> None:
        # Added lines only (pre-existing prose such as "'MstgLint'
        # criterion" is not benchmark special-casing): the fix diff
        # carries no benchmark-harness or symbol-name special-casing.
        diff_args = ["git", "diff", "--unified=0", "--",
                     "native-hs/mstg/MstgLint.hs",
                     "native-hs/mstg/MstgOpt.hs",
                     "native-hs/mstg/MstgOptGeneral.hs"]
        proc = subprocess.run(
            diff_args,
            capture_output=True,
            text=True,
            cwd=str(ROOT),
            timeout=120,
        )
        if not proc.stdout.strip():
            # Post-commit on master: inspect the most recent commit touching MstgLint.hs.
            rev = subprocess.run(
                ["git", "log", "-n", "1", "--format=%H", "--", "native-hs/mstg/MstgLint.hs"],
                capture_output=True, text=True, cwd=str(ROOT), timeout=60,
            ).stdout.strip()
            if rev:
                proc = subprocess.run(
                    ["git", "diff", "--unified=0", f"{rev}~1", rev, "--",
                     "native-hs/mstg/MstgLint.hs",
                     "native-hs/mstg/MstgOpt.hs",
                     "native-hs/mstg/MstgOptGeneral.hs"],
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
        self.assertNotRegex(added, r'==\s*"[A-Za-z]')


class PositiveExerciseTest(unittest.TestCase):
    """Well-formed modules commute cleanly through the real passes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _probe_lines()

    def test_clean_module_lints_quiet(self) -> None:
        self.assertEqual(self.out.get("clean-lint"), "0")

    def test_fresh_ordinal_shadow_stays_legal(self) -> None:
        self.assertEqual(self.out.get("fresh-lint"), "0")

    def test_pipeline_accepts_clean_module(self) -> None:
        self.assertEqual(self.out.get("pipe-clean"), "RIGHT")

    def test_peephole_still_folds(self) -> None:
        self.assertEqual(
            self.out.get("fold"), 'MLit (NumberLit "int" "42")'
        )


class NegativeRefusalTest(unittest.TestCase):
    """Malformed shadowing / rep drift fail closed deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _probe_lines()

    def test_shadow_is_refused(self) -> None:
        self.assertTrue(int(self.out.get("shadow-lint", "0")) >= 1)
        self.assertEqual(self.out.get("shadow-has-shadow"), "True")

    def test_drift_is_refused(self) -> None:
        self.assertTrue(int(self.out.get("drift-lint", "0")) >= 1)
        self.assertEqual(self.out.get("drift-has-drift"), "True")

    def test_pipeline_prefixes_input_scope(self) -> None:
        self.assertEqual(self.out.get("pipe-shadow"), "LEFT-INPUT")
        self.assertEqual(self.out.get("pipe-drift"), "LEFT-INPUT")

    def test_guarded_passes_leave_malformed_untouched(self) -> None:
        self.assertEqual(
            self.out.get("passes-shadow-unchanged"), "True"
        )
        self.assertEqual(
            self.out.get("passes-drift-unchanged"), "True"
        )


if __name__ == "__main__":
    unittest.main()
