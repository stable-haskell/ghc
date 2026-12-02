# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the LLVM codegen audit (``native-hs/llvm/``).

Audit of ``native-hs/llvm/*.hs`` (excluding ``LlvmPhaseB*``, which belongs
to another lane) found four missing lower-bound guards: three in
``LlvmCastEliminator.hs`` (``valTypeOf``, the ``IExtractValue`` descent
helper, and ``blockTypes``' resolver accepted a negative index because
their guards only checked the upper bound, so ``Prelude.!!`` threw
``negative index`` on adversarial bitcode-derived values) and one
unguarded ``ValArg`` index in ``LlvmBitcodeWriter.hs`` ``emitFunction``
``resTy``. The scoped lint also reported one ``note-dangling`` finding
(``See Note [Prune Keeps Twin-Spelled Constructor Uses]``); its
definition lives in ``native-hs/mstg/StgMultiTargetPipeline.hs``, so it
is a scoping artifact of linting ``llvm/`` alone, not a real defect.

* regression: the four ``>= 0`` lower-bound guards are present in the
  exact repaired form. Each assertion fails on the pre-fix source.
* positive (+): valid boundary indices still resolve (``[1]`` on a
  2-field struct yields the second field; ``[]``/valid-arg paths are
  unchanged) and the touched modules compile ``-Wall -Werror`` clean.
* negative (-): a negative ``IExtractValue`` index is refused
  deterministically (no ``Prelude.!!`` crash, exit 0), every ``See
  Note`` reference in the owned scope resolves to a definition
  somewhere under ``native-hs/``, and no ``< length``-only index guard
  remains in the repaired files.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
SCRIPTS = ROOT / "scripts"

OWNED = sorted(
    p for p in LLVM.glob("*.hs") if not p.name.startswith("LlvmPhaseB")
)

CASTELIM = LLVM / "LlvmCastEliminator.hs"
WRITER = LLVM / "LlvmBitcodeWriter.hs"


def _load_lint():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", SCRIPTS / "lint_ghc_quality.py"
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules["lint_ghc_quality"] = mod
    spec.loader.exec_module(mod)
    return mod


def _ghc():
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


PROBE = """\
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where

import Control.Exception (SomeException, try, evaluate)
import LlvmBitcodeAst
import LlvmCastEliminator (instResultTypeOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

structTy :: LlvmType
structTy = TyStruct False [TyInt 32, TyInt 64]

resolver :: LlvmValue -> Maybe LlvmType
resolver _ = Just structTy

main :: IO ()
main = do
  neg <- try (evaluate (length (show (instResultTypeOf resolver
    (IExtractValue (ValTmp 0) [-1])))))
    :: IO (Either SomeException Int)
  case neg of
    Left err -> do
      hPutStrLn stderr ("NEG-INDEX CRASH: " ++ show err)
      exitFailure
    Right _ -> putStrLn "neg-index: no crash"
  let got = instResultTypeOf resolver (IExtractValue (ValTmp 0) [1])
  case got of
    Just (TyInt 64) -> putStrLn "valid-index: Just (TyInt 64)"
    other -> do
      hPutStrLn stderr ("VALID-INDEX WRONG: " ++ show other)
      exitFailure
  putStrLn "PROBE-OK"
"""


def _run_probe() -> subprocess.CompletedProcess:
    """Compile and run the negative/valid index probe; needs GHC."""
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
    with tempfile.TemporaryDirectory() as tmp:
        tmpdir = Path(tmp)
        src = tmpdir / "ProbeMain.hs"
        src.write_text(PROBE, encoding="utf-8")
        objdir = tmpdir / "obj"
        objdir.mkdir()
        binary = tmpdir / "probe"
        build = subprocess.run(
            [
                ghc, "--make", "-j2", "-O0",
                "-inative-hs/llvm", str(src),
                "-outputdir", str(objdir), "-o", str(binary),
            ],
            capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        )
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + build.stdout + build.stderr
            )
        return subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=120
        )


class RegressionGuardsTest(unittest.TestCase):
    def test_casteliminator_valtype_guard(self):
        text = CASTELIM.read_text(encoding="utf-8")
        self.assertIn(
            "| i >= 0 && i < length argTys -> Just (argTys !! i)", text
        )

    def test_casteliminator_descend_guard(self):
        text = CASTELIM.read_text(encoding="utf-8")
        self.assertIn(
            "| k >= 0 && k < length ts = descend ks (ts !! k)", text
        )

    def test_casteliminator_blocktypes_guard(self):
        text = CASTELIM.read_text(encoding="utf-8")
        self.assertIn(
            "| n >= 0 && n < length argTys = Just (argTys !! n)", text
        )

    def test_writer_encodearg_guard(self):
        text = WRITER.read_text(encoding="utf-8")
        self.assertIn(
            "| i >= 0 && i < length ps = [encSingle (ps !! i) a]", text
        )

    def test_writer_resqty_guard(self):
        text = WRITER.read_text(encoding="utf-8")
        self.assertIn(
            "| j >= 0 && j < length (feArgTypes fe2) -> feArgTypes fe2 !! j",
            text,
        )
        self.assertIn("result-type argument index out of range", text)


class PositiveBehaviorTest(unittest.TestCase):
    def test_valid_index_still_resolves(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("valid-index: Just (TyInt 64)", proc.stdout)
        self.assertIn("PROBE-OK", proc.stdout)

    def test_touched_modules_wall_werror_clean(self):
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir()
            for target in (CASTELIM, WRITER):
                proc = subprocess.run(
                    [
                        ghc, "--make", "-j2", "-fno-code",
                        "-Wall", "-Werror",
                        "-inative-hs/llvm", "-inative-hs/jstg",
                        str(target), "-outputdir", str(objdir),
                    ],
                    capture_output=True, text=True, timeout=280,
                    cwd=str(ROOT),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    target.name + " not -Wall -Werror clean:\n"
                    + proc.stdout + proc.stderr,
                )


class NegativeRefusalTest(unittest.TestCase):
    def test_negative_index_no_crash(self):
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("neg-index: no crash", proc.stdout)
        self.assertNotIn("NEG-INDEX CRASH", proc.stderr)

    def test_no_upper_bound_only_guards_remain(self):
        for path in (CASTELIM, WRITER):
            for lineno, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), start=1
            ):
                stripped = line.strip()
                if "!!" in line and re.search(
                    r"\|\s*[a-z]+\s*<\s*length", stripped
                ):
                    self.assertIn(
                        ">= 0", stripped,
                        "%s:%d upper-bound-only guard: %s"
                        % (path.name, lineno, stripped),
                    )

    def test_owned_note_refs_resolve_repo_wide(self):
        lint = _load_lint()
        findings, _ = lint.lint_roots(
            [LLVM, ROOT / "native-hs" / "mstg"]
        )
        owned_names = {p.name for p in OWNED}
        dangling = [
            f for f in findings
            if f["rule"] == "note-dangling"
            and Path(f["path"]).name in owned_names
        ]
        self.assertEqual(dangling, [])


if __name__ == "__main__":
    unittest.main()
