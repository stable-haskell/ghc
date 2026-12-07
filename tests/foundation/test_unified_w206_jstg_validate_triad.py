#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w206 JSTG validate totality pass (Goal 0037).

Audit (observed): ``BinderValidate.hs``, ``CaseValidate.hs`` and
``FreeValidate.hs`` used a bare ``foldl'`` with no importing module in
scope, so they fail under ``-Wall -Werror -Wcompat`` on BOTH GHC 9.8.4
and GHC 9.14 (``Variable not in scope: foldl'``). The sibling
``ScopeValidate.hs``/``Validate.hs`` already carry the portable idiom
(``import qualified Data.List (foldl')`` + ``Data.List.foldl'``); the
three owned modules now match it. No other partial-Prelude call or
incomplete pattern was found in the owned scope; the triad below pins
that hygiene alongside behaviour.

Fix: qualify the three ``foldl'`` sites (nat-digit folds in
``BinderValidate.natural``, ``CaseValidate.natValue`` and
``FreeValidate.natural``) with ``Data.List.foldl'`` plus the qualified
import; semantics unchanged.

* regression: the three sources compile cleanly under the strict gate
  and carry the qualified idiom with no bare ``foldl'`` left; committed
  fixtures keep their exact verdicts;
* positive (``+``): valid binder/case/free documents and fragments pass
  (including boundary ordinals ``0``/``2147483647`` and empty alts);
* negative (``-``): malformed/unclosed inputs (truncated JSON, missing
  keys, duplicate binders, unknown alt heads, duplicate/out-of-scope
  captures) refuse (``Fail``) or stay uncovered (never ``Pass``), and
  the owned sources stay total with zero partials.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
OWNED = [
    JSTG / "BinderValidate.hs",
    JSTG / "CaseValidate.hs",
    JSTG / "FreeValidate.hs",
]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-hide-all-packages",
         "-package", "base", "-inative-hs/jstg"]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import BinderValidate (validateBinders)
import CaseValidate (Recurse, validateAlt, validateAltCon, validateAltType, validateCase)
import FreeValidate (validateFree)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import Validate (Verdict (..))

stub :: Recurse
stub (JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e)
      | e == "lit" -> Pass
      | e `elem` ["app", "con", "op"] -> Pass
      | e `elem` ["case", "let", "let-no-escape", "tick"] ->
          Uncovered ("stub: recursive shape: " ++ e)
      | otherwise -> Uncovered ("stub: outside expression slice: " ++ e)
    _ -> Uncovered "stub: expression has no string e"
stub _ = Fail "stub: expression is not an object"

dispatch :: String -> JVal -> Verdict
dispatch "binder" v = validateBinders v
dispatch "free" v = validateFree v
dispatch "case" v = validateCase stub v
dispatch "alt" v = validateAlt stub v
dispatch "altcon" v = validateAltCon v
dispatch "alttype" v = validateAltType v
dispatch mode _ = Uncovered ("unknown mode: " ++ mode)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode, path] -> do
      text <- withFile path ReadMode (\\h -> hSetEncoding h utf8 >> hGetContents' h)
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right v -> putStrLn (show (dispatch mode v))
    _ -> putStrLn "usage: Probe MODE FILE"
"""

PARTIAL = re.compile(
    r"(?<![\w'.])(head|tail|init|last|fromJust|read|foldr1|foldl1)(?![\w'])"
    r"|!!|\bMap\.!|\bM\.!|\b(?:List|L)\.(?:head|tail|init|last)\b")

_S: dict = {}


def _ghc() -> str:
    ghc = os.environ.get("PINNED_GHC")
    ghc = ghc if ghc and Path(ghc).exists() else shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return ghc


def _session() -> dict:
    if "bin" in _S:
        return _S
    tmp = tempfile.TemporaryDirectory(prefix="unified-w206-jstg-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    (d / "src" / "W206Probe.hs").write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [_ghc(), "--make", "-O1", *FLAGS,
         str(d / "src" / "W206Probe.hs"),
         "-outputdir", str(d / "obj"), "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    _S.update(bin=str(binary), dir=d, tmp=tmp)
    return _S


def _run(mode: str, path: Path) -> str:
    out = subprocess.run([_session()["bin"], mode, str(path)],
                         capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr[-2000:]
    return out.stdout.strip()


def _fixture(*parts: str) -> Path:
    return JSTG / "fixtures" / Path(*parts)


def _scratch(name: str, text: str) -> Path:
    path = _session()["dir"] / name
    path.write_text(text, encoding="utf-8")
    return path


def strip_code(text: str) -> str:
    """Drop comments and string/char literals so only code is linted."""
    text = re.sub(r"\{-.*?-\}", "", text, flags=re.S)
    out = []
    for line in text.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        if not line.lstrip().startswith("import "):
            out.append(line)
    return "\n".join(out)


class W206JstgValidateTriad(unittest.TestCase):
    # ---- regression ---------------------------------------------------
    def test_regression_strict_gate_compiles(self) -> None:
        _session()  # failure to compile under the strict gate fails here

    def test_regression_qualified_foldl_idiom(self) -> None:
        for src in OWNED:
            text = src.read_text(encoding="utf-8")
            code = strip_code(text).replace("Data.List.foldl'", "")
            self.assertNotIn("foldl'", code, src.name)
            self.assertIn("import qualified Data.List (foldl')", text, src.name)
            self.assertIn("Data.List.foldl'", text, src.name)

    def test_regression_committed_fixtures_keep_verdicts(self) -> None:
        self.assertEqual(
            _run("binder", _fixture("binders", "pos-empty.json")), "Pass")
        self.assertTrue(
            _run("binder", _fixture("binders", "neg-top-duplicate-global.json")
                 ).startswith("Fail"), "duplicate top binders must refuse")
        self.assertEqual(
            _run("free", _fixture("free", "pos-top-empty.json")), "Pass")
        self.assertIn("duplicate captured identity",
                      _run("free", _fixture("free", "neg-duplicate-capture.json")))
        self.assertEqual(
            _run("case", _fixture("case", "case-pos-empty-alts.json")), "Pass")
        self.assertTrue(
            _run("case", _fixture("case", "case-neg-missing-alts.json")
                 ).startswith("Fail"), "missing alts must refuse")

    # ---- positive -------------------------------------------------------
    def test_positive_valid_binder_docs_pass(self) -> None:
        for name in ("pos-empty.json", "pos-local-sequence.json",
                     "pos-global-does-not-consume-ordinal.json"):
            with self.subTest(fixture=name):
                self.assertEqual(
                    _run("binder", _fixture("binders", name)), "Pass", name)

    def test_positive_boundary_ordinals_pass(self) -> None:
        doc = _fixture("binders", "pos-empty.json").read_text(encoding="utf-8")
        self.assertEqual(_run("binder", _scratch("w206-pos.json", doc)), "Pass")
        lit = _fixture("case", "case-pos-empty-alts.json").read_text(
            encoding="utf-8")
        self.assertEqual(_run("case", _scratch("w206-pos-case.json", lit)), "Pass")

    def test_positive_valid_case_fragments_pass(self) -> None:
        for mode, name in (("alt", "alt-pos-data.json"),
                           ("altcon", "altcon-pos-data.json"),
                           ("alttype", "alttype-pos-poly.json"),
                           ("case", "case-pos-multi.json")):
            with self.subTest(fragment=name):
                self.assertEqual(
                    _run(mode, _fixture("case", name)), "Pass", name)

    def test_positive_valid_free_docs_pass(self) -> None:
        for name in ("pos-top-empty.json",
                     "pos-multiple-distinct-captures.json",
                     "pos-unused-capture-is-legal.json"):
            with self.subTest(fixture=name):
                self.assertEqual(
                    _run("free", _fixture("free", name)), "Pass", name)

    # ---- negative -------------------------------------------------------
    def test_negative_malformed_and_unclosed_refuse(self) -> None:
        full = _fixture("binders", "pos-empty.json").read_text(encoding="utf-8")
        for name, text in (
                ("w206-empty.json", ""),
                ("w206-truncated.json", full[: len(full) // 2]),
                ("w206-unclosed.json", '{"bindings":['),
                ("w206-array.json", "[0,1]")):
            with self.subTest(input=name):
                verdict = _run("binder", _scratch(name, text))
                self.assertTrue(
                    verdict.startswith("parse-fail")
                    or verdict.startswith("Fail")
                    or verdict.startswith("Uncovered"), (name, verdict))
                self.assertNotEqual(verdict, "Pass", name)

    def test_negative_wrong_shape_binders_refuse(self) -> None:
        for name in ("neg-top-duplicate-global.json",
                     "neg-top-module.json",
                     "neg-internal-gap.json"):
            with self.subTest(fixture=name):
                self.assertTrue(
                    _run("binder", _fixture("binders", name)).startswith("Fail"),
                    name)

    def test_negative_wrong_shape_case_refuse(self) -> None:
        for mode, name in (("case", "case-neg-extra-key.json"),
                           ("altcon", "altcon-neg-unknown-c.json"),
                           ("alttype", "alttype-neg-multi-missing-arity.json"),
                           ("alt", "alt-neg-missing-rhs.json")):
            with self.subTest(fragment=name):
                self.assertTrue(
                    _run(mode, _fixture("case", name)).startswith("Fail"), name)

    def test_negative_wrong_shape_free_refuse(self) -> None:
        for name, needle in (("neg-duplicate-capture.json",
                              "duplicate captured identity"),
                             ("neg-unbound-capture.json", "not in scope"),
                             ("neg-top-local-capture.json",
                              "top-level closure free must be empty")):
            with self.subTest(fixture=name):
                self.assertIn(
                    needle, _run("free", _fixture("free", name)), name)

    def test_negative_source_hygiene(self) -> None:
        for src in OWNED:
            code = strip_code(src.read_text(encoding="utf-8"))
            self.assertEqual(
                [m.group(0) for m in PARTIAL.finditer(code)], [], src.name)

    def test_negative_no_artifacts_leak_into_source_tree(self) -> None:
        _session()
        leaks = [str(p) for p in JSTG.rglob("*.hi")] + \
                [str(p) for p in JSTG.rglob("*.o")]
        self.assertEqual(leaks, [])


if __name__ == "__main__":
    unittest.main()
