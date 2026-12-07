#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w179 jstg linearization audit.

Audit (observed): after the w175 MstgCasHasher fix, ``native-hs/jstg``
still had O(n^2) walks: ``Jstg.Model.collectPrimops`` de-duplicated with
``Data.List.nub``, and ``Jstg.SrcLocRewrite`` used ``nub`` over the
SrcLoc needs / unpack targets / users and probed the minted-name
``taken`` list with ``elem`` per candidate.  ``Validate.hs`` already
uses the w163/w169 sort-based scans; ``TypeCheck.hs`` and ``Normalize.hs``
do not exist in this tree, so there was nothing to change there.  The
fix is ``Note [W179 primop collection scale]`` (Model) and
``Note [W179 order-preserving nub and taken-key set]`` (SrcLocRewrite).

* regression: a binding with 30000 distinct primop nodes reads promptly
  (``nub`` form: see BOUND_SECONDS comment for the measured split);
* positive (``+``): first-occurrence traversal order and de-duplication
  are preserved, and the committed ``Validate``/``Lowerer`` checks pass;
* negative (``-``): an empty/non-primop body yields no primops, and a
  malformed ``op`` node is skipped rather than collected.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NOTE_MODEL = "Note [W179 primop collection scale]"
NOTE_SRCLOC = "Note [W179 order-preserving nub and taken-key set]"
WIDE = 30000
BOUND_SECONDS = 4.0  # measured -O1: nub 18.7s, Set-based < 1s
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-hide-all-packages",
         "-package", "base", "-package", "containers",
         "-package", "bytestring", "-inative-hs/jstg"]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import Jstg.Json (JVal (..))
import Jstg.Model
import System.Environment (getArgs)

opNode :: String -> JVal
opNode n = JObj [("e", JStr "op"), ("op", JObj [("k", JStr "primop"), ("name", JStr n)])]

doc :: JVal -> JVal
doc body = JObj
  [ ("format", JStr "jstg"), ("version", JStr "2.2-draft")
  , ("module", JObj [("name", JStr "M"), ("unit", JStr "u")])
  , ("opt", JStr "O1")
  , ("bindings", JArr [JObj
      [ ("kind", JStr "bind")
      , ("binds", JArr [JObj
          [ ("binder", JObj [("exported", JBool True), ("id", JObj [("name", JStr "f")]), ("reps", JArr [])])
          , ("rhs", JObj [("kind", JStr "closure"), ("args", JArr []), ("body", JObj [("e", JStr "let"), ("xs", body)])])
          ]])]])
  ]

report :: JVal -> IO ()
report body = case readDoc (doc body) of
  Left err -> putStrLn ("ERR " ++ err)
  Right d -> mapM_ (\\b -> putStrLn (show (length (bindPrimops b)) ++ " " ++ unwords (take 6 (bindPrimops b)))) (docBinds d)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["wide", n] -> report (JArr [opNode ("p" ++ show i) | i <- [0 .. read n - 1 :: Int]])
    ["dup", n] -> report (JArr [opNode ("p" ++ show (i `mod` 3)) | i <- [0 .. read n - 1 :: Int]])
    ["order"] -> report (JArr (map opNode ["c", "a", "c", "b", "a"]))
    ["empty"] -> report (JArr [])
    ["malformed"] -> report (JArr [JObj [("e", JStr "op"), ("op", JObj [("k", JStr "other"), ("name", JStr "x")])],
                                   JObj [("e", JStr "op"), ("op", JStr "nope")]])
    _ -> putStrLn "usage"
"""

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
    tmp = tempfile.TemporaryDirectory(prefix="unified-w179-jstg-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    (d / "src" / "W179Probe.hs").write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [_ghc(), "--make", "-O1", *FLAGS, str(d / "src" / "W179Probe.hs"),
         "-outputdir", str(d / "obj"), "-o", str(binary), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    _S.update(bin=str(binary), tmp=tmp)
    return _S


def _run(*args: str) -> tuple[str, float]:
    start = time.monotonic()
    proc = subprocess.run([_session()["bin"], *args], capture_output=True,
                          text=True, timeout=280)
    assert proc.returncode == 0, proc.stderr[-2000:]
    return proc.stdout.strip(), time.monotonic() - start


def _check_binary(name: str) -> subprocess.CompletedProcess:
    d = Path(_session()["tmp"].name) / ("chk-" + name)
    (d / "obj").mkdir(parents=True, exist_ok=True)
    binary = d / name
    proc = subprocess.run(
        [_ghc(), "--make", *FLAGS, "-package", "process",
         str(ROOT / "native-hs/jstg" / (name + ".hs")),
         "-outputdir", str(d / "obj"), "-o", str(binary), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    return subprocess.run([str(binary)], capture_output=True, text=True,
                          timeout=280, cwd=str(ROOT))


class W179JstgLinearTriad(unittest.TestCase):
    def test_regression_wide_primop_set_is_prompt(self) -> None:
        out, secs = _run("wide", str(WIDE))
        self.assertTrue(out.startswith("%d " % WIDE), out)
        self.assertLess(secs, BOUND_SECONDS, "took %.1fs" % secs)

    def test_positive_dedup_keeps_first_occurrence_order(self) -> None:
        self.assertEqual(_run("order")[0], "3 c a b")
        self.assertEqual(_run("dup", "5000")[0], "3 p0 p1 p2")

    def test_positive_committed_checks_still_pass(self) -> None:
        for name in ("ValidateCheck", "LowererCheck"):
            run = _check_binary(name)
            self.assertEqual(run.returncode, 0,
                             name + run.stdout[-1500:] + run.stderr[-1500:])

    def test_negative_empty_body_has_no_primops(self) -> None:
        self.assertEqual(_run("empty")[0], "0")

    def test_negative_malformed_op_nodes_are_not_collected(self) -> None:
        self.assertEqual(_run("malformed")[0], "0")

    def test_notes_documented_and_nub_removed(self) -> None:
        model = (ROOT / "native-hs/jstg/Jstg/Model.hs").read_text(encoding="utf-8")
        srcloc = (ROOT / "native-hs/jstg/Jstg/SrcLocRewrite.hs").read_text(encoding="utf-8")
        self.assertIn(NOTE_MODEL, model)
        self.assertIn(NOTE_SRCLOC, srcloc)
        for text in (model, srcloc):
            code = "\n".join(l for l in text.splitlines()
                             if not l.lstrip().startswith("--"))
            self.assertNotIn("nub (", code.replace("ordNub", "").replace("ordNubStrings", ""))
        self.assertNotIn("`elem` taken", srcloc)


if __name__ == "__main__":
    unittest.main()
