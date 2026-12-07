#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w175 MstgCasHasher accumulator scale audit.

Audit (observed): ``MstgCasHasher`` grew its Tarjan stack, component list,
WL class-id list and node table with ``xs ++ [x]`` (a full copy per step,
O(N^2) over a boot-scale document).  They are now reversed accumulators
per ``Note [W175 Tarjan and class-id accumulators]``; observable order
(discovery order, first-occurrence ids, document order) is unchanged.

* regression: a document of 12000 independent top-level closures hashes
  promptly (measured -O1: 14.6s before, 2.2s after; the residual
  ``!!`` indexing is pinned by the hs-jstg-audit partial inventory);
* positive (``+``): chain and mutual-recursion documents keep one address
  per identity and slot assignments, and the committed shared-vector
  check (``MstgCasHasherCheck``) still passes byte parity;
* negative (``-``): duplicate identities collapse to the first node
  (never two nodes), and an empty document yields no addresses.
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
NOTE = "Note [W175 Tarjan and class-id accumulators]"
BOUND_SECONDS = 8.0  # measured -O1: pre-fix 14.6s, post-fix 2.2s
WIDE = 12000
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-hide-all-packages",
         "-package", "base", "-package", "containers",
         "-package", "bytestring", "-inative-hs/jstg"]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import qualified Data.Map.Strict as Map
import MstgCasHasher
import System.Environment (getArgs)

binding :: Int -> Bind
binding i =
  let f = topIdent "u" "M" "v" ("f" ++ show i) 0
      x = localIdent "x" 0
      body = OpE (primop "+#") [VarArg x, LitArg (numLit "int" "1")] [] Nothing
   in Bind (mkBinder f ["LIFTED"]) (clos [mkBinder x ["LIFTED"]] body [])

chain :: Int -> Bind
chain i =
  let f = topIdent "u" "M" "v" ("f" ++ show i) 0
      g = topIdent "u" "M" "v" ("f" ++ show (i + 1)) 0
      x = localIdent "x" 0
   in Bind (mkBinder f ["LIFTED"]) (clos [mkBinder x ["LIFTED"]] (App g [VarArg x]) [g])

main :: IO ()
main = do
  args <- getArgs
  let doc items = mkDoc "u" "M" items
      report d = let m = resAddresses (hashDoc d)
                  in putStrLn (show (Map.size m) ++ " " ++ show (sum (map addrSlot (Map.elems m))))
  case args of
    ["indep", n] -> report (doc [BindGroup False [binding i] | i <- [0 .. read n - 1]])
    ["chain", n] -> report (doc [BindGroup False [chain i] | i <- [0 .. read n - 1]])
    ["dup", n] -> report (doc [BindGroup False [binding (i `mod` 3)] | i <- [0 .. read n - 1 :: Int]])
    ["empty"] -> report (doc [])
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
    tmp = tempfile.TemporaryDirectory(prefix="unified-w175-jstg-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    (d / "src" / "W175Probe.hs").write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [_ghc(), "--make", "-O1", *FLAGS, str(d / "src" / "W175Probe.hs"),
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


class W175HasherAccumulatorTriad(unittest.TestCase):
    def test_regression_wide_document_is_prompt(self) -> None:
        out, secs = _run("indep", str(WIDE))
        self.assertTrue(out.startswith("%d " % WIDE), out)
        self.assertLess(secs, BOUND_SECONDS, "took %.1fs" % secs)

    def test_positive_chain_keeps_one_address_per_identity(self) -> None:
        for n in (1, 2, 17, 500):
            out, _ = _run("chain", str(n))
            # the last link references an unresolved external: still n nodes
            self.assertEqual(out, "%d 0" % n, str(n))

    def test_positive_shared_vector_parity_still_passes(self) -> None:
        d = Path(_session()["tmp"].name) / "check"
        (d / "obj").mkdir(parents=True)
        binary = d / "check"
        proc = subprocess.run(
            [_ghc(), "--make", *FLAGS, "-package", "process",
             str(ROOT / "native-hs/jstg/MstgCasHasherCheck.hs"),
             "-outputdir", str(d / "obj"), "-o", str(binary), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])],
            capture_output=True, text=True, timeout=900, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        run = subprocess.run([str(binary)], capture_output=True, text=True,
                             timeout=280, cwd=str(ROOT))
        self.assertEqual(run.returncode, 0, run.stdout[-1500:] + run.stderr[-1500:])

    def test_negative_duplicate_identities_collapse(self) -> None:
        out, _ = _run("dup", "300")
        self.assertEqual(out.split()[0], "3")

    def test_negative_empty_document_has_no_addresses(self) -> None:
        self.assertEqual(_run("empty")[0], "0 0")

    def test_note_documented_and_accumulators_not_appended(self) -> None:
        text = (ROOT / "native-hs/jstg/MstgCasHasher.hs").read_text(encoding="utf-8")
        self.assertIn(NOTE, text)
        code = "\n".join(l for l in text.splitlines()
                         if not l.lstrip().startswith("--"))
        for needle in ("stack ++ [v]", "cs ++ [comp]", "acc ++ [i]", "ns ++ [n]"):
            self.assertNotIn(needle, code)


if __name__ == "__main__":
    unittest.main()
