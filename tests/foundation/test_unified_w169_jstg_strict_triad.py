#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w169 JSTG strict-audit fix.

Audit (observed): ``native-hs/jstg`` validator/lowerer modules
(``SchemaValidate``, ``TickValidate``, ``CanonicalValidate``, ``Lowerer``,
``Validate``, ``LiteralValidate``, ...) compile clean under ``-Wall
-Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates
-Widentities -Wredundant-constraints`` on the pinned GHC 9.14.  The audit
found one remaining document-scale quadratic family: five modules
(``HeaderValidate``, ``LiteralValidate``, ``MetadataValidate``,
``TableValidate`` and ``SchemaValidate.boundedFuel``) probed every JSON
object's key list with ``length ks == length (nub ks)``.  They now share
``Validate.hasDuplicateKeys`` (sort + adjacent pass) per
``Note [W169 strict key-scan scale]``.  Verdicts and needles are unchanged.

* regression: an object with 60000 distinct keys is refused promptly by
  each validator (the ``nub`` form needs minutes), and a duplicate placed
  at the very end is still named;
* positive (``+``): a committed positive fixture passes the four probed
  validators; small distinct-key objects keep their pre-fix verdicts;
* negative (``-``): duplicate keys (adjacent and far apart) refuse with
  the historical needles; no ``nub`` survives in the five sites.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
FIX = JSTG / "fixtures"
# One committed passing fixture per probed validator.
POSITIVE = {
    "header": FIX / "header-native" / "pos-baseline.json",
    "literal": FIX / "literals" / "pos-arg-app.json",
    "metadata": FIX / "metadata" / "pos-captured-pos.C3Clos-O1.json",
    "tables": FIX / "tables" / "pos-canonical-constructor-json-order.json",
}
NOTE = "Note [W169 strict key-scan scale]"
SITES = ["HeaderValidate.hs", "LiteralValidate.hs", "MetadataValidate.hs",
         "TableValidate.hs", "SchemaValidate.hs"]
MODES = ["header", "literal", "metadata", "tables"]
WIDE = 60000
BOUND_SECONDS = 20.0

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import HeaderValidate (validateHeader)
import Jstg.Json (parseJson)
import LiteralValidate (validateLiterals)
import MetadataValidate (validateMetadata)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import TableValidate (validateTables)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode, path] -> do
      text <- withFile path ReadMode (\\h -> hSetEncoding h utf8 >> hGetContents' h)
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right v -> putStrLn (case mode of
          "header" -> show (validateHeader v)
          "literal" -> show (validateLiterals v)
          "metadata" -> show (validateMetadata v)
          _ -> show (validateTables v))
    _ -> putStrLn "usage: Probe MODE FILE"
"""

_S: dict = {}


def _session() -> dict:
    if "bin" in _S:
        return _S
    ghc = os.environ.get("PINNED_GHC")
    ghc = ghc if ghc and Path(ghc).exists() else shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    tmp = tempfile.TemporaryDirectory(prefix="unified-w169-strict-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    src = d / "src" / "W169Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [ghc, "--make", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages", "-package", "base", "-inative-hs/jstg",
         str(src), "-outputdir", str(d / "obj"), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    _S.update(bin=str(binary), dir=d, tmp=tmp)
    return _S


def _doc(name: str, text: str) -> str:
    path = _session()["dir"] / name
    path.write_text(text, encoding="utf-8")
    return str(path)


def _run(mode: str, path: str) -> tuple[str, float]:
    start = time.monotonic()
    proc = subprocess.run([_session()["bin"], mode, path],
                          capture_output=True, text=True, timeout=280)
    assert proc.returncode == 0, proc.stderr[-2000:]
    return proc.stdout.strip(), time.monotonic() - start


def _object(keys: list[str]) -> str:
    return "{" + ",".join('"%s":0' % k for k in keys) + "}"


class W169StrictKeyScanTriad(unittest.TestCase):
    def test_regression_wide_object_is_prompt(self) -> None:
        path = _doc("wide.json", _object(["k%06d" % i for i in range(WIDE)]))
        for mode in MODES:
            out, secs = _run(mode, path)
            self.assertFalse(out == "Pass", mode)
            self.assertNotIn("duplicate", out, mode)
            self.assertLess(secs, BOUND_SECONDS, "%s took %.1fs" % (mode, secs))

    def test_regression_far_duplicate_still_named(self) -> None:
        keys = ["k%06d" % i for i in range(WIDE)] + ["k000000"]
        path = _doc("wide-dup.json", _object(keys))
        for mode in MODES:
            out, secs = _run(mode, path)
            self.assertIn("duplicate", out, mode)
            self.assertLess(secs, BOUND_SECONDS, "%s took %.1fs" % (mode, secs))

    def test_positive_real_document_passes(self) -> None:
        for mode in MODES:
            out, _ = _run(mode, str(POSITIVE[mode]))
            self.assertEqual(out, "Pass", mode)

    def test_positive_small_distinct_objects_keep_verdict(self) -> None:
        path = _doc("small.json", _object(["a", "b", "c"]))
        for mode in MODES:
            out, _ = _run(mode, path)
            self.assertNotIn("duplicate", out, mode)
            self.assertNotEqual(out, "Pass", mode)

    def test_negative_adjacent_and_far_duplicates_refuse(self) -> None:
        for name, keys in (("adj", ["a", "a", "b"]), ("far", ["a", "b", "c", "a"])):
            path = _doc("dup-%s.json" % name, _object(keys))
            for mode in MODES:
                out, _ = _run(mode, path)
                self.assertIn("duplicate", out, "%s/%s" % (mode, name))

    def test_negative_no_nub_key_scan_and_note_linked(self) -> None:
        for name in SITES:
            text = (JSTG / name).read_text(encoding="utf-8")
            code = "\n".join(l for l in text.splitlines()
                             if not l.lstrip().startswith("--"))
            if name in ("SchemaValidate.hs",):
                self.assertNotIn("length fields /= length (nub", code, name)
            else:
                self.assertNotRegex(code, r"length \(nub \(map fst", name)
            self.assertIn("hasDuplicateKeys", code, name)
        validate = (JSTG / "Validate.hs").read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(re.escape(NOTE) + r"\n", validate)), 1)


if __name__ == "__main__":
    unittest.main()
