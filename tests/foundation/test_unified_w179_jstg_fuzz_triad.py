#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w179 JSTG JSON decoder bounds (INV-QUAL-003).

Audit (observed): ``Jstg.Json.parseJson`` accepted unbounded nesting,
``--5``, unbounded digit runs, lone/reversed UTF-16 surrogate escapes and
raw control characters in strings.  Truncation was already refused.
Fix: ``Note [W179 JSON decoder bounds]`` in ``native-hs/jstg/Jstg/Json.hs``.

* regression: 200000-deep ``[`` nesting is refused (previously parsed or
  exhausted memory), ``--5`` is refused, a lone surrogate is refused;
* positive (``+``): depth 4096 parses, a valid surrogate pair combines to
  one scalar, ordinary numbers/strings keep their value;
* negative (``-``): depth 4097, 5000-digit number, truncations at every
  prefix of a sample document, reversed/lone surrogates, raw newline.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NOTE = "Note [W179 JSON decoder bounds]"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-hide-all-packages",
         "-package", "base", "-inative-hs/jstg"]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import Jstg.Json
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import System.Environment (getArgs)

main :: IO ()
main = do
  [path] <- getArgs
  text <- withFile path ReadMode (\\h -> hSetEncoding h utf8 >> hGetContents' h)
  putStrLn (case parseJson text of
    Left e -> "ERR " ++ e
    Right v -> "OK " ++ take 80 (show v))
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
    tmp = tempfile.TemporaryDirectory(prefix="unified-w179-json-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    (d / "src" / "Probe.hs").write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [_ghc(), "--make", "-O1", *FLAGS, str(d / "src" / "Probe.hs"),
         "-outputdir", str(d / "obj"), "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    _S.update(bin=str(binary), tmp=tmp, dir=d)
    return _S


def parse(text: str) -> str:
    s = _session()
    f = s["dir"] / "in.json"
    f.write_text(text, encoding="utf-8")
    proc = subprocess.run([s["bin"], str(f)], capture_output=True, text=True,
                          timeout=120)
    assert proc.returncode == 0, proc.stderr[-2000:]
    return proc.stdout.strip()


class JstgJsonFuzzTriad(unittest.TestCase):
    def test_note_present(self) -> None:
        text = (ROOT / "native-hs/jstg/Jstg/Json.hs").read_text()
        self.assertIn(NOTE, text)

    # regression
    def test_regression_deep_nesting_refused(self) -> None:
        self.assertIn("too deep", parse("[" * 200000))

    def test_regression_double_minus(self) -> None:
        self.assertTrue(parse("--5").startswith("ERR"))

    def test_regression_lone_surrogate(self) -> None:
        self.assertIn("surrogate", parse('"\\ud83d"'))

    # positive
    def test_pos_depth_at_limit(self) -> None:
        self.assertTrue(parse("[" * 4096 + "]" * 4096).startswith("OK"))

    def test_pos_surrogate_pair(self) -> None:
        self.assertEqual(parse('"\\ud83d\\ude00"'), 'OK JStr "\\128512"')

    def test_pos_values(self) -> None:
        self.assertEqual(parse('{"a":[-0,1.5e+3,"x\\n",true,null]}'),
                         'OK JObj [("a",JArr [JNum "-0",JNum "1.5e+3",'
                         'JStr "x\\n",JBool True,JNull])]')

    # negative
    def test_neg_depth_over_limit(self) -> None:
        self.assertIn("too deep", parse("[" * 4097 + "]" * 4097))
        self.assertIn("too deep", parse('{"a":' * 4097 + "1" + "}" * 4097))

    def test_neg_long_number(self) -> None:
        self.assertIn("too long", parse("1" * 5000))
        self.assertTrue(parse("1" * 4096).startswith("OK"))

    def test_neg_truncation_every_prefix(self) -> None:
        doc = '{"a":[1,"x\\u00e9",{"b":null}],"c":-2.5e3}'
        for i in range(len(doc)):
            self.assertTrue(parse(doc[:i]).startswith("ERR"), doc[:i])
        self.assertTrue(parse(doc).startswith("OK"))

    def test_neg_surrogates_and_control(self) -> None:
        self.assertTrue(parse('"\\ude00"').startswith("ERR"))
        self.assertTrue(parse('"\\ud83d\\u0041"').startswith("ERR"))
        self.assertTrue(parse('"a\nb"').startswith("ERR"))
        self.assertTrue(parse('"\\u12"').startswith("ERR"))


if __name__ == "__main__":
    unittest.main()
