#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w179 jstg strict-warnings / totality sweep (INV-QUAL-004).

Audit (observed): every ``native-hs/jstg/**/*.hs`` already compiled under
``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints``, but
partial functions remained: ~70 ``!!`` / ``Map.!`` / ``last`` / ``init``
sites in ``MstgCasHasher`` and ``read`` in ``LiteralValidate`` and
``Jstg.Ast``.  The fix is ``Note [W179 total list and map access]``
(MstgCasHasher) and ``Note [W179 total decimal reading]`` (LiteralValidate).

* regression: no partial function (``head tail init last fromJust read
  !! Map.!  foldr1 foldl1``) is used in any jstg source; the detector is
  itself proven against a synthetic offender;
* positive (``+``): all jstg sources compile clean under the strict flags
  and the committed hasher check (Java-pinned SHA-256 vectors) and the
  literal range corpus verdicts are unchanged;
* negative (``-``): out-of-range / non-code-point literals still fail
  closed, and the detector rejects ``!!``/``read`` offenders.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
NOTE_HASHER = "Note [W179 total list and map access]"
NOTE_LITERAL = "Note [W179 total decimal reading]"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities",
          "-Wredundant-constraints", "-hide-all-packages"]
PACKAGES = ["base", "containers", "bytestring", "directory", "process",
            "filepath", "text", "unix", "time"]

PARTIAL = re.compile(
    r"(?<![\w'.])(head|tail|init|last|fromJust|read|foldr1|foldl1)(?![\w'])"
    r"|!!|\bMap\.!|\bM\.!|\b(?:List|L)\.(?:head|tail|init|last)\b")

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import Jstg.Json (parseJson)
import LiteralValidate (validateLiterals)
import System.Environment (getArgs)
import Validate (Verdict (..))

main :: IO ()
main = getArgs >>= mapM_ one
  where
    one path = do
      raw <- readFile path
      putStrLn $ case parseJson raw of
        Left err -> "parse-error " ++ err
        Right v -> case validateLiterals v of
          Pass -> "pass"
          Fail _ -> "fail"
          Uncovered _ -> "uncovered"
"""

_S: dict = {}


def _ghc() -> str:
    ghc = os.environ.get("PINNED_GHC")
    ghc = ghc if ghc and Path(ghc).exists() else shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return ghc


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


def partial_uses(text: str) -> list[str]:
    return [m.group(0) for m in PARTIAL.finditer(strip_code(text))]


def sources() -> list[Path]:
    return sorted(JSTG.rglob("*.hs"))


def _session() -> dict:
    """Overlay tree: HEAD's native-hs (for sibling modules the sparse
    worktree lacks) with the working-tree jstg sources taking precedence."""
    if "flags" in _S:
        return _S
    tmp = tempfile.TemporaryDirectory(prefix="unified-w179-strict-")
    tree = Path(tmp.name) / "tree"
    tree.mkdir()
    arc = subprocess.run(["git", "archive", "HEAD", "native-hs"], cwd=ROOT,
                         capture_output=True, check=True)
    subprocess.run(["tar", "-x", "-C", str(tree)], input=arc.stdout, check=True)
    dirs = [str(d) for d in sorted((tree / "native-hs").rglob("*"))
            if d.is_dir() and "fixtures" not in d.parts and "stage2-shims" not in d.name
            and "shims" not in d.name and d != tree / "native-hs" / "jstg"]
    incl = ["-i" + str(JSTG)] + ["-i" + d for d in dirs]
    pkgs = [x for p in PACKAGES for x in ("-package", p)]
    _S.update(tmp=tmp, base=tmp.name, flags=STRICT + pkgs + incl)
    return _S


def _compile(args: list[str], timeout: int = 900) -> subprocess.CompletedProcess:
    return subprocess.run([_ghc(), *_session()["flags"], *args],
                          capture_output=True, text=True, timeout=timeout, cwd=ROOT)


class W179JstgStrictTriad(unittest.TestCase):
    # ---- regression -------------------------------------------------------
    def test_regression_no_partial_functions_in_jstg(self) -> None:
        offenders = {str(p.relative_to(ROOT)): partial_uses(p.read_text(encoding="utf-8"))
                     for p in sources()}
        offenders = {k: v for k, v in offenders.items() if v}
        self.assertEqual(offenders, {})

    # ---- positive ---------------------------------------------------------
    def test_positive_all_sources_compile_strict(self) -> None:
        out = Path(_session()["base"]) / "nocode"
        failures = []
        for src in sources():
            proc = _compile(["-fno-code", "-fwrite-interface", "-outputdir", str(out), str(src)])
            if proc.returncode != 0:
                failures.append(str(src.relative_to(ROOT)) + ": " + proc.stderr[-600:])
        self.assertEqual(failures, [])

    def test_positive_hasher_vectors_unchanged(self) -> None:
        d = Path(_session()["base"]) / "hasher"
        (d / "obj").mkdir(parents=True)
        exe = d / "hasher-check"
        proc = _compile(["--make", str(JSTG / "MstgCasHasherCheck.hs"),
                         "-outputdir", str(d / "obj"), "-o", str(exe), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])])
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        run = subprocess.run([str(exe)], capture_output=True, text=True, timeout=280)
        self.assertEqual(run.returncode, 0, run.stdout[-1500:] + run.stderr[-1500:])
        self.assertIn("SHA256 self-test: True", run.stdout)

    def _literal_verdicts(self, names: list[str]) -> list[str]:
        d = Path(_session()["base"]) / "lit"
        if not (d / "probe").exists():
            (d / "obj").mkdir(parents=True)
            (d / "Probe.hs").write_text(PROBE, encoding="utf-8")
            proc = _compile(["--make", str(d / "Probe.hs"), "-outputdir",
                             str(d / "obj"), "-o", str(d / "probe"), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])])
            self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
        paths = [str(JSTG / "fixtures" / "literals" / n) for n in names]
        run = subprocess.run([str(d / "probe"), *paths], capture_output=True,
                             text=True, timeout=120)
        self.assertEqual(run.returncode, 0, run.stderr[-1500:])
        return run.stdout.split("\n")[:-1]

    def test_positive_literal_boundaries_pass(self) -> None:
        names = ["pos-int-min.json", "pos-int64-max.json", "pos-int8-min.json",
                 "pos-word-max.json"]
        self.assertEqual(self._literal_verdicts(names), ["pass"] * len(names))

    # ---- negative ---------------------------------------------------------
    def test_negative_out_of_range_literals_fail_closed(self) -> None:
        names = ["neg-int64-above.json", "neg-int64-below.json", "neg-int8-above.json",
                 "neg-word-above.json", "neg-char-1114112.json", "neg-char-9999999.json",
                 "neg-char-long.json"]
        self.assertEqual(self._literal_verdicts(names), ["fail"] * len(names))

    def test_negative_detector_flags_partial_offenders(self) -> None:
        for bad in ("f xs = xs !! 3", "g = head ys", "h s = read s :: Int",
                    "k m = m Map.! 1", "l = last zs"):
            self.assertTrue(partial_uses(bad), bad)
        for good in ("-- head of the list", 'msg = "read !! head"', "x = headMay y",
                     "{- tail -} z = 1", "import Data.List (last)"):
            self.assertEqual(partial_uses(good), [], good)

    def test_notes_documented(self) -> None:
        self.assertIn(NOTE_HASHER, (JSTG / "MstgCasHasher.hs").read_text(encoding="utf-8"))
        self.assertIn(NOTE_LITERAL, (JSTG / "LiteralValidate.hs").read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
