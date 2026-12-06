#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w174 JSTG free/scope scale audit.

Audit (observed): after w169, ``FreeValidate`` and ``ScopeValidate`` still
carried a private quadratic ``hasDupKeys`` (seen-list ``elem``), and
``FreeValidate`` tested every captured identity with ``elem`` over the
visible scope and ``notElem`` over a seen-list: O(f * (s + f)) for one
closure with f captures.  They now use ``Validate.hasDuplicateKeys`` and
``FreeValidate.markCaptures`` per ``Note [W174 captured-identity scale]``.

* regression: a closure capturing 30000 distinct in-scope identities, and
  a 60000-key object, are decided promptly;
* positive (``+``): committed free/scope fixtures keep their verdicts;
  a small capture list and a large one both Pass;
* negative (``-``): a duplicate capture and an out-of-scope capture
  placed at the very END of a large list still refuse with the V4.2
  needles; duplicate object keys refuse in both validators.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
FIX = JSTG / "fixtures"
TEMPLATE = FIX / "free" / "pos-multiple-distinct-captures.json"
NOTE = "Note [W174 captured-identity scale]"
BOUND_SECONDS = 20.0
WIDE = 30000

PROBE = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import FreeValidate (validateFree)
import Jstg.Json (parseJson)
import ScopeValidate (validateScope)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode, path] -> do
      text <- withFile path ReadMode (\\h -> hSetEncoding h utf8 >> hGetContents' h)
      case parseJson text of
        Left message -> putStrLn ("parse-fail: " ++ message)
        Right v -> putStrLn (if mode == "free" then show (validateFree v) else show (validateScope v))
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
    tmp = tempfile.TemporaryDirectory(prefix="unified-w174-jstg-")
    d = Path(tmp.name)
    (d / "src").mkdir()
    (d / "obj").mkdir()
    (d / "src" / "W174Probe.hs").write_text(PROBE, encoding="utf-8")
    binary = d / "probe"
    proc = subprocess.run(
        [ghc, "--make", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages", "-package", "base", "-inative-hs/jstg",
         str(d / "src" / "W174Probe.hs"), "-outputdir", str(d / "obj"),
         "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    _S.update(bin=str(binary), dir=d, tmp=tmp)
    return _S


def _code(text: str) -> str:
    return "\n".join(l for l in text.splitlines()
                     if not l.lstrip().startswith("--"))


def _ident(name: str) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": 0}


def _doc(name: str, args: list[str], free: list[dict]) -> str:
    """Outer closure binds ``args``; a nested closure captures ``free``."""
    doc = json.loads(TEMPLATE.read_text(encoding="utf-8"))
    rhs = doc["bindings"][0]["binds"][0]["rhs"]
    rhs["args"] = [{"id": _ident(a), "reps": ["lifted"]} for a in args]
    rhs["body"]["binds"][0]["rhs"]["free"] = free
    path = _session()["dir"] / name
    path.write_text(json.dumps(doc), encoding="utf-8")
    return str(path)


def _raw(name: str, text: str) -> str:
    path = _session()["dir"] / name
    path.write_text(text, encoding="utf-8")
    return str(path)


def _run(mode: str, path: str) -> tuple[str, float]:
    start = time.monotonic()
    proc = subprocess.run([_session()["bin"], mode, path],
                          capture_output=True, text=True, timeout=280)
    assert proc.returncode == 0, proc.stderr[-2000:]
    return proc.stdout.strip(), time.monotonic() - start


def _names(n: int) -> list[str]:
    return ["v%06d" % i for i in range(n)]


class W174FreeScopeScaleTriad(unittest.TestCase):
    def test_regression_wide_capture_list_is_prompt(self) -> None:
        names = _names(WIDE)
        path = _doc("wide.json", names, [_ident(n) for n in names])
        out, secs = _run("free", path)
        self.assertEqual(out, "Pass")
        self.assertLess(secs, BOUND_SECONDS, "took %.1fs" % secs)

    def test_regression_wide_object_is_prompt(self) -> None:
        keys = ",".join('"k%06d":0' % i for i in range(2 * WIDE))
        path = _raw("wide-obj.json", "{" + keys + "}")
        for mode in ("free", "scope"):
            out, secs = _run(mode, path)
            self.assertNotIn("duplicate", out, mode)
            self.assertLess(secs, BOUND_SECONDS, "%s took %.1fs" % (mode, secs))

    def test_positive_fixtures_keep_verdicts(self) -> None:
        for fixture in sorted((FIX / "free").glob("pos-*.json")):
            out, _ = _run("free", str(fixture))
            self.assertEqual(out, "Pass", fixture.name)

    def test_positive_small_and_boundary_captures_pass(self) -> None:
        for n in (1, 15, 16, 17, 40):
            names = _names(n)
            path = _doc("small-%d.json" % n, names, [_ident(x) for x in names])
            self.assertEqual(_run("free", path)[0], "Pass", str(n))

    def test_negative_duplicate_capture_at_end_refuses(self) -> None:
        for n in (3, 16, 17, WIDE):
            names = _names(n)
            free = [_ident(x) for x in names] + [_ident(names[0])]
            out, secs = _run("free", _doc("dup-%d.json" % n, names, free))
            self.assertIn("duplicate captured identity", out, str(n))
            self.assertIn("/free/%d" % n, out, str(n))
            self.assertLess(secs, BOUND_SECONDS, "%d took %.1fs" % (n, secs))

    def test_negative_out_of_scope_capture_at_end_refuses(self) -> None:
        for n in (3, 17, WIDE):
            names = _names(n)
            free = [_ident(x) for x in names] + [_ident("stranger")]
            out, secs = _run("free", _doc("oos-%d.json" % n, names, free))
            self.assertIn("not in scope", out, str(n))
            self.assertIn("/free/%d" % n, out, str(n))
            self.assertLess(secs, BOUND_SECONDS, "%d took %.1fs" % (n, secs))

    def test_negative_committed_fixture_still_refuses(self) -> None:
        out, _ = _run("free", str(FIX / "free" / "neg-duplicate-capture.json"))
        self.assertIn("duplicate captured identity", out)

    def test_negative_duplicate_object_keys_refuse(self) -> None:
        path = _raw("dupkeys.json", '{"a":0,"b":0,"a":1}')
        for mode in ("free", "scope"):
            self.assertIn("duplicate", _run(mode, path)[0], mode)

    def test_negative_note_linked_and_local_probe_gone(self) -> None:
        free = (JSTG / "FreeValidate.hs").read_text(encoding="utf-8")
        scope = (JSTG / "ScopeValidate.hs").read_text(encoding="utf-8")
        self.assertEqual(free.count(NOTE + "\n"), 1)
        for text in (free, scope):
            code = _code(text)
            self.assertNotIn("hasDupKeys", code)
            self.assertIn("hasDuplicateKeys", code)
        self.assertNotIn("`notElem` seen", _code(free))


if __name__ == "__main__":
    unittest.main()
