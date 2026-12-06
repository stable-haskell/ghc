#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for canonical JSON <-> binary JSTG round-trip properties.

Goal 0037 ``native-hs/jstg``: ``RoundtripCheck`` (see ``Note [W179
canonical/binary round-trip properties]``) drives the pipeline
canonical text -> ``AstDoc`` -> ``MstgModule`` -> ``BMSTG`` 3.0 bytes ->
``MstgModule`` -> ``AstDoc`` over every committed canonical JSTG 2.2
document that lifts, plus seeded generated trees.

* regression: ``CanonicalValidate`` had no exported renderer, so
  ``render (parse t) == t`` and "sort(reverse keys) restores the bytes"
  could not be stated against the gate's own renderer; the committed
  corpus now holds both, and the codec is invisible to the bridge;
* positive (``+``): corpus properties (text, binary, determinism,
  ordering) and 200 generated trees pass with zero failures;
* negative (``-``): reversed/duplicate/unsorted keys, ``null``,
  non-canonical numbers, whitespace, an empty/foreign binary, proper
  prefixes and single-bit flips are all refused or decided without a
  crash, and a deliberately non-canonical document is skipped from the
  corpus rather than counted as a pass.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NOTE = "Note [W179 canonical/binary round-trip properties]"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers", "-package", "process",
         "-package", "directory", "-package", "filepath",
         "-inative-hs/jstg", "-inative-hs/mstg"]
CORPUS_ROOTS = ["tests/ecosystem-closure", "tests/primops/fixtures",
                "tests/e2e/fixtures", "tests/e2e/fixtures-finished-method",
                "native-hs/plan/fixtures"]

_S: dict = {}


def _ghc() -> str:
    ghc = os.environ.get("PINNED_GHC")
    ghc = ghc if ghc and Path(ghc).exists() else shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return ghc


def _corpus() -> list[str]:
    out: list[str] = []
    for root in CORPUS_ROOTS:
        out += sorted(str(p.relative_to(ROOT))
                      for p in (ROOT / root).rglob("*.jstg.json"))
    return out


def _session() -> dict:
    if "lines" in _S:
        return _S
    tmp = tempfile.TemporaryDirectory(prefix="unified-w179-rt-")
    d = Path(tmp.name)
    (d / "obj").mkdir()
    binary = d / "rt"
    proc = subprocess.run(
        [_ghc(), "--make", "-O1", *FLAGS,
         "native-hs/jstg/RoundtripCheck.hs",
         "-outputdir", str(d / "obj"), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT))
    assert proc.returncode == 0, proc.stderr[-3000:]
    run = subprocess.run([str(binary), *_corpus()], capture_output=True,
                         text=True, timeout=280, cwd=str(ROOT))
    _S.update(lines=run.stdout.splitlines(), rc=run.returncode, tmp=tmp,
              bin=str(binary), err=run.stderr[-2000:])
    return _S


def _summary() -> dict:
    last = _session()["lines"][-1]
    assert last.startswith("SUMMARY "), last
    return dict(kv.split("=") for kv in last.split()[1:])


class W179JstgRoundtripTriad(unittest.TestCase):
    def test_regression_note_and_zero_failures(self) -> None:
        src = (ROOT / "native-hs/jstg/RoundtripCheck.hs").read_text()
        self.assertIn(NOTE, src)
        s = _session()
        fails = [ln for ln in s["lines"] if ln.startswith("FAIL")]
        self.assertEqual(fails, [], fails[:5])
        self.assertEqual(s["rc"], 0, s["err"])
        self.assertEqual(_summary()["failed"], "0")

    def test_positive_corpus_text_binary_and_ordering(self) -> None:
        sm = _summary()
        self.assertGreaterEqual(int(sm["docs"]), 20)
        self.assertGreaterEqual(int(sm["lifted"]), 10)
        ok = "\n".join(_session()["lines"])
        for prop in ("text render . parse == id", "binary thaw . freeze == id",
                     "binary freeze deterministic", "binary invisible to bridge",
                     "ordering reversed keys refused",
                     "ordering sort restores bytes"):
            self.assertIn(prop, ok)
        gen = [ln for ln in _session()["lines"] if "generated: parse" in ln]
        self.assertEqual(len(gen), 200)

    def test_negative_refusals_and_fail_closed_binary(self) -> None:
        ok = "\n".join(_session()["lines"])
        for prop in ("refuse duplicate keys", "refuse unsorted keys",
                     "refuse null", "refuse leading-zero number",
                     "refuse fractional number", "refuse whitespace text",
                     "refuse duplicate-key text", "refuse unsorted-key text",
                     "refuse empty binary", "refuse bad magic",
                     "binary proper prefixes refused",
                     "binary bit flips decided"):
            self.assertTrue("OK " + prop in ok or ": " + prop in ok, prop)

    def test_negative_non_canonical_document_is_skipped_not_passed(self) -> None:
        s = _session()
        with tempfile.TemporaryDirectory(prefix="w179-noncanon-") as td:
            doc = Path(td) / "pretty.jstg.json"
            doc.write_text('{ "format": "jstg" }\n', encoding="utf-8")
            run = subprocess.run([s["bin"], str(doc)], capture_output=True,
                                 text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertNotIn("pretty.jstg.json", run.stdout)
        self.assertIn("lifted=0", run.stdout)


if __name__ == "__main__":
    unittest.main()
