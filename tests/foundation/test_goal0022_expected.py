#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""`scripts/goal0022_expected.py --write` must refuse before it writes anything.

Periodic review at c6d5c74d, finding L7. `--write` refused to replace an
existing expected output, but only when it reached that file: outputs for the
programs sorted before it were already written. Expected outputs are
protected once frozen, so a refused capture must leave the directory as it
was.

The oracle is not run here: `native_output` is replaced by a stub, and the
script's EXPECTED and CORPUS point at a synthetic tree.
"""
from __future__ import annotations

import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "goal0022_expected.py"


def load_script():
    spec = importlib.util.spec_from_file_location("goal0022_expected", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class WriteRefusesBeforeWriting(unittest.TestCase):
    def run_write(self, existing: list[str]) -> tuple[int, set[str], Path]:
        script = load_script()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        corpus, expected = root / "corpus", root / "expected"
        for name in ("S01A", "S02B", "S03C"):
            (corpus / name).mkdir(parents=True)
        expected.mkdir()
        for name in existing:
            (expected / name).write_bytes(b"frozen\n")
        with mock.patch.object(script, "ROOT", root), mock.patch.object(script, "CORPUS", corpus), \
                mock.patch.object(script, "EXPECTED", expected), \
                mock.patch.object(script, "native_output", lambda program, level: b"42\n"), \
                mock.patch.object(sys, "argv", ["goal0022_expected.py", "--write"]):
            rc = script.main()
        return rc, {p.name for p in expected.iterdir()}, expected

    def test_an_existing_output_late_in_the_order_prevents_every_write(self) -> None:
        rc, names, expected = self.run_write(["S03C-O1.out"])
        self.assertEqual(rc, 1)
        self.assertEqual(names, {"S03C-O1.out"}, "outputs were written before the refusal")
        self.assertEqual((expected / "S03C-O1.out").read_bytes(), b"frozen\n")

    def test_an_empty_directory_is_written_completely(self) -> None:
        """Control: with nothing frozen, every output is written."""
        rc, names, _ = self.run_write([])
        self.assertEqual(rc, 0)
        self.assertEqual(names, {f"S0{i}{c}{level}.out" for i, c in ((1, "A"), (2, "B"), (3, "C")) for level in ("-O0", "-O1")})


if __name__ == "__main__":
    unittest.main()
