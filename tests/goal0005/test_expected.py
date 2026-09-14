# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.1, §7.4: the oracle capture refuses before writing.

`scripts/goal0005_expected.py --write` must refuse, before building or
writing anything, when any expected output exists, when an `ARGS` is not a
signed 64-bit decimal integer, or when a program module carries an `OPTIONS`
pragma. `--write PROGRAM...` refuses when a named program's output exists or a
name is not a positive program, and otherwise writes the named programs only,
leaving frozen outputs untouched. The oracle is not run: `native_output` is
replaced by a stub, and the script's paths point at a synthetic corpus.
Controls: a clean corpus is written completely, a negative program (`CATEGORY`
N…) is not captured, and a named program is written beside frozen outputs.

`--write-status CASE...` records a negative case's oracle exit status beside
frozen outputs; a frozen status, an N11 case and a positive program's name each
prevent every status write.
"""
from __future__ import annotations

import contextlib
import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "goal0005_expected.py"


def load_script():
    spec = importlib.util.spec_from_file_location("goal0005_expected", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class CaptureRefusesBeforeWriting(unittest.TestCase):
    def corpus(self, root: Path, programs: dict[str, dict[str, str]]) -> None:
        for name, files in programs.items():
            d = root / "corpus" / name
            d.mkdir(parents=True)
            for fname, text in files.items():
                (d / fname).write_text(text)

    def run_write(self, programs: dict[str, dict[str, str]], existing: list[str] = (),
                  named: list[str] = (), mode: str = "--write") -> tuple[int, set[str]]:
        script = load_script()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.corpus(root, programs)
        expected = root / "expected"
        expected.mkdir()
        for name in existing:
            (expected / name).write_bytes(b"frozen\n")
        with mock.patch.object(script, "ROOT", root), mock.patch.object(script, "CORPUS", root / "corpus"), \
                mock.patch.object(script, "EXPECTED", expected), \
                mock.patch.object(script, "native_output", lambda program, level: b"42\n"), \
                mock.patch.object(sys, "argv", ["goal0005_expected.py", mode, *named]), \
                contextlib.ExitStack() as stack:
            if mode.endswith("-status"):
                stack.enter_context(mock.patch.object(script, "native_status", lambda program, level: b"1\n"))
            rc = script.main()
        for name in existing:
            self.assertEqual((expected / name).read_bytes(), b"frozen\n", f"{name} was replaced")
        return rc, {p.name for p in expected.iterdir()}

    @staticmethod
    def positive(args: str = "7", module: str = "module A where\n") -> dict[str, str]:
        return {"CATEGORY": "P01\n", "ARGS": args + "\n", "A.hs": module, "Main.hs": "main = pure ()\n"}

    def test_a_frozen_output_prevents_every_write(self) -> None:
        rc, names = self.run_write({"P1": self.positive(), "P2": self.positive()}, existing=["P2-O1.out"])
        self.assertEqual((rc, names), (1, {"P2-O1.out"}))

    def test_an_args_outside_64_bits_prevents_every_write(self) -> None:
        rc, names = self.run_write({"P1": self.positive(), "P2": self.positive(args=str(2 ** 63))})
        self.assertEqual((rc, names), (1, set()))

    def test_an_options_pragma_prevents_every_write(self) -> None:
        rc, names = self.run_write({"P1": self.positive(), "P2": self.positive(module="{-# options_ghc -O1 #-}\nmodule A where\n")})
        self.assertEqual((rc, names), (1, set()))

    def test_a_clean_corpus_is_written_and_negatives_are_skipped(self) -> None:
        """Control."""
        negative = {"CATEGORY": "N01\n", "EXPECT": "{}\n", "A.hs": "module A where\n"}
        rc, names = self.run_write({"P1": self.positive(), "N1": negative})
        self.assertEqual((rc, names), (0, {"P1-O0.out", "P1-O1.out"}))

    def test_a_named_program_is_written_beside_frozen_outputs(self) -> None:
        """Control: a later commit adds P3; P1 and P2 stay as frozen."""
        frozen = ["P1-O0.out", "P1-O1.out", "P2-O0.out", "P2-O1.out"]
        rc, names = self.run_write({"P1": self.positive(), "P2": self.positive(), "P3": self.positive()},
                                   existing=frozen, named=["P3"])
        self.assertEqual((rc, names), (0, {*frozen, "P3-O0.out", "P3-O1.out"}))

    def test_a_named_program_with_a_frozen_output_prevents_every_write(self) -> None:
        rc, names = self.run_write({"P1": self.positive(), "P2": self.positive()}, existing=["P2-O0.out"],
                                   named=["P1", "P2"])
        self.assertEqual((rc, names), (1, {"P2-O0.out"}))

    @staticmethod
    def negative(category: str = "N01") -> dict[str, str]:
        return {"CATEGORY": category + "\n", "ARGS": "7\n", "A.hs": "module A where\n", "Main.hs": "main = pure ()\n",
                "EXPECT": "{}\n"}

    def test_a_negative_status_is_written_beside_frozen_outputs(self) -> None:
        """Control: N1's status is captured; P1's outputs stay as frozen."""
        frozen = ["P1-O0.out", "P1-O1.out"]
        rc, names = self.run_write({"P1": self.positive(), "N1": self.negative()}, existing=frozen, named=["N1"],
                                   mode="--write-status")
        self.assertEqual((rc, names), (0, {*frozen, "N1-O0.status", "N1-O1.status"}))

    def test_a_frozen_status_prevents_every_status_write(self) -> None:
        rc, names = self.run_write({"N1": self.negative(), "N2": self.negative()}, existing=["N2-O1.status"],
                                   mode="--write-status")
        self.assertEqual((rc, names), (1, {"N2-O1.status"}))

    def test_an_n11_case_or_a_positive_name_prevents_every_status_write(self) -> None:
        corpus = {"P1": self.positive(), "N1": self.negative(), "N9": self.negative("N11")}
        for name in ("N9", "P1"):
            with self.subTest(name=name):
                rc, names = self.run_write(corpus, named=["N1", name], mode="--write-status")
                self.assertEqual((rc, names), (1, set()))

    def test_a_name_that_is_not_a_positive_program_prevents_every_write(self) -> None:
        negative = {"CATEGORY": "N01\n", "EXPECT": "{}\n", "A.hs": "module A where\n"}
        for name in ("P9", "N1"):
            with self.subTest(name=name):
                rc, names = self.run_write({"P1": self.positive(), "N1": negative}, named=["P1", name])
                self.assertEqual((rc, names), (1, set()))


if __name__ == "__main__":
    unittest.main()
