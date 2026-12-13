#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 tt181 triad: multi-block ``_mkc_rule_ok`` recipe scan.

Regression: pinned ``T25837`` (``tests/driver/dynamicToo001``) has
blank lines between tab lines (``-ticky``/``$(TEST_HC_OPTS_DYN)``
compiles, a ``-dynamic-too --make`` line, ``$(call checkExists,…)``
after the blanks).  The old scan stopped at the first blank and
admitted on the first pure compile alone; GNU Make runs the whole
recipe, so the predicate must validate every tab block to the next
header and refuse.
Positive (+): pinned ``tc170``/``T2182`` (blank before the next
header) and a synthetic pure compile split by blank/whitespace/
column-0-comment lines (plus a trailing ``endif`` before the next
header) stay admitted.
Negative (-): a hidden command after a blank, after a column-0
comment, or after ``endif``; a compile whose first block carries
none (no subset expansion); a backslash-continued separator
comment -- all refused.  Predicate-level: the coordinator lane
runs real GNU Make end to end.
"""
from __future__ import annotations
import importlib.util, os, re, shutil, tempfile, types, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PINNED_SRC = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
spec = importlib.util.spec_from_file_location("tt181_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
C = '"$(TEST_HC)" $(TEST_HC_OPTS) -c %s'
def load_predicate(pinned_root, top):
    ns = {"re": re, "os": os, "Path": Path,
          "config": types.SimpleNamespace(top=str(top))}
    helper = (runner._MKC_HELPER
              .replace("__MKC_PINNED_SRC__", repr(str(pinned_root)))
              .replace("__MKC_EXPECTED_MAKE__", "''")
              .replace("__MKC_EXPECTED_EXE__", "''"))
    exec(helper, ns)
    return ns["_mkc_rule_ok"]
class Tt181Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_SRC / "testsuite/driver/testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="tt181-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.stage = cls.tmp / "stage"; cls.stage.mkdir()
        cls.pred = staticmethod(load_predicate(PINNED_SRC / "testsuite", cls.stage))
        cls.real_dirs = {}
        for rel in ("tests/driver/dynamicToo/dynamicToo001",
                    "tests/typecheck/should_compile", "tests/driver"):
            dst = cls.stage / rel; dst.mkdir(parents=True, exist_ok=True)
            (dst / "Makefile").write_bytes((PINNED_SRC / "testsuite" / rel / "Makefile").read_bytes())
            cls.real_dirs[rel] = dst
    def rule_ok(self, pred, srcdir, target):
        return pred(types.SimpleNamespace(srcdir=str(srcdir)), target)
    def synth(self, text):
        n = len(list(self.tmp.glob("case*")))
        stage = self.tmp / ("case%d-stage" % n); pinned = self.tmp / ("case%d-pinned" % n)
        for base in (stage, pinned):
            d = base / "tests" / "x"; d.mkdir(parents=True)
            (d / "Makefile").write_text(text, encoding="utf-8")
        pred = load_predicate(pinned, stage)
        return pred, stage / "tests" / "x"
    def test_regression_pinned_t25837_multi_block_refused(self):
        d = self.real_dirs["tests/driver/dynamicToo/dynamicToo001"]
        self.assertFalse(self.rule_ok(self.pred, d, "T25837"))
    def test_positive_pinned_rules_stay_admitted(self):
        self.assertTrue(self.rule_ok(self.pred, self.real_dirs["tests/typecheck/should_compile"], "tc170"))
        self.assertTrue(self.rule_ok(self.pred, self.real_dirs["tests/driver"], "T2182"))
    def test_positive_valid_blank_comment_multi_block(self):
        text = ("xgood:\n\t" + (C % "A.hs") + "\n\n# plain comment\n   \n\t"
                + (C % "B.hs").replace("-c", "--make") + "\n\t# tab comment\n\n"
                "next:\n\t" + (C % "C.hs") + "\n")
        pred, d = self.synth(text)
        self.assertTrue(self.rule_ok(pred, d, "xgood"))
        pred, d = self.synth("ygood:\n\t" + (C % "A.hs") + "\n\nendif\n"
                             "znext:\n\t" + (C % "B.hs") + "\n")
        self.assertTrue(self.rule_ok(pred, d, "ygood"))
    def test_negative_hostile_hidden_commands_refused(self):
        head = "evil:\n\t" + (C % "A.hs") + "\n"
        cases = (head + "\n\ttouch pwned\n",
                 head + "# comment\n\t./prog\n",
                 head + "endif\n\trm -rf victim\n",
                 head + "# continued \\\n\t" + (C % "B.hs") + "\n")
        for text in cases:
            pred, d = self.synth(text)
            self.assertFalse(self.rule_ok(pred, d, "evil"), text)
    def test_negative_first_block_without_compile_refused(self):
        pred, d = self.synth("late:\n\t# only a comment\n\n\t" + (C % "A.hs") + "\n")
        self.assertFalse(self.rule_ok(pred, d, "late"))
if __name__ == "__main__":
    unittest.main()
