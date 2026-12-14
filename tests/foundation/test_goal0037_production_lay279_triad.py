#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 lay279 triad: pinned layout static-pattern compile-only rule.

Regression: pinned ``layout007`` shares the static-pattern header
``layout001 ... layout009: %:`` whose body interleaves ``$(RM)
$*.hi $*.o``, literal ``echo Running with -X...`` status lines and
``-"$(TEST_HC)" $(TEST_HC_OPTS) -v0 -X<Ext> -c $*.hs 2>&1``
compiles; the make178/tt181 subset refused every one of those
shapes, so the rule stayed blanket-skipped.
Positive (+): pinned layout007 (and fellow listed layout001, so no
name specialcase) plus synthetic static-pattern and single-target
rules using only proven ``$*``, literal echo, ``-X`` toggles and an
exact final ``2>&1`` stay admitted; pinned tc170 unchanged.
Negative (-): unproven ``$*`` outside a static-pattern header,
``..`` stem tokens, ``$*.hs`` cleanup, misplaced/duplicated
``2>&1``, shell-active echo, prerequisites/double-colon headers,
C sources, hidden post-blank commands, and an echo-only first
block (tt181 contract) all refuse.  Predicate-level: the
coordinator lane runs real GNU Make end to end.
"""
from __future__ import annotations
import importlib.util, os, re, shutil, tempfile, types, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PINNED_SRC = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
spec = importlib.util.spec_from_file_location("lay279_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
C = '"$(TEST_HC)" $(TEST_HC_OPTS) -v0 -XSomeFlag -c %s 2>&1'
def load_predicate(pinned_root, top):
    ns = {"re": re, "os": os, "Path": Path,
          "config": types.SimpleNamespace(top=str(top))}
    helper = (runner._MKC_HELPER
              .replace("__MKC_PINNED_SRC__", repr(str(pinned_root)))
              .replace("__MKC_EXPECTED_MAKE__", "''")
              .replace("__MKC_EXPECTED_EXE__", "''"))
    exec(helper, ns)
    return ns["_mkc_rule_ok"]
class Lay279Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_SRC / "testsuite/driver/testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="lay279-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.stage = cls.tmp / "stage"; cls.stage.mkdir()
        cls.pred = staticmethod(load_predicate(PINNED_SRC / "testsuite", cls.stage))
        cls.real_dirs = {}
        for rel in ("tests/layout", "tests/typecheck/should_compile"):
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
    def test_regression_pinned_layout007_admitted(self):
        d = self.real_dirs["tests/layout"]
        self.assertTrue(self.rule_ok(self.pred, d, "layout007"))
        self.assertTrue(self.rule_ok(self.pred, d, "layout001"))  # listed peer, not a name case
        self.assertFalse(self.rule_ok(self.pred, d, "layout999"))  # unlisted target
        self.assertTrue(self.rule_ok(self.pred, self.real_dirs["tests/typecheck/should_compile"], "tc170"))
    def test_positive_valid_static_pattern_and_single_target(self):
        text = ("alpha01 alpha02: %:\n\t$(RM) $*.hi $*.o\n"
                "\techo Running with -XSomeFlag\n\t-" + (C % "$*.hs") + "\n")
        pred, d = self.synth(text)
        self.assertTrue(self.rule_ok(pred, d, "alpha02"))
        self.assertTrue(self.rule_ok(pred, d, "alpha01"))
        solo = ("solo01:\n\t$(RM) solo01.hi solo01.o\n\techo plain status text\n\t"
                + (C % "Solo.hs") + "\n")
        pred, d = self.synth(solo)
        self.assertTrue(self.rule_ok(pred, d, "solo01"))
    def test_negative_unproven_stem_and_headers_refused(self):
        cases = (("solo01:\n\t" + (C % "$*.hs") + "\n", "solo01"),  # $* unproven outside %:
                 ("a..b c01: %:\n\t" + (C % "$*.hs") + "\n", "c01"),  # .. stem token
                 ("alpha01 alpha02: %: dep.hs\n\t" + (C % "$*.hs") + "\n", "alpha02"),
                 ("alpha01 alpha02::\n\t" + (C % "A.hs") + "\n", "alpha02"),
                 ("solo01:\n\t" + (C % "A.c") + "\n", "solo01"),  # C source, 2>&1 no excuse
                 ("solo01:\n\t" + (C % "A.hs").replace("-c A.hs 2>&1", "-c A.hs 2>&1 -v0") + "\n", "solo01"),
                 ("solo01:\n\t" + (C % "A.hs")[:-5] + " 2>&1 2>&1\n", "solo01"))
        for text, target in cases:
            pred, d = self.synth(text)
            self.assertFalse(self.rule_ok(pred, d, target), text)
    def test_negative_competing_recipe_definitions(self):
        # GNU Make can take the last recipe under another header.
        plain = "alpha02:\n\t" + (C % "A.hs") + "\n"
        shared = "alpha01 alpha02: %:\n\t" + (C % "$*.hs") + "\n"
        for text in (plain + shared, shared + plain, shared + shared,
                     shared + "other alpha02: extra.hs\n\techo different\n",
                     shared + " alpha02:\n\techo different\n"):
            with self.subTest(text=text):
                pred, d = self.synth(text)
                self.assertFalse(self.rule_ok(pred, d, "alpha02"))
    def test_negative_shell_echo_and_cleanup_refused(self):
        head = "alpha01 alpha02: %:\n\t$(RM) $*.hi $*.o\n\t-" + (C % "$*.hs") + "\n"
        bad = ("$(RM) $*.hs\n", "echo $(touch pwned)\n", "echo hi >pwned\n",
               'echo "hi"\n', "echo hi; touch pwned\n", "echo hi | cat\n",
               "echo -n hi\n")
        for line in bad:
            pred, d = self.synth(head + "\t" + line)
            self.assertFalse(self.rule_ok(pred, d, "alpha02"), line)
        pred, d = self.synth(head + "\n\ttouch pwned\n")  # hidden post-blank command
        self.assertFalse(self.rule_ok(pred, d, "alpha02"))
    def test_negative_echo_only_first_block_refused(self):
        pred, d = self.synth("solo01:\n\techo status only\n\n\t" + (C % "A.hs") + "\n")
        self.assertFalse(self.rule_ok(pred, d, "solo01"))
if __name__ == "__main__":
    unittest.main()
