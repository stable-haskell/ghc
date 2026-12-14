#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 mod310 triad: pinned double-colon exit-status recipe.

Regression: pinned ``mod144::`` is literal ``rm -f``, ``-c Mod144_A.hs``, then ``-c mod144.hs || echo "exit($$?)" 1>&2``. The first compile writes ``Mod144_A.hi`` in the cwd, which the second imports (plain ``-c`` keeps it searchable) before the pinned GHC-69158 conflict; the tail puts the real status on compared stderr (golden ends ``exit(1)``).
Positive (+): ``mod144``, a generic same-shape rule, ``@`` plain/tail compiles, a plain ``$(RM)`` rule.
Negative (-): repeated/prereq ``::``, single/``:::`` spellings, missing literal ``rm``/plain compile, tail not last/twice, faked exits/fds, ``--make``/redirected/negated/flagged/multi-source heads, expansions, unsafe ``rm``, overrides, unrelated lines; plus direct overacceptance shapes (``--make``/ignored-error/flagged first compiles, stray ``$(RM)``/``echo``, late/reordered/prefixed cleanup, broken tab block).
"""
from __future__ import annotations
import importlib.util
import os
import re
import shutil
import tempfile
import types
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PINNED_SRC = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
spec = importlib.util.spec_from_file_location("mod310_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
TAIL = ' || echo "exit($$?)" 1>&2'
def load_ns(pinned_root, top):
    ns = {"re": re, "os": os, "Path": Path,
          "config": types.SimpleNamespace(top=str(top))}
    helper = (runner._MKC_HELPER
              .replace("__MKC_PINNED_SRC__", repr(str(pinned_root)))
              .replace("__MKC_EXPECTED_MAKE__", "''")
              .replace("__MKC_EXPECTED_EXE__", "''"))
    exec(helper, ns)
    return ns
def comp(src, tail=""):
    return "'$(TEST_HC)' $(TEST_HC_OPTS) -c %s%s" % (src, tail)
def good_text(name="alpha", src="alpha.hs", dep="Alpha_A.hs"):
    return ("%s::\n\trm -f Alpha_A.o Alpha_A.hi alpha.o alpha.hi alpha\n\t%s\n\t%s\n"
            % (name, comp(dep), comp(src, TAIL)))
class Mod310Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_SRC / "testsuite/driver/testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="mod310-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.stage = cls.tmp / "stage"; cls.stage.mkdir()
        cls.ns = load_ns(PINNED_SRC / "testsuite", cls.stage)
        cls.pred = staticmethod(cls.ns["_mkc_rule_ok"])
        cls.mod = cls.stage / "tests/module"; cls.mod.mkdir(parents=True)
        (cls.mod / "Makefile").write_bytes(
            (PINNED_SRC / "testsuite/tests/module/Makefile").read_bytes())
    def ok(self, pred, srcdir, target):
        return pred(types.SimpleNamespace(srcdir=str(srcdir)), target)
    def kind(self, pred_ns, srcdir, target):
        return pred_ns["_mkc_rule_kind"](
            types.SimpleNamespace(srcdir=str(srcdir)), target)
    def synth(self, text):
        n = len(list(self.tmp.glob("case*")))
        stage = self.tmp / ("case%d-stage" % n); pinned = self.tmp / ("case%d-pinned" % n)
        for base in (stage, pinned):
            d = base / "tests" / "x"; d.mkdir(parents=True)
            (d / "Makefile").write_text(text, encoding="utf-8")
        ns = load_ns(pinned, stage)
        return ns, ns["_mkc_rule_ok"], stage / "tests" / "x"
    def test_regression_pinned_mod144_admitted(self):
        self.assertEqual(self.kind(self.ns, self.mod, "mod144"), "exit")
        self.assertTrue(self.ok(self.pred, self.mod, "mod144"))
    def test_negative_pinned_aux_neighbors_refused(self):
        # Same Makefile, same tail shape, but $(AUX_OPTS)/$(AUX_O)
        # expansions in the exact compiler invocation / cleanup.
        for name in ("mod146", "mod158", "mod160", "mod165", "mod166", "mod167"):
            self.assertFalse(self.ok(self.pred, self.mod, name), name)  # AUX expansions
    def test_positive_generic_exit_shape(self):
        cases = ((good_text("beta", "beta.hs", "Beta_A.hs"), "beta"),
                 (good_text().replace("\t" + comp("Alpha_A.hs"), "\t@" + comp("Alpha_A.hs")), "alpha"),
                 (good_text().replace("\t" + comp("alpha.hs", TAIL), "\t@" + comp("alpha.hs", TAIL)), "alpha"))
        for text, name in cases:
            ns, pred, d = self.synth(text)
            self.assertEqual(self.kind(ns, d, name), "exit", text)
            self.assertTrue(self.ok(pred, d, name), text)
    def test_positive_plain_rm_rule_unchanged(self):
        ns, pred, d = self.synth(
            "gamma:\n\t$(RM) -f gamma.hi gamma.o\n\t%s\n" % comp("gamma.hs"))
        self.assertEqual(self.kind(ns, d, "gamma"), "plain")
        self.assertTrue(self.ok(pred, d, "gamma"))
    def test_negative_header_and_shape_refused(self):
        good = good_text()
        bads = (good.replace("alpha::", "alpha:"), good.replace("alpha::", "alpha:::"),
                good.replace("alpha::", "alpha:: dep"), good.replace("alpha::", "alpha::\nalpha::"),
                good.replace("rm -f", "$(RM) -f"), good.replace(TAIL, ""),
                good.replace("\t%s\n" % comp("Alpha_A.hs"), ""), good + "\t%s\n" % comp("Extra.hs"),
                good.replace(comp("alpha.hs", TAIL) + "\n", comp("alpha.hs", TAIL) + "\n\t" + comp("alpha.hs", TAIL) + "\n"),
                good.replace("\t%s\n" % comp("Alpha_A.hs"), "\ttouch pwned\n"),
                "gamma:\n\trm -f gamma.o\n\t%s\n" % comp("gamma.hs", TAIL), "gamma:\n\trm -f gamma.o\n\t%s\n" % comp("gamma.hs"))
        for text in bads:
            ns, pred, d = self.synth(text)
            self.assertFalse(self.ok(pred, d, "alpha"), text)
            self.assertFalse(self.ok(pred, d, "gamma"), text)
    def test_negative_fake_exit_and_head_refused(self):
        good = good_text()
        tails = (' || echo "exit(1)" 1>&2', ' || echo "exit($?)" 1>&2',
                 ' || echo "exit($$?)"', ' || echo "exit($$?)" 1>&3',
                 ' || echo "exit($$?)" 2>&1', ' || true',
                 '; echo "exit($$?)" 1>&2', ' || echo "exit($$?)" 1>&2; true')
        bads = tuple(good.replace(TAIL, t) for t in tails) + (
            good.replace("-c alpha.hs" + TAIL, "--make alpha.hs" + TAIL), good.replace("-c alpha.hs" + TAIL, "-c alpha.hs 2>&1" + TAIL),
            good.replace("\t" + comp("alpha.hs", TAIL), "\t! " + comp("alpha.hs", TAIL)), good.replace("\t" + comp("alpha.hs", TAIL), "\t-" + comp("alpha.hs", TAIL)),
            good.replace("$(TEST_HC_OPTS) -c alpha.hs", "$(TEST_HC_OPTS) $(AUX_OPTS) -c alpha.hs"), good.replace("$(TEST_HC_OPTS) -c alpha.hs", "$(TEST_HC_OPTS) $(EXTRA) -c alpha.hs"),
            good.replace("-c alpha.hs" + TAIL, "-c ../evil.hs" + TAIL), good.replace("-c alpha.hs" + TAIL, "-c evil.c" + TAIL),
            good.replace(comp("alpha.hs", TAIL), comp("alpha.hs", TAIL).replace("'$(TEST_HC)'", "$(TEST_HC)")))
        for text in bads:
            ns, pred, d = self.synth(text)
            self.assertFalse(self.ok(pred, d, "alpha"), text)
    def test_negative_overaccepted_exit_shapes_refused(self):
        # Direct regression for the reviewed overacceptance: this
        # double-colon shape was admitted with --make/flagged/
        # negated/redirected first compiles, ignored-error
        # prefixes, stray $(RM)/echo lines, and late cleanup.
        good = good_text(); dep = comp("Alpha_A.hs"); fin = comp("alpha.hs", TAIL)
        rm = "rm -f Alpha_A.o Alpha_A.hi alpha.o alpha.hi alpha"
        bads = (good.replace("-c Alpha_A.hs", "--make Alpha_A.hs"), good.replace("-c Alpha_A.hs", "-v0 -c Alpha_A.hs"),
                good.replace("-c Alpha_A.hs", "-c Alpha_A.hs alpha.hs"), good.replace("-c Alpha_A.hs\n", "-c Alpha_A.hs 2>&1\n"),
                good.replace("\t" + dep, "\t! " + dep), good.replace("\t" + dep, "\t-" + dep), good.replace("\t" + dep, "\t-@" + dep),
                good.replace(rm, "@" + rm), good.replace(rm, "-" + rm), good.replace("\t" + dep, "\t$(RM) -f Alpha_A.o\n\t" + dep),
                good.replace("\t" + fin, "\techo done\n\t" + fin), good + "\trm -f alpha.o\n", good + "\t$(RM) -f alpha.o\n",
                good.replace("\t%s\n\t%s\n" % (rm, dep), "\t%s\n\t%s\n" % (dep, rm)),
                good.replace("-c alpha.hs" + TAIL, "--make alpha.hs" + TAIL), good.replace("-c alpha.hs" + TAIL, "-v0 -c alpha.hs" + TAIL),
                good.replace("\t" + fin, "\n\t" + fin), good.replace("\t" + fin, "\t# note\n\t" + fin))
        for text in bads:
            ns, pred, d = self.synth(text)
            self.assertFalse(self.ok(pred, d, "alpha"), text)
    def test_negative_unsafe_rm_and_overrides_refused(self):
        good = good_text()
        rms = ("rm -rf Alpha_A.o", "rm Alpha_A.o", "rm -f ../evil.o",
               "rm -f /tmp/evil.o", "rm -f *.o", "rm -f $(EVIL).o",
               "/bin/rm -f Alpha_A.o", "rm -f -r Alpha_A.o")
        bads = tuple(good.replace("rm -f Alpha_A.o Alpha_A.hi alpha.o alpha.hi alpha", r)
                     for r in rms) + (
            "TEST_HC = /evil\n" + good, "RM = rm -rf\n" + good,
            "TEST_HC_OPTS = -e pwned\n" + good, "$(eval $(call x))\n" + good,
            "SHELL = /evil/sh\n" + good, "MAKE = /evil/make\n" + good)
        for text in bads:
            ns, pred, d = self.synth(text)
            self.assertFalse(self.ok(pred, d, "alpha"), text)

if __name__ == "__main__":
    unittest.main()
