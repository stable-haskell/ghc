#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 prep297 triad: pinned prep-dump ``grep -c`` recipe.

Regression: pinned ``T13155`` and ``T5623`` are ``$(RM)`` plus
``'$(TEST_HC)' $(TEST_HC_OPTS) -c <File>.hs -O -ddump-prep | grep -c "plusAddr#"``
(and ``T13155``'s trailing comment). The earlier subset refused every
pipe, so both stayed blanket-skipped.
Positive (+): those two rules, a synthetic ``-c -ddump-prep`` count of
another quoted identifier (both quote styles, ``-O0``, silent ``@``),
and pinned ``tc170``.
Negative (-): pinned neighbors that are not this shape; negation,
ignore-errors, redirects, extra pipes, expansions, globs, grep
options, subshells, unproven ``$*``, shadows, and a prep count whose
shell cannot arm bash ``pipefail`` (a matching count would otherwise
come from a failed compiler). Predicate-level: the coordinator runs
real GNU Make.
"""
from __future__ import annotations
import importlib.util
import os
import re
import shutil
import subprocess
import tempfile
import types
import unittest
from unittest.mock import patch
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PINNED_SRC = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
spec = importlib.util.spec_from_file_location("prep297_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
def load_ns(pinned_root, top):
    ns = {"re": re, "os": os, "Path": Path,
          "config": types.SimpleNamespace(top=str(top))}
    helper = (runner._MKC_HELPER
              .replace("__MKC_PINNED_SRC__", repr(str(pinned_root)))
              .replace("__MKC_EXPECTED_MAKE__", "''")
              .replace("__MKC_EXPECTED_EXE__", "''"))
    exec(helper, ns)
    return ns
def prep(src, ident, quote='"'):
    return ("'$(TEST_HC)' $(TEST_HC_OPTS) -c %s -O -ddump-prep | grep -c %s%s%s"
            % (src, quote, ident, quote))
class Prep297Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_SRC / "testsuite/driver/testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="prep297-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.stage = cls.tmp / "stage"; cls.stage.mkdir()
        cls.ns = load_ns(PINNED_SRC / "testsuite", cls.stage)
        cls.pred = staticmethod(cls.ns["_mkc_rule_ok"])
        cls.real_dirs = {}
        for rel in ("tests/simplCore/should_compile", "tests/typecheck/should_compile"):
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
        ns = load_ns(pinned, stage)
        return ns["_mkc_rule_ok"], stage / "tests" / "x"
    def test_regression_pinned_prep_rules_admitted(self):
        d = self.real_dirs["tests/simplCore/should_compile"]
        self.assertTrue(self.rule_ok(self.pred, d, "T13155"))
        self.assertTrue(self.rule_ok(self.pred, d, "T5623"))
        tc = self.real_dirs["tests/typecheck/should_compile"]
        self.assertEqual(self.ns["_mkc_rule_kind"](types.SimpleNamespace(srcdir=str(tc)), "tc170"), "plain")
        self.assertTrue(self.rule_ok(self.pred, tc, "tc170"))
    def test_positive_generic_quoted_identifier(self):
        text = ("alpha:\n\t$(RM) -f alpha.hi alpha.o\n\t" + prep("Alpha.hs", "otherName")
                + "\n\t'$(TEST_HC)' $(TEST_HC_OPTS) -O0 -c Beta.hs -ddump-prep | grep -c 'otherName#'\n"
                + "\t@" + prep("Gamma.hs", "zeta") + "\n")
        pred, d = self.synth(text)
        self.assertTrue(self.rule_ok(pred, d, "alpha"))
    def test_negative_pinned_neighbors_refused(self):
        d = self.real_dirs["tests/simplCore/should_compile"]
        for name in ("T5327", "T16254", "T5658b", "T13156", "T4945"):
            self.assertFalse(self.rule_ok(self.pred, d, name), name)
    def test_negative_pipes_expansions_shadows_refused(self):
        good = prep("Evil.hs", "someIdent")
        head = "evil:\n\t$(RM) -f evil.hi evil.o\n\t"
        moved = good.replace(" -ddump-prep", "")
        bads = (moved.replace(" $(TEST_HC_OPTS)", " -ddump-prep $(TEST_HC_OPTS)"),
                moved.replace(" $(TEST_HC_OPTS) ", " $(TEST_HC_OPTS)") + " -ddump-prep",
                good.replace(" $(TEST_HC_OPTS) ", " $(TEST_HC_OPTS)"),
                "-" + good, "! " + good, good.replace(" | ", " 2>&1 | ", 1),
                good + " >out", good + " | cat", good + "; true", good + " && true",
                good.replace('"someIdent"', '"$someIdent"'),
                good.replace('"someIdent"', '"$(someIdent)"'),
                good.replace('"someIdent"', '"`x`"'),
                good.replace('"someIdent"', '"some*"'),
                good.replace('"someIdent"', '"some?"'),
                good.replace("grep -c ", "grep -c -E ", 1),
                good.replace('grep -c "someIdent"', 'grep --count "someIdent"'),
                "(" + good.replace(" | ", ") | ", 1),
                good.replace("-ddump-prep", "-ddump-simpl"),
                good.replace(" -c ", " --make "),
                good.replace(" -ddump-prep", ""),
                good.replace(' "someIdent"', " someIdent"),
                good.replace("-c Evil.hs", "-c $*.hs"),
                good.replace("-c Evil.hs", "-c Evil*.hs"))
        for line in bads:
            pred, d = self.synth(head + line + "\n")
            self.assertFalse(self.rule_ok(pred, d, "evil"), line)
        pred, d = self.synth(head + good + "\nevil:\n\ttouch pwned\n")
        self.assertFalse(self.rule_ok(pred, d, "evil"))
        pred, d = self.synth(head + good + "\n\n\ttouch pwned\n")
        self.assertFalse(self.rule_ok(pred, d, "evil"))
    def test_compiler_status_survives_a_matching_count(self):
        # The count alone cannot distinguish a successful compiler from
        # one that wrote the same dump before reporting a compile error.
        make = shutil.which("make")
        bash = shutil.which("bash")
        self.assertTrue(make and bash)
        with patch.dict(os.environ, {"SHELL": bash}):
            suffix = self.ns["_mkc_prep_make_suffix"]().split()
        self.assertTrue(suffix)
        for status in (0, 1):
            with self.subTest(status=status), tempfile.TemporaryDirectory() as td:
                recipe = ('probe:\n\t( echo needle; exit %d ) | grep -c "needle"\n'
                          % status)
                result = subprocess.run(
                    [make, "-s", "-f", "-", "probe", *suffix],
                    cwd=td, env={"PATH": os.environ["PATH"]}, timeout=15,
                    input=recipe, text=True, capture_output=True)
                self.assertEqual(result.stdout, "1\n")
                self.assertEqual(result.returncode == 0, status == 0, result.stderr)

    def test_negative_unproven_shell_does_not_arm_pipefail(self):
        d = self.real_dirs["tests/simplCore/should_compile"]
        tc = self.real_dirs["tests/typecheck/should_compile"]
        ns = self.ns
        saved = os.environ.get("SHELL")
        hist = "$MAKE -s --no-print-directory "
        try:
            os.environ["SHELL"] = "/bin/sh"
            self.assertEqual(ns["_mkc_prep_make_suffix"](), "")
            ns["getTestOpts"] = lambda: types.SimpleNamespace(srcdir=str(d))
            self.assertEqual(ns["_mkc_make_cmd"]("T13155"), hist + "T13155")
            os.environ["SHELL"] = "/tmp/bash;touch pwned"
            self.assertEqual(ns["_mkc_prep_make_suffix"](), "")
            bash = shutil.which("bash")
            self.assertTrue(bash and os.path.basename(bash) == "bash" and os.path.isabs(bash))
            os.environ["SHELL"] = bash
            suffix = ns["_mkc_prep_make_suffix"]()
            self.assertTrue(suffix.startswith(" SHELL=") and suffix.endswith(" SHELLOPTS=pipefail"))
            self.assertNotIn(";", suffix)
            self.assertEqual(ns["_mkc_make_cmd"]("T13155"), hist + "T13155" + suffix)
            self.assertEqual(ns["_mkc_make_cmd"]("T5327"), hist + "T5327")
            ns["getTestOpts"] = lambda: types.SimpleNamespace(srcdir=str(tc))
            self.assertEqual(ns["_mkc_make_cmd"]("tc170"), hist + "tc170")
        finally:
            if saved is None:
                os.environ.pop("SHELL", None)
            else:
                os.environ["SHELL"] = saved
if __name__ == "__main__":
    unittest.main()
