# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272): +RTS bracket shapes + -ls classification.

Jobs 1782..1784: 9 tests died on ``unterminated +RTS bracket``
(e.g. T20006) and 2 traceEvent tests on ``effective -ls control``.
Pinned GHC 9.14 RTS (rts/RtsFlags.c, verified natively): EOF
implicitly ends a bracket, ``-RTS`` toggles out (lone consumed),
``--RTS`` ends RTS parsing for good, ``--`` inside a bracket ends
it and passes through as a program argument, and ``-l<styles>``
(e.g. ``-ls``) enables the eventlog -- for which this target has
no ``.eventlog`` writer, so it refuses under its own lane name.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
from _jvm_test_cache import cached_javac  # noqa: E402


def _refused(args):
    with unittest.TestCase().assertRaises(wrapper.Refused) as ctx:
        wrapper.translate_rts_args(list(args))
    return str(ctx.exception)


class BracketRegressionTest(unittest.TestCase):
    def test_single_arg_empty_and_implicit_end(self):
        self.assertEqual(wrapper.translate_rts_args(["+RTS"]), ([], []))
        self.assertEqual(wrapper.translate_rts_args(["+RTS", "-RTS"]), ([], []))
        self.assertEqual(wrapper.translate_rts_args(["+RTS", "-p"]),
                         (["-Dghcjvm.rts.prof=true"], []))
        self.assertEqual(wrapper.translate_rts_args(["prog", "+RTS", "-p", "-po", "o.prof"]),
                         (["-Dghcjvm.rts.prof=true",
                           "-Dghcjvm.rts.profOutput=o.prof"], ["prog"]))

    def test_ls_classified_as_eventlog_not_generic(self):
        for flag in ("-ls", "-l", "-lsgt"):
            with self.subTest(flag=flag):
                msg = _refused(["+RTS", flag, "-RTS"])
                self.assertIn("eventlog", msg)
                self.assertNotIn("effective -l", msg)


class BracketPositiveTest(unittest.TestCase):
    def test_dashdash_rts_final_and_lone_minus_rts(self):
        self.assertEqual(wrapper.translate_rts_args(["+RTS", "-N2", "--RTS", "a"]),
                         ([], ["a"]))
        self.assertEqual(wrapper.translate_rts_args(["--RTS", "+RTS", "-N2"]),
                         ([], ["+RTS", "-N2"]))
        self.assertEqual(wrapper.translate_rts_args(["-RTS", "a"]), ([], ["a"]))
        self.assertEqual(wrapper.translate_rts_args(["+RTS", "-N2", "--", "a"]),
                         ([], ["--", "a"]))

    def test_second_bracket_implicit_end(self):
        self.assertEqual(
            wrapper.translate_rts_args(["+RTS", "-p", "-RTS", "x", "+RTS", "-xc"]),
            (["-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.xc=true"], ["x"]))


class BracketNegativeTest(unittest.TestCase):
    def test_stray_and_unknown_still_refused(self):
        self.assertIn("unexpected RTS argument",
                      _refused(["+RTS", "-p", "stray", "-RTS"]))
        _refused(["+RTS", "-pzzt", "-RTS"])
        _refused(["+RTS", "-p", "-po"])  # missing path at implicit end
        _refused(["+RTS", "-p", "-po", "", "-RTS"])
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments([], {"GHCRTS": "-p"})


PROBE = """\
import ghcjvm.compiler.driver.*;
import java.util.List;
public final class W272Probe {
  static int fails;
  static void ok(String why, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + why);
    if (!b) { fails++; }
  }
  static void both(String why, List<String> a, boolean prof, boolean xc) {
    var x = CcsPhaseHookAdapter.parse(a);
    var y = CcsProfPhaseHook.parse(a);
    ok(why, x.prof() == prof && x.xc() == xc && y.prof() == prof && y.xc() == xc);
  }
  static void throwsBoth(String why, List<String> a) {
    int t = 0;
    try { CcsPhaseHookAdapter.parse(a); } catch (IllegalArgumentException e) { t++; }
    try { CcsProfPhaseHook.parse(a); } catch (IllegalArgumentException e) { t++; }
    ok(why, t == 2);
  }
  public static void main(String[] z) {
    both("single +RTS", List.of("+RTS"), false, false);
    both("implicit end", List.of("+RTS", "-p"), true, false);
    both("empty bracket", List.of("+RTS", "-RTS"), false, false);
    both("--RTS terminator", List.of("+RTS", "-p", "--RTS", "a"), true, false);
    both("implicit -xc", List.of("prog", "+RTS", "-xc"), false, true);
    both("-ls ignored here", List.of("+RTS", "-ls"), false, false);
    throwsBoth("bad -pzzt refused", List.of("+RTS", "-pzzt"));
    throwsBoth("missing -po refused", List.of("+RTS", "-p", "-po"));
    if (fails != 0) { throw new AssertionError(fails + " failures"); }
  }
}
"""


class JavaHookTest(unittest.TestCase):
    def test_hooks_match_bracket_shapes(self):
        compiler = ROOT / ".build" / "jvm" / "compiler"
        if not (compiler / "ghcjvm/compiler/driver/CcsProfPhaseHook.class").is_file():
            self.skipTest("need compiler-build-fast classes")
        with tempfile.TemporaryDirectory(prefix="w272-") as tmp:
            src = Path(tmp) / "W272Probe.java"
            src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[compiler])
            java = shutil.which("java") or str(
                Path(os.environ.get("JAVA_HOME", "")) / "bin" / "java")
            proc = subprocess.run([java, "-cp", f"{classes}:{compiler}",
                                   "W272Probe"], capture_output=True,
                                  text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)


if __name__ == "__main__":
    unittest.main()
