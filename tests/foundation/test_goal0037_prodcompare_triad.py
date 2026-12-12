#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production-archive Int#/Word# comparison triad (comptriad).

Regression: a comparison materialised on the JVM operand stack
(e.g. ``x +# (x <# 0#)``, here further nested under
``word2Int# (plusWord# (int2Word# x) (int2Word# (x <# 0#)))``)
must yield 0/1 in the correct stack slot, signed (``lcmp`` lane)
and unsigned (``Long.compareUnsigned`` lane, after ``int2Word#``).
Positive (+): all six relations, signed and unsigned, over
minBound / negative-mid / -1 / 0 / positive-mid / maxBound
against 0, checked against a Python wrap-64 oracle.
Negative (-): ill-typed, wrong-arity and unknown-primop sources
refuse with no jar; unknown entry / non-numeric argument fail
nonzero through the same sandboxed java launcher.
Regression (direct CLI): a bare ``entry x = x <# 0#`` -- the
comparison as the whole result, with no consuming primop above it
on the stack -- was refused with "nonempty stack at label".
Positive (+): that entry over the same boundary values yields
1 exactly for ``x < 0``; its negative (-): wrong-arity source
refuses with no jar, unknown entry / bad argument fail nonzero.
The w300 Linkabi production harness is reused via a mixin, so
its own cases are not inherited here (no suppression needed).
"""
from __future__ import annotations
import operator, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
import test_goal0037_w300_linkabi_production_triad as w300  # noqa: E402

MIN, MAX, MID = -(2**63), 2**63 - 1, 2**62
VALUES = (MIN, -MID, -1, 0, MID, MAX)
# (suffix, signed primop expr over x, unsigned primop name, python op)
RELS = (
    ("lt", "(x <# 0#)", "ltWord#", operator.lt),
    ("le", "(x <=# 0#)", "leWord#", operator.le),
    ("eq", "(x ==# 0#)", "eqWord#", operator.eq),
    ("ne", "(x /=# 0#)", "neWord#", operator.ne),
    ("gt", "(x ># 0#)", "gtWord#", operator.gt),
    ("ge", "(x >=# 0#)", "geWord#", operator.ge),
)
IMPORTS = ("Int#", "(+#)", "(<#)", "(>#)", "(==#)", "(/=#)",
           "(<=#)", "(>=#)", "ltWord#", "leWord#", "eqWord#",
           "neWord#", "gtWord#", "geWord#", "int2Word#", "word2Int#",
           "plusWord#")


def cmp_lib() -> str:
    lines = ["{-# LANGUAGE MagicHash #-}", "module CmpLib where",
             "import GHC.Prim (" + ", ".join(IMPORTS) + ")"]
    for suf, sexpr, wname, _ in RELS:
        wexpr = f"{wname} (int2Word# x) (int2Word# 0#)"
        for pre, expr in (("s", sexpr), ("u", wexpr)):
            lines += [f"{{-# NOINLINE {pre}{suf} #-}}",
                      f"{pre}{suf} :: Int# -> Int#",
                      f"{pre}{suf} x = word2Int# (plusWord# (int2Word# x) "
                      f"(int2Word# ({expr})))"]
    return "\n".join(lines) + "\n"


def wrap(v: int) -> int:
    return ((v + 2**63) % 2**64) - 2**63


COMPARE_SRC = """{-# LANGUAGE MagicHash #-}
module Compare where
import GHC.Prim (Int#, (<#))
entry :: Int# -> Int#
entry x = x <# 0#
"""


class ProductionHarnessMixin:
    """w300 production harness (setup/compile/java) without its cases.

    Delegates to the w300 implementations verbatim, so artifact
    checks, shims, sandbox policy and java flags stay identical;
    only the mixin is inherited, not ``unittest.TestCase`` cases.
    """

    @classmethod
    def setUpClass(cls):
        w300.LinkabiProductionTriadTest.setUpClass.__func__(cls)

    def compile(self, *inputs, ok=True, mode=("--boot-archive",)):
        return w300.LinkabiProductionTriadTest.compile(
            self, *inputs, ok=ok, mode=mode)

    def java(self, *args):
        return w300.LinkabiProductionTriadTest.java(self, *args)


class ProdCompareTriadTest(ProductionHarnessMixin, unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        (cls.cwd / "CmpLib.hs").write_text(cmp_lib(), encoding="utf-8")
        (cls.cwd / "Compare.hs").write_text(COMPARE_SRC, encoding="utf-8")

    def build(self):
        self.compile("CmpLib.hs")
        self.assertIn("LOADER-OK hs/main/CmpLib",
                      self.java("LoaderProbe", "two.jar", "hs/main/CmpLib"))

    def build_compare(self):
        # Direct CLI: default mode is --boot-archive (see mixin).
        self.compile("Compare.hs")
        self.assertIn("LOADER-OK hs/main/Compare",
                      self.java("LoaderProbe", "two.jar", "hs/main/Compare"))

    def run_entry(self, fn: str, x: int) -> int:
        return int(self.java("ghcjvm.rts.Main", "two.jar", fn, str(x)).strip())

    def main_rc(self, entry: str, arg: str) -> int:
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-cp", "rts.jar:boot.jar:.:two.jar",
               "ghcjvm.rts.Main", "two.jar", entry, arg]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)'
                      '(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}")'
                      ' (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120,
                              capture_output=True).returncode

    def test_regression_nested_cmp_on_stack(self):
        self.build()
        # minBound: signed x<0 is true, unsigned x<0 (word) is false.
        self.assertEqual(self.run_entry("CmpLib.slt", MIN), wrap(MIN + 1))
        self.assertEqual(self.run_entry("CmpLib.ult", MIN), MIN)
        # -1: signed x>0 is false; unsigned (2^64-1)>0 is true, +1 -> 0.
        self.assertEqual(self.run_entry("CmpLib.sgt", -1), -1)
        self.assertEqual(self.run_entry("CmpLib.ugt", -1), 0)
        # maxBound: x>0 true on both lanes; the nested +1 wraps to minBound.
        self.assertEqual(self.run_entry("CmpLib.sgt", MAX), MIN)
        self.assertEqual(self.run_entry("CmpLib.ugt", MAX), MIN)

    def test_positive_all_six_signed_and_unsigned(self):
        self.build()
        for suf, _sexpr, _wname, op in RELS:
            for x in VALUES:
                for pre, lhs in (("s", x), ("u", x % 2**64)):
                    want = wrap(x + (1 if op(lhs, 0) else 0))
                    got = self.run_entry(f"CmpLib.{pre}{suf}", x)
                    self.assertEqual(got, want, f"{pre}{suf}({x})")

    def test_negative_invalid_fail_closed(self):
        bad = {
            "BadMix.hs": ("module BadMix where\nimport GHC.Prim "
                          "(Int#, (+#), ltWord#, int2Word#)\n"
                          "bad :: Int# -> Int#\n"
                          "bad x = x +# ltWord# x (int2Word# 0#)\n"),
            "BadArity.hs": ("module BadArity where\nimport GHC.Prim "
                            "(Int#, (+#), (<#))\n"
                            "bad :: Int# -> Int#\n"
                            "bad x = x +# (<#) x\n"),
            "BadName.hs": ("module BadName where\nimport GHC.Prim "
                           "(Int#, (+#))\nbad :: Int# -> Int#\n"
                           "bad x = x +# ltWordInt# x x\n"),
        }
        for name, src in bad.items():
            (self.cwd / name).write_text("{-# LANGUAGE MagicHash #-}\n" + src, encoding="utf-8")
            self.compile(name, ok=False)
        self.build()
        self.assertNotEqual(self.main_rc("CmpLib.nope", "1"), 0)
        self.assertNotEqual(self.main_rc("CmpLib.slt", "not-a-number"), 0)

    def test_regression_direct_cli_bare_lt_entry(self):
        # Bare (<#) as the whole result: previously refused with
        # "nonempty stack at label" before any jar was written.
        self.build_compare()
        for x in VALUES:
            want = 1 if x < 0 else 0
            self.assertEqual(self.run_entry("Compare.entry", x), want,
                             f"Compare.entry({x})")

    def test_negative_direct_cli_bare_lt_refused(self):
        bad = ("{-# LANGUAGE MagicHash #-}\n"
               "module BadCompare where\n"
               "import GHC.Prim (Int#, (<#))\n"
               "bad :: Int# -> Int#\n"
               "bad x = (<#) x\n")
        (self.cwd / "BadCompare.hs").write_text(bad, encoding="utf-8")
        self.compile("BadCompare.hs", ok=False)
        self.build_compare()
        self.assertNotEqual(self.main_rc("Compare.nope", "-1"), 0)
        self.assertNotEqual(self.main_rc("Compare.entry", "not-a-number"), 0)


if __name__ == "__main__":
    unittest.main()
