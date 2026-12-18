#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""T14373 -ddump-cmm-from-stg triad (installed compiler, direct door).

Regression: upstream codeGen/T14373a (``-fasm -O2 -c
-ddump-cmm-from-stg``, switch-skeleton golden) produced an empty
dump on the JVM lane: the flag was swallowed and the capture hook
returns no CmmGroups for upstream ``dump1`` to print.
Positive: the exact pinned fixtures T14373 (const closures) and
T14373a (late switch skeleton) dump real Cmm text and still emit
the JVM jar. Negative: glued/= spellings refuse fail-closed with
no jar, and the same source without the flag dumps no Cmm.
"""
from __future__ import annotations
import unittest
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

T14373 = (
    "module T14373 where\n\n"
    "data BigFam = A | B | C | D | E | F | G | H | I | J | K | L | M | N | O | P"
    " deriving (Enum, Show)\n"
)
T14373A = (
    "module T14373a where\n\n"
    "data BigFam = A | B | C | D | E | F | G | H | I | J | K | L | M | N | O | P\n\n"
    "{-# NOINLINE lateSwitch #-}\nlateSwitch P = \"Cool\"\n"
)


class CmmFromStgTriad(InstalledCompilerFixture):
    def compile_cmm(self, name, src, flags, ok=True):
        land = self.workdir(name)
        (land / (name + ".hs")).write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "-c", name + ".hs", "-O2", *flags, "-o", "Out.jar"]
        result = self.compile(self.ghc, args, "Out.jar", land, ok=ok)
        if ok and "-fasm" in flags:
            # Upstream multimod_compile_filter pipes stdout alone.
            self.assertNotIn(b"Cmm produced by codegen", result.stderr)
            return result.stdout
        return result.stdout + result.stderr

    def test_regression_t14373a_switch_skeleton_dumped(self):
        dump = self.compile_cmm("T14373a", T14373A, ["-fasm", "-ddump-cmm-from-stg"])
        self.assertIn(b"Cmm produced by codegen", dump)
        self.assertIn(b"switch [0 .. 15]", dump)
        self.assertIn(b"case 15 : goto", dump)
        self.assertIn(b"default: {goto", dump)

    def test_positive_t14373_const_closures_dumped(self):
        dump = self.compile_cmm("T14373", T14373, ["-ddump-cmm-from-stg"])
        self.assertIn(b"Cmm produced by codegen", dump)
        self.assertIn(b"const T14373.A_closure+1;", dump)
        self.assertIn(b"const T14373.P_closure+", dump)
        # Same source, no flag: no Cmm dump is fabricated.
        plain = self.compile_cmm("T14373plain", T14373.replace("T14373", "T14373plain"),
                                  [])
        self.assertNotIn(b"Cmm produced by codegen", plain)

    def test_negative_malformed_spellings_refuse(self):
        for i, bad in enumerate(("-fasm", "-ddump-cmm-from-stg=x",
                                  "-ddump-cmm-from-stgx")):
            with self.subTest(bad=bad):
                out = self.compile_cmm(f"Neg{i}", T14373A.replace("T14373a", f"Neg{i}"),
                                       [bad], ok=False)
                self.assertNotIn(b"Cmm produced by codegen", out)


if __name__ == "__main__":
    unittest.main()
