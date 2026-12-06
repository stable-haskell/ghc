# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w173 adapter
boot-library and harmless-flag admissions (``job-1460``).

Failing-first: ``-fno-cse`` / ``-fno-state-hack`` / ... were refused
with ``unsupported``; they ride now (Note [Pixel adapter w173 optimizer
toggles]).  ``-package stm`` / ``containers`` / ... and ``-Wdefault`` /
``-Wextra`` / ``-Wcompat`` / ``-Weverything`` resolve in the frontend but
deliberately stay refused (adapter/native-CLI parity and independent
pins; Note [Pixel adapter w173 boot libraries and warning groups]).

Still refused (INV-TEST-003): ``-fhpc``-unrelated native codegen
(``-fllvm``, ``-fasm``, ``-fvia-c``), ``-trust`` / ``-fpackage-trust``,
``-Wx-custom``-style payload escapes, ``base`` / ``process`` /
unknown units, ``-package-db``.
"""

from __future__ import annotations

import importlib.util as _ilu
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
_PRE_CHANGE_COMMIT = "944480bc3"

PACKAGES = ("array", "binary", "containers", "deepseq", "mtl", "pretty",
            "stm", "text", "transformers")
OLD_PACKAGES = ("template-haskell", "bytestring", "ghc-prim", "ghc",
                "ghc-bignum")
FLAGS = ("-fcse", "-fno-cse", "-fno-state-hack", "-fno-strictness",
         "-fno-specialise", "-fno-float-in", "-fno-liberate-case",
         "-fno-enable-rewrite-rules", "-fno-case-merge", "-fno-cpr-anal",
         "-fno-do-eta-reduction", "-fignore-asserts",
         "-fno-ignore-asserts")
GROUPS = ("-Wdefault", "-Wextra", "-Wcompat", "-Weverything")
STILL_REFUSED = (*GROUPS, "-fllvm", "-fasm", "-fvia-c", "-trust", "-distrust",
                 "-fpackage-trust", "-Wno-extra", "-Wdefault=1",
                 "-Wextr", "-fno-cse=1", "-fno-no-cse", "-Wfoo")


def _load(name, src=None, path=ADAPTER_PATH):
    if src is None:
        spec = _ilu.spec_from_file_location(name, str(path))
        mod = _ilu.module_from_spec(spec)
        sys.modules[name] = mod
        spec.loader.exec_module(mod)
        return mod
    mod = _ilu.module_from_spec(_ilu.spec_from_loader(name, loader=None))
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


class W173RegressionTest(unittest.TestCase):
    def test_regression_refused_before_fix(self):
        try:
            src = subprocess.run(
                ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py"
                 % _PRE_CHANGE_COMMIT], capture_output=True, check=True,
                cwd=str(REPO)).stdout.decode("utf-8")
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        old = _load("w173_pre", src)
        for flag in FLAGS:
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                    old.compile_arguments(["-c", "M.hs", flag])

    def test_regression_notes_present_no_special_casing(self):
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for note in (
                "Note [Pixel adapter w173 boot libraries and warning groups]",
                "Note [Pixel adapter w173 optimizer toggles]"):
            self.assertIn(note, text)


class W173PositiveTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.a = _load("w173_adapter")

    def test_positive_blessed_packages_both_spellings(self):
        for unit in OLD_PACKAGES:
            with self.subTest(unit=unit):
                self.assertEqual(
                    self.a.compile_arguments(["-c", "M.hs", "-package", unit]),
                    ["-O0", "-c", "M.hs", "-package", unit])
                self.assertEqual(
                    self.a.compile_arguments(["-c", "M.hs", "-package=" + unit]),
                    ["-O0", "-c", "M.hs", "-package=" + unit])

    def test_positive_flags_ride_verbatim(self):
        for flag in FLAGS:
            with self.subTest(flag=flag):
                self.assertEqual(
                    self.a.compile_arguments(["-c", "M.hs", flag]),
                    ["-O0", "-c", "M.hs", flag])

    def test_positive_combined_make_lane(self):
        argv = ["--make", "M", "-O1", "-package", "ghc", "-fno-cse",
                "-fno-state-hack"]
        self.assertEqual(self.a.compile_arguments(list(argv)), argv[1:])

    def test_positive_hpc_and_old_flags_unchanged(self):
        self.assertEqual(
            self.a.compile_arguments(["-c", "M.hs", "-fhpc"]),
            ["-O0", "-c", "M.hs", "-fhpc"])


class W173NegativeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.a = _load("w173_adapter_neg")

    def _refuses(self, argv):
        with self.assertRaisesRegex(self.a.AdapterError, "unsupported"):
            self.a.compile_arguments(["-c", "M.hs", *argv])

    def test_negative_flags_stay_refused(self):
        for flag in STILL_REFUSED:
            with self.subTest(flag=flag):
                self._refuses([flag])

    def test_negative_other_packages_refused(self):
        for unit in (*PACKAGES, "base", "process", "boguspkg", "Stm", "stm ", "",
                     "stm\n", "-stm", "containers-0.8"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self._refuses(argv)
        for argv in (["-package-db", "d"], ["-package-id", "stm"],
                     ["-hide-package", "stm"], ["-package"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.a.AdapterError):
                    self.a.compile_arguments(["-c", "M.hs", *argv])

    def test_negative_mixed_refuses_without_partial_forwarding(self):
        self._refuses(["-package", "ghc", "-fno-cse", "-fllvm"])


if __name__ == "__main__":
    unittest.main()
