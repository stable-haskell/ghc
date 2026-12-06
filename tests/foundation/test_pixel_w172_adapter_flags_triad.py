# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w172
``testsuite-pixel`` adapter flag classification (``job-1460``,
``d3`` ``temurin-jar/opt``).

Failing-first: ``scripts/ghc_testsuite_compiler_adapter.py`` refused
``-fpedantic-bottoms``, ``-funbox-strict-fields``,
``-fno-unbox-strict-fields``, ``-finfo-table-map``, ``-g0`` .. ``-g3``
and ``-frefinement-level-hole-fits=<n>`` with ``unsupported compiler
flag``.  They are ordinary GHC flags with no effect on execution
model or package surface; the pinned frontend validates them.  See
Note [Pixel adapter flag classification] in the adapter.

Deliberately still refused (INV-TEST-003, nothing weakened):
``-fasm`` / ``-fllvm`` / ``-fvia-c``, ``-fPIC``, bare ``-g`` / ``-g4``,
``-trust`` / ``-distrust`` / ``-fpackage-trust`` (every live row pairs
them with the refused ``-package-db``), ``-package stm`` /
``-package containers``, unknown ``-W`` names / bogus flags, polarity
siblings and other ``=`` payloads.  ``-fhpc`` keeps riding via the
pre-existing ``_HPC_FLAGS`` lane (unchanged).

Supersession (pins in files owned by other slices, left untouched;
their refusal lists predate the job-1460 evidence):
``test_pixel_adapter_residual_triad.py`` (``STILL_REFUSED`` entries
``-funbox-strict-fields`` / ``-g3``; ``test_equals_payloads_still_refuse``
``-frefinement-level-hole-fits=2``) and
``test_pixel_adapter_batch3_triad.py`` /
``test_pixel_cluster_adapter_batch2_triad.py`` refinement-level uses.
"""

from __future__ import annotations

import importlib.util as _ilu
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
# Pre-change sources: the commit this slice was cut from.
_PRE_CHANGE_COMMIT = "b9687f588"

RIDING = ("-fpedantic-bottoms", "-funbox-strict-fields",
          "-fno-unbox-strict-fields", "-finfo-table-map",
          "-g0", "-g1", "-g2", "-g3",
          "-frefinement-level-hole-fits=0",
          "-frefinement-level-hole-fits=2",
          "-frefinement-level-hole-fits=12")

STILL_REFUSED = (
    "-fasm", "-fllvm", "-fvia-c", "-fPIC", "-g", "-g4", "-g-1", "-gx",
    "-fno-info-table-map", "-finfo-table-map=1",
    "-fpedantic-bottoms=1", "-funbox-strict-fields=1",
    "-fno-pedantic-bottoms",
    "-fpackage-trust", "-trust", "-distrust",
    "-Wfoo", "-Wx-", "-Werror=x-dangerous", "-bogus-flag",
    "-frefinement-level-hole-fits", "-frefinement-level-hole-fits=",
    "-frefinement-level-hole-fits=x", "-frefinement-level-hole-fits=-1",
    "-frefinement-level-hole-fits=2 ", "-frefinement-level-hole-fits=2\n",
    "-fno-refinement-level-hole-fits=2",
    "-Frefinement-level-hole-fits=2",
)


def _load_adapter():
    spec = _ilu.spec_from_file_location("w172_adapter", str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["w172_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_adapter_at_commit(commit):
    proc = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py"
         % commit], capture_output=True, check=True, cwd=str(REPO))
    name = "w172_pre_" + commit
    mod = _ilu.module_from_spec(_ilu.spec_from_loader(name, loader=None))
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(proc.stdout.decode("utf-8"),
                 "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


class W172RegressionTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_refused_before_fix(self):
        try:
            old = _load_adapter_at_commit(_PRE_CHANGE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for flag in RIDING:
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                    old.compile_arguments(["-c", "M.hs", flag])

    def test_regression_forwards_now(self):
        for flag in RIDING:
            with self.subTest(flag=flag):
                self.assertEqual(
                    self.adapter.compile_arguments(["-c", "M.hs", flag]),
                    ["-O0", "-c", "M.hs", flag])

    def test_regression_no_per_test_special_casing(self):
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        self.assertIn("Note [Pixel adapter flag classification]", text)
        for ident in ("job-1460x", "T10667", "T21152"):
            self.assertNotIn(ident, text)


class W172PositiveTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_positive_all_lanes_order_and_repeats(self):
        a = self.adapter
        for flag in RIDING:
            with self.subTest(flag=flag):
                self.assertEqual(
                    a.compile_arguments(
                        ["--make", "-o", "prog", "M", "-O0", flag]),
                    ["-o", "prog", "M", "-O0", flag])
                self.assertEqual(
                    a.compile_arguments(["--make", "M", "-O1", flag]),
                    ["M", "-O1", flag])
        argv = ["-c", "M.hs", "-g3", "-O1", "-funbox-strict-fields",
                "-fno-unbox-strict-fields", "-g0"]
        self.assertEqual(a.compile_arguments(list(argv)), argv)

    def test_positive_coexists_with_cluster_shapes(self):
        a = self.adapter
        argv = ["-c", "M.hs", "-dcore-lint", "-dstg-lint", "-fhpc",
                "-package", "ghc", "-Wall", "-finfo-table-map",
                "-frefinement-level-hole-fits=3", "-g2"]
        self.assertEqual(a.compile_arguments(list(argv)), ["-O0", *argv])

    def test_positive_hpc_still_rides(self):
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "M.hs", "-fhpc"]),
            ["-O0", "-c", "M.hs", "-fhpc"])


class W172NegativeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_still_refused_flags(self):
        for flag in STILL_REFUSED:
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(self.adapter.AdapterError,
                                            "unsupported"):
                    self.adapter.compile_arguments(["-c", "M.hs", flag])

    def test_negative_packages_stay_refused(self):
        for unit in ("stm", "containers", "base", "boguspkg"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(self.adapter.AdapterError,
                                                "unsupported"):
                        self.adapter.compile_arguments(
                            ["-c", "M.hs", *argv])
        with self.assertRaisesRegex(self.adapter.AdapterError,
                                    "unsupported"):
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-trust", "base"])

    def test_negative_mixed_refuses_without_partial_forwarding(self):
        with self.assertRaisesRegex(self.adapter.AdapterError,
                                    "unsupported"):
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-g3", "-finfo-table-map", "-fllvm"])

    def test_negative_sourceless_refuses_on_profile(self):
        with self.assertRaises(self.adapter.AdapterError):
            self.adapter.compile_arguments(["-c", "-g3"])
        with self.assertRaises(self.adapter.AdapterError):
            self.adapter.compile_arguments(
                ["--make", "-frefinement-level-hole-fits=2"])


if __name__ == "__main__":
    unittest.main()
