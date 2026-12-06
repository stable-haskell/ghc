# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the d3
``temurin-jar/opt`` entry-less cluster (job-1460, 209 failures)::

    source-to-jar refused: automatic worker selection needs an
    executable entry module; refusing entry-less library set

Defect: ``--make <Top>`` without ``-o`` (upstream no-link compile rows
``T3286``, ``T25206``, ``pkg02``, ``T12088mm*`` ...) reached the CLI
as a bare link-profile request because the adapter swallows
``--make``. The CLI's link route is automatic worker selection, which
refuses an entry-less library set (pinned by
``test_pixel_temurin_ambiguous_nonmain_triad``; not relaxed). Fix:
``main`` re-attaches ``--make`` for exactly the no-``-o``/no-``-c``
case so the CLI takes its compile-only lane; ``compile_arguments``
output stays untouched (see Note [Adapter entry-less make no-link
lane]).

Not changed here: ``-package stm|containers|array`` stay refused
(Note on ``_BLESSED_PACKAGES``: a later slice owns them with a pin
update); ``-package ghc`` is already blessed.
"""

from __future__ import annotations

import importlib.util as _ilu
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"


def _load():
    spec = _ilu.spec_from_file_location("w174_entryless_adapter", str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["w174_entryless_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _final(adapter, argv):
    """What ``main`` hands the CLI (minus the sandbox prefix)."""
    return adapter.restore_no_link_make(argv, adapter.compile_arguments(argv))


class RegressionTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load()

    def test_entryless_make_without_output_takes_compile_only_lane(self):
        for top in ("T3286", "T25206", "pkg02", "T12088mm1"):
            with self.subTest(top=top):
                final = _final(self.adapter, ["--make", top])
                self.assertEqual(final[0], "--make")
                self.assertIn(top, final)
                self.assertNotIn("-o", final)
                self.assertNotIn("--auto", final)

    def test_multi_source_make_without_output(self):
        final = _final(self.adapter, ["--make", "T3286b.hs", "T3286.hs", "-O"])
        self.assertEqual(final.count("--make"), 1)
        self.assertEqual(final[0], "--make")
        self.assertIn("T3286b.hs", final)
        self.assertIn("T3286.hs", final)

    def test_compile_arguments_still_swallows_make(self):
        # The pinned forwarded shape of the older triads is unchanged.
        self.assertNotIn("--make", self.adapter.compile_arguments(["--make", "T3286"]))


class PositiveTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load()

    def test_make_with_output_stays_a_link(self):
        final = _final(self.adapter, ["--make", "-o", "A", "A.hs", "B.hs"])
        self.assertNotIn("--make", final)
        self.assertIn("-o", final)

    def test_compile_only_unchanged(self):
        final = _final(self.adapter, ["-c", "T9178.hs"])
        self.assertNotIn("--make", final)
        self.assertIn("-c", final)

    def test_make_with_c_gets_no_second_lane_token(self):
        final = _final(self.adapter, ["--make", "-c", "A.hs"])
        self.assertNotIn("--make", final)
        self.assertIn("-c", final)

    def test_plain_link_unchanged(self):
        final = _final(self.adapter, ["Main.hs", "-o", "Main"])
        self.assertNotIn("--make", final)

    def test_blessed_ghc_package_rides_in_make_lane(self):
        final = _final(self.adapter, ["--make", "-package", "ghc", "T3286"])
        self.assertEqual(final[0], "--make")
        self.assertIn("ghc", final)


class NegativeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load()

    def test_make_needs_a_source(self):
        with self.assertRaises(self.adapter.AdapterError):
            _final(self.adapter, ["--make"])

    def test_duplicate_make_refuses(self):
        with self.assertRaises(self.adapter.AdapterError):
            _final(self.adapter, ["--make", "--make", "T3286"])

    def test_unblessed_packages_still_refuse(self):
        for pkg in ("stm", "containers", "array"):
            with self.subTest(pkg=pkg):
                with self.assertRaises(self.adapter.AdapterError):
                    _final(self.adapter, ["--make", "-package", pkg, "T3286"])

    def test_no_make_no_restore(self):
        self.assertEqual(self.adapter.restore_no_link_make(["A.hs"], ["A.hs"]), ["A.hs"])


if __name__ == "__main__":
    unittest.main()
