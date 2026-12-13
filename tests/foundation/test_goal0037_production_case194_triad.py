#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ``-fno-distinct-constructor-tables`` classification.

``-fdistinct-constructor-tables`` is an ordinary GHC ``flagSpec``
toggle (see ``_INFO_TABLE_TOGGLES`` in the adapter), so GHC also
registers its reverse polarity. The adapter deliberately refuses
that unevidenced polarity with its exit-2 ``AdapterError``, but the
w265 known-spelling universe derived only ``-fno-``-to-``-f`` pairs,
never the reverse, so the token falsely bannerized as
``unrecognised flag`` (``GhcCliError``, exit 1) -- violating w265's
rule to never bannerize a real-but-refused flag.

* regression: the exact failing argv ``-fno-distinct-constructor-
  tables`` is a plain ``AdapterError`` (exact type, ``unsupported``
  wording), never a ``GhcCliError`` banner, input unmutated;
* positive (``+``): the ``-f`` spelling still rides verbatim, a
  sibling exact toggle still rides, and genuinely unknown spellings
  still banner (``-fppr-cols=1000``; ``-fno-package-trust``, which a
  blanket ``-f``-to-``-fno-`` derivation would wrongly swallow);
* negative (``-``): ``=``-joined and near-miss shapes of the refused
  polarity, the ``=``-joined riding spelling, and an unknown warning
  probe all fail closed with the plain ``unsupported`` refusal.

Stdlib only, in-process through ``compile_arguments``; no toolchain.
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))

import ghc_testsuite_compiler_adapter as adapter


class Case194RegressionTest(unittest.TestCase):
    """Exact failing-first reproducer for the case194 defect."""

    def test_regression_fno_distinct_is_plain_adapter_error(self):
        argv = ["-c", "M.hs", "-fno-distinct-constructor-tables"]
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.compile_arguments(list(argv))
        # Plain exit-2 refusal, not the GHC banner subclass.
        self.assertIs(type(ctx.exception), adapter.AdapterError)
        self.assertIn("unsupported", str(ctx.exception))
        self.assertIn("-fno-distinct-constructor-tables",
                      str(ctx.exception))
        # The refusal never mutates the caller's argv.
        self.assertEqual(argv,
                         ["-c", "M.hs", "-fno-distinct-constructor-tables"])


class Case194PositiveTest(unittest.TestCase):
    """Valid and genuinely-unknown semantics are unchanged."""

    def test_positive_fdistinct_rides_verbatim(self):
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-fdistinct-constructor-tables"]),
            ["-O0", "-c", "M.hs", "-fdistinct-constructor-tables"])

    def test_positive_sibling_toggle_still_rides(self):
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", "-fpackage-trust"]),
            ["-O0", "-c", "M.hs", "-fpackage-trust"])

    def test_positive_unknown_spellings_still_banner(self):
        # A blanket -f-to--fno- derivation would swallow the second
        # case; only the info-table reverse polarity is known-refused.
        for flag, suggestion in (
                ("-fppr-cols=1000", "-dppr-cols"),
                ("-fno-package-trust", "-fpackage-trust")):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.GhcCliError) as ctx:
                    adapter.compile_arguments(["-c", "M.hs", flag])
                self.assertIs(type(ctx.exception), adapter.GhcCliError)
                self.assertIn("unrecognised flag: %s" % flag,
                              str(ctx.exception))
                self.assertIn("did you mean", str(ctx.exception))
                self.assertIn(suggestion, str(ctx.exception))


class Case194NegativeTest(unittest.TestCase):
    """Refused-polarity neighbours fail closed, never banner or ride."""

    def test_negative_refused_polarity_neighbours_plain_refusal(self):
        for flag in (
                "-fno-distinct-constructor-tables=yes",
                "-fdistinct-constructor-tables=yes",
                "-fno-distinct-constructor-tablesx",
                "-fno-distinct-constructor-table",
                "-Wfoo"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError) as ctx:
                    adapter.compile_arguments(["-c", "M.hs", flag])
                self.assertIs(type(ctx.exception), adapter.AdapterError)
                self.assertIn("unsupported", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
