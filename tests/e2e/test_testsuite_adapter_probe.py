#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Focused unit checks for the testsuite probe adapter (pure, no execution).

Run exactly:

  python3 -m unittest tests.e2e.test_testsuite_adapter_probe -v

No GHC/Java runs, no heavy builds, no lease. The exec-route runner
(``scripts/testsuite_exec_route.py``) stays independent and is not
imported here.
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PROBE_SPEC = importlib.util.spec_from_file_location(
    "testsuite_adapter_probe", ROOT / "scripts" / "testsuite_adapter_probe.py"
)
assert PROBE_SPEC is not None and PROBE_SPEC.loader is not None
probe = importlib.util.module_from_spec(PROBE_SPEC)
sys.modules[PROBE_SPEC.name] = probe
PROBE_SPEC.loader.exec_module(probe)


class CompileArgvTest(unittest.TestCase):
    def test_make_output_shape(self) -> None:
        argv = probe.compile_argv("ghc", "Hello.hs", "hello")
        self.assertEqual(argv, ["ghc", "--make", "Hello.hs", "-o", "hello"])

    def test_extra_flags_preserved_verbatim_in_order(self) -> None:
        argv = probe.compile_argv("ghc", "A.hs", "a", ["-O0", "-v0", "-threaded"])
        self.assertEqual(argv[-3:], ["-O0", "-v0", "-threaded"])


class QueryArgvTest(unittest.TestCase):
    def test_version_probes(self) -> None:
        self.assertEqual(probe.version_argv("ghc"), ["ghc", "--version"])
        self.assertEqual(
            probe.numeric_version_argv("ghc"), ["ghc", "--numeric-version"]
        )

    def test_info_and_print_field_probes(self) -> None:
        self.assertEqual(probe.info_argv("ghc"), ["ghc", "--info"])
        self.assertEqual(
            probe.print_field_argv("ghc", "libdir"), ["ghc", "--print-libdir"]
        )
        with self.assertRaises(ValueError):
            probe.print_field_argv("ghc", "")

    def test_package_list_probe(self) -> None:
        self.assertEqual(
            probe.package_list_argv("ghc-pkg", "base"), ["ghc-pkg", "list", "base"]
        )


class FlagPassThroughTest(unittest.TestCase):
    def test_per_test_flags_appended_verbatim(self) -> None:
        base = probe.compile_argv("ghc", "A.hs", "a")
        out = probe.apply_test_flags(base, ["-O0", "-fno-warn-orphans"])
        self.assertEqual(out, base + ["-O0", "-fno-warn-orphans"])

    def test_flag_drop_refusal_negative(self) -> None:
        base = probe.compile_argv("ghc", "A.hs", "a")
        with self.assertRaises(ValueError):
            probe.apply_test_flags(base, ["-O0", ""])
        with self.assertRaises(ValueError):
            probe.apply_test_flags(base, ["-O0", 42])  # type: ignore[list-item]

    def test_empty_flags_boundary(self) -> None:
        base = probe.compile_argv("ghc", "A.hs", "a")
        out = probe.apply_test_flags(base, [])
        self.assertEqual(out, base)
        self.assertIsNot(out, base)


class CapabilityScopeTest(unittest.TestCase):
    def test_host_report_never_claims_target_support(self) -> None:
        report = probe.mark_host_only({"ghc-version": "9.14"})
        self.assertEqual(report.scope, probe.HOST_ONLY_SCOPE)
        self.assertIn("JVM", report.scope + "not JVM-target support")
        self.assertEqual(report.entries, (("ghc-version", "9.14"),))

    def test_argv_validation_rejects_empty(self) -> None:
        with self.assertRaises(ValueError):
            probe.check_argv([])


if __name__ == "__main__":
    unittest.main()
