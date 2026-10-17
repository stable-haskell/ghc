#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Upstream GHC testsuite execution route: 4 bounded cases, real plumbing.

Status: RED-UNVERIFIED. Leased native+JVM execution stays integrator-owned.
Without selectors every execution leg SKIPS LOUDLY (a skip is NOT
acceptance); the inventory self-test always runs (pure file reads, no
execution, no lease).

Selectors (absolute paths; missing setup SKIPS, NOT ACCEPTANCE):
  GHC_JVM_EXEC_INSTALL_HOME: install prefix holding
    bin/jvm-unknown-java25-ghc (installed JVM leg).
  GHC_JVM_EXEC_NATIVE_GHC: pinned native GHC binary (native oracle legs).

With selectors present and the heavy lease held:
  python3 -B tests/e2e/test_ghc_testsuite_exec.py -v
Inventory only (pure reads, no execution, no lease):
  python3 -B tests/e2e/test_ghc_testsuite_exec.py InventorySelfTest -v

Upstream cases are read read-only from the pinned testsuite store and
hash-verified, never copied into this repo. No official whole-testsuite
invocation claim and no Goal 17 claim.
"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ROUTE_SPEC = importlib.util.spec_from_file_location(
    "testsuite_exec_route", ROOT / "scripts" / "testsuite_exec_route.py"
)
assert ROUTE_SPEC is not None and ROUTE_SPEC.loader is not None
route = importlib.util.module_from_spec(ROUTE_SPEC)
sys.modules[ROUTE_SPEC.name] = route
ROUTE_SPEC.loader.exec_module(route)


def loud_skip(test: unittest.TestCase, reason: str) -> None:
    print(f"SKIP-LOUD: {test.id()}: {reason}", flush=True)
    test.skipTest(reason)


class InventorySelfTest(unittest.TestCase):
    """Pure file reads over the pinned store: no execution, no lease."""

    def test_counts_53_174_227(self) -> None:
        inv = route.inventory()
        self.assertEqual(len(inv.primops_names), 53)
        self.assertEqual(len(inv.codegen_names), 174)
        self.assertEqual(inv.total, 227)

    def test_commented_T7319_excluded_no_duplicates(self) -> None:
        inv = route.inventory()
        self.assertEqual(inv.codegen_names.count("T7319"), 1)
        flat = inv.primops_names + inv.codegen_names
        self.assertEqual(len(set(flat)), 227)

    def test_selected_declarations_exact(self) -> None:
        inv = route.inventory()
        route.selected_declarations_exact(inv)
        for case in route.CASES:
            self.assertNotIn(case.name, inv.noncanonical,
                             f"{case.name} must be canonical for this route")

    def test_selected_hashes_fail_closed(self) -> None:
        route.verify_case_hashes()

    def test_expected_stdout_bytes(self) -> None:
        by_name = {c.name: c.expected for c in route.CASES}
        self.assertEqual(by_name["T6026"], b"11\n")
        self.assertEqual(by_name["T21624"], b"True\n")
        self.assertEqual(by_name["cgrun003"], b"42\n")
        self.assertEqual(by_name["cgrun007"], b"5\n")

    def test_upstream_license_reference(self) -> None:
        lic = route.UPSTREAM_LICENSE
        self.assertTrue(lic.is_file(), f"upstream LICENSE missing: {lic}")
        first = lic.read_text(encoding="utf-8").splitlines()[0]
        self.assertIn("Glasgow Haskell Compiler", first)

    def test_denominators_first_class(self) -> None:
        summary = route.summarize(route.inventory(), [])
        self.assertEqual(summary["scanned-all.T"], 227)
        self.assertEqual(summary["selected-bounded"], 4)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["attempted"], 0)


class ExecRoute(unittest.TestCase):
    """Leased execution legs. Missing selectors SKIP LOUDLY (not acceptance)."""

    maxDiff = 4096

    def _demo_cmd(self, test: unittest.TestCase) -> Path | None:
        cmd = route.resolve_demo_cmd()
        if cmd is None:
            loud_skip(test, f"{route.EXEC_INSTALL_HOME_ENV} absent: "
                            "installed JVM leg OWED to leased window (RED-UNVERIFIED)")
        return cmd

    def _native_ghc(self, test: unittest.TestCase) -> Path | None:
        ghc = route.resolve_native_ghc()
        if ghc is None:
            loud_skip(test, f"{route.NATIVE_GHC_ENV} absent: "
                            "native oracle leg OWED to leased window (RED-UNVERIFIED)")
        return ghc

    def _check_report(self, rep: route.CaseReport, case: route.Case) -> None:
        self.assertTrue(rep.cleanup_owned, f"{rep.name} {rep.leg}: owned scratch not cleaned")
        self.assertEqual(rep.stages.get("compile", route.StageEvidence()).returncode, 0,
                         f"{rep.name} {rep.leg}: compile failed: {rep.note}")
        run_ev = rep.stages.get("copied-run") or rep.stages.get("run")
        self.assertIsNotNone(run_ev, f"{rep.name} {rep.leg}: no run evidence")
        assert run_ev is not None
        self.assertEqual(run_ev.returncode, 0, f"{rep.name} {rep.leg}: exit != 0")
        self.assertEqual(run_ev.stderr_bytes, 0, f"{rep.name} {rep.leg}: stderr not empty")
        self.assertEqual(rep.status, "pass", f"{rep.name} {rep.leg}: {rep.note}")

    def _installed_leg(self, name: str) -> None:
        case = next(c for c in route.CASES if c.name == name)
        cmd = self._demo_cmd(self)
        if cmd is None:
            return
        reports = route.run_case(case, demo_cmd=cmd, native_ghc=None,
                                 legs=("installed",))
        self.assertEqual(len(reports), 1)
        rep = reports[0]
        self.assertIsNotNone(rep.jar_sha256, "missing jar sha evidence")
        self.assertGreater(rep.copied_run_bytes, 0, "missing copied-run bytes")
        self._check_report(rep, case)

    def _native_legs(self, name: str) -> None:
        case = next(c for c in route.CASES if c.name == name)
        ghc = self._native_ghc(self)
        if ghc is None:
            return
        reports = route.run_case(case, demo_cmd=None, native_ghc=ghc,
                                 legs=("native",))
        self.assertEqual(len(reports), 2, "both native ways owed per run")
        for rep in reports:
            self.assertGreater(rep.native_bytes, 0, "missing native bytes")
            self._check_report(rep, case)

    def test_T6026_native(self) -> None:
        self._native_legs("T6026")

    def test_T6026_installed_jvm(self) -> None:
        self._installed_leg("T6026")

    def test_T21624_native(self) -> None:
        self._native_legs("T21624")

    def test_T21624_installed_jvm(self) -> None:
        self._installed_leg("T21624")

    def test_cgrun003_native(self) -> None:
        self._native_legs("cgrun003")

    def test_cgrun003_installed_jvm(self) -> None:
        self._installed_leg("cgrun003")

    def test_cgrun007_native(self) -> None:
        self._native_legs("cgrun007")

    def test_cgrun007_installed_jvm(self) -> None:
        self._installed_leg("cgrun007")


if __name__ == "__main__":
    unittest.main()
