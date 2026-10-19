#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Upstream GHC testsuite execution route: 4 bounded cases, real plumbing,
plus five opt-in batches of 4, seven of 2, and one stdio singleton,
all pinned-but-UNRUN cases.

Status: RED-UNVERIFIED. Leased native+JVM execution stays integrator-owned.
Without selectors every execution leg SKIPS LOUDLY (a skip is NOT
acceptance); the inventory self-test always runs (pure file reads, no
execution, no lease). Recorded-bytes tests are pure byte comparisons over
fabricated stage evidence (no execution, no lease).

Selectors (absolute paths; missing setup SKIPS, NOT ACCEPTANCE):
  GHC_JVM_EXEC_INSTALL_HOME: install prefix holding
    bin/jvm-unknown-java25-ghc (installed JVM leg).
  GHC_JVM_EXEC_NATIVE_GHC: pinned native GHC binary (native oracle leg).
  GHC_JVM_EXEC_BATCH: "original" (default, exactly the original 4) or
    "provisional" (opt-in: the SAME real run_case legs at the pinned
    next batch T7689/cgrun001/cgrun002/cgrun004). Without the opt-in the
    next batch stays UNRUN (loud skip, never pass). "normal2" selects
    cgrun005/cgrun006/cgrun008/cgrun009, also UNRUN until executed.
    "normal3" selects cgrun010/cgrun011/cgrun012/cgrun013, also UNRUN.
    "normal4" selects cgrun014/cgrun017/cgrun018/cgrun019, also UNRUN.
    "normal5" selects cgrun020/cgrun024/cgrun027/cgrun028, also UNRUN.
    "normal6" selects only cgrun031/cgrun032, also UNRUN (denominator 2).
    "normal7" selects only cgrun033/cgrun037, also UNRUN (denominator 2).
    "normal8" selects only cgrun039/cgrun040, also UNRUN (denominator 2).
    "normal9" selects only CmpInt16/CmpWord16, also UNRUN (denominator 2).
    "normal10" selects only CmpInt32/CmpWord32, also UNRUN (denominator 2).
    "primops8" selects only CmpInt8/CmpWord8, also UNRUN (denominator 2).
    "primops8arith" selects only ArithInt8/ArithWord8, also UNRUN (denominator 2).
    "stdio" selects only cgrun015, also UNRUN (denominator 1), with an
    independent positive native leg required before the installed leg starts.
    Results stay separate by selected batch and actual installed profile.
    Anything else fails closed.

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
import shutil
import sys
import tempfile
import unittest
from dataclasses import replace
from pathlib import Path
from unittest import mock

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
        # Unsupported is concrete adjudication only: nothing ran, so zero --
        # never a count of non-canonical declarations, never overlapping
        # the 223 not-run.
        self.assertEqual(summary["unsupported"], 0)
        outcomes = summary["case-outcomes"]
        self.assertEqual(set(outcomes), {"T6026", "T21624", "cgrun003", "cgrun007"})
        self.assertTrue(all(v == "not-run" for v in outcomes.values()))

    def test_provisional_declarations_exact(self) -> None:
        inv = route.inventory()
        route.provisional_declarations_exact(inv)
        for case in route.PROVISIONAL_CASES:
            self.assertNotIn(case.name, inv.noncanonical,
                             f"{case.name} must be canonical for this route")

    def test_provisional_hashes_fail_closed(self) -> None:
        route.verify_provisional_hashes()

    def test_provisional_stdout_bytes(self) -> None:
        by_name = {c.name: c.expected for c in route.PROVISIONAL_CASES}
        self.assertEqual(by_name["T7689"], b"True\n" * 37)
        self.assertEqual(by_name["cgrun001"], b"-42\n")
        self.assertEqual(by_name["cgrun002"], b"42\n")
        self.assertEqual(by_name["cgrun004"], b"9\n")

    def test_provisional_classified_unrun(self) -> None:
        summary = route.summarize(route.inventory(), [])
        self.assertEqual(summary["pinned-unrun"], 35)
        unrun = summary["unrun-outcomes"]
        self.assertEqual(set(unrun), {"T7689", "cgrun001", "cgrun002", "cgrun004",
                                      "cgrun005", "cgrun006", "cgrun008", "cgrun009",
                                      "cgrun010", "cgrun011", "cgrun012", "cgrun013",
                                      "cgrun014", "cgrun017", "cgrun018", "cgrun019",
                                      "cgrun020", "cgrun024", "cgrun027", "cgrun028",
                                      "cgrun031", "cgrun032", "CmpInt8", "CmpWord8",
                                      "ArithInt8", "ArithWord8", "cgrun033", "cgrun037",
                                      "cgrun039", "cgrun040", "CmpInt16", "CmpWord16",
                                      "CmpInt32", "CmpWord32", "cgrun015"})
        self.assertTrue(all(v == "unrun" for v in unrun.values()))
        # Provisional names never leak into executed outcomes; not-run
        # still covers all 223 unselected (provisionals stay inside it).
        self.assertEqual(summary["not-run"], 223)
        self.assertFalse(set(unrun) & set(summary["case-outcomes"]))
        for case in route.PROVISIONAL_CASES:
            self.assertNotIn(case.name, [c.name for c in route.CASES])

    def test_normal2_declarations_hashes_and_inputs_exact(self) -> None:
        inv = route.inventory()
        route.normal2_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL2_CASES)
        self.assertEqual(route.TESTSUITE_REV,
                         "2c2ebfa8a18a017f023d3681efc98e6731281abd")
        for case in route.NORMAL2_CASES:
            self.assertEqual(case.subdir, "codeGen/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            # No source pragmas add per-test options, no companion source,
            # stdin, stderr, runargs or other fixture files.
            source = (route.case_dir(case) / f"{case.name}.hs").read_text()
            self.assertNotIn("{-#", source)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_normal2_directory_way_setup_unchanged(self) -> None:
        setup = route.CODEGEN_ALL_T.read_text().splitlines()[:3]
        self.assertEqual(setup, [
            "# Test +RTS -G1 here (it isn't tested anywhere else)",
            "# N.B. Nonmoving collector doesn't support -G1",
            "setTestOpts(unless(fast(), [ extra_ways(['g1']), omit_ways(['nonmoving', 'nonmoving_thr', 'nonmoving_thr_ghc'])]))",
        ])

    def test_normal2_pins_fail_closed_on_drift(self) -> None:
        case = route.NORMAL2_CASES[0]
        for field in ("hs_sha256", "stdout_sha256", "expected"):
            with self.subTest(field=field):
                value = b"65532\n" if field == "expected" else "0" * 64
                with self.assertRaises(ValueError):
                    route.verify_case_hashes((replace(case, **{field: value}),))
        with self.assertRaises(ValueError):
            route.selected_declarations_exact(
                route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_normal2_stdout_uses_independent_goldens(self) -> None:
        self.assertEqual({c.name: c.expected for c in route.NORMAL2_CASES}, {
            "cgrun005": b"196596\n", "cgrun006": b"13\n",
            "cgrun008": b"12\n", "cgrun009": b"5\n",
        })
        # The upstream source's answer comment is stale, not an oracle.
        case = route.NORMAL2_CASES[0]
        self.assertIn(b"answer: 65532", (route.case_dir(case) / "cgrun005.hs").read_bytes())
        self.assertNotEqual(case.expected, b"65532\n")

    def test_normal3_declarations_hashes_and_inputs_exact(self) -> None:
        inv = route.inventory()
        route.normal3_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL3_CASES)
        for case in route.NORMAL3_CASES:
            with self.subTest(case=case.name):
                self.assertEqual(case.subdir, "codeGen/should_run")
                self.assertNotIn(case.name, inv.noncanonical)
                source = (route.case_dir(case) / f"{case.name}.hs").read_text()
                self.assertNotIn("OPTIONS_GHC", source)
                self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                                 {case.name + ".hs", case.name + ".stdout"})

    def test_normal3_pins_fail_closed_on_drift(self) -> None:
        for case in route.NORMAL3_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_normal3_stdout_uses_independent_goldens(self) -> None:
        self.assertEqual({c.name: c.expected for c in route.NORMAL3_CASES}, {
            "cgrun010": b"7\n", "cgrun011": b"42\n",
            "cgrun012": b"42\n", "cgrun013": b'"43\\n"\n',
        })
        case = route.NORMAL3_CASES[-1]
        self.assertEqual(len(case.expected), 7)
        self.assertNotEqual(case.expected, b"43\n")
        self.assertNotEqual(case.expected, b'"43\n"\n')

    def test_normal4_declarations_hashes_and_inputs_exact(self) -> None:
        inv = route.inventory()
        route.normal4_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL4_CASES)
        for case in route.NORMAL4_CASES:
            with self.subTest(case=case.name):
                self.assertEqual(case.subdir, "codeGen/should_run")
                self.assertNotIn(case.name, inv.noncanonical)
                source = (route.case_dir(case) / f"{case.name}.hs").read_text()
                self.assertNotIn("OPTIONS_GHC", source)
                self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                                 {case.name + ".hs", case.name + ".stdout"})

    def test_normal4_pins_fail_closed_on_drift(self) -> None:
        for case in route.NORMAL4_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_normal4_stdout_uses_independent_goldens(self) -> None:
        self.assertEqual({c.name: c.expected for c in route.NORMAL4_CASES}, {
            "cgrun014": b'"-42.0 -42.0\\n"\n',
            "cgrun017": b"TrueTrueFalse", "cgrun018": b"0.46920002\n",
            "cgrun019": b"123400.0\n",
        })
        by_name = {c.name: c for c in route.NORMAL4_CASES}
        self.assertEqual(len(by_name["cgrun014"].expected), 16)
        self.assertNotEqual(by_name["cgrun014"].expected, b"-42.0 -42.0\n")
        self.assertFalse(by_name["cgrun017"].expected.endswith(b"\n"))
        self.assertNotIn("cgrun015", by_name)  # direct C putchar FFI
        self.assertNotIn("cgrun016", by_name)  # exit 1 and stderr oracle


class BatchSelectorTest(unittest.TestCase):
    """Pure batch-selector checks (no execution, no lease)."""

    def test_default_is_exactly_original_four(self) -> None:
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop(route.EXEC_BATCH_ENV, None)
            self.assertIs(route.resolve_cases(), route.CASES)
        self.assertIs(route.resolve_cases("original"), route.CASES)

    def test_opt_in_selects_exactly_provisional_four(self) -> None:
        self.assertIs(route.resolve_cases("provisional"), route.PROVISIONAL_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "provisional"}):
            self.assertIs(route.resolve_cases(), route.PROVISIONAL_CASES)

    def test_opt_in_selects_exactly_normal2_four(self) -> None:
        self.assertIs(route.resolve_cases("normal2"), route.NORMAL2_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal2"}):
            self.assertIs(route.resolve_cases(), route.NORMAL2_CASES)
        self.assertEqual([c.name for c in route.NORMAL2_CASES],
                         ["cgrun005", "cgrun006", "cgrun008", "cgrun009"])

    def test_opt_in_selects_exactly_normal3_four(self) -> None:
        self.assertIs(route.resolve_cases("normal3"), route.NORMAL3_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal3"}):
            self.assertIs(route.resolve_cases(), route.NORMAL3_CASES)
        self.assertEqual([c.name for c in route.NORMAL3_CASES],
                         ["cgrun010", "cgrun011", "cgrun012", "cgrun013"])

    def test_opt_in_selects_exactly_normal4_four(self) -> None:
        self.assertIs(route.resolve_cases("normal4"), route.NORMAL4_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal4"}):
            self.assertIs(route.resolve_cases(), route.NORMAL4_CASES)
        self.assertEqual([c.name for c in route.NORMAL4_CASES],
                         ["cgrun014", "cgrun017", "cgrun018", "cgrun019"])


    def test_unknown_batch_fails_closed(self) -> None:
        with self.assertRaises(ValueError):
            route.resolve_cases("next")
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "all"}):
            with self.assertRaises(ValueError):
                route.resolve_cases()

    def test_default_denominators_unchanged(self) -> None:
        default = route.summarize(route.inventory(), [])
        explicit = route.summarize(route.inventory(), [], cases=route.CASES)
        self.assertEqual(default, explicit)
        self.assertEqual(default["selected-bounded"], 4)
        self.assertEqual(default["cases_total"], 4)
        self.assertEqual(set(default["case-outcomes"]),
                         {"T6026", "T21624", "cgrun003", "cgrun007"})
        self.assertEqual(default["pinned-unrun"], 35)

    def test_provisional_denominators_reflect_selected_batch(self) -> None:
        summary = route.summarize(route.inventory(), [],
                                  cases=route.PROVISIONAL_CASES)
        self.assertEqual(summary["selected-bounded"], 4)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(set(summary["case-outcomes"]),
                         {"T7689", "cgrun001", "cgrun002", "cgrun004"})
        self.assertTrue(all(v == "not-run" for v in summary["case-outcomes"].values()))
        # Active batch is recorded under case-outcomes, never as pass:
        # The other opt-in batches remain pinned-unrun, inside the 223 outside
        # the active batch (which also includes the original 4).
        self.assertEqual(summary["pinned-unrun"], 31)
        self.assertEqual(summary["unrun-outcomes"],
                         {c.name: "unrun" for c in route.NORMAL2_CASES + route.NORMAL3_CASES + route.NORMAL4_CASES + route.NORMAL5_CASES + route.NORMAL6_CASES + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES})
        self.assertEqual(summary["not-run"], 223)
        self.assertFalse(set(summary["case-outcomes"]) & {"T6026", "T21624",
                                                          "cgrun003", "cgrun007"})

    def test_normal2_denominators_and_unrun_are_disjoint(self) -> None:
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL2_CASES)
        self.assertEqual(summary["scanned-all.T"], 227)
        self.assertEqual(summary["selected-bounded"], 4)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["attempted"], 0)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["pinned-unrun"], 31)
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL2_CASES})
        self.assertEqual(summary["unrun-outcomes"],
                         {c.name: "unrun" for c in route.PROVISIONAL_CASES + route.NORMAL3_CASES + route.NORMAL4_CASES + route.NORMAL5_CASES + route.NORMAL6_CASES + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES})
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))

    def test_normal3_denominators_and_unrun_are_disjoint(self) -> None:
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL3_CASES)
        self.assertEqual(summary["scanned-all.T"], 227)
        self.assertEqual(summary["selected-bounded"], 4)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["attempted"], 0)
        self.assertEqual(summary["unsupported"], 0)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["pinned-unrun"], 31)
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL3_CASES})
        self.assertEqual(summary["unrun-outcomes"],
                         {c.name: "unrun" for c in route.PROVISIONAL_CASES + route.NORMAL2_CASES + route.NORMAL4_CASES + route.NORMAL5_CASES + route.NORMAL6_CASES + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES})
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))


    def test_opt_in_selects_exactly_normal9_two(self) -> None:
        self.assertIs(route.resolve_cases("normal9"), route.NORMAL9_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal9"}):
            self.assertIs(route.resolve_cases(), route.NORMAL9_CASES)
        self.assertEqual([c.name for c in route.NORMAL9_CASES],
                         ["CmpInt16", "CmpWord16"])

    def test_normal4_denominators_and_unrun_are_disjoint(self) -> None:
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL4_CASES)
        self.assertEqual(summary["scanned-all.T"], 227)
        self.assertEqual(summary["selected-bounded"], 4)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["attempted"], 0)
        self.assertEqual(summary["unsupported"], 0)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["pinned-unrun"], 31)
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL4_CASES})
        self.assertEqual(summary["unrun-outcomes"],
                         {c.name: "unrun" for c in route.PROVISIONAL_CASES + route.NORMAL2_CASES + route.NORMAL3_CASES + route.NORMAL5_CASES + route.NORMAL6_CASES + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES})
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))


class SummarizeExecutionLabelTest(unittest.TestCase):
    """Pure execution-label checks over fabricated reports (no execution)."""

    def _pass_reports(self, name: str) -> list:
        return [route.CaseReport(name, route.NATIVE_WAY, "pass"),
                route.CaseReport(name, route.INSTALLED_LEG, "pass")]

    def _single(self, name: str, status: str) -> list:
        return [route.CaseReport(name, route.NATIVE_WAY, status)]

    def test_empty_stays_red_unverified(self) -> None:
        summary = route.summarize(route.inventory(), [])
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("RED-UNVERIFIED"),
                        f"empty batch must stay RED-UNVERIFIED: {execution}")
        self.assertIn("0/4 cases pass", execution)
        self.assertIn("not-run=4", execution)
        self.assertIn("pinned-unrun=35", execution)
        self.assertIn("leased native+JVM runs integrator-owned", execution)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["cases_pass"], 0)

    def test_all_pass(self) -> None:
        reports = []
        for case in route.CASES:
            reports.extend(self._pass_reports(case.name))
        summary = route.summarize(route.inventory(), reports)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("PASS"),
                        f"all-pass batch must be PASS: {execution}")
        self.assertIn("4/4 cases pass", execution)
        self.assertEqual(summary["cases_pass"], 4)
        # Leg counters unchanged alongside the label.
        self.assertEqual(summary["pass"], 8)
        self.assertEqual(summary["attempted"], 8)

    def test_compile_fail_is_fail(self) -> None:
        names = [c.name for c in route.CASES]
        reports = self._pass_reports(names[0]) + self._single(names[1], "compile-fail")
        summary = route.summarize(route.inventory(), reports)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("FAIL"), execution)
        self.assertIn("compile-fail=1", execution)
        self.assertIn("1/4 cases pass", execution)
        self.assertEqual(summary["cases_pass"], 1)

    def test_runtime_diff_fail_is_fail(self) -> None:
        names = [c.name for c in route.CASES]
        reports = self._pass_reports(names[0]) + self._single(names[1], "runtime-diff-fail")
        summary = route.summarize(route.inventory(), reports)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("FAIL"), execution)
        self.assertIn("runtime-diff-fail=1", execution)

    def test_unsupported_alone_is_unsupported(self) -> None:
        names = [c.name for c in route.CASES]
        reports = self._single(names[0], "unsupported")
        summary = route.summarize(route.inventory(), reports)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("UNSUPPORTED"), execution)
        self.assertIn("unsupported=1", execution)
        self.assertIn("not-run=3", execution)
        self.assertEqual(summary["unsupported"], 1)
        self.assertEqual(summary["not-run"], 223)

    def test_mixed_outcomes_distinct(self) -> None:
        names = [c.name for c in route.CASES]
        reports = (
            self._pass_reports(names[0])
            + self._single(names[1], "compile-fail")
            + self._single(names[2], "runtime-diff-fail")
            + self._single(names[3], "unsupported")
        )
        summary = route.summarize(route.inventory(), reports)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("FAIL"), execution)
        self.assertIn("1/4 cases pass", execution)
        self.assertIn("compile-fail=1", execution)
        self.assertIn("runtime-diff-fail=1", execution)
        self.assertIn("unsupported=1", execution)
        self.assertIn("red-unverified=0", execution)
        self.assertIn("not-run=0", execution)
        self.assertEqual(summary["cases_pass"], 1)

    def test_partial_pass_without_fail_stays_red(self) -> None:
        names = [c.name for c in route.CASES]
        reports = self._pass_reports(names[0])
        summary = route.summarize(route.inventory(), reports)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("RED-UNVERIFIED"), execution)
        self.assertIn("1/4 cases pass", execution)
        self.assertIn("not-run=3", execution)

    def test_provisional_batch_denominators(self) -> None:
        summary = route.summarize(route.inventory(), [],
                                  cases=route.PROVISIONAL_CASES)
        execution = str(summary["execution"])
        self.assertTrue(execution.startswith("RED-UNVERIFIED"), execution)
        self.assertIn("0/4 cases pass", execution)
        self.assertIn("pinned-unrun=31", execution)

    def test_normal2_mixed_outcomes_are_selected_cases_only(self) -> None:
        names = [c.name for c in route.NORMAL2_CASES]
        reports = (self._pass_reports(names[0])
                   + self._single(names[1], "compile-fail")
                   + self._single(names[2], "runtime-diff-fail")
                   + self._single(names[3], "unsupported"))
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL2_CASES)
        self.assertEqual(summary["case-outcomes"], dict(zip(names, [
            "pass", "compile-fail", "runtime-diff-fail", "unsupported"])))
        self.assertEqual(summary["cases_pass"], 1)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["unsupported"], 1)
        self.assertTrue(summary["execution"].startswith("FAIL"))
        self.assertIn("1/4 cases pass", summary["execution"])

    def test_normal2_single_leg_cannot_pass(self) -> None:
        name = route.NORMAL2_CASES[0].name
        summary = route.summarize(route.inventory(),
                                  self._single(name, "pass"), cases=route.NORMAL2_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][name], "red-unverified")
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_normal3_mixed_outcomes_are_selected_cases_only(self) -> None:
        names = [c.name for c in route.NORMAL3_CASES]
        reports = (self._pass_reports(names[0])
                   + self._single(names[1], "compile-fail")
                   + self._single(names[2], "runtime-diff-fail")
                   + self._single(names[3], "unsupported"))
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL3_CASES)
        self.assertEqual(summary["case-outcomes"], dict(zip(names, [
            "pass", "compile-fail", "runtime-diff-fail", "unsupported"])))
        self.assertEqual(summary["cases_pass"], 1)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["unsupported"], 1)
        self.assertTrue(summary["execution"].startswith("FAIL"))
        self.assertIn("1/4 cases pass", summary["execution"])

    def test_normal3_single_leg_cannot_pass(self) -> None:
        name = route.NORMAL3_CASES[0].name
        summary = route.summarize(route.inventory(),
                                  self._single(name, "pass"), cases=route.NORMAL3_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][name], "red-unverified")
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_normal4_mixed_outcomes_are_selected_cases_only(self) -> None:
        names = [c.name for c in route.NORMAL4_CASES]
        reports = (self._pass_reports(names[0])
                   + self._single(names[1], "compile-fail")
                   + self._single(names[2], "runtime-diff-fail")
                   + self._single(names[3], "unsupported"))
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL4_CASES)
        self.assertEqual(summary["case-outcomes"], dict(zip(names, [
            "pass", "compile-fail", "runtime-diff-fail", "unsupported"])))
        self.assertEqual(summary["cases_pass"], 1)
        self.assertEqual(summary["cases_total"], 4)
        self.assertEqual(summary["not-run"], 223)
        self.assertEqual(summary["unsupported"], 1)
        self.assertTrue(summary["execution"].startswith("FAIL"))
        self.assertIn("1/4 cases pass", summary["execution"])

    def test_normal4_single_leg_cannot_pass(self) -> None:
        name = route.NORMAL4_CASES[0].name
        summary = route.summarize(route.inventory(),
                                  self._single(name, "pass"), cases=route.NORMAL4_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][name], "red-unverified")
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))



class RecordedBytesTest(unittest.TestCase):
    """Pure byte-comparison checks (no execution, no lease)."""

    def test_compare_accepts_golden_bytes(self) -> None:
        for case in route.CASES:
            ok, _ = route.compare_case_legs(
                case, case.expected, case.expected, b"", b"", 0, 0)
            self.assertTrue(ok, f"{case.name}: identical golden bytes must agree")

    def test_compare_rejects_equal_length_different_bytes(self) -> None:
        # Same LENGTH is not equality: b"12\n" is len 3 like b"11\n".
        case = next(c for c in route.CASES if c.name == "T6026")
        ok, why = route.compare_case_legs(
            case, b"11\n", b"12\n", b"", b"", 0, 0)
        self.assertFalse(ok, f"summary-level equality must never pass: {why}")

    def test_compare_rejects_nonempty_stderr(self) -> None:
        case = next(c for c in route.CASES if c.name == "cgrun003")
        ok, _ = route.compare_case_legs(
            case, case.expected, case.expected, b"warn\n", b"", 0, 0)
        self.assertFalse(ok, "non-empty stderr must fail even with golden stdout")

    def test_compare_rejects_nonzero_exit(self) -> None:
        case = next(c for c in route.CASES if c.name == "cgrun007")
        ok, _ = route.compare_case_legs(
            case, case.expected, case.expected, b"", b"", 0, 1)
        self.assertFalse(ok, "non-zero exit must fail even with golden stdout")

    def test_legs_agree_reads_recorded_bytes(self) -> None:
        case = next(c for c in route.CASES if c.name == "T21624")
        mk = lambda out, err, rc: route.StageEvidence(
            argv=["x"], returncode=rc, stdout=out, stderr=err)  # noqa: E731
        native_rep = route.CaseReport(case.name, route.NATIVE_WAY, "pass",
                                      stages={"compile": mk(b"", b"", 0),
                                              "run": mk(case.expected, b"", 0)})
        jvm_rep = route.CaseReport(case.name, route.INSTALLED_LEG, "pass",
                                   stages={"compile": mk(b"", b"", 0),
                                           "copied-run": mk(b"False\n", b"", 0)})
        ok, _ = route.legs_agree(case, native_rep, jvm_rep)
        self.assertFalse(ok, "legs_agree must use recorded bytes, not status fields")
        jvm_rep.stages["copied-run"] = mk(case.expected, b"", 0)
        ok, _ = route.legs_agree(case, native_rep, jvm_rep)
        self.assertTrue(ok, "matching recorded bytes must agree")

    def test_selected_cases_map_to_correct_files(self) -> None:
        by_name = {c.name: c.subdir for c in route.CASES}
        self.assertEqual(by_name, {
            "T6026": "primops/should_run",
            "T21624": "primops/should_run",
            "cgrun003": "codeGen/should_run",
            "cgrun007": "codeGen/should_run",
        })

    def test_provisional_cases_map_to_correct_files(self) -> None:
        by_name = {c.name: c.subdir for c in route.PROVISIONAL_CASES}
        self.assertEqual(by_name, {
            "T7689": "primops/should_run",
            "cgrun001": "codeGen/should_run",
            "cgrun002": "codeGen/should_run",
            "cgrun004": "codeGen/should_run",
        })

    def test_provisional_compare_accepts_golden_bytes(self) -> None:
        for case in route.PROVISIONAL_CASES:
            ok, _ = route.compare_case_legs(
                case, case.expected, case.expected, b"", b"", 0, 0)
            self.assertTrue(ok, f"{case.name}: identical golden bytes must agree")

    def test_normal2_compare_checks_actual_bytes(self) -> None:
        for case in route.NORMAL2_CASES:
            with self.subTest(case=case.name):
                ok, _ = route.compare_case_legs(
                    case, case.expected, case.expected, b"", b"", 0, 0)
                self.assertTrue(ok)
                wrong = b"0" + case.expected[1:]
                self.assertEqual(len(wrong), len(case.expected))
                ok, _ = route.compare_case_legs(
                    case, case.expected, wrong, b"", b"", 0, 0)
                self.assertFalse(ok)

    def test_normal3_compare_checks_actual_bytes(self) -> None:
        for case in route.NORMAL3_CASES:
            with self.subTest(case=case.name):
                ok, _ = route.compare_case_legs(
                    case, case.expected, case.expected, b"", b"", 0, 0)
                self.assertTrue(ok)
                wrong = b"0" + case.expected[1:]
                self.assertEqual(len(wrong), len(case.expected))
                ok, _ = route.compare_case_legs(
                    case, case.expected, wrong, b"", b"", 0, 0)
                self.assertFalse(ok)

    def test_normal4_compare_checks_actual_bytes(self) -> None:
        for case in route.NORMAL4_CASES:
            with self.subTest(case=case.name):
                ok, _ = route.compare_case_legs(
                    case, case.expected, case.expected, b"", b"", 0, 0)
                self.assertTrue(ok)
                wrong = (b"1" if case.expected.startswith(b"0") else b"0") + case.expected[1:]
                self.assertEqual(len(wrong), len(case.expected))
                ok, _ = route.compare_case_legs(
                    case, case.expected, wrong, b"", b"", 0, 0)
                self.assertFalse(ok)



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

    def _resultdir(self) -> Path:
        """Caller-owned resultdir when GHC_JVM_EXEC_RESULTDIR is set.

        Owned dir: per-case child dirs retained, never cleaned (caller
        evidence). Default tmp still cleans up after itself.
        """
        owned_env = os.environ.get("GHC_JVM_EXEC_RESULTDIR")
        if owned_env:
            owned = Path(owned_env) / self.id().replace(".", "_")
            owned.mkdir(parents=True, exist_ok=True)
            return owned
        owned = Path(tempfile.mkdtemp(prefix="exec-evidence-"))
        self.addCleanup(shutil.rmtree, owned, True)
        return owned

    def _check_stage_files(self, rdir: Path, rep: route.CaseReport) -> None:
        for stage_name, sev in rep.stages.items():
            # Exact per-leg match: a "{case}-*" glob would read the OTHER
            # leg's compile evidence once both legs persist.
            metas = sorted(rdir.glob(f"{rep.name}-{rep.leg}-{stage_name}.json"))
            self.assertEqual(len(metas), 1,
                             f"{rep.name} {rep.leg}: want exactly one persisted "
                             f"{stage_name} evidence file, found {len(metas)}")
            raw_out = metas[0].with_name(metas[0].name[:-len(".json")] + ".stdout")
            raw_err = metas[0].with_name(metas[0].name[:-len(".json")] + ".stderr")
            self.assertTrue(raw_out.is_file(), f"missing raw stdout for {stage_name}")
            self.assertTrue(raw_err.is_file(), f"missing raw stderr for {stage_name}")
            self.assertEqual(raw_out.read_bytes(), sev.stdout,
                             f"{stage_name}: persisted stdout != recorded bytes")
            self.assertEqual(raw_err.read_bytes(), sev.stderr,
                             f"{stage_name}: persisted stderr != recorded bytes")
            # Untruncated evidence must fit the cap; truncated must say so.
            if not sev.stdout_truncated:
                self.assertLessEqual(len(sev.stdout), route.EVIDENCE_BYTES_CAP)
            if not sev.stderr_truncated:
                self.assertLessEqual(len(sev.stderr), route.EVIDENCE_BYTES_CAP)

    def _check_report(self, rep: route.CaseReport, case: route.Case,
                      rdir: Path, expect_jdk: bool) -> None:
        self.assertTrue(rep.cleanup_owned, f"{rep.name} {rep.leg}: owned scratch not cleaned")
        cev = rep.stages.get("compile")
        self.assertIsNotNone(cev, f"{rep.name} {rep.leg}: compile evidence must be retained")
        assert cev is not None
        self.assertEqual(cev.returncode, 0,
                         f"{rep.name} {rep.leg}: compile failed: {rep.note}")
        self.assertEqual(cev.source_sha256, case.hs_sha256,
                         f"{rep.name} {rep.leg}: staged source hash != upstream .hs hash")
        self.assertTrue(cev.argv, f"{rep.name} {rep.leg}: compile argv not recorded")
        run_ev = rep.stages.get("copied-run") or rep.stages.get("run")
        self.assertIsNotNone(run_ev, f"{rep.name} {rep.leg}: no run evidence")
        assert run_ev is not None
        # Byte-level acceptance on ACTUAL recorded bytes (finding 5):
        # upstream exact golden, stderr empty, exit 0, clean end, no
        # fatal report -- never lengths.
        self.assertIsNone(run_ev.ended, f"{rep.name} {rep.leg}: run ended {run_ev.ended}")
        self.assertIsNone(run_ev.fatal, f"{rep.name} {rep.leg}: fatal report present")
        self.assertEqual(run_ev.returncode, 0, f"{rep.name} {rep.leg}: exit != 0")
        self.assertEqual(run_ev.stderr, b"", f"{rep.name} {rep.leg}: stderr not empty")
        self.assertEqual(run_ev.stdout, case.expected,
                         f"{rep.name} {rep.leg}: recorded bytes != upstream golden")
        self.assertEqual(rep.status, "pass", f"{rep.name} {rep.leg}: {rep.note}")
        self._check_stage_files(rdir, rep)
        if expect_jdk:
            self.assertIsNotNone(rep.jdk, f"{rep.name} {rep.leg}: JDK evidence missing")
            assert rep.jdk is not None
            self.assertTrue(rep.jdk.java_argv0, "JDK argv0 not recorded")
            self.assertTrue(rep.jdk.java_resolved, "resolved java not recorded")
            # Derivation/pin asserts (legacy JAVA_HOME booleans exist but
            # prove nothing): the JDK must come from the install record,
            # carry its binary pin, and verify.
            self.assertTrue(rep.jdk.jdk_home, "install jdk_home not recorded")
            self.assertTrue(rep.jdk.java_sha256, "java binary pin not recorded")
            self.assertTrue(rep.jdk.verified, f"install JDK not verified: {rep.jdk.note}")
            jdk_metas = sorted(rdir.glob(f"{rep.name}-{rep.leg}-jdk.json"))
            self.assertEqual(len(jdk_metas), 1,
                             f"{rep.name} {rep.leg}: want exactly one persisted "
                             f"jdk.json, found {len(jdk_metas)}")
        else:
            self.assertFalse(sorted(rdir.glob(f"{rep.name}-{rep.leg}-jdk.json")),
                             f"{rep.name} {rep.leg}: unexpected jdk.json for native leg")

    def _check_native_before_installed(self, rep: route.CaseReport,
                                       case: route.Case, ghc: Path, rdir: Path) -> None:
        """Require the stdio singleton's independent positive native evidence."""
        self.assertEqual((rep.name, rep.leg), (case.name, route.NATIVE_WAY))
        self.assertEqual(set(rep.stages), {"compile", "run"})
        self._check_report(rep, case, rdir, expect_jdk=False)
        compile_ev, run_ev = rep.stages["compile"], rep.stages["run"]
        binary = str(Path(compile_ev.cwd) / "prog")
        self.assertEqual(compile_ev.argv, [str(ghc), *route.NATIVE_COMMON_FLAGS,
            "-outputdir", "out", "-o", binary, case.name + ".hs"])
        self.assertEqual(rep.stage_extra.get("compile"), {
            "native_ghc": str(ghc), "native_ghc_sha256": route.NATIVE_GHC_SHA256})
        self.assertEqual(run_ev.argv, [binary])
        self.assertEqual(run_ev.stdin_sha256, route.EMPTY_SHA256)
        self.assertEqual(rep.native_bytes, len(case.expected))
        for stage in (compile_ev, run_ev):
            self.assertIsNone(stage.ended)
            self.assertIsNone(stage.fatal)
            self.assertFalse(stage.stdout_truncated or stage.stderr_truncated)

    def _paired_case(self, name: str,
                     pool: tuple[route.Case, ...] | None = None, *,
                     native_first: bool = False) -> None:
        """One paired test per case: native first (required), then JVM.

        The native leg must pass independently BEFORE the JVM leg can
        qualify anything: a native failure marks the JVM unqualified and
        fails the case. Both legs' recorded bytes must then agree with
        each other and the upstream golden. ``pool`` is the active batch
        (default: exactly the original CASES).
        """
        active = route.CASES if pool is None else pool
        case = next(c for c in active if c.name == name)
        ghc = self._native_ghc(self)
        if ghc is None:
            return
        cmd = self._demo_cmd(self)
        if cmd is None:
            return
        rdir = self._resultdir()
        if native_first:
            reports = route.run_case(case, demo_cmd=cmd, native_ghc=ghc,
                                     legs=("native",), resultdir=rdir)
            self.assertEqual(len(reports), 1, f"{name}: native report missing/ambiguous")
            self._check_native_before_installed(reports[0], case, ghc, rdir)
            reports += route.run_case(case, demo_cmd=cmd, native_ghc=ghc,
                                      legs=("installed",), resultdir=rdir)
        else:
            reports = route.run_case(case, demo_cmd=cmd, native_ghc=ghc,
                                     legs=("native", "installed"), resultdir=rdir)
        by_leg = {r.leg: r for r in reports}
        native = by_leg.get(route.NATIVE_WAY)
        jvm = by_leg.get(route.INSTALLED_LEG)
        self.assertIsNotNone(native, f"{name}: native leg missing")
        self.assertIsNotNone(jvm, f"{name}: installed leg missing")
        assert native is not None and jvm is not None
        self.assertGreater(native.native_bytes, 0, f"{name}: missing native bytes")
        self._check_report(native, case, rdir, expect_jdk=False)
        self.assertEqual(native.status, "pass",
                         f"{name}: native leg must pass before JVM qualifies: {native.note}")
        self.assertIsNotNone(jvm.jar_sha256, f"{name}: missing jar sha evidence")
        self.assertGreater(jvm.copied_run_bytes, 0, f"{name}: missing copied-run bytes")
        self._check_report(jvm, case, rdir, expect_jdk=True)
        ok, why = route.legs_agree(case, native, jvm)
        self.assertTrue(ok, f"{name}: legs disagree: {why}")
        self.assertEqual(jvm.status, "pass", f"{name}: jvm leg: {jvm.note}")

    def test_T6026(self) -> None:
        self._paired_case("T6026")

    def test_T21624(self) -> None:
        self._paired_case("T21624")

    def test_cgrun003(self) -> None:
        self._paired_case("cgrun003")

    def test_cgrun007(self) -> None:
        self._paired_case("cgrun007")

    def _require_provisional_opt_in(self, test: unittest.TestCase) -> bool:
        """Gate the next batch: without the explicit opt-in it stays
        UNRUN (loud skip, never pass). An unknown selector fails closed."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(test, f"batch refused (fail closed): {e}")
            return False
        if active is not route.PROVISIONAL_CASES:
            loud_skip(test, f"{route.EXEC_BATCH_ENV} != "
                            f"{route.PROVISIONAL_BATCH!r}: next batch stays "
                            "UNRUN until the opt-in leased batch (never pass)")
            return False
        return True

    def _paired_provisional(self, name: str) -> None:
        """Next-batch entry: the SAME real run_case legs, provisional pool."""
        if not self._require_provisional_opt_in(self):
            return
        self._paired_case(name, pool=route.PROVISIONAL_CASES)

    def test_provisional_T7689(self) -> None:
        self._paired_provisional("T7689")

    def test_provisional_cgrun001(self) -> None:
        self._paired_provisional("cgrun001")

    def test_provisional_cgrun002(self) -> None:
        self._paired_provisional("cgrun002")

    def test_provisional_cgrun004(self) -> None:
        self._paired_provisional("cgrun004")

    def _paired_normal2(self, name: str) -> None:
        """Explicit opt-in; same native-first fresh-source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL2_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL2_BATCH!r}: "
                            "normal2 stays UNRUN until the opt-in leased batch (never pass)")
            return
        self._paired_case(name, pool=route.NORMAL2_CASES)

    def test_normal2_cgrun005(self) -> None:
        self._paired_normal2("cgrun005")

    def test_normal2_cgrun006(self) -> None:
        self._paired_normal2("cgrun006")

    def test_normal2_cgrun008(self) -> None:
        self._paired_normal2("cgrun008")

    def test_normal2_cgrun009(self) -> None:
        self._paired_normal2("cgrun009")

    def _paired_normal3(self, name: str) -> None:
        """Explicit opt-in; same native-first fresh-source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL3_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL3_BATCH!r}: "
                            "normal3 stays UNRUN until the opt-in leased batch (never pass)")
            return
        self._paired_case(name, pool=route.NORMAL3_CASES)

    def test_normal3_cgrun010(self) -> None:
        self._paired_normal3("cgrun010")

    def test_normal3_cgrun011(self) -> None:
        self._paired_normal3("cgrun011")

    def test_normal3_cgrun012(self) -> None:
        self._paired_normal3("cgrun012")

    def test_normal3_cgrun013(self) -> None:
        self._paired_normal3("cgrun013")

    def _paired_normal4(self, name: str) -> None:
        """Explicit opt-in; same native-first fresh-source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL4_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL4_BATCH!r}: "
                            "normal4 stays UNRUN until the opt-in leased batch (never pass)")
            return
        self._paired_case(name, pool=route.NORMAL4_CASES)

    def test_normal4_cgrun014(self) -> None:
        self._paired_normal4("cgrun014")

    def test_normal4_cgrun017(self) -> None:
        self._paired_normal4("cgrun017")

    def test_normal4_cgrun018(self) -> None:
        self._paired_normal4("cgrun018")

    def test_normal4_cgrun019(self) -> None:
        self._paired_normal4("cgrun019")


    def _paired_normal5(self, name: str) -> None:
        """Explicit opt-in; same native-first fresh-source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL5_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL5_BATCH!r}: "
                            "normal5 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.normal5_declarations_exact(route.inventory())
        route.verify_case_hashes(route.NORMAL5_CASES)
        self._paired_case(name, pool=route.NORMAL5_CASES)

    def test_normal5_cgrun020(self) -> None:
        self._paired_normal5("cgrun020")

    def test_normal5_cgrun024(self) -> None:
        self._paired_normal5("cgrun024")

    def test_normal5_cgrun027(self) -> None:
        self._paired_normal5("cgrun027")

    def test_normal5_cgrun028(self) -> None:
        self._paired_normal5("cgrun028")


    def _paired_normal6(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL6_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL6_BATCH!r}: "
                            "normal6 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.normal6_declarations_exact(route.inventory())
        route.verify_case_hashes(route.NORMAL6_CASES)
        self._paired_case(name, pool=route.NORMAL6_CASES)

    def test_normal6_cgrun031(self) -> None:
        self._paired_normal6("cgrun031")

    def test_normal6_cgrun032(self) -> None:
        self._paired_normal6("cgrun032")


    def _paired_primops8(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.PRIMOPS8_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.PRIMOPS8_BATCH!r}: "
                            "primops8 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.primops8_declarations_exact(route.inventory())
        route.verify_case_hashes(route.PRIMOPS8_CASES)
        self._paired_case(name, pool=route.PRIMOPS8_CASES)

    def test_primops8_CmpInt8(self) -> None:
        self._paired_primops8("CmpInt8")

    def test_primops8_CmpWord8(self) -> None:
        self._paired_primops8("CmpWord8")


    def _paired_primops8arith(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.PRIMOPS8_ARITH_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.PRIMOPS8_ARITH_BATCH!r}: "
                            "primops8arith stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.primops8arith_declarations_exact(route.inventory())
        route.verify_case_hashes(route.PRIMOPS8_ARITH_CASES)
        self._paired_case(name, pool=route.PRIMOPS8_ARITH_CASES)

    def test_primops8arith_ArithInt8(self) -> None:
        self._paired_primops8arith("ArithInt8")

    def test_primops8arith_ArithWord8(self) -> None:
        self._paired_primops8arith("ArithWord8")

    def _paired_normal7(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL7_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL7_BATCH!r}: "
                            "normal7 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.normal7_declarations_exact(route.inventory())
        route.verify_case_hashes(route.NORMAL7_CASES)
        self._paired_case(name, pool=route.NORMAL7_CASES)

    def test_normal7_cgrun033(self) -> None:
        self._paired_normal7("cgrun033")

    def test_normal7_cgrun037(self) -> None:
        self._paired_normal7("cgrun037")

    def _paired_normal8(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL8_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL8_BATCH!r}: "
                            "normal8 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.normal8_declarations_exact(route.inventory())
        route.verify_case_hashes(route.NORMAL8_CASES)
        self._paired_case(name, pool=route.NORMAL8_CASES)

    def test_normal8_cgrun039(self) -> None:
        self._paired_normal8("cgrun039")

    def test_normal8_cgrun040(self) -> None:
        self._paired_normal8("cgrun040")

    def _paired_normal9(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL9_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL9_BATCH!r}: "
                            "normal9 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.normal9_declarations_exact(route.inventory())
        route.verify_case_hashes(route.NORMAL9_CASES)
        self._paired_case(name, pool=route.NORMAL9_CASES)

    def test_normal9_CmpInt16(self) -> None:
        self._paired_normal9("CmpInt16")

    def test_normal9_CmpWord16(self) -> None:
        self._paired_normal9("CmpWord16")

    def _paired_normal10(self, name: str) -> None:
        """Explicit two-case opt-in; unchanged native-first source/JAR legs."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.NORMAL10_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.NORMAL10_BATCH!r}: "
                            "normal10 stays UNRUN until the opt-in leased batch (never pass)")
            return
        route.normal10_declarations_exact(route.inventory())
        route.verify_case_hashes(route.NORMAL10_CASES)
        self._paired_case(name, pool=route.NORMAL10_CASES)

    def test_normal10_CmpInt32(self) -> None:
        self._paired_normal10("CmpInt32")

    def test_normal10_CmpWord32(self) -> None:
        self._paired_normal10("CmpWord32")

    def test_stdio_cgrun015(self) -> None:
        """Candidate paired tooling only; the official harness stays separate."""
        try:
            active = route.resolve_cases()
        except ValueError as e:
            loud_skip(self, f"batch refused (fail closed): {e}")
            return
        if active is not route.STDIO_CASES:
            loud_skip(self, f"{route.EXEC_BATCH_ENV} != {route.STDIO_BATCH!r}: "
                            "stdio stays UNRUN until the opt-in leased singleton")
            return
        route.stdio_declarations_exact(route.inventory())
        route.verify_case_hashes(active)
        self._paired_case("cgrun015", pool=active, native_first=True)


class Normal2EntryPointTest(unittest.TestCase):
    """Pure entrypoint/gate probes; run_case is never executed here."""

    def test_opt_in_routes_four_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal2"}):
            for case in route.NORMAL2_CASES:
                test = ExecRoute(f"test_normal2_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL2_CASES)

    def test_missing_opt_in_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "original"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal2_cgrun005")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal2_cgrun005()
            run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal2"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal2_cgrun005")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal2_cgrun005()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()

    def test_unknown_selector_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "all"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal2_cgrun005")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal2_cgrun005()
            run.assert_not_called()


class Normal3EntryPointTest(unittest.TestCase):
    """Pure entrypoint/gate probes; run_case is never executed here."""

    def test_opt_in_routes_four_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal3"}):
            for case in route.NORMAL3_CASES:
                test = ExecRoute(f"test_normal3_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL3_CASES)

    def test_missing_opt_in_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "original"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal3_cgrun010")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal3_cgrun010()
            run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal3"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal3_cgrun010")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal3_cgrun010()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()

    def test_unknown_selector_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "all"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal3_cgrun010")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal3_cgrun010()
            run.assert_not_called()


class Normal4EntryPointTest(unittest.TestCase):
    """Pure entrypoint/gate probes; run_case is never executed here."""

    def test_opt_in_routes_four_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal4"}):
            for case in route.NORMAL4_CASES:
                test = ExecRoute(f"test_normal4_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL4_CASES)

    def test_missing_opt_in_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "original"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal4_cgrun014")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal4_cgrun014()
            run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal4"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal4_cgrun014")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal4_cgrun014()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()

    def test_unknown_selector_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "all"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal4_cgrun014")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal4_cgrun014()
            run.assert_not_called()


class Normal5ContractTest(unittest.TestCase):
    """Pure pins, refusal and byte-oracle checks; no Haskell is executed."""

    def test_exact_declarations_hashes_and_input_pairs(self) -> None:
        inv = route.inventory()
        route.normal5_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL5_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.NORMAL5_CASES}, {
            "cgrun020": b"-1\n", "cgrun024": b"False",
            "cgrun027": b"58\n", "cgrun028": b"42\n",
        })
        for case in route.NORMAL5_CASES:
            self.assertEqual(case.subdir, "codeGen/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            source = (route.case_dir(case) / f"{case.name}.hs").read_text()
            self.assertNotIn("OPTIONS_GHC", source)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})
        # Selected prospectively: array-package modules are not in this
        # slice's current base-only boot-library snapshot.
        self.assertNotIn("cgrun026", {c.name for c in route.NORMAL5_CASES})

    def test_pins_and_wrong_declaration_location_fail_closed(self) -> None:
        for case in route.NORMAL5_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_changed_flags_and_duplicate_declaration_refused(self) -> None:
        case = route.NORMAL5_CASES[0]
        original = route.CODEGEN_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="normal5-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "CODEGEN_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.normal5_declarations_exact(route.inventory())

    def test_overlap_and_companion_files_refused(self) -> None:
        inv = route.inventory()
        with mock.patch.object(route, "NORMAL5_CASES", (route.NORMAL4_CASES[0],)):
            with self.assertRaisesRegex(ValueError, "overlaps"):
                route.normal5_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="normal5-companion-") as raw:
            directory = Path(raw)
            for case in route.NORMAL5_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "cgrun020.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.normal5_declarations_exact(inv)

    def test_explicit_selector_and_unrun_denominators(self) -> None:
        self.assertIs(route.resolve_cases("normal5"), route.NORMAL5_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal5"}):
            self.assertIs(route.resolve_cases(), route.NORMAL5_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL5_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 4, 0, 0, 223, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL5_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL6_CASES + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 31)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_single_leg_never_qualifies_and_mixed_failures_stay_failures(self) -> None:
        names = [c.name for c in route.NORMAL5_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.NORMAL5_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        reports = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        reports += [route.CaseReport(name, route.NATIVE_WAY, status)
                    for name, status in zip(names[1:],
                        ("compile-fail", "runtime-diff-fail", "unsupported"))]
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL5_CASES)
        self.assertEqual(summary["case-outcomes"], dict(zip(names, (
            "pass", "compile-fail", "runtime-diff-fail", "unsupported"))))
        self.assertEqual(summary["cases_pass"], 1)
        self.assertTrue(summary["execution"].startswith("FAIL (1/4"))

    def test_exact_oracle_bytes_stderr_status_and_no_newline(self) -> None:
        for case in route.NORMAL5_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))
        case = next(c for c in route.NORMAL5_CASES if c.name == "cgrun024")
        self.assertFalse(route.compare_case_legs(
            case, case.expected, b"False\n", b"", b"", 0, 0)[0])


class Normal5EntryPointTest(unittest.TestCase):
    """Pure entrypoint/gate probes; run_case is never executed here."""

    def test_opt_in_routes_four_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal5"}):
            for case in route.NORMAL5_CASES:
                test = ExecRoute(f"test_normal5_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL5_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal5"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("normal5_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_normal5_cgrun020")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_normal5_cgrun020()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_opt_in_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "original"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal5_cgrun020")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal5_cgrun020()
            run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal5"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal5_cgrun020")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal5_cgrun020()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()

    def test_unknown_selector_loud_skips_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "all"}), \
                mock.patch.object(route, "run_case") as run:
            test = ExecRoute("test_normal5_cgrun020")
            with self.assertRaises(unittest.SkipTest):
                test.test_normal5_cgrun020()
            run.assert_not_called()


class Normal6ContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification."""

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.normal6_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL6_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.NORMAL6_CASES}, {
            "cgrun031": b"35\n35\n", "cgrun032": b"42\n",
        })
        lines = route.CODEGEN_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.NORMAL6_CASES, (37, 38)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "codeGen/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})
        # These numbers do not name runnable cases in the pinned suite;
        # absence is not an executed unsupported result.
        self.assertTrue({"cgrun029", "cgrun030"}.isdisjoint(inv.codegen_names))

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.NORMAL6_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.NORMAL6_CASES[0]
        original = route.CODEGEN_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="normal6-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "CODEGEN_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.normal6_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "NORMAL6_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.normal6_declarations_exact(inv)
        with mock.patch.object(route, "NORMAL6_CASES", (route.NORMAL6_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.normal6_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="normal6-companion-") as raw:
            directory = Path(raw)
            for case in route.NORMAL6_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "cgrun031.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.normal6_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("normal6"), route.NORMAL6_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal6"}):
            self.assertIs(route.resolve_cases(), route.NORMAL6_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL6_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL6_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.NORMAL6_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.NORMAL6_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.NORMAL6_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL6_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.NORMAL6_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))


class Normal6EntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal6"}):
            for case in route.NORMAL6_CASES:
                test = ExecRoute(f"test_normal6_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL6_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal6"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("normal6_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_normal6_cgrun031")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_normal6_cgrun031()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_normal6_cgrun031")
                with self.assertRaises(unittest.SkipTest):
                    test.test_normal6_cgrun031()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal6"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal6_cgrun031")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")), \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")):
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal6_cgrun031()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
            run.assert_not_called()


class Primops8ContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification."""

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.primops8_declarations_exact(inv)
        route.verify_case_hashes(route.PRIMOPS8_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.PRIMOPS8_CASES}, {
            "CmpInt8": b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n",
            "CmpWord8": b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n",
        })
        lines = route.PRIMOPS_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.PRIMOPS8_CASES, (28, 29)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "primops/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.PRIMOPS8_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="codeGen/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.PRIMOPS8_CASES[0]
        original = route.PRIMOPS_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="primops8-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "PRIMOPS_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.primops8_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES,
                        route.NORMAL6_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "PRIMOPS8_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.primops8_declarations_exact(inv)
        with mock.patch.object(route, "PRIMOPS8_CASES", (route.PRIMOPS8_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.primops8_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="primops8-companion-") as raw:
            directory = Path(raw)
            for case in route.PRIMOPS8_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "CmpInt8.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.primops8_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("primops8"), route.PRIMOPS8_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8"}):
            self.assertIs(route.resolve_cases(), route.PRIMOPS8_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.PRIMOPS8_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.PRIMOPS8_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.NORMAL6_CASES
                                     + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.PRIMOPS8_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.PRIMOPS8_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.PRIMOPS8_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.PRIMOPS8_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.PRIMOPS8_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))


class Primops8EntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8"}):
            for case in route.PRIMOPS8_CASES:
                test = ExecRoute(f"test_primops8_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.PRIMOPS8_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("primops8_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_primops8_CmpInt8")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_primops8_CmpInt8()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_primops8_CmpInt8")
                with self.assertRaises(unittest.SkipTest):
                    test.test_primops8_CmpInt8()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_primops8_CmpInt8")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")), \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as demo_resolver:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_primops8_CmpInt8()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    if missing == "native":
                        demo_resolver.assert_not_called()
                    else:
                        demo_resolver.assert_called_once_with()
            run.assert_not_called()


class Primops8ArithContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification."""

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.primops8arith_declarations_exact(inv)
        route.verify_case_hashes(route.PRIMOPS8_ARITH_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.PRIMOPS8_ARITH_CASES}, {
            "ArithInt8": (b"Pass: passing Int8# on the stack\nPass: negateInt8#\n"
                          b"Pass: plusInt8#\nPass: subInt8#\nPass: timesInt8#\n"
                          b"Pass: remInt8#\nPass: quotInt8#\nPass: quotRemInt8#\n"),
            "ArithWord8": (b"Pass: passing Word8# on the stack\nPass: notWord8#\n"
                           b"Pass: plusWord8#\nPass: subWord8#\nPass: timesWord8#\n"
                           b"Pass: remWord8#\nPass: quotWord8#\nPass: quotRemWord8#\n"),
        })
        lines = route.PRIMOPS_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.PRIMOPS8_ARITH_CASES, (21, 22)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "primops/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_original_language_pragmas_base_imports_and_no_harness_inputs(self) -> None:
        for case in route.PRIMOPS8_ARITH_CASES:
            with self.subTest(case=case.name):
                source = (route.case_dir(case) / (case.name + ".hs")).read_text()
                self.assertNotIn("OPTIONS_GHC", source)
                self.assertEqual([line for line in source.splitlines()
                                  if line.startswith("{-# LANGUAGE")], [
                    "{-# LANGUAGE BangPatterns #-}", "{-# LANGUAGE MagicHash #-}",
                    "{-# LANGUAGE UnboxedTuples #-}"])
                imports = [line for line in source.splitlines() if line.startswith("import ")]
                expected = (["import Data.Int"] if case.name == "ArithInt8" else
                            ["import Data.Word", "import Data.Bits"])
                self.assertEqual(imports, expected + ["import Data.List (findIndex)", "import GHC.Exts"])
                self.assertIn("{-# NOINLINE addMany# #-}", source)
                self.assertIn("{-# NOINLINE apply3 #-}", source)
        setup = route._parse_all_t(route.PRIMOPS_ALL_T)[2]
        self.assertEqual(setup, [])

    def test_compile_argv_uses_fresh_case_source_and_records_raw_diagnostic(self) -> None:
        # Mock the process boundary only: no compiler or generated program runs.
        route._scripts_on_path()
        import procgroup
        native = Path("/unused/pinned-native-ghc")
        installed = Path("/unused/install/bin") / route.DEMO_PROG
        for case in route.PRIMOPS8_ARITH_CASES:
            with self.subTest(case=case.name), tempfile.TemporaryDirectory(prefix="arith8-argv-") as raw:
                work = Path(raw)
                source = route._fresh_hs(case, work)
                self.assertEqual(source.read_bytes(), (route.case_dir(case) / source.name).read_bytes())
                self.assertEqual(route._sha256(source), case.hs_sha256)
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=0, stdout=b"native compile diagnostic", stderr=b"")) as child:
                    binary, evidence = route.compile_native(case, source, work, native)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(native), *route.NATIVE_COMMON_FLAGS,
                    "-outputdir", "out", "-o", str(work / "prog"), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                self.assertEqual(child.call_args.kwargs["timeout"], route.COMPILE_TIMEOUT)
                self.assertFalse(child.call_args.kwargs["text"])
                self.assertEqual(binary, work / "prog")
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertEqual(evidence.stdout, b"native compile diagnostic")
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=3, stdout=b"compiler stdout", stderr=b"schema refused")) as child:
                    with self.assertRaises(route.CompileFailed) as failed:
                        route.compile_installed(case, source, work, installed)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(installed), "-O0", "-o",
                    str(work / (case.name + ".jar")), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                evidence = failed.exception.evidence
                self.assertEqual((evidence.returncode, evidence.stdout, evidence.stderr),
                                 (3, b"compiler stdout", b"schema refused"))
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertIn(case.name + " installed: build rc=3 jar=missing", str(failed.exception))

    def test_compile_failure_and_runtime_diff_retain_evidence_and_clean_owned_scratch(self) -> None:
        # Fabricated stage evidence tests classification/cleanup, not acceptance.
        for case in route.PRIMOPS8_ARITH_CASES:
            failure = route.StageEvidence(argv=["unit-native-compile"], returncode=2,
                                          stdout=b"partial", stderr=b"compile refused")
            with self.subTest(case=case.name, phase="compile"), \
                    mock.patch.object(route, "compile_native", side_effect=route.CompileFailed(
                        case.name + " native compile refused", failure)):
                reports = route.run_case(case, demo_cmd=None, native_ghc=Path("/unused/ghc"),
                                         legs=("native",))
            self.assertEqual(len(reports), 1)
            self.assertEqual(reports[0].status, "compile-fail")
            self.assertIs(reports[0].stages["compile"], failure)
            self.assertTrue(reports[0].cleanup_owned)
            wrong = b"0" + case.expected[1:]
            compiled = route.StageEvidence(argv=["unit-native-compile"], returncode=0)
            runtime = route.StageEvidence(argv=["unit-native-run"], returncode=0, stdout=wrong)
            with self.subTest(case=case.name, phase="runtime"), \
                    mock.patch.object(route, "compile_native", return_value=(Path("/unused/prog"), compiled)), \
                    mock.patch.object(route, "run_native_binary", return_value=(wrong, b"", runtime)):
                reports = route.run_case(case, demo_cmd=None, native_ghc=Path("/unused/ghc"),
                                         legs=("native",))
            self.assertEqual(reports[0].status, "runtime-diff-fail")
            self.assertIs(reports[0].stages["run"], runtime)
            self.assertEqual(reports[0].stages["run"].stdout, wrong)
            self.assertTrue(reports[0].cleanup_owned)

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.PRIMOPS8_ARITH_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="codeGen/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.PRIMOPS8_ARITH_CASES[0]
        original = route.PRIMOPS_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="primops8arith-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "PRIMOPS_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.primops8arith_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES,
                        route.NORMAL6_CASES, route.PRIMOPS8_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "PRIMOPS8_ARITH_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.primops8arith_declarations_exact(inv)
        with mock.patch.object(route, "PRIMOPS8_ARITH_CASES", (route.PRIMOPS8_ARITH_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.primops8arith_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="primops8arith-companion-") as raw:
            directory = Path(raw)
            for case in route.PRIMOPS8_ARITH_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "ArithInt8.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.primops8arith_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("primops8arith"), route.PRIMOPS8_ARITH_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8arith"}):
            self.assertIs(route.resolve_cases(), route.PRIMOPS8_ARITH_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.PRIMOPS8_ARITH_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.PRIMOPS8_ARITH_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.NORMAL6_CASES
                                     + route.PRIMOPS8_CASES + route.NORMAL7_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.PRIMOPS8_ARITH_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.PRIMOPS8_ARITH_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.PRIMOPS8_ARITH_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.PRIMOPS8_ARITH_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.PRIMOPS8_ARITH_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))


class Primops8ArithEntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8arith"}):
            for case in route.PRIMOPS8_ARITH_CASES:
                test = ExecRoute(f"test_primops8arith_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.PRIMOPS8_ARITH_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8arith"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("primops8arith_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_primops8arith_ArithInt8")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_primops8arith_ArithInt8()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_primops8arith_ArithInt8")
                with self.assertRaises(unittest.SkipTest):
                    test.test_primops8arith_ArithInt8()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "primops8arith"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_primops8arith_ArithInt8")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")), \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as demo_resolver:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_primops8arith_ArithInt8()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    if missing == "native":
                        demo_resolver.assert_not_called()
                    else:
                        demo_resolver.assert_called_once_with()
            run.assert_not_called()


class Normal7ContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification."""

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.normal7_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL7_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.NORMAL7_CASES}, {
            "cgrun033": b"True\n", "cgrun037": b"hello\x00 world\n",
        })
        lines = route.CODEGEN_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.NORMAL7_CASES, (39, 43)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "codeGen/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_compile_argv_uses_fresh_case_source_and_records_raw_diagnostic(self) -> None:
        # Mock the process boundary only: no compiler or generated program runs.
        route._scripts_on_path()
        import procgroup
        native = Path("/unused/pinned-native-ghc")
        installed = Path("/unused/install/bin") / route.DEMO_PROG
        for case in route.NORMAL7_CASES:
            with self.subTest(case=case.name), tempfile.TemporaryDirectory(prefix="normal7-argv-") as raw:
                work = Path(raw)
                source = route._fresh_hs(case, work)
                self.assertEqual(source.read_bytes(), (route.case_dir(case) / source.name).read_bytes())
                self.assertEqual(route._sha256(source), case.hs_sha256)
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=0, stdout=b"native compile diagnostic", stderr=b"")) as child:
                    binary, evidence = route.compile_native(case, source, work, native)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(native), *route.NATIVE_COMMON_FLAGS,
                    "-outputdir", "out", "-o", str(work / "prog"), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                self.assertEqual(child.call_args.kwargs["timeout"], route.COMPILE_TIMEOUT)
                self.assertFalse(child.call_args.kwargs["text"])
                self.assertEqual(binary, work / "prog")
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertEqual(evidence.stdout, b"native compile diagnostic")
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=3, stdout=b"compiler stdout", stderr=b"schema refused")) as child:
                    with self.assertRaises(route.CompileFailed) as failed:
                        route.compile_installed(case, source, work, installed)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(installed), "-O0", "-o",
                    str(work / (case.name + ".jar")), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                evidence = failed.exception.evidence
                self.assertEqual((evidence.returncode, evidence.stdout, evidence.stderr),
                                 (3, b"compiler stdout", b"schema refused"))
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertIn(case.name + " installed: build rc=3 jar=missing", str(failed.exception))

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.NORMAL7_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.NORMAL7_CASES[0]
        original = route.CODEGEN_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="normal7-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "CODEGEN_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.normal7_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES,
                        route.NORMAL6_CASES, route.PRIMOPS8_CASES, route.PRIMOPS8_ARITH_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "NORMAL7_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.normal7_declarations_exact(inv)
        with mock.patch.object(route, "NORMAL7_CASES", (route.NORMAL7_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.normal7_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="normal7-companion-") as raw:
            directory = Path(raw)
            for case in route.NORMAL7_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "cgrun033.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.normal7_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("normal7"), route.NORMAL7_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal7"}):
            self.assertIs(route.resolve_cases(), route.NORMAL7_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL7_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL7_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.NORMAL6_CASES
                                     + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL8_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.NORMAL7_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.NORMAL7_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.NORMAL7_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL7_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.NORMAL7_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))

    def test_original_source_options_imports_and_nul_oracle(self) -> None:
        by_name = {case.name: case for case in route.NORMAL7_CASES}
        first = (route.case_dir(by_name["cgrun033"]) / "cgrun033.hs").read_text()
        second = (route.case_dir(by_name["cgrun037"]) / "cgrun037.hs").read_text()
        self.assertEqual([line for line in first.splitlines() if line.startswith("import ")],
                         ["import GHC.Base"])
        self.assertFalse(any(line.startswith("import ") for line in second.splitlines()))
        self.assertIn("{-# LANGUAGE MagicHash #-}", first)
        self.assertNotIn("OPTIONS_GHC", first + second)
        self.assertEqual(by_name["cgrun037"].expected.count(b"\x00"), 1)
        self.assertEqual(len(by_name["cgrun037"].expected), 13)
        case = by_name["cgrun037"]
        for wrong in (b"hello world\n", b"hello0 world\n", b"hello\\0 world\n"):
            with self.subTest(wrong=wrong):
                self.assertFalse(route.compare_case_legs(
                    case, case.expected, wrong, b"", b"", 0, 0)[0])


class Normal7EntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal7"}):
            for case in route.NORMAL7_CASES:
                test = ExecRoute(f"test_normal7_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL7_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal7"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("normal7_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_normal7_cgrun033")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_normal7_cgrun033()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_normal7_cgrun033")
                with self.assertRaises(unittest.SkipTest):
                    test.test_normal7_cgrun033()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal7"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal7_cgrun033")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal7_cgrun033()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()


class Normal8ContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification."""

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.normal8_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL8_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.NORMAL8_CASES}, {
            "cgrun039": b'"Hello, world!\\n"\n', "cgrun040": b"11\n",
        })
        lines = route.CODEGEN_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.NORMAL8_CASES, (45, 46)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "codeGen/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_compile_argv_uses_fresh_case_source_and_records_raw_diagnostic(self) -> None:
        # Mock the process boundary only: no compiler or generated program runs.
        route._scripts_on_path()
        import procgroup
        native = Path("/unused/pinned-native-ghc")
        installed = Path("/unused/install/bin") / route.DEMO_PROG
        for case in route.NORMAL8_CASES:
            with self.subTest(case=case.name), tempfile.TemporaryDirectory(prefix="normal8-argv-") as raw:
                work = Path(raw)
                source = route._fresh_hs(case, work)
                self.assertEqual(source.read_bytes(), (route.case_dir(case) / source.name).read_bytes())
                self.assertEqual(route._sha256(source), case.hs_sha256)
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=0, stdout=b"native compile diagnostic", stderr=b"")) as child:
                    binary, evidence = route.compile_native(case, source, work, native)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(native), *route.NATIVE_COMMON_FLAGS,
                    "-outputdir", "out", "-o", str(work / "prog"), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                self.assertEqual(child.call_args.kwargs["timeout"], route.COMPILE_TIMEOUT)
                self.assertFalse(child.call_args.kwargs["text"])
                self.assertEqual(binary, work / "prog")
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertEqual(evidence.stdout, b"native compile diagnostic")
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=3, stdout=b"compiler stdout", stderr=b"schema refused")) as child:
                    with self.assertRaises(route.CompileFailed) as failed:
                        route.compile_installed(case, source, work, installed)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(installed), "-O0", "-o",
                    str(work / (case.name + ".jar")), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                evidence = failed.exception.evidence
                self.assertEqual((evidence.returncode, evidence.stdout, evidence.stderr),
                                 (3, b"compiler stdout", b"schema refused"))
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertIn(case.name + " installed: build rc=3 jar=missing", str(failed.exception))

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.NORMAL8_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="primops/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.NORMAL8_CASES[0]
        original = route.CODEGEN_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="normal8-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "CODEGEN_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.normal8_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES,
                        route.NORMAL6_CASES, route.NORMAL7_CASES,
                        route.PRIMOPS8_CASES, route.PRIMOPS8_ARITH_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "NORMAL8_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.normal8_declarations_exact(inv)
        with mock.patch.object(route, "NORMAL8_CASES", (route.NORMAL8_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.normal8_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="normal8-companion-") as raw:
            directory = Path(raw)
            for case in route.NORMAL8_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "cgrun039.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.normal8_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("normal8"), route.NORMAL8_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal8"}):
            self.assertIs(route.resolve_cases(), route.NORMAL8_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL8_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL8_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.NORMAL6_CASES
                                     + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES + route.NORMAL9_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.NORMAL8_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.NORMAL8_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.NORMAL8_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL8_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.NORMAL8_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))

    def test_original_prelude_only_sources_and_quoted_oracle(self) -> None:
        for case in route.NORMAL8_CASES:
            source = (route.case_dir(case) / (case.name + ".hs")).read_text()
            self.assertFalse(any(line.startswith("import ") for line in source.splitlines()))
            self.assertNotIn("{-#", source)
            self.assertNotIn("OPTIONS_GHC", source)
        case = route.NORMAL8_CASES[0]
        self.assertEqual(len(case.expected), 18)
        self.assertEqual(case.expected, b'"Hello, world!\\n"\n')
        for wrong in (b"Hello, world!\n", b'"Hello, world!\n"\n',
                      b'"Hello, world!\\n"', b'"Hello, world!\\N"\n'):
            with self.subTest(wrong=wrong):
                self.assertFalse(route.compare_case_legs(
                    case, case.expected, wrong, b"", b"", 0, 0)[0])


class Normal8EntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal8"}):
            for case in route.NORMAL8_CASES:
                test = ExecRoute(f"test_normal8_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL8_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal8"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("normal8_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_normal8_cgrun039")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_normal8_cgrun039()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_normal8_cgrun039")
                with self.assertRaises(unittest.SkipTest):
                    test.test_normal8_cgrun039()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal8"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal8_cgrun039")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal8_cgrun039()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()


class Normal9ContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification.

    Route distinction (execution-route vs conformance-import screening):
    this batch lives ONLY on the execution route
    (``scripts/testsuite_exec_route.py``: fresh-source native oracle first,
    then installed ``-O0`` JAR, byte-compared against the upstream
    ``.stdout`` golden). ``scripts/conformance_import_ghc_testsuite.py``
    is a separate text-screening import whose ``DIFFERENTIAL_PIPELINE_READY``
    stays False (``pipeline-not-implemented``): its ``text_screen`` is
    diagnostic-only, never admission, and screening output is never
    presented as qualification here. These cases are source-UNRUN, never
    passes: retained fresh -O0 JSTG plus plan/receipt evidence stays
    required after a coherent install, and no new case-tree selection is
    claimed (derived Eq/Ord Boolean shapes may ordinary-fallback).
    """

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.normal9_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL9_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.NORMAL9_CASES}, {
            "CmpInt16": b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n",
            "CmpWord16": b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n",
        })
        lines = route.PRIMOPS_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.NORMAL9_CASES, (30, 31)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "primops/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_original_language_pragmas_base_imports_and_no_harness_inputs(self) -> None:
        for case in route.NORMAL9_CASES:
            with self.subTest(case=case.name):
                source = (route.case_dir(case) / (case.name + ".hs")).read_text()
                self.assertNotIn("OPTIONS_GHC", source)
                self.assertNotIn("NOINLINE", source)
                self.assertEqual([line for line in source.splitlines()
                                  if line.startswith("{-# LANGUAGE")], [
                    "{-# LANGUAGE BangPatterns #-}", "{-# LANGUAGE MagicHash #-}"])
                imports = [line for line in source.splitlines() if line.startswith("import ")]
                expected = (["import Data.Int"] if case.name == "CmpInt16" else
                            ["import Data.Word"])
                self.assertEqual(imports, expected + ["import Data.List (findIndex)", "import GHC.Exts"])
                self.assertIn("deriving (Eq, Ord)", source)
        setup = route._parse_all_t(route.PRIMOPS_ALL_T)[2]
        self.assertEqual(setup, [])

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.NORMAL9_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="codeGen/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.NORMAL9_CASES[0]
        original = route.PRIMOPS_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="normal9-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "PRIMOPS_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.normal9_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES,
                        route.NORMAL6_CASES, route.NORMAL7_CASES, route.NORMAL8_CASES,
                        route.PRIMOPS8_CASES, route.PRIMOPS8_ARITH_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "NORMAL9_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.normal9_declarations_exact(inv)
        with mock.patch.object(route, "NORMAL9_CASES", (route.NORMAL9_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.normal9_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="normal9-companion-") as raw:
            directory = Path(raw)
            for case in route.NORMAL9_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "CmpInt16.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.normal9_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("normal9"), route.NORMAL9_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal9"}):
            self.assertIs(route.resolve_cases(), route.NORMAL9_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL9_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL9_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.NORMAL6_CASES
                                     + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES
                                     + route.NORMAL8_CASES + route.NORMAL10_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.NORMAL9_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.NORMAL9_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.NORMAL9_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL9_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.NORMAL9_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))

    def test_execution_route_only_conformance_screening_never_qualifies(self) -> None:
        # The conformance-import screener stays pipeline-not-implemented;
        # its text screen is diagnostic-only, never admission or proof.
        screen_path = ROOT / "scripts" / "conformance_import_ghc_testsuite.py"
        screen_text = screen_path.read_text(encoding="utf-8")
        self.assertIn("DIFFERENTIAL_PIPELINE_READY = False", screen_text)
        self.assertIn("pipeline-not-implemented", screen_text)
        # This batch is source-UNRUN on the execution route: selected and
        # pinned, but with no executed leg it can never read as a pass.
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL9_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(set(summary["case-outcomes"]), {"CmpInt16", "CmpWord16"})
        self.assertTrue(all(v == "not-run" for v in summary["case-outcomes"].values()))
        self.assertEqual(summary["unrun-outcomes"].get("CmpInt16"), None)
        default = route.summarize(route.inventory(), [])
        self.assertEqual(default["unrun-outcomes"]["CmpInt16"], "unrun")
        self.assertEqual(default["unrun-outcomes"]["CmpWord16"], "unrun")


class Normal9EntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal9"}):
            for case in route.NORMAL9_CASES:
                test = ExecRoute(f"test_normal9_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL9_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal9"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("normal9_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_normal9_CmpInt16")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_normal9_CmpInt16()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_normal9_CmpInt16")
                with self.assertRaises(unittest.SkipTest):
                    test.test_normal9_CmpInt16()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal9"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal9_CmpInt16")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal9_CmpInt16()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()


class Normal10ContractTest(unittest.TestCase):
    """Pure two-case pins and refusal probes; not Haskell qualification.

    Route distinction (execution-route vs conformance-import screening):
    this batch lives ONLY on the execution route
    (``scripts/testsuite_exec_route.py``: fresh-source native oracle first,
    then installed ``-O0`` JAR, byte-compared against the upstream
    ``.stdout`` golden). ``scripts/conformance_import_ghc_testsuite.py``
    is a separate text-screening import whose ``DIFFERENTIAL_PIPELINE_READY``
    stays False (``pipeline-not-implemented``): its ``text_screen`` is
    diagnostic-only, never admission, and screening output is never
    presented as qualification here. These cases are source-UNRUN, never
    passes: retained fresh -O0 JSTG plus plan/receipt evidence stays
    required after a coherent install, and no new case-tree selection is
    claimed (derived Eq/Ord Boolean shapes may ordinary-fallback).
    """

    def test_exact_source_oracle_declarations_and_file_pairs(self) -> None:
        inv = route.inventory()
        route.normal10_declarations_exact(inv)
        route.verify_case_hashes(route.NORMAL10_CASES)
        self.assertEqual(inv.total, 227)
        self.assertEqual({c.name: c.expected for c in route.NORMAL10_CASES}, {
            "CmpInt32": b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n",
            "CmpWord32": b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n",
        })
        lines = route.PRIMOPS_ALL_T.read_text().splitlines()
        for case, lineno in zip(route.NORMAL10_CASES, (32, 33)):
            self.assertEqual(lines[lineno - 1],
                             f"test('{case.name}', normal, compile_and_run, [''])")
            self.assertEqual(case.subdir, "primops/should_run")
            self.assertNotIn(case.name, inv.noncanonical)
            self.assertEqual({p.name for p in route.case_dir(case).glob(case.name + "*")},
                             {case.name + ".hs", case.name + ".stdout"})

    def test_original_language_pragmas_base_imports_and_no_harness_inputs(self) -> None:
        for case in route.NORMAL10_CASES:
            with self.subTest(case=case.name):
                source = (route.case_dir(case) / (case.name + ".hs")).read_text()
                self.assertNotIn("OPTIONS_GHC", source)
                self.assertNotIn("NOINLINE", source)
                self.assertEqual([line for line in source.splitlines()
                                  if line.startswith("{-# LANGUAGE")], [
                    "{-# LANGUAGE BangPatterns #-}", "{-# LANGUAGE MagicHash #-}"])
                imports = [line for line in source.splitlines() if line.startswith("import ")]
                expected = (["import Data.Int"] if case.name == "CmpInt32" else
                            ["import Data.Word"])
                self.assertEqual(imports, expected + ["import Data.List (findIndex)", "import GHC.Exts"])
                self.assertIn("deriving (Eq, Ord)", source)
                if case.name == "CmpInt32":
                    self.assertIn("data TestInt32 = T32 Int32#", source)
                    self.assertIn("T32 (intToInt32# a)", source)
                    self.assertIn("allInt32 = [ -50 .. 50 ]", source)
                else:
                    self.assertIn("data TestWord32 = T32 Word32#", source)
                    self.assertIn("T32 (wordToWord32# a)", source)
                    self.assertIn("allWord32 = [ 0 .. 100 ]", source)
        setup = route._parse_all_t(route.PRIMOPS_ALL_T)[2]
        self.assertEqual(setup, [])

    def test_compile_argv_uses_fresh_case_source_and_records_raw_diagnostic(self) -> None:
        # Mock the process boundary only: no compiler or generated program runs.
        route._scripts_on_path()
        import procgroup
        native = Path("/unused/pinned-native-ghc")
        installed = Path("/unused/install/bin") / route.DEMO_PROG
        for case in route.NORMAL10_CASES:
            with self.subTest(case=case.name), tempfile.TemporaryDirectory(prefix="normal10-argv-") as raw:
                work = Path(raw)
                source = route._fresh_hs(case, work)
                self.assertEqual(source.read_bytes(), (route.case_dir(case) / source.name).read_bytes())
                self.assertEqual(route._sha256(source), case.hs_sha256)
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=0, stdout=b"native compile diagnostic", stderr=b"")) as child:
                    binary, evidence = route.compile_native(case, source, work, native)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(native), *route.NATIVE_COMMON_FLAGS,
                    "-outputdir", "out", "-o", str(work / "prog"), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                self.assertEqual(child.call_args.kwargs["timeout"], route.COMPILE_TIMEOUT)
                self.assertFalse(child.call_args.kwargs["text"])
                self.assertEqual(binary, work / "prog")
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertEqual(evidence.stdout, b"native compile diagnostic")
                with mock.patch.object(procgroup, "run", return_value=mock.Mock(
                        returncode=3, stdout=b"compiler stdout", stderr=b"schema refused")) as child:
                    with self.assertRaises(route.CompileFailed) as failed:
                        route.compile_installed(case, source, work, installed)
                child.assert_called_once()
                self.assertEqual(child.call_args.args[0], [str(installed), "-O0", "-o",
                    str(work / (case.name + ".jar")), case.name + ".hs"])
                self.assertEqual(child.call_args.kwargs["cwd"], work)
                evidence = failed.exception.evidence
                self.assertEqual((evidence.returncode, evidence.stdout, evidence.stderr),
                                 (3, b"compiler stdout", b"schema refused"))
                self.assertEqual(evidence.source_sha256, case.hs_sha256)
                self.assertIn(case.name + " installed: build rc=3 jar=missing", str(failed.exception))

    def test_hashes_expected_bytes_and_wrong_declaration_location_refused(self) -> None:
        for case in route.NORMAL10_CASES:
            for field in ("hs_sha256", "stdout_sha256", "expected"):
                with self.subTest(case=case.name, field=field):
                    value = b"not golden\n" if field == "expected" else "0" * 64
                    with self.assertRaises(ValueError):
                        route.verify_case_hashes((replace(case, **{field: value}),))
            with self.assertRaises(ValueError):
                route.selected_declarations_exact(
                    route.inventory(), (replace(case, subdir="codeGen/should_run"),))

    def test_changed_flags_missing_or_duplicate_declaration_refused(self) -> None:
        case = route.NORMAL10_CASES[0]
        original = route.PRIMOPS_ALL_T.read_text()
        line = f"test('{case.name}', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="normal10-declarations-") as raw:
            altered = Path(raw) / "all.T"
            for replacement in (
                    line.replace("normal,", "extra_hc_opts('-O2'),"),
                    line.replace("['']", "['-O2']"),
                    "# " + line, line + "\n" + line):
                with self.subTest(replacement=replacement):
                    altered.write_text(original.replace(line, replacement, 1))
                    with mock.patch.object(route, "PRIMOPS_ALL_T", altered):
                        with self.assertRaises(ValueError):
                            route.normal10_declarations_exact(route.inventory())

    def test_overlap_duplicate_selection_and_companion_input_refused(self) -> None:
        inv = route.inventory()
        for earlier in (route.CASES, route.PROVISIONAL_CASES, route.NORMAL2_CASES,
                        route.NORMAL3_CASES, route.NORMAL4_CASES, route.NORMAL5_CASES,
                        route.NORMAL6_CASES, route.NORMAL7_CASES, route.NORMAL8_CASES, route.NORMAL9_CASES,
                        route.PRIMOPS8_CASES, route.PRIMOPS8_ARITH_CASES):
            with self.subTest(earlier=earlier[0].name), \
                    mock.patch.object(route, "NORMAL10_CASES", (earlier[0],)):
                with self.assertRaisesRegex(ValueError, "overlaps"):
                    route.normal10_declarations_exact(inv)
        with mock.patch.object(route, "NORMAL10_CASES", (route.NORMAL10_CASES[0],) * 2):
            with self.assertRaisesRegex(ValueError, "duplicates"):
                route.normal10_declarations_exact(inv)
        with tempfile.TemporaryDirectory(prefix="normal10-companion-") as raw:
            directory = Path(raw)
            for case in route.NORMAL10_CASES:
                for suffix in (".hs", ".stdout"):
                    (directory / (case.name + suffix)).touch()
            (directory / "CmpInt32.stdin").write_bytes(b"unexpected input")
            with mock.patch.object(route, "case_dir", return_value=directory):
                with self.assertRaisesRegex(ValueError, "companion/input"):
                    route.normal10_declarations_exact(inv)

    def test_selector_and_two_case_denominator_do_not_promote_history(self) -> None:
        self.assertIs(route.resolve_cases("normal10"), route.NORMAL10_CASES)
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal10"}):
            self.assertIs(route.resolve_cases(), route.NORMAL10_CASES)
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL10_CASES)
        self.assertEqual((summary["scanned-all.T"], summary["cases_total"],
                          summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["unsupported"]),
                         (227, 2, 0, 0, 225, 0))
        self.assertEqual(summary["case-outcomes"],
                         {c.name: "not-run" for c in route.NORMAL10_CASES})
        self.assertEqual(summary["unrun-outcomes"], {
            c.name: "unrun" for c in (route.PROVISIONAL_CASES + route.NORMAL2_CASES
                                     + route.NORMAL3_CASES + route.NORMAL4_CASES
                                     + route.NORMAL5_CASES + route.NORMAL6_CASES
                                     + route.PRIMOPS8_CASES + route.PRIMOPS8_ARITH_CASES + route.NORMAL7_CASES
                                     + route.NORMAL8_CASES + route.NORMAL9_CASES + route.STDIO_CASES)})
        self.assertEqual(summary["pinned-unrun"], 33)
        self.assertFalse(set(summary["case-outcomes"]) & set(summary["unrun-outcomes"]))
        self.assertTrue(summary["execution"].startswith("RED-UNVERIFIED"))

    def test_pair_required_and_failure_classes_remain_distinct(self) -> None:
        names = [c.name for c in route.NORMAL10_CASES]
        one = [route.CaseReport(names[0], route.NATIVE_WAY, "pass")]
        summary = route.summarize(route.inventory(), one, cases=route.NORMAL10_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(summary["case-outcomes"][names[0]], "red-unverified")
        pair = one + [route.CaseReport(names[0], route.INSTALLED_LEG, "pass")]
        for status in ("compile-fail", "runtime-diff-fail", "unsupported"):
            reports = pair + [route.CaseReport(names[1], route.NATIVE_WAY, status)]
            summary = route.summarize(route.inventory(), reports, cases=route.NORMAL10_CASES)
            self.assertEqual(summary["case-outcomes"],
                             {names[0]: "pass", names[1]: status})
            self.assertEqual((summary["cases_total"], summary["cases_pass"]), (2, 1))
            prefix = "UNSUPPORTED" if status == "unsupported" else "FAIL"
            self.assertTrue(summary["execution"].startswith(prefix))
        reports = pair + [route.CaseReport(names[1], leg, "pass")
                          for leg in (route.NATIVE_WAY, route.INSTALLED_LEG)]
        summary = route.summarize(route.inventory(), reports, cases=route.NORMAL10_CASES)
        self.assertTrue(summary["execution"].startswith("PASS (2/2"))

    def test_exact_bytes_not_lengths_and_no_extra_newline_status_or_stderr(self) -> None:
        for case in route.NORMAL10_CASES:
            with self.subTest(case=case.name):
                def compare(value, err=b"", status=0):
                    return route.compare_case_legs(
                        case, case.expected, value, b"", err, 0, status)[0]
                self.assertTrue(compare(case.expected))
                self.assertFalse(compare(b"0" + case.expected[1:]))
                self.assertFalse(compare(case.expected + b"\n"))
                self.assertFalse(compare(case.expected[:-1]))
                self.assertFalse(compare(case.expected, err=b"diagnostic"))
                self.assertFalse(compare(case.expected, status=1))

    def test_execution_route_only_conformance_screening_never_qualifies(self) -> None:
        # The conformance-import screener stays pipeline-not-implemented;
        # its text screen is diagnostic-only, never admission or proof.
        screen_path = ROOT / "scripts" / "conformance_import_ghc_testsuite.py"
        screen_text = screen_path.read_text(encoding="utf-8")
        self.assertIn("DIFFERENTIAL_PIPELINE_READY = False", screen_text)
        self.assertIn("pipeline-not-implemented", screen_text)
        # This batch is source-UNRUN on the execution route: selected and
        # pinned, but with no executed leg it can never read as a pass.
        summary = route.summarize(route.inventory(), [], cases=route.NORMAL10_CASES)
        self.assertEqual(summary["cases_pass"], 0)
        self.assertEqual(set(summary["case-outcomes"]), {"CmpInt32", "CmpWord32"})
        self.assertTrue(all(v == "not-run" for v in summary["case-outcomes"].values()))
        self.assertEqual(summary["unrun-outcomes"].get("CmpInt32"), None)
        default = route.summarize(route.inventory(), [])
        self.assertEqual(default["unrun-outcomes"]["CmpInt32"], "unrun")
        self.assertEqual(default["unrun-outcomes"]["CmpWord32"], "unrun")


class StdioContractTest(unittest.TestCase):
    """Singleton registration/control evidence only; no target execution."""

    def test_explicit_stdio_selector_is_only_original_cgrun015(self) -> None:
        self.assertEqual([case.name for case in route.resolve_cases("stdio")],
                         ["cgrun015"])
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "stdio"}):
            self.assertIs(route.resolve_cases(), route.STDIO_CASES)
        route.stdio_declarations_exact(route.inventory())
        route.verify_case_hashes(route.STDIO_CASES)
        case, = route.STDIO_CASES
        self.assertEqual((case.subdir, case.hs_sha256, case.stdout_sha256, case.expected),
            ("codeGen/should_run",
             "dafce2b5380dc25d387e79543c193066d4b7eb6a6b385559dff1985aedfedba9",
             "559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd", b"A"))
        self.assertEqual((route.case_dir(case) / "cgrun015.hs").stat().st_size, 707)
        self.assertEqual(route.CODEGEN_ALL_T.read_text().splitlines()[18],
                         "test('cgrun015', normal, compile_and_run, [''])")
        self.assertEqual(route._parse_all_t(route.CODEGEN_ALL_T)[2], [
            "setTestOpts(unless(fast(), [ extra_ways(['g1']), omit_ways(['nonmoving', 'nonmoving_thr', 'nonmoving_thr_ghc'])]))"])
        self.assertEqual([c.name for c in route.NORMAL4_CASES],
                         ["cgrun014", "cgrun017", "cgrun018", "cgrun019"])

    def test_source_golden_declaration_and_companion_drift_refuse(self) -> None:
        case, = route.STDIO_CASES
        for field, value in (("hs_sha256", "0" * 64), ("stdout_sha256", "0" * 64),
                             ("expected", b"A\n")):
            with self.subTest(field=field), self.assertRaises(ValueError):
                route.verify_case_hashes((replace(case, **{field: value}),))
        original = route.CODEGEN_ALL_T.read_text()
        line = "test('cgrun015', normal, compile_and_run, [''])"
        with tempfile.TemporaryDirectory(prefix="stdio-declaration-") as raw:
            directory = Path(raw)
            altered = directory / "all.T"
            for replacement in (line.replace("normal,", "extra_hc_opts('-O2'),"),
                                line.replace("['']", "['-O2']"), "# " + line,
                                line + "\n" + line):
                altered.write_text(original.replace(line, replacement, 1))
                with mock.patch.object(route, "CODEGEN_ALL_T", altered), \
                        self.assertRaises(ValueError):
                    route.stdio_declarations_exact(route.inventory())
            for suffix in (".hs", ".stdout", ".stdin"):
                (directory / (case.name + suffix)).touch()
            with mock.patch.object(route, "case_dir", return_value=directory), \
                    self.assertRaisesRegex(ValueError, "companion/input"):
                route.stdio_declarations_exact(route.inventory())

    def test_singleton_unrun_counts_and_exact_bytes_never_promote_history(self) -> None:
        case, = route.STDIO_CASES
        summary = route.summarize(route.inventory(), [], cases=route.STDIO_CASES)
        self.assertEqual((summary["cases_total"], summary["cases_pass"], summary["attempted"],
                          summary["not-run"], summary["pinned-unrun"]), (1, 0, 0, 226, 34))
        self.assertEqual(summary["case-outcomes"], {"cgrun015": "not-run"})
        default = route.summarize(route.inventory(), [])
        self.assertEqual((default["cases_total"], default["not-run"], default["pinned-unrun"]),
                         (4, 223, 35))
        self.assertEqual(default["unrun-outcomes"]["cgrun015"], "unrun")
        one = [route.CaseReport(case.name, route.NATIVE_WAY, "pass")]
        self.assertEqual(route.summarize(route.inventory(), one, cases=route.STDIO_CASES)
                         ["case-outcomes"], {case.name: "red-unverified"})
        for out, err, status in ((b"A", b"", 0), (b"A\n", b"", 0),
                                 (b"B", b"", 0), (b"A", b"error", 0), (b"A", b"", 1)):
            self.assertEqual(route.compare_case_legs(case, b"A", out, b"", err, 0, status)[0],
                             (out, err, status) == (b"A", b"", 0))

    def test_opt_in_and_both_selectors_required_before_dispatch(self) -> None:
        for batch, native, installed in (("original", Path("/unused/ghc"), Path("/unused/cli")),
                                         ("all", Path("/unused/ghc"), Path("/unused/cli")),
                                         ("stdio", None, Path("/unused/cli")),
                                         ("stdio", Path("/unused/ghc"), None)):
            test = ExecRoute("test_stdio_cgrun015")
            with self.subTest(batch=batch, native=native, installed=installed), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "resolve_native_ghc", return_value=native), \
                    mock.patch.object(route, "resolve_demo_cmd", return_value=installed), \
                    mock.patch.object(route, "run_case") as run:
                with self.assertRaises(unittest.SkipTest):
                    test.test_stdio_cgrun015()
                run.assert_not_called()

    @staticmethod
    def _native_report(work: Path, ghc: Path) -> route.CaseReport:
        case, = route.STDIO_CASES
        binary = str(work / "prog")
        return route.CaseReport(case.name, route.NATIVE_WAY, "pass", native_bytes=1,
            cleanup_owned=True, stages={
                "compile": route.StageEvidence(argv=[str(ghc), *route.NATIVE_COMMON_FLAGS,
                    "-outputdir", "out", "-o", binary, case.name + ".hs"],
                    cwd=str(work), source_sha256=case.hs_sha256, returncode=0),
                "run": route.StageEvidence(argv=[binary], stdin_sha256=route.EMPTY_SHA256,
                    returncode=0, stdout=b"A")}, stage_extra={"compile": {
                        "native_ghc": str(ghc), "native_ghc_sha256": route.NATIVE_GHC_SHA256}})

    def test_missing_or_fabricated_native_provenance_cannot_start_installed(self) -> None:
        ghc = Path("/unused/pinned-native-ghc")
        mutations = (
            lambda r: setattr(r, "status", "runtime-diff-fail"),
            lambda r: setattr(r, "cleanup_owned", False),
            lambda r: r.stages.clear(),
            lambda r: r.stage_extra.clear(),
            lambda r: r.stage_extra["compile"].update(native_ghc_sha256="0" * 64),
            lambda r: setattr(r.stages["compile"], "source_sha256", "0" * 64),
            lambda r: r.stages["compile"].argv.append("-O2"),
            lambda r: setattr(r.stages["run"], "stdin_sha256", None),
            lambda r: setattr(r.stages["run"], "stdout", b"A\n"),
            lambda r: setattr(r.stages["run"], "stdout_truncated", True),
        )
        with tempfile.TemporaryDirectory(prefix="stdio-provenance-") as raw:
            rdir = Path(raw)
            for mutate in (None, *mutations):
                report = self._native_report(rdir, ghc)
                reports = [] if mutate is None else [report]
                if mutate is not None:
                    mutate(report)
                for stage, evidence in report.stages.items():
                    route._persist_stage(rdir, report.name, report.leg, stage, evidence)
                test = ExecRoute("test_stdio_cgrun015")
                with self.subTest(mutation=mutate), \
                        mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "stdio"}), \
                        mock.patch.object(test, "_native_ghc", return_value=ghc), \
                        mock.patch.object(test, "_demo_cmd", return_value=Path("/unused/install")), \
                        mock.patch.object(test, "_resultdir", return_value=rdir), \
                        mock.patch.object(route, "run_case", return_value=reports) as run:
                    with self.assertRaises(AssertionError):
                        test.test_stdio_cgrun015()
                    self.assertEqual(run.call_count, 1)
                    self.assertEqual(run.call_args.kwargs["legs"], ("native",))

    def test_real_run_case_requires_positive_native_before_installed_setup(self) -> None:
        # Native compile/run adapters are mocked; run_case's source,
        # persistence, outcome and cleanup paths, then the new gate, are real.
        ghc = Path("/unused/pinned-native-ghc")
        for output in (b"A", b"B"):
            def compile_native(case, hs, work, selected):
                self.assertEqual(route._sha256(hs), case.hs_sha256)
                (work / "prog").write_bytes(b"mock native artifact; never executed")
                return work / "prog", self._native_report(work, selected).stages["compile"]

            def run_native(case, binary, work):
                ev = self._native_report(work, ghc).stages["run"]
                return output, b"", replace(ev, stdout=output)

            test = ExecRoute("test_stdio_cgrun015")
            self.addCleanup(test.doCleanups)
            with self.subTest(output=output), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "stdio"}), \
                    mock.patch.object(test, "_native_ghc", return_value=ghc), \
                    mock.patch.object(test, "_demo_cmd", return_value=Path("/unused/install")), \
                    mock.patch.object(route, "compile_native", side_effect=compile_native), \
                    mock.patch.object(route, "run_native_binary", side_effect=run_native), \
                    mock.patch.object(route, "resolve_install_jdk",
                                      side_effect=RuntimeError("installed setup reached")) as installed:
                if output == b"A":
                    with self.assertRaisesRegex(RuntimeError, "installed setup reached"):
                        test.test_stdio_cgrun015()
                    installed.assert_called_once()
                else:
                    with self.assertRaises(AssertionError):
                        test.test_stdio_cgrun015()
                    installed.assert_not_called()


class Normal10EntryPointTest(unittest.TestCase):
    """Pure existing-route dispatch probes; never execute a worker/tool."""

    def test_opt_in_routes_two_entries_to_existing_pair(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal10"}):
            for case in route.NORMAL10_CASES:
                test = ExecRoute(f"test_normal10_{case.name}")
                with mock.patch.object(test, "_paired_case") as paired:
                    getattr(test, test._testMethodName)()
                    paired.assert_called_once_with(case.name, pool=route.NORMAL10_CASES)

    def test_declaration_or_pin_refusal_prevents_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal10"}), \
                mock.patch.object(route, "run_case") as run:
            for check in ("normal10_declarations_exact", "verify_case_hashes"):
                test = ExecRoute("test_normal10_CmpInt32")
                with self.subTest(check=check), \
                        mock.patch.object(route, check, side_effect=ValueError("pin drift")), \
                        mock.patch.object(test, "_paired_case") as paired:
                    with self.assertRaisesRegex(ValueError, "pin drift"):
                        test.test_normal10_CmpInt32()
                    paired.assert_not_called()
            run.assert_not_called()

    def test_missing_or_unknown_opt_in_loud_skips_without_execution(self) -> None:
        for batch in ("original", "all"):
            with self.subTest(batch=batch), \
                    mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: batch}), \
                    mock.patch.object(route, "run_case") as run:
                test = ExecRoute("test_normal10_CmpInt32")
                with self.assertRaises(unittest.SkipTest):
                    test.test_normal10_CmpInt32()
                run.assert_not_called()

    def test_missing_runtime_selectors_loud_skip_without_execution(self) -> None:
        with mock.patch.dict(os.environ, {route.EXEC_BATCH_ENV: "normal10"}), \
                mock.patch.object(route, "run_case") as run:
            for missing in ("native", "installed"):
                test = ExecRoute("test_normal10_CmpInt32")
                with self.subTest(missing=missing), \
                        mock.patch.object(route, "resolve_native_ghc",
                                          return_value=None if missing == "native" else Path("/unused/ghc")) as native, \
                        mock.patch.object(route, "resolve_demo_cmd",
                                          return_value=None if missing == "installed" else Path("/unused/jvm-ghc")) as installed:
                    with self.assertRaises(unittest.SkipTest) as skipped:
                        test.test_normal10_CmpInt32()
                    selector = (route.NATIVE_GHC_ENV if missing == "native"
                                else route.EXEC_INSTALL_HOME_ENV)
                    self.assertIn(f"{selector} absent:", str(skipped.exception))
                    native.assert_called_once_with()
                    if missing == "native":
                        installed.assert_not_called()
                    else:
                        installed.assert_called_once_with()
            run.assert_not_called()


if __name__ == "__main__":
    unittest.main()
