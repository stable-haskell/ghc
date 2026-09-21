#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every suite under `patches/ghc/`, `backend/`, and top-level `tests/*`
must be reachable from `make check` (or an explicit documented exception).

AC10 round 9, M5. This docstring used to claim "every unit-test suite in the
repository", which the assertions never covered: `_adapter_dirs()` globs
`patches/ghc/*/test_*.py` and nothing else. Measured, 118 of 215 tracked
`tests/provenance/test_*.py` modules are named nowhere in the Makefile.

Widening the assertion to the whole repository is NOT available, and the reason
is recorded rather than assumed. Re-measured 2026-09-07, each module run
individually: **46 of those 118 FAIL**, by error class

    AssertionError        43     pinned values that no longer match
    OptPOutStableError     2
    FileNotFoundError      1     a referenced oracle/0001 evidence path is absent

**45 are `optp_stage2_*` and belong to Goal 0020's `-optP` stage-2 work, whose
implementation lives on other branches. One does not.**
`test_d9c_supervision_contract_characterization` fails `180 != 1200` because
it asserts a PROBE's no-output budget equals the SCHEMA default: the v4 probe
contract specifies 180s with `no_output_lte_wall`, the schema says 1200, and
`GOAL_0020_NO_OUTPUT_SECONDS` is a hard CAP that 180 satisfies. That test is
wrong and the code is right, and it would fail on any branch — so anyone
gating these who reads only the sentence above will hunt for it where it does
not exist. See `oracle/0003/evidence/2026-09-07-ungated-provenance-remeasured/`.

Adding them to `check` would make the gate red for
another goal's unfinished work. See
oracle/0003/evidence/2026-09-06-ungated-provenance-suites/FINDING.md.

So the claim is narrowed to what the assertions actually hold, which is a real
property: a new suite added under patches/ghc/ cannot escape the gate.

2026-09-06 periodic review, finding H2. `make check` did not mention
`patches/ghc` anywhere, so 192 tests -- essentially all the executable evidence
behind Goal 0002's completion and Goal 0003's acceptance -- were run by no
gate, while completion records cited "make ready green". Every other finding in
that review was a defect a gate could have caught; this was the reason there
was no gate.

Wiring the four existing suites in is the instance. This test is the class: a
suite added tomorrow under patches/ghc/ is a failure here until someone adds it
to the runner.

W0.3 / N10-1 obligation: also scan immediate children of `tests/*` so a new
suite under `tests/bench/` (etc.) cannot sit outside `check` silently green.
`tests/provenance` remains the documented fragmented exception (covered by
many leaf recipes, not one discover target).
"""
from __future__ import annotations

import pathlib
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAKEFILE = ROOT / "Makefile"

# Suites under tests/ that are intentionally not a single check leaf.
# provenance: fragmented across many Makefile recipes (see module docstring).
# docs: progress-report-check names a single module, not discover -s tests/docs.
TESTS_SUITE_ALLOWLIST_UNGATED_DISCOVER = frozenset({"provenance", "docs"})


def _adapter_dirs() -> set[str]:
    """Directories under patches/ghc/ that hold a test_*.py."""
    return {p.parent.name for p in (ROOT / "patches" / "ghc").glob("*/test_*.py")}


def _gated_dirs() -> set[str]:
    """Directories the Makefile's adapter-tests target iterates."""
    text = MAKEFILE.read_text(encoding="utf-8")
    m = re.search(r"^adapter-tests:.*?(?=^\w|\Z)", text, re.M | re.S)
    if m is None:
        raise AssertionError("Makefile has no adapter-tests target")
    body = m.group(0)
    listed = re.search(r"for d in ([a-z0-9_ ]+);", body)
    if listed is None:
        raise AssertionError("adapter-tests does not iterate a directory list")
    return set(listed.group(1).split())


def _backend_test_files() -> set[str]:
    """Every test_*.py under backend/, at any depth.

    Goal 0004's interface map: "A 0004 suite added under `patches/ghc/` or
    `backend/` is invisible to `make check` until a target names it. Add the
    target in the same commit as the first test, or the class H2 named
    repeats." H2 was 192 tests running in no gate while completion records
    cited `make ready` green.

    `_adapter_dirs` globs `patches/ghc/*/test_*.py` only, so it cannot see
    backend/ at all. This closes that before the first backend test lands,
    rather than after.
    """
    return {p.relative_to(ROOT).as_posix()
            for p in (ROOT / "backend").rglob("test_*.py")}


def _tests_suite_dirs() -> set[str]:
    """Immediate children of tests/ that hold at least one test_*.py."""
    tests = ROOT / "tests"
    found: set[str] = set()
    if not tests.is_dir():
        return found
    for child in tests.iterdir():
        if not child.is_dir() or child.name.startswith("."):
            continue
        if any(child.rglob("test_*.py")):
            found.add(child.name)
    return found


def _makefile_text() -> str:
    return MAKEFILE.read_text(encoding="utf-8")


def _suite_named_in_makefile(name: str, mk: str) -> bool:
    """A suite is gated if the Makefile mentions its path or dotted package."""
    markers = (
        f"tests/{name}",
        f"tests.{name}",
        f"{name}-tests",
        f"{name}-check",
        f"gate-{name.replace('_', '-')}",
    )
    return any(m in mk for m in markers)


class GateCoversAllSuites(unittest.TestCase):
    def test_adapter_tests_is_a_prerequisite_of_check(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        m = re.search(r"^check:([^\n#]*)", text, re.M)
        self.assertIsNotNone(m, "no check target")
        self.assertIn("adapter-tests", m.group(1).split(),
                      "check does not depend on adapter-tests")

    def test_every_patches_suite_directory_is_gated(self) -> None:
        found, gated = _adapter_dirs(), _gated_dirs()
        self.assertTrue(found, "no test_*.py under patches/ghc/*/ -- "
                               "this test would pass having measured nothing")
        missing = sorted(found - gated)
        self.assertEqual(
            missing, [],
            f"suites outside `make check`: {missing}. Add them to "
            f"adapter-tests in the Makefile.")

    def test_the_gate_list_names_no_directory_that_lost_its_tests(self) -> None:
        """The other direction: a listed directory with no tests would make the
        target pass while running nothing."""
        stale = sorted(_gated_dirs() - _adapter_dirs())
        self.assertEqual(stale, [],
                         f"adapter-tests names directories with no test_*.py: "
                         f"{stale}")

    def test_every_tests_star_suite_is_named_in_makefile(self) -> None:
        """W0.3: a new tests/<suite>/ cannot sit outside check silently."""
        mk = _makefile_text()
        check = re.search(r"(?m)^check:([^\n#]*)", mk)
        self.assertIsNotNone(check)
        check_leaves = check.group(1)
        missing: list[str] = []
        for name in sorted(_tests_suite_dirs()):
            if name in TESTS_SUITE_ALLOWLIST_UNGATED_DISCOVER:
                # Still require the name to appear somewhere in the Makefile.
                if name not in mk and f"tests/{name}" not in mk and f"tests.{name}" not in mk:
                    missing.append(name)
                continue
            if not _suite_named_in_makefile(name, mk):
                missing.append(name)
                continue
            # Wave-0 deferred suites must be check leaves when present as dirs
            # OR as named *-check targets (even if the dir is still absent).
            leaf = f"{name.replace('_', '-')}-check"
            alt = f"{name}-check"
            goal_leaf = f"{name}-tests" if name.startswith("goal") else None
            if name in {"bench", "primops", "conformance", "jstg_reader"}:
                self.assertTrue(
                    leaf in check_leaves or alt in check_leaves or name in check_leaves,
                    f"{name} must be a check leaf (got check=...{leaf}?)",
                )
            elif goal_leaf:
                self.assertIn(goal_leaf, check_leaves.split())
            elif name == "foundation":
                self.assertIn("foundation-tests", check_leaves.split())
            elif name == "e2e":
                self.assertIn("e2e", check_leaves.split())
        self.assertEqual(
            missing, [],
            "these tests/* suites are named by no Makefile gate path: "
            + ", ".join(missing),
        )


class CheckReportCoversTheGate(unittest.TestCase):
    """`make check-report` must run exactly what `make check` runs.

    `check` is a normal prerequisite list, so make stops at the first failure.
    On a clean clone that is `adapter-tests`, third in the list, so every
    check after it never runs -- which is precisely when their result is
    wanted, and
    is why the H8 decision had to be costed by hand.

    `check-report` runs each independently and reports all outcomes. That is
    only worth having if it covers the same set: a report quietly covering
    fewer checks than the gate is worse than no report, because it reads like
    a clean bill.

    Both directions, so neither list can gain or lose a check alone.
    """

    def _check_prereqs(self) -> set[str]:
        text = MAKEFILE.read_text(encoding="utf-8")
        m = re.search(r"^check:([^#\n]*)", text, re.M)
        if m is None:
            raise AssertionError("Makefile has no check target")
        return set(m.group(1).split())

    def _check_report_list(self) -> set[str]:
        text = MAKEFILE.read_text(encoding="utf-8")
        m = re.search(r"^CHECKS\s*:=\s*((?:[^\n\\]*\\\n)*[^\n]*)", text, re.M)
        if m is None:
            raise AssertionError("Makefile defines no CHECKS list")
        return set(m.group(1).replace("\\\n", " ").split())

    def test_every_backend_test_file_is_named_by_a_gate_target(self) -> None:
        """A backend suite the Makefile does not name runs in no gate.

        Passes vacuously while backend/ holds no tests, which is correct: it
        exists so that the FIRST one to land fails this until a target names
        it. That is the interface map's instruction -- add the target in the
        same commit as the test.
        """
        files = _backend_test_files()
        if not files:
            self.skipTest("backend/ holds no test files yet")
        mk = _makefile_text()
        # The first version matched on `Path(f).parent.name`, which is
        # "tests" -- a substring the Makefile contains everywhere
        # ("adapter-tests", "foundation-tests"), so the guard passed with an
        # unwired backend test present. Match the DIRECTORY PATH, which is
        # specific, and verify with the control below.
        unnamed = sorted(
            f for f in files
            if f not in mk
            and pathlib.Path(f).parent.as_posix() not in mk)
        self.assertEqual(
            unnamed, [],
            "these backend test files are named by no Makefile target, so they "
            "run in no gate: " + ", ".join(unnamed) + ". Add the target in the "
            "same commit as the test; Goal 0002's H2 was 192 tests running in "
            "no gate while completion records cited `make ready` green.")

    def test_check_report_covers_every_check(self) -> None:
        gate, report = self._check_prereqs(), self._check_report_list()
        self.assertGreater(len(gate), 10, "parsed implausibly few prerequisites")
        self.assertEqual(
            gate - report, set(),
            "make check runs a check that check-report does not, so the report "
            "would read clean while the gate fails")
        self.assertEqual(
            report - gate, set(),
            "check-report runs something the gate does not; the report would "
            "fail on work no gate requires")

    def test_gate_star_union_equals_check_leaves(self) -> None:
        """B3-5: compute union of gate-* prereqs; must equal check's leaves."""
        text = MAKEFILE.read_text(encoding="utf-8")
        gate_names = re.findall(r"(?m)^(gate-[a-z0-9-]+):", text)
        self.assertTrue(gate_names)
        union: set[str] = set()
        for gate in gate_names:
            m = re.search(rf"^{re.escape(gate)}:([^#\n]*)", text, re.M)
            self.assertIsNotNone(m, gate)
            for leaf in m.group(1).split():
                if not leaf.startswith("gate-"):
                    union.add(leaf)
        check = self._check_prereqs()
        self.assertEqual(sorted(union), sorted(check))


if __name__ == "__main__":
    unittest.main()
