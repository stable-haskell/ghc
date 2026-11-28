#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``qual-consolidation`` slice 2 (``qual-flags`` + ``qual-folds``).

Defect under test: a consolidation pass that (a) lets the flag-sprawl
registry drift from ground truth after concurrent-slot landings, (b)
silently retires a live toggle (benchmark A/B gate experiment or genuine
runtime knob), or (c) folds a live ``native-hs`` island whose Makefile
targets and active slots still need it.

Slice-2 audit outcome (this lane): zero safe production-code retirements.
Every ``retire-commit-default`` entry examined outside the busy files
(``ImportDirectLowering``, ``JvmDirectWorkerLowering``,
``ImmediateContAndTailLowering``, ``DemandProducerCloningPass``,
``SccSupermethodLowering``, ``RefusalHistogram``,
``SpeculativeEvalBootstrap``, ``Apply``/``ApplyBootstrap``, ``Pap``,
``Linker``, ``Dispatcher``, ``JarMain``) keeps a live production branch
with harnesses pinning both modes, and the Wave-41 A/B gate
(``run_ab_reeval.py``) still toggles seven of them. Genuine knobs
(``rts.prof``/``rts.xc``, ``pkgCasDir``, ``ffi.*``) stay operable. The
registry work for this lane is therefore ground-truth regeneration
(count drift from concurrent landings, no bucket changes) with
``--check`` kept green, plus the fail-closed guards below. No
``native-hs`` island moves in this lane: the umbrella is pinned by the
unified-GHC triad (later folded into ``native-hs/mstg/`` by Wave-1
``qual-folds`` Slice 6; the live-island list below tracks the unified
home), ``arm32`` keeps live Makefile targets (later folded into
``native-hs/codegen/`` by Wave-1 ``qual-consolidation`` Slice 7; the
live-island list below tracks the unified home), and
``frontend-tools`` keeps live Makefile targets.

Fragment-built vocabulary: no single source line forms an exact leaf
literal, so this module contributes zero live-registry rows itself.

Regression: the audit stays in sync, every A/B-gate experiment token
stays live in production, every genuine knob stays operable, and the
registry summary stays internally consistent.

Positive (+): the live islands (umbrella in its Slice 6 ``mstg/``
home, arm32 in its Slice 7 ``codegen/`` home, frontend-tools) stay
present with their Makefile entry points wired, and the umbrella Cabal
surface keeps re-exporting the unified hierarchy.

Negative (-): every ``retire-dead`` row keeps zero production reads with
no dangling defining file; the documented never-read gate token stays
``retire-dead``; every registry name stays well-formed (no trailing
dots, no uppercase segments, no duplicates), so malformed or phantom
inputs fail closed instead of inventoried.
"""

from __future__ import annotations

import json
import re
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"
GATE_SCRIPT = ROOT / "scripts/run_ab_reeval.py"
AUDIT_SCRIPT = ROOT / "scripts/audit_flag_sprawl.py"

# Fragment-built flag vocabulary: concatenations never form an exact leaf
# literal on one source line, so this module adds no registry rows.
_GH = "ghc" + "jvm"
_G = _GH + "."
KNOB_RTS_PROF = _G + "rts.prof"
KNOB_RTS_XC = _G + "rts.xc"
KNOB_PKG_CAS_DIR = _G + "pkgCasDir"
KNOB_FFI_ALLOW = _G + "ffi.allowJavaFfi"
KNOB_FFI_LIST = _G + "ffi.javaAllowlist"
NEVER_READ_TOKEN = _G + "codegen.boundedLazySpillWindow"

GENUINE_KNOBS = (
    KNOB_RTS_PROF,
    KNOB_RTS_XC,
    KNOB_PKG_CAS_DIR,
    KNOB_FFI_ALLOW,
    KNOB_FFI_LIST,
)

# Live islands this lane reviewed and left in place (umbrella pinned by
# the unified-GHC triad, later folded into native-hs/mstg/ by Wave-1
# qual-folds Slice 6; the others keep live Makefile entry points).
LIVE_ISLAND_FILES = (
    "native-hs/mstg/GhcJvmUmbrella.hs",
    "native-hs/mstg/GhcJvmUmbrellaCheck.hs",
    "native-hs/mstg/ghc-jvm-umbrella.cabal",
    "native-hs/codegen/Arm32NcgCheck.hs",
    "native-hs/codegen/Arm32DirectCompilerMain.hs",
    "native-hs/codegen/Arm32DirectCodegenCheck.hs",
    "native-hs/frontend-tools/FrontendProducerCheck.hs",
    "native-hs/frontend-tools/FrontendExecBindingCheck.hs",
)
MAKEFILE_ENTRY_POINTS = (
    "check-arm32-ncg",
    "check-arm32-mstg-direct",
    "-inative-hs/frontend-tools",
)


def _registry() -> dict:
    return json.loads(REGISTRY.read_text(encoding="utf-8"))


def _by_name(reg: dict) -> dict[str, dict]:
    return {f["name"]: f for f in reg["flags"]}


def _gate_tokens() -> list[str]:
    """Exact ``-Dghcjvm.*=value`` experiment tokens from the A/B gate script."""
    found: list[str] = []
    for line in GATE_SCRIPT.read_text(encoding="utf-8").splitlines():
        for match in re.findall(r"-D(ghcjvm\.[A-Za-z0-9_.]+)=", line):
            name = match.rstrip(".")
            if name and name != "ghcjvm" and name not in found:
                found.append(name)
    return found


class Slice2RegressionTests(unittest.TestCase):
    def test_audit_check_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(AUDIT_SCRIPT), "--check"],
            capture_output=True,
            text=True,
            timeout=600,
        )
        self.assertEqual(
            proc.returncode, 0, "audit --check failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        )
        self.assertIn("--check OK", proc.stdout)

    def test_gate_experiment_flags_still_live(self) -> None:
        tokens = _gate_tokens()
        # The gate must pin a non-vacuous experiment set; otherwise this
        # regression guard would pass while covering nothing.
        self.assertGreater(len(tokens), 0, "A/B gate experiment set is empty")
        by_name = _by_name(_registry())
        violations: list[str] = []
        for token in tokens:
            row = by_name.get(token)
            if row is None:
                violations.append("%s missing from registry" % token)
            elif row["production_reads"] < 1:
                violations.append("%s has no production read" % token)
        self.assertEqual(violations, [])

    def test_genuine_knobs_still_operable(self) -> None:
        by_name = _by_name(_registry())
        for knob in GENUINE_KNOBS:
            with self.subTest(knob=knob):
                self.assertIn(knob, by_name, "genuine knob retired: %s" % knob)
                self.assertGreaterEqual(
                    by_name[knob]["production_reads"],
                    1,
                    "genuine knob has no production read: %s" % knob,
                )

    def test_registry_summary_consistent(self) -> None:
        reg = _registry()
        flags = reg["flags"]
        self.assertEqual(reg["summary"]["total"], len(flags))
        for bucket in ("keep-user", "keep-diagnostic", "retire-commit-default", "retire-dead"):
            self.assertEqual(
                reg["summary"][bucket],
                sum(1 for f in flags if f["bucket"] == bucket),
                "stale summary count: %s" % bucket,
            )
        self.assertEqual(
            len({(f["kind"], f["name"]) for f in flags}),
            len(flags),
            "duplicate (kind, name) rows",
        )


class Slice2PositiveTests(unittest.TestCase):
    def test_live_islands_present_with_entry_points(self) -> None:
        for rel in LIVE_ISLAND_FILES:
            self.assertTrue((ROOT / rel).is_file(), "live island member missing: %s" % rel)
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in MAKEFILE_ENTRY_POINTS:
            self.assertIn(entry, text, "Makefile entry point missing: %s" % entry)

    def test_umbrella_cabal_wiring_valid(self) -> None:
        # Slice 6 home: the umbrella island folded into native-hs/mstg/.
        cabal = (ROOT / "native-hs/mstg/ghc-jvm-umbrella.cabal").read_text(
            encoding="utf-8"
        )
        self.assertIn("GhcJvmUmbrella", cabal)
        check = (ROOT / "native-hs/mstg/GhcJvmUmbrellaCheck.hs").read_text(
            encoding="utf-8"
        )
        # The check gate exercises the umbrella surface side by side with
        # the direct hierarchy imports (no stale island indirection).
        self.assertIn("import GhcJvmUmbrella", check)

    def test_knob_defaults_are_documented_and_valid(self) -> None:
        by_name = _by_name(_registry())
        for knob in GENUINE_KNOBS:
            with self.subTest(knob=knob):
                row = by_name[knob]
                self.assertTrue(
                    isinstance(row["default"], str) and row["default"] != "",
                    "knob lacks a documented default: %s" % knob,
                )
                self.assertTrue(
                    isinstance(row["rationale"], str) and row["rationale"] != "",
                    "knob lacks a documented rationale: %s" % knob,
                )


class Slice2NegativeTests(unittest.TestCase):
    def test_retire_dead_fail_closed(self) -> None:
        reg = _registry()
        retired = [f for f in reg["flags"] if f["bucket"] == "retire-dead"]
        self.assertGreater(len(retired), 0, "expected a non-empty retire-dead set")
        violations: list[str] = []
        for flag in retired:
            if flag["production_reads"] != 0:
                violations.append(
                    "%s has %d production reads" % (flag["name"], flag["production_reads"])
                )
            for row in flag["defining"]:
                if row["role"] in ("read", "override", "set") and not (
                    ROOT / row["file"]
                ).is_file():
                    violations.append(
                        "%s references missing file: %s" % (flag["name"], row["file"])
                    )
        self.assertEqual(violations, [])

    def test_never_read_gate_token_stays_retired(self) -> None:
        row = _by_name(_registry()).get(NEVER_READ_TOKEN)
        self.assertIsNotNone(row, "documented never-read token missing from registry")
        assert row is not None
        self.assertEqual(row["bucket"], "retire-dead")
        self.assertEqual(row["production_reads"], 0)

    def test_registry_names_wellformed_no_phantoms(self) -> None:
        reg = _registry()
        violations: list[str] = []
        for flag in reg["flags"]:
            name = flag["name"]
            if not name or name.endswith("."):
                violations.append("malformed name: %r" % name)
            elif flag["kind"] == "sysprop" and name.startswith("ghcjvm."):
                segments = name.split(".")[1:]
                if not all(seg and seg[0].islower() for seg in segments):
                    violations.append("phantom/uppercase sysprop name: %r" % name)
            elif flag["kind"] == "env":
                if not re.fullmatch(r"GHC_[A-Z][A-Z0-9_]*", name):
                    violations.append("malformed env name: %r" % name)
        self.assertEqual(violations, [])


if __name__ == "__main__":
    unittest.main()
