#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Foundation regression: ghcd flag-sprawl retirement and unified CLI modes.

Covers WO-Q2C (retire superseded experimental flags from
``docs/reports/flag-sprawl-registry.json`` per ``INV-QUAL-006``) with a
``+`` / ``-`` / regression triad:

* Positive (``+``): the live registry validates against its documented
  schema; every active Wave 41 (iso-w41-01..07) kill-switch property is
  registered under its exact name and still read in ``jvm/`` /
  ``native-hs/``; the three unified-driver sources expose all 7
  consolidated protocol/tool modes.
* Negative (``-``): duplicate, unregistered, unknown-bucket/kind, and
  summary-conflicting flag shapes are rejected by the registry validator.
* Regression: the 7 retired Wave-41 ``-f*`` driver flags stay out of the
  registry, out of the unified driver, and out of the generated audit
  companion; no standalone ``mock`` flag module may re-enter the driver.
"""

from __future__ import annotations

import ast
import copy
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
REGISTRY = REPO / "docs/reports/flag-sprawl-registry.json"
REPORT = REPO / "docs/reports/FLAG-SPRAWL-AUDIT.md"
DRIVER_DIR = REPO / "native-hs/unified-mstg-driver"
W41_RIG = SCRIPTS / "run_ab_reeval.py"


def _load_audit():
    spec = importlib.util.spec_from_file_location(
        "audit_flag_sprawl", SCRIPTS / "audit_flag_sprawl.py"
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules["audit_flag_sprawl"] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load_audit()

# The 7 consolidated protocol/tool modes (WO-Q2 / WO-Q2B): accepted by the
# unified parser, dispatched in-process by the unified daemon.
SEVEN_MODES = (
    "--lsp",
    "--dap",
    "--mcp",
    "--native-cpp",
    "--pkg-cas",
    "--emit-legacy-hi",
    "-dynamic-too",
)

# Wave-41 ``-f*`` driver flags retired by WO-Q2C: graduated to ``-Dghcjvm.*``
# kill-switch sysprops, so they must no longer exist as registry entries or
# as live driver-surface spellings. (Historical mentions in Javadoc, the A/B
# rig, and bench tests are records, not surface.)
RETIRED_FSTAR_FLAGS = (
    "-fstingy-selector-peek",  # iso-w41-01
    "-funboxed-scalar-thunks",  # iso-w41-02
    "-fcondy-cross-module",  # iso-w41-03
    "-flazy-spill-window",  # iso-w41-04
    "-fgrin-eval-devirt",  # iso-w41-05
    "-fdemand-producer-clone",  # iso-w41-06
    "-foptimistic-eval-v2",  # iso-w41-07
)

# Wave-41 kill-switch sysprops with live readers under jvm//native-hs/.
# (The remaining rig kill-switches are A/B-harness only under scripts//
# tests/ and are covered by the registration leg, not the in-code leg.)
#
# Stored as (area, leaf) fragments and joined by _prop: a literal full
# property name in this file would itself be inventoried by
# scripts/audit_flag_sprawl.py (tests/ is a scanned side) and drift the
# registry's test_refs, so the exact spellings below must never appear as
# one string literal in any scanned file.
ACTIVE_W41_CODE_PROPS = (
    ("codegen", "stingySelectorPeek"),  # iso-w41-01, Codegen.java
    ("codegen", "condyCrossModule"),  # iso-w41-03, Codegen.java
    ("", "lazySpillWindow"),  # iso-w41-04, Dispatcher.java
    ("", "optimisticEval"),  # legacy gate, OptimisticEval.java
    ("codegen", "optimisticEvalV2"),  # iso-w41-07, OptimisticEval.java
)


def _prop(area: str, leaf: str) -> str:
    """Rejoin a fragmented Wave-41 property name at runtime."""
    return "ghcjvm." + (area + "." if area else "") + leaf

VALID_KINDS = ("sysprop", "env", "compiler-flag")
VALID_BUCKETS = (
    "keep-user",
    "keep-diagnostic",
    "retire-commit-default",
    "retire-dead",
)
FLAG_REQUIRED_KEYS = (
    "name",
    "kind",
    "bucket",
    "rationale",
    "default",
    "production_reads",
    "production_mentions",
    "test_refs",
    "override_refs",
    "hot_reads",
    "first_hot_read",
    "values_seen",
    "defining",
)


def validate_registry(doc) -> list[str]:
    """Check a flag-sprawl registry document against its schema.

    Returns a list of human-readable problems (empty means valid). The
    schema mirrors ``audit_flag_sprawl.registry_doc`` / ``Entry.to_json``:
    versioned envelope, summary consistent with the inventory, required
    keys and enum values per flag, unique ``(kind, name)`` rows, and no
    conflicting duplicates.
    """
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["registry root must be an object"]
    if doc.get("version") != 1:
        problems.append(f"registry version is {doc.get('version')!r}, want 1")
    for key in ("spec", "scope", "summary", "flags"):
        if key not in doc:
            problems.append(f"registry missing required key: {key}")
    if not isinstance(doc.get("spec"), str) or not doc.get("spec"):
        problems.append("registry spec must be a non-empty string")
    if not isinstance(doc.get("scope"), dict):
        problems.append("registry scope must be an object")
    summary = doc.get("summary")
    flags = doc.get("flags")
    if not isinstance(summary, dict):
        problems.append("registry summary must be an object")
    if not isinstance(flags, list):
        return problems + ["registry flags must be a list"]
    if isinstance(summary, dict):
        if summary.get("total") != len(flags):
            problems.append(
                "summary total conflicts with inventory: "
                f"summary={summary.get('total')!r} flags={len(flags)}"
            )
        for bucket in VALID_BUCKETS:
            want = sum(1 for f in flags if isinstance(f, dict) and f.get("bucket") == bucket)
            if summary.get(bucket) != want:
                problems.append(
                    f"summary bucket conflict for {bucket}: "
                    f"summary={summary.get(bucket)!r} inventory={want}"
                )
        for kind in VALID_KINDS:
            want = sum(1 for f in flags if isinstance(f, dict) and f.get("kind") == kind)
            if summary.get(kind) != want:
                problems.append(
                    f"summary kind conflict for {kind}: "
                    f"summary={summary.get(kind)!r} inventory={want}"
                )
    seen: dict[tuple, dict] = {}
    for i, flag in enumerate(flags):
        where = f"flags[{i}]"
        if not isinstance(flag, dict):
            problems.append(f"{where} must be an object")
            continue
        for key in FLAG_REQUIRED_KEYS:
            if key not in flag:
                problems.append(f"{where} missing required key: {key}")
        kind, name, bucket = flag.get("kind"), flag.get("name"), flag.get("bucket")
        if kind not in VALID_KINDS:
            problems.append(f"{where} has unknown kind: {kind!r}")
        if bucket not in VALID_BUCKETS:
            problems.append(f"{where} has unknown bucket: {bucket!r}")
        if not isinstance(name, str) or not name:
            problems.append(f"{where} has empty flag name")
        for key in (
            "production_reads",
            "production_mentions",
            "test_refs",
            "override_refs",
            "hot_reads",
        ):
            value = flag.get(key)
            if key in flag and (not isinstance(value, int) or value < 0):
                problems.append(f"{where} has invalid count {key}: {value!r}")
        if "values_seen" in flag and not isinstance(flag["values_seen"], list):
            problems.append(f"{where} values_seen must be a list")
        if "defining" in flag:
            defining = flag["defining"]
            if not isinstance(defining, list) or not defining:
                problems.append(f"{where} defining must be a non-empty list")
            else:
                for occ in defining:
                    if (
                        not isinstance(occ, dict)
                        or not occ.get("file")
                        or not isinstance(occ.get("line"), int)
                    ):
                        problems.append(f"{where} has malformed defining row: {occ!r}")
                        break
        key = (kind, name)
        if key in seen:
            other = seen[key]
            if other.get("bucket") != bucket or other.get("rationale") != flag.get("rationale"):
                problems.append(
                    f"conflicting duplicate flag: {kind} {name} "
                    f"(buckets {other.get('bucket')!r} vs {bucket!r})"
                )
            else:
                problems.append(f"duplicate flag: {kind} {name}")
        else:
            seen[key] = flag
    return problems


def _read_registry() -> dict:
    return json.loads(REGISTRY.read_text(encoding="utf-8"))


def _w41_toggles_from_rig() -> dict[str, tuple[str, str]]:
    """Parse ``W41_TOGGLES`` out of scripts/run_ab_reeval.py without import.

    Importing the rig would pull ``perf_dashboard``; static AST parsing keeps
    this foundation test dependency-free while still pinning the exact
    iso-id -> (driver flag, kill-switch) contract.
    """
    tree = ast.parse(W41_RIG.read_text(encoding="utf-8"))
    for node in ast.walk(tree):
        if isinstance(node, ast.Assign) and any(
            isinstance(t, ast.Name) and t.id == "W41_TOGGLES" for t in node.targets
        ):
            return ast.literal_eval(node.value)
        if (
            isinstance(node, ast.AnnAssign)
            and isinstance(node.target, ast.Name)
            and node.target.id == "W41_TOGGLES"
        ):
            return ast.literal_eval(node.value)
    raise AssertionError("W41_TOGGLES not found in scripts/run_ab_reeval.py")


class RegistrySchemaPositiveTest(unittest.TestCase):
    def test_registry_validates_clean(self):
        self.assertEqual(validate_registry(_read_registry()), [])

    def test_summary_counts_match_inventory(self):
        doc = _read_registry()
        self.assertEqual(doc["summary"]["total"], len(doc["flags"]))

    def test_wave41_kill_switches_registered_exact(self):
        """Every iso-w41-01..07 kill-switch is registered under its exact name."""
        toggles = _w41_toggles_from_rig()
        self.assertEqual(
            sorted(toggles),
            [f"iso-w41-{i:02d}" for i in range(1, 8)],
            "W41 rig must define exactly iso-w41-01..07",
        )
        by_key = {(f["kind"], f["name"]): f for f in _read_registry()["flags"]}
        for iso in sorted(toggles):
            _driver_flag, kill_switch = toggles[iso]
            prop = kill_switch[len("-D") :].split("=")[0]
            self.assertIn(
                ("sysprop", prop),
                by_key,
                f"{iso} kill-switch {prop} missing from registry",
            )

    def test_active_wave41_flags_exist_in_code(self):
        """Every active Wave-41 property is still read in jvm//native-hs/."""
        props = [_prop(area, leaf) for area, leaf in ACTIVE_W41_CODE_PROPS]
        missing = [
            prop
            for prop in props
            if subprocess.run(
                ["grep", "-rl", prop, "jvm", "native-hs"],
                cwd=REPO,
                capture_output=True,
                text=True,
            ).returncode
            != 0
        ]
        self.assertEqual(missing, [], f"Wave-41 props vanished from code: {missing}")
        by_key = {(f["kind"], f["name"]): f for f in _read_registry()["flags"]}
        for prop in props:
            self.assertIn(("sysprop", prop), by_key)

    def test_unified_cli_files_expose_seven_modes(self):
        """Parser, daemon, and driver main jointly expose all 7 modes.

        ``UnifiedCliFlags.hs`` owns acceptance (including ``-dynamic-too``
        via ``WayErasure.acceptDynamicToo``); ``UnifiedGhcdDaemon.hs`` owns
        in-process dispatch; ``UnifiedMstgDriverMain.hs`` documents the six
        interactive modes and routes argv through ``parseCliFlags`` for the
        seventh, so the spelling exists exactly once.
        """
        texts = {
            name: (DRIVER_DIR / name).read_text(encoding="utf-8")
            for name in (
                "UnifiedCliFlags.hs",
                "UnifiedGhcdDaemon.hs",
                "UnifiedMstgDriverMain.hs",
            )
        }
        for mode in SEVEN_MODES:
            self.assertIn(mode, texts["UnifiedCliFlags.hs"], f"parser lacks {mode}")
            self.assertIn(mode, texts["UnifiedGhcdDaemon.hs"], f"daemon lacks {mode}")
        for mode in SEVEN_MODES:
            if mode == "-dynamic-too":
                continue
            self.assertIn(
                mode, texts["UnifiedMstgDriverMain.hs"], f"driver main lacks {mode}"
            )
        self.assertIn("parseCliFlags", texts["UnifiedMstgDriverMain.hs"])
        for mode in SEVEN_MODES:
            self.assertTrue(
                any(mode in text for text in texts.values()),
                f"{mode} exposed by none of the unified driver sources",
            )

    def test_live_audit_check_green(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            capture_output=True,
            text=True,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("--check OK", proc.stdout)


class RegistryValidatorNegativeTest(unittest.TestCase):
    def test_duplicate_entries_rejected(self):
        doc = _read_registry()
        doc["flags"].append(copy.deepcopy(doc["flags"][0]))
        problems = validate_registry(doc)
        self.assertTrue(
            any("duplicate flag" in p for p in problems),
            f"exact duplicate accepted: {problems}",
        )

    def test_conflicting_duplicate_entries_rejected(self):
        doc = _read_registry()
        clone = copy.deepcopy(doc["flags"][0])
        clone["bucket"] = (
            "retire-dead" if clone["bucket"] != "retire-dead" else "keep-user"
        )
        doc["flags"].append(clone)
        problems = validate_registry(doc)
        self.assertTrue(
            any("conflicting duplicate" in p for p in problems),
            f"conflicting duplicate accepted: {problems}",
        )

    def test_unknown_bucket_rejected(self):
        doc = _read_registry()
        doc["flags"][0]["bucket"] = "keep-forever"
        self.assertTrue(
            any("unknown bucket" in p for p in validate_registry(doc))
        )

    def test_unknown_kind_rejected(self):
        doc = _read_registry()
        doc["flags"][0]["kind"] = "firmware-flag"
        self.assertTrue(any("unknown kind" in p for p in validate_registry(doc)))

    def test_missing_required_key_rejected(self):
        doc = _read_registry()
        del doc["flags"][0]["bucket"]
        self.assertTrue(
            any("missing required key: bucket" in p for p in validate_registry(doc))
        )

    def test_summary_conflict_rejected(self):
        doc = _read_registry()
        doc["summary"]["total"] = len(doc["flags"]) + 1
        self.assertTrue(
            any("conflicts with inventory" in p for p in validate_registry(doc))
        )

    def test_unregistered_flag_rejected_by_audit(self):
        """A live code flag missing from the registry fails the audit."""
        # Fragmented for the same reason as ACTIVE_W41_CODE_PROPS: the full
        # literal must not appear in this scanned file.
        probe = "ghcjvm." + "q2c.unregistered" + "Probe"
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "jvm/rts/src/ghcjvm/rts"
            src.mkdir(parents=True)
            (src / "Q2cProbe.java").write_text(
                f'package ghcjvm.rts;\nclass Q2cProbe {{\n'
                f'  static boolean on() {{ return Boolean.getBoolean("{probe}"); }}\n'
                f'}}\n',
                encoding="utf-8",
            )
            live = audit.build_inventory(audit.scan_root(root))
            problems = audit.check_entries(live, _read_registry())
            self.assertTrue(
                any("unregistered flag" in p and probe in p for p in problems),
                f"unregistered probe accepted: {problems}",
            )


class RetirementRegressionTest(unittest.TestCase):
    def test_retired_fstar_absent_from_registry(self):
        names = {f["name"] for f in _read_registry()["flags"]}
        reintroduced = [f for f in RETIRED_FSTAR_FLAGS if f in names]
        self.assertEqual(reintroduced, [], f"retired flags re-registered: {reintroduced}")

    def test_retired_fstar_absent_from_unified_driver(self):
        hits = []
        for path in sorted(DRIVER_DIR.glob("*.hs")):
            text = path.read_text(encoding="utf-8")
            for flag in RETIRED_FSTAR_FLAGS:
                if flag in text:
                    hits.append(f"{path.name}: {flag}")
        self.assertEqual(hits, [], f"retired flags back in driver surface: {hits}")

    def test_no_standalone_mock_flag_modules(self):
        mock_modules = [
            p.name
            for p in DRIVER_DIR.iterdir()
            if "mock" in p.name.lower() and p.suffix == ".hs"
        ]
        self.assertEqual(mock_modules, [], f"standalone mock modules: {mock_modules}")
        hits = [
            p.name
            for p in sorted(DRIVER_DIR.glob("*.hs"))
            if "--mock" in p.read_text(encoding="utf-8")
        ]
        self.assertEqual(hits, [], f"--mock flag spellings in driver: {hits}")

    def test_retired_fstar_absent_from_audit_companion(self):
        text = REPORT.read_text(encoding="utf-8")
        hits = [f for f in RETIRED_FSTAR_FLAGS if f in text]
        self.assertEqual(hits, [], f"retired flags linger in companion report: {hits}")


if __name__ == "__main__":
    unittest.main()
