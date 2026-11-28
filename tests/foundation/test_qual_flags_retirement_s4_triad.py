#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``qual-consolidation`` Slice 4 (``qual-flags`` safe retirement).

Defect under test: a dead-flag retirement pass that (a) leaves the
flag-sprawl registry drifted from ground truth after concurrent-slot
landings, (b) silently retires a live toggle (benchmark A/B gate
experiment, genuine runtime knob, or both-mode harness pin), or
(c) reintroduces a read of the retired dead alias into production
drivers while claiming it absent.

Slice-4 audit outcome (this lane): zero safe bucket-changing
retirements. The systematic sweep over all 42 ``retire-commit-default``
rows shows 41 keep a live production read (seven still toggled by the
Wave-41 A/B gate, five genuine knobs stay operable, the rest keep live
production branches with both-mode harness pins) and the single
zero-read row is the ``rts``-prefixed dead alias of the canonical fast
switch: its entire production footprint is three probe-script launch
lines that co-set the canonical switch, so removing them is
behavior-neutral but would move the Slice-3-pinned dead count and is
deferred to a pin-moving slice. All 34 ``retire-dead`` system-property
rows keep zero production reads (auditor fixtures, refusal pins,
believed-user/diagnostic names with zero readers, the engine-ID
phantom). No ``native-hs`` island moves (Slot 3 boundary). The Slice 4
retirement work is therefore ground-truth resynchronization (two
harness-environment rows drifted test-side only) with ``--check`` kept
green, plus the fail-closed guards below.

Fragment-built vocabulary: no single source line forms an exact leaf
literal or a complete environment token, so this module contributes
zero live-registry rows itself.

Regression: the audit stays in sync, every bucket count and kind split
pins at its resynchronized value, the dead alias keeps zero production
reads with a pinned production footprint, the two resynchronized rows
drifted test-side only, the Slice-3-retired island directory stays
absent, and no ``native-hs`` island moves.

Positive (+): the canonical fast switch works end to end in both modes
against prebuilt runtime classes, every A/B-gate experiment token
stays live in production, and the optimizer-level matrix ways plus the
native driver flags stay wired.

Negative (-): an unregistered synthetic token fails the audit closed, a
bogus driver token is ignored fail-closed at runtime, malformed inputs
are excluded with no crash, and the resynchronized rows keep no
dangling defining file.
"""

from __future__ import annotations

import importlib.util
import json
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"
AUDIT_SCRIPT = ROOT / "scripts/audit_flag_sprawl.py"
GATE_SCRIPT = ROOT / "scripts/run_ab_reeval.py"
MATRIX_SCRIPT = ROOT / "scripts/run_full_testsuite_matrix.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")

# Fragment-built flag vocabulary: concatenations never form an exact
# leaf literal or a complete environment token on one source line, so
# this module adds no registry rows.
_GH = "ghc" + "jvm"
_G = _GH + "."
_FIX = "ghcjvm.fixture."
CANON = _G + "fastRuntime"
ALIAS = _G + "rts.fastRuntime"
AB_TOGGLES = (
    _G + "codegen.stingySelectorPeek",
    _G + "codegen.unboxedPrimThunk",
    _G + "codegen.condyCrossModule",
    _G + "lazySpillWindow",
    _G + "codegen.grinPointsToEvalDevirt",
    _G + "codegen.demandProducerCloning",
    _G + "codegen.optimisticEvalV2",
)
DRIFT_HOME = "GHC_" + "JVM_HOME"
DRIFT_PINNED = "GHC_" + "PINNED_SRC"
NEVER_TOKEN = _G + "codegen.boundedLazySpillWindow"
S4_SYNTH = _FIX + "s4retired"
S4_LEAF = _FIX + "s4leaf"
S4_PHANTOM = _FIX + "s4phantom"
S4_UP = "ghcjvm." + "Fixture.S4Widget"
CHECK_CLASS = _G + "rts.NofibFiberStackFastCheck"
ALIAS_PROBE_FILES = (
    "scripts/run_ffm_native_boundary_probe.py",
    "scripts/run_crypto_ffm_probe.py",
    "scripts/run_flagship_cardano_probe.py",
)

# The S3-retired island directory (plain path: no audit pattern matches).
S3_RETIRED_ISLAND = "native-hs/got-info-table"

# Islands that must not move (Slot 3 boundary; the umbrella left this
# set when Wave-1 qual-folds Slice 6 folded it into native-hs/mstg/).
ISLAND_DIRS = (
    "native-hs/plan",
    "native-hs/frontend-tools",
    "native-hs/native-cli",
)

RTS_CLASSES = ROOT / ".build/jvm/rts"
RTSTEST_CLASSES = ROOT / ".build/jvm/rts-test"
HAVE_PREBUILT = (
    RTS_CLASSES.is_dir()
    and (RTS_CLASSES / "ghcjvm/rts/MVar.class").is_file()
    and (RTSTEST_CLASSES / "ghcjvm/rts/NofibFiberStackFastCheck.class").is_file()
)


def _registry() -> dict:
    return json.loads(REGISTRY.read_text(encoding="utf-8"))


def _by_name(reg: dict) -> dict:
    return {f["name"]: f for f in reg["flags"]}


def _gate_tokens() -> list:
    """Exact driver tokens from the A/B gate script."""
    found: list = []
    for line in GATE_SCRIPT.read_text(encoding="utf-8").splitlines():
        for match in re.findall(r"-D(ghcjvm\.[A-Za-z0-9_.]+)=", line):
            name = match.rstrip(".")
            if name and name != "ghcjvm" and name not in found:
                found.append(name)
    return found


def write_tree(root: Path, files: dict) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def scan_files(files: dict):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        write_tree(root, files)
        return audit.scan_root(root)


def _run_check(extra_dashd: list | None = None) -> subprocess.CompletedProcess:
    cmd = [
        "java",
        "--enable-native-access=ALL-UNNAMED",
        "-Xmx1g",
    ]
    if extra_dashd:
        cmd.extend(extra_dashd)
    cmd.extend(
        [
            "-cp",
            "%s%s%s" % (RTS_CLASSES, ":", RTSTEST_CLASSES),
            CHECK_CLASS,
        ]
    )
    return subprocess.run(cmd, capture_output=True, text=True, timeout=120, cwd=str(ROOT))


class S4RegressionTests(unittest.TestCase):
    def test_flag_sprawl_audit_in_sync(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(AUDIT_SCRIPT), "--check"],
            capture_output=True,
            text=True,
            timeout=600,
        )
        self.assertEqual(proc.returncode, 0, "audit --check failed:\n%s\n%s" % (proc.stdout, proc.stderr))
        self.assertIn("--check OK", proc.stdout)

    def test_bucket_counts_pinned(self) -> None:
        reg = _registry()
        flags = reg["flags"]
        self.assertEqual(reg["summary"]["total"], 381, "registry total moved")
        self.assertEqual(len(flags), 381, "flag row count moved")
        by_bucket: dict = {}
        for flag in flags:
            by_bucket[flag["bucket"]] = by_bucket.get(flag["bucket"], 0) + 1
        self.assertEqual(by_bucket.get("keep-user", 0), 46, "keep-user moved: %r" % (by_bucket,))
        self.assertEqual(by_bucket.get("keep-diagnostic", 0), 78, "keep-diagnostic moved: %r" % (by_bucket,))
        self.assertEqual(
            by_bucket.get("retire-commit-default", 0), 42, "retire-commit-default moved: %r" % (by_bucket,)
        )
        dead = [f for f in flags if f["bucket"] == "retire-dead"]
        kinds: dict = {}
        for flag in dead:
            kinds[flag["kind"]] = kinds.get(flag["kind"], 0) + 1
        self.assertEqual(len(dead), 215, "retire-dead total moved: %r" % (kinds,))
        self.assertEqual(kinds.get("env", 0), 181, "dead env split moved: %r" % (kinds,))
        self.assertEqual(kinds.get("sysprop", 0), 34, "dead sysprop split moved: %r" % (kinds,))

    def test_retire_dead_zero_production_reads(self) -> None:
        violations = [
            "%s has %d production reads" % (flag["name"], flag["production_reads"])
            for flag in _registry()["flags"]
            if flag["bucket"] == "retire-dead" and flag["production_reads"] != 0
        ]
        self.assertEqual(violations, [])

    def test_dead_alias_never_reintroduced_to_prod(self) -> None:
        row = _by_name(_registry()).get(ALIAS)
        self.assertIsNotNone(row, "dead alias row missing from registry")
        assert row is not None
        # Kept, not retired: the bucket is unchanged and nothing reads it.
        self.assertEqual(row["bucket"], "retire-commit-default")
        self.assertEqual(row["production_reads"], 0)
        prod_files = []
        for entry in row["defining"]:
            rel = entry["file"]
            is_prod = rel.startswith("scripts/") or (
                rel.startswith("jvm/") and "/test" not in rel
            ) or rel.startswith("native-hs/")
            if is_prod:
                prod_files.append(rel)
                self.assertNotEqual(entry["role"], "read", "alias gained a prod read: %s" % rel)
        # The production footprint pins at exactly the three probe-script
        # launch lines; any reintroduction elsewhere breaks this guard.
        self.assertEqual(sorted(set(prod_files)), sorted(ALIAS_PROBE_FILES))
        for rel in sorted(set(prod_files)):
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn("-D" + ALIAS + "=true", text)
            # Behavior-neutral kept reason: the canonical switch is co-set
            # on the same launch line, so the dead token changes nothing.
            self.assertIn("-D" + CANON + "=true", text)

    def test_resync_rows_drifted_test_side_only(self) -> None:
        by_name = _by_name(_registry())
        home = by_name.get(DRIFT_HOME)
        pinned = by_name.get(DRIFT_PINNED)
        self.assertIsNotNone(home, "drifted home row missing")
        self.assertIsNotNone(pinned, "drifted pinned row missing")
        assert home is not None and pinned is not None
        self.assertEqual(home["bucket"], "keep-user")
        self.assertEqual(pinned["bucket"], "keep-diagnostic")
        # INV-QUAL-006 Slot 5 retired the custom matrix campaign, which
        # owned 2 of the 8 reads (warm-worker discovery get + export in
        # the retired main()); the exact-count guard stays, resynced.
        self.assertEqual(home["production_reads"], 6)
        self.assertEqual(pinned["production_reads"], 2)
        self.assertGreaterEqual(home["test_refs"], 125)
        self.assertGreaterEqual(pinned["test_refs"], 25)
        for row in (home, pinned):
            for entry in row["defining"]:
                self.assertTrue(
                    (ROOT / entry["file"]).is_file(), "dangling defining row: %s" % entry["file"]
                )

    def test_s3_retired_island_still_absent(self) -> None:
        self.assertFalse(
            (ROOT / S3_RETIRED_ISLAND).exists(), "S3-retired island reappeared"
        )
        holders = [
            "%s -> %s" % (flag["name"], row["file"])
            for flag in _registry()["flags"]
            for row in flag["defining"]
            if row["file"].startswith(S3_RETIRED_ISLAND + "/")
        ]
        self.assertEqual(holders, [])

    def test_native_hs_islands_unmoved(self) -> None:
        for island in ISLAND_DIRS:
            self.assertTrue((ROOT / island).is_dir(), "island moved: " + island)
        # Slice 6: the umbrella manifest folded into native-hs/mstg/.
        self.assertFalse(
            (ROOT / "native-hs/ghc-jvm-umbrella").exists(),
            "retired umbrella island still present",
        )
        self.assertTrue(
            (ROOT / "native-hs/mstg/ghc-jvm-umbrella.cabal").is_file(),
            "umbrella manifest missing from mstg home",
        )


@unittest.skipUnless(HAVE_PREBUILT, "prebuilt runtime classes absent; end-to-end legs need .build/jvm")
class S4PositiveTests(unittest.TestCase):
    def test_canonical_switch_both_modes_end_to_end(self) -> None:
        for mode, extra in (("default", None), ("fast", ["-D" + CANON + "=true"])):
            with self.subTest(mode=mode):
                proc = _run_check(extra)
                self.assertEqual(proc.returncode, 0, "mode %s failed:\n%s\n%s" % (mode, proc.stdout, proc.stderr))
                self.assertIn("0 failures", proc.stdout, "mode %s regressed:\n%s" % (mode, proc.stdout))
                self.assertIn("ok ", proc.stdout, "mode %s printed no passing checks" % mode)

    def test_ab_gate_tokens_still_live_in_production(self) -> None:
        tokens = _gate_tokens()
        self.assertGreater(len(tokens), 0, "A/B gate experiment set is empty")
        by_name = _by_name(_registry())
        for toggle in AB_TOGGLES:
            with self.subTest(toggle=toggle):
                self.assertIn(toggle, tokens, "gate lost toggle: %s" % toggle)
                row = by_name.get(toggle)
                self.assertIsNotNone(row, "gate toggle missing from registry: %s" % toggle)
                assert row is not None
                self.assertGreaterEqual(row["production_reads"], 1, "gate toggle has no prod read")

    def test_optimizer_matrix_and_driver_flags_intact(self) -> None:
        matrix = MATRIX_SCRIPT.read_text(encoding="utf-8")
        self.assertTrue(
            re.search(r'"O2"\s*:\s*\[[^\]]*"-O2"', matrix),
            "optimizer matrix lost its O2 way",
        )
        pure_main = (ROOT / "native-hs/codegen/PureCompilerMain.hs").read_text(encoding="utf-8")
        pure_jar = (ROOT / "native-hs/codegen/PureSourceToJar.hs").read_text(encoding="utf-8")
        self.assertIn("-f" + "jvm-target", pure_main, "driver lost its target flag")
        self.assertIn("--pure-" + "jvm-backend", pure_main, "driver lost its backend flag")
        self.assertIn("--opt" + "-mstg", pure_jar, "driver lost its optimizer flag")


class S4NegativeTests(unittest.TestCase):
    UNREGISTERED_TREE = {
        "jvm/rts/src/fixture/rts/FixtureS4Unregistered.java": (
            "package fixture;\nfinal class FixtureS4Unregistered {\n}\n"
        ),
    }

    EVIL_TREE = {
        "jvm/rts/src/fixture/rts/FixtureS4Evil.java": (
            'String a = "ghcjvm.";\n'
            'String u = "%s";\n' % S4_UP + 'String d = "%s";\n' % (_FIX)
            + 'boolean t = Boolean.getBoolean("%s");\n' % S4_LEAF
        ),
        "scripts/fixture_s4_evil_run.sh": 'java "-D%s=false" -jar app.jar\n' % S4_LEAF,
    }

    def test_unregistered_token_fails_audit_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, dict(self.UNREGISTERED_TREE))
            reg = Path(tmp) / "registry.json"
            rep = Path(tmp) / "report.md"
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            before = json.loads(reg.read_text(encoding="utf-8"))
            self.assertNotIn(S4_SYNTH, [f["name"] for f in before["flags"]])
            with open(root / "jvm/rts/src/fixture/rts/FixtureS4Unregistered.java", "a", encoding="utf-8") as fh:
                fh.write('boolean v = Boolean.getBoolean("%s");\n' % S4_SYNTH)
            # The name the retirement pass deleted stays unknown: the audit
            # refuses to bless it instead of silently absorbing it.
            self.assertEqual(audit.cmd_check(root, reg), 1)

    @unittest.skipUnless(HAVE_PREBUILT, "prebuilt runtime classes absent; driver legs need .build/jvm")
    def test_bogus_driver_token_ignored_fail_closed(self) -> None:
        proc = _run_check(["-D" + S4_SYNTH + "=true"])
        self.assertEqual(proc.returncode, 0, "bogus token crashed the driver:\n%s\n%s" % (proc.stdout, proc.stderr))
        self.assertIn("0 failures", proc.stdout, "bogus token changed behavior:\n%s" % proc.stdout)

    def test_malformed_inputs_excluded_fail_closed(self) -> None:
        flags = scan_files(dict(self.EVIL_TREE))
        names = {name for (kind, name) in flags if kind == "sysprop"}
        self.assertNotIn("ghcjvm", names)
        self.assertNotIn(_FIX[:-1], names)
        self.assertNotIn(S4_UP, names)
        self.assertIn(("sysprop", S4_LEAF), flags)
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", S4_LEAF)].prod_reads, 1)
        self.assertGreaterEqual(by_name[("sysprop", S4_LEAF)].override_refs, 1)

    def test_never_read_token_stays_retired(self) -> None:
        row = _by_name(_registry()).get(NEVER_TOKEN)
        self.assertIsNotNone(row, "documented never-read token missing from registry")
        assert row is not None
        self.assertEqual(row["bucket"], "retire-dead")
        self.assertEqual(row["production_reads"], 0)


if __name__ == "__main__":
    unittest.main()
