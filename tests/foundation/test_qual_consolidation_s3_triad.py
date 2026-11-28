# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``qual-consolidation`` Slice 3 (``qual-folds`` + ``qual-flags``).

Slice 3 audits the full ``retire-dead`` set (215 env/sysprop rows: 181 env
plus 34 sysprop, zero production reads) for clean deletion candidates in old
provenance, unused scripts, and Makefile lines, and re-examines the four
remaining candidate islands (``plan``, ``frontend-tools``, ``native-cli``,
``ghc-jvm-umbrella``) for genuinely mergeable orphan modules.

Finding: zero safe deletions, zero safe folds. Every remaining
``retire-dead`` row is live harness or test scaffolding (executable-suite
environment inputs, auditor fixtures, refusal pins), an auditor-pinned
engine-ID phantom, or load-bearing Makefile plumbing; every candidate
island is an active domain package, a unified fold home, or a just-landed
umbrella with its own green triad. Removing any of them breaks live
targets or the audit itself. The Slice 3 cleanup is therefore the
fail-closed guards below plus stale-artifact retirement.

Wave-1 ``qual-folds`` Slice 6 addendum: the ``ghc-jvm-umbrella``
candidate is now folded into ``native-hs/mstg/`` (the MSTG home
alongside the hierarchy members the umbrella re-exports). The S3
``ISLAND_MEMBERS`` pin below tracks the fold: the umbrella members
moved flat into ``mstg/`` with stable module names, and the umbrella
Cabal/triad assertions below read from the unified home.

regression leg: the flag-sprawl audit stays in sync (``--check`` green),
the ``retire-dead`` count and kind split pin at 215 = 181 + 34 with zero
production reads on every row, the engine-ID phantom row stays
``retire-dead``, and the four candidate islands stay present with their
key members.
positive (+) leg: valid general inputs across the preserved surface --
each island keeps live Makefile/compiler wiring and entry points, every
``retire-dead`` row keeps live test-side defining rows on disk, and
synthetic controls with real production reads still classify out of
``retire-dead`` (the bucket discriminates; it is not a sink).
negative (-) leg: malformed and adversarial inputs fail closed --
mention-only shapes stay ``retire-dead`` but leave it the moment a real
production read appears, uppercase/trailing-dot/bare-prefix literals are
excluded with no crash and no suppression of neighboring real flags,
and no actionable defining row dangles at a missing file.
"""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")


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


# Fragment-built vocabulary: concatenations never form an exact leaf
# literal on one source line, so this module contributes zero
# live-registry rows itself (only inexact trailing-dot literals and
# fragment pieces, never an exact leaf or a complete env token).
_FIX = "ghcjvm.fixture."
_S3_LEAF = _FIX + "s3leaf"
_S3_PHANTOM = _FIX + "s3phantom"
_S3_ENV = "GHC_" + "JVM_FIXTURE_S3"
_S3_REAL = "ghcjvm." + "s3real"
_S3_UP = "ghcjvm." + "Fixture.S3Widget"
# Live-registry pins (fragment-built for the same reason).
_VALIDATOR = "ghcjvm." + "validator"
_GHC_VER = "GHC_" + "VER"
_GHC_TEST_ONLY = "GHC_" + "JVM_TEST_ONLY"

# Candidate islands under Slice 3 review -> key members that must stay.
ISLAND_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/plan": (
        "ghc-jvm-plan.cabal",
        "PlanCollectionCheck.hs",
        "CharChr.hs",
    ),
    "native-hs/frontend-tools": (
        "NativeHsCpp.hs",
        "NativeUnlit.hs",
        "FrontendProducerCheck.hs",
        "corpus/manifest.txt",
    ),
    "native-hs/native-cli": (
        "JarMain.hs",
        "EnvelopeMain.hs",
        "Pipeline.hs",
        "SourceToJarLiveCheck.hs",
    ),
    "native-hs/mstg": (
        "ghc-jvm-umbrella.cabal",
        "GhcJvmUmbrella.hs",
        "GhcJvmUmbrellaCheck.hs",
    ),
}

# Live compiler wiring: exact Makefile include closures per island. The
# umbrella is cabal-consumed (Lane 38 triad), so it is pinned through its
# manifest instead of a Makefile closure.
MAKEFILE_CLOSURES = (
    "-inative-hs/plan",
    "-inative-hs/native-cli",
    "-inative-hs/frontend-tools",
)

LIVE_TREE = {
    "scripts/fixture_s3_probe.py": 'import os\nv = os.environ.get("%s", "dflt")\n' % _S3_ENV,
    "tests/fixture_s3_probe.py": 'import os\nv = os.environ.get("%s")\n' % _S3_ENV,
    "jvm/rts/src/fixture/rts/FixtureS3.java": (
        'boolean v = Boolean.getBoolean("%s");\n' % _S3_LEAF
    ),
    "scripts/fixture_s3_run.sh": 'java "-D%s=true" -jar app.jar\n' % _S3_LEAF,
}

PHANTOM_TREE = {
    "jvm/rts/src/fixture/rts/FixtureS3Phantom.java": (
        'package fixture;\n  public static final String P = "%s";\n' % _S3_PHANTOM
    ),
    "native-hs/driver/FixtureS3Phantom.hs": (
        'module FixtureS3Phantom where\nphantom = "%s"\n' % _S3_PHANTOM
    ),
}

EVIL_TREE = {
    "jvm/rts/src/fixture/rts/FixtureS3Evil.java": (
        'String a = "ghcjvm.";\n'
        'String u = "%s";\n' % _S3_UP
        + 'String d = "%s";\n' % (_FIX)
        + 'boolean t = Boolean.getBoolean("%s");\n' % _S3_REAL
    ),
    "scripts/fixture_s3_evil_run.sh": 'java "-D%s=false" -jar app.jar\n' % _S3_REAL,
}


def _registry():
    return json.loads(REGISTRY.read_text(encoding="utf-8"))


def _retire_dead(reg):
    return [f for f in reg["flags"] if f["bucket"] == "retire-dead"]


class S3RegressionTests(unittest.TestCase):
    def test_flag_sprawl_audit_in_sync(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            capture_output=True,
            text=True,
            timeout=600,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("--check OK", proc.stdout)

    def test_retire_dead_count_and_split_pinned(self) -> None:
        reg = _registry()
        dead = _retire_dead(reg)
        kinds: dict[str, int] = {}
        for flag in dead:
            kinds[flag["kind"]] = kinds.get(flag["kind"], 0) + 1
        self.assertEqual(len(dead), 215, "retire-dead total moved: %r" % (kinds,))
        self.assertEqual(kinds.get("env", 0), 181, "env split moved: %r" % (kinds,))
        self.assertEqual(kinds.get("sysprop", 0), 34, "sysprop split moved: %r" % (kinds,))

    def test_retire_dead_zero_production_reads(self) -> None:
        violations = [
            "%s has %d production reads" % (flag["name"], flag["production_reads"])
            for flag in _retire_dead(_registry())
            if flag["production_reads"] != 0
        ]
        self.assertEqual(violations, [])

    def test_phantom_engine_id_stays_retire_dead(self) -> None:
        live = {f["name"]: f for f in _registry()["flags"]}
        self.assertIn(_VALIDATOR, live)
        row = live[_VALIDATOR]
        self.assertEqual(row["bucket"], "retire-dead")
        self.assertEqual(row["production_reads"], 0)

    def test_candidate_islands_present_with_key_members(self) -> None:
        for island, members in ISLAND_MEMBERS.items():
            self.assertTrue((ROOT / island).is_dir(), "island gone: " + island)
            for name in members:
                self.assertTrue(
                    (ROOT / island / name).is_file(),
                    "missing island member: %s/%s" % (island, name),
                )


class S3PositiveTests(unittest.TestCase):
    def test_islands_keep_live_makefile_wiring(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for closure in MAKEFILE_CLOSURES:
            self.assertIn(closure, text, "lost Makefile closure: " + closure)
        self.assertIn("native-hs/plan/PlanCollectionCheck.hs", text)
        self.assertIn("native-hs/native-cli/JarMain.hs", text)
        self.assertIn("native-hs/native-cli/EnvelopeMain.hs", text)
        self.assertIn("native-hs/frontend-tools/FrontendProducerCheck.hs", text)

    def test_umbrella_keeps_cabal_wiring_and_triad(self) -> None:
        # Slice 6 home: the umbrella island folded into native-hs/mstg/.
        cabal = (ROOT / "native-hs/mstg/ghc-jvm-umbrella.cabal").read_text(
            encoding="utf-8"
        )
        for mod in ("GhcJvmUmbrella", "PkgCasFormat", "GreenCst"):
            self.assertIn(mod, cabal, "umbrella manifest lost module: " + mod)
        self.assertTrue(
            (ROOT / "tests/foundation/test_qual_unified_ghc_triad.py").is_file(),
            "umbrella triad gone",
        )

    def test_dead_rows_keep_live_test_side_defining_rows(self) -> None:
        missing: list[str] = []
        sourceless: list[str] = []
        for flag in _retire_dead(_registry()):
            if not flag["defining"]:
                sourceless.append(flag["name"])
            for row in flag["defining"]:
                if not (ROOT / row["file"]).is_file():
                    missing.append("%s -> %s" % (flag["name"], row["file"]))
        self.assertEqual(sourceless, [])
        self.assertEqual(missing, [])

    def test_production_reads_classify_out_of_retire_dead(self) -> None:
        flags = scan_files(dict(LIVE_TREE))
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        env = by_name[("env", _S3_ENV)]
        self.assertIn(env.bucket, ("keep-user", "keep-diagnostic"))
        self.assertEqual(env.prod_reads, 1)
        self.assertGreaterEqual(env.test_refs, 1)
        leaf = by_name[("sysprop", _S3_LEAF)]
        self.assertEqual(leaf.bucket, "retire-commit-default")
        self.assertEqual(leaf.prod_reads, 1)
        self.assertGreaterEqual(leaf.override_refs, 1)


class S3NegativeTests(unittest.TestCase):
    def test_phantom_leaves_dead_only_on_real_read(self) -> None:
        entries = audit.build_inventory(scan_files(dict(PHANTOM_TREE)))
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", _S3_PHANTOM)].bucket, "retire-dead")
        with_read = dict(PHANTOM_TREE)
        with_read["jvm/rts/src/fixture/rts/FixtureS3Read.java"] = (
            'String v = System.getProperty("%s");\n' % _S3_PHANTOM
        )
        entries = audit.build_inventory(scan_files(with_read))
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertNotEqual(
            by_name[("sysprop", _S3_PHANTOM)].bucket, "retire-dead"
        )

    def test_malformed_literals_excluded_fail_closed(self) -> None:
        flags = scan_files(dict(EVIL_TREE))
        names = {name for (kind, name) in flags if kind == "sysprop"}
        self.assertNotIn("ghcjvm", names)
        self.assertNotIn(_FIX[:-1], names)
        self.assertNotIn(_S3_UP, names)
        # The neighboring real leaf survives the adversarial neighbors.
        self.assertIn(("sysprop", _S3_REAL), flags)
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", _S3_REAL)].prod_reads, 1)
        self.assertGreaterEqual(by_name[("sysprop", _S3_REAL)].override_refs, 1)

    def test_no_dangling_actionable_defining_rows(self) -> None:
        dangling: list[str] = []
        for flag in _registry()["flags"]:
            for row in flag["defining"]:
                if row["role"] in ("read", "override", "set") and not (
                    ROOT / row["file"]
                ).is_file():
                    dangling.append("%s references missing %s" % (flag["name"], row["file"]))
        self.assertEqual(dangling, [])


if __name__ == "__main__":
    unittest.main()
