#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``qual-consolidation`` Slice 8 (final push).

Fold review (``native-hs/frontend-tools``): the island stays. It carries
the hermetic C-preprocessor/unlit toolchain plus the frontend exec,
linker, wrapper, and producer stages (seven stable modules, the
``hs-cpp`` manifest, and the ``corpus/`` oracle), wired through 29
``-i`` closures and ``FrontendProducerCheck`` entry points in the
Makefile, with live cross-home importers in ``driver/``
(``SourceToJar`` over the exec/linker/wrapper stages) and ``mstg/``
(``UnifiedGhcdDaemon`` over the cpp/unlit stages), plus live
script/test references. The remaining-islands guard already pins it as
a unified fold home. Moving it would rewrite every live closure and
importer with zero consolidation gain, so the fold is declined and the
12-directory layout pins here.

Flag-sprawl retirement review: zero safe bucket-changing retirements.
All 215 ``retire-dead`` rows (181 env plus 34 sysprop) still carry
live test-side defining rows on disk (harness scaffolding, auditor
fixtures, refusal pins) with zero production reads, and every one of
the 42 ``retire-commit-default`` rows stays live in production except
the single known zero-read dead alias of the canonical fast switch,
whose entire footprint is three probe-script launch lines that co-set
the canonical switch (removal deferred by the Slice-4 pin). The Slice
8 cleanup is therefore ground-truth resynchronization (``--write`` is
a no-op, ``--check`` stays green) plus the fail-closed guards below.

Defect under test: a final-push slice that (a) folds a live island
whose Makefile/importer/script wiring still resolves through it,
(b) retires a live toggle or harness pin while claiming it is dead, or
(c) lands with the flag-sprawl registry drifted from ground truth
after concurrent-slot landings.

Regression: the audit stays in sync with pinned bucket counts and
kind splits, every ``retire-dead`` row keeps zero production reads,
the ``frontend-tools`` island stays present with its key members, the
``native-hs/`` directory count pins at 12, the retired island
directories stay absent, and every A/B gate experiment token keeps a
live production read.

Positive (+): valid general inputs across the preserved surface --
the island keeps live Makefile closures and entry points, every
cross-home import resolves to the island home with stable module
names, every ``retire-dead`` row keeps live test-side defining rows
on disk, and synthetic controls with real production reads still
classify out of ``retire-dead`` (the bucket discriminates; it is not
a sink).

Negative (-): malformed and adversarial inputs fail closed -- no
``Makefile``/``scripts``/``tests``/``native-hs`` source references a
retired island path outside the intentional guard files, every
``retire-dead`` row keeps zero production reads with no defining file
under a retired directory or missing from disk, mention-only shapes
stay ``retire-dead`` but leave it the moment a real production read
appears, and uppercase/trailing-dot/bare-prefix literals are excluded
with no crash and no suppression of neighboring real flags.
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
GATE_SCRIPT = ROOT / "scripts/run_ab_reeval.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")

# Fragment-built vocabulary: concatenations never form an exact leaf
# literal or a complete env token on one source line, so this module
# contributes zero live-registry rows itself (only inexact trailing-dot
# literals and fragment pieces, never an exact leaf or a complete env
# token).
_GH = "ghc" + "jvm"
_G = _GH + "."
_FIX = "ghcjvm.fixture."
_S8_LEAF = _FIX + "s8leaf"
_S8_PHANTOM = _FIX + "s8phantom"
_S8_ENV = "GHC_" + "JVM_FIXTURE_S8"
_S8_REAL = "ghcjvm." + "s8real"
_S8_UP = "ghcjvm." + "Fixture.S8Widget"
# Canonical fast switch and its rts-prefixed dead alias (Slice-4 pin).
CANON = _G + "fastRuntime"
ALIAS = _G + "rts.fastRuntime"
# Live-registry pins (fragment-built for the same reason).
_VALIDATOR = "ghcjvm." + "validator"

# The island under Slice-8 review -> key members that must stay.
ISLAND = "native-hs/frontend-tools"
ISLAND_MEMBERS = (
    "NativeHsCpp.hs",
    "NativeUnlit.hs",
    "FrontendProducer.hs",
    "FrontendProducerCheck.hs",
    "FrontendExecBinding.hs",
    "FrontendExecBindingCheck.hs",
    "FrontendLinkerSupport.hs",
    "FrontendLinkerSupportCheck.hs",
    "FrontendWrapperSupport.hs",
    "FrontendWrapperSupportCheck.hs",
    "HsCppCacheKey.hs",
    "HsCppCheck.hs",
    "hs-cpp.cabal",
    "corpus/manifest.txt",
    "README.md",
)

# Cross-home importers that resolve through the island home:
# reader file -> expected island modules.
CROSS_HOME_READERS = (
    (
        "native-hs/driver/SourceToJar.hs",
        (
            "FrontendExecBinding",
            "FrontendLinkerSupport",
            "FrontendWrapperSupport",
        ),
    ),
    (
        "native-hs/mstg/UnifiedGhcdDaemon.hs",
        (
            "NativeHsCpp",
            "NativeUnlit",
        ),
    ),
)

# Retired island directories that must stay absent (recent folds; older
# retirements are pinned by test_remaining_island_folds and the
# arm32/declscc fold guard).
RETIRED_DIRS = (
    "native-hs/arm32",
    "native-hs/got-info-table",
    "native-hs/arm32-ncg",
    "native-hs/arm32-mstg-direct",
    "native-hs/decl-scc-frontend",
    "native-hs/declscc-multitarget",
    "native-hs/ghc-jvm-umbrella",
    "native-hs/pure-th",
    "native-hs/image-writer",
    "native-hs/pkg-cas",
    "native-hs/ppc64-ncg",
    "native-hs/s390x-ncg",
)

# Stale path shapes for the retired set: the plain path (covers the
# ``-i`` closure and entry-point forms), the ``../`` source-dir form,
# and the Haddock-escaped form (mirrors the remaining-islands guard).
STALE_RES = tuple(
    re.compile(tmpl % re.escape(name))
    for name in (
        "arm32",
        "got-info-table",
        "arm32-ncg",
        "arm32-mstg-direct",
        "decl-scc-frontend",
        "declscc-multitarget",
    )
    for tmpl in (
        r"native-hs/%s(?![A-Za-z0-9_-])",
        r"native-hs\\/%s(?![A-Za-z0-9_-])",
        r"(?<![A-Za-z0-9_.-])\.\./%s(?![A-Za-z0-9_-])",
    )
)

# Guard files that intentionally name retired island paths; skipped in
# the stale-reference sweep (this file skips itself via SELF).
SELF = "tests/foundation/test_qual_consolidation_s8_triad.py"
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_arm32_declscc_island_fold.py",
        "tests/foundation/test_batch22_slot1b_folds_triad.py",
        "tests/foundation/test_qual_consolidation_s7_triad.py",
        "tests/foundation/test_qual_flags_retirement_s4_triad.py",
        "tests/foundation/test_remaining_island_folds.py",
    }
)

# The S4-pinned dead-alias footprint: probe scripts whose launch lines
# co-set the alias alongside the canonical switch.
ALIAS_PROBE_FILES = (
    "scripts/run_ffm_native_boundary_probe.py",
    "scripts/run_crypto_ffm_probe.py",
    "scripts/run_flagship_cardano_probe.py",
)

LIVE_TREE = {
    "scripts/fixture_s8_probe.py": 'import os\nv = os.environ.get("%s", "dflt")\n' % _S8_ENV,
    "tests/fixture_s8_probe.py": 'import os\nv = os.environ.get("%s")\n' % _S8_ENV,
    "jvm/rts/src/fixture/rts/FixtureS8.java": (
        'boolean v = Boolean.getBoolean("%s");\n' % _S8_LEAF
    ),
    "scripts/fixture_s8_run.sh": 'java "-D%s=true" -jar app.jar\n' % _S8_LEAF,
}

PHANTOM_TREE = {
    "jvm/rts/src/fixture/rts/FixtureS8Phantom.java": (
        'package fixture;\n  public static final String P = "%s";\n' % _S8_PHANTOM
    ),
    "native-hs/driver/FixtureS8Phantom.hs": (
        'module FixtureS8Phantom where\nphantom = "%s"\n' % _S8_PHANTOM
    ),
}

EVIL_TREE = {
    "jvm/rts/src/fixture/rts/FixtureS8Evil.java": (
        'String a = "ghcjvm.";\n'
        'String u = "%s";\n' % _S8_UP
        + 'String d = "%s";\n' % (_FIX)
        + 'boolean t = Boolean.getBoolean("%s");\n' % _S8_REAL
    ),
    "scripts/fixture_s8_evil_run.sh": 'java "-D%s=false" -jar app.jar\n' % _S8_REAL,
}


def _registry():
    return json.loads(REGISTRY.read_text(encoding="utf-8"))


def _retire_dead(reg):
    return [f for f in reg["flags"] if f["bucket"] == "retire-dead"]


def _gate_tokens() -> list[str]:
    """Exact driver tokens from the A/B gate script."""
    found: list[str] = []
    for line in GATE_SCRIPT.read_text(encoding="utf-8").splitlines():
        for match in re.findall(r"-D(ghcjvm\.[A-Za-z0-9_.]+)=", line):
            name = match.rstrip(".")
            if name and name != "ghcjvm" and name not in found:
                found.append(name)
    return found


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal", ".c"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


def _module_name(path: Path) -> str | None:
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if stripped.startswith("module "):
            return stripped[len("module "):].split()[0]
    return None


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


class S8RegressionTests(unittest.TestCase):
    def test_flag_sprawl_audit_in_sync(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            capture_output=True,
            text=True,
            timeout=600,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("--check OK", proc.stdout)

    def test_bucket_counts_and_kind_splits_pinned(self) -> None:
        reg = _registry()
        by_bucket: dict[str, int] = {}
        for flag in reg["flags"]:
            by_bucket[flag["bucket"]] = by_bucket.get(flag["bucket"], 0) + 1
        self.assertEqual(reg["summary"]["total"], 381)
        self.assertEqual(by_bucket.get("keep-user"), 46)
        self.assertEqual(by_bucket.get("keep-diagnostic"), 78)
        self.assertEqual(by_bucket.get("retire-commit-default"), 42)
        self.assertEqual(by_bucket.get("retire-dead"), 215)
        kinds = [f["kind"] for f in reg["flags"] if f["bucket"] == "retire-dead"]
        self.assertEqual(sum(1 for k in kinds if k == "env"), 181)
        self.assertEqual(sum(1 for k in kinds if k == "sysprop"), 34)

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

    def test_frontend_tools_island_present_with_key_members(self) -> None:
        self.assertTrue((ROOT / ISLAND).is_dir(), "island gone: " + ISLAND)
        for name in ISLAND_MEMBERS:
            self.assertTrue(
                (ROOT / ISLAND / name).is_file(),
                "missing island member: %s/%s" % (ISLAND, name),
            )

    def test_native_hs_dir_count_pinned_at_twelve(self) -> None:
        dirs = sorted(p.name for p in (ROOT / "native-hs").iterdir() if p.is_dir())
        self.assertEqual(len(dirs), 12, "native-hs/ dir count moved: %r" % (dirs,))
        self.assertIn("frontend-tools", dirs)

    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED_DIRS:
            self.assertFalse(
                (ROOT / rel).exists(), "retired island still present: " + rel
            )

    def test_gate_experiment_flags_still_live(self) -> None:
        tokens = _gate_tokens()
        self.assertGreater(len(tokens), 0, "A/B gate experiment set is empty")
        by_name = {f["name"]: f for f in _registry()["flags"]}
        violations: list[str] = []
        for token in tokens:
            row = by_name.get(token)
            if row is None:
                violations.append("%s missing from registry" % token)
            elif row["production_reads"] < 1:
                violations.append("%s has no production read" % token)
        self.assertEqual(violations, [])

    def test_commit_default_rows_stay_live_except_pinned_alias(self) -> None:
        by_name = {f["name"]: f for f in _registry()["flags"]}
        self.assertIn(CANON, by_name)
        self.assertGreaterEqual(by_name[CANON]["production_reads"], 1)
        self.assertIn(ALIAS, by_name)
        alias = by_name[ALIAS]
        self.assertEqual(alias["bucket"], "retire-commit-default")
        self.assertEqual(alias["production_reads"], 0)
        for probe in ALIAS_PROBE_FILES:
            self.assertTrue((ROOT / probe).is_file(), "alias probe gone: " + probe)


class S8PositiveTests(unittest.TestCase):
    def test_island_keeps_live_makefile_wiring(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/frontend-tools", text)
        self.assertGreaterEqual(
            text.count("-inative-hs/frontend-tools"), 20, "closure breadth lost"
        )
        self.assertIn(
            "native-hs/frontend-tools/FrontendProducerCheck.hs", text
        )

    def test_cross_home_imports_resolve_with_stable_module_names(self) -> None:
        for reader_rel, modules in CROSS_HOME_READERS:
            body = (ROOT / reader_rel).read_text(encoding="utf-8")
            for mod in modules:
                self.assertIn(
                    "import " + mod, body, "%s lost import: %s" % (reader_rel, mod)
                )
                home = ROOT / ISLAND / (mod + ".hs")
                self.assertTrue(home.is_file(), "island module gone: " + mod)
                self.assertEqual(
                    _module_name(home), mod, "module renamed by drift: " + mod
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
        env = by_name[("env", _S8_ENV)]
        self.assertIn(env.bucket, ("keep-user", "keep-diagnostic"))
        self.assertEqual(env.prod_reads, 1)
        self.assertGreaterEqual(env.test_refs, 1)
        leaf = by_name[("sysprop", _S8_LEAF)]
        self.assertEqual(leaf.bucket, "retire-commit-default")
        self.assertEqual(leaf.prod_reads, 1)
        self.assertGreaterEqual(leaf.override_refs, 1)


class S8NegativeTests(unittest.TestCase):
    def test_no_stale_retired_island_path_references(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel in GUARD_FILES:
                continue
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                for stale_re in STALE_RES:
                    if stale_re.search(line):
                        stale.append("%s:%d:%s" % (rel, i, line.strip()[:100]))
                        break
        self.assertEqual(stale, [])

    def test_retired_flags_fail_closed(self) -> None:
        reg = _registry()
        retired = [f for f in reg["flags"] if f["bucket"] == "retire-dead"]
        self.assertGreater(len(retired), 0, "expected a non-empty retire-dead set")
        violations: list[str] = []
        for flag in retired:
            if flag["production_reads"] != 0:
                violations.append(
                    "%s has %d production reads"
                    % (flag["name"], flag["production_reads"])
                )
            for row in flag["defining"]:
                rel = row["file"]
                if rel.startswith(tuple(d + "/" for d in RETIRED_DIRS)):
                    violations.append(
                        "%s still defined under retired dir: %s"
                        % (flag["name"], row["file"])
                    )
                elif row["role"] in ("read", "override", "set") and not (
                    ROOT / rel
                ).is_file():
                    violations.append(
                        "%s references missing file: %s" % (flag["name"], row["file"])
                    )
        self.assertEqual(violations, [])

    def test_phantom_leaves_dead_only_on_real_read(self) -> None:
        entries = audit.build_inventory(scan_files(dict(PHANTOM_TREE)))
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", _S8_PHANTOM)].bucket, "retire-dead")
        with_read = dict(PHANTOM_TREE)
        with_read["jvm/rts/src/fixture/rts/FixtureS8Read.java"] = (
            'String v = System.getProperty("%s");\n' % _S8_PHANTOM
        )
        entries = audit.build_inventory(scan_files(with_read))
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertNotEqual(
            by_name[("sysprop", _S8_PHANTOM)].bucket, "retire-dead"
        )

    def test_malformed_literals_excluded_fail_closed(self) -> None:
        flags = scan_files(dict(EVIL_TREE))
        names = {name for (kind, name) in flags if kind == "sysprop"}
        self.assertNotIn("ghcjvm", names)
        self.assertNotIn(_FIX[:-1], names)
        self.assertNotIn(_S8_UP, names)
        # The neighboring real leaf survives the adversarial neighbors.
        self.assertIn(("sysprop", _S8_REAL), flags)
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", _S8_REAL)].prod_reads, 1)
        self.assertGreaterEqual(by_name[("sysprop", _S8_REAL)].override_refs, 1)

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
