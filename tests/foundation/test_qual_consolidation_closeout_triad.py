#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``qual-consolidation`` closeout (sign-off).

Fold review (``native-hs/`` pins at 12 unified homes): every remaining
home is a live consolidation target with its own Makefile ``-i``
closures, entry points, and cross-home importers. Folding any of them
further would rewrite live wiring with zero consolidation gain, so the
fold program stops here and the 12-home layout pins:

* ``clr`` -- CLR/CIL backend home (bounded accelerator, out of scope).
* ``codegen`` -- NCG/image/JAR emission home (Arm64/Rv64/X86_64 atoms,
  the folded Arm32/pcc64/s390x backends, image writers, pure compiler).
* ``declscc`` -- declaration-SCC analysis home over boot sources.
* ``driver`` -- pipeline/policy/prune/stackage-conformance home.
* ``frontend-tools`` -- hermetic cpp/unlit/exec/linker/wrapper home
  (Slice-8 review: stays, wired through 29 Makefile closures).
* ``ghcd`` -- persistent compiler-daemon home.
* ``jstg`` -- JSTG validation home.
* ``llvm`` -- LLVM bitcode-pipe home (bounded accelerator, out of
  scope).
* ``mstg`` -- MSTG pipeline home (CAS, PureTH, umbrella manifest).
* ``native-cli`` -- native CLI envelope home.
* ``plan`` -- plan/pipeline corpus and scaling-check home.
* ``wasmgc`` -- WasmGC emission home (bounded accelerator, out of
  scope).

Flag-sprawl retirement review: zero safe bucket-changing retirements.
All 215 ``retire-dead`` rows (181 env plus 34 sysprop) still carry
live test-side defining rows on disk (harness scaffolding, auditor
fixtures, refusal pins) with zero production reads, so deleting any
of them breaks a live target. All 42 ``retire-commit-default`` rows
stay live in production except the single known zero-read dead alias
of the canonical fast switch, whose entire production footprint is
three probe-script launch lines that co-set the canonical switch:
removal is behavior-neutral but would move the Slice-3-pinned dead
count, so it stays deferred and its footprint pins here instead. The
supported driver surface (every ``keep-user`` compiler row) and the
A/B gate experiment tokens keep live production reads. The closeout
is therefore ground-truth resynchronization (``--write`` is a no-op,
``--check`` stays green) plus the fail-closed guards below.

Defect under test: a closeout that (a) folds a live home whose
Makefile/importer/script wiring still resolves through it, (b)
retires a live toggle or harness pin while claiming it is dead, or
(c) lands with the flag-sprawl registry drifted from ground truth.

Regression: the audit stays in sync with pinned bucket counts and
kind splits, every ``retire-dead`` row keeps zero production reads,
the 12-home layout pins exact, the retired-island union stays absent,
the dead-alias footprint pins at the three co-setting probe scripts,
and every A/B gate experiment token keeps a live production read.

Positive (+): valid general inputs across the preserved surface --
every home keeps live Makefile closures and entry members, the pinned
cross-home imports resolve with stable module names, every
``retire-dead`` row keeps live test-side defining rows on disk, every
active compatibility row keeps a live production read, and synthetic
controls with real production reads still classify out of
``retire-dead`` (the bucket discriminates; it is not a sink).

Negative (-): malformed and adversarial inputs fail closed -- the
retired-island union stays absent with no defining row under a
retired directory or missing from disk, an unregistered synthetic
token fails the audit closed, mention-only shapes stay
``retire-dead`` but leave it the moment a real production read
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
TESTS = ROOT / "tests" / "foundation"
REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"
GATE_SCRIPT = ROOT / "scripts/run_ab_reeval.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_test(name):
    spec = importlib.util.spec_from_file_location(
        name, TESTS / (name + ".py")
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")
_remaining = _load_test("test_remaining_island_folds")
_s7 = _load_test("test_qual_consolidation_s7_triad")
_s8 = _load_test("test_qual_consolidation_s8_triad")

# Fragment-built vocabulary: concatenations never form an exact leaf
# literal or a complete env token on one source line, so this module
# contributes zero live-registry rows itself (mirrors the S4/S7/S8
# discipline).
_GH = "ghc" + "jvm"
_G = _GH + "."
_FIX = "ghcjvm.fixture."
# Canonical fast switch and its rts-prefixed dead alias (S4 pin).
CANON = _G + "fastRuntime"
ALIAS = _G + "rts.fastRuntime"
# Closeout synthetic leaves (fragment-built for the same reason).
_C_LEAF = _FIX + "closeoutLeaf"
_C_PHANTOM = _FIX + "closeoutPhantom"
_C_SYNTH = _FIX + "closeoutSynth"
_C_ENV = "GHC_" + "JVM_FIXTURE_CLOSEOUT"
_C_REAL = "ghcjvm." + "closeoutReal"
_C_UP = "ghcjvm." + "Fixture.CloseoutWidget"

# The twelve unified homes that pin the closeout layout.
TWELVE_HOMES = (
    "native-hs/clr",
    "native-hs/codegen",
    "native-hs/declscc",
    "native-hs/driver",
    "native-hs/frontend-tools",
    "native-hs/ghcd",
    "native-hs/jstg",
    "native-hs/llvm",
    "native-hs/mstg",
    "native-hs/native-cli",
    "native-hs/plan",
    "native-hs/wasmgc",
)

# Per-home key members that must stay (spot pins, not full manifests:
# the full per-fold member lists live in the remaining-islands guard
# and the S7/S8 triads).
HOME_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/clr": ("CilAst.hs", "CilDllWriter.hs"),
    "native-hs/codegen": ("PureCompilerMain.hs", "ElfWriter.hs"),
    "native-hs/declscc": ("DeclSccBootInterface.hs", "DeclSccAbiCasStore.hs"),
    "native-hs/driver": ("SourceToJar.hs", "AtomicOutput.hs"),
    "native-hs/frontend-tools": ("FrontendProducer.hs", "NativeHsCpp.hs"),
    "native-hs/ghcd": ("DapRuntimeGate.hs", "check-ghcd-mcp.sh"),
    "native-hs/jstg": ("CanonicalValidate.hs", "BinderValidate.hs"),
    "native-hs/llvm": ("BitcodePipeMain.hs", "BitcodeLinter.hs"),
    "native-hs/mstg": ("MstgAst.hs", "cas-ghc-lib.cabal"),
    "native-hs/native-cli": ("EnvelopeMain.hs", "JarMain.hs"),
    "native-hs/plan": ("CharChr.hs", "ByteArrayLifecycleChain.hs"),
    "native-hs/wasmgc": ("MstgToWasmGc.hs", "WasmGcAbiImport.hs"),
}

# Cross-home importers that resolve through the unified homes (the
# load-bearing reader edges re-pinned at closeout).
CROSS_HOME_READERS = (
    ("native-hs/driver/SourceToJar.hs", ("FrontendExecBinding",)),
    ("native-hs/mstg/UnifiedGhcdDaemon.hs", ("NativeHsCpp",)),
    ("native-hs/mstg/PureThLiveProbe.hs", ("MstgToArm32Atoms",)),
)

MODULE_HOMES = {
    "FrontendExecBinding": "native-hs/frontend-tools",
    "NativeHsCpp": "native-hs/frontend-tools",
    "MstgToArm32Atoms": "native-hs/codegen",
}

# Retired-island union: the full remaining-islands retired list plus
# the Slice-7/Slice-8 retired sets (runtime values imported from the
# sibling guards, so this module carries no retired-path literal and
# stays clean under their stale-reference sweeps).
RETIRED_UNION = tuple(
    sorted(set(_remaining.RETIRED) | set(_s7.RETIRED_DIRS) | set(_s8.RETIRED_DIRS))
)

# The S4-pinned dead-alias footprint: probe scripts whose launch lines
# co-set the alias alongside the canonical switch.
ALIAS_PROBE_FILES = (
    "scripts/run_ffm_native_boundary_probe.py",
    "scripts/run_crypto_ffm_probe.py",
    "scripts/run_flagship_cardano_probe.py",
)

LIVE_TREE = {
    "scripts/fixture_closeout_probe.py": 'import os\nv = os.environ.get("%s", "dflt")\n' % _C_ENV,
    "tests/fixture_closeout_probe.py": 'import os\nv = os.environ.get("%s")\n' % _C_ENV,
    "jvm/rts/src/fixture/rts/FixtureCloseout.java": (
        'boolean v = Boolean.getBoolean("%s");\n' % _C_LEAF
    ),
    "scripts/fixture_closeout_run.sh": 'java "-D%s=true" -jar app.jar\n' % _C_LEAF,
}

PHANTOM_TREE = {
    "jvm/rts/src/fixture/rts/FixtureCloseoutPhantom.java": (
        'package fixture;\n  public static final String P = "%s";\n' % _C_PHANTOM
    ),
    "native-hs/driver/FixtureCloseoutPhantom.hs": (
        'module FixtureCloseoutPhantom where\nphantom = "%s"\n' % _C_PHANTOM
    ),
}

EVIL_TREE = {
    "jvm/rts/src/fixture/rts/FixtureCloseoutEvil.java": (
        'String a = "ghcjvm.";\n'
        'String u = "%s";\n' % _C_UP
        + 'String d = "%s";\n' % (_FIX)
        + 'boolean t = Boolean.getBoolean("%s");\n' % _C_REAL
    ),
    "scripts/fixture_closeout_evil_run.sh": 'java "-D%s=false" -jar app.jar\n' % _C_REAL,
}


def _registry():
    return json.loads(REGISTRY.read_text(encoding="utf-8"))


def _by_name(reg):
    return {f["name"]: f for f in reg["flags"]}


def _gate_tokens() -> list[str]:
    """Exact driver tokens from the A/B gate script."""
    found: list[str] = []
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


def _module_name(path: Path) -> str | None:
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if stripped.startswith("module "):
            return stripped[len("module "):].split()[0]
    return None


class CloseoutRegressionTests(unittest.TestCase):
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
        self.assertEqual(len(reg["flags"]), 381)
        self.assertEqual(by_bucket.get("keep-user"), 46)
        self.assertEqual(by_bucket.get("keep-diagnostic"), 78)
        self.assertEqual(by_bucket.get("retire-commit-default"), 42)
        self.assertEqual(by_bucket.get("retire-dead"), 215)
        kinds = [f["kind"] for f in reg["flags"] if f["bucket"] == "retire-dead"]
        self.assertEqual(sum(1 for k in kinds if k == "env"), 181)
        self.assertEqual(sum(1 for k in kinds if k == "sysprop"), 34)

    def test_twelve_homes_pinned_exact(self) -> None:
        dirs = sorted(p.name for p in (ROOT / "native-hs").iterdir() if p.is_dir())
        self.assertEqual(len(dirs), 12, "native-hs/ dir count moved: %r" % (dirs,))
        self.assertEqual(
            tuple("native-hs/" + name for name in dirs), TWELVE_HOMES
        )

    def test_retired_island_union_absent(self) -> None:
        self.assertGreater(len(RETIRED_UNION), 0, "retired union is empty")
        for rel in RETIRED_UNION:
            self.assertFalse(
                (ROOT / rel).exists(), "retired island still present: " + rel
            )

    def test_dead_alias_footprint_pinned(self) -> None:
        by_name = _by_name(_registry())
        self.assertIn(CANON, by_name)
        self.assertGreaterEqual(by_name[CANON]["production_reads"], 1)
        self.assertIn(ALIAS, by_name)
        alias = by_name[ALIAS]
        self.assertEqual(alias["bucket"], "retire-commit-default")
        self.assertEqual(alias["production_reads"], 0)
        prod_files = set()
        for entry in alias["defining"]:
            rel = entry["file"]
            is_prod = rel.startswith("scripts/") or (
                rel.startswith("jvm/") and "/test" not in rel
            ) or rel.startswith("native-hs/")
            if is_prod:
                self.assertNotEqual(
                    entry["role"], "read", "alias gained a prod read: %s" % rel
                )
                prod_files.add(rel)
        self.assertEqual(sorted(prod_files), sorted(ALIAS_PROBE_FILES))
        for rel in sorted(prod_files):
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn("-D" + ALIAS + "=true", text)
            self.assertIn("-D" + CANON + "=true", text)

    def test_gate_experiment_flags_still_live(self) -> None:
        tokens = _gate_tokens()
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


class CloseoutPositiveTests(unittest.TestCase):
    def test_every_home_keeps_makefile_closure_and_members(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for home in TWELVE_HOMES:
            short = home[len("native-hs/"):]
            self.assertIn(
                "-inative-hs/" + short, text, "home lost its include closure: " + home
            )
            self.assertIn(
                home + "/", text, "home lost its Makefile entry points: " + home
            )
            self.assertTrue((ROOT / home).is_dir(), "missing unified dir: " + home)
            for name in HOME_MEMBERS[home]:
                self.assertTrue(
                    (ROOT / home / name).is_file(),
                    "missing home member: %s/%s" % (home, name),
                )

    def test_cross_home_imports_resolve_with_stable_module_names(self) -> None:
        for reader_rel, modules in CROSS_HOME_READERS:
            body = (ROOT / reader_rel).read_text(encoding="utf-8")
            for mod in modules:
                self.assertIn(
                    "import " + mod, body, "%s lost import: %s" % (reader_rel, mod)
                )
                home = MODULE_HOMES[mod]
                path = ROOT / home / (mod + ".hs")
                self.assertTrue(path.is_file(), "unified module gone: " + mod)
                self.assertEqual(
                    _module_name(path), mod, "module renamed by drift: " + mod
                )

    def test_dead_rows_keep_live_test_side_defining_rows(self) -> None:
        missing: list[str] = []
        sourceless: list[str] = []
        for flag in _registry()["flags"]:
            if flag["bucket"] != "retire-dead":
                continue
            if not flag["defining"]:
                sourceless.append(flag["name"])
            for row in flag["defining"]:
                if not (ROOT / row["file"]).is_file():
                    missing.append("%s -> %s" % (flag["name"], row["file"]))
        self.assertEqual(sourceless, [])
        self.assertEqual(missing, [])

    def test_active_compat_rows_keep_live_production_reads(self) -> None:
        reg = _registry()
        user_surface = [
            f for f in reg["flags"]
            if f["kind"] == "compiler-flag" and f["bucket"] == "keep-user"
        ]
        self.assertGreater(len(user_surface), 0, "supported driver surface is empty")
        live_branches = [
            f for f in reg["flags"]
            if f["bucket"] == "retire-commit-default" and f["name"] != ALIAS
        ]
        self.assertGreater(len(live_branches), 0, "no live commit-default rows")
        violations = [
            "%s has no production read" % f["name"]
            for f in user_surface + live_branches
            if f["production_reads"] < 1
        ]
        self.assertEqual(violations, [])

    def test_production_reads_classify_out_of_retire_dead(self) -> None:
        flags = scan_files(dict(LIVE_TREE))
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        env = by_name[("env", _C_ENV)]
        self.assertIn(env.bucket, ("keep-user", "keep-diagnostic"))
        self.assertEqual(env.prod_reads, 1)
        self.assertGreaterEqual(env.test_refs, 1)
        leaf = by_name[("sysprop", _C_LEAF)]
        self.assertEqual(leaf.bucket, "retire-commit-default")
        self.assertEqual(leaf.prod_reads, 1)
        self.assertGreaterEqual(leaf.override_refs, 1)


class CloseoutNegativeTests(unittest.TestCase):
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
                if rel.startswith(tuple(d + "/" for d in RETIRED_UNION)):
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

    def test_no_dangling_actionable_defining_rows(self) -> None:
        dangling: list[str] = []
        for flag in _registry()["flags"]:
            for row in flag["defining"]:
                if row["role"] in ("read", "override", "set") and not (
                    ROOT / row["file"]
                ).is_file():
                    dangling.append("%s references missing %s" % (flag["name"], row["file"]))
        self.assertEqual(dangling, [])

    def test_unregistered_token_fails_audit_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(
                root,
                {"jvm/rts/src/fixture/rts/FixtureCloseoutBase.java": "package fixture;\n"},
            )
            reg = Path(tmp) / "registry.json"
            rep = Path(tmp) / "report.md"
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            before = json.loads(reg.read_text(encoding="utf-8"))
            self.assertNotIn(_C_SYNTH, [f["name"] for f in before["flags"]])
            with open(
                root / "jvm/rts/src/fixture/rts/FixtureCloseoutBase.java",
                "a",
                encoding="utf-8",
            ) as fh:
                fh.write('boolean v = Boolean.getBoolean("%s");\n' % _C_SYNTH)
            self.assertEqual(audit.cmd_check(root, reg), 1)

    def test_phantom_leaves_dead_only_on_real_read(self) -> None:
        entries = audit.build_inventory(scan_files(dict(PHANTOM_TREE)))
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", _C_PHANTOM)].bucket, "retire-dead")
        with_read = dict(PHANTOM_TREE)
        with_read["jvm/rts/src/fixture/rts/FixtureCloseoutRead.java"] = (
            'String v = System.getProperty("%s");\n' % _C_PHANTOM
        )
        entries = audit.build_inventory(scan_files(with_read))
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertNotEqual(
            by_name[("sysprop", _C_PHANTOM)].bucket, "retire-dead"
        )

    def test_malformed_literals_excluded_fail_closed(self) -> None:
        flags = scan_files(dict(EVIL_TREE))
        names = {name for (kind, name) in flags if kind == "sysprop"}
        self.assertNotIn("ghcjvm", names)
        self.assertNotIn(_FIX[:-1], names)
        self.assertNotIn(_C_UP, names)
        # The neighboring real leaf survives the adversarial neighbors.
        self.assertIn(("sysprop", _C_REAL), flags)
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        self.assertEqual(by_name[("sysprop", _C_REAL)].prod_reads, 1)
        self.assertGreaterEqual(by_name[("sysprop", _C_REAL)].override_refs, 1)


if __name__ == "__main__":
    unittest.main()

