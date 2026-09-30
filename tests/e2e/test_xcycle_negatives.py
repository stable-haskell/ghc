# SPDX-License-Identifier: Apache-2.0
"""X-cycle link negatives (ADR 0016): cross-unit SCCs refuse loudly.

A cross-unit module cycle (SCC-D2) stops the link with
`cross-unit module cycle through ...` and a deterministic member list:
package dependencies are acyclic, so a mixed cycle implies mismatched or
tampered artefacts. Adjacent control: a self-import (a singleton SCC with
a self-edge, which GHC forbids at source level so no driver-built fixture
exists) links. Both jars are synthetic, built in-JVM by the test-only
probe `ghcjvm.rts.XCycleProbe` (jvm/rts/test): the single-unit driver
never builds a multi-unit layout. No production class carries a test hook.

An inconsistent SCC (P2b tamper shape: an arity-2 import of an arity-1
target across a cycle edge) refuses with the recorded reason, quoting
both sides and naming the exact module and binding. The tamper rewrites
one link manifest inside a copy of the built cyc jar (canonical spaceless
JSON, the only form the manifest reader accepts) and links it with
`Main --link-only` without running any block.
"""
from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_root_guard  # noqa: E402
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
FIX = ROOT / "tests" / "e2e" / "fixtures" / "caf-xmod"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600
LINK_TIMEOUT = 120
PROBE_TIMEOUT = 300
_WORK = tempfile.TemporaryDirectory()
_BUILDS: dict[tuple[str, str], tuple[subprocess.CompletedProcess, Path]] = {}


def build(case: str, entry: str, modules: list[str], level: str) -> tuple[subprocess.CompletedProcess, Path]:
    key = (case, level)
    if key not in _BUILDS:
        out = Path(_WORK.name) / f"{case}{level}"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", entry,
                            level, *[str(FIX / case / m) for m in modules]],
                           capture_output=True, text=True, timeout=TIMEOUT)
        _BUILDS[key] = (r, out)
    return _BUILDS[key]


def jar_of(case: str, entry: str, modules: list[str], level: str, test: unittest.TestCase) -> Path:
    r, out = build(case, entry, modules, level)
    test.assertEqual(r.returncode, 0, f"{case} {level} build failed:\n{r.stderr}")
    return out / "program.jar"


def manifest_of(jar: Path, module: str) -> dict:
    with zipfile.ZipFile(jar) as z:
        for name in z.namelist():
            if name.endswith(".link.json"):
                m = json.loads(z.read(name))
                if m["module"] == module:
                    return m
    raise AssertionError(f"no manifest for {module} in {jar}")


def link_only(jar: Path, entry: str) -> subprocess.CompletedProcess:
    """Link the program without running it; exit 3 on link refusal."""
    root = build_root_guard.resolve_build_root(ROOT)
    rts = root / "jvm" / "rts"
    if not rts.is_dir():
        raise AssertionError(f"missing JVM classes under {root}/jvm; run make jvm first")
    home = os.environ.get("JAVA_HOME")
    java = str(Path(home) / "bin" / "java") if home else "java"
    return procgroup.run([java, "-cp", str(rts), "ghcjvm.rts.Main", "--link-only",
                           str(jar), entry, "0"],
                          capture_output=True, text=True, timeout=LINK_TIMEOUT)


def tampered(jar: Path, name: str, module: str, edit) -> Path:
    """Copy `jar`, applying `edit` to `module`'s link manifest. Canonical
    spaceless JSON: the manifest reader refuses any other form."""
    dst = Path(_WORK.name) / f"{name}.jar"
    with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(dst, "w", zipfile.ZIP_DEFLATED) as zout:
        for entry in zin.namelist():
            data = zin.read(entry)
            if entry.endswith(".link.json"):
                m = json.loads(data)
                if m["module"] == module:
                    edit(m)
                    data = json.dumps(m, separators=(",", ":")).encode()
            zout.writestr(entry, data)
    return dst


def import_of(manifest: dict, module: str, name: str) -> dict:
    for i in manifest["imports"]:
        if i["id"].get("module") == module and i["id"].get("name") == name:
            return i
    raise AssertionError(f"no import {module}.{name} in manifest for {manifest['module']}")


def probe(scenario: str):
    """Link one synthetic scenario without running any block; report the outcome."""
    root = build_root_guard.resolve_build_root(ROOT)
    rts, rts_test = root / "jvm" / "rts", root / "jvm" / "rts-test"
    if not rts.is_dir() or not rts_test.is_dir():
        raise AssertionError(f"missing JVM classes under {root}/jvm; run make jvm first")
    home = os.environ.get("JAVA_HOME")
    java = str(Path(home) / "bin" / "java") if home else "java"
    return procgroup.run([java, "-cp", f"{rts}{os.pathsep}{rts_test}", "ghcjvm.rts.XCycleProbe", scenario],
                         capture_output=True, text=True, timeout=PROBE_TIMEOUT)


class CrossUnitScc(unittest.TestCase):
    def test_cross_unit_cycle_refuses_with_member_list(self) -> None:
        r = probe("cross-unit")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout, "refused: cross-unit module cycle through [A, B]\n")


class SelfImport(unittest.TestCase):
    def test_self_import_links(self) -> None:
        r = probe("self")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout, "linked\n")


class InconsistentCycle(unittest.TestCase):
    CYC = ("cyc", "A.entry", ["A.hs-boot", "A.hs", "B.hs"])

    def test_arity_mismatch_across_cycle_edge_refuses_with_both_sides(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of(*self.CYC, level, self)
                imp = import_of(manifest_of(jar, "A"), "B", "f")
                self.assertEqual((imp["arity"], imp["arg_reps"]), (1, ["int"]))

                def mismatch(m: dict) -> None:
                    imp = import_of(m, "B", "f")
                    imp["arity"] = 2
                    imp["arg_reps"] = ["int", "int"]

                bad = tampered(jar, f"arity{level}", "A", mismatch)
                r = link_only(bad, "A.entry")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("ghc-jvm: link refused: A imports B.f with arity 2", r.stderr)
                self.assertIn("but it has arity 1", r.stderr)
                self.assertEqual(link_only(jar, "A.entry").returncode, 0)


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
