#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native alpha1 toolchain driver.

``native-hs/driver/toolchain/ToolchainDriver.hs`` is the zero-Python
self-hosted counterpart of ``scripts/alpha1_toolchain_plan.py``: it
resolves the same fixed per-target tool rows from ``PlatformToolchain``
and renders the same ``("key", "value")`` settings text, so downstream
native consumers (e.g. static ``liblink.a`` linking with the
driver-reported ``ar``/``ranlib`` words) never depend on a Python
interpreter at build or run time (INV-COMP-006).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the pre-fix flow emitted settings only through the Python
  oracle, so skew between a native consumer and the declarative plan
  would pass silently. Post-fix the native binary's ``--emit-settings``
  output is byte-identical to the oracle for every supported triple,
  and ``--list-targets`` agrees exactly.
* positive (+): the driver builds warning-free under the pinned strict
  GHC flags; all seven triples emit schema-valid, legacy-free settings
  through the native binary; and the driver-reported ``ar``/``ranlib``
  words for the host triple build a real ``liblink`` archive end to end.
* negative (-): unknown triples, empty triples, bare/bogus invocations,
  and legacy-marker scans all fail closed deterministically.
"""

from __future__ import annotations

import platform
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import alpha1_toolchain_plan as plan

TOOLCHAIN = ROOT / "native-hs" / "driver" / "toolchain"
LIBLINK = ROOT / "native-hs" / "driver" / "liblink"
BUILD_ROOT = ROOT / ".build" / "alpha1-toolchain-driver-pytest"

SEVEN = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
    "armv6-linux-gnueabihf",
    "s390x-linux-gnu",
    "ppc64-linux-gnu",
)

STRICT_GHC_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]


def ghc_binary() -> str:
    import os

    pinned = os.environ.get("PINNED_GHC", "")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def host_triple() -> str:
    machine = platform.machine().lower()
    system = platform.system()
    if system == "Darwin":
        if machine in ("arm64", "aarch64"):
            return "aarch64-darwin"
        if machine in ("x86_64", "amd64"):
            return "x86_64-darwin"
    if system == "Linux":
        if machine in ("arm64", "aarch64"):
            return "aarch64-linux"
        if machine in ("x86_64", "amd64"):
            return "x86_64-linux"
    raise unittest.SkipTest(f"no declarative triple for {system}/{machine}")


def run(cmd: list[str], timeout: int, **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, timeout=timeout, **kwargs)


def build_driver() -> Path:
    ghc = ghc_binary()
    BUILD_ROOT.mkdir(parents=True, exist_ok=True)
    obj = BUILD_ROOT / "obj"
    obj.mkdir(parents=True, exist_ok=True)
    binary = BUILD_ROOT / "alpha1-toolchain"
    proc = run(
        [ghc, "--make", *STRICT_GHC_FLAGS,
         "-outputdir", str(obj), "-o", str(binary),
         "ToolchainDriver.hs"],
        timeout=300,
        cwd=str(TOOLCHAIN),
    )
    if proc.returncode != 0:
        raise AssertionError(f"driver strict build failed:\n{proc.stderr}")
    return binary


class Alpha1ToolchainDriverTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = build_driver()

    def test_regression_emit_matches_python_oracle(self) -> None:
        """Native --emit-settings is byte-identical to the oracle (all 7)."""
        for triple in SEVEN:
            expected = plan.emit_settings_text(plan.resolve(triple))
            proc = run([str(self.binary), "--emit-settings", triple], timeout=60)
            self.assertEqual(proc.returncode, 0, f"{triple}:\n{proc.stderr}")
            self.assertEqual(proc.stdout, expected, f"native skew for {triple}")

    def test_regression_list_targets_matches_oracle(self) -> None:
        """Native --list-targets agrees exactly with the sorted oracle set."""
        proc = run([str(self.binary), "--list-targets"], timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), sorted(plan.TARGETS))
        self.assertEqual(tuple(sorted(SEVEN)), tuple(sorted(plan.TARGETS)))

    def test_positive_strict_build_clean(self) -> None:
        """Driver typechecks under pinned -Wall -Werror (built in setUp)."""
        self.assertTrue(self.binary.is_file(), "driver binary was not built")

    def test_positive_native_emit_schema_valid(self) -> None:
        """Every native emission parses, validates, and carries no legacy."""
        for triple in SEVEN:
            proc = run([str(self.binary), "--emit-settings", triple], timeout=60)
            self.assertEqual(proc.returncode, 0, f"{triple}:\n{proc.stderr}")
            settings = plan.parse_settings_text(proc.stdout)
            self.assertEqual(plan.validate_settings(settings), [], triple)
            self.assertFalse(plan.contains_legacy(proc.stdout), triple)
            self.assertEqual(settings["target-triple"], triple)

    def test_positive_driver_ar_ranlib_builds_liblink(self) -> None:
        """Driver-reported ar/ranlib words archive LibLink.o for real."""
        triple = host_triple()
        proc = run([str(self.binary), "--emit-settings", triple], timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        settings = plan.parse_settings_text(proc.stdout)
        ar = settings["ar"]
        ranlib = settings["ranlib"]
        if shutil.which(ar) is None or shutil.which(ranlib) is None:
            raise unittest.SkipTest(f"host archive tools missing: {ar} {ranlib}")
        cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
        if cc is None:
            raise unittest.SkipTest("no C compiler available on PATH")
        work = BUILD_ROOT / "ar-probe"
        work.mkdir(parents=True, exist_ok=True)
        obj = work / "LibLink.o"
        archive = work / "liblink-probe.a"
        if archive.exists():
            archive.unlink()
        p1 = run([cc, "-O2", "-Wall", "-Wextra", "-Werror", "-I", str(LIBLINK),
                  "-c", str(LIBLINK / "LibLink.c"), "-o", str(obj)], timeout=180)
        self.assertEqual(p1.returncode, 0, p1.stderr)
        p2 = run([ar, "crus", str(archive), str(obj)], timeout=120)
        self.assertEqual(p2.returncode, 0, p2.stderr)
        p3 = run([ranlib, str(archive)], timeout=120)
        self.assertEqual(p3.returncode, 0, p3.stderr)
        p4 = run([ar, "t", str(archive)], timeout=60)
        self.assertEqual(p4.returncode, 0, p4.stderr)
        self.assertIn("LibLink.o", p4.stdout)

    def test_negative_unknown_triple_refused(self) -> None:
        """Unknown triples fail closed with a diagnostic, no settings out."""
        for triple in ("mips-unknown-elf", "aarch64-windows", "riscv64-linux",
                       "x86_64", ""):
            proc = run([str(self.binary), "--emit-settings", triple], timeout=60)
            self.assertNotEqual(proc.returncode, 0, triple)
            self.assertNotEqual(proc.stderr.strip(), "", triple)
            self.assertEqual(proc.stdout, "", triple)

    def test_negative_bare_and_bogus_usage_refused(self) -> None:
        """Bare, flagless, and bogus invocations are usage errors."""
        for argv in ([], ["--bogus"], ["--emit-settings"],
                     ["--list-targets", "extra"], ["aarch64-darwin"]):
            proc = run([str(self.binary), *argv], timeout=60)
            self.assertNotEqual(proc.returncode, 0, str(argv))
            lowered = proc.stderr.lower()
            self.assertTrue(
                "usage" in lowered or "unknown arguments" in lowered,
                str(argv) + ": " + proc.stderr,
            )

    def test_negative_no_legacy_markers_in_source(self) -> None:
        """The native driver never names the abolished legacy mechanisms."""
        text = (TOOLCHAIN / "ToolchainDriver.hs").read_text(encoding="utf-8")
        for marker in ("system-cxx-std-lib", "ghc-toolchain"):
            self.assertNotIn(marker, text, marker)


if __name__ == "__main__":
    unittest.main()
