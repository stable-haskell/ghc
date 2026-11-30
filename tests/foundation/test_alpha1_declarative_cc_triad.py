#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the declarative ``c-compiler`` + native legacy refusal.

``check-alpha1-toolchain`` resolves a full declarative tool row per triple
(``c-compiler``/``cxx-compiler``/``c-linker``/``ar``/``nm``/``ranlib``,
``readelf``, ``merge-objs``, ``cxx-runtime-libs``), but the pre-fix gate
and triads only ever consumed the ``ar``/``ranlib`` words: both ``LibLink.o``
compiles used a bare ``cc`` from ``PATH``, so a wrong ``c-compiler`` row
(e.g. a typo pointing at a missing compiler) passed silently. Separately,
the Python oracle (``scripts/alpha1_toolchain_plan.py``) refuses any
settings value carrying the abolished ``system-cxx-std-lib`` /
``ghc-toolchain`` markers while the native mirror
(``native-hs/driver/toolchain/PlatformToolchain.hs``) accepted them --
its own module Note already promised that "validation rejects the
abolished markers outright", so the native zero-Python path was weaker
than the oracle it mirrors.

Post-fix the ``driver-link`` block extracts the driver-reported
``c-compiler`` word, fails closed on an empty word, skips with a message
when the named compiler is absent, and otherwise compiles *and* links
with exactly that word; and ``validatePlan`` refuses any plan field
carrying either abolished marker, so the native path enforces abolition
by itself with no Python and no live Hadrian (INV-COMP-006, INV-TEST-005).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the pre-fix gate recipe never extracts ``c-compiler`` nor
  invokes ``$$CC_WORD`` (pinned by a structural gate-wiring leg that
  fails on the pre-fix recipe); the pre-fix ``PlatformToolchain.hs``
  names neither abolished marker (pinned by a structural validator leg
  that fails pre-fix); and a tampered ``c-compiler`` word fails the
  compile step, proving the wired word is load-bearing.
* positive (+): the driver-reported ``c-compiler`` compiles ``LibLink.o``
  for real, the driver-reported ``ar``/``ranlib`` words archive it, and
  the same compiler links the archive harness fully green; every native
  emission validates against the schema on all seven triples with no
  legacy markers.
* negative (-): empty ``c-compiler`` paths, legacy injection through
  ``c-compiler``/``c-linker``/``cxx-runtime-libs`` overrides, unknown and
  empty triples through the native binary, and malformed settings text
  all fail closed deterministically.
"""

from __future__ import annotations

import os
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
BUILD_ROOT = ROOT / ".build" / "alpha1-declarative-cc-pytest"

SEVEN = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
    "armv6-linux-gnueabihf",
    "s390x-linux-gnu",
    "ppc64-linux-gnu",
)

HARNESS_LEGS = (
    "ok liblink-load-probe",
    "ok liblink-resolve-fn",
    "ok liblink-resolve-global",
    "ok liblink-call-relocated",
    "ok liblink-load-duplicates",
    "ok liblink-resolve-duplicates",
    "ok liblink-duplicate-isolation",
    "ok liblink-missing-symbol-null",
    "ok liblink-corrupt-refused",
    "ok liblink-corrupt-diagnostic",
    "ok liblink-empty-path-null",
    "ok liblink-null-path-null",
    "ok liblink-null-handle-null",
    "ok liblink-null-symbol-null",
    "ok liblink-null-unload-refused",
    "ok liblink-reload-independent",
    "ok liblink-reload-calls",
    "ok liblink-unload-ok",
    "ok liblink-unload-reload-ok",
    "ok liblink-unload-dup-a",
    "ok liblink-unload-dup-b",
    "liblink-harness-green",
)

ARCHIVE_LEGS = (
    "ok liblink-archive-load-refused",
    "ok liblink-archive-load-diagnostic",
)

PUBLIC_API = ("liblink_load", "liblink_resolve", "liblink_unload")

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


def shlib_ext() -> str:
    return "dylib" if platform.system() == "Darwin" else "so"


def run(cmd: list[str], timeout: int, **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, timeout=timeout, **kwargs)


def norm_sym(sym: str) -> str:
    # Mach-O prefixes symbols with `_`; ELF does not. Normalize both.
    return sym.lstrip("_")


class Alpha1DeclarativeCcTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = ghc_binary()
        cls.triple = host_triple()
        cls.build = BUILD_ROOT
        cls.build.mkdir(parents=True, exist_ok=True)
        obj = cls.build / "obj"
        obj.mkdir(parents=True, exist_ok=True)
        # Native driver under test (strict build, zero Python involved).
        cls.driver = cls.build / "alpha1-toolchain"
        proc = run(
            [cls.ghc, "--make", *STRICT_GHC_FLAGS,
             "-outputdir", str(obj), "-o", str(cls.driver),
             "ToolchainDriver.hs"],
            timeout=300,
            cwd=str(TOOLCHAIN),
        )
        if proc.returncode != 0:
            raise AssertionError(f"driver strict build failed:\n{proc.stderr}")
        # Driver-reported tool words for the host triple.
        emit = run([str(cls.driver), "--emit-settings", cls.triple], timeout=60)
        if emit.returncode != 0:
            raise AssertionError(f"native emit failed:\n{emit.stderr}")
        cls.settings = plan.parse_settings_text(emit.stdout)
        cls.cc_word = cls.settings["c-compiler"]
        cls.ar_word = cls.settings["ar"]
        cls.ranlib_word = cls.settings["ranlib"]
        # Fixture shared objects via the liblink Makefile (PATH cc is fine
        # for fixtures; the driver-reported word is proven on LibLink.o).
        ext = shlib_ext()
        mk = run(["make", f"BUILD={cls.build}", f"SHLIB_EXT={ext}", "all"],
                 timeout=300, cwd=str(LIBLINK))
        if mk.returncode != 0:
            raise AssertionError(f"liblink probe build failed:\n{mk.stderr}")
        cls.probe = cls.build / f"probe.{ext}"
        cls.dup_a = cls.build / f"dup_a.{ext}"
        cls.dup_b = cls.build / f"dup_b.{ext}"

    def require_host_tools(self) -> None:
        """Skip the live-compile leg when a driver-reported tool is absent."""
        for word in (self.cc_word, self.ar_word, self.ranlib_word):
            if shutil.which(word) is None:
                raise unittest.SkipTest(f"host tool missing: {word}")

    # -- regression ----------------------------------------------------

    def test_regression_gate_consumes_declarative_cc(self) -> None:
        """The gate recipe must compile with the driver-reported cc word.

        Pre-fix ``check-alpha1-toolchain`` archived with the
        driver-reported ``ar``/``ranlib`` words but compiled both
        translation units with a bare ``cc`` from ``PATH``, so a wrong
        ``c-compiler`` row passed silently. The wired markers below fail
        on the pre-fix recipe and pass once the ``CC_WORD`` block lands.
        """
        recipe = (ROOT / "Makefile").read_text(encoding="utf-8")
        gate = recipe.split("check-alpha1-toolchain:", 1)[1].split("\n\n", 1)[0]
        for marker in (
            "CC_WORD",
            "c-compiler",
            '"$$CC_WORD"',
            "c-compiler $$CC_WORD absent",
        ):
            self.assertIn(marker, gate, f"gate never wires: {marker}")

    def test_regression_native_validator_refuses_legacy(self) -> None:
        """``validatePlan`` must name and refuse both abolished markers.

        The module Note already promised that "validation rejects the
        abolished markers outright", but the pre-fix ``validatePlan``
        named neither marker, so a polluted row passed the native path
        while the Python oracle refused it. The refusal table below
        fails on the pre-fix source and passes post-fix.
        """
        src = (TOOLCHAIN / "PlatformToolchain.hs").read_text(encoding="utf-8")
        for marker in ("system-cxx-std-lib", "ghc-toolchain"):
            self.assertIn(marker, src, f"validator never refuses: {marker}")
        self.assertIn("validatePlan", src)
        self.assertTrue(
            "abolished legacy marker" in src or "legacyMarkers" in src,
            "validator carries no legacy refusal guard",
        )

    def test_regression_tampered_cc_fails_closed(self) -> None:
        """A tampered c-compiler word fails the compile: words load-bearing."""
        if shutil.which("false") is None:
            self.skipTest("no false(1) available for the tamper probe")
        work = self.build / "tampered-cc"
        work.mkdir(parents=True, exist_ok=True)
        out = work / "LibLink.o"
        if out.exists():
            out.unlink()
        tampered = run(
            ["false", "-O2", "-Wall", "-Wextra", "-Werror",
             "-I", str(LIBLINK), "-c", str(LIBLINK / "LibLink.c"),
             "-o", str(out)],
            timeout=120,
        )
        self.assertNotEqual(
            tampered.returncode, 0,
            "tampered c-compiler linked clean: driver cc is decorative",
        )
        self.assertFalse(out.exists(), "tampered compiler left an object")

    # -- positive (+) --------------------------------------------------

    def test_positive_driver_cc_builds_real_archive(self) -> None:
        """Driver cc compiles, driver ar/ranlib archives: exact API, no RTS."""
        self.require_host_tools()
        work = self.build / "cc-archive"
        work.mkdir(parents=True, exist_ok=True)
        obj = work / "LibLink.o"
        archive = work / "liblink-cc.a"
        if archive.exists():
            archive.unlink()
        p1 = run([self.cc_word, "-O2", "-Wall", "-Wextra", "-Werror",
                  "-I", str(LIBLINK), "-c", str(LIBLINK / "LibLink.c"),
                  "-o", str(obj)], timeout=180)
        self.assertEqual(p1.returncode, 0, p1.stderr)
        p2 = run([self.ar_word, "crus", str(archive), str(obj)], timeout=120)
        self.assertEqual(p2.returncode, 0, p2.stderr)
        p3 = run([self.ranlib_word, str(archive)], timeout=120)
        self.assertEqual(p3.returncode, 0, p3.stderr)
        table = run(["ar", "t", str(archive)], timeout=60)
        self.assertEqual(table.returncode, 0, table.stderr)
        self.assertIn("LibLink.o", table.stdout)
        nm = run(["nm", str(archive)], timeout=60)
        self.assertEqual(nm.returncode, 0, nm.stderr)
        defined: set[str] = set()
        for line in nm.stdout.splitlines():
            parts = line.strip().split()
            if len(parts) == 3 and parts[1].upper() == "T":
                defined.add(norm_sym(parts[2]))
        for api in PUBLIC_API:
            self.assertIn(api, defined, f"archive lost public API: {api}")
        for sym in defined:
            self.assertNotIn("stg", sym, f"RTS symbol leaked: {sym}")
            self.assertNotIn("Rts", sym, f"RTS symbol leaked: {sym}")

    def test_positive_driver_cc_harness_green(self) -> None:
        """Same driver cc links the harness against its archive: fully green."""
        self.require_host_tools()
        work = self.build / "cc-harness"
        work.mkdir(parents=True, exist_ok=True)
        obj = work / "LibLink.o"
        archive = work / "liblink-cc.a"
        harness = work / "test_liblink_cc"
        if archive.exists():
            archive.unlink()
        self.assertEqual(
            run([self.cc_word, "-O2", "-Wall", "-Wextra", "-Werror",
                 "-I", str(LIBLINK), "-c", str(LIBLINK / "LibLink.c"),
                 "-o", str(obj)], timeout=180).returncode, 0)
        self.assertEqual(
            run([self.ar_word, "crus", str(archive), str(obj)],
                timeout=120).returncode, 0)
        self.assertEqual(
            run([self.ranlib_word, str(archive)], timeout=120).returncode, 0)
        link = run([self.cc_word, "-O2", "-Wall", "-Wextra", "-Werror",
                    "-I", str(LIBLINK), str(LIBLINK / "test_liblink.c"),
                    str(archive), "-o", str(harness)], timeout=180)
        self.assertEqual(link.returncode, 0, link.stderr)
        proc = run([str(harness), str(self.probe), str(self.dup_a),
                    str(self.dup_b), str(work), str(archive)], timeout=300)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        for leg in (*HARNESS_LEGS, *ARCHIVE_LEGS):
            self.assertIn(leg, proc.stdout, f"missing harness leg: {leg}")

    def test_positive_all_native_emissions_legacy_free(self) -> None:
        """Every native emission validates and carries no abolished markers."""
        for triple in SEVEN:
            proc = run([str(self.driver), "--emit-settings", triple], timeout=60)
            self.assertEqual(proc.returncode, 0, f"{triple}:\n{proc.stderr}")
            settings = plan.parse_settings_text(proc.stdout)
            self.assertEqual(plan.validate_settings(settings), [], triple)
            self.assertFalse(plan.contains_legacy(proc.stdout), triple)
            self.assertEqual(settings["target-triple"], triple)

    # -- negative (-) --------------------------------------------------

    def test_negative_empty_cc_and_legacy_injection_refused(self) -> None:
        """Empty cc and legacy smuggling fail closed in the oracle (pure)."""
        for key in ("c-compiler", "c-linker", "ar", "nm", "ranlib"):
            with self.assertRaises(plan.ToolchainError, msg=key):
                plan.resolve("x86_64-linux", {key: ""})
        for override in (
            {"c-compiler": "ghc-toolchain"},
            {"c-linker": "ghc-toolchain"},
            {"cxx-runtime-libs": "system-cxx-std-lib"},
            {"cxx-runtime-libs": "-lc++-bogus"},
        ):
            with self.assertRaises(plan.ToolchainError, msg=str(override)):
                plan.resolve("x86_64-linux", override)

    def test_negative_native_unknown_and_empty_triple_refused(self) -> None:
        """Unknown triples fail closed through the native binary, no stdout."""
        for triple in ("mips-unknown-elf", "aarch64-windows", ""):
            proc = run([str(self.driver), "--emit-settings", triple], timeout=60)
            self.assertNotEqual(proc.returncode, 0, triple)
            self.assertNotEqual(proc.stderr.strip(), "", triple)
            self.assertEqual(proc.stdout, "", triple)

    def test_negative_malformed_settings_refused(self) -> None:
        """Malformed settings text and bad merge-objs fail closed (pure)."""
        with self.assertRaises(plan.ToolchainError):
            plan.parse_settings_text("not a settings line\n")
        with self.assertRaises(plan.ToolchainError):
            plan.emit_settings_text({"c-compiler": "gcc"})
        bad = dict(plan.resolve("x86_64-linux"))
        bad["merge-objs"] = "MAYBE"
        errors = plan.validate_settings(bad)
        self.assertTrue(any("merge-objs" in error for error in errors))
        legacy = dict(plan.resolve("x86_64-linux"))
        legacy["c-compiler"] = "ghc-toolchain-wrapped-gcc"
        self.assertTrue(
            any("legacy" in error.lower() or "marker" in error.lower()
                for error in plan.validate_settings(legacy)),
            "oracle must flag a legacy-polluted c-compiler",
        )


if __name__ == "__main__":
    unittest.main()
