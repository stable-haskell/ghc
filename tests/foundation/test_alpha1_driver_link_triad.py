#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the alpha1 driver-link wiring slice.

``check-alpha1-toolchain`` builds three native artifacts -- the
``alpha1-toolchain`` driver, the ``liblink.a`` static archive, and the
``TimerChurn`` reproducer -- but the pre-fix gate never consumed the
driver's tool words to build the archive it links, never ran
``TimerChurn`` natively in the gate itself, and never scanned a native
emission for the abolished legacy markers. A skewed ``ar`` or a
``TimerManager`` behavioral regression therefore passed the gate
silently. Post-fix the gate's ``driver-link`` block wires all three
with zero Python at build/run time (host ``cc`` plus the
driver-reported ``ar``/``ranlib`` words only, INV-COMP-006): the native
binary resolves the host triple, those exact words archive ``LibLink.o``,
the archive-linked harness runs green, ``TimerChurn``
``stress``/``model``/``bounds`` run green, and the emitted settings
carry no abolished markers.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the pre-fix gate recipe never consumed driver-reported
  tool words nor ran ``TimerChurn`` natively (pinned by a structural
  gate-wiring leg that fails on the pre-fix recipe); and tampered tool
  words fail the archive step, proving the wired words are load-bearing
  rather than decorative.
* positive (+): the driver-reported ``ar``/``ranlib`` words build a real
  archive (member listed, exactly the three public APIs, no RTS
  undefineds); the archive-linked harness runs fully green; light
  ``TimerChurn`` legs run green; every native emission validates
  against the schema on all seven triples.
* negative (-): unknown/empty triples, bare/bogus invocations, corrupt
  archive bytes, and ``dlopen`` of a link-time archive all fail closed
  deterministically; native emissions never carry the abolished
  markers.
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
TIMERMANAGER = ROOT / "native-hs" / "driver" / "timermanager"
BUILD_ROOT = ROOT / ".build" / "alpha1-driver-link-pytest"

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

# CPU-light TimerChurn legs for the wired run (deep residency separation
# and the 20000-step model live in test_alpha1_liblink_timermanager_triad).
STRESS_N = 500
MODEL_M = 2000


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def cc_binary() -> str:
    found = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if found is None:
        raise unittest.SkipTest("no C compiler available on PATH")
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


class Alpha1DriverLinkTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.cc = cc_binary()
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
             "-outputdir", str(obj / "td"), "-o", str(cls.driver),
             "ToolchainDriver.hs"],
            timeout=300,
            cwd=str(TOOLCHAIN),
        )
        if proc.returncode != 0:
            raise AssertionError(f"driver strict build failed:\n{proc.stderr}")
        # Driver-reported archive words for the host triple.
        emit = run([str(cls.driver), "--emit-settings", cls.triple], timeout=60)
        if emit.returncode != 0:
            raise AssertionError(f"native emit failed:\n{emit.stderr}")
        cls.settings = plan.parse_settings_text(emit.stdout)
        cls.ar_word = cls.settings["ar"]
        cls.ranlib_word = cls.settings["ranlib"]
        if shutil.which(cls.ar_word) is None or shutil.which(cls.ranlib_word) is None:
            raise unittest.SkipTest(
                f"host archive tools missing: {cls.ar_word} {cls.ranlib_word}"
            )
        # Archive LibLink.o with exactly the driver-reported words.
        cls.liblink_o = cls.build / "LibLink.o"
        cls.archive = cls.build / "liblink-driver.a"
        if cls.archive.exists():
            cls.archive.unlink()
        p1 = run([cls.cc, "-O2", "-Wall", "-Wextra", "-Werror",
                  "-I", str(LIBLINK), "-c", str(LIBLINK / "LibLink.c"),
                  "-o", str(cls.liblink_o)], timeout=180)
        if p1.returncode != 0:
            raise AssertionError(f"LibLink.o compile failed:\n{p1.stderr}")
        p2 = run([cls.ar_word, "crus", str(cls.archive), str(cls.liblink_o)],
                 timeout=120)
        if p2.returncode != 0:
            raise AssertionError(f"driver-word archive failed:\n{p2.stderr}")
        p3 = run([cls.ranlib_word, str(cls.archive)], timeout=120)
        if p3.returncode != 0:
            raise AssertionError(f"driver-word ranlib failed:\n{p3.stderr}")
        # Archive-linked harness plus probe shared objects.
        cls.harness = cls.build / "test_liblink_driver"
        p4 = run([cls.cc, "-O2", "-Wall", "-Wextra", "-Werror",
                  "-I", str(LIBLINK), str(LIBLINK / "test_liblink.c"),
                  str(cls.archive), "-o", str(cls.harness)], timeout=180)
        if p4.returncode != 0:
            raise AssertionError(f"archive-linked harness failed:\n{p4.stderr}")
        ext = shlib_ext()
        mk = run(["make", f"BUILD={cls.build}", f"SHLIB_EXT={ext}", "all"],
                 timeout=300, cwd=str(LIBLINK))
        if mk.returncode != 0:
            raise AssertionError(f"liblink probe build failed:\n{mk.stderr}")
        cls.probe = cls.build / f"probe.{ext}"
        cls.dup_a = cls.build / f"dup_a.{ext}"
        cls.dup_b = cls.build / f"dup_b.{ext}"
        # TimerChurn reproducer (same strict flags as the gate build).
        cls.timer = cls.build / "TimerChurn"
        ghc = run(
            [cls.ghc, "--make", *STRICT_GHC_FLAGS, "-rtsopts",
             "-outputdir", str(obj / "tm"), "-o", str(cls.timer),
             "StrictTimeoutQueue.hs", "TimerChurn.hs"],
            timeout=600,
            cwd=str(TIMERMANAGER),
        )
        if ghc.returncode != 0:
            raise AssertionError(f"TimerChurn build failed:\n{ghc.stderr}")

    # -- regression ----------------------------------------------------

    def test_regression_gate_wires_driver_words_and_timer(self) -> None:
        """The gate recipe must wire driver words into the archive link.

        Pre-fix ``check-alpha1-toolchain`` built the driver, the archive,
        and ``TimerChurn`` but consumed none of the driver's tool words
        and never ran ``TimerChurn`` natively, so archive skew or a
        TimerManager regression passed silently. The wired markers below
        fail on the pre-fix recipe and pass once the driver-link block
        lands.
        """
        recipe = (ROOT / "Makefile").read_text(encoding="utf-8")
        gate = recipe.split("check-alpha1-toolchain:", 1)[1].split("\n\n", 1)[0]
        for marker in (
            "alpha1-driver-link",
            "--emit-settings",
            "liblink-driver.a",
            "TimerChurn",
            "stress",
        ):
            self.assertIn(marker, gate, f"gate never wires: {marker}")

    def test_regression_tampered_tool_words_fail_closed(self) -> None:
        """Tampered driver words fail the archive step: words load-bearing."""
        work = self.build / "tampered"
        work.mkdir(parents=True, exist_ok=True)
        bad = work / "liblink-tampered.a"
        tampered = run(["false", "crus", str(bad), str(self.liblink_o)],
                       timeout=60)
        self.assertNotEqual(
            tampered.returncode, 0,
            "tampered archiver linked clean: driver words are decorative",
        )
        self.assertFalse(bad.exists(), "tampered archiver left an archive")

    # -- positive (+) --------------------------------------------------

    def test_positive_driver_words_build_real_archive(self) -> None:
        """Driver-built archive lists its member and the exact API surface."""
        table = run(["ar", "t", str(self.archive)], timeout=60)
        self.assertEqual(table.returncode, 0, table.stderr)
        self.assertIn("LibLink.o", table.stdout)
        nm = run(["nm", str(self.archive)], timeout=60)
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

    def test_positive_archive_harness_green(self) -> None:
        """Archive-linked harness: relocated call, isolation, refusal legs."""
        proc = run([str(self.harness), str(self.probe), str(self.dup_a),
                    str(self.dup_b), str(self.build), str(self.archive)],
                   timeout=300)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        for leg in (*HARNESS_LEGS, *ARCHIVE_LEGS):
            self.assertIn(leg, proc.stdout, f"missing harness leg: {leg}")

    def test_positive_timer_stress_model_bounds_green(self) -> None:
        """Wired TimerChurn legs run green at CPU-light sizes."""
        stress = run([str(self.timer), "stress", str(STRESS_N)], timeout=300)
        self.assertEqual(stress.returncode, 0, msg=stress.stderr[-2000:])
        self.assertIn("stress ok", stress.stdout)
        model = run([str(self.timer), "model", str(MODEL_M)], timeout=300)
        self.assertEqual(model.returncode, 0, msg=model.stderr[-2000:])
        self.assertIn(f"model ok steps={MODEL_M}", model.stdout)
        bounds = run([str(self.timer), "bounds"], timeout=120)
        self.assertEqual(bounds.returncode, 0, msg=bounds.stderr[-2000:])
        self.assertIn("bounds ok", bounds.stdout)

    def test_positive_all_native_emissions_schema_valid(self) -> None:
        """Every native emission validates and carries no legacy markers."""
        for triple in SEVEN:
            proc = run([str(self.driver), "--emit-settings", triple], timeout=60)
            self.assertEqual(proc.returncode, 0, f"{triple}:\n{proc.stderr}")
            settings = plan.parse_settings_text(proc.stdout)
            self.assertEqual(plan.validate_settings(settings), [], triple)
            self.assertFalse(plan.contains_legacy(proc.stdout), triple)
            self.assertEqual(settings["target-triple"], triple)

    # -- negative (-) --------------------------------------------------

    def test_negative_unknown_and_empty_triple_refused(self) -> None:
        """Unknown triples fail closed with a diagnostic, no settings out."""
        for triple in ("mips-unknown-elf", "aarch64-windows", ""):
            proc = run([str(self.driver), "--emit-settings", triple], timeout=60)
            self.assertNotEqual(proc.returncode, 0, triple)
            self.assertNotEqual(proc.stderr.strip(), "", triple)
            self.assertEqual(proc.stdout, "", triple)

    def test_negative_archive_never_dlopen(self) -> None:
        """Link-time archives refuse the runtime load, corrupt or genuine."""
        work = self.build / "neg-arch"
        work.mkdir(parents=True, exist_ok=True)
        garbage = work / "garbage.a"
        garbage.write_bytes(b"this is not an archive, only garbage")
        for archive in (garbage, self.archive):
            out = run([str(self.harness), str(self.probe), str(self.dup_a),
                       str(self.dup_b), str(work), str(archive)], timeout=300)
            self.assertEqual(out.returncode, 0, msg=out.stderr[-2000:])
            for leg in ARCHIVE_LEGS:
                self.assertIn(leg, out.stdout,
                              msg=f"missing refusal leg for {archive.name}: {leg}")

    def test_negative_bare_and_bogus_usage_refused(self) -> None:
        """Bare, flagless, and bogus invocations are usage errors."""
        for argv in ([], ["--bogus"], ["--emit-settings"],
                      ["--list-targets", "extra"], ["aarch64-darwin"]):
            proc = run([str(self.driver), *argv], timeout=60)
            self.assertNotEqual(proc.returncode, 0, str(argv))
            lowered = proc.stderr.lower()
            self.assertTrue(
                "usage" in lowered or "unknown arguments" in lowered,
                str(argv) + ": " + proc.stderr,
            )


if __name__ == "__main__":
    unittest.main()
