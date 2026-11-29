#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 75 Slot 6B: alpha1 liblink + TimerManager.

Standalone ``liblink`` RTS linker extraction (stable-haskell/ghc PR #202
equivalent, extracted from pinned ``$GHC_JVM_SRC/rts/linker``
``LoadNativeObjPosix.c`` / ``SymbolExtras.c``) plus the ``TimerManager``
strict queue fix (PR #201 equivalent, against pinned
``ghc-internal`` ``TimerManager`` / ``PSQ`` semantics), verified in live
compiled C and Haskell with zero mocks.

* Regression: the pre-fix lazy ``TimerManager`` queue accumulates
  unbounded thunks under repeated timeout updates while the strict queue
  stays O(live timers); and a TU coupled to the RTS (an ``stgMallocBytes``
  caller, the way in-tree linker code allocates) fails the standalone
  host link while the extracted ``liblink`` links cleanly.
* Positive (+): a real compiled ELF/Mach-O object loads, resolves, and
  calls through ``liblink`` (relocation applied, duplicate symbols
  isolated per handle); multi-thousand timeout register/cancel/fire
  stress and a 20000-step differential model run green.
* Negative (-): corrupt object bytes, missing/duplicate symbols, empty
  paths/handles, negative and overflowing timeout bounds, and unknown
  timeout keys all fail closed cleanly.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIBLINK = ROOT / "native-hs" / "driver" / "liblink"
TM = ROOT / "native-hs" / "driver" / "timermanager"
BUILD_ROOT = ROOT / ".build" / "alpha1-liblink-timermanager-pytest"

PINNED_SRC_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"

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

CHURN_N = 2000
CHURN_U = 100
# Calibrated on aarch64-darwin GHC 9.14: lazy ~4.46MB vs strict ~0.21MB
# maximum residency for the identical 200k-update script. Thresholds keep
# ~2x/5x margin for other hosts while still separating the two shapes.
LAZY_MIN_RESIDENCY = 2_000_000
STRICT_MAX_RESIDENCY = 1_000_000
MIN_LEAK_RATIO = 8.0

RESIDENCY_RE = re.compile(r"([\d,]+)\s+bytes maximum residency")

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
    "-rtsopts",
]


def cc_binary() -> str:
    found = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if found is None:
        raise unittest.SkipTest("no C compiler available on PATH")
    return found


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def shlib_ext() -> str:
    import platform

    return "dylib" if platform.system() == "Darwin" else "so"


def run(cmd: list[str], timeout: int, **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, text=True, capture_output=True, timeout=timeout, **kwargs)


def max_residency(stderr: str) -> int:
    m = RESIDENCY_RE.search(stderr)
    if m is None:
        raise AssertionError(f"no maximum residency line in RTS stats:\n{stderr[-2000:]}")
    return int(m.group(1).replace(",", ""))


class Alpha1LiblinkTimermanagerTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.cc = cc_binary()
        cls.ghc = ghc_binary()
        cls.build = BUILD_ROOT
        cls.build.mkdir(parents=True, exist_ok=True)
        # Pinned-source provenance must resolve: the extraction documents
        # the exact stable-haskell/ghc tree it mirrors.
        src = os.environ.get("GHC_JVM_SRC", "")
        if src:
            tm = Path(src) / "libraries" / "ghc-internal" / "src" / "GHC" / "Internal" / "Event" / "TimerManager.hs"
            linker = Path(src) / "rts" / "linker" / "LoadNativeObjPosix.c"
            if not (tm.is_file() and linker.is_file()):
                raise unittest.SkipTest(f"GHC_JVM_SRC does not look like the pinned ghc tree: {src}")
        # Build the liblink harness via its own Makefile into the test dir.
        ext = shlib_ext()
        mk = run(
            ["make", f"BUILD={cls.build}", f"SHLIB_EXT={ext}", "check"],
            timeout=300,
            cwd=str(LIBLINK),
        )
        if mk.returncode != 0:
            raise AssertionError(f"liblink make check failed:\n{mk.stdout}\n{mk.stderr}")
        cls.harness_out = mk.stdout
        cls.probe = cls.build / f"probe.{ext}"
        cls.dup_a = cls.build / f"dup_a.{ext}"
        cls.dup_b = cls.build / f"dup_b.{ext}"
        cls.harness = cls.build / "test_liblink"
        # Compile the TimerManager reproducer with the pinned GHC.
        objdir = cls.build / "hsobj"
        objdir.mkdir(parents=True, exist_ok=True)
        cls.timer = cls.build / "TimerChurn"
        ghc = run(
            [cls.ghc, "--make", *STRICT_GHC_FLAGS, "-outputdir", str(objdir),
             "-o", str(cls.timer), "StrictTimeoutQueue.hs", "TimerChurn.hs"],
            timeout=600,
            cwd=str(TM),
        )
        if ghc.returncode != 0:
            raise AssertionError(f"TimerChurn build failed:\n{ghc.stdout}\n{ghc.stderr}")

    # -- regression ----------------------------------------------------

    def test_regression_lazy_queue_leaks_while_strict_bounded(self) -> None:
        """Pre-fix lazy queue residency grows with updates; strict is flat."""
        lazy = run(
            [str(self.timer), "churn", "lazy", str(CHURN_N), str(CHURN_U), "+RTS", "-s"],
            timeout=300,
        )
        self.assertEqual(lazy.returncode, 0, msg=lazy.stderr[-2000:])
        self.assertIn(f"churn-done mode=lazy live={CHURN_N} fired={CHURN_N}", lazy.stdout)
        strict = run(
            [str(self.timer), "churn", "strict", str(CHURN_N), str(CHURN_U), "+RTS", "-s"],
            timeout=300,
        )
        self.assertEqual(strict.returncode, 0, msg=strict.stderr[-2000:])
        self.assertIn(f"churn-done mode=strict live={CHURN_N} fired={CHURN_N}", strict.stdout)
        lazy_bytes = max_residency(lazy.stderr)
        strict_bytes = max_residency(strict.stderr)
        self.assertGreaterEqual(
            lazy_bytes, LAZY_MIN_RESIDENCY,
            msg=f"lazy queue failed to reproduce the leak: {lazy_bytes} bytes",
        )
        self.assertLessEqual(
            strict_bytes, STRICT_MAX_RESIDENCY,
            msg=f"strict queue not bounded by live timers: {strict_bytes} bytes",
        )
        self.assertGreaterEqual(
            lazy_bytes / max(strict_bytes, 1), MIN_LEAK_RATIO,
            msg=f"no separation: lazy={lazy_bytes} strict={strict_bytes}",
        )

    def test_regression_rts_coupling_fails_standalone_link(self) -> None:
        """RTS-coupled TU cannot link standalone; liblink has no RTS undefs."""
        work = self.build / "rtslink"
        work.mkdir(parents=True, exist_ok=True)
        obj = work / "rts_coupled.o"
        main_c = work / "linkmain.c"
        main_c.write_text("extern void *rts_coupled_alloc(unsigned long n);\n"
                          "int main(void){return rts_coupled_alloc(8)?0:1;}\n")
        c1 = run([self.cc, "-O2", "-c", str(LIBLINK / "fixtures" / "rts_coupled.c"),
                  "-o", str(obj)], timeout=120)
        self.assertEqual(c1.returncode, 0, msg=c1.stderr)
        c2 = run([self.cc, "-O2", "-c", str(main_c), "-o", str(work / "linkmain.o")], timeout=120)
        self.assertEqual(c2.returncode, 0, msg=c2.stderr)
        link = run([self.cc, str(obj), str(work / "linkmain.o"), "-o", str(work / "prog")], timeout=120)
        self.assertNotEqual(link.returncode, 0, msg="RTS-coupled TU linked standalone")
        self.assertIn("stgMallocBytes", link.stderr,
                      msg=f"link failure names the RTS coupling:\n{link.stderr}")
        # The extraction itself carries no RTS undefined symbols.
        liblink_o = work / "LibLink.o"
        c3 = run([self.cc, "-O2", "-c", str(LIBLINK / "LibLink.c"), "-o", str(liblink_o)], timeout=120)
        self.assertEqual(c3.returncode, 0, msg=c3.stderr)
        nm = run(["nm", "-u", str(liblink_o)], timeout=60)
        self.assertEqual(nm.returncode, 0, msg=nm.stderr)
        for line in nm.stdout.splitlines():
            sym = line.strip().split()[-1]
            self.assertNotIn("stg", sym, msg=f"RTS symbol leaked into liblink: {sym}")
            self.assertNotIn("Rts", sym, msg=f"RTS symbol leaked into liblink: {sym}")

    # -- positive (+) --------------------------------------------------

    def test_positive_liblink_load_resolve_call(self) -> None:
        """Real compiled object: load, resolve, relocated call, isolation."""
        for leg in HARNESS_LEGS:
            self.assertIn(leg, self.harness_out, msg=f"missing harness leg: {leg}")

    def test_positive_timer_stress_and_model(self) -> None:
        """Multi-thousand timeout storm with exact counts; model agrees."""
        stress = run([str(self.timer), "stress", "5000"], timeout=300)
        self.assertEqual(stress.returncode, 0, msg=stress.stderr)
        self.assertIn("stress ok registered=5000 cancelled=2500 fired=2500", stress.stdout)
        model = run([str(self.timer), "model", "20000"], timeout=300)
        self.assertEqual(model.returncode, 0, msg=model.stderr)
        self.assertRegex(model.stdout, r"model ok steps=20000 live=\d+")

    # -- negative (-) --------------------------------------------------

    def test_negative_corrupt_missing_and_bounds_fail_closed(self) -> None:
        """Corrupt objects, missing symbols, bad bounds fail closed."""
        for leg in ("ok liblink-corrupt-refused",
                    "ok liblink-corrupt-diagnostic",
                    "ok liblink-missing-symbol-null",
                    "ok liblink-empty-path-null",
                    "ok liblink-null-path-null",
                    "ok liblink-null-handle-null",
                    "ok liblink-null-symbol-null",
                    "ok liblink-null-unload-refused"):
            self.assertIn(leg, self.harness_out, msg=f"missing negative leg: {leg}")
        bounds = run([str(self.timer), "bounds"], timeout=120)
        self.assertEqual(bounds.returncode, 0, msg=bounds.stderr)
        self.assertIn("bounds ok negative=2 overflow=2 exact=1 noop=3 empty=1 boundary=2",
                      bounds.stdout)
        bad = run([str(self.timer), "bogus-mode"], timeout=120)
        self.assertNotEqual(bad.returncode, 0, msg="unknown mode must fail closed")


if __name__ == "__main__":
    unittest.main()
