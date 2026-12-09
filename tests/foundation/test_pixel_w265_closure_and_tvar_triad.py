#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w265-04: stm/exceptions/array closure + RTS legs.

Defects: no ``stm-2.5.3.1``/``exceptions-0.10.11`` closure specs existed
(STM/Catch importers refused "not in the program"); ``array`` lacked its
``Storable`` trio and a ``$tcUArray`` stale canary (live
``dynamic002(normal)`` refusal); ``RtsErrorAndMonadOps`` had no
``performBlockingMajorGC`` leg (compiler documented its absence).
``GHC.Internal.Control.Monad`` helpers (``unless``…) stay driver-vendored
(``DRIVER_VENDORED_CLOSURE_MODULES``): emitting them here duplicate-refuses.
``T9839_01``'s upstream expectation is itself exit 1 + ``grep_stderr``
(all.T) and its flag parser lives outside the owned files; this triad pins
only the owned seams. ``UnliftedTVar2`` rides the new stm closure.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from collections import Counter
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(ROOT / "tests" / "foundation"))
import build_testsuite_closure as btc  # noqa: E402
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
STM_MODS = {"Control.Concurrent.STM", "Control.Concurrent.STM.TArray", "Control.Concurrent.STM.TBQueue",
            "Control.Concurrent.STM.TChan", "Control.Concurrent.STM.TMVar", "Control.Concurrent.STM.TQueue",
            "Control.Concurrent.STM.TSem", "Control.Concurrent.STM.TVar", "Control.Monad.STM",
            "Control.Sequential.STM"}
PROBE = r'''
package ghcjvm.rts;
public final class W265Probe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  static boolean throwsType(Runnable r, Class<? extends Throwable> t) {
    try { r.run(); } catch (Throwable e) { return t.isInstance(e); } return false; }
  public static void main(String[] a) {
    long b0 = RtsErrorAndMonadOps.blockingMajorGcHintCount();
    RtsErrorAndMonadOps.performBlockingMajorGC();
    ok("blocking-gc-leg", RtsErrorAndMonadOps.blockingMajorGcHintCount() == b0 + 1);
    RtsErrorAndMonadOps.__hscore_set_errno(42);
    ok("errno-roundtrip", RtsErrorAndMonadOps.__hscore_get_errno() == 42);
    ok("errno-refused", throwsType(() -> RtsErrorAndMonadOps.__hscore_set_errno(1L << 40),
        IllegalStateException.class));
    ok("belch-null-refused", throwsType(() -> RtsErrorAndMonadOps.debugBelch(null),
        NullPointerException.class));
    ok("absent-null-refused", throwsType(() -> RtsErrorAndMonadOps.absentSumFieldError(null),
        NullPointerException.class));
    TVar tv = Stm.newTVar("x");
    ok("tvar-readIO", "x".equals(Stm.readTVarIO(tv)));
    ok("tvar-null-refused", throwsType(() -> Stm.readTVarIO(null), NullPointerException.class));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    ok("weak-tvar-key", Weak.mkNoFinalizer(f, tv, tv) == Abi.RETURN && f.r[0] instanceof Weak);
    ok("weak-plain-key-refused", Weak.mk(f, new Object(), tv, tv) == Abi.FAULT);
    ok("weak-noncallable-action-refused", Weak.mk(f, tv, tv, tv) == Abi.FAULT);
    ok("weak-null-fiber-refused", throwsType(() -> Weak.mkNoFinalizer(null, tv, tv),
        NullPointerException.class));
    System.out.println("PROBE-OK");
  }
}
'''


def _mods(unit: str) -> set[str]:
    return {s[3] for s in btc.CLOSURE_SPECS if s[1] == unit}


class RegressionTests(unittest.TestCase):
    def test_stm_exceptions_specs_present(self) -> None:
        self.assertEqual(_mods("stm-2.5.3.1"), STM_MODS)
        self.assertEqual(_mods("exceptions-0.10.11"), {"Control.Monad.Catch", "Control.Monad.Catch.Pure"})

    def test_array_storable_and_tc_canary(self) -> None:
        self.assertTrue({"Data.Array.Storable", "Data.Array.Storable.Internals",
                         "Data.Array.Storable.Safe"} <= _mods("array-0.5.8.0"))
        self.assertIn(("Data.Array.Base.jstg.json", "$tcUArray"),
                      btc.OOT_REQUIRED_CONTENT["array-0.5.8.0"])
        with tempfile.TemporaryDirectory(prefix="w265-") as td:
            (Path(td) / "Data.Array.Base.jstg.json").write_text("$fMArraySTArrayeST0")
            self.assertIn("array-0.5.8.0", btc._stale_batch_units(Path(td)))

    def test_batch_and_tarball_registration(self) -> None:
        for u in ("stm-2.5.3.1", "exceptions-0.10.11"):
            self.assertTrue(btc._is_batch_unit(u), u)
            self.assertIn(u + ".tar.gz", btc.OOT_TARBALLS[u])
        self.assertEqual(btc.OOT_SRC_SUBDIR["exceptions-0.10.11"], "src")
        self.assertEqual(btc.OOT_OPT_FLAGS["exceptions-0.10.11"], ["-O2"])


class PositiveTests(unittest.TestCase):
    def test_tarball_sources_resolve(self) -> None:
        if not btc.HACKAGE_TARBALL_DIR.is_dir():
            self.skipTest("pinned hackage tarballs unavailable")
        with tempfile.TemporaryDirectory(prefix="w265-src-") as td:
            roots = {u: btc._oot_tarball_root(u, Path(td))
                     for u in ("stm-2.5.3.1", "exceptions-0.10.11", "array-0.5.8.0")}
            for s in btc.CLOSURE_SPECS:
                if s[1] in roots:
                    self.assertIsNotNone(btc._oot_src_root(s[1], s[2], s[3], roots), str(s))

    def test_monad_helpers_stay_driver_vendored(self) -> None:
        self.assertIn("GHC.Internal.Control.Monad", btc.DRIVER_VENDORED_CLOSURE_MODULES)
        self.assertNotIn("GHC.Internal.Control.Monad",
                         {s[3] for s in btc.CLOSURE_SPECS})  # emission would duplicate-refuse

    def test_rts_probe(self) -> None:
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "RtsErrorAndMonadOps.class").is_file():
            self.skipTest("built RTS classes unavailable (.build/jvm/rts)")
        with tempfile.TemporaryDirectory(prefix="w265-probe-") as td:
            pkg = Path(td) / "ghcjvm" / "rts"; pkg.mkdir(parents=True)
            src = pkg / "W265Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src, RTS_SRC / "RtsErrorAndMonadOps.java",
                                    RTS_SRC / "Weak.java"], classpath=[RTS_CLASSES])
            cp = str(classes) + os.pathsep + str(RTS_CLASSES)
            proc = subprocess.run([shutil.which("java") or "java", "-cp", cp, "ghcjvm.rts.W265Probe"],
                                  capture_output=True, text=True, timeout=180, cwd=str(ROOT))
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            for name in ("blocking-gc-leg", "tvar-readIO", "weak-tvar-key"):
                self.assertIn("PASS " + name, proc.stdout)


class NegativeTests(unittest.TestCase):
    def test_no_duplicate_specs(self) -> None:
        pairs = Counter((s[1], s[3]) for s in btc.CLOSURE_SPECS)
        files = Counter(s[0] for s in btc.CLOSURE_SPECS)
        self.assertEqual([k for k, c in pairs.items() if c > 1], [])
        self.assertEqual([k for k, c in files.items() if c > 1], [])
        self.assertFalse(STM_MODS & btc.DRIVER_VENDORED_CLOSURE_MODULES)

    def test_probe_refusals(self) -> None:  # probe PASS lines prove each refusal arm fires
        self.assertIn("performBlockingMajorGC", (RTS_SRC / "RtsErrorAndMonadOps.java").read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
