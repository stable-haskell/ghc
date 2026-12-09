#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w267-04: CompareLength / sconcat / StaticPointers.

Pixel temurin-jar rc=3 lane: `CompareLength` reaches
`Data.List.compareLength` (+ NonEmpty twin), `First-Semigroup-sconcat`
reaches `Data.Semigroup.$fSemigroupFirst_$csconcat`, and the
`*StaticPointers` family reaches `GHC.Internal.StaticPtr`
`deRefStaticPtr`/`unsafeLookupStaticPtr`/`staticPtrKeys`. Those binders
exist in fresh fleet documents, yet base/ghc-internal were non-batch
units with no content canary: a stale-but-present document (workers
only, no wrapper binders) suppressed rebuild forever and refused every
such Main at link (the w266-08 ghc-compact pattern). Fix: quoted-binder
canaries for both units force whole-unit rebuilds, ghc-internal
rebuilds ride the generated-first internal recipe, and
`RtsErrorAndMonadOps` gains fail-closed StaticKey validation/lookup
legs mirroring the `hs_spt_lookup` miss contract.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from collections import Counter
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(ROOT / "tests" / "foundation"))
import build_testsuite_closure as btc  # noqa: E402
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/RtsErrorAndMonadOps.java"
RTS_CLASSES = ROOT / ".build/jvm/rts"
BASE_MARKS = [("base-4.22.0.0_Data.List.jstg.json", '"name":"compareLength"'),
              ("Data.List.NonEmpty.jstg.json", '"name":"compareLength"'),
              ("base-4.22.0.0_Data.Semigroup.jstg.json", "$fSemigroupFirst_$csconcat")]
SPT_MARKS = [("GHC.Internal.StaticPtr.jstg.json", '"name":"deRefStaticPtr"'),
             ("GHC.Internal.StaticPtr.jstg.json", '"name":"unsafeLookupStaticPtr"'),
             ("GHC.Internal.StaticPtr.jstg.json", '"name":"staticPtrKeys"')]
PROBE = r'''
package ghcjvm.rts;
public final class W267Probe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  static boolean refused(Runnable r, Class<? extends Throwable> t) {
    try { r.run(); } catch (Throwable e) { return t.isInstance(e); } return false; }
  public static void main(String[] a) {
    long[] k = {7L, -3L}, copy = RtsErrorAndMonadOps.requireStaticKey(k);
    ok("key-copy", copy != k && copy[0] == 7L && copy[1] == -3L);
    ok("key-eq", RtsErrorAndMonadOps.staticKeyEquals(k, new long[]{7L, -3L}));
    ok("key-ne", !RtsErrorAndMonadOps.staticKeyEquals(k, new long[]{7L, 0L}));
    Object reg = new Object();
    ok("lookup-hit", RtsErrorAndMonadOps.lookupStaticPtr(k, new long[]{7L, -3L}, reg) == reg);
    ok("lookup-miss-null", RtsErrorAndMonadOps.lookupStaticPtr(k, new long[]{1L, 2L}, reg) == null);
    ok("null-key-refused", refused(() -> RtsErrorAndMonadOps.requireStaticKey(null), NullPointerException.class));
    ok("short-key-refused", refused(() -> RtsErrorAndMonadOps.requireStaticKey(new long[]{1L}), IllegalArgumentException.class));
    ok("long-key-refused", refused(() -> RtsErrorAndMonadOps.lookupStaticPtr(new long[]{1L, 2L, 3L}, k, reg), IllegalArgumentException.class));
    ok("null-registered-refused", refused(() -> RtsErrorAndMonadOps.lookupStaticPtr(k, k, null), NullPointerException.class));
  }
}
'''


def _run_probe() -> subprocess.CompletedProcess:
    java_home = os.environ.get("JAVA_HOME", "").strip()
    java = str(Path(java_home) / "bin" / "java") if java_home else shutil.which("java")
    if not java or not Path(java).is_file() or not RTS_CLASSES.is_dir():
        raise unittest.SkipTest("java or prebuilt RTS classes unavailable here")
    with tempfile.TemporaryDirectory() as td:
        src = Path(td) / "W267Probe.java"; src.write_text(PROBE, encoding="utf-8")
        out = cached_javac([src, RTS_SRC], classpath=[RTS_CLASSES])
        cp = str(out) + ":" + str(RTS_CLASSES)
        return subprocess.run([java, "-Xverify:all", "-cp", cp, "ghcjvm.rts.W267Probe"],
                              capture_output=True, text=True, timeout=60, check=False)


class RegressionTests(unittest.TestCase):
    def test_canaries_present(self) -> None:
        self.assertEqual(btc.OOT_REQUIRED_CONTENT.get("base-4.22.0.0"), BASE_MARKS)
        self.assertEqual(btc.OOT_REQUIRED_CONTENT.get("ghc-internal"), SPT_MARKS)

    def test_stale_docs_flag_rebuild(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td)
            for fn, _ in BASE_MARKS + SPT_MARKS:
                (p / fn).write_text('$wcompareLength $wunsafeLookupStaticPtr', encoding="utf-8")
            stale = btc._stale_batch_units(p)
            self.assertIn("base-4.22.0.0", stale); self.assertIn("ghc-internal", stale)
            for fn, marks in ((f, [m for ff, m in BASE_MARKS + SPT_MARKS if ff == f])
                              for f in {fn for fn, _ in BASE_MARKS + SPT_MARKS}):
                (p / fn).write_text(" ".join(marks), encoding="utf-8")
            self.assertNotIn("base-4.22.0.0", btc._stale_batch_units(p))
            self.assertNotIn("ghc-internal", btc._stale_batch_units(p))


class PositiveTests(unittest.TestCase):
    def test_rts_probe_clean(self) -> None:
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for line in ("key-copy", "key-eq", "key-ne", "lookup-hit", "lookup-miss-null"):
            self.assertIn(f"PASS {line}", proc.stdout)

    def test_sources_resolve(self) -> None:
        if not btc.PINNED_SOURCE.is_dir():
            self.skipTest("pinned GHC source tree absent here")
        for rel in ("libraries/base/src/Data/List.hs", "libraries/base/src/Data/Semigroup.hs",
                    "libraries/ghc-internal/src/GHC/Internal/StaticPtr.hs"):
            self.assertTrue((btc.PINNED_SOURCE / rel).is_file(), rel)


class NegativeTests(unittest.TestCase):
    def test_bogus_refused_in_probe(self) -> None:
        proc = _run_probe()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for line in ("null-key-refused", "short-key-refused", "long-key-refused", "null-registered-refused"):
            self.assertIn(f"PASS {line}", proc.stdout)

    def test_no_duplicate_specs_or_banned_history_scan(self) -> None:
        for key in (lambda s: s[0], lambda s: (s[1], s[3])):
            dups = [k for k, c in Counter(key(s) for s in btc.CLOSURE_SPECS).items() if c > 1]
            self.assertEqual(dups, [])
        self.assertFalse(btc._is_batch_unit("bogus-9.9.9.9"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
