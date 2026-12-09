#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: GraalVM warm 1.23x (wave-39) -> 2.19x (s66) bisect.

Bisect (read-only): PapSpecializer diff 1f13cecec..8468f4175 is only
cold-path outlining + *Known twins; no BytecodeCache.java exists in-tree.
The hot miss/hit path still (a) thrashes the single-entry LAST_SPEC cache
for alternating shapes -- every call allocates a ClassKey record and does
a ConcurrentHashMap lookup, the allocation/megamorphic shape GraalVM
penalises vs HotSpot escape analysis -- and (b) recomputes cw/cr/dict and
re-resolves specFor up to 3x per tryEnter* miss via observe(pap).
Fix: 16-slot direct-mapped SPEC_CACHE (zero-alloc slot hits) feeding all
lookups, plus observeKnown(pap,cw,cr) single-pass miss path. Semantics
unchanged (same counters, threshold, MISS/refusal behaviour).

Legs: regression = structural tokens + alternating-shape probe (fails
pre-fix on tokens); positive (+) = both shapes specialize, lanes/hits
correct over 4k alternating calls; negative (-) = null/unsaturating/bad
site refuse deterministically.
"""
from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402

SRC = ROOT / "jvm/rts/src/ghcjvm/rts/PapSpecializer.java"
RTS_CLASSES = ROOT / ".build/jvm/rts"

PROBE = r'''
package ghcjvm.rts;
public final class W263cProbe {
  private static void ck(boolean c, String n) {
    if (!c) throw new AssertionError(n);
    System.out.println("ok " + n);
  }
  static final class Done extends Code {
    final Info self;
    Done(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    public int run(int l, Fiber f) { return Abi.DONE; }
    public Info info(int l) { return self; }
  }
  static Info fun(String n, int w, int r, int arity) {
    return Info.blockWithFormal(new Done(n), 0, Abi.FUNCTION, n, w, r, arity, 0, 0);
  }
  static boolean ok(int st) { return st == Abi.CONTINUE || st == Abi.YIELD; }
  public static void main(String[] a) {
    PapSpecializer.resetForTests();
    Info fv = fun("w263c-void", 0, 0, 1), fw = fun("w263c-word", 1, 0, 1);
    Pap pv = Pap.ofFunction(fv), pw = Pap.ofFunction(fw);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    // (+) alternating shapes cross threshold and stay correct
    for (int i = 0; i < 3000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      if (!ok(Apply.applyVoid(f, pv)) || f.next != fv) throw new AssertionError("void");
      f.fuel = Abi.DEFAULT_FUEL;
      if (!ok(Apply.applyWord(f, pw, 9L)) || f.next != fw || f.w[0] != 9L)
        throw new AssertionError("word");
    }
    ck(PapSpecializer.isSpecialized(fv, 0, 0), "pos-void-specialized");
    ck(PapSpecializer.isSpecialized(fw, 0, 0), "pos-word-specialized");
    ck(PapSpecializer.specializedHits() > 0, "pos-specialized-hits");
    long h0 = PapSpecializer.specializedHits();
    for (int i = 0; i < 2000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyVoid(f, pv);
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyWord(f, pw, 9L);
    }
    ck(PapSpecializer.specializedHits() > h0, "pos-alternating-still-hits");
    // (-) null observe no-op, unsaturating MISS, bad-site refusal
    PapSpecializer.observe(null);
    PapSpecializer.observeTarget(null);
    ck(true, "neg-null-observe-noop");
    Info fu = fun("w263c-under", 1, 0, 2);
    int st = PapSpecializer.tryEnterWord(f, Pap.ofFunction(fu), 2L);
    ck(st == PapSpecializer.MISS, "neg-unsaturating-miss");
    boolean refused = false;
    try { PapSpecializer.siteArity(99); } catch (IllegalArgumentException e) {
      refused = "bad site 99".equals(e.getMessage());
    }
    ck(refused, "neg-bad-site-refused");
    PapSpecializer.resetForTests();
    ck(PapSpecializer.specializationCount() == 0, "neg-reset-clears");
    System.out.println("w263c-probe ok");
  }
}
'''


class GraalRegressionTriad(unittest.TestCase):
    def test_regression_tokens(self) -> None:
        src = SRC.read_text(encoding="utf-8")
        for tok in ("SPEC_CACHE", "specSlot(", "cacheSpec(", "observeKnown("):
            self.assertIn(tok, src, f"missing fix token {tok}")
        # zero-alloc hit: slot probe must precede the allocating CHM lookup
        spec_for = src[src.index("private static Specialization specFor"):]
        spec_for = spec_for[: spec_for.index("\n  }")]
        self.assertLess(spec_for.index("specSlot"), spec_for.index("SPECS.get"))
        # miss path: tryEnterKnown hooks must not re-observe via observe(pap)
        self.assertNotIn("observe(pap);\n      s = specFor", src)

    def test_positive_and_negative_probe(self) -> None:
        self.assertTrue((RTS_CLASSES / "ghcjvm/rts/PapSpecializer.class").is_file(),
                        "run make rts-build-fast first")
        with tempfile.TemporaryDirectory() as td:
            probe = Path(td) / "W263cProbe.java"
            probe.write_text(PROBE, encoding="utf-8")
            out = cached_javac([probe], classpath=[RTS_CLASSES],
                               extra_flags=("-Xlint:all", "-Werror"))
            cp = f"{out}{':' if sys.platform != 'win32' else ';'}{RTS_CLASSES}"
            proc = subprocess.run([str(Path(resolve_javac()).parent / "java"),
                                   "-cp", cp, "ghcjvm.rts.W263cProbe"],
                                  capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            for leg in ("ok pos-void-specialized", "ok pos-word-specialized",
                        "ok pos-alternating-still-hits", "ok neg-null-observe-noop",
                        "ok neg-unsaturating-miss", "ok neg-bad-site-refused",
                        "ok neg-reset-clears", "w263c-probe ok"):
                self.assertIn(leg, proc.stdout)


if __name__ == "__main__":
    unittest.main()
