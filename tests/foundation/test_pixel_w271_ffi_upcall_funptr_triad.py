#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: FFI upcall/FunPtr/CString fail-closed validation (w271-s3c).

Regression: adjustor type strings were never validated -- a sig-style
``addr,addr->int32`` descriptor, an unknown type char, ``v`` in arg
position, or an empty descriptor silently built a bogus upcall stub
(unknown chars defaulted to JAVA_LONG; empty defaulted to a void stub),
an out-of-span STATIC CString token surfaced as a raw
StringIndexOutOfBounds, and non-Addr CString args (debugBelch2) silently
read as "".
Positive: valid char-class descriptors build stubs, createAdjustor +
freeHaskellFunPtr release/double-free-refuse, boxed==unboxed downcalls
(abs/strlen), the libc-free C finalizer runs (null ptr is a no-op), and
CStringOps unpackNBytes/unpackUtf8 keep virtual-NUL / modified-UTF8
semantics with miss-on-truncation.
Negative: every malformed shape above refuses with IllegalStateException.
"""
import subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.*;
public final class W271FfiProbe {
  static void ok(boolean c, String n) { if (!c) throw new AssertionError(n); }
  static void refuses(String n, Runnable r) {
    try { r.run(); } catch (IllegalStateException e) { return; }
    throw new AssertionError(n + ": did not refuse");
  }
  static Addr cstr(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    Addr a = MallocOps.malloc(b.length + 1);
    var seg = ((NativeSegment) a.owner).segment();
    for (int i = 0; i < b.length; i++) seg.set(java.lang.foreign.ValueLayout.JAVA_BYTE, i, b[i]);
    return a;
  }
  static List<Long> vals(Object r) {
    List<Long> out = new ArrayList<>();
    while (r instanceof Con.R2 c) { out.add(c.r0 instanceof Con.W1 w ? w.w0 : -1L); r = c.r1; }
    return out;
  }
  public static void main(String[] x) {
    // Regression + negative: malformed adjustor descriptors refuse.
    refuses("sig-style", () -> MallocOps.invokeForeign("createAdjustor", "()->addr",
        new Object[] {"h", Addr.nullAddr(), cstr("addr,addr->int32")}));
    refuses("bad-char", () -> MallocOps.allocateUpcallStubForTest(new Object(), false, "wX"));
    refuses("v-arg", () -> MallocOps.allocateUpcallStubForTest(new Object(), false, "wv"));
    refuses("empty-desc", () -> MallocOps.allocateUpcallStubForTest(new Object(), false, ""));
    refuses("oob-static", () -> MallocOps.invokeForeign("createAdjustor", "()->addr",
        new Object[] {"h", Addr.nullAddr(),
            Addr.staticBytes("wpp".getBytes(StandardCharsets.UTF_8)).plus(999)}));
    refuses("belch-junk", () -> MallocOps.invokeForeign("debugBelch2", "addr,addr->void",
        new Object[] {"fmt", "msg"}));
    refuses("pure-cstring", () -> MallocOps.invokeForeign("createAdjustor", "()->addr",
        new Object[] {"h", Addr.nullAddr(), Addr.pure(7)}));
    // Positive: valid descriptors build; FunPtr lifecycle releases once.
    for (String td : new String[] {"v", "ww", "wpp", "fds", "LL", "Bsg".replace('g', 'd')})
      ok(MallocOps.allocateUpcallStubForTest(new Object(), false, td) != null, "stub " + td);
    Addr ts = Addr.staticBytes("wpp".getBytes(StandardCharsets.UTF_8));
    Addr stub = (Addr) MallocOps.invokeForeign("createAdjustor", "()->addr",
        new Object[] {StablePtrOps.make("x"), Addr.nullAddr(), ts});
    ok(stub != null, "adjustor built");
    MallocOps.freeHaskellFunPtr(stub);
    refuses("double-free", () -> MallocOps.freeHaskellFunPtr(stub));
    MallocOps.freeHaskellFunPtr(Addr.nullAddr());
    // Positive: downcall boxed == unboxed plan parity.
    ok(String.valueOf(MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-123L}))
        .equals("123"), "abs boxed");
    ok(MallocOps.invokeForeignPlan1L(MallocOps.resolveDowncallPlan("abs", "int32->int32"),
        "abs", "int32->int32", -123L) == 123L, "abs unboxed");
    ok(MallocOps.invokeForeignPlan1L(MallocOps.resolveDowncallPlan("abs", "word32->word32"),
        "abs", "word32->word32", 0xFFFFFFFFL) == 1L, "abs word32");
    ok(((Number) MallocOps.invokeForeign("strlen", "addr->word64",
        new Object[] {cstr("hello world")})).longValue() == 11L, "strlen");
    // Positive: C finalizer (libc free) runs; null ptr is a no-op.
    Addr freeFn = MallocOps.finalizerFreeAddress();
    ok(freeFn != null && !freeFn.equals(Addr.nullAddr()), "free addr");
    MallocOps.invokeCFinalizer(freeFn, MallocOps.malloc(24), 0L, Addr.nullAddr());
    MallocOps.invokeCFinalizer(freeFn, Addr.nullAddr(), 0L, Addr.nullAddr());
    // Positive: CString unpack semantics (virtual NUL, mod-UTF8, misses).
    Info cons = Info.constructor("main:::", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info chr = Info.constructor("main:C", 1, new byte[] {Abi.REP_WORD});
    Object nil = new Con.C0(Info.constructor("main:[]", 1, new byte[0]));
    Fiber f = new Fiber(100000, 1 << 20, false); f.fuel = 100000;
    Addr ab = Addr.staticBytes(new byte[] {65, 66});
    ok(vals(CStringOps.tryUnpackNBytes(f, ab, 3, cons, chr, nil)).equals(List.of(65L, 66L, 0L)),
        "nbytes virtual nul");
    ok(CStringOps.tryUnpackNBytes(f, ab, 4, cons, chr, nil) == CStringOps.UNPACK_MISS, "nbytes miss");
    ok(CStringOps.tryUnpackNBytes(f, ab, -5, cons, chr, nil) == nil, "nbytes negative");
    Addr mu = Addr.staticBytes(new byte[] {65, (byte) 0xC0, (byte) 0x80, 66, 0, 67});
    ok(vals(CStringOps.tryUnpackCStringUtf8(f, mu, cons, chr, nil)).equals(List.of(65L, 0L, 66L)),
        "utf8 mod-nul");
    Addr trunc = Addr.staticBytes(new byte[] {65, (byte) 0xE2, (byte) 0x82});
    ok(CStringOps.tryUnpackCStringUtf8(f, trunc, cons, chr, nil) == CStringOps.UNPACK_MISS, "utf8 trunc");
    Addr hello = Addr.staticBytes("héllo".getBytes(StandardCharsets.UTF_8));
    ok(CStringOps.strlen(hello) == 6L && CStringOps.decodeCString(hello).equals("héllo"), "decode/strlen");
    System.out.println("W271_FFI_OK");
  }
}
"""
class FfiUpcallFunptrTriadTests(unittest.TestCase):
    def test_ffi_upcall_funptr_cstring(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make *-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp) / "ghcjvm" / "rts"; td.mkdir(parents=True)
            src = td / "W271FfiProbe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls}:{CP}",
                                "ghcjvm.rts.W271FfiProbe"], capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W271_FFI_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
