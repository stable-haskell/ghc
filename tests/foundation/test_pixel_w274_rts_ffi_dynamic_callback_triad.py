#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w274-s3a FFM dynamic function-pointer calls.

Regression (fail pre-fix): a <dynamic> call whose signature spells only
the C lanes ("int32->int32", the FfiDowncallBootstrap/box-plan shape)
silently called the target with the FunPtr address as its first C
argument (abs returned garbage, not 7); a raw-address-word FunPtr
refused "unsupported pointer argument"; and bootstrapPlan1 linked for
"<dynamic>" could not call at all. Positive: both signature spellings
to native &abs/&fabs, raw-word and Addr FunPtrs, a wrapper adjustor
invoked through <dynamic> in the C-lanes spelling (ffi007 shape), and
the bootstrap boxed adapter end to end. Negative: arity mismatches,
missing/null/junk FunPtrs, and malformed signatures all refuse with
IllegalStateException carrying the REFUSED dialect.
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
public final class W274DynProbe {
  static int fails = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++; }
  static void refuses(String n, String needle, Runnable r) {
    try { r.run(); check(n, false, "no-throw"); }
    catch (IllegalStateException e) {
      check(n, e.getMessage() != null && e.getMessage().contains(needle), "msg=" + e.getMessage()); }
    catch (Throwable t) { check(n, false, "wrong-type " + t); } }
  static final Info WBOX = Info.constructor("W274.Int", 1, new byte[] {Abi.REP_WORD});
  static final class PlainCode extends Code {
    public int run(int l, Fiber f) { return Abi.DONE; }
    public Info info(int l) { return null; } }
  static Thunk settledWord(long v) {
    Thunk t = Thunk.of0(Info.block(new PlainCode(), 0, Abi.THUNK, "w274-cb", 0, 0, 0, 0));
    t.publish(new Con.W1(WBOX, v)); return t; }
  static Addr cString(String s) {
    Addr a = MallocOps.malloc(s.length() + 1);
    for (int i = 0; i < s.length(); i++) a.writeInt8Off(i, (byte) s.charAt(i));
    a.writeInt8Off(s.length(), (byte) 0); return a; }
  static long num(Object r) { return r instanceof Number n ? n.longValue() : Long.MIN_VALUE; }
  public static void main(String[] x) throws Exception {
    Addr absFn = MallocOps.resolveLabel("abs");
    // Positive: compiled spelling (FunPtr lane 0) still serves.
    check("dyn-lane0-abs", num(MallocOps.invokeForeign("<dynamic>", "addr,int32->int32",
        new Object[] {absFn, -7L})) == 7L, "");
    // Regression: C-lanes-only spelling (bootstrap shape), same call.
    check("dyn-clanes-abs", num(MallocOps.invokeForeign("<dynamic>", "int32->int32",
        new Object[] {absFn, -7L})) == 7L, "");
    // Regression: raw address word FunPtr.
    long absAddr = MallocOps.toNativeAddress(absFn).address();
    check("dyn-word-funptr", num(MallocOps.invokeForeign("<dynamic>", "int32->int32",
        new Object[] {Long.valueOf(absAddr), -9L})) == 9L, "addr=" + absAddr);
    // Positive: double lane rides raw bits in both spellings.
    long bits = Double.doubleToRawLongBits(-2.5);
    check("dyn-clanes-fabs", num(MallocOps.invokeForeign("<dynamic>", "double->double",
        new Object[] {MallocOps.resolveLabel("fabs"), bits}))
        == Double.doubleToRawLongBits(2.5), "");
    // Regression: wrapper adjustor invoked through <dynamic>, C-lanes spelling.
    Addr stub = (Addr) MallocOps.invokeForeign("<wrapper>", "lifted,addr->int32",
        new Object[] {settledWord(123)});
    Addr s = cString("x");
    check("dyn-adjustor-clanes", num(MallocOps.invokeForeign("<dynamic>", "addr->int32",
        new Object[] {stub, s})) == 123L, "");
    check("dyn-adjustor-lane0", num(MallocOps.invokeForeign("<dynamic>", "addr,addr->int32",
        new Object[] {stub, s})) == 123L, "");
    MallocOps.free(s); MallocOps.freeHaskellFunPtr(stub);
    // Regression: FfiDowncallBootstrap boxed adapter for "<dynamic>".
    java.lang.invoke.MethodType mt = java.lang.invoke.MethodType.methodType(
        long.class, Object.class, long.class);
    java.lang.invoke.CallSite cs = FfiDowncallBootstrap.bootstrapPlan2(
        java.lang.invoke.MethodHandles.lookup(), "<dynamic>", mt, "int32->int32");
    Object viaBoot = null;
    try { viaBoot = cs.getTarget().invokeWithArguments(new Object[] {absFn, -11L}); }
    catch (Throwable t) { viaBoot = "THROW:" + t; }
    check("dyn-bootstrap", num(viaBoot) == 11L, "r=" + viaBoot);
    // Negative: arity, missing/null/junk FunPtr, malformed sig refuse.
    refuses("dyn-arity-missing-arg", "arity", () -> MallocOps.invokeForeign(
        "<dynamic>", "addr,int32->int32", new Object[] {absFn}));
    refuses("dyn-arity-no-funptr", "arity", () -> MallocOps.invokeForeign(
        "<dynamic>", "int32->int32", new Object[] {-7L}));
    refuses("dyn-arity-extra", "arity", () -> MallocOps.invokeForeign(
        "<dynamic>", "int32->int32", new Object[] {absFn, -7L, 1L}));
    refuses("dyn-null-funptr", "null function pointer", () -> MallocOps.invokeForeign(
        "<dynamic>", "addr->void", new Object[] {Addr.nullAddr()}));
    refuses("dyn-null-arg", "null function pointer", () -> MallocOps.invokeForeign(
        "<dynamic>", "int32->int32", new Object[] {null, -7L}));
    refuses("dyn-junk-funptr", "REFUSED", () -> MallocOps.invokeForeign(
        "<dynamic>", "addr->void", new Object[] {"junk"}));
    refuses("dyn-badsig", "malformed", () -> MallocOps.invokeForeign(
        "<dynamic>", "bogus", new Object[] {absFn}));
    refuses("dyn-empty-sig", "malformed", () -> MallocOps.invokeForeign(
        "<dynamic>", "->", new Object[] {absFn}));
    System.out.println(fails == 0 ? "W274_DYN_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""
class RtsFfiDynamicCallbackTriadTests(unittest.TestCase):
    def test_ffi_dynamic_callback(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make *-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp) / "ghcjvm" / "rts"; td.mkdir(parents=True)
            src = td / "W274DynProbe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls}:{CP}",
                                "ghcjvm.rts.W274DynProbe"], capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W274_DYN_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
