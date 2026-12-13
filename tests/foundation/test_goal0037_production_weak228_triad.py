#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 weak228 triad: ffi020 C-finalizer Haskell-wrapper prohibition.
Regression: registering a live wrapper as a ForeignPtr C finalizer
faulted at registration (exit 4); GHC admits it and fatally refuses
only actual finalization (exit 1, exact callback diagnostic).
Schedule regression: release between validation and dispatch (the two
real package-private checks) refuses internally at dispatch, is
contained per-finalizer, and the remaining finalizers still run; no
observable refusal and no LIVE preservation is claimed on that path.
Positive (+): canonical 'vp'/'vpp' wrappers register (RETURN, w0=1);
installed ffi020 is refused at finalization (empty stdout).
Negative (-): unknown, stale (before/after registration), non-void
'pp'/'lp', wrong-arity/lane wrappers FAULT or refuse pre-claim; ABA:
stale A at B's reused raw address FAULTs leaving B intact, while live
B at that address still takes the exact fatal path."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")); RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR") or os.environ.get("BOOT_ARCHIVE_JAR", "")); LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", "")); found = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(found).parent if found else Path(""))
FFI020 = """import Foreign
import Data.Word
import Control.Monad
import System.Mem
main = do
  let finalize p = do
        putStrLn ("finalize: " ++ show p)
        free p
  allocToForeignPtr finalize (mallocBytes 4096)
  forever performGC
allocToForeignPtr :: (Ptr a -> IO ()) -> IO (Ptr a) -> IO (ForeignPtr a)
allocToForeignPtr fin alloc = do
  done <- asFinalizer fin
  newForeignPtr done =<< alloc
asFinalizer :: (Ptr a -> IO ()) -> IO (FinalizerPtr a)
asFinalizer = mkFinalizer
foreign import ccall "wrapper"
  mkFinalizer :: (Ptr a -> IO ()) -> IO (FinalizerPtr a)
"""
EXPECTED = (b"ffi020: error: a C finalizer called back into Haskell.\n"
            b"   This was previously allowed, but is disallowed in GHC 6.10.2 and later.\n"
            b"   To create finalizers that may call back into Haskell, use\n"
            b"   Foreign.Concurrent.newForeignPtr instead of Foreign.newForeignPtr.\n")
def sandboxed(cwd, cmd):  # every test-class java/javac run stays sandboxed
    if sys.platform != "darwin": return cmd
    policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
              f'(allow file-write* (subpath "{cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
    return ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
PROBE_JAVA = """
package ghcjvm.rts;
import java.lang.reflect.Field; import java.nio.charset.StandardCharsets; import java.util.List; import java.util.Map;
public class Weak228Probe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(4, 2), "reserve"); return f; }
  static Addr wrapper(String desc) { Object carrier = StablePtrOps.make(new MVar()); return MallocOps.createAdjustor(carrier, null, Addr.staticBytes((desc + "\\0").getBytes(StandardCharsets.UTF_8))); }
  static Object liveWeak(Fiber f) { ck(Weak.mkNoFinalizer(f, new MVar(), new MVar()) == Abi.RETURN, "mkNoFinalizer"); return f.r[0]; }
  static int addC(Fiber f, Addr fp, long flag, Object weak) { return Weak.addC(f, fp, Addr.nullAddr(), flag, Addr.nullAddr(), weak); }
  static Addr libc(String sym) { return NativeSegment.borrowExternal(java.lang.foreign.Linker.nativeLinker().defaultLookup().find(sym).orElseThrow()).addr(0); }
  @SuppressWarnings("unchecked") static Map<Long, Object> adjustorMap() throws Exception { Field fld = MallocOps.class.getDeclaredField("ADJUSTOR_MAP"); fld.setAccessible(true); return (Map<Long, Object>) fld.get(null); }
  public static void main(String[] a) throws Exception {
    switch (a[0]) {
      case "plus" -> {
        Fiber f = fiber(); Object w = liveWeak(f); ck(addC(f, wrapper("vp"), 0L, w) == Abi.RETURN && f.w[0] == 1, "register vp flag0");
        Fiber g = fiber(); Object w2 = liveWeak(g); ck(addC(g, wrapper("vpp"), 1L, w2) == Abi.RETURN && g.w[0] == 1, "register vpp env"); }
      case "minus" -> {
        Fiber f = fiber(); Object w = liveWeak(f); ck(addC(f, Addr.pure(987654321L), 0L, w) == Abi.FAULT, "unknown must FAULT");
        Addr stale = wrapper("vp"); MallocOps.freeHaskellFunPtr(stale); ck(addC(f, stale, 0L, w) == Abi.FAULT, "stale must FAULT");
        ck(addC(f, wrapper("pp"), 0L, w) == Abi.FAULT && addC(f, wrapper("lp"), 0L, w) == Abi.FAULT, "pp/lp non-void return must FAULT");
        ck(addC(f, wrapper("vl"), 0L, w) == Abi.FAULT, "non-pointer lane must FAULT");
        ck(addC(f, wrapper("vp"), 1L, w) == Abi.FAULT, "env-arity mismatch must FAULT"); ck(addC(f, wrapper("vpp"), 0L, w) == Abi.FAULT, "arity mismatch must FAULT"); }
      case "staleafter" -> {
        Fiber f = fiber(); Object w = liveWeak(f); Addr fp = wrapper("vp"); ck(addC(f, fp, 0L, w) == Abi.RETURN && f.w[0] == 1, "register before release"); MallocOps.freeHaskellFunPtr(fp);
        try { Weak.finalizeExplicit(fiber(), w); ck(false, "stale-after must refuse"); }
        catch (IllegalStateException e) { ck(e.getMessage() != null && e.getMessage().contains("stale (released before finalization)"), "stale-after msg: " + e); } }
      case "schedule" -> {  // validation passes live, then release, then real dispatch
        Fiber f = fiber(); Object w = liveWeak(f); Addr puts = libc("puts");
        Addr rest = NativeSegment.readOnlyCString("WEAK228-REST\\0".getBytes(StandardCharsets.UTF_8)).addr(0);
        ck(Weak.addC(f, puts, rest, 0L, Addr.nullAddr(), w) == Abi.RETURN && f.w[0] == 1, "attach rest native");
        Object carrierA = StablePtrOps.make(new MVar()); Addr wp = MallocOps.createAdjustor(carrierA, null, Addr.staticBytes("vp\\0".getBytes(StandardCharsets.UTF_8)));
        ck(addC(f, wp, 0L, w) == Abi.RETURN && f.w[0] == 1, "attach wrapper newest");
        List<Weak.CFinalizer> due = Weak.peekCFinalizers((Weak) w);
        ck(due.size() == 2 && due.get(0).hasWrapper() && due.get(0).fp == wp && due.get(1).fp == puts, "newest-first due");
        Weak.validateCFinalizers(due); MallocOps.freeHaskellFunPtr(wp); Weak.runCFinalizers(due);
        boolean gone = false; try { StablePtrOps.deRef(carrierA); } catch (RuntimeException e) { gone = true; }
        ck(gone, "stale carrier released and never entered"); }
      case "aba" -> {  // B rekeyed to A's raw address (controlled allocator reuse)
        Addr aAddr = wrapper("vp"); long rawA = MallocOps.toNativeAddress(aAddr).address(); MallocOps.freeHaskellFunPtr(aAddr);
        Object carrierB = StablePtrOps.make(new MVar()); Addr bAddr = MallocOps.createAdjustor(carrierB, null, Addr.staticBytes("vp\\0".getBytes(StandardCharsets.UTF_8))); long rawB = MallocOps.toNativeAddress(bAddr).address();
        Map<Long, Object> map = adjustorMap(); Object entryB = map.get(rawB); ck(entryB != null, "B registered"); map.remove(rawB); map.put(rawA, entryB);
        Fiber f = fiber(); Object w = liveWeak(f); ck(addC(f, aAddr, 0L, w) == Abi.FAULT, "ABA stale A attach must FAULT");
        ck(((Weak) w).cFinalizerCount() == 0, "ABA stale attaches nothing"); ck(map.get(rawA) == entryB && StablePtrOps.deRef(carrierB) != null, "B intact after stale A");
        Addr bAlias = NativeSegment.borrowExternal(java.lang.foreign.MemorySegment.ofAddress(rawA).reinterpret(Long.MAX_VALUE)).addr(0);
        Fiber bf = fiber(); Object bw = liveWeak(bf); ck(addC(bf, bAlias, 0L, bw) == Abi.RETURN && bf.w[0] == 1, "ABA live B at reused raw registers");
        Main.activeProgramName = "ffi020"; Weak.finalizeExplicit(fiber(), bw); ck(false, "ABA live B must fatal"); }
      case "finalize" -> {
        Main.activeProgramName = "ffi020"; Fiber f = fiber(); Object w = liveWeak(f);
        ck(addC(f, wrapper("vp"), 0L, w) == Abi.RETURN && f.w[0] == 1, "register before finalize");
        Weak.finalizeExplicit(fiber(), w); System.out.println("FINALIZE-RETURNED"); System.exit(3); }
      default -> throw new AssertionError("no mode " + a[0]);
    }
    System.out.println("WEAK228-OK " + a[0]);
  }
}
"""
class Weak228TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-weak228-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "Weak228Probe.java").write_text(PROBE_JAVA, encoding="utf-8"); (cls.cwd / "ffi020.hs").write_text(FFI020, encoding="utf-8")
        subprocess.run(sandboxed(cls.cwd, [str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "Weak228Probe.java"]), cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.env = dict(os.environ, BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
    def java_raw(self, cmd): return subprocess.run(sandboxed(self.cwd, cmd), cwd=self.cwd, timeout=120, capture_output=True)
    def probe(self, mode, grant=False):
        flag = ["-Dghcjvm.allowUserFfi=true"] if grant else []
        return self.java_raw([str(self.jdk / "java"), *flag, "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.", "ghcjvm.rts.Weak228Probe", mode])
    def assertOk(self, res, mode): self.assertEqual((res.returncode, res.stdout.strip()), (0, f"WEAK228-OK {mode}".encode()), res.stderr[:2000])
    def test_positive_live_wrapper_registration(self): self.assertOk(self.probe("plus"), "plus")
    def test_negative_unknown_stale_signature_refusals(self): self.assertOk(self.probe("minus"), "minus")
    def test_negative_stale_after_registration_refused_before_finalization(self):
        res = self.probe("staleafter"); self.assertOk(res, "staleafter"); self.assertNotIn(b"called back into Haskell", res.stderr)
    def test_regression_validation_release_dispatch_rest_continues(self):
        res = self.probe("schedule", grant=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); self.assertIn(b"WEAK228-REST", res.stdout); self.assertIn(b"WEAK228-OK schedule", res.stdout); self.assertNotIn(b"called back into Haskell", res.stderr)
    def test_negative_aba_stale_refused_live_reuse_fatal_preserved(self):
        res = self.probe("aba", grant=True)
        self.assertEqual(res.returncode, 1, res.stdout + res.stderr[:2000]); self.assertEqual(res.stderr, EXPECTED); self.assertEqual(res.stdout, b"")
    def test_regression_finalize_wrapper_fatal_exact(self):
        res = self.probe("finalize"); self.assertEqual(res.returncode, 1, res.stdout + res.stderr[:2000]); self.assertEqual(res.stderr, EXPECTED); self.assertNotIn(b"FINALIZE-RETURNED", res.stdout)
    def test_regression_installed_ffi020_program(self):  # jarBase(ffi020.jar)=ffi020: EXPECTED prefix is real
        res = subprocess.run([str(EXE), "--make", "--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar", "-o", "ffi020.jar", "ffi020.hs"], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        run = self.java_raw([str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", "ffi020.jar"])
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr[:2000]); self.assertEqual(run.stderr, EXPECTED); self.assertEqual(run.stdout, b"")
if __name__ == "__main__":
    unittest.main()
