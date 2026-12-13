#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 weak228 triad: ffi020 C-finalizer Haskell-wrapper prohibition.
Regression: registering a live wrapper as a ForeignPtr C finalizer
faulted at registration (exit 4); GHC admits it and fatally refuses
only actual finalization (exit 1, exact callback diagnostic).
Positive (+): canonical 'vp'/'vpp' wrappers register (RETURN, w0=1);
installed ffi020 is refused at finalization (empty stdout).
Negative (-): unknown, stale (before/after registration), non-void
'pp'/'lp', and wrong-arity/lane wrappers FAULT or refuse pre-claim."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR") or os.environ.get("BOOT_ARCHIVE_JAR", ""))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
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
import java.nio.charset.StandardCharsets;
public class Weak228Probe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(4, 2), "reserve"); return f; }
  static Addr wrapper(String desc) {
    Object carrier = StablePtrOps.make(new MVar());
    return MallocOps.createAdjustor(carrier, null,
        Addr.staticBytes((desc + "\\0").getBytes(StandardCharsets.UTF_8))); }
  static Object liveWeak(Fiber f) {
    ck(Weak.mkNoFinalizer(f, new MVar(), new MVar()) == Abi.RETURN, "mkNoFinalizer");
    return f.r[0]; }
  static int addC(Fiber f, Addr fp, long flag, Object weak) {
    return Weak.addC(f, fp, Addr.nullAddr(), flag, Addr.nullAddr(), weak); }
  public static void main(String[] a) {
    switch (a[0]) {
      case "plus" -> {
        Fiber f = fiber(); Object w = liveWeak(f);
        ck(addC(f, wrapper("vp"), 0L, w) == Abi.RETURN && f.w[0] == 1, "register vp flag0");
        Fiber g = fiber(); Object w2 = liveWeak(g);
        ck(addC(g, wrapper("vpp"), 1L, w2) == Abi.RETURN && g.w[0] == 1, "register vpp env"); }
      case "minus" -> {
        Fiber f = fiber(); Object w = liveWeak(f);
        ck(addC(f, Addr.pure(987654321L), 0L, w) == Abi.FAULT, "unknown must FAULT");
        Addr stale = wrapper("vp"); MallocOps.freeHaskellFunPtr(stale);
        ck(addC(f, stale, 0L, w) == Abi.FAULT, "stale must FAULT");
        ck(addC(f, wrapper("pp"), 0L, w) == Abi.FAULT && addC(f, wrapper("lp"), 0L, w) == Abi.FAULT, "pp/lp non-void return must FAULT");
        ck(addC(f, wrapper("vl"), 0L, w) == Abi.FAULT, "non-pointer lane must FAULT");
        ck(addC(f, wrapper("vp"), 1L, w) == Abi.FAULT, "env-arity mismatch must FAULT");
        ck(addC(f, wrapper("vpp"), 0L, w) == Abi.FAULT, "arity mismatch must FAULT"); }
      case "staleafter" -> {
        Fiber f = fiber(); Object w = liveWeak(f); Addr fp = wrapper("vp");
        ck(addC(f, fp, 0L, w) == Abi.RETURN && f.w[0] == 1, "register before release");
        MallocOps.freeHaskellFunPtr(fp);
        try { Weak.finalizeExplicit(fiber(), w); ck(false, "stale-after must refuse"); }
        catch (IllegalStateException e) {
          ck(e.getMessage() != null && e.getMessage().contains("stale (released before finalization)"),
             "stale-after msg: " + e); } }
      case "finalize" -> {
        Main.activeProgramName = "ffi020";
        Fiber f = fiber(); Object w = liveWeak(f);
        ck(addC(f, wrapper("vp"), 0L, w) == Abi.RETURN && f.w[0] == 1, "register before finalize");
        Weak.finalizeExplicit(fiber(), w);
        System.out.println("FINALIZE-RETURNED"); System.exit(3); }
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
        tmp = tempfile.TemporaryDirectory(prefix="g37-weak228-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "Weak228Probe.java").write_text(PROBE_JAVA, encoding="utf-8")
        (cls.cwd / "ffi020.hs").write_text(FFI020, encoding="utf-8")
        # -d . puts the packaged ghcjvm.rts probe class under ./ghcjvm/rts/ on ".".
        subprocess.run(sandboxed(cls.cwd, [str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "Weak228Probe.java"]), cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.env = dict(os.environ, BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
    def java_raw(self, cmd):
        return subprocess.run(sandboxed(self.cwd, cmd), cwd=self.cwd, timeout=120, capture_output=True)
    def probe(self, mode):
        return self.java_raw([str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
                              "--enable-native-access=ALL-UNNAMED", "-XX:ActiveProcessorCount=2",
                              "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.", "ghcjvm.rts.Weak228Probe", mode])
    def test_positive_live_wrapper_registration(self):
        res = self.probe("plus")
        self.assertEqual((res.returncode, res.stdout.strip()), (0, b"WEAK228-OK plus"), res.stderr[:2000])
    def test_negative_unknown_stale_signature_refusals(self):
        res = self.probe("minus")
        self.assertEqual((res.returncode, res.stdout.strip()), (0, b"WEAK228-OK minus"), res.stderr[:2000])
    def test_negative_stale_after_registration_refused_before_finalization(self):
        res = self.probe("staleafter")
        self.assertEqual((res.returncode, res.stdout.strip()), (0, b"WEAK228-OK staleafter"), res.stderr[:2000]); self.assertNotIn(b"called back into Haskell", res.stderr)
    def test_regression_finalize_wrapper_fatal_exact(self):
        res = self.probe("finalize")
        self.assertEqual(res.returncode, 1, res.stdout + res.stderr[:2000])
        self.assertEqual(res.stderr, EXPECTED); self.assertNotIn(b"FINALIZE-RETURNED", res.stdout)
    def test_regression_installed_ffi020_program(self):  # jarBase(ffi020.jar)=ffi020: EXPECTED prefix is real
        res = subprocess.run([str(EXE), "--make", "--target=jvm", "--rts-abi=production",
                              "--boot-jar", "boot.jar", "-o", "ffi020.jar", "ffi020.hs"], cwd=self.cwd, timeout=300,
                             capture_output=True, env=self.env)
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        run = self.java_raw([str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
                             "--enable-native-access=ALL-UNNAMED", "-XX:ActiveProcessorCount=2",
                             "-XX:-UsePerfData", "-jar", "ffi020.jar"])
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr[:2000])
        self.assertEqual(run.stderr, EXPECTED); self.assertEqual(run.stdout, b"")
if __name__ == "__main__":
    unittest.main()
