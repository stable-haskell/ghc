# SPDX-License-Identifier: Apache-2.0
"""W274 triad: PureTH must not scan GHC/RTS C system headers for Haskell tokens.

Regression (job-1792, cgrun071/075): after MachDeps.h resolution, the
sibling walk classified ghcautoconf.h as a Haskell module and refused
``[CatNetworkIO] socket`` from the C comment ``/* ... socket functions``
(the ``printf$LDBLStub`` comment also fakes a ``$name`` splice, so the
splice-scoped scan ran). A C header is not a splice: its ``#define``s
thread into the includer (macro-fed banned tokens still refuse there),
and only CPP hygiene -- live ``#error``, missing/cyclic includes -- refuses.
Positive: socket/readFile/runIO words in C comments/defines of system
headers pass, defines thread. Negative: live ``#error`` in a header
(direct or transitive), missing header include, Haskell ``runIO`` splice,
and macro-fed ``runIO`` still refuse.
"""
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).parent))
from _jvm_test_cache import cached_javac  # noqa: E402

HARNESS = r'''
package ghcjvm.compiler.driver;
import java.nio.file.Files; import java.nio.file.Path; import java.util.List;
public final class W274Check {
  private W274Check() {}
  static void ok(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]); Path inc = tmp.resolve("rts-include"); Files.createDirectories(inc);
    Path proj = tmp.resolve("proj"); Files.createDirectories(proj);
    System.setProperty("ghcjvm.ghc.include.dir", inc.toString());
    String autoconf = "/* Enable X/Open compliant socket functions; printf$LDBLStub;\n"
        + " * readFile writeFile runIO (C words, never Haskell splices) */\n"
        + "#define HAVE_SYS_SOCKET_H 1\n";
    Path auto = inc.resolve("ghcautoconf.h"); Files.writeString(auto, autoconf);
    String mach = "#include \"ghcautoconf.h\"\n#define WORD_SIZE_IN_BITS 64\n";
    Path machP = inc.resolve("MachDeps.h"); Files.writeString(machP, mach);
    var env = new PureThPhaseHook.CppDefineEnv();
    // Regression: the header itself (label from the sibling walk) passes.
    var h1 = PureThPhaseHook.evaluateFileWithHeaders("ghcautoconf.h", auto, autoconf, env, List.of(), "");
    ok(h1.isEmpty(), "ghcautoconf regression: " + h1);
    var h2 = PureThPhaseHook.evaluateFileWithHeaders("MachDeps.h", machP, mach, env, List.of(), "", true);
    ok(h2.isEmpty(), "MachDeps raw sibling: " + h2);
    ok(PureThPhaseHook.evaluateSourceWithEnv("ghcautoconf.h", autoconf, env, "").isEmpty(),
        "header label direct");
    // Positive: includer passes and header defines still thread.
    String src = "#include \"MachDeps.h\"\nmodule M where\nx = WORD_SIZE_IN_BITS\n";
    Path file = proj.resolve("M.hs"); Files.writeString(file, src);
    ok(PureThPhaseHook.evaluateFileWithHeaders("M", file, src, env, List.of(), "").isEmpty(), "includer");
    var threaded = PureThPhaseHook.threadHeaderDefines(env, proj, src, List.of());
    ok("1".equals(threaded.objects.get("HAVE_SYS_SOCKET_H")), "socket define threaded: " + threaded.objects);
    ok("64".equals(threaded.objects.get("WORD_SIZE_IN_BITS")), "word size threaded");
    String pure = "#include \"MachDeps.h\"\nmodule M where\ny = $(litE (integerL WORD_SIZE_IN_BITS))\n";
    ok(PureThPhaseHook.evaluateFileWithHeaders("M", file, pure, env, List.of(), "").isEmpty(), "pure splice");
    // Negative: live #error in a header refuses, direct and transitive; dead #error passes.
    String bad = "#error w274 bad header\n/* socket $LDBLStub */\n";
    Path badP = inc.resolve("Bad.h"); Files.writeString(badP, bad);
    var e1 = PureThPhaseHook.evaluateFileWithHeaders("Bad.h", badP, bad, env, List.of(), "");
    ok(e1.isPresent() && e1.get().reason().contains("CatCppError"), "live #error header: " + e1);
    String badTop = "#include \"Bad.h\"\nmodule M where\nx = $(litE (integerL 1))\n";
    var e2 = PureThPhaseHook.evaluateFileWithHeaders("M", file, badTop, env, List.of(), "");
    ok(e2.isPresent() && e2.get().reason().contains("CatCppError"), "transitive #error: " + e2);
    String dead = "#if 0\n#error dead w274\n#endif\n/* socket $LDBLStub */\n";
    Path deadP = inc.resolve("Dead.h"); Files.writeString(deadP, dead);
    ok(PureThPhaseHook.evaluateFileWithHeaders("Dead.h", deadP, dead, env, List.of(), "").isEmpty(), "dead #error");
    String miss = "#include \"nope_w274.h\"\n";
    Path missP = inc.resolve("Miss.h"); Files.writeString(missP, miss);
    var e3 = PureThPhaseHook.evaluateFileWithHeaders("Miss.h", missP, miss, env, List.of(), "");
    ok(e3.isPresent() && e3.get().reason().contains("CatCppError"), "missing include: " + e3);
    // Negative: Haskell banned tokens still refuse, direct and macro-fed via a header.
    String evil = "#define EVIL274 runIO\n";
    Path evilP = inc.resolve("Evil.h"); Files.writeString(evilP, evil);
    String fed = "#include \"Evil.h\"\nmodule M where\nx = $(EVIL274 (return ()))\n";
    var e4 = PureThPhaseHook.evaluateFileWithHeaders("M", file, fed, env, List.of(), "");
    ok(e4.isPresent() && e4.get().reason().contains("runIO"), "macro-fed runIO: " + e4);
    var e5 = PureThPhaseHook.evaluateSourceWithEnv("M", "module M where\nx = $(runIO (return ()))\n", env, "");
    ok(e5.isPresent() && e5.get().reason().contains("CatRunIO"), "direct runIO: " + e5);
    // Negative boundary: a user header outside the GHC dirs keeps the full scan.
    String userEvil = "x = $(runIO getLine)\n";
    Path userEvilP = proj.resolve("EvilUser.h"); Files.writeString(userEvilP, userEvil);
    var e6 = PureThPhaseHook.evaluateFileWithHeaders("EvilUser.h", userEvilP, userEvil, env, List.of(), "");
    ok(e6.isPresent() && e6.get().reason().contains("runIO"), "user header splice: " + e6);
    System.out.println("W274 OK");
  }
}
'''


class PureThSysHeaderSocket(unittest.TestCase):
    def test_java_legs(self):
        cp = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"]
        if not all(p.is_dir() for p in cp):
            self.skipTest("compiler classes absent: run make compiler-build-fast")
        with tempfile.TemporaryDirectory(prefix="w274-") as td:
            src = Path(td) / "W274Check.java"; src.write_text(HARNESS, encoding="utf-8")
            hook = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"
            out = cached_javac([hook, src], classpath=cp)
            java = Path(shutil.which("javac")).parent / "java"
            run = subprocess.run([str(java), "-cp", ":".join([str(out), *[str(p) for p in cp]]),
                                  "ghcjvm.compiler.driver.W274Check", td],
                                 capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout)
            self.assertIn("W274 OK", run.stdout)


if __name__ == "__main__":
    unittest.main()
