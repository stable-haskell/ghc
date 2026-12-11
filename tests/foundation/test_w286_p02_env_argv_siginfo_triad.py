#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-p02): __hscore_environ / putenv / setProgArgv /
__hscore_sizeof_siginfo_t. Regression: pins fail pre-fix (legs absent).
(+): putenv round-trip, deterministic environ walk, virtual argv via FFM
table, siginfo 104/128. (-): malformed/bad shapes refuse, tombstone hides."""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.MemorySegment;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.*;
public final class W286Check {
  static int failures;
  static void check(String n, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + n);
    if (!ok) failures++;
  }
  static Addr subst(String s) { return Addr.staticBytes(s.getBytes(StandardCharsets.UTF_8)); }
  static String dec(Addr a) { return CStringOps.decodeCString(a); }
  static void refused(String n, Runnable r) {
    try { r.run(); check(n, false); }
    catch (IllegalStateException e) { check(n, e.getMessage() != null && e.getMessage().contains("REFUSED")); }
    catch (Throwable t) { check(n + " wrong:" + t, false); }
  }
  static final List<Object> KEPT = new ArrayList<>();
  static Addr guestTable(String... ss) {
    NativeSegment seg = new NativeSegment(Math.max(8L, ss.length * 8L));
    KEPT.add(seg);
    Addr t = seg.addr(0);
    for (int i = 0; i < ss.length; i++) {
      byte[] b = ss[i].getBytes(StandardCharsets.UTF_8);
      NativeSegment es = new NativeSegment(b.length + 1L);
      KEPT.add(es);
      es.segment().asSlice(0, b.length).copyFrom(MemorySegment.ofArray(b));
      NativePointerStoreOps.writeAddrOffAt(t, i * 8L, es.addr(0));
    }
    return t;
  }
  static boolean isNullAddr(Addr e) { return e == null || e.profile() == Addr.Profile.PURE && e.token == 0L; }
  static List<String> walk(Addr table) {
    List<String> out = new ArrayList<>();
    for (int i = 0; i < 100000; i++) {
      Addr e = table.readAddrOff(i);
      if (isNullAddr(e)) break;
      out.add(dec(e));
    }
    return out;
  }
  static List<String> holderEntries(ProgramArgv h) throws Exception {
    Field f = ProgramArgv.class.getDeclaredField("table");
    f.setAccessible(true);
    return walk(((NativeSegment) f.get(h)).addr(0));
  }
  public static void main(String[] args) throws Exception {
    String k = "W286_TRIAD_K";
    check("putenv-eq-value", EnvOps.putenv(subst(k + "=v=1")) == 0
        && "v=1".equals(dec(EnvOps.getenv(subst(k)))));
    check("putenv-empty-value", EnvOps.putenv(subst(k + "=")) == 0
        && !isNullAddr(EnvOps.getenv(subst(k))) && "".equals(dec(EnvOps.getenv(subst(k)))));
    EnvOps.putenv(subst(k + "=final"));
    List<String> env = walk(EnvOps.environ());
    check("environ-contains", env.contains(k + "=final")
        && env.stream().anyMatch(s -> s.startsWith("PATH=")));
    check("environ-repeat-equal", walk(EnvOps.environ()).equals(env));
    Addr tab = guestTable("prog", "-x", "a b");
    ProgramArgv.setProgArgv(3L, tab);
    ProgramArgv v = ProgramArgv.virtualArgv();
    check("regression-setargv-argc", v != null && v.argc() == 3);
    check("setargv-entries", holderEntries(v).equals(List.of("prog", "-x", "a b")));
    check("putenv-noeq-neg", EnvOps.putenv(subst("NOEQUALS")) == -1);
    check("putenv-emptyname-neg", EnvOps.putenv(subst("=v")) == -1);
    refused("putenv-null-neg", () -> EnvOps.putenv(null));
    refused("setargv-neg-neg", () -> ProgramArgv.setProgArgv(-1L, tab));
    refused("setargv-wide-neg", () -> ProgramArgv.setProgArgv(1L << 32, tab));
    refused("setargv-nulltab-neg", () -> ProgramArgv.setProgArgv(2L, null));
    refused("setargv-shorttab-neg", () -> ProgramArgv.setProgArgv(2L, guestTable("only-one")));
    check("setargv-unchanged-neg", holderEntries(ProgramArgv.virtualArgv())
        .equals(List.of("prog", "-x", "a b")));
    EnvOps.unsetenv(subst(k));
    check("environ-tombstone-neg", walk(EnvOps.environ()).stream().noneMatch(s -> s.startsWith(k + "=")));
    check("siginfo-darwin", SignalInstallOps.sizeofSiginfoTFor("Mac OS X", "aarch64") == 104L);
    check("siginfo-linux", SignalInstallOps.sizeofSiginfoTFor("Linux", "x86_64") == 128L);
    String os = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT);
    long want = os.contains("linux") ? 128L : 104L;
    check("siginfo-host", SignalInstallOps.sizeofSiginfoT() == want && want > 0);
    refused("siginfo-windows-neg", () -> SignalInstallOps.sizeofSiginfoTFor("Windows 11", "amd64"));
    refused("siginfo-null-neg", () -> SignalInstallOps.sizeofSiginfoTFor(null, "x"));
    ProgramArgv.setProgArgv(0L, null);
    check("setargv-zero", ProgramArgv.virtualArgv().argc() == 1);
    ProgramArgv.clearVirtualArgvForTests();
    check("setargv-cleared", ProgramArgv.virtualArgv() == null);
    System.out.println(failures == 0 ? "W286-ALL-OK" : "FAILURES=" + failures);
    if (failures != 0) System.exit(1);
  }
}
"""
PINS = (("EnvOps.java", "public static int putenv(Addr assignment)"),
        ("EnvOps.java", "public static Addr environ()"),
        ("ProgramArgv.java", "public static void setProgArgv(long argcLane, Object argv)"),
        ("SignalInstallOps.java", "public static long sizeofSiginfoT()"),
        ("SignalInstallOps.java", "public static long sizeofSiginfoTFor(String osName, String arch)"))
LEGS = ("putenv-eq-value", "putenv-empty-value", "environ-contains", "environ-repeat-equal",
        "regression-setargv-argc", "setargv-entries", "putenv-noeq-neg", "putenv-emptyname-neg", "putenv-null-neg",
        "setargv-neg-neg", "setargv-wide-neg", "setargv-nulltab-neg", "setargv-shorttab-neg", "setargv-unchanged-neg",
        "environ-tombstone-neg", "siginfo-darwin", "siginfo-linux", "siginfo-host", "siginfo-windows-neg", "siginfo-null-neg", "setargv-zero", "setargv-cleared")
def _env() -> dict[str, str]:
    bad = ("TOKEN", "SECRET", "PASSWORD", "PRIVATE", "CREDENTIAL")
    return {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in bad)} | {"LC_ALL": "C"}
class W286P02Triad(unittest.TestCase):
    def test_regression_pins_present(self) -> None:
        for name, pin in PINS:
            self.assertIn(pin, (RTS / name).read_text(encoding="utf-8"), f"{name}: {pin}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_probe_legs(self) -> None:
        src_dir = ROOT / ".build" / "w286-p02-probe" / "ghcjvm" / "rts"
        src_dir.mkdir(parents=True, exist_ok=True)
        src = src_dir / "W286Check.java"
        src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src, RTS / "EnvOps.java", RTS / "ProgramArgv.java",
                                RTS / "SignalInstallOps.java"],
                               extra_flags=("-Xlint:all", "-Werror", "--source-path", str(ROOT / "jvm" / "rts" / "src")))
        java = str(Path(os.environ["JAVA_HOME"]) / "bin" / "java") if os.environ.get("JAVA_HOME") else shutil.which("java")
        if not java: self.skipTest("no java")
        proc = subprocess.run([java, "-cp", str(classes), "ghcjvm.rts.W286Check"], cwd=str(ROOT),
                              env=_env(), stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in LEGS:
            with self.subTest(leg=leg): self.assertIn("ok " + leg, proc.stdout)
        self.assertIn("W286-ALL-OK", proc.stdout)
if __name__ == "__main__": unittest.main()
