#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (hsvars158): native-JVM libHSghc global-store legs triad.
Regression: ``getOrSetLibHSghcFastStringTable`` and the three
``getOrSetLibHSghcGlobal*`` accessors had no production ``RtsCall`` row, so
demanded binds refused as unsupported foreign calls. Positive (+): real
compiled ``HsVarsStore`` bridge — empty GET, first-winner, slot isolation,
16-thread single winner. Negative (-): bad/foreign/freed carriers and a
misspelled symbol refuse with no mutation. No C/FFM/native RTS.
"""
from __future__ import annotations
import glob, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src"
TIMEOUT = 600
SYMS = ["getOrSetLibHSghcFastStringTable", "getOrSetLibHSghcGlobalHasPprDebug",
        "getOrSetLibHSghcGlobalHasNoDebugOutput", "getOrSetLibHSghcGlobalHasNoStateHack"]
PROBE = r"""
import ghcjvm.rts.*;
import java.util.*;
import java.util.concurrent.*;
public class HsVars158Probe {
  static int pass, fail;
  static void ok(String n, boolean b) { if (b) { pass++; System.out.println("ok " + n); }
    else { fail++; System.out.println("FAIL " + n); } }
  static StableTable.StablePtr sp(String r) { return StableTable.RUNTIME.mkPtr(r); }
  static boolean refused(Runnable r, String needle) {
    try { r.run(); return false; }
    catch (IllegalStateException e) { return e.getMessage().contains(needle); } }
  public static void main(String[] a) throws Exception {
    Object nul = Addr.nullAddr();
    ok("positive.empty-get-nulladdr", HsVarsStore.getOrSetLibHSghcFastStringTable(null) == nul
        && HsVarsStore.getOrSetLibHSghcFastStringTable(nul) == nul
        && HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(null) == nul
        && HsVarsStore.getOrSetLibHSghcGlobalHasNoDebugOutput(null) == nul
        && HsVarsStore.getOrSetLibHSghcGlobalHasNoStateHack(null) == nul);
    var fs1 = sp("fs"); var fs2 = sp("fs-loser");
    ok("regression.faststring-first-winner", HsVarsStore.getOrSetLibHSghcFastStringTable(fs1) == fs1
        && HsVarsStore.getOrSetLibHSghcFastStringTable(fs2) == fs1
        && StableTable.RUNTIME.deRef(fs2.id) == "fs-loser");
    var dbg = sp("dbg");
    ok("positive.globalvars-isolation", HsVarsStore.getOrSetLibHSghcGlobalHasPprDebug(dbg) == dbg
        && HsVarsStore.getOrSetLibHSghcFastStringTable(null) == fs1
        && HsVarsStore.getOrSetLibHSghcGlobalHasNoDebugOutput(null) == nul);
    int n = 16; var cands = new ArrayList<StableTable.StablePtr>();
    for (int i = 0; i < n; i++) cands.add(sp("race" + i));
    var pool = Executors.newFixedThreadPool(n); var start = new CountDownLatch(1);
    var futs = new ArrayList<Future<Object>>();
    for (var c : cands) futs.add(pool.submit(() -> { start.await();
      return HsVarsStore.getOrSetLibHSghcGlobalHasNoStateHack(c); }));
    start.countDown(); var results = new HashSet<Object>();
    for (var f : futs) results.add(f.get());
    pool.shutdown();
    Object winner = results.iterator().next();
    ok("positive.concurrent-single-winner", results.size() == 1 && cands.contains(winner)
        && HsVarsStore.getOrSetLibHSghcGlobalHasNoStateHack(null) == winner);
    ok("negative.nonstable-addr-refused", refused(() -> HsVarsStore.getOrSetLibHSghcFastStringTable(Addr.pure(9)),
        "getOrSetLibHSghcFastStringTable non-stable carrier PURE/9"));
    ok("negative.nonstableptr-refused", refused(
        () -> HsVarsStore.getOrSetLibHSghcFastStringTable("x"), "non-StablePtr carrier"));
    var freed = sp("freed"); StableTable.RUNTIME.free(freed.id);
    ok("negative.freed-refused", refused(
        () -> HsVarsStore.getOrSetLibHSghcFastStringTable(freed), "not registered"));
    var foreign = new StableTable().mkPtr("foreign");
    ok("negative.foreign-table-refused", refused(
        () -> HsVarsStore.getOrSetLibHSghcFastStringTable(foreign), "not registered"));
    boolean wrongSym = false;
    try { HsVarsStore.class.getMethod("getOrSetLibHSghcFastStringTabel", Object.class); }
    catch (NoSuchMethodException e) { wrongSym = true; }
    ok("negative.wrong-symbol-refused", wrongSym);
    ok("negative.refusal-no-mutation", HsVarsStore.getOrSetLibHSghcFastStringTable(null) == fs1);
    System.out.println("hsvars158 passed=" + pass + " failed=" + fail);
    if (fail != 0) System.exit(1);
  }
}
"""


def find_tool(name: str) -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", name)] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd, cwd):
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=TIMEOUT)

class HsVars158Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="hsvars158-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        (cls.work / "HsVars158Probe.java").write_text(PROBE)
        cls.classes = cls.work / "classes"; cls.classes.mkdir()
        p = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                 str(cls.work / "HsVars158Probe.java")], cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
        cls.proc = run([cls.java, "-XX:-UsePerfData", "-XX:ActiveProcessorCount=2",
                        "-Xmx512m", "-Xverify:all", "-cp", str(cls.classes),
                        "HsVars158Probe"], cls.work)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_source_rows_exact_typed_allowlist(self):
        lower = (ROOT / "native-hs/mstg/JvmProductionLower.hs").read_text()
        rows = re.findall(r'RtsCall "ccall" "unsafe" "(getOrSetLibHSghc[^"]*)" '
                          r'\[RtsRef "addr" "java/lang/Object"\] '
                          r'\(Just \(RtsRef "addr" "java/lang/Object"\)\) '
                          r'"HsVarsStore" "([^"]*)"', lower)
        self.assertEqual(rows, [(s, s) for s in SYMS])
        self.assertEqual(lower.count('"HsVarsStore"'), 4)
        self.assertIn('"ghcjvm/rts/HsVarsStore"',
                      (SRC / "ghcjvm/rts/Loader.java").read_text(errors="ignore"))
        java = (SRC / "ghcjvm/rts/HsVarsStore.java").read_text()
        for s in SYMS:
            self.assertIn(f"public static Object {s}(Object carrier)", java)

    def test_regression_faststring_first_winner(self):
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.faststring-first-winner", self.out)
        self.assertIn("ok positive.empty-get-nulladdr", self.out)

    def test_positive_isolation_and_concurrent(self):
        for label in ("ok positive.globalvars-isolation",
                      "ok positive.concurrent-single-winner"):
            self.assertIn(label, self.out)
        self.assertIn("hsvars158 passed=10 failed=0", self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_negative_refusals_fail_closed(self):
        for label in ("ok negative.nonstable-addr-refused", "ok negative.nonstableptr-refused",
                      "ok negative.freed-refused", "ok negative.foreign-table-refused",
                      "ok negative.wrong-symbol-refused", "ok negative.refusal-no-mutation"):
            self.assertIn(label, self.out)


if __name__ == "__main__":
    unittest.main()
