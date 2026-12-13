#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Test stack and allocation settings across the packaged JVM grant re-exec.
The caller launches the unmarked image. The replacement JVM must keep the PID
and validated settings, and malformed properties must fail before replacement.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JARMAIN = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
REEXEC = ROOT / "jvm/rts/src/ghcjvm/rts/Reexec.java"
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
PROBE_JAVA = """package ghcjvm.rts;
import java.lang.management.ManagementFactory; import java.nio.file.Path; import java.util.List;
public class Alloc201Probe { public static void main(String[] a) { long grace; int stack;
try { grace = JarMain.resolveAllocLimitGrace(); stack = JarMain.resolveStackLimit(); }
catch (IllegalStateException e) { System.err.println("ghc-jvm: " + e.getMessage()); System.exit(Abi.EXIT_LOAD); return; }
Long carryG = System.getProperty(JarMain.ALLOC_LIMIT_GRACE_PROPERTY) != null ? grace : null;
String rawS = System.getProperty(JarMain.STACK_LIMIT_PROPERTY); Integer carryS = null;
if (rawS != null) for (int i = 0; i < rawS.length(); i++) if (rawS.charAt(i) > ' ') { carryS = stack; break; }
int status = Reexec.ensureGrants(Path.of(a[0]), List.of(a), carryG, carryS);
if (status != Reexec.CONTINUE_IN_PROCESS) System.exit(status);
System.out.println("GRACE=" + JarMain.resolveAllocLimitGrace()); System.out.println("STACK=" + JarMain.resolveStackLimit());
System.out.println("PID=" + ProcessHandle.current().pid());
System.out.println("INPUT=" + String.join(",", ManagementFactory.getRuntimeMXBean().getInputArguments())); } }
"""
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", ""))
    if (jh / "bin/java").is_file(): return jh / "bin"
    found = shutil.which("java"); return Path(found).parent if found else Path("")


class XqReexecLaunchTest(unittest.TestCase):
    """Real JVM packaged (java -jar) launches, no preset re-exec marker."""
    @classmethod
    def setUpClass(cls):
        if not RTS.is_file(): raise unittest.SkipTest(f"missing GHC_JVM_RTS_JAR artifact: {RTS}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="alloc201-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        (cls.cwd / "Alloc201Probe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", str(RTS), "-d", str(cls.cwd), "Alloc201Probe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.probe_jar = cls._jar("probe.jar", "ghcjvm.rts.Alloc201Probe", True); cls.jarmain_jar = cls._jar("jarmain.jar", "ghcjvm.rts.JarMain", False)
        cls.env = {k: v for k, v in os.environ.items() if k not in ("JDK_JAVA_OPTIONS", "JAVA_TOOL_OPTIONS", "_JAVA_OPTIONS")}
    @classmethod
    def _jar(cls, name, main_class, with_probe):
        dst = cls.cwd / name; manifest = f"Manifest-Version: 1.0\r\nMain-Class: {main_class}\r\nEnable-Native-Access: ALL-UNNAMED\r\n\r\n".encode()
        with zipfile.ZipFile(RTS) as zin, zipfile.ZipFile(dst, "w", zipfile.ZIP_DEFLATED) as zout:
            zout.writestr("META-INF/MANIFEST.MF", manifest)
            for item in zin.infolist():
                if item.filename != "META-INF/MANIFEST.MF": zout.writestr(item, zin.read(item.filename))
            if with_probe: zout.write(cls.cwd / "ghcjvm/rts/Alloc201Probe.class", "ghcjvm/rts/Alloc201Probe.class")
        return dst
    def launch(self, jar, *opts):
        self.assertNotIn("-Xrs", opts); self.assertFalse(any("reexec" in o for o in opts))
        proc = subprocess.Popen([str(self.jdk / "java"), *opts, "-jar", str(jar), str(jar)], cwd=self.cwd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, env=self.env)
        try:
            out, err = proc.communicate(timeout=120)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.communicate()
            raise
        return proc.pid, proc.returncode, out, err
    def test_packaged_preflight_order(self):
        src = JARMAIN.read_text(encoding="utf-8")
        call = src.index("allocLimitGrace = resolveAllocLimitGrace();")
        grant = src.index("Reexec.ensureGrants(selfJar, args, carryAllocLimitGrace, carryStackLimit)")  # re-exec regression
        self.assertLess(call, grant); self.assertLess(src.index("stackLimit = resolveStackLimit();"), grant)
        self.assertIn("System.getProperty(ALLOC_LIMIT_GRACE_PROPERTY) != null ? allocLimitGrace : null", src)
        rex = REEXEC.read_text(encoding="utf-8")
        self.assertIn("static int ensureGrants(", rex); self.assertIn("ALLOC_LIMIT_GRACE_FLAG_PREFIX + allocLimitGrace.longValue()", rex)
        self.assertIn("STACK_LIMIT_FLAG_PREFIX + stackLimit.intValue()", rex); self.assertNotIn("public static int ensureGrants(Path selfJar, List<String> args, Long", rex)

    def test_regression_reexec_carries_distinct_checked_values(self):
        for grace, stack in ((307200, 12345), (8192, 999)):
            with self.subTest(grace=grace, stack=stack):
                pid, rc, out, err = self.launch(self.probe_jar, f"-Dghcjvm.rts.allocLimitGrace={grace}", f"-Dghcjvm.rts.stackLimit={stack}")
                self.assertIn("-Xrs", out)
                self.assertEqual(rc, 0, err); self.assertIn(f"GRACE={grace}", out)  # pre-fix: silently 102400
                self.assertIn(f"STACK={stack}", out); self.assertIn(f"PID={pid}", out)  # genuine exec, same PID
                self.assertIn(f"-Dghcjvm.rts.allocLimitGrace={grace}", out); self.assertIn(f"-Dghcjvm.rts.stackLimit={stack}", out)
    def test_positive_unset_reexec_shape_unchanged(self):
        pid, rc, out, err = self.launch(self.probe_jar); self.assertEqual(rc, 0, err)
        self.assertIn("GRACE=102400", out); self.assertIn("STACK=64000000", out); self.assertIn(f"PID={pid}", out)
        self.assertNotIn("allocLimitGrace=", out); self.assertNotIn("stackLimit=", out)  # INPUT line has neither -D
    def test_negative_malformed_refused_before_reexec(self):
        bad = [("-Dghcjvm.rts.allocLimitGrace=garbage", "allocLimitGrace"), ("-Dghcjvm.rts.allocLimitGrace=4095", "allocLimitGrace"), ("-Dghcjvm.rts.stackLimit=0", "stackLimit"), ("-Dghcjvm.rts.stackLimit=x", "stackLimit")]
        for opt, prop in bad:
            for jar in (self.probe_jar, self.jarmain_jar):  # probe mirrors JarMain; JarMain is the real lane
                with self.subTest(opt=opt, jar=jar.name):
                    _pid, rc, out, err = self.launch(jar, opt); self.assertEqual(rc, 5, out + err)  # Abi.EXIT_LOAD pre-reexec
                    self.assertIn("REFUSED", err); self.assertIn(prop, err); self.assertEqual(out, "")
if __name__ == "__main__": unittest.main()
