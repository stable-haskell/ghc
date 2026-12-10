#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w269-03 -package stm/containers/unix/directory/process.

Regression: in $jvmDirect workers `unlink` (eager-supported) was absent
from W257_DEOPT_DIRPROC and fell through to the generic user-foreign
path; stm/unix/directory/process closure units had no stale-doc canary,
so stale documents suppressed rebuild and `-package` tests refused.
Positive (+): all five units map/resolve in the closure with canaries
and specs; new DirectoryAndProcessOps legs (link/symlink/readlink/
chmod/access/mkfifo/utime/processAlive) round-trip under -Xverify:all.
Negative (-): traversal/missing/bad-mode legs fail closed (-1/null/NPE),
bogus -package names refuse, empty closure dir marks every unit stale.
All JDK/FFM mechanics stay inside DirectoryAndProcessOps (allowlisted).
"""
from __future__ import annotations

import importlib.util
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

BUILD = REPO / ".build" / "jvm"
RTS_SRC = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "DirectoryAndProcessOps.java"
LOWERING = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "JvmDirectWorkerLowering.java"
EXPECTED = {"stm": "stm-2.5.3.1", "containers": "containers-0.8",
            "unix": "unix-2.8.8.0", "directory": "directory-1.3.10.0",
            "process": "process-1.6.29.0"}
DEOPT = {"unlink", "rmdir", "rename", "link", "symlink", "readlink",
         "chmod", "access", "mkfifo", "utime", "__hscore_mkdir",
         "readdir", "opendir", "closedir", "realpath", "getcwd"}


def _closure():
    spec = importlib.util.spec_from_file_location(
        "build_testsuite_closure", REPO / "scripts" / "build_testsuite_closure.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


PROBE_SRC = r"""
import ghcjvm.rts.*;
import java.nio.file.*;
import java.util.*;
public final class DirProcProbe {
  static void ck(boolean b, String m) { if (!b) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Path root = Files.createTempDirectory("w269-");
    String d = root.resolve("d").toString();
    ck(DirectoryAndProcessOps.mkdir(d) == 0, "mkdir");
    String f = root.resolve("d/f").toString();
    Files.writeString(Path.of(f), "x");
    String h = root.resolve("d/h").toString();
    ck(DirectoryAndProcessOps.linkPath(f, h) == 0, "link");
    String s = root.resolve("d/s").toString();
    ck(DirectoryAndProcessOps.symlinkPath("f", s) == 0, "symlink");
    ck("f".equals(DirectoryAndProcessOps.readlinkPath(s)), "readlink");
    ck(DirectoryAndProcessOps.chmodPath(f, 0600) == 0, "chmod");
    ck(DirectoryAndProcessOps.accessPath(f, 4) == 0, "access R_OK");
    ck(DirectoryAndProcessOps.accessPath(f, 1) == -1, "access X_OK denied");
    ck(DirectoryAndProcessOps.utimePath(f, 1000000000000L, 1000000000000L) == 0, "utime");
    String fifo = root.resolve("d/fifo").toString();
    ck(DirectoryAndProcessOps.mkfifoPath(fifo, 0600) == 0, "mkfifo");
    ck(Files.exists(Path.of(fifo)), "fifo exists");
    String java = System.getProperty("java.home") + "/bin/java";
    long p = DirectoryAndProcessOps.spawnProcess(new String[]{java, "-version"}, null);
    ck(p > 0 && DirectoryAndProcessOps.waitForProcessExitCode(p) == 0, "spawn/wait");
    ck(DirectoryAndProcessOps.processAlive(p) == 0, "alive after exit");
    ck(DirectoryAndProcessOps.processAlive(999999L) == -1, "alive unknown -1");
    // Negative: fail closed, never throw (except null programmer error).
    ck(DirectoryAndProcessOps.linkPath("../x", h) == -1, "link traversal");
    ck(DirectoryAndProcessOps.symlinkPath("../x", s + "2") == -1, "symlink traversal target");
    ck(DirectoryAndProcessOps.readlinkPath(f) == null, "readlink non-link null");
    ck(DirectoryAndProcessOps.chmodPath(f, 01000) == -1, "chmod setid-bits refuse");
    ck(DirectoryAndProcessOps.chmodPath(root.resolve("nope").toString(), 0600) == -1, "chmod missing");
    ck(DirectoryAndProcessOps.accessPath(f, 8) == -1, "access unknown bit");
    ck(DirectoryAndProcessOps.accessPath(root.resolve("nope").toString(), 0) == -1, "access missing");
    ck(DirectoryAndProcessOps.utimePath(root.resolve("nope").toString(), 0L, 0L) == -1, "utime missing");
    ck(DirectoryAndProcessOps.mkfifoPath(fifo, 0600) == -1, "mkfifo existing -1");
    ck(DirectoryAndProcessOps.mkfifoPath("../fifo", 0600) == -1, "mkfifo traversal");
    try { DirectoryAndProcessOps.linkPath(null, h); throw new AssertionError("link null NPE"); }
    catch (NullPointerException ok) {}
    System.out.println("PROBE_OK");
  }
}
"""


class W269TriadTests(unittest.TestCase):
    def test_regression_and_positive_closure_and_lowering(self):
        mod = _closure()
        self.assertEqual(mod.PACKAGE_UNIT_IDS, EXPECTED)
        spec_files = {row[0] for row in mod.CLOSURE_SPECS}
        spec_units = {row[1] for row in mod.CLOSURE_SPECS}
        for pkg, unit in EXPECTED.items():
            with self.subTest(pkg=pkg):
                self.assertIn(unit, spec_units)
                self.assertIn(unit, mod.OOT_REQUIRED_CONTENT)
                self.assertIn(unit, mod.OOT_TARBALLS)
                for fn, _marker in mod.OOT_REQUIRED_CONTENT[unit]:
                    self.assertIn(fn, spec_files)
        src = LOWERING.read_text(encoding="utf-8")
        m = re.search(r"W257_DEOPT_DIRPROC\s*=\s*Set\.of\((.*?)\)\s*;", src, re.DOTALL)
        self.assertIsNotNone(m)
        labels = set(re.findall(r'"([^"]+)"', m.group(1)))
        self.assertTrue(DEOPT <= labels, DEOPT - labels)
        self.assertNotIn("creat", labels)  # no RTS leg: stays refused

    def test_negative_stale_and_bogus_package(self):
        mod = _closure()
        with tempfile.TemporaryDirectory() as tmp:
            stale = mod._stale_batch_units(Path(tmp))
        for unit in EXPECTED.values():
            self.assertIn(unit, stale)
        for bogus in ("bogus-pkg-xyz", "containers-0.8", ""):
            self.assertNotIn(bogus, mod.PACKAGE_UNIT_IDS)

    def test_positive_rts_legs_under_verify_all(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            probe = td / "DirProcProbe.java"
            probe.write_text(PROBE_SRC, encoding="utf-8")
            cls = cached_javac([probe, RTS_SRC], [BUILD / "rts"],
                               extra_flags=("-Xlint:all",))
            r = subprocess.run(
                ["java", "-Xverify:all", "-cp", f"{cls}:{BUILD / 'rts'}", "DirProcProbe"],
                cwd=td, capture_output=True, text=True, timeout=60)
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertEqual(r.stdout.strip(), "PROBE_OK")


if __name__ == "__main__":
    unittest.main()
