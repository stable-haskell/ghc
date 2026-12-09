# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Pixel ``System.Directory``/``System.Process`` RTS shims (w256-05).

Live P0 (Pixel): ``System.Directory`` / ``System.Process`` user closures
died at link time with ``refused: foreign operation ...`` because no
``ghcjvm.rts`` leg backed the directory/process primitives. Fix (owned
paths only): new ``ghcjvm.rts.DirectoryAndProcessOps`` with deterministic,
fail-closed pure-Java legs (``mkdir``/``rmdir``/``renamePath``/
``unlinkPath``/``realpath``/``getcwd``/``opendir``/``readdir``/
``closedir``/``spawnProcess``/``waitForProcessExitCode``/
``terminateProcess``), verified here by compiling a probe against it with
``javac -Xlint:all -Werror`` and running it on the build JVM.

Triad mapping (all legs live in this module):

* regression: the probe below references every entrypoint by exact
  signature. Without the new class the probe does not compile (the
  original link-refused failure mode); with it the probe compiles and
  every assertion passes. The source also carries each required
  signature verbatim (``test_signatures_present``).
* positive (+): mkdir/rename/unlink/rmdir round trip with byte-exact
  file content, ``realpath`` canonicalization, non-null ``getcwd``,
  deterministic name-sorted ``opendir``/``readdir``/``closedir``
  iteration, ``spawnProcess`` of the test JVM's own ``java -version``
  reporting exit code 0, and ``terminateProcess`` stopping a sleeper
  JVM child (no OS shell or binary dependency).
* negative (-): null legs refuse with ``NullPointerException``;
  ``..`` traversal legs fail closed (``-1``/``null``/``INVALID_HANDLE``)
  before any filesystem access; missing paths answer ``-1``/``null``;
  unknown fds answer ``readdir -> null``, ``closedir``/
  ``waitFor``/``terminate -> -1``; empty ``argv`` refuses with ``-1``;
  reads after close answer ``null``. No throw escapes the fail-closed
  legs.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
TARGET = RTS_SRC / "DirectoryAndProcessOps.java"

REQUIRED_SIGNATURES: tuple[str, ...] = (
    "public static int mkdir(String path)",
    "public static int rmdir(String path)",
    "public static int renamePath(String from, String to)",
    "public static int unlinkPath(String path)",
    "public static String realpath(String path)",
    "public static String getcwd()",
    "public static long opendir(String path)",
    "public static String readdir(long fd)",
    "public static int closedir(long fd)",
    "public static long spawnProcess(String[] argv, String cwd)",
    "public static int waitForProcessExitCode(long handle)",
    "public static int terminateProcess(long handle)",
)

SLEEPER = r"""
public final class PixelW256Sleeper {
  public static void main(String[] argv) throws Exception {
    Thread.sleep(120000L);
  }
}
"""

PROBE = r"""
import ghcjvm.rts.DirectoryAndProcessOps;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public final class PixelW256DirProcessProbe {
  static int failures = 0;

  static void check(boolean cond, String name) {
    System.out.println((cond ? "PASS " : "FAIL ") + name);
    if (!cond) {
      failures++;
    }
  }

  interface Refusal {
    void run();
  }

  static void expectNPE(Refusal r, String name) {
    try {
      r.run();
      check(false, name + " (no refusal)");
    } catch (NullPointerException e) {
      check(true, name);
    } catch (Throwable t) {
      check(false, name + " (wrong: " + t + ")");
    }
  }

  public static void main(String[] argv) throws Exception {
    Path root = Files.createTempDirectory("pixel-w256-dirproc-");
    String sub = root.resolve("work").toString();

    // Positive: mkdir / realpath / getcwd.
    check(DirectoryAndProcessOps.mkdir(sub) == 0, "mkdir ok");
    check(DirectoryAndProcessOps.mkdir(sub) == -1, "mkdir existing -1");
    String canon = DirectoryAndProcessOps.realpath(sub);
    check(canon != null && canon.endsWith("work"), "realpath ok");
    check(DirectoryAndProcessOps.getcwd() != null, "getcwd non-null");

    // Positive: deterministic sorted iteration over {c, a, b}.
    Files.write(root.resolve("work").resolve("c"), "c".getBytes(StandardCharsets.UTF_8));
    Files.write(root.resolve("work").resolve("a"), "a".getBytes(StandardCharsets.UTF_8));
    Files.write(root.resolve("work").resolve("b"), "b".getBytes(StandardCharsets.UTF_8));
    long fd = DirectoryAndProcessOps.opendir(sub);
    check(fd > 0, "opendir handle");
    List<String> got = new ArrayList<>();
    for (int i = 0; i < 3; i++) {
      got.add(DirectoryAndProcessOps.readdir(fd));
    }
    check(got.equals(List.of("a", "b", "c")), "readdir sorted");
    check(DirectoryAndProcessOps.readdir(fd) == null, "readdir eof null");
    check(DirectoryAndProcessOps.closedir(fd) == 0, "closedir ok");
    check(DirectoryAndProcessOps.readdir(fd) == null, "readdir after close null");
    check(DirectoryAndProcessOps.closedir(fd) == -1, "closedir twice -1");

    // Positive: rename / unlink / rmdir round trip.
    String a = root.resolve("work").resolve("a").toString();
    String a2 = root.resolve("work").resolve("a2").toString();
    check(DirectoryAndProcessOps.renamePath(a, a2) == 0, "rename ok");
    check(new String(Files.readAllBytes(Path.of(a2)), StandardCharsets.UTF_8).equals("a"),
        "rename content");
    check(DirectoryAndProcessOps.unlinkPath(a2) == 0, "unlink ok");
    check(DirectoryAndProcessOps.rmdir(sub) == -1, "rmdir nonempty -1");
    check(DirectoryAndProcessOps.unlinkPath(
        root.resolve("work").resolve("b").toString()) == 0, "unlink b");
    check(DirectoryAndProcessOps.unlinkPath(
        root.resolve("work").resolve("c").toString()) == 0, "unlink c");
    check(DirectoryAndProcessOps.rmdir(sub) == 0, "rmdir ok");
    check(DirectoryAndProcessOps.rmdir(sub) == -1, "rmdir missing -1");

    // Positive: spawn / wait / terminate (hermetic: the test JVM itself).
    String javaBin =
        System.getProperty("java.home") + "/bin/java";
    String cp = System.getProperty("java.class.path");
    long ver = DirectoryAndProcessOps.spawnProcess(
        new String[]{javaBin, "-version"}, null);
    check(ver > 0, "spawn handle");
    check(DirectoryAndProcessOps.waitForProcessExitCode(ver) == 0,
        "wait exit 0");
    long sleeper = DirectoryAndProcessOps.spawnProcess(
        new String[]{javaBin, "-cp", cp, "PixelW256Sleeper"}, null);
    check(sleeper > 0, "spawn sleeper");
    // Let the sleeper JVM reach main before signalling it.
    Thread.sleep(3000L);
    check(DirectoryAndProcessOps.terminateProcess(sleeper) == 0, "terminate ok");
    int code = DirectoryAndProcessOps.waitForProcessExitCode(sleeper);
    check(code != -1, "wait after terminate known");

    // Negative: null legs refuse with NPE.
    expectNPE(() -> DirectoryAndProcessOps.mkdir(null), "mkdir null");
    expectNPE(() -> DirectoryAndProcessOps.rmdir(null), "rmdir null");
    expectNPE(() -> DirectoryAndProcessOps.renamePath(null, "x"), "rename null from");
    expectNPE(() -> DirectoryAndProcessOps.renamePath("x", null), "rename null to");
    expectNPE(() -> DirectoryAndProcessOps.unlinkPath(null), "unlink null");
    expectNPE(() -> DirectoryAndProcessOps.realpath(null), "realpath null");
    expectNPE(() -> DirectoryAndProcessOps.opendir(null), "opendir null");
    expectNPE(() -> DirectoryAndProcessOps.spawnProcess(null, null), "spawn null argv");
    expectNPE(() -> DirectoryAndProcessOps.spawnProcess(
        new String[]{"/bin/sh", null}, null), "spawn null element");

    // Negative: traversal fails closed before any filesystem access.
    check(DirectoryAndProcessOps.mkdir("../evil-w256") == -1, "mkdir traversal -1");
    check(DirectoryAndProcessOps.rmdir("..") == -1, "rmdir traversal -1");
    check(DirectoryAndProcessOps.renamePath("a/../b", "c") == -1, "rename traversal -1");
    check(DirectoryAndProcessOps.unlinkPath("../x") == -1, "unlink traversal -1");
    check(DirectoryAndProcessOps.realpath("..") == null, "realpath traversal null");
    check(DirectoryAndProcessOps.opendir("a/../b") == -1, "opendir traversal -1");
    check(DirectoryAndProcessOps.spawnProcess(
        new String[]{"/bin/sh", "-c", "exit 0"}, "../evil-cwd") == -1,
        "spawn traversal cwd -1");

    // Negative: missing paths and unknown handles fail closed.
    String missing = root.resolve("nope").toString();
    check(DirectoryAndProcessOps.rmdir(missing) == -1, "rmdir missing -1");
    check(DirectoryAndProcessOps.unlinkPath(missing) == -1, "unlink missing -1");
    check(DirectoryAndProcessOps.renamePath(missing, missing + "2") == -1,
        "rename missing -1");
    check(DirectoryAndProcessOps.realpath(missing) == null, "realpath missing null");
    check(DirectoryAndProcessOps.opendir(missing) == -1, "opendir missing -1");
    check(DirectoryAndProcessOps.spawnProcess(new String[]{}, null) == -1,
        "spawn empty argv -1");
    check(DirectoryAndProcessOps.readdir(999999999L) == null, "readdir bad fd null");
    check(DirectoryAndProcessOps.closedir(999999999L) == -1, "closedir bad fd -1");
    check(DirectoryAndProcessOps.waitForProcessExitCode(999999999L) == -1,
        "wait bad handle -1");
    check(DirectoryAndProcessOps.terminateProcess(999999999L) == -1,
        "terminate bad handle -1");
    // Cross-kind handles refuse: directory fd is not a process and vice versa.
    long fd2 = DirectoryAndProcessOps.opendir(root.toString());
    check(fd2 > 0, "opendir root");
    check(DirectoryAndProcessOps.waitForProcessExitCode(fd2) == -1,
        "wait on dir fd -1");
    check(DirectoryAndProcessOps.terminateProcess(fd2) == -1,
        "terminate on dir fd -1");
    check(DirectoryAndProcessOps.readdir(ver) == null, "readdir on proc null");
    check(DirectoryAndProcessOps.closedir(ver) == -1, "closedir on proc -1");
    check(DirectoryAndProcessOps.closedir(fd2) == 0, "closedir root ok");

    System.out.println(failures == 0 ? "ALL-OK" : "FAILURES=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run(argv: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        argv, cwd=str(cwd), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=300, check=False)


class PixelW256DirProcessRtsTriad(unittest.TestCase):
    """INV-QUAL-007 triad for ``DirectoryAndProcessOps``."""

    def test_signatures_present(self) -> None:
        """Regression half: every link leg exists with its exact shape."""
        self.assertTrue(TARGET.is_file(), "missing %s" % TARGET)
        src = TARGET.read_text(encoding="utf-8")
        self.assertIn("package ghcjvm.rts;", src)
        for sig in REQUIRED_SIGNATURES:
            self.assertIn(sig, src, "missing entrypoint: %s" % sig)

    def test_probe_compile_and_run(self) -> None:
        """Positive (+) and negative (-) halves: live probe, all green."""
        if not TARGET.is_file():
            self.fail("missing %s" % TARGET)
        with tempfile.TemporaryDirectory(
                prefix="pixel-w256-dir-process-") as tmp:
            tmpdir = Path(tmp)
            probe = tmpdir / "PixelW256DirProcessProbe.java"
            probe.write_text(PROBE, encoding="utf-8")
            sleeper = tmpdir / "PixelW256Sleeper.java"
            sleeper.write_text(SLEEPER, encoding="utf-8")
            classes = tmpdir / "classes"
            classes.mkdir()
            home = os.environ.get("JAVA_HOME", "")
            home_javac = Path(home) / "bin" / "javac" if home else None
            home_java = Path(home) / "bin" / "java" if home else None
            if (home_javac and home_java and home_javac.is_file()
                    and home_java.is_file()):
                javac, java = [str(home_javac)], [str(home_java)]
            elif (shutil.which("javac") and shutil.which("java")
                    and os.environ.get("IN_NIX_SHELL")):
                javac, java = [shutil.which("javac")], [shutil.which("java")]
            elif (ROOT / "flake.nix").is_file() and shutil.which("nix"):
                javac = ["nix", "develop", "--offline", "--command",
                         "javac"]
                java = ["nix", "develop", "--offline", "--command",
                        "java"]
            else:
                javac_bin, java_bin = (shutil.which("javac"),
                                       shutil.which("java"))
                if not javac_bin or not java_bin:
                    raise unittest.SkipTest("no JDK available")
                javac, java = [javac_bin], [java_bin]
            build = _run(
                [*javac, "-Xlint:all", "-Werror", "-d", str(classes),
                 "--source-path", str(ROOT / "jvm" / "rts" / "src"),
                 str(TARGET), str(probe), str(sleeper)],
                cwd=ROOT)
            self.assertEqual(
                build.returncode, 0,
                "probe compile failed: %s" % (build.stderr[-3000:]))
            run = _run(
                [*java, "-cp", str(classes),
                 "PixelW256DirProcessProbe"],
                cwd=ROOT)
            self.assertEqual(
                run.returncode, 0,
                "probe failed:\n%s\n%s"
                % (run.stdout[-3000:], run.stderr[-3000:]))
            self.assertIn("ALL-OK", run.stdout)
            self.assertNotIn("FAIL ", run.stdout)


if __name__ == "__main__":
    unittest.main()
