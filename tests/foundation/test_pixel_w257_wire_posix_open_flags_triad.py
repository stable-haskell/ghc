#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w257-01 wires Pixel legs into worker lowerings.

``PureWorkerLowering`` and ``JvmDirectWorkerLowering`` route Pixel
foreign calls to the three Goal 0005 RTS support classes that already
live on HEAD:

* ``jvm/rts/src/ghcjvm/rts/PosixOpenFlags.java`` (w255-01): the
  ``__hscore_o_*`` nullary consts, ``__hscore_f_getfd``, the
  ``__hscore_s_isreg`` / ``__hscore_s_isdir`` mode predicates, and the
  ``F_*`` command consts the ``c_fcntl`` downcall threads;
* ``jvm/rts/src/ghcjvm/rts/RtsErrorAndMonadOps.java`` (w255-05): the
  absent-sum panic, the stderr diagnostics, the advisory GC hooks, and
  the MVar try-put leg;
* ``jvm/rts/src/ghcjvm/rts/DirectoryAndProcessOps.java`` (w256-05):
  ``__hscore_mkdir``, ``readdir``, ``opendir``, ``closedir``,
  ``realpath`` and ``getcwd``.

Routing discipline (mirrors the eager path, see the W257-01 notes in
both lowerings):

* ``$pure`` admits only total query legs in value position (consts +
  predicates). Everything effectful, throwing, fiber-coupled, or
  void-sequenced refuses fail-closed (``PIXEL_REFUSED_FOREIGN`` wins
  over every table; ``absentSumFieldError`` Apps deny ``APP_ABSENT_SUM``).
* ``$jvmDirect`` evaluates consts, predicates and the ``c_fcntl``
  read/write shapes inline (``PosixOpenFlags`` static fields/helpers,
  ``PosixFdOps.fcntlRead``/``fcntlWrite`` referenced read-only),
  sequences the advisory ``performGC``/``performMajorGC`` hooks through
  a void ``multi`` case, and deoptimizes every observable-effect or
  raising label (admit the caller, abort before the site) plus the
  ``absentSumFieldError`` App edge (mirrors ``divZeroError``).

Triad mapping (all legs live in this module):

* regression: every W257-01 marker (tables, gates, emitters, deny
  reasons) is present in the working tree now and absent at ``HEAD``
  (failing-first proof: at ``HEAD`` the gates do not exist, so any
  caller fails to link against them); the RTS goldens below are
  transcribed from the system headers, never from the implementation.
* positive (+): the exact admitted shapes gate ``True`` and every RTS
  leg answers its contract; host-resolution consistency holds.
* negative (-): every conv/safety/target/arity/lane/result mutation of
  an admitted shape gates ``False``; unknown/empty/traversal/null
  inputs refuse closed (``IllegalArgumentException`` /
  ``NullPointerException`` / ``-1`` / ``null``); no silent zero.

Portability: one cached full-tree ``javac`` serves every test (no
per-test JVM launch); ``JAVA_HOME`` / ``shutil.which`` are consulted
before any Nix evaluation so tests inside an active Nix shell never
spawn nested ``nix`` (this module never invokes ``nix`` at all).
Heavy compiles hold ``/tmp/jvm-ghc-local-build.lock`` exactly like the
maintainer build. Probe R runs with ``-Dghcjvm.fastRuntime=true`` (the
packaged-runtime fast flag the MVar fast legs require, mirroring
``Apply``).
"""

from __future__ import annotations

import fcntl
import glob
import os
import platform
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PURE = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "PureWorkerLowering.java"
DIRECT = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "JvmDirectWorkerLowering.java"
RTS_SRC = ROOT / "jvm" / "rts" / "src"
COMP_SRC = ROOT / "jvm" / "compiler" / "src"
MAIN_BUILD = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build")
VALIDATOR_JAR = MAIN_BUILD / "jvm" / "ghc-jvm-validator.jar"
BCPROV_JAR = MAIN_BUILD / "deps" / "bcprov-jdk18on-1.83.jar"

# (hscore suffix, short spelling, darwin value, linux value),
# transcribed from Apple <sys/fcntl.h> and asm-generic <linux/fcntl.h>.
INTEGER_ROWS: tuple[tuple[str, str, int, int], ...] = (
    ("o_rdonly", "O_RDONLY", 0x0, 0x0),
    ("o_wronly", "O_WRONLY", 0x1, 0x1),
    ("o_rdwr", "O_RDWR", 0x2, 0x2),
    ("o_binary", "O_BINARY", 0x0, 0x0),
    ("o_append", "O_APPEND", 0x8, 0x400),
    ("o_creat", "O_CREAT", 0x200, 0x40),
    ("o_excl", "O_EXCL", 0x800, 0x80),
    ("o_trunc", "O_TRUNC", 0x400, 0x200),
    ("o_noctty", "O_NOCTTY", 0x20000, 0x100),
    ("o_nonblock", "O_NONBLOCK", 0x4, 0x800),
    ("f_getfd", "F_GETFD", 0x1, 0x1),
    ("f_setfd", "F_SETFD", 0x2, 0x2),
    ("f_getfl", "F_GETFL", 0x3, 0x3),
    ("f_setfl", "F_SETFL", 0x4, 0x4),
    ("fd_cloexec", "FD_CLOEXEC", 0x1, 0x1),
    ("d_name", "D_NAME", 21, 19),
    ("sizeof_stat", "SIZEOF_STAT", 144, 144),
    ("sizeof_termios", "SIZEOF_TERMIOS", 72, 60),
)

# W257-01 const labels (without the __hscore_ prefix) to PosixOpenFlags fields.
CONST_LABELS: tuple[tuple[str, str], ...] = (
    ("__hscore_o_nonblock", "O_NONBLOCK"),
    ("__hscore_o_noctty", "O_NOCTTY"),
    ("__hscore_o_wronly", "O_WRONLY"),
    ("__hscore_o_append", "O_APPEND"),
    ("__hscore_o_rdwr", "O_RDWR"),
    ("__hscore_o_rdonly", "O_RDONLY"),
    ("__hscore_o_creat", "O_CREAT"),
    ("__hscore_o_excl", "O_EXCL"),
    ("__hscore_o_trunc", "O_TRUNC"),
    ("__hscore_o_binary", "O_BINARY"),
    ("__hscore_f_getfd", "F_GETFD"),
)

PRED_LABELS: tuple[tuple[str, str], ...] = (
    ("__hscore_s_isreg", "s_isreg"),
    ("__hscore_s_isdir", "s_isdir"),
)

GC_LABELS: tuple[str, ...] = ("performGC", "performMajorGC")

DEOPT_RTSERR: tuple[str, ...] = (
    "absentSumFieldError", "debugBelch", "debugBelch2", "hsTryPutMVar002C",
)

DEOPT_DIRPROC: tuple[str, ...] = (
    "__hscore_mkdir", "readdir", "opendir", "closedir", "realpath", "getcwd",
)

# Markers every W257-01 edit must contribute (regression half).
PURE_MARKERS: tuple[str, ...] = (
    "W257-01",
    "PIXEL_CONST_FIELDS",
    "PIXEL_PRED_METHODS",
    "PIXEL_REFUSED_FOREIGN",
    "isPixelConstOp",
    "isPixelPredOp",
    "pixelForeign",
    "CD_PIXEL_POSIX",
    "MT_PIXEL_PRED",
    "APP_ABSENT_SUM",
)

DIRECT_MARKERS: tuple[str, ...] = (
    "W257-01",
    "W257_PIXEL_CONST_FIELDS",
    "W257_PIXEL_PRED_METHODS",
    "W257_GC_LABELS",
    "W257_DEOPT_RTSERR",
    "W257_DEOPT_DIRPROC",
    "isW257PixelConstOp",
    "isW257PixelPredOp",
    "isW257FcntlReadOp",
    "isW257FcntlWriteOp",
    "isW257GcOp",
    "isW257DeoptForeignOp",
    "isAbsentSumCall",
    "pixelValueForeign",
    "pixelVoidMulti",
    "pixelDeoptMulti",
    "pixelDeopt",
    "pixelGcCase",
    "pixelDeoptCase",
    "CD_PIXEL_POSIX",
    "CD_PIXEL_RTSERR",
    "CD_PIXEL_FDOPS",
)


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _safe_isfile(path: str | Path) -> bool:
    """Fail-closed existence probe (stays green under stat denial)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


_JDK: tuple[str, str] | None | bool = None


def _jdk() -> tuple[str, str]:
    """Verified (javac, java) pair; never spawns nix (per lane rules)."""
    global _JDK
    if isinstance(_JDK, tuple):
        return _JDK
    if _JDK is not None:
        raise unittest.SkipTest("no JDK available")
    cands: list[tuple[str, str]] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append((str(Path(home) / "bin" / "javac"),
                      str(Path(home) / "bin" / "java")))
    if shutil.which("javac") and shutil.which("java"):
        cands.append((str(shutil.which("javac")), str(shutil.which("java"))))
    try:
        for java in sorted(glob.glob("/nix/store/*-temurin-bin-*/bin/java")):
            if _safe_isfile(java):
                cands.append((str(Path(java).parent / "javac"), java))
    except OSError:
        pass
    for javac, java in cands:
        if not (_safe_isfile(javac) and _safe_isfile(java)):
            continue
        probe = subprocess.run(
            [java, "-version"], env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=120, check=False)
        if probe.returncode == 0:
            _JDK = (javac, java)
            return _JDK
    _JDK = False
    raise unittest.SkipTest("no runnable JDK (need Temurin 25 javac+java)")


def _pre_fix_ref(rel: str) -> str:
    """Pre-slice base ref for this lane (parent of ``w257-01`` commit).

    When running before the slice commits, ``-S CD_PIXEL_FDOPS`` has no
    commit history yet so ``HEAD`` itself is the pre-slice baseline.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P", "-S", "W257-01",
         "--", rel],
        cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=60, check=False,
    )
    if log.returncode == 0:
        for line in log.stdout.splitlines():
            fields = line.strip().split()
            if len(fields) >= 2:
                return fields[1]
    return "HEAD"


def _head_text(path: Path) -> str:
    """Pre-slice baseline bytes of ``path`` (empty when absent)."""
    rel = str(path.relative_to(ROOT))
    ref = _pre_fix_ref(rel)
    proc = subprocess.run(
        ["git", "show", ref + ":" + rel], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        return ""
    return proc.stdout


_BUILD: dict[str, object] = {}


def _classes() -> Path:
    """Full-tree RTS+compiler classes for this worktree, built once.

    Equivalent to the maintainer ``rts-build-fast`` /
    ``compiler-build-fast`` inner loop (pinned Temurin ``javac`` over
    the whole trees, ``bcprov`` + validator on the classpath), held
    under the shared local-build lock. Never invokes ``nix``.
    """
    if "classes" in _BUILD:
        return _BUILD["classes"]  # type: ignore[return-value]
    javac, _ = _jdk()
    tmp = Path(tempfile.mkdtemp(prefix="pixel-w257-classes-"))
    srcs = tmp / "srcs.txt"
    with open(srcs, "w", encoding="utf-8") as fh:
        for base in (RTS_SRC, COMP_SRC):
            for java in sorted(base.rglob("*.java")):
                fh.write(str(java) + "\n")
    out = tmp / "classes"
    out.mkdir()
    cp = os.pathsep.join([str(VALIDATOR_JAR), str(BCPROV_JAR)])
    for jar in (VALIDATOR_JAR, BCPROV_JAR):
        if not _safe_isfile(jar):
            raise unittest.SkipTest("missing build input %s" % jar)
    cmd = [javac, "-nowarn", "-cp", cp, "-d", str(out),
           "@" + str(srcs)]
    with open("/tmp/jvm-ghc-local-build.lock", "w", encoding="utf-8") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        try:
            proc = subprocess.run(
                cmd, cwd=str(ROOT), env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=1200, check=False)
        finally:
            fcntl.flock(lock, fcntl.LOCK_UN)
    if proc.returncode != 0:
        raise AssertionError(
            "worktree javac failed:\n%s" % proc.stderr[-4000:])
    _BUILD["classes"] = out
    return out


def _probe_results() -> dict[str, bool]:
    """Cached ``True`` per probe check (one JVM launch per probe)."""
    if "probes" in _BUILD:
        return _BUILD["probes"]  # type: ignore[return-value]
    javac, java = _jdk()
    classes = _classes()
    tmp = Path(tempfile.mkdtemp(prefix="pixel-w257-probes-"))
    results: dict[str, bool] = {}
    for tag, src, pkg in (("R", PROBE_R, ""), ("W", PROBE_W, "ghcjvm.compiler")):
        name = "PixelProbe257" + tag
        path = tmp / (name + ".java")
        path.write_text(src, encoding="utf-8")
        dest = tmp / ("pc" + tag)
        dest.mkdir()
        cmd = [javac, "-Xlint:all", "-Werror", "-cp", str(classes),
               "-d", str(dest), str(path)]
        with open("/tmp/jvm-ghc-local-build.lock", "w", encoding="utf-8") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            try:
                comp = subprocess.run(
                    cmd, cwd=str(ROOT), env=_env(),
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    text=True, timeout=600, check=False)
            finally:
                fcntl.flock(lock, fcntl.LOCK_UN)
        if comp.returncode != 0:
            raise AssertionError(
                "probe %s javac failed:\n%s" % (name, comp.stderr[-4000:]))
        fqcn = (pkg + "." + name) if pkg else name
        # Probe R exercises the MVar fast try-put leg, whose contract
        # (mirroring Apply) requires the packaged-runtime fast flag;
        # without it the leg reports a fail-closed fast-path miss.
        flag = ["-Dghcjvm.fastRuntime=true"] if tag == "R" else []
        run = subprocess.run(
            [java, *flag, "-cp",
             os.pathsep.join([str(dest), str(classes)]), fqcn],
            cwd=str(tmp), env=_env(),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=600, check=False)
        if run.returncode != 0:
            raise AssertionError(
                "probe %s failed:\n%s\n%s"
                % (name, run.stdout[-4000:], run.stderr[-4000:]))
        for line in run.stdout.splitlines():
            if line.startswith("PASS "):
                results[line[5:]] = True
            elif line.startswith("FAIL "):
                results[line[5:]] = False
    _BUILD["probes"] = results
    return results


def _check(name: str) -> bool:
    """One cached probe assertion (missing line counts as failure)."""
    return _probe_results().get(name, False)


def _probe_r() -> str:
    """RTS behavior probe (default package): every W257-01 RTS leg."""
    head = """
import ghcjvm.rts.*;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public final class PixelProbe257R {
  static int failures = 0;

  static void check(boolean cond, String name) {
    System.out.println((cond ? "PASS " : "FAIL ") + name);
    if (!cond) {
      failures++;
    }
  }

  interface Refusal {
    void run() throws Exception;
  }

  static void expectIAE(Refusal r, String name) {
    try {
      r.run();
      check(false, name + " (no refusal)");
    } catch (IllegalArgumentException e) {
      check(true, name);
    } catch (Throwable t) {
      check(false, name + " (wrong: " + t + ")");
    }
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
"""
    tail = """
    // RtsErrorAndMonadOps: absent-sum panic legs.
    HaskellRuntimeException e = RtsErrorAndMonadOps.absentSumFieldError();
    check("ErrorCall".equals(e.hsTag()), "R:err absent tag");
    check("absent sum field".equals(String.valueOf(e.hsPayload())), "R:err absent message");
    HaskellRuntimeException named = RtsErrorAndMonadOps.absentSumFieldError("FieldX");
    check(String.valueOf(named.hsPayload()).contains("FieldX"), "R:err absent field message");
    expectNPE(() -> RtsErrorAndMonadOps.absentSumFieldError(null), "R:err absent null field");

    // RtsErrorAndMonadOps: stderr diagnostics.
    ByteArrayOutputStream err = new ByteArrayOutputStream();
    PrintStream old = System.err;
    System.setErr(new PrintStream(err, true, StandardCharsets.UTF_8));
    try {
      RtsErrorAndMonadOps.debugBelch("hello %s %d", "world", 42);
      RtsErrorAndMonadOps.debugBelch("bad %q %s", "x");
      RtsErrorAndMonadOps.debugBelch2("ab", "cd");
    } finally {
      System.setErr(old);
    }
    String lines = err.toString(StandardCharsets.UTF_8);
    check(lines.contains("hello world 42\\n"), "R:err belch formatted");
    check(lines.contains("bad %q %s\\n"), "R:err belch literal fallback");
    check(lines.contains("abcd\\n"), "R:err belch2 concat");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch(null), "R:err belch null fmt");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch("x", (Object[]) null), "R:err belch null args");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch2(null, "t"), "R:err belch2 null s");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch2("s", null), "R:err belch2 null t");

    // RtsErrorAndMonadOps: advisory GC hooks (bounded, never throwing).
    long g0 = RtsErrorAndMonadOps.gcHintCount();
    long m0 = RtsErrorAndMonadOps.majorGcHintCount();
    RtsErrorAndMonadOps.performGC();
    RtsErrorAndMonadOps.performMajorGC();
    check(RtsErrorAndMonadOps.gcHintCount() == g0 + 1, "R:err performGC counted");
    check(RtsErrorAndMonadOps.majorGcHintCount() == m0 + 1, "R:err performMajorGC counted");

    // RtsErrorAndMonadOps: MVar try-put leg.
    Fiber f = new Fiber(1_000_000L, 256, false);
    MVar mv = new MVar();
    check(RtsErrorAndMonadOps.hsTryPutMVar002C(f, mv, "v1"), "R:err tryPut empty true");
    check(!RtsErrorAndMonadOps.hsTryPutMVar002C(f, mv, "v2"), "R:err tryPut full false");
    expectNPE(() -> RtsErrorAndMonadOps.hsTryPutMVar002C(null, mv, "v"), "R:err tryPut null fiber");
    expectNPE(() -> RtsErrorAndMonadOps.hsTryPutMVar002C(f, null, "v"), "R:err tryPut null mvar");

    // RtsErrorAndMonadOps: Control.Monad thunk fast helpers.
    Code code =
        new Code() {
          public int run(int label, Fiber fb) {
            return 0;
          }

          public Info info(int label) {
            return null;
          }
        };
    Thunk th = new Thunk(Info.thunk(code, 0, "probe:Thunk"));
    check(!RtsErrorAndMonadOps.thunkIsEvaluated(th), "R:err thunk fresh unevaluated");
    check(RtsErrorAndMonadOps.thunkFastPayload(th) == th, "R:err thunk payload identity");
    check(RtsErrorAndMonadOps.thunkIsEvaluated("plain"), "R:err thunk non-thunk evaluated");
    check("plain".equals(RtsErrorAndMonadOps.thunkFastPayload("plain")), "R:err thunk non-thunk identity");
    expectNPE(() -> RtsErrorAndMonadOps.thunkIsEvaluated(null), "R:err thunk isEvaluated null");
    expectNPE(() -> RtsErrorAndMonadOps.thunkFastPayload(null), "R:err thunk fastPayload null");

    // DirectoryAndProcessOps: file and directory legs on a scratch tree.
    Path tmp = Files.createTempDirectory("w257r");
    String sub = tmp.resolve("sub").toString();
    check(DirectoryAndProcessOps.mkdir(sub) == 0, "R:dir mkdir ok");
    check(DirectoryAndProcessOps.mkdir(sub) == DirectoryAndProcessOps.OP_FAILED, "R:dir mkdir again -1");
    Path f0 = tmp.resolve("f0.txt");
    Files.write(f0, "x".getBytes(StandardCharsets.UTF_8));
    String g0s = tmp.resolve("g0.txt").toString();
    check(DirectoryAndProcessOps.renamePath(f0.toString(), g0s) == 0, "R:dir rename ok");
    check(DirectoryAndProcessOps.unlinkPath(g0s) == 0, "R:dir unlink ok");
    check(DirectoryAndProcessOps.rmdir(sub) == 0, "R:dir rmdir ok");
    check(DirectoryAndProcessOps.realpath(tmp.toString()) != null, "R:dir realpath ok");
    check(DirectoryAndProcessOps.getcwd() != null, "R:dir getcwd ok");
    Files.write(tmp.resolve("a"), "a".getBytes(StandardCharsets.UTF_8));
    Files.write(tmp.resolve("b"), "b".getBytes(StandardCharsets.UTF_8));
    Files.write(tmp.resolve("c"), "c".getBytes(StandardCharsets.UTF_8));
    long h = DirectoryAndProcessOps.opendir(tmp.toString());
    check(h != DirectoryAndProcessOps.INVALID_HANDLE, "R:dir opendir ok");
    List<String> got = new ArrayList<>();
    String entry;
    while ((entry = DirectoryAndProcessOps.readdir(h)) != null) {
      got.add(entry);
    }
    check(got.equals(List.of("a", "b", "c")), "R:dir readdir sorted");
    check(DirectoryAndProcessOps.readdir(h) == null, "R:dir readdir end null");
    check(DirectoryAndProcessOps.closedir(h) == 0, "R:dir closedir ok");
    check(DirectoryAndProcessOps.readdir(h) == null, "R:dir readdir closed null");
    check(DirectoryAndProcessOps.closedir(424242L) == DirectoryAndProcessOps.OP_FAILED,
        "R:dir closedir unknown -1");
    check(DirectoryAndProcessOps.opendir(tmp.resolve("nope").toString())
        == DirectoryAndProcessOps.INVALID_HANDLE, "R:dir opendir missing -1");
    check(DirectoryAndProcessOps.mkdir("../evil-w257") == DirectoryAndProcessOps.OP_FAILED,
        "R:dir mkdir traversal -1");
    check(DirectoryAndProcessOps.rmdir("..") == DirectoryAndProcessOps.OP_FAILED,
        "R:dir rmdir traversal -1");
    check(DirectoryAndProcessOps.renamePath("a/../b", "c") == DirectoryAndProcessOps.OP_FAILED,
        "R:dir rename traversal -1");
    check(DirectoryAndProcessOps.unlinkPath("../x") == DirectoryAndProcessOps.OP_FAILED,
        "R:dir unlink traversal -1");
    check(DirectoryAndProcessOps.realpath("..") == null, "R:dir realpath traversal null");
    check(DirectoryAndProcessOps.opendir("a/../b") == DirectoryAndProcessOps.INVALID_HANDLE,
        "R:dir opendir traversal -1");
    check(DirectoryAndProcessOps.mkdir("") == DirectoryAndProcessOps.OP_FAILED,
        "R:dir mkdir empty -1");
    check(DirectoryAndProcessOps.opendir("") == DirectoryAndProcessOps.INVALID_HANDLE,
        "R:dir opendir empty -1");
    expectNPE(() -> DirectoryAndProcessOps.mkdir(null), "R:dir mkdir null");
    check(DirectoryAndProcessOps.spawnProcess(new String[0], null)
        == DirectoryAndProcessOps.INVALID_HANDLE, "R:dir spawn empty -1");
    check(DirectoryAndProcessOps.spawnProcess(new String[]{"x"}, "../evil-cwd")
        == DirectoryAndProcessOps.INVALID_HANDLE, "R:dir spawn traversal cwd -1");
    Files.deleteIfExists(tmp.resolve("a"));
    Files.deleteIfExists(tmp.resolve("b"));
    Files.deleteIfExists(tmp.resolve("c"));
    Files.deleteIfExists(tmp);

    System.out.println(failures == 0 ? "ALL-OK" : "FAILURES=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
"""
    rows: list[str] = []
    for suffix, short, darwin, linux in INTEGER_ROWS:
        full = "__hscore_" + suffix
        rows.append(
            "    check(PosixOpenFlags.constantFor(\"Darwin\", \"%s\") == %d,"
            " \"R:constFor darwin %s\");" % (full, darwin, full))
        rows.append(
            "    check(PosixOpenFlags.constantFor(\"Linux\", \"%s\") == %d,"
            " \"R:constFor linux %s\");" % (full, linux, full))
        rows.append(
            "    check(PosixOpenFlags.constantFor(\"Mac OS X\", \"%s\") == %d,"
            " \"R:constFor darwin short %s\");" % (short, darwin, short))
        rows.append(
            "    check(PosixOpenFlags.constantFor(\"linux-gnu\", \"%s\") == %d,"
            " \"R:constFor linux short %s\");" % (short, linux, short))
        rows.append(
            "    check(PosixOpenFlags.lookupConstant(\"%s\")"
            " == PosixOpenFlags.constantFor(System.getProperty(\"os.name\", \"\")"
            " + \" \" + System.getProperty(\"os.arch\", \"\"), \"%s\"),"
            " \"R:lookup host %s\");" % (full, full, full))
    rows.append(
        "    check(PosixOpenFlags.constantFor(\"Linux aarch64\", \"sizeof_stat\") == 128,"
        " \"R:constFor linux aarch64 stat\");")
    preds = """
    check(PosixOpenFlags.s_isreg(0100000), "R:pred isreg exact");
    check(PosixOpenFlags.s_isdir(0040000), "R:pred isdir exact");
    check(PosixOpenFlags.s_isfifo(0010000), "R:pred isfifo exact");
    check(PosixOpenFlags.s_ischr(0020000), "R:pred ischr exact");
    check(PosixOpenFlags.s_isblk(0060000), "R:pred isblk exact");
    check(PosixOpenFlags.s_issock(0140000), "R:pred issock exact");
    check(PosixOpenFlags.s_islnk(0120000), "R:pred islnk exact");
    check(PosixOpenFlags.s_isreg(0100000 | 0644), "R:pred isreg permbits");
    check(PosixOpenFlags.s_isdir(0040000 | 0755), "R:pred isdir permbits");
    check(!PosixOpenFlags.s_isreg(0040000), "R:pred isreg dir false");
    check(!PosixOpenFlags.s_isdir(0100000), "R:pred isdir reg false");
    check(!PosixOpenFlags.s_isreg(0), "R:pred isreg zero false");
    expectIAE(() -> PosixOpenFlags.lookupConstant("__hscore_o_sync"), "R:neg lookup unknown hscore-sync");
    expectIAE(() -> PosixOpenFlags.lookupConstant("O_SYNC"), "R:neg lookup unknown short-sync");
    expectIAE(() -> PosixOpenFlags.lookupConstant("__hscore_"), "R:neg lookup bare prefix");
    expectIAE(() -> PosixOpenFlags.lookupConstant(""), "R:neg lookup empty");
    expectIAE(() -> PosixOpenFlags.lookupConstant("__hscore_o_NONBLOCK"), "R:neg lookup case");
    expectIAE(() -> PosixOpenFlags.lookupConstant("__hscore_s_isreg"), "R:neg lookup predicate");
    expectIAE(() -> PosixOpenFlags.lookupConstant("S_ISDIR"), "R:neg lookup predicate short");
    expectIAE(() -> PosixOpenFlags.lookupConstant(null), "R:neg lookup null");
    expectIAE(() -> PosixOpenFlags.constantFor("Windows 11", "__hscore_o_nonblock"),
        "R:neg constFor platform");
    expectIAE(() -> PosixOpenFlags.constantFor(null, "O_RDONLY"), "R:neg constFor null os");
    expectIAE(() -> PosixOpenFlags.constantFor("Linux", null), "R:neg constFor null name");
"""
    return head + "\n".join(rows) + "\n" + preds + tail


PROBE_R = _probe_r()


def _probe_w() -> str:
    """Worker-gate probe (``ghcjvm.compiler`` package): every gate."""
    head = """
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

public final class PixelProbe257W {
  static int failures = 0;

  static void check(boolean cond, String name) {
    System.out.println((cond ? "PASS " : "FAIL ") + name);
    if (!cond) {
      failures++;
    }
  }

  static Ident vid(String key) {
    return new Ident(key, "binding", "main", null, "v", key, null, 0);
  }

  static Ident voidId() {
    return new Ident("GHC.Internal.Prim.void#", "binding", "ghc-internal",
        "GHC.Internal.Prim", "v", "void#", null, -1);
  }

  static Ident funId(String name) {
    return new Ident("Main." + name, "binding", "main", "Main", "v", name, null, 0);
  }

  static Op fop(String label, String conv, String safety) {
    return new Op("foreign", label, "base", conv, safety, "static", Boolean.TRUE);
  }

  static Op fopFunc(String label, String conv, String safety, Boolean func) {
    return new Op("foreign", label, "base", conv, safety, "static", func);
  }

  static Arg voidArg() {
    return new VarArg(voidId());
  }

  static Arg modeArg(String key) {
    return new VarArg(vid(key));
  }

  static Lit numberLit() {
    return new Lit("number", "int", "42", null, null, null, null, null);
  }

  static Lit rubbishLit() {
    return new Lit("rubbish", null, null, null, null, List.of(), null, null);
  }

  static Map<String, Rep> intScope(String key) {
    return Map.of(key, Rep.INT);
  }

  static Object pureInvoke(String method, Class<?>[] sig, Object[] args) {
    try {
      Method m = Class.forName("ghcjvm.compiler.PureWorkerLowering")
          .getDeclaredMethod(method, sig);
      m.setAccessible(true);
      return m.invoke(null, args);
    } catch (Exception e) {
      check(false, "W:pure reflect " + method + " (" + e + ")");
      return null;
    }
  }

  static boolean pureConst(OpE op) {
    Object r = pureInvoke("isPixelConstOp", new Class<?>[]{OpE.class}, new Object[]{op});
    return Boolean.TRUE.equals(r);
  }

  static boolean purePred(OpE op, Map<String, Rep> scope) {
    Object r = pureInvoke("isPixelPredOp", new Class<?>[]{OpE.class, Map.class},
        new Object[]{op, scope});
    return Boolean.TRUE.equals(r);
  }

  static boolean pureRefused(String label) {
    try {
      Field f = Class.forName("ghcjvm.compiler.PureWorkerLowering")
          .getDeclaredField("PIXEL_REFUSED_FOREIGN");
      f.setAccessible(true);
      Object v = f.get(null);
      return v instanceof Set && ((Set<?>) v).contains(label);
    } catch (Exception e) {
      check(false, "W:pure reflect refused (" + e + ")");
      return false;
    }
  }

  public static void main(String[] argv) {
"""
    tail = """
    // Exact admitted const shape, both workers.
    OpE constOk = new OpE(fop("__hscore_o_nonblock", "ccall", "unsafe"),
        List.of(voidArg()), List.of(Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257PixelConstOp(constOk), "W:shape const ok");
    check(pureConst(constOk), "W:pure const ok");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fop("__hscore_o_nonblock", "capi", "unsafe"),
        List.of(voidArg()), List.of(Rep.INT32), null)), "W:shape const capi-no");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fop("__hscore_o_nonblock", "ccall", "safe"),
        List.of(voidArg()), List.of(Rep.INT32), null)), "W:shape const safe-no");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fopFunc("__hscore_o_nonblock", "ccall", "unsafe", Boolean.FALSE),
        List.of(voidArg()), List.of(Rep.INT32), null)), "W:shape const nonfunc-no");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fop("__hscore_o_nonblock", "ccall", "unsafe"),
        List.of(), List.of(Rep.INT32), null)), "W:shape const arity0-no");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fop("__hscore_o_nonblock", "ccall", "unsafe"),
        List.of(modeArg("m")), List.of(Rep.INT32), null)), "W:shape const intarg-no");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fop("__hscore_o_nonblock", "ccall", "unsafe"),
        List.of(voidArg()), List.of(Rep.INT), null)), "W:shape const intres-no");
    check(!JvmDirectWorkerLowering.isW257PixelConstOp(new OpE(
        fop("__hscore_o_nocttyX", "ccall", "unsafe"),
        List.of(voidArg()), List.of(Rep.INT32), null)), "W:shape const label-no");
    OpE constRubbish = new OpE(fop("__hscore_o_creat", "ccall", "unsafe"),
        List.of(new LitArg(rubbishLit())), List.of(Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257PixelConstOp(constRubbish),
        "W:shape const rubbish-token ok");
    check(!pureConst(new OpE(fop("__hscore_o_creat", "ccall", "safe"),
        List.of(voidArg()), List.of(Rep.INT32), null)), "W:pure const safe-no");

    // Exact admitted predicate shape, both workers.
    OpE predOk = new OpE(fop("__hscore_s_isreg", "ccall", "unsafe"),
        List.of(modeArg("m"), voidArg()), List.of(Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257PixelPredOp(predOk, PixelProbe257W::predScope),
        "W:shape pred ok");
    check(purePred(predOk, intScope("m")), "W:pure pred ok");
    check(!JvmDirectWorkerLowering.isW257PixelPredOp(new OpE(
        fop("__hscore_s_isreg", "ccall", "unsafe"),
        List.of(modeArg("m")), List.of(Rep.INT32), null), PixelProbe257W::predScope),
        "W:shape pred notoken-no");
    check(!JvmDirectWorkerLowering.isW257PixelPredOp(new OpE(
        fop("__hscore_s_isreg", "ccall", "unsafe"),
        List.of(modeArg("r"), voidArg()), List.of(Rep.INT32), null),
        PixelProbe257W::predScope), "W:shape pred refmode-no");
    check(!JvmDirectWorkerLowering.isW257PixelPredOp(new OpE(
        fop("__hscore_s_isreg", "ccall", "safe"),
        List.of(modeArg("m"), voidArg()), List.of(Rep.INT32), null),
        PixelProbe257W::predScope), "W:shape pred safe-no");

    // Exact admitted fcntl shapes (read-only reference to PosixFdOps legs).
    OpE readOk = new OpE(fop("c_fcntl", "ccall", "unsafe"),
        List.of(modeArg("a"), modeArg("b"), voidArg()), List.of(Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257FcntlReadOp(readOk, PixelProbe257W::predScope),
        "W:shape fcntl-read ok");
    check(!JvmDirectWorkerLowering.isW257FcntlReadOp(new OpE(
        fop("c_fcntl", "capi", "unsafe"),
        List.of(modeArg("a"), modeArg("b"), voidArg()), List.of(Rep.INT32), null),
        PixelProbe257W::predScope), "W:shape fcntl-read capi-no");
    check(!JvmDirectWorkerLowering.isW257FcntlReadOp(new OpE(
        fop("c_fcntl", "ccall", "unsafe"),
        List.of(modeArg("a"), voidArg()), List.of(Rep.INT32), null),
        PixelProbe257W::predScope), "W:shape fcntl-read arity-no");
    check(!JvmDirectWorkerLowering.isW257FcntlReadOp(new OpE(
        fop("c_fcntl", "ccall", "unsafe"),
        List.of(modeArg("r"), modeArg("b"), voidArg()), List.of(Rep.INT32), null),
        PixelProbe257W::predScope), "W:shape fcntl-read addrmode-no");
    OpE writeOk = new OpE(fop("c_fcntl", "ccall", "unsafe"),
        List.of(modeArg("a"), modeArg("b"), new LitArg(numberLit()), voidArg()),
        List.of(Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257FcntlWriteOp(writeOk, PixelProbe257W::predScope),
        "W:shape fcntl-write ok");
    check(!JvmDirectWorkerLowering.isW257FcntlWriteOp(readOk, PixelProbe257W::predScope),
        "W:shape fcntl-write arity-no");

    // Exact admitted GC-hook shape (void multi edge).
    OpE gcOk = new OpE(fop("performGC", "ccall", "safe"),
        List.of(voidArg()), List.of(), null);
    check(JvmDirectWorkerLowering.isW257GcOp(gcOk), "W:shape gc ok");
    check(!JvmDirectWorkerLowering.isW257GcOp(new OpE(
        fop("performGC", "ccall", "unsafe"),
        List.of(voidArg()), List.of(), null)), "W:shape gc unsafe-no");
    check(!JvmDirectWorkerLowering.isW257GcOp(new OpE(
        fop("performGC", "ccall", "safe"),
        List.of(voidArg()), List.of(Rep.INT32), null)), "W:shape gc result-no");
    check(!JvmDirectWorkerLowering.isW257GcOp(new OpE(
        fop("performGC", "ccall", "safe"),
        List.of(voidArg(), voidArg()), List.of(), null)), "W:shape gc arity-no");

    // Deopt edges: label-only gate plus the value-position single-result rule.
    OpE deoptValue = new OpE(fop("debugBelch2", "ccall", "unsafe"),
        List.of(modeArg("s"), modeArg("t"), voidArg()), List.of(Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257DeoptForeignOp(deoptValue), "W:shape deopt-value ok");
    OpE deoptMulti = new OpE(fop("debugBelch2", "ccall", "unsafe"),
        List.of(modeArg("s"), modeArg("t"), voidArg()),
        List.of(Rep.INT32, Rep.INT32), null);
    check(JvmDirectWorkerLowering.isW257DeoptForeignOp(deoptMulti)
        && deoptMulti.resultReps().size() != 1, "W:shape deopt-multi no-value");

    // PureWorker explicit refusal set.
    check(pureRefused("c_fcntl"), "W:pure refused c_fcntl");
    check(pureRefused("performGC"), "W:pure refused performGC");
    check(pureRefused("getcwd"), "W:pure refused getcwd");
    check(pureRefused("absentSumFieldError"), "W:pure refused absent");

    System.out.println(failures == 0 ? "ALL-OK" : "FAILURES=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }

  static Rep predScope(Arg a) {
    if (a instanceof VarArg va) {
      String k = va.id().key();
      if ("m".equals(k) || "a".equals(k) || "b".equals(k)) {
        return Rep.INT;
      }
      return Rep.LIFTED;
    }
    if (a instanceof LitArg la) {
      return la.lit() != null && "number".equals(la.lit().kind()) ? Rep.INT : null;
    }
    return null;
  }
}
"""
    rows: list[str] = []
    for label, field in CONST_LABELS:
        rows.append(
            "    check(JvmDirectWorkerLowering.isW257PixelConstLabel(\"%s\"),"
            " \"W:label const %s\");" % (label, label))
        rows.append(
            "    check(\"%s\".equals(JvmDirectWorkerLowering.w257PixelConstField(\"%s\")),"
            " \"W:field %s\");" % (field, label, label))
    for label, method in PRED_LABELS:
        rows.append(
            "    check(JvmDirectWorkerLowering.w257PixelPredMethod(\"%s\") != null,"
            " \"W:label pred %s\");" % (label, label))
        rows.append(
            "    check(\"%s\".equals(JvmDirectWorkerLowering.w257PixelPredMethod(\"%s\")),"
            " \"W:method %s\");" % (method, label, label))
    for label in GC_LABELS:
        rows.append(
            "    check(JvmDirectWorkerLowering.isW257GcLabel(\"%s\"),"
            " \"W:label gc %s\");" % (label, label))
    rows.append(
        "    check(!JvmDirectWorkerLowering.isW257GcLabel(\"performBlockingMajorGC\"),"
        " \"W:label gc-blocking false\");")
    for label in DEOPT_RTSERR + DEOPT_DIRPROC:
        rows.append(
            "    check(JvmDirectWorkerLowering.isW257DeoptForeignLabel(\"%s\"),"
            " \"W:label deopt %s\");" % (label, label))
    for label in ("c_fcntl", "performGC", "__hscore_o_nonblock"):
        rows.append(
            "    check(!JvmDirectWorkerLowering.isW257DeoptForeignLabel(\"%s\"),"
            " \"W:label deopt-absent %s\");" % (label, label))
    rows.append(
        "    check(JvmDirectWorkerLowering.isAbsentSumCall(funId(\"absentSumFieldError\")),"
        " \"W:absent true\");")
    rows.append(
        "    check(!JvmDirectWorkerLowering.isAbsentSumCall(funId(\"divZeroError\")),"
        " \"W:absent divZero false\");")
    rows.append(
        "    check(!JvmDirectWorkerLowering.isAbsentSumCall(funId(\"somethingElse\")),"
        " \"W:absent other false\");")
    return head + "\n".join(rows) + "\n" + tail


PROBE_W = _probe_w()


_HOST_SUPPORTED = platform.system() in ("Darwin", "Linux")


def _install_checks(names: list[str]):  # type: ignore[no-untyped-def]
    """Decorator: one ``test_*`` method per cached probe check."""
    def deco(cls: type) -> type:
        seen: set[str] = set()
        for n in names:
            meth = "test_" + re.sub(r"[^0-9A-Za-z]+", "_", n).strip("_").lower()
            if meth in seen:
                raise AssertionError("duplicate check name: %s" % n)
            seen.add(meth)

            def t(self: unittest.TestCase, n: str = n) -> None:
                if n.startswith("R:lookup host") and not _HOST_SUPPORTED:
                    self.skipTest("host is neither Darwin nor Linux")
                self.assertTrue(_check(n), "probe check failed: " + n)

            t.__name__ = meth
            setattr(cls, meth, t)
        return cls
    return deco


def _install_markers(path: Path, markers: tuple[str, ...], tag: str):  # type: ignore[no-untyped-def]
    """Decorator: present-now / absent-at-HEAD regression pair per marker."""
    def deco(cls: type) -> type:
        for m in markers:
            def t_present(self: unittest.TestCase, m: str = m) -> None:
                src = path.read_text(encoding="utf-8")
                self.assertIn(m, src, "missing W257-01 marker: %s" % m)

            t_present.__name__ = "test_present_%s_%s" % (
                tag, re.sub(r"[^0-9A-Za-z]+", "_", m).strip("_").lower())
            setattr(cls, t_present.__name__, t_present)

            def t_absent(self: unittest.TestCase, m: str = m) -> None:
                head = _head_text(path)
                self.assertNotIn(
                    m, head,
                    "marker already at HEAD (no failing-first proof): %s" % m)

            t_absent.__name__ = "test_absent_head_%s_%s" % (
                tag, re.sub(r"[^0-9A-Za-z]+", "_", m).strip("_").lower())
            setattr(cls, t_absent.__name__, t_absent)
        return cls
    return deco


@_install_markers(PURE, PURE_MARKERS, "pure")
@_install_markers(DIRECT, DIRECT_MARKERS, "direct")
class PixelW257RegressionTriad(unittest.TestCase):
    """Regression: W257-01 markers present now, absent at HEAD."""


R_CONST_CHECKS: list[str] = []
for _suffix, _short, _darwin, _linux in INTEGER_ROWS:
    _full = "__hscore_" + _suffix
    R_CONST_CHECKS.extend([
        "R:constFor darwin %s" % _full,
        "R:constFor linux %s" % _full,
        "R:constFor darwin short %s" % _short,
        "R:constFor linux short %s" % _short,
        "R:lookup host %s" % _full,
    ])
R_CONST_CHECKS.append("R:constFor linux aarch64 stat")

R_PRED_NEG_CHECKS: list[str] = [
    "R:pred isreg exact",
    "R:pred isdir exact",
    "R:pred isfifo exact",
    "R:pred ischr exact",
    "R:pred isblk exact",
    "R:pred issock exact",
    "R:pred islnk exact",
    "R:pred isreg permbits",
    "R:pred isdir permbits",
    "R:pred isreg dir false",
    "R:pred isdir reg false",
    "R:pred isreg zero false",
    "R:neg lookup unknown hscore-sync",
    "R:neg lookup unknown short-sync",
    "R:neg lookup bare prefix",
    "R:neg lookup empty",
    "R:neg lookup case",
    "R:neg lookup predicate",
    "R:neg lookup predicate short",
    "R:neg lookup null",
    "R:neg constFor platform",
    "R:neg constFor null os",
    "R:neg constFor null name",
]

R_ERR_CHECKS: list[str] = [
    "R:err absent tag",
    "R:err absent message",
    "R:err absent field message",
    "R:err absent null field",
    "R:err belch formatted",
    "R:err belch literal fallback",
    "R:err belch2 concat",
    "R:err belch null fmt",
    "R:err belch null args",
    "R:err belch2 null s",
    "R:err belch2 null t",
    "R:err performGC counted",
    "R:err performMajorGC counted",
    "R:err tryPut empty true",
    "R:err tryPut full false",
    "R:err tryPut null fiber",
    "R:err tryPut null mvar",
    "R:err thunk fresh unevaluated",
    "R:err thunk payload identity",
    "R:err thunk non-thunk evaluated",
    "R:err thunk non-thunk identity",
    "R:err thunk isEvaluated null",
    "R:err thunk fastPayload null",
]

R_DIR_CHECKS: list[str] = [
    "R:dir mkdir ok",
    "R:dir mkdir again -1",
    "R:dir rename ok",
    "R:dir unlink ok",
    "R:dir rmdir ok",
    "R:dir realpath ok",
    "R:dir getcwd ok",
    "R:dir opendir ok",
    "R:dir readdir sorted",
    "R:dir readdir end null",
    "R:dir closedir ok",
    "R:dir readdir closed null",
    "R:dir closedir unknown -1",
    "R:dir opendir missing -1",
    "R:dir mkdir traversal -1",
    "R:dir rmdir traversal -1",
    "R:dir rename traversal -1",
    "R:dir unlink traversal -1",
    "R:dir realpath traversal null",
    "R:dir opendir traversal -1",
    "R:dir mkdir empty -1",
    "R:dir opendir empty -1",
    "R:dir mkdir null",
    "R:dir spawn empty -1",
    "R:dir spawn traversal cwd -1",
]

W_LABEL_CHECKS: list[str] = []
for _label, _field in CONST_LABELS:
    W_LABEL_CHECKS.append("W:label const %s" % _label)
    W_LABEL_CHECKS.append("W:field %s" % _label)
for _label, _method in PRED_LABELS:
    W_LABEL_CHECKS.append("W:label pred %s" % _label)
    W_LABEL_CHECKS.append("W:method %s" % _label)
for _label in GC_LABELS:
    W_LABEL_CHECKS.append("W:label gc %s" % _label)
W_LABEL_CHECKS.append("W:label gc-blocking false")
for _label in DEOPT_RTSERR + DEOPT_DIRPROC:
    W_LABEL_CHECKS.append("W:label deopt %s" % _label)
for _label in ("c_fcntl", "performGC", "__hscore_o_nonblock"):
    W_LABEL_CHECKS.append("W:label deopt-absent %s" % _label)
W_LABEL_CHECKS.extend([
    "W:absent true",
    "W:absent divZero false",
    "W:absent other false",
])

W_SHAPE_CHECKS: list[str] = [
    "W:shape const ok",
    "W:pure const ok",
    "W:shape const capi-no",
    "W:shape const safe-no",
    "W:shape const nonfunc-no",
    "W:shape const arity0-no",
    "W:shape const intarg-no",
    "W:shape const intres-no",
    "W:shape const label-no",
    "W:shape const rubbish-token ok",
    "W:pure const safe-no",
    "W:shape pred ok",
    "W:pure pred ok",
    "W:shape pred notoken-no",
    "W:shape pred refmode-no",
    "W:shape pred safe-no",
    "W:shape fcntl-read ok",
    "W:shape fcntl-read capi-no",
    "W:shape fcntl-read arity-no",
    "W:shape fcntl-read addrmode-no",
    "W:shape fcntl-write ok",
    "W:shape fcntl-write arity-no",
    "W:shape gc ok",
    "W:shape gc unsafe-no",
    "W:shape gc result-no",
    "W:shape gc arity-no",
    "W:shape deopt-value ok",
    "W:shape deopt-multi no-value",
    "W:pure refused c_fcntl",
    "W:pure refused performGC",
    "W:pure refused getcwd",
    "W:pure refused absent",
]


@_install_checks(R_CONST_CHECKS)
class PixelW257PosixConstsTriad(unittest.TestCase):
    """Positive (+): host-consistent ABI consts on both OS tables."""


@_install_checks(R_PRED_NEG_CHECKS)
class PixelW257PredicatesNegTriad(unittest.TestCase):
    """Positive (+) predicates plus negative (-) lookup refusals."""


@_install_checks(R_ERR_CHECKS)
class PixelW257RtsErrorMonadTriad(unittest.TestCase):
    """Positive (+) and negative (-) RTS error/monad/GC/MVar legs."""


@_install_checks(R_DIR_CHECKS)
class PixelW257DirProcessTriad(unittest.TestCase):
    """Positive (+) and negative (-) directory/process legs."""


@_install_checks(W_LABEL_CHECKS)
class PixelW257WorkerLabelsTriad(unittest.TestCase):
    """Positive (+) label tables plus negative (-) non-member labels."""


@_install_checks(W_SHAPE_CHECKS)
class PixelW257WorkerShapesTriad(unittest.TestCase):
    """Positive (+) admitted shapes plus negative (-) shape mutants."""


if __name__ == "__main__":
    unittest.main()
