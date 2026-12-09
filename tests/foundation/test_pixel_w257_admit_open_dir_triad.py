#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w257-02 open/dir admission slice.

Defect: live ``testsuite-pixel`` programs that reach the POSIX
open/dir/RTS-diagnostic foreign imports died at link time with
``refused: foreign operation ...`` because ``Admission`` had no row
for them and ``Codegen`` had no route past ``refuseForeignReached``:

* ``GHC.Internal.System.Posix.Internals`` consts ``o_EXCL``,
  ``o_TRUNC``, ``o_BINARY``, ``const_f_setfd``, ``const_fd_cloexec``
  (the ``WithFileIoOps`` open path consumes them: ``openNewFile`` /
  ``openTempFile`` via ``o_EXCL`` / ``o_BINARY``, ``setCloseOnExec``
  via ``const_f_setfd`` / ``const_fd_cloexec``; values pinned per OS
  by ``ghcjvm.rts.PosixOpenFlags``).
* ``GHC.Internal.System.Posix.Internals::c_unlink`` and
  ``GHC.Internal.System.Environment.ExecutablePath::executablePath14``
  (``realpath``), backed by ``ghcjvm.rts.DirectoryAndProcessOps``.
* ``GHC.Internal.Debug::$wdebugErrLn`` (``debugErrLn``), backed by
  ``ghcjvm.rts.RtsErrorAndMonadOps.debugBelch2`` (stderr, like native
  ``fprintf(stderr, "%s\\n", s)``).

Fix (owned paths only): exact-shape admission rows plus dedicated
``Codegen`` emitters onto the existing public RTS legs (no RTS edits;
``PosixFdOps`` / worker lowerings stay sibling-owned). ``debugLn``
stays refused: it writes to stdout and no stdout ``String`` leg
exists, so routing it to the stderr leg would corrupt byte-identical
stdout (fail closed per INV-FFI-003).

Triad mapping:

* regression: the eight admitted labels had no ``Admission`` row and
  no ``Codegen`` route before the fix (any reachable use refused at
  admission). The source-contract tests below fail on the pre-fix
  tree and pass after.
* positive (+): a cached Java probe exercises every backing RTS leg
  the new emitters target (host-resolved ``PosixOpenFlags``
  constants incl. the Darwin/Linux tables and ``__hscore_``
  spellings, ``unlink`` / ``realpath`` round trips, ``withFile``
  text round trip, ``debugBelch2`` without throwing, thunk helpers,
  GC-hint counters).
* negative (-): truly unsupported C/native symbols stay refused --
  their quoted literals appear nowhere in the allowlist (``debugLn``
  the stdout twin, ``fork`` / ``pipe`` / ``waitpid``, ``creat`` /
  ``chmod`` / ``access`` / ``link`` / ``mkfifo`` / ``utime`` /
  ``umask``, path-stat ``__hscore_stat`` / ``__hscore_lstat`` /
  ``__hscore_st_mtime`` which belong to ``PosixTermOps`` not this
  lane, env/capability/thread limits with no leg in the four
  classes) -- and the probe checks the fail-closed legs (bad
  paths, missing files, traversal, null carriers).

Pinned-shape provenance (frozen GHC 9.14 rev
``2c2ebfa8a18a017f023d3681efc98e6731281abd``; boot-archive JSTG):

* ``(void#) -> int32``: ``__hscore_o_excl`` / ``__hscore_o_trunc`` /
  ``__hscore_o_binary`` / ``__hscore_f_setfd`` (``o_EXCL`` /
  ``o_TRUNC`` / ``o_BINARY`` / ``const_f_setfd``,
  ``GHC.Internal.System.Posix.Internals``; also
  ``GHC.Internal.System.IO::openBinaryTempFile5``,
  ``GHC.Internal.System.Posix.Internals::setCloseOnExec``,
  ``GHC.Internal.Event.Control::newControl1``).
* ``(void#) -> int64``: ``__hscore_fd_cloexec``
  (``const_fd_cloexec``; C ``CLong`` on 64-bit Unix).
* ``(addr, void#) -> int32``: ``unlink``
  (``GHC.Internal.System.Posix.Internals::c_unlink``).
* ``(addr, addr, void#) -> addr``: ``realpath``
  (``GHC.Internal.System.Environment.ExecutablePath::executablePath14``,
  caller ``allocaBytes 1024`` buffer).
* ``(unlifted, void#) -> []``: ``debugErrLn``
  (``GHC.Internal.Debug::$wdebugErrLn``).
"""

from __future__ import annotations

import functools
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS_ROOT = ROOT / "jvm" / "rts" / "src"
RTS_SRC = RTS_ROOT / "ghcjvm" / "rts"
ADMISSION = COMPILER / "Admission.java"
CODEGEN = COMPILER / "Codegen.java"

ADMITTED_LABELS: dict[str, str] = {
    "__hscore_o_excl": "O_EXCL_LABEL",
    "__hscore_o_trunc": "O_TRUNC_LABEL",
    "__hscore_o_binary": "O_BINARY_LABEL",
    "__hscore_f_setfd": "F_SETFD_LABEL",
    "__hscore_fd_cloexec": "FD_CLOEXEC_LABEL",
    "unlink": "DIR_UNLINK_LABEL",
    "realpath": "DIR_REALPATH_LABEL",
    "debugErrLn": "DEBUG_ERR_LN_LABEL",
}

GATE_PREDICATES: tuple[str, ...] = (
    "openDirConst(op)",
    "dirUnlink(op)",
    "dirRealpath(op)",
    "debugErrLn(op)",
)

# Truly unsupported C/native symbols: no leg in the four backing
# classes, so they must stay refused (INV-FFI-003). Quoted literals
# must not appear in either compiler file.
REFUSED_LABELS: tuple[str, ...] = (
    "debugLn",
    "fork",
    "pipe",
    "waitpid",
    "creat",
    "chmod",
    "access",
    "link",
    "mkfifo",
    "utime",
    "umask",
    "getpid",
    "setProgArgv",
    "putenv",
    "__hsbase_unsetenv",
    "__hscore_environ",
    "setNumCapabilities",
    "getNumberOfProcessors",
    "rts_enableThreadAllocationLimit",
    "rts_disableThreadAllocationLimit",
    "flushEventLog",
    "__hscore_stat",
    "__hscore_lstat",
    "__hscore_st_mtime",
    "__hscore_sizeof_siginfo_t",
    "kevent",
    "kqueue",
    "poll",
    "memset",
    "cmp_thread",
    "eq_thread",
    "rts_getThreadId",
    "recv",
    "send",
    "get_unique_file_info",
    "closesocket",
    "__hscore_setmode",
    "hs_try_putmvar",
    "_NSGetExecutablePath",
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


def _runnable(cmd: list[str]) -> bool:
    try:
        run = subprocess.run(cmd + ["-version"], env=_env(),
                             stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                             text=True, timeout=60, check=False)
    except (OSError, subprocess.SubprocessError):
        return False
    return run.returncode == 0


def _toolchain() -> tuple[list[str], list[str]]:
    """Working (javac, java) command prefixes.

    A PATH/JAVA_HOME JDK is preferred, but only after it proves it
    runs (macOS ships a stub ``javac`` that fails at launch). The
    pinned Nix JDK is used only when no working JDK is on PATH and
    never from inside an active Nix shell (no nested evaluations).
    """
    home = os.environ.get("JAVA_HOME", "")
    if home:
        javac, java = Path(home) / "bin" / "javac", Path(home) / "bin" / "java"
        if javac.is_file() and java.is_file() and _runnable([str(javac)]):
            return [str(javac)], [str(java)]
    javac, java = shutil.which("javac"), shutil.which("java")
    if javac and java and _runnable([javac]):
        return [javac], [java]
    if os.environ.get("IN_NIX_SHELL"):
        raise unittest.SkipTest("no working JDK on PATH inside Nix shell")
    nix = shutil.which("nix")
    if nix is None:
        raise unittest.SkipTest("no JDK available")
    prefix = [nix, "develop", "--offline", "--command"]
    if not _runnable(prefix + ["javac"]):
        raise unittest.SkipTest("no JDK available")
    return prefix + ["javac"], prefix + ["java"]


PROBE = r"""
import ghcjvm.rts.DirectoryAndProcessOps;
import ghcjvm.rts.PosixOpenFlags;
import ghcjvm.rts.RtsErrorAndMonadOps;
import ghcjvm.rts.WithFileIoOps;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public final class PixelW257OpenDirProbe {
  static int failures = 0;

  static void check(boolean cond, String name) {
    System.out.println((cond ? "PASS " : "FAIL ") + name);
    if (!cond) {
      failures++;
    }
  }

  static void expectIAE(Runnable r, String name) {
    try {
      r.run();
      check(false, name + " (no refusal)");
    } catch (IllegalArgumentException e) {
      check(true, name);
    } catch (Throwable t) {
      check(false, name + " (wrong: " + t + ")");
    }
  }

  static void expectNPE(Runnable r, String name) {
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
    // Positive: access-mode and no-op constants.
    check(PosixOpenFlags.O_RDONLY == 0, "o_rdonly 0");
    check(PosixOpenFlags.O_WRONLY == 1, "o_wronly 1");
    check(PosixOpenFlags.O_RDWR == 2, "o_rdwr 2");
    check(PosixOpenFlags.O_BINARY == 0, "o_binary 0");
    check(PosixOpenFlags.F_GETFD == 1, "f_getfd 1");
    check(PosixOpenFlags.F_SETFD == 2, "f_setfd 2");
    check(PosixOpenFlags.F_GETFL == 3, "f_getfl 3");
    check(PosixOpenFlags.F_SETFL == 4, "f_setfl 4");
    check(PosixOpenFlags.FD_CLOEXEC == 1, "fd_cloexec 1");

    // Positive: host-resolved open flags are nonzero real bits.
    check(PosixOpenFlags.O_EXCL != 0, "o_excl nonzero");
    check(PosixOpenFlags.O_TRUNC != 0, "o_trunc nonzero");
    check(PosixOpenFlags.O_APPEND != 0, "o_append nonzero");
    check(PosixOpenFlags.O_CREAT != 0, "o_creat nonzero");
    check(PosixOpenFlags.O_NOCTTY != 0, "o_noctty nonzero");
    check(PosixOpenFlags.O_NONBLOCK != 0, "o_nonblock nonzero");

    // Positive: pinned Darwin/Linux tables (hermetic, no host mocking).
    check(PosixOpenFlags.constantFor("Mac OS X", "O_EXCL") == 0x800,
        "darwin excl");
    check(PosixOpenFlags.constantFor("Linux", "O_EXCL") == 0x80,
        "linux excl");
    check(PosixOpenFlags.constantFor("Mac OS X", "O_TRUNC") == 0x400,
        "darwin trunc");
    check(PosixOpenFlags.constantFor("Linux", "O_TRUNC") == 0x200,
        "linux trunc");
    check(PosixOpenFlags.constantFor("Mac OS X", "O_APPEND") == 8,
        "darwin append");
    check(PosixOpenFlags.constantFor("Linux", "O_APPEND") == 0x400,
        "linux append");
    check(PosixOpenFlags.constantFor("Mac OS X", "O_CREAT") == 0x200,
        "darwin creat");
    check(PosixOpenFlags.constantFor("Linux", "O_CREAT") == 0x40,
        "linux creat");
    check(PosixOpenFlags.constantFor("Mac OS X", "O_NOCTTY") == 0x20000,
        "darwin noctty");
    check(PosixOpenFlags.constantFor("Linux", "O_NOCTTY") == 0x100,
        "linux noctty");
    check(PosixOpenFlags.constantFor("Mac OS X", "O_NONBLOCK") == 0x4,
        "darwin nonblock");
    check(PosixOpenFlags.constantFor("Linux", "O_NONBLOCK") == 0x800,
        "linux nonblock");
    check(PosixOpenFlags.constantFor("Mac OS X", "SIZEOF_STAT") == 144,
        "darwin sizeof_stat");
    check(PosixOpenFlags.constantFor("Linux", "SIZEOF_STAT") == 144,
        "linux sizeof_stat x86_64");
    check(PosixOpenFlags.constantFor("Linux aarch64", "SIZEOF_STAT") == 128,
        "linux sizeof_stat aarch64");
    check(PosixOpenFlags.constantFor("Mac OS X", "D_NAME") == 21,
        "darwin d_name");
    check(PosixOpenFlags.constantFor("Linux", "D_NAME") == 19,
        "linux d_name");

    // Positive: __hscore_ spellings resolve to the same values.
    check(PosixOpenFlags.lookupConstant("__hscore_o_excl")
        == PosixOpenFlags.O_EXCL, "hscore excl");
    check(PosixOpenFlags.lookupConstant("__hscore_o_trunc")
        == PosixOpenFlags.O_TRUNC, "hscore trunc");
    check(PosixOpenFlags.lookupConstant("__hscore_o_binary") == 0,
        "hscore binary");
    check(PosixOpenFlags.lookupConstant("__hscore_f_setfd") == 2,
        "hscore f_setfd");
    check(PosixOpenFlags.lookupConstant("__hscore_fd_cloexec") == 1,
        "hscore fd_cloexec");

    // Positive: S_ISxxx predicates on synthetic modes.
    check(PosixOpenFlags.s_isreg(0100000), "s_isreg");
    check(PosixOpenFlags.s_isdir(0040000), "s_isdir");
    check(PosixOpenFlags.s_isfifo(0010000), "s_isfifo");
    check(PosixOpenFlags.s_ischr(0020000), "s_ischr");
    check(PosixOpenFlags.s_isblk(0060000), "s_isblk");
    check(PosixOpenFlags.s_issock(0140000), "s_issock");
    check(PosixOpenFlags.s_islnk(0120000), "s_islnk");
    check(!PosixOpenFlags.s_isreg(0), "s_isreg clear");

    // Negative: unknown platforms/symbols fail closed, never zero.
    expectIAE(() -> PosixOpenFlags.constantFor("Windows 11", "O_EXCL"),
        "const bad platform");
    expectIAE(() -> PosixOpenFlags.constantFor("Linux", "__hscore_nope"),
        "const bad symbol");
    expectIAE(() -> PosixOpenFlags.lookupConstant("__hscore_nope"),
        "lookup bad symbol");

    // Positive + negative: unlink/realpath round trip.
    Path root = Files.createTempDirectory("pixel-w257-opendir-");
    String sub = root.resolve("work").toString();
    check(DirectoryAndProcessOps.mkdir(sub) == 0, "mkdir ok");
    Path f = root.resolve("work").resolve("gone.txt");
    Files.write(f, "x".getBytes(StandardCharsets.UTF_8));
    check(DirectoryAndProcessOps.unlinkPath(f.toString()) == 0,
        "unlink ok");
    check(!Files.exists(f), "unlink gone");
    check(DirectoryAndProcessOps.unlinkPath(f.toString()) == -1,
        "unlink missing -1");
    check(DirectoryAndProcessOps.unlinkPath("../evil-w257") == -1,
        "unlink traversal -1");
    String canon = DirectoryAndProcessOps.realpath(sub);
    check(canon != null && canon.endsWith("work"), "realpath ok");
    check(DirectoryAndProcessOps.realpath(
        root.resolve("nope").toString()) == null, "realpath missing null");
    check(DirectoryAndProcessOps.realpath("..") == null,
        "realpath traversal null");
    check(DirectoryAndProcessOps.getcwd() != null, "getcwd non-null");
    Files.write(root.resolve("work").resolve("c"), "c".getBytes(
        StandardCharsets.UTF_8));
    Files.write(root.resolve("work").resolve("a"), "a".getBytes(
        StandardCharsets.UTF_8));
    Files.write(root.resolve("work").resolve("b"), "b".getBytes(
        StandardCharsets.UTF_8));
    long fd = DirectoryAndProcessOps.opendir(sub);
    check(fd > 0, "opendir handle");
    List<String> got = new ArrayList<>();
    for (int i = 0; i < 3; i++) {
      got.add(DirectoryAndProcessOps.readdir(fd));
    }
    check(got.equals(List.of("a", "b", "c")), "readdir sorted");
    check(DirectoryAndProcessOps.closedir(fd) == 0, "closedir ok");
    check(DirectoryAndProcessOps.rmdir(sub) == -1, "rmdir nonempty -1");

    // Positive: withFile text round trip (the open path the shared
    // const rows serve).
    Path tf = root.resolve("text.txt");
    WithFileIoOps.withFile(tf.toString(), "WriteMode", (h) -> {
      WithFileIoOps.writeAllText(h, "a\nb\n");
      return null;
    });
    String text = WithFileIoOps.withFile(tf.toString(), "ReadMode", (h) ->
        WithFileIoOps.readAllText(h));
    check(text.equals("a\nb\n"), "withfile roundtrip");
    check(WithFileIoOps.openHandleCountForTests() == 0, "handles drained");

    // Positive: stderr diagnostic + monad thunk helpers, no throw.
    RtsErrorAndMonadOps.debugBelch2("w257", "probe");
    check(true, "debugbelch2 no-throw");
    check(RtsErrorAndMonadOps.absentSumFieldError().hsTag()
        .equals(RtsErrorAndMonadOps.ERROR_CALL_TAG), "absent tag");
    check(String.valueOf(
        RtsErrorAndMonadOps.absentSumFieldError().hsPayload())
        .contains("absent sum field"), "absent message");
    check(RtsErrorAndMonadOps.ERROR_CALL_TAG.equals("ErrorCall"),
        "errorcall tag");
    Object plain = new Object();
    check(RtsErrorAndMonadOps.thunkIsEvaluated(plain), "thunk evaluated");
    check(RtsErrorAndMonadOps.thunkFastPayload(plain) == plain,
        "thunk payload identity");
    long before = RtsErrorAndMonadOps.gcHintCount();
    RtsErrorAndMonadOps.performGC();
    check(RtsErrorAndMonadOps.gcHintCount() == before + 1, "gc hint");
    long mbefore = RtsErrorAndMonadOps.majorGcHintCount();
    RtsErrorAndMonadOps.performMajorGC();
    check(RtsErrorAndMonadOps.majorGcHintCount() == mbefore + 1,
        "major hint");

    // Negative: null carriers refuse loudly, never silent.
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch2(null, "b"),
        "belch2 null s");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch(null),
        "belch null fmt");
    expectNPE(() -> RtsErrorAndMonadOps.absentSumFieldError(null),
        "absent null field");
    expectNPE(() -> RtsErrorAndMonadOps.thunkIsEvaluated(null),
        "thunk null");
    expectNPE(() -> RtsErrorAndMonadOps.thunkFastPayload(null),
        "payload null");
    expectNPE(() -> DirectoryAndProcessOps.mkdir(null), "mkdir null");
    expectNPE(() -> DirectoryAndProcessOps.opendir(null), "opendir null");

    System.out.println(failures == 0 ? "ALL-OK" : "FAILURES=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
"""


@functools.lru_cache(maxsize=1)
def _probe_lines() -> dict[str, str]:
    """Compile the four RTS files plus a probe; run once, cache output."""
    javac, java = _toolchain()
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="pixel-probe-257-") as tmp:
        src = Path(tmp) / "PixelW257OpenDirProbe.java"
        src.write_text(PROBE, encoding="utf-8")
        build = subprocess.run(
            javac + ["-Xlint:all", "-Werror", "-d", tmp,
                     "--source-path", str(RTS_ROOT),
                     str(RTS_SRC / "PosixOpenFlags.java"),
                     str(RTS_SRC / "DirectoryAndProcessOps.java"),
                     str(RTS_SRC / "RtsErrorAndMonadOps.java"),
                     str(RTS_SRC / "WithFileIoOps.java"),
                     str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError(
                "probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            java + ["-cp", tmp, "PixelW257OpenDirProbe"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError(
                "probe run failed rc=%d: %s%s" % (
                    run.returncode, run.stdout[-2000:], run.stderr[-2000:]))
        for line in run.stdout.splitlines():
            if line.startswith("PASS "):
                out[line[5:]] = "PASS"
            elif line.startswith("FAIL "):
                out[line[5:]] = "FAIL"
            elif line.strip() == "ALL-OK":
                out["ALL-OK"] = "ok"
    return out


def _gate_text() -> str:
    """The foreign-op allowlist disjunction in Admission."""
    text = ADMISSION.read_text(encoding="utf-8")
    start = text.find('case "foreign"')
    if start < 0:
        raise AssertionError("foreign arm missing in Admission")
    return text[start:start + 4000]


class PixelRegression(unittest.TestCase):
    """The exact pre-fix refusals: rows and routes that were missing."""

    def test_source_files_exist(self) -> None:
        for path in (ADMISSION, CODEGEN,
                     RTS_SRC / "PosixOpenFlags.java",
                     RTS_SRC / "WithFileIoOps.java",
                     RTS_SRC / "DirectoryAndProcessOps.java",
                     RTS_SRC / "RtsErrorAndMonadOps.java"):
            self.assertTrue(path.is_file(), "missing %s" % path)

    def test_label_constants_present(self) -> None:
        text = ADMISSION.read_text(encoding="utf-8")
        for literal, const in ADMITTED_LABELS.items():
            self.assertIn('"%s"' % literal, text,
                          "regression: %s has no Admission row" % literal)
            self.assertIn("static final String %s " % const, text,
                          "regression: %s constant missing" % const)

    def test_predicates_join_the_allowlist_gate(self) -> None:
        gate = _gate_text()
        for predicate in GATE_PREDICATES:
            self.assertIn(predicate, gate,
                          "regression: %s is not in the foreign gate"
                          % predicate)
        admitted = set(re.findall(
            r'static final String \w+_LABEL\s*=\s*"([^"]+)"',
            ADMISSION.read_text(encoding="utf-8")))
        for literal in ADMITTED_LABELS:
            self.assertIn(literal, admitted,
                          "regression: %s has no gate row" % literal)

    def test_predicate_shapes_pinned(self) -> None:
        text = ADMISSION.read_text(encoding="utf-8")
        # The CLong close-on-exec bit rides the 64-bit lane; the four
        # CInt consts ride int32 (LP64 Unix).
        self.assertIn("FD_CLOEXEC_LABEL", text)
        self.assertIn("ONE_INT64", text)
        self.assertIn("ONE_UNLIFTED", text)
        self.assertIn("DEBUG_ERR_LN_LABEL", text)
        self.assertIn("DIR_REALPATH_LABEL", text)
        self.assertIn("ONE_ADDR", text)

    def test_codegen_dispatches_all_eight(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        for const in ADMITTED_LABELS.values():
            self.assertIn("Admission.%s" % const, text,
                          "regression: %s has no Codegen dispatch" % const)
        for emitter in ("emitOpenDirConst(op, k, m)",
                        "emitDirUnlink(op, k, m)",
                        "emitDirRealpath(op, k, m)",
                        "emitDebugErrLn(op, k, m)"):
            self.assertIn(emitter, text,
                          "regression: %s emitter missing" % emitter)

    def test_codegen_targets_backing_legs(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn('ClassDesc.of("ghcjvm.rts.PosixOpenFlags")', text)
        self.assertIn(
            'ClassDesc.of("ghcjvm.rts.DirectoryAndProcessOps")', text)
        self.assertIn(
            'ClassDesc.of("ghcjvm.rts.RtsErrorAndMonadOps")', text)
        self.assertIn('"unlinkPath"', text)
        self.assertIn('"realpath"', text)
        self.assertIn('"debugBelch2"', text)
        for field in ("O_EXCL", "O_TRUNC", "O_BINARY", "F_SETFD",
                      "FD_CLOEXEC"):
            self.assertIn('"%s"' % field, text,
                          "regression: PosixOpenFlags.%s not routed" % field)

    def test_withfile_open_path_documented(self) -> None:
        # The shared const rows serve the WithFileIoOps open path
        # (openNewFile/openTempFile/setCloseOnExec); the rationale
        # must stay pinned in the admission seam.
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("WithFileIoOps", text)

    def test_probe_ok(self) -> None:
        self.assertIn("ALL-OK", _probe_lines(),
                      "probe reported failures: %r"
                      % {k: v for k, v in _probe_lines().items()
                         if v.startswith("FAIL")})


class PixelPositive(unittest.TestCase):
    """Valid inputs across the repaired paths (live RTS legs)."""

    def _names(self, *names: str) -> None:
        out = _probe_lines()
        for name in names:
            self.assertEqual(out.get(name), "PASS", "probe check %r: %r"
                             % (name, out))

    def test_open_flag_values(self) -> None:
        self._names("o_rdonly 0", "o_wronly 1", "o_rdwr 2", "o_binary 0",
                    "f_getfd 1", "f_setfd 2", "f_getfl 3", "f_setfl 4",
                    "fd_cloexec 1", "o_excl nonzero", "o_trunc nonzero",
                    "o_append nonzero", "o_creat nonzero",
                    "o_noctty nonzero", "o_nonblock nonzero")

    def test_platform_tables(self) -> None:
        self._names("darwin excl", "linux excl", "darwin trunc",
                    "linux trunc", "darwin append", "linux append",
                    "darwin creat", "linux creat", "darwin noctty",
                    "linux noctty", "darwin nonblock", "linux nonblock",
                    "darwin sizeof_stat", "linux sizeof_stat x86_64",
                    "linux sizeof_stat aarch64", "darwin d_name",
                    "linux d_name", "hscore excl", "hscore trunc",
                    "hscore binary", "hscore f_setfd",
                    "hscore fd_cloexec")

    def test_mode_predicates(self) -> None:
        self._names("s_isreg", "s_isdir", "s_isfifo", "s_ischr",
                    "s_isblk", "s_issock", "s_islnk", "s_isreg clear")

    def test_dir_roundtrip(self) -> None:
        self._names("mkdir ok", "unlink ok", "unlink gone",
                    "realpath ok", "getcwd non-null", "opendir handle",
                    "readdir sorted", "closedir ok", "rmdir nonempty -1")

    def test_withfile_roundtrip(self) -> None:
        self._names("withfile roundtrip", "handles drained")

    def test_rts_diagnostics(self) -> None:
        self._names("debugbelch2 no-throw", "absent tag", "absent message",
                    "errorcall tag", "thunk evaluated",
                    "thunk payload identity", "gc hint", "major hint")


class PixelNegative(unittest.TestCase):
    """Refusal paths fail closed (INV-FFI-003 stays intact)."""

    def _admitted_literals(self) -> set[str]:
        """Every foreign literal with an ``*_LABEL`` gate row."""
        admission = ADMISSION.read_text(encoding="utf-8")
        return set(re.findall(
            r'static final String \w+_LABEL\s*=\s*"([^"]+)"', admission))

    def test_unsupported_labels_stay_refused(self) -> None:
        admitted = self._admitted_literals()
        for literal in REFUSED_LABELS:
            self.assertNotIn(literal, admitted,
                             "negative: %s must stay refused" % literal)
        # The long tail has no legitimate mention anywhere in the
        # compiler files; fork/cmp_thread/eq_thread/rts_getThreadId
        # keep their pre-existing non-gate uses (scheduler-word check,
        # worker intrinsic) and are pinned by the gate-row check above.
        tail = [lit for lit in REFUSED_LABELS
                if lit not in ("fork", "cmp_thread", "eq_thread",
                               "rts_getThreadId")]
        admission = ADMISSION.read_text(encoding="utf-8")
        codegen = CODEGEN.read_text(encoding="utf-8")
        for literal in tail:
            quoted = '"%s"' % literal
            self.assertNotIn(quoted, admission,
                             "negative: %s must stay refused" % literal)
            self.assertNotIn(quoted, codegen,
                             "negative: %s must stay refused" % literal)

    def test_stdout_twin_refused(self) -> None:
        # debugLn (stdout) has no leg; only the stderr twin admits.
        admission = ADMISSION.read_text(encoding="utf-8")
        codegen = CODEGEN.read_text(encoding="utf-8")
        self.assertNotIn('"debugLn"', admission)
        self.assertNotIn('"debugLn"', codegen)
        self.assertNotIn("emitDebugLn(", codegen.replace(
            "emitDebugErrLn(", ""))

    def test_probe_negatives(self) -> None:
        out = _probe_lines()
        for name in ("const bad platform", "const bad symbol",
                     "lookup bad symbol", "unlink missing -1",
                     "unlink traversal -1", "realpath missing null",
                     "realpath traversal null", "belch2 null s",
                     "belch null fmt", "absent null field", "thunk null",
                     "payload null", "mkdir null", "opendir null"):
            self.assertEqual(out.get(name), "PASS", "probe check %r: %r"
                             % (name, out))


if __name__ == "__main__":
    unittest.main()
