#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w258-08 IO gaps (``fileStatus`` / seeking /
buffering / EOF / stat fields / ``IOException`` errno mapping).

Covers ``jvm/rts/src/ghcjvm/rts/WithFileIoOps.java`` (handle legs) and
``jvm/rts/src/ghcjvm/rts/DirectoryAndProcessOps.java`` (path legs).
Goldens are transcribed from GHC base semantics (``hSeek`` / ``hTell`` /
``hFileSize`` / ``hIsEOF`` / ``hSetBuffering``) and POSIX errnos -- never
from the implementation. One cached Java probe execution serves every
test; no per-test JVM launch.

* regression: the exact pre-fix defects fail before the fix, pass after:
  ``errnoFor`` mapped a closed channel (null message) to ``EIO`` instead
  of ``EBADF``; failures never published to the ``DeviceErrno`` cell
  (``get()`` stayed ``0`` after ``ENOENT``); ``unlinkPath`` refused a
  dangling symlink though native ``unlink`` removes the link; and the new
  ``seek`` / ``tell`` / ``fileSize`` / ``isEof`` / buffering / ``strerror``
  / ``fileStatus`` legs did not exist (probe does not compile).
* positive (+): seek/tell roundtrip (absolute/relative/from-end),
  ``fileSize``, ``isEof`` false/true, buffering default/set/get/parse,
  ``strerror`` texts, ``DeviceErrno`` preserved on success,
  ``fileStatus`` fields on file/dir/symlink (size, type, mode, times),
  ``unlinkPath`` removes a dangling symlink.
* negative (-): negative seek targets, bad ``SeekMode``/``BufferMode``
  spellings, closed-handle legs, write-only ``isEof``, null buffering
  mode, null/empty/traversal/missing ``fileStatus`` paths, and the
  errno default (unknown ``IOException`` is ``EIO``, never ``EPIPE``).
"""

from __future__ import annotations

import functools
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HANDLE_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "WithFileIoOps.java"
DIR_SRC = (
    ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "DirectoryAndProcessOps.java"
)

ENOENT = 2
EBADF = 9
EINVAL = 22
EIO = 5
EPIPE = 32
ESPIPE = 29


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

    A PATH JDK is preferred, but only after proving it runs (macOS
    ships a stub ``javac`` that fails at launch); otherwise the pinned
    Nix JDK is used. The Nix leg runs only when no working JDK is on
    PATH, so tests inside an active Nix shell never nest evaluations.
    """
    home = os.environ.get("JAVA_HOME", "")
    if home:
        javac, java = Path(home) / "bin" / "javac", Path(home) / "bin" / "java"
        if javac.is_file() and java.is_file() and _runnable([str(javac)]):
            return [str(javac)], [str(java)]
    javac, java = shutil.which("javac"), shutil.which("java")
    if javac and java and _runnable([javac]):
        return [javac], [java]
    nix = shutil.which("nix")
    if nix is None:
        raise unittest.SkipTest("no JDK available")
    prefix = [nix, "develop", "--offline", "--command"]
    if not _runnable(prefix + ["javac"]):
        raise unittest.SkipTest("no JDK available")
    return prefix + ["javac"], prefix + ["java"]


def _build_probe() -> str:
    return """
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import ghcjvm.rts.DeviceErrno;
import ghcjvm.rts.DirectoryAndProcessOps;
import ghcjvm.rts.DirectoryAndProcessOps.FileStatus;
import ghcjvm.rts.WithFileIoOps;
import ghcjvm.rts.WithFileIoOps.BufferMode;
import ghcjvm.rts.WithFileIoOps.Handle;
import ghcjvm.rts.WithFileIoOps.IoError;
import ghcjvm.rts.WithFileIoOps.SeekMode;

public final class PixelProbe258 {
  static int failures = 0;

  static void check(String name, boolean cond, String detail) {
    System.out.println((cond ? "PASS " : "FAIL ") + name + " " + detail);
    if (!cond) {
      failures++;
    }
  }

  static void checkErr(String name, IoError e, int want) {
    check(name, e.errno() == want, "errno=" + e.errno() + " want=" + want);
  }

  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);

    // Regression 1: a channel closed under a live handle is EBADF, not EIO.
    check("errno-closed-channel",
        WithFileIoOps.errnoFor(new java.nio.channels.AsynchronousCloseException()) == 9,
        "errnoFor(async-close)");
    check("errno-closed-message",
        WithFileIoOps.errnoFor(new java.io.IOException("Channel closed")) == 9,
        "errnoFor(channel-closed-msg)");
    check("errno-strerror-shape",
        WithFileIoOps.strerror(2).equals("No such file or directory")
            && WithFileIoOps.strerror(9).equals("Bad file descriptor")
            && WithFileIoOps.strerror(32).equals("Broken pipe")
            && WithFileIoOps.strerror(29).equals("Illegal seek")
            && WithFileIoOps.strerror(999).equals("Unknown error"),
        "strerror table");

    // Regression 2: failures publish to the DeviceErrno cell; success preserves.
    DeviceErrno.set(0);
    try {
      WithFileIoOps.open(dir.resolve("no-such-file.txt").toString(), "ReadMode", false, false);
      check("errno-published", false, "no-throw");
    } catch (IoError e) {
      checkErr("errno-published-open", e, 2);
      check("errno-published", DeviceErrno.get() == 2, "cell=" + DeviceErrno.get());
      check("errno-report-shape",
          e.toReport().contains("errno=2)") && e.toReport().contains("No such file or directory"),
          e.toReport());
    }
    Path keep = dir.resolve("keep.txt");
    WithFileIoOps.withFile(keep.toString(), "WriteMode", (h) -> {
      WithFileIoOps.writeAllText(h, "k");
      return null;
    });
    check("errno-preserved", DeviceErrno.get() == 2, "cell=" + DeviceErrno.get());

    // Regression 3: unlink removes a dangling symlink (native unlink semantics).
    Path tgt = dir.resolve("tgt");
    Files.write(tgt, "x".getBytes(StandardCharsets.UTF_8));
    Path lnk = dir.resolve("lnk");
    Files.createSymbolicLink(lnk, tgt);
    Files.delete(tgt);
    check("unlink-dangling", DirectoryAndProcessOps.unlinkPath(lnk.toString()) == 0
        && !Files.isSymbolicLink(lnk), "rc");

    // Positive 1: seek/tell roundtrip on a binary handle.
    Path fs = dir.resolve("seek.bin");
    byte[] payload = "0123456789".getBytes(StandardCharsets.UTF_8);
    WithFileIoOps.withBinaryFile(fs.toString(), "ReadWriteMode", (h) -> {
      WithFileIoOps.writeAll(h, payload);
      check("seek-size", WithFileIoOps.fileSize(h) == 10, "size=" + WithFileIoOps.fileSize(h));
      WithFileIoOps.seek(h, SeekMode.ABSOLUTE, 4);
      check("seek-abs", WithFileIoOps.tell(h) == 4, "tell=" + WithFileIoOps.tell(h));
      check("seek-read", new String(WithFileIoOps.readAll(h), StandardCharsets.UTF_8).equals("456789"),
          "read");
      check("seek-eof", WithFileIoOps.isEof(h), "eof-at-end");
      WithFileIoOps.seek(h, SeekMode.RELATIVE, -3);
      check("seek-rel", WithFileIoOps.tell(h) == 7, "tell=" + WithFileIoOps.tell(h));
      check("seek-rel-eof", !WithFileIoOps.isEof(h), "not-eof");
      WithFileIoOps.seek(h, SeekMode.FROM_END, -2);
      check("seek-end", WithFileIoOps.tell(h) == 8, "tell=" + WithFileIoOps.tell(h));
      check("seek-end-read", new String(WithFileIoOps.readAll(h), StandardCharsets.UTF_8).equals("89"),
          "read");
      return null;
    });

    // Positive 2: isEof false at start, true at end (fresh read handle).
    WithFileIoOps.withBinaryFile(fs.toString(), "ReadMode", (h) -> {
      check("eof-start", !WithFileIoOps.isEof(h), "not-eof");
      WithFileIoOps.seek(h, SeekMode.FROM_END, 0);
      check("eof-end", WithFileIoOps.isEof(h), "eof");
      return null;
    });

    // Positive 3: buffering default/set/get/parse.
    WithFileIoOps.withFile(fs.toString(), "ReadMode", (h) -> {
      check("buffer-default", WithFileIoOps.getBuffering(h) == BufferMode.BLOCK_BUFFERING,
          String.valueOf(WithFileIoOps.getBuffering(h)));
      WithFileIoOps.setBuffering(h, BufferMode.NO_BUFFERING);
      check("buffer-set", WithFileIoOps.getBuffering(h) == BufferMode.NO_BUFFERING, "no");
      WithFileIoOps.setBuffering(h, BufferMode.LINE_BUFFERING);
      check("buffer-toggle", WithFileIoOps.getBuffering(h) == BufferMode.LINE_BUFFERING, "line");
      return null;
    });
    check("buffer-parse",
        WithFileIoOps.parseBufferMode("NoBuffering") == BufferMode.NO_BUFFERING
            && WithFileIoOps.parseBufferMode("LineBuffering") == BufferMode.LINE_BUFFERING
            && WithFileIoOps.parseBufferMode("BlockBuffering") == BufferMode.BLOCK_BUFFERING
            && WithFileIoOps.parseSeekMode("AbsoluteSeek") == SeekMode.ABSOLUTE
            && WithFileIoOps.parseSeekMode("RelativeSeek") == SeekMode.RELATIVE
            && WithFileIoOps.parseSeekMode("SeekFromEnd") == SeekMode.FROM_END,
        "parse ok");

    // Positive 4: fileStatus fields on a file.
    Path sf = dir.resolve("stat.txt");
    byte[] five = "hello".getBytes(StandardCharsets.UTF_8);
    Files.write(sf, five);
    FileStatus st = DirectoryAndProcessOps.fileStatus(sf.toString());
    check("stat-nonnull", st != null, "null?");
    check("stat-size", st != null && st.size() == 5, "size=" + (st == null ? -1 : st.size()));
    check("stat-regular", st != null && st.isRegularFile() && !st.isDirectory() && !st.isSymlink(),
        "type");
    check("stat-mode", st == null || st.mode() == 0 || (st.mode() & 0100000) != 0,
        st == null ? "null" : Integer.toOctalString(st.mode()));
    check("stat-mtime", st != null && st.modifiedMillis() > 0 && st.accessedMillis() > 0,
        "times");
    check("stat-nlink", st != null && st.linkCount() >= 1, "nlink");

    // Positive 5: fileStatus on a directory and a symlink.
    FileStatus sd = DirectoryAndProcessOps.fileStatus(dir.toString());
    check("stat-dir", sd != null && sd.isDirectory() && !sd.isRegularFile(), "dir?");
    Path sdt = dir.resolve("stat-target.txt");
    Files.write(sdt, "t".getBytes(StandardCharsets.UTF_8));
    Path sdl = dir.resolve("stat-link");
    Files.createSymbolicLink(sdl, sdt);
    FileStatus sl = DirectoryAndProcessOps.fileStatus(sdl.toString());
    check("stat-link", sl != null && sl.isSymlink() && sl.isRegularFile() && sl.size() == 1,
        "link?");
    check("stat-unlink-live", DirectoryAndProcessOps.unlinkPath(sdl.toString()) == 0
        && Files.exists(sdt) && !Files.isSymbolicLink(sdl), "live-unlink");

    // Negative 1: seek refusals.
    WithFileIoOps.withBinaryFile(fs.toString(), "ReadMode", (h) -> {
      try {
        WithFileIoOps.seek(h, SeekMode.ABSOLUTE, -1);
        check("seek-negative", false, "no-throw");
      } catch (IoError e) {
        checkErr("seek-negative", e, 22);
      }
      try {
        WithFileIoOps.seek(h, null, 0);
        check("seek-null-mode", false, "no-throw");
      } catch (IoError e) {
        checkErr("seek-null-mode", e, 22);
      }
      try {
        WithFileIoOps.parseSeekMode("Sideways");
        check("seek-bad-parse", false, "no-throw");
      } catch (IoError e) {
        checkErr("seek-bad-parse", e, 22);
      }
      try {
        WithFileIoOps.parseBufferMode("Huge");
        check("buffer-bad-parse", false, "no-throw");
      } catch (IoError e) {
        checkErr("buffer-bad-parse", e, 22);
      }
      try {
        WithFileIoOps.setBuffering(h, null);
        check("buffer-null", false, "no-throw");
      } catch (IoError e) {
        checkErr("buffer-null", e, 22);
      }
      return null;
    });

    // Negative 2: closed-handle legs report EBADF, never NPE/raw.
    Handle hc = WithFileIoOps.open(fs.toString(), "ReadMode", true, false);
    WithFileIoOps.close(hc);
    String[] closedNames = {"seek", "tell", "size", "eof", "setbuf", "getbuf"};
    for (String leg : closedNames) {
      try {
        switch (leg) {
          case "seek" -> WithFileIoOps.seek(hc, SeekMode.ABSOLUTE, 0);
          case "tell" -> WithFileIoOps.tell(hc);
          case "size" -> WithFileIoOps.fileSize(hc);
          case "eof" -> WithFileIoOps.isEof(hc);
          case "setbuf" -> WithFileIoOps.setBuffering(hc, BufferMode.NO_BUFFERING);
          case "getbuf" -> WithFileIoOps.getBuffering(hc);
          default -> throw new IllegalStateException("bad leg");
        }
        check("closed-" + leg, false, "no-throw");
      } catch (IoError e) {
        checkErr("closed-" + leg, e, 9);
      } catch (Throwable t) {
        check("closed-" + leg, false, "raw=" + t.getClass().getName());
      }
    }

    // Negative 3: isEof on a write-only handle refuses with EBADF.
    WithFileIoOps.withFile(dir.resolve("wonly.txt").toString(), "WriteMode", (h) -> {
      try {
        WithFileIoOps.isEof(h);
        check("eof-writeonly", false, "no-throw");
      } catch (IoError e) {
        checkErr("eof-writeonly", e, 9);
      }
      return null;
    });

    // Negative 4: fileStatus refusals fail closed (null), null refuses loudly.
    check("stat-missing", DirectoryAndProcessOps.fileStatus(dir.resolve("nope").toString()) == null,
        "missing");
    check("stat-empty", DirectoryAndProcessOps.fileStatus("") == null, "empty");
    check("stat-traversal", DirectoryAndProcessOps.fileStatus("../evil-w258") == null,
        "traversal");
    check("stat-traversal-mid", DirectoryAndProcessOps.fileStatus("a/../b") == null,
        "mid-traversal");
    try {
      DirectoryAndProcessOps.fileStatus(null);
      check("stat-null", false, "no-throw");
    } catch (NullPointerException e) {
      check("stat-null", true, "NPE");
    } catch (Throwable t) {
      check("stat-null", false, "wrong=" + t.getClass().getName());
    }

    // Negative 5: unknown IOExceptions default to EIO, never EPIPE.
    check("errno-default-eio",
        WithFileIoOps.errnoFor(new java.io.IOException("boom")) == 5, "default");
    check("errno-epipe-explicit",
        WithFileIoOps.errnoFor(new java.io.IOException("Broken pipe")) == 32, "epipe");
    check("errno-nospc",
        WithFileIoOps.errnoFor(new java.io.IOException("No space left on device")) == 28,
        "enospc");
    check("errno-illegalstate",
        WithFileIoOps.errnoFor(new IllegalStateException("x")) == 9, "ebadf");
    check("errno-illegalarg",
        WithFileIoOps.errnoFor(new IllegalArgumentException("x")) == 22, "einval");

    check("final-count", WithFileIoOps.openHandleCountForTests() == 0,
        "open=" + WithFileIoOps.openHandleCountForTests());
    if (failures > 0) {
      System.out.println("PROBE-FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("PROBE-OK");
  }
}
"""


@functools.lru_cache(maxsize=1)
def _probe_lines() -> dict[str, str]:
    """Compile the RTS files plus a scratch probe; run once, cache output."""
    javac, java = _toolchain()
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="pixel-probe-258-") as tmp:
        src = Path(tmp) / "PixelProbe258.java"
        src.write_text(_build_probe(), encoding="utf-8")
        workdir = Path(tmp) / "work"
        workdir.mkdir()
        build = subprocess.run(
            javac + ["-Xlint:all", "-Werror", "-d", tmp,
                     "--source-path", str(ROOT / "jvm" / "rts" / "src"),
                     str(HANDLE_SRC), str(DIR_SRC), str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError(
                "probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            java + ["-cp", tmp, "PixelProbe258", str(workdir)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError(
                "probe run failed rc=%d: %s%s" % (
                    run.returncode, run.stdout[-2000:], run.stderr[-2000:]))
        for line in run.stdout.splitlines():
            if line.startswith("PASS "):
                _, name, _detail = line.split(" ", 2)
                out[name] = "PASS"
            elif line.startswith("FAIL "):
                _, name, detail = line.split(" ", 2)
                out[name] = "FAIL " + detail
            elif line.strip() in ("PROBE-OK",):
                out[line.strip()] = "ok"
    return out


class PixelRegression(unittest.TestCase):
    """The exact pre-fix defects fail before the fix, pass after."""

    def test_source_files_exist(self) -> None:
        self.assertTrue(HANDLE_SRC.is_file(), "missing WithFileIoOps.java")
        self.assertTrue(DIR_SRC.is_file(), "missing DirectoryAndProcessOps.java")

    def test_spdx_headers_present(self) -> None:
        for src in (HANDLE_SRC, DIR_SRC):
            self.assertIn("SPDX-License-Identifier: Apache-2.0",
                          src.read_text(encoding="utf-8"), "missing SPDX in %s" % src)

    def test_new_handle_signatures_present(self) -> None:
        text = HANDLE_SRC.read_text(encoding="utf-8")
        for name in ("public static void seek(Handle handle, SeekMode whence, long offset)",
                     "public static long tell(Handle handle)",
                     "public static long fileSize(Handle handle)",
                     "public static boolean isEof(Handle handle)",
                     "public static void setBuffering(Handle handle, BufferMode mode)",
                     "public static BufferMode getBuffering(Handle handle)",
                     "public static String strerror(int errno)",
                     "public enum SeekMode",
                     "public enum BufferMode"):
            self.assertIn(name, text, "missing handle leg: %s" % name)

    def test_file_status_signature_present(self) -> None:
        text = DIR_SRC.read_text(encoding="utf-8")
        for name in ("public static FileStatus fileStatus(String path)",
                     "public static final class FileStatus",
                     "public long device()",
                     "public long inode()",
                     "public int mode()",
                     "public long size()",
                     "public boolean isDirectory()"):
            self.assertIn(name, text, "missing stat leg: %s" % name)

    def test_probe_ok(self) -> None:
        self.assertIn("PROBE-OK", _probe_lines(), "probe reported failures: %r"
                      % {k: v for k, v in _probe_lines().items()
                         if v.startswith("FAIL")})

    def test_closed_channel_is_ebadf(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("errno-closed-channel"), "PASS")
        self.assertEqual(out.get("errno-closed-message"), "PASS")
        self.assertEqual(out.get("errno-strerror-shape"), "PASS")

    def test_device_errno_published(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("errno-published-open"), "PASS")
        self.assertEqual(out.get("errno-published"), "PASS")
        self.assertEqual(out.get("errno-report-shape"), "PASS")
        self.assertEqual(out.get("errno-preserved"), "PASS")

    def test_dangling_unlink(self) -> None:
        self.assertEqual(_probe_lines().get("unlink-dangling"), "PASS")


class PixelPositive(unittest.TestCase):
    """Valid inputs across the repaired paths."""

    def test_seek_tell_roundtrip(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("seek-size"), "PASS")
        self.assertEqual(out.get("seek-abs"), "PASS")
        self.assertEqual(out.get("seek-read"), "PASS")
        self.assertEqual(out.get("seek-eof"), "PASS")
        self.assertEqual(out.get("seek-rel"), "PASS")
        self.assertEqual(out.get("seek-rel-eof"), "PASS")
        self.assertEqual(out.get("seek-end"), "PASS")
        self.assertEqual(out.get("seek-end-read"), "PASS")

    def test_eof_fresh_handle(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("eof-start"), "PASS")
        self.assertEqual(out.get("eof-end"), "PASS")

    def test_buffering_modes(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("buffer-default"), "PASS")
        self.assertEqual(out.get("buffer-set"), "PASS")
        self.assertEqual(out.get("buffer-toggle"), "PASS")
        self.assertEqual(out.get("buffer-parse"), "PASS")

    def test_file_status_fields(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("stat-nonnull"), "PASS")
        self.assertEqual(out.get("stat-size"), "PASS")
        self.assertEqual(out.get("stat-regular"), "PASS")
        self.assertEqual(out.get("stat-mode"), "PASS")
        self.assertEqual(out.get("stat-mtime"), "PASS")
        self.assertEqual(out.get("stat-nlink"), "PASS")
        self.assertEqual(out.get("stat-dir"), "PASS")
        self.assertEqual(out.get("stat-link"), "PASS")
        self.assertEqual(out.get("stat-unlink-live"), "PASS")


class PixelNegative(unittest.TestCase):
    """Refusal paths fail closed with structured errors or sentinels."""

    def test_seek_and_buffering_refusals(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("seek-negative"), "PASS")
        self.assertEqual(out.get("seek-null-mode"), "PASS")
        self.assertEqual(out.get("seek-bad-parse"), "PASS")
        self.assertEqual(out.get("buffer-bad-parse"), "PASS")
        self.assertEqual(out.get("buffer-null"), "PASS")

    def test_closed_handle_legs_ebadf(self) -> None:
        out = _probe_lines()
        for leg in ("seek", "tell", "size", "eof", "setbuf", "getbuf"):
            self.assertEqual(out.get("closed-" + leg), "PASS")

    def test_eof_writeonly_refuses(self) -> None:
        self.assertEqual(_probe_lines().get("eof-writeonly"), "PASS")

    def test_file_status_refusals(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("stat-missing"), "PASS")
        self.assertEqual(out.get("stat-empty"), "PASS")
        self.assertEqual(out.get("stat-traversal"), "PASS")
        self.assertEqual(out.get("stat-traversal-mid"), "PASS")
        self.assertEqual(out.get("stat-null"), "PASS")

    def test_errno_mapping_defaults(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("errno-default-eio"), "PASS")
        self.assertEqual(out.get("errno-epipe-explicit"), "PASS")
        self.assertEqual(out.get("errno-nospc"), "PASS")
        self.assertEqual(out.get("errno-illegalstate"), "PASS")
        self.assertEqual(out.get("errno-illegalarg"), "PASS")
        self.assertEqual(out.get("final-count"), "PASS")


if __name__ == "__main__":
    unittest.main()
