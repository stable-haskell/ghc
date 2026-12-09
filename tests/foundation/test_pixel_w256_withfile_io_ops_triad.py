#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w256-02 WithFile handle lane.

Covers ``jvm/rts/src/ghcjvm/rts/WithFileIoOps.java``. Goldens are
transcribed from GHC base semantics (``withFile :: FilePath -> IOMode ->
(Handle -> IO r) -> IO r`` bracket cleanup; binary = byte-identical;
text = universal-newline translation) and POSIX errnos -- never from the
implementation. One cached Java probe execution serves every test; no
per-test JVM launch.

* regression: bracket closes on ``use`` failure with the primary
  preserved (the ``rc=3`` defect: a raw uncaught Java exception escaped
  instead of a structured ``IOException``); missing-file open reports a
  catchable ``IOException`` with ``ENOENT``; double close is a silent
  no-op; closed-handle flush/read/write report ``EBADF``.
* positive (+): binary roundtrip is byte-identical (CRLF preserved);
  text write maps ``LF`` to ``CRLF`` on disk and text read maps back;
  ``withFileBlocking`` opens blocking while ``withFile`` opens
  non-blocking; ``setBlocking`` toggles.
* negative (-): null/empty/NUL paths, unknown modes, null ``use``,
  read-on-write-only and write-on-read-only refuse closed with
  ``EINVAL``/``EBADF`` structured ``IOException``s.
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
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "WithFileIoOps.java"

ENOENT = 2
EACCES = 13
EBADF = 9
EINVAL = 22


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
import java.nio.file.Files;
import java.nio.file.Path;
import ghcjvm.rts.WithFileIoOps;
import ghcjvm.rts.WithFileIoOps.Handle;
import ghcjvm.rts.WithFileIoOps.IoError;

public final class PixelProbe256 {
  static int failures = 0;

  static void check(String name, boolean cond, String detail) {
    System.out.println((cond ? "PASS " : "FAIL ") + name + " " + detail);
    if (!cond) {
      failures++;
    }
  }

  static String hex(byte[] bytes) {
    StringBuilder sb = new StringBuilder(bytes.length * 2);
    for (byte b : bytes) {
      sb.append(String.format("%02x", b));
    }
    return sb.toString();
  }

  static final class Marker extends RuntimeException {
    private static final long serialVersionUID = 1L;
    Marker() { super("use-boom"); }
  }

  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);

    // Regression 1: bracket closes on use failure, primary preserved.
    Path f1 = dir.resolve("bracket.txt");
    try {
      WithFileIoOps.withFile(f1.toString(), "WriteMode", (h) -> {
        WithFileIoOps.writeAllText(h, "hello");
        throw new Marker();
      });
      check("bracket-throws", false, "no-throw");
    } catch (Marker m) {
      check("bracket-throws", true, "primary=" + m.getMessage());
      boolean suppressedIoError = false;
      for (Throwable s : m.getSuppressed()) {
        if (s instanceof IoError) {
          suppressedIoError = true;
        }
      }
      check("bracket-suppressed-clean", !suppressedIoError, "ok");
    }
    check("bracket-closed", WithFileIoOps.openHandleCountForTests() == 0,
        "open=" + WithFileIoOps.openHandleCountForTests());
    check("bracket-flushed", Files.readString(f1).equals("hello"),
        hex(Files.readAllBytes(f1)));

    // Regression 2: missing-file open is a structured IOException/ENOENT.
    try {
      WithFileIoOps.open(dir.resolve("no-such-file.txt").toString(), "ReadMode", false, false);
      check("missing-structured", false, "no-throw");
    } catch (IoError e) {
      check("missing-structured", e instanceof java.io.IOException, e.toReport());
      check("missing-errno", e.errno() == 2, "errno=" + e.errno());
      check("missing-op", e.operation().equals("openFile"), e.operation());
      check("missing-type", IoError.ioErrorType().contains("IOError"), IoError.ioErrorType());
    } catch (Throwable t) {
      check("missing-structured", false, "raw=" + t.getClass().getName());
    }

    // Regression 3: double close is a silent no-op.
    Path f3 = dir.resolve("twice.txt");
    Handle h3 = WithFileIoOps.open(f3.toString(), "WriteMode", true, false);
    WithFileIoOps.close(h3);
    try {
      WithFileIoOps.close(h3);
      h3.close();
      check("double-close", true, "noop");
    } catch (Throwable t) {
      check("double-close", false, t.getClass().getName());
    }
    check("double-close-count", WithFileIoOps.openHandleCountForTests() == 0,
        "open=" + WithFileIoOps.openHandleCountForTests());

    // Regression 4: closed-handle legs report EBADF, never NPE.
    try {
      WithFileIoOps.flush(h3);
      check("closed-flush", false, "no-throw");
    } catch (IoError e) {
      check("closed-flush", e.errno() == 9, "errno=" + e.errno());
    } catch (Throwable t) {
      check("closed-flush", false, "raw=" + t.getClass().getName());
    }
    try {
      WithFileIoOps.readAll(h3);
      check("closed-read", false, "no-throw");
    } catch (IoError e) {
      check("closed-read", e.errno() == 9, "errno=" + e.errno());
    } catch (Throwable t) {
      check("closed-read", false, "raw=" + t.getClass().getName());
    }

    // Positive 1: binary roundtrip is byte-identical (CRLF preserved).
    Path fb = dir.resolve("bin.dat");
    byte[] payload = new byte[] {0x00, 0x41, 0x0d, 0x0a, 0x0d, 0x0a, (byte) 0xff};
    WithFileIoOps.withBinaryFile(fb.toString(), "WriteMode", (h) -> {
      check("bin-blocking", !WithFileIoOps.isBlocking(h), "nonblocking");
      WithFileIoOps.writeAll(h, payload);
      return null;
    });
    byte[] disk = Files.readAllBytes(fb);
    check("bin-bytes", java.util.Arrays.equals(disk, payload), hex(disk));
    byte[] back = WithFileIoOps.withBinaryFile(fb.toString(), "ReadMode", (h) -> {
      check("bin-read-blocking", !WithFileIoOps.isBlocking(h), "nonblocking");
      return WithFileIoOps.readAll(h);
    });
    check("bin-roundtrip", java.util.Arrays.equals(back, payload), hex(back));

    // Positive 2: text write maps LF->CRLF; text read maps back to LF.
    Path ft = dir.resolve("text.txt");
    WithFileIoOps.withFile(ft.toString(), "WriteMode", (h) -> {
      check("text-blocking", !WithFileIoOps.isBlocking(h), "nonblocking");
      WithFileIoOps.writeAllText(h, "a\\nb\\n");
      return null;
    });
    check("text-disk", hex(Files.readAllBytes(ft)).equals("610d0a620d0a"),
        hex(Files.readAllBytes(ft)));
    String text = WithFileIoOps.withFile(ft.toString(), "ReadMode", (h) ->
        WithFileIoOps.readAllText(h));
    check("text-roundtrip", text.equals("a\\nb\\n"),
        text.replace("\\n", "<LF>").replace("\\r", "<CR>"));
    // Text read of CRLF/CR bytes yields universal newlines.
    Files.write(fb, new byte[] {0x41, 0x0d, 0x0a, 0x42, 0x0d, 0x43});
    String uni = WithFileIoOps.withFile(fb.toString(), "ReadMode", (h) ->
        WithFileIoOps.readAllText(h));
    check("text-universal", uni.equals("A\\nB\\nC"),
        uni.replace("\\n", "<LF>").replace("\\r", "<CR>"));

    // Positive 3: withFileBlocking opens blocking; setBlocking toggles.
    Path fk = dir.resolve("blocking.txt");
    WithFileIoOps.withFileBlocking(fk.toString(), "WriteMode", (h) -> {
      check("blocking-open", WithFileIoOps.isBlocking(h), "blocking");
      WithFileIoOps.setBlocking(h, false);
      check("blocking-toggle-off", !WithFileIoOps.isBlocking(h), "nonblocking");
      WithFileIoOps.setBlocking(h, true);
      check("blocking-toggle-on", WithFileIoOps.isBlocking(h), "blocking");
      WithFileIoOps.writeAllText(h, "k");
      return null;
    });
    check("blocking-count", WithFileIoOps.openHandleCountForTests() == 0,
        "open=" + WithFileIoOps.openHandleCountForTests());

    // Positive 4: append mode preserves prior content; ReadWrite reads back.
    Path fa = dir.resolve("append.txt");
    WithFileIoOps.withFile(fa.toString(), "WriteMode", (h) -> {
      WithFileIoOps.writeAllText(h, "x\\n");
      return null;
    });
    WithFileIoOps.withFile(fa.toString(), "AppendMode", (h) -> {
      WithFileIoOps.writeAllText(h, "y\\n");
      return null;
    });
    String appended = WithFileIoOps.withFile(fa.toString(), "ReadWriteMode", (h) ->
        WithFileIoOps.readAllText(h));
    check("append-mode", appended.equals("x\\ny\\n"),
        appended.replace("\\n", "<LF>").replace("\\r", "<CR>"));
    check("mode-parse", WithFileIoOps.parseMode("ReadMode") == WithFileIoOps.Mode.READ
        && WithFileIoOps.parseMode("r+") == WithFileIoOps.Mode.READ_WRITE, "ok");

    // Negative 1: bad paths refuse with EINVAL.
    String[] badPaths = {null, "", "a\\0b"};
    for (String bad : badPaths) {
      try {
        WithFileIoOps.open(bad, "ReadMode", false, false);
        check("bad-path", false, String.valueOf(bad));
      } catch (IoError e) {
        check("bad-path", e.errno() == 22, "errno=" + e.errno());
      } catch (Throwable t) {
        check("bad-path", false, "raw=" + t.getClass().getName());
      }
    }
    // Negative 2: unknown modes refuse with EINVAL.
    for (String badMode : new String[] {null, "", "Sideways", "rw"}) {
      try {
        WithFileIoOps.parseMode(badMode);
        check("bad-mode", false, String.valueOf(badMode));
      } catch (IoError e) {
        check("bad-mode", e.errno() == 22, "errno=" + e.errno());
      } catch (Throwable t) {
        check("bad-mode", false, "raw=" + t.getClass().getName());
      }
    }
    // Negative 3: null use never opens a handle.
    int before = WithFileIoOps.openHandleCountForTests();
    try {
      WithFileIoOps.withFile(dir.resolve("nulluse.txt").toString(), "WriteMode", null);
      check("null-use", false, "no-throw");
    } catch (IoError e) {
      check("null-use", e.errno() == 22
          && WithFileIoOps.openHandleCountForTests() == before,
          "errno=" + e.errno());
    } catch (Throwable t) {
      check("null-use", false, "raw=" + t.getClass().getName());
    }
    // Negative 4: direction violations refuse with EBADF.
    Path fw = dir.resolve("dir.txt");
    WithFileIoOps.withFile(fw.toString(), "WriteMode", (h) -> {
      WithFileIoOps.writeAllText(h, "z");
      return null;
    });
    try {
      WithFileIoOps.withFile(fw.toString(), "WriteMode", (h) -> WithFileIoOps.readAll(h));
      check("writeonly-read", false, "no-throw");
    } catch (IoError e) {
      check("writeonly-read", e.errno() == 9, "errno=" + e.errno());
    } catch (Throwable t) {
      check("writeonly-read", false, "raw=" + t.getClass().getName());
    }
    try {
      WithFileIoOps.withFile(fw.toString(), "ReadMode", (h) -> {
        WithFileIoOps.writeAllText(h, "z");
        return null;
      });
      check("readonly-write", false, "no-throw");
    } catch (IoError e) {
      check("readonly-write", e.errno() == 9, "errno=" + e.errno());
    } catch (Throwable t) {
      check("readonly-write", false, "raw=" + t.getClass().getName());
    }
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
    """Compile the RTS file plus a scratch probe; run once, cache output."""
    javac, java = _toolchain()
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="pixel-probe-256-") as tmp:
        src = Path(tmp) / "PixelProbe256.java"
        src.write_text(_build_probe(), encoding="utf-8")
        workdir = Path(tmp) / "work"
        workdir.mkdir()
        build = subprocess.run(
            javac + ["-Xlint:all", "-d", tmp, str(SRC), str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError(
                "probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            java + ["-cp", tmp, "PixelProbe256", str(workdir)],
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
            elif "=" in line or line.strip() in ("PROBE-OK",):
                out[line.strip()] = "ok"
    return out


def _names(prefix: str) -> list[str]:
    return sorted(n for n in _probe_lines() if n.startswith(prefix))


class PixelRegression(unittest.TestCase):
    """The exact rc=3 failures fail before the fix, pass after."""

    def test_source_file_exists(self) -> None:
        self.assertTrue(SRC.is_file(), "missing WithFileIoOps.java")

    def test_spdx_header_present(self) -> None:
        self.assertIn("SPDX-License-Identifier: Apache-2.0",
                      SRC.read_text(encoding="utf-8"))

    def test_package_declaration(self) -> None:
        self.assertIn("package ghcjvm.rts;",
                      SRC.read_text(encoding="utf-8"))

    def test_bracket_entry_points_present(self) -> None:
        text = SRC.read_text(encoding="utf-8")
        for name in ("withFile(", "withBinaryFile(", "withFileBlocking("):
            self.assertIn(name, text, "missing bracket entry %s" % name)

    def test_structured_ioerror_present(self) -> None:
        text = SRC.read_text(encoding="utf-8")
        self.assertIn("class IoError extends IOException", text)
        self.assertIn("errno", text)

    def test_probe_ok(self) -> None:
        self.assertIn("PROBE-OK", _probe_lines(), "probe reported failures: %r"
                      % {k: v for k, v in _probe_lines().items()
                         if v.startswith("FAIL")})

    def test_bracket_closes_on_use_failure(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("bracket-throws"), "PASS")
        self.assertEqual(out.get("bracket-suppressed-clean"), "PASS")
        self.assertEqual(out.get("bracket-closed"), "PASS")
        self.assertEqual(out.get("bracket-flushed"), "PASS")

    def test_missing_file_structured(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("missing-structured"), "PASS")
        self.assertEqual(out.get("missing-errno"), "PASS")
        self.assertEqual(out.get("missing-op"), "PASS")
        self.assertEqual(out.get("missing-type"), "PASS")

    def test_double_close_noop(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("double-close"), "PASS")
        self.assertEqual(out.get("double-close-count"), "PASS")

    def test_closed_handle_ebadf(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("closed-flush"), "PASS")
        self.assertEqual(out.get("closed-read"), "PASS")


class PixelPositive(unittest.TestCase):
    """Valid inputs across the repaired paths."""

    def test_binary_roundtrip_identical(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("bin-bytes"), "PASS")
        self.assertEqual(out.get("bin-roundtrip"), "PASS")
        self.assertEqual(out.get("bin-blocking"), "PASS")
        self.assertEqual(out.get("bin-read-blocking"), "PASS")

    def test_text_translation_roundtrip(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("text-disk"), "PASS")
        self.assertEqual(out.get("text-roundtrip"), "PASS")
        self.assertEqual(out.get("text-universal"), "PASS")
        self.assertEqual(out.get("text-blocking"), "PASS")

    def test_blocking_flag(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("blocking-open"), "PASS")
        self.assertEqual(out.get("blocking-toggle-off"), "PASS")
        self.assertEqual(out.get("blocking-toggle-on"), "PASS")
        self.assertEqual(out.get("blocking-count"), "PASS")

    def test_append_and_readwrite_modes(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("append-mode"), "PASS")
        self.assertEqual(out.get("mode-parse"), "PASS")


class PixelNegative(unittest.TestCase):
    """Refusal paths fail closed with structured IOExceptions."""

    def test_bad_paths_refuse(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("bad-path"), "PASS")

    def test_bad_modes_refuse(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("bad-mode"), "PASS")

    def test_null_use_refuses_without_open(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("null-use"), "PASS")

    def test_direction_violations_refuse(self) -> None:
        out = _probe_lines()
        self.assertEqual(out.get("writeonly-read"), "PASS")
        self.assertEqual(out.get("readonly-write"), "PASS")
        self.assertEqual(out.get("final-count"), "PASS")


if __name__ == "__main__":
    unittest.main()
