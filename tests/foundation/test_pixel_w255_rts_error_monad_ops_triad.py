# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w255-05 RTS error/monad/GC/C-FFI support class.

Covers ``jvm/rts/src/ghcjvm/rts/RtsErrorAndMonadOps.java`` (link legs for
Pixel closures that would otherwise die with a JVM linkage error or raw
crash at the use site):

* ``absentSumFieldError()`` / ``absentSumFieldError(String)`` raise a clean
  Haskell ``ErrorCall`` (tag ``ErrorCall``, payload ``absent sum field``)
  instead of a JVM crash or link refusal.
* ``debugBelch(String, Object...)`` / ``debugBelch2(String, String)`` emit
  formatted stderr diagnostics; a malformed format degrades to a literal
  emission and never crashes the RTS.
* ``performGC()`` / ``performMajorGC()`` are bounded advisory hooks
  (INV-HEAP-002): they record a request, issue a best-effort hint, and
  never throw or assume collection happened.
* ``hsTryPutMVar002C(Fiber, MVar, Object)`` is the fail-closed fast
  try-put leg (true on install, false on full/miss).
* ``thunkIsEvaluated`` / ``thunkFastPayload`` are the ``Control.Monad``
  thunk fast helpers (never force, never mutate).

* Regression: the probe below references every entrypoint by exact
  signature. Without the new class the probe does not compile (the
  original link-refused failure mode); with it the probe compiles and
  every assertion passes.
* Positive (+): ErrorCall tag/payload (both overloads), formatted and
  literal-fallback stderr lines, ``debugBelch2`` concatenation, GC hint
  counters advancing by exactly one, try-put true-on-empty /
  false-on-full, fresh-thunk unevaluated with identity payload, and
  non-thunk evaluated with identity payload.
* Negative (-): null format, null varargs array, null ``debugBelch2``
  half, null field name, null fiber, null cell, and null thunk-helper
  inputs all refuse closed with ``NullPointerException`` (never silent
  miscompilation, never a raw JVM crash).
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
TARGET = RTS_SRC / "RtsErrorAndMonadOps.java"

REQUIRED_SIGNATURES: tuple[str, ...] = (
    "public static HaskellRuntimeException absentSumFieldError()",
    "public static HaskellRuntimeException absentSumFieldError(String field)",
    "public static void debugBelch(String fmt, Object... args)",
    "public static void debugBelch2(String s, String t)",
    "public static void performGC()",
    "public static void performMajorGC()",
    "public static long gcHintCount()",
    "public static long majorGcHintCount()",
    "public static boolean hsTryPutMVar002C(Fiber f, MVar mvar, Object value)",
    "public static boolean thunkIsEvaluated(Object x)",
    "public static Object thunkFastPayload(Object x)",
)

PROBE = r"""
import ghcjvm.rts.*;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;

public final class PixelW255Probe {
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
    HaskellRuntimeException e = RtsErrorAndMonadOps.absentSumFieldError();
    check("ErrorCall".equals(e.hsTag()), "absent tag");
    check("absent sum field".equals(String.valueOf(e.hsPayload())),
        "absent message");
    HaskellRuntimeException named =
        RtsErrorAndMonadOps.absentSumFieldError("FieldX");
    check(String.valueOf(named.hsPayload()).contains("FieldX"),
        "absent field message");
    expectNPE(() -> RtsErrorAndMonadOps.absentSumFieldError(null),
        "absent null field");

    ByteArrayOutputStream err = new ByteArrayOutputStream();
    PrintStream old = System.err;
    System.setErr(new PrintStream(err, true, StandardCharsets.UTF_8));
    try {
      RtsErrorAndMonadOps.debugBelch("hello %s %d\n", "world", 42);
      RtsErrorAndMonadOps.debugBelch("bad %q %s\n", "x");
      RtsErrorAndMonadOps.debugBelch2("ab", "cd");
    } finally {
      System.setErr(old);
    }
    String lines = err.toString(StandardCharsets.UTF_8);
    check(lines.contains("hello world 42\n"), "belch formatted");
    check(lines.contains("bad %q %s\n"), "belch malformed literal fallback");
    check(lines.contains("abcd\n"), "belch2 concat");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch(null), "belch null fmt");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch("x", (Object[]) null),
        "belch null args");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch2(null, "t"),
        "belch2 null s");
    expectNPE(() -> RtsErrorAndMonadOps.debugBelch2("s", null),
        "belch2 null t");

    long g0 = RtsErrorAndMonadOps.gcHintCount();
    long m0 = RtsErrorAndMonadOps.majorGcHintCount();
    RtsErrorAndMonadOps.performGC();
    RtsErrorAndMonadOps.performMajorGC();
    check(RtsErrorAndMonadOps.gcHintCount() == g0 + 1, "performGC counted");
    check(RtsErrorAndMonadOps.majorGcHintCount() == m0 + 1,
        "performMajorGC counted");

    Fiber f = new Fiber(1_000_000L, 256, false);
    MVar mv = new MVar();
    check(RtsErrorAndMonadOps.hsTryPutMVar002C(f, mv, "v1"),
        "tryPut empty true");
    check(!RtsErrorAndMonadOps.hsTryPutMVar002C(f, mv, "v2"),
        "tryPut full false");
    expectNPE(() -> RtsErrorAndMonadOps.hsTryPutMVar002C(null, mv, "v"),
        "tryPut null fiber");
    expectNPE(() -> RtsErrorAndMonadOps.hsTryPutMVar002C(f, null, "v"),
        "tryPut null mvar");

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
    check(!RtsErrorAndMonadOps.thunkIsEvaluated(th),
        "fresh thunk unevaluated");
    check(RtsErrorAndMonadOps.thunkFastPayload(th) == th,
        "unevaluated payload identity");
    check(RtsErrorAndMonadOps.thunkIsEvaluated("plain"),
        "non-thunk evaluated");
    check("plain".equals(RtsErrorAndMonadOps.thunkFastPayload("plain")),
        "non-thunk identity");
    expectNPE(() -> RtsErrorAndMonadOps.thunkIsEvaluated(null),
        "isEvaluated null");
    expectNPE(() -> RtsErrorAndMonadOps.thunkFastPayload(null),
        "fastPayload null");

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


class PixelW255RtsErrorAndMonadOpsTriad(unittest.TestCase):
    """INV-QUAL-007 triad for ``RtsErrorAndMonadOps``."""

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
                prefix="pixel-w255-rts-error-monad-") as tmp:
            tmpdir = Path(tmp)
            probe = tmpdir / "PixelW255Probe.java"
            probe.write_text(PROBE, encoding="utf-8")
            classes = tmpdir / "classes"
            classes.mkdir()
            home = os.environ.get("JAVA_HOME", "")
            home_javac = Path(home) / "bin" / "javac" if home else None
            home_java = Path(home) / "bin" / "java" if home else None
            if home_javac and home_java and home_javac.is_file() and home_java.is_file():
                javac, java = [str(home_javac)], [str(home_java)]
            elif shutil.which("javac") and shutil.which("java") and os.environ.get("IN_NIX_SHELL"):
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
                [*javac, "-d", str(classes), "--source-path",
                 str(ROOT / "jvm" / "rts" / "src"),
                 str(TARGET), str(probe)],
                cwd=ROOT)
            self.assertEqual(
                build.returncode, 0,
                "probe compile failed: %s" % (build.stderr[-3000:]))
            run = _run(
                [*java, "-Dghcjvm.fastRuntime=true", "-cp", str(classes),
                 "PixelW255Probe"],
                cwd=ROOT)
            self.assertEqual(
                run.returncode, 0,
                "probe failed:\n%s\n%s"
                % (run.stdout[-3000:], run.stderr[-3000:]))
            self.assertIn("ALL-OK", run.stdout)
            self.assertNotIn("FAIL ", run.stdout)


if __name__ == "__main__":
    unittest.main()
