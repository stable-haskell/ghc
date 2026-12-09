#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w262-01 pinned ``getpid`` foreign op.

Defect: live ``testsuite-pixel`` programs (``conc002``, ``stack004``,
``ffi020``) died at link/codegen with ``refused ... $w$j: foreign
operation getpid`` because no admission row, no eager emitter, and no
worker-lowering leg existed for the pinned label.

Fix (owned paths only): exact-shape admission of {@code foreign ccall
unsafe static "getpid"} with GHC 9.14 shape {@code (void#) -> int32}
({@code GHC.Internal.System.Posix.Internals::c_getpid :: IO CPid},
{@code CPid} = {@code CInt} on the pinned Unix profile; GHC base
declares it {@code unsafe}, never {@code safe}) across Admission,
Codegen, PureWorkerLowering, and JvmDirectWorkerLowering, lowered to
the new pure-JDK RTS leg {@code ghcjvm.rts.PosixPidOps.getpid}
({@code (int) ProcessHandle.current().pid()}, fail closed when the
pid is non-positive or does not fit {@code int32}; no downcall, no
errno cell, no park).

Triad mapping:

* regression: before the fix there was no ``GETPID_LABEL`` /
  ``getpidForeign`` in Admission, no ``emitGetpidForeign`` route in
  Codegen, no getpid predicate/emitter in either worker lowering, and
  no {@code PosixPidOps.java}; the source-contract tests below fail on
  the pre-fix tree and pass after.
* positive (+): a cached-Java probe calls the live RTS leg inside a
  child JVM and prints the pid; Python asserts it is positive, stable
  across calls, equal to the child JVM's own
  {@code ProcessHandle.current().pid()}, and equal to the child
  process pid observed by the parent ({@code Popen.pid}).
* negative (-): every wrong shape stays refused -- safe/
  interruptible, capi/stdcall, dynamic/non-static/non-function,
  0-arg or 2-arg arity, non-void token, and int64/float/addr results
  -- asserted on the exact predicate bodies in all four compiler
  files; the unpinned sibling {@code getppid} has no label anywhere;
  and the RTS leg uses no Unsafe/JNI/native loading.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
ADMISSION = COMPILER / "Admission.java"
CODEGEN = COMPILER / "Codegen.java"
PURE = COMPILER / "PureWorkerLowering.java"
DIRECT = COMPILER / "JvmDirectWorkerLowering.java"
PID_OPS = RTS_SRC / "PosixPidOps.java"

PROBE = r"""
import ghcjvm.rts.PosixPidOps;

public final class PixelW262GetpidProbe {
  public static void main(String[] argv) {
    int first = PosixPidOps.getpid();
    int second = PosixPidOps.getpid();
    long own = ProcessHandle.current().pid();
    System.out.println("PID=" + first);
    System.out.println("PID2=" + second);
    System.out.println("OWN=" + own);
    if (first <= 0) {
      throw new AssertionError("non-positive pid: " + first);
    }
    if (first != second) {
      throw new AssertionError("unstable pid: " + first + " vs " + second);
    }
    if (first != own) {
      throw new AssertionError("pid != own ProcessHandle pid: " + first + " vs " + own);
    }
    System.out.println("ALL-OK");
  }
}
"""


def _slice(text: str, start_marker: str, end_marker: str) -> str:
    start = text.find(start_marker)
    if start < 0:
        raise AssertionError("missing %r" % start_marker)
    end = text.find(end_marker, start)
    if end < 0:
        raise AssertionError("missing end marker %r after %r"
                             % (end_marker, start_marker))
    return text[start:end]


def _admission_predicate() -> str:
    return _slice(ADMISSION.read_text(encoding="utf-8"),
                  "boolean getpidForeign", "W257 dir-unlink row")


def _codegen_emitter() -> str:
    return _slice(CODEGEN.read_text(encoding="utf-8"),
                  "private void emitGetpidForeign", "W257 CString decode")


def _pure_predicate() -> str:
    return _slice(PURE.read_text(encoding="utf-8"),
                  "isPixelGetpidOp(OpE op)", "isPixelPredOp")


def _direct_predicate() -> str:
    return _slice(DIRECT.read_text(encoding="utf-8"),
                  "isW262GetpidOp(OpE op)", "isW257PixelPredOp")


def _java_bin(name: str) -> str:
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(str(cand), os.X_OK):
            return str(cand)
    found = shutil.which(name)
    if found:
        return found
    raise AssertionError("%s not found (run inside nix develop)" % name)


class PixelW262Regression(unittest.TestCase):
    """The exact pre-fix refusals: rows and routes that were missing."""

    def test_source_files_exist(self) -> None:
        for path in (ADMISSION, CODEGEN, PURE, DIRECT, PID_OPS):
            self.assertTrue(path.is_file(), "missing %s" % path)

    def test_admission_label_and_gate(self) -> None:
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn('static final String GETPID_LABEL = "getpid";', text)
        start = text.find('case "foreign"')
        self.assertGreaterEqual(start, 0, "foreign arm missing in Admission")
        gate = text[start:start + 6000]
        self.assertIn("getpidForeign(op)", gate,
                      "regression: getpidForeign is not in the foreign gate")

    def test_codegen_dispatch_and_emitter(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("Admission.GETPID_LABEL.equals(label)", text)
        self.assertIn("emitGetpidForeign(op, k, m)", text)
        emitter = _codegen_emitter()
        self.assertIn('invokestatic(CD_POSIXPIDOPS, "getpid"', emitter)
        self.assertIn("CD_POSIXPIDOPS", text)
        self.assertIn('"ghcjvm.rts.PosixPidOps"', text)

    def test_pure_worker_scan_and_emitter(self) -> None:
        text = PURE.read_text(encoding="utf-8")
        self.assertIn("isPixelGetpidOp(op)", text,
                      "regression: $pure Scan does not admit getpid")
        self.assertIn('"ghcjvm.rts.PosixPidOps"', text)
        self.assertIn('invokestatic(CD_PIXEL_PID, "getpid"', text)

    def test_direct_worker_scan_and_emitter(self) -> None:
        text = DIRECT.read_text(encoding="utf-8")
        self.assertIn("isW262GetpidOp(op)", text,
                      "regression: $jvmDirect Scan does not admit getpid")
        self.assertIn('"ghcjvm.rts.PosixPidOps"', text)
        self.assertIn('invokestatic(CD_PIXEL_PID, "getpid"', text)

    def test_rts_leg_shape(self) -> None:
        text = PID_OPS.read_text(encoding="utf-8")
        self.assertIn("public static int getpid()", text)
        self.assertIn("ProcessHandle.current().pid()", text)
        self.assertIn("Integer.MAX_VALUE", text)


class PixelW262Positive(unittest.TestCase):
    """Live invocation: the leg returns the child JVM's real OS pid."""

    def test_live_getpid_matches_child_process_pid(self) -> None:
        java = _java_bin("java")
        with tempfile.TemporaryDirectory(prefix="pixel-w262-") as tmp:
            probe = Path(tmp) / "PixelW262GetpidProbe.java"
            probe.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([PID_OPS, probe])
            proc = subprocess.Popen(
                [java, "-cp", str(classes), "PixelW262GetpidProbe"],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True)
            child_pid = proc.pid
            out, err = proc.communicate(timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "probe failed: %s%s" % (out[-2000:], err[-2000:]))
            lines = dict(line.split("=", 1) for line in out.splitlines()
                         if "=" in line)
            self.assertIn("ALL-OK", out)
            pid = int(lines["PID"])
            self.assertGreater(pid, 0)
            self.assertEqual(pid, child_pid,
                             "PosixPidOps.getpid() must equal the child "
                             "JVM os pid (Popen.pid)")
            self.assertEqual(int(lines["PID2"]), pid, "pid must be stable")
            self.assertEqual(int(lines["OWN"]), pid)


class PixelW262Negative(unittest.TestCase):
    """Fail closed on every wrong convention, arity, and result rep."""

    def _assert_exact_shape(self, body: str, who: str) -> None:
        self.assertIn('"ccall".equals', body, who)
        self.assertIn('"unsafe".equals', body, who)
        self.assertIn('"static".equals', body, who)
        self.assertIn("Boolean.TRUE.equals", body, who)
        self.assertIn("INT32", body, who)
        # The safe/interruptible twins GHC base never emits stay refused:
        # the accepted-safety literal must be unsafe only.
        self.assertNotIn('"safe".equals', body, who + " admits safe")
        self.assertNotIn('"interruptible".equals', body,
                         who + " admits interruptible")
        self.assertNotIn('"dynamic".equals', body, who + " admits dynamic")
        self.assertNotIn('"capi".equals', body, who + " admits capi")

    def test_admission_predicate_is_exact(self) -> None:
        body = _admission_predicate()
        self._assert_exact_shape(body, "Admission.getpidForeign")
        self.assertIn("ONE_INT32", body)
        self.assertIn("op.args().size() != 1", body)

    def test_codegen_emitter_is_exact(self) -> None:
        body = _codegen_emitter()
        self._assert_exact_shape(body, "Codegen.emitGetpidForeign")
        self.assertIn("op.args().size() != 1", body)
        self.assertIn("Rep.INT32", body)
        self.assertIn("refuseForeignReached", body)

    def test_pure_predicate_is_exact(self) -> None:
        body = _pure_predicate()
        self._assert_exact_shape(body, "Pure.isPixelGetpidOp")
        self.assertIn("Admission.GETPID_LABEL", body)
        self.assertIn("List.of(Rep.INT32)", body)

    def test_direct_predicate_is_exact(self) -> None:
        body = _direct_predicate()
        self._assert_exact_shape(body, "Direct.isW262GetpidOp")
        self.assertIn("Admission.GETPID_LABEL", body)
        self.assertIn("List.of(Rep.INT32)", body)

    def test_unpinned_sibling_stays_refused(self) -> None:
        for path in (ADMISSION, CODEGEN, PURE, DIRECT):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn('"getppid"', text,
                             "%s must not admit unpinned getppid" % path.name)

    def test_rts_leg_has_no_unsafe_or_native_surface(self) -> None:
        text = PID_OPS.read_text(encoding="utf-8")
        for banned in ("sun.misc.Unsafe", "System.loadLibrary",
                       "MethodHandle", "Linker", "SymbolLookup", "Arena"):
            self.assertNotIn(banned, text,
                             "PosixPidOps must stay pure JDK: %s" % banned)


if __name__ == "__main__":
    unittest.main()
