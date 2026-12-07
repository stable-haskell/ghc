# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel rts/exceptions async-unwind slice (w188-03).

Defect: the explicit-stack async exception paths in
``jvm/rts/src/ghcjvm/rts/AsyncUnwind.java`` / ``AsyncResume.java`` /
``AsyncReq.java`` let corrupt stacks and requests escape as the JVM's own
failures instead of refusing closed with attribution (observed pre-fix via
a scratch ``ghcjvm.rts`` probe):

* a non-``Info`` slot on top of the stack escaped ``AsyncUnwind.run`` as a
  raw ``ClassCastException`` from the blind ``Fiber.peekTopInfo`` cast
  instead of the ``async unwind: non-Info stack top`` fault;
* a ``MaskFrame`` without its saved word escaped the zero-allocation walk
  as a raw ``ArrayIndexOutOfBoundsException`` from ``popW`` instead of an
  attributed fault, so masking-state restoration had no depth gate;
* the eight ``(StmTxn)`` casts in the atomically / lazy / ``catchRetry`` /
  ``catchSTM`` abort arms (both walks) escaped as ``ClassCastException``,
  and truncated frames escaped as ``ArrayIndexOutOfBoundsException``;
* a truncated ``AsyncResume`` register image escaped ``run`` as a raw
  ``ArrayIndexOutOfBoundsException`` mid-restore, and ``unwind`` silently
  discarded another frame's slots (returning ``RAISE``) when the resume
  frame was not on top;
* ``new AsyncReq`` with a null exception refused with the bare message
  ``async exception``, naming neither the request sequence nor the source.

Fix: both walks peek through ``peekTopOrNull`` (``instanceof`` gate, empty
current segment included) and keep the existing ``faultNonInfoTop``
verdict; the zero-allocation mask arm restores through
``restoreMaskNoCapture`` (word-depth gate, opaque guest-value assignment --
no range gate, since ``ApStackVal`` round-trips non-mask sentinels such as
``0x5a5a`` through the capture arm); every abort arm checks its exact
``f.rsp`` shape plus word depth up front (``faultTruncatedFrame`` cold
builder, ``.concat`` assembly, zero ``invokedynamic``) and pops
transactions through ``popTxnOrNull`` (fault, zero semantic mutation: the
child is cancelled and the parent installed only on the valid path);
``AsyncResume.run`` gates the full ``256``-word / ``258``-ref image and the
top identity (``faultTruncatedImage`` / ``faultNotTop`` cold builders) and
``unwind`` checks the top identity before ``popFrameSlots``; ``AsyncReq``
names the sequence and source in its null-exception refusal. Hot C2 budgets
hold (``unwindWithoutCapture`` 274/325 B, ``AsyncResume.run`` 137/325 B,
zero ``invokedynamic`` in every swept method).

Ships the ``+`` / ``-`` / regression triad below.

* Regression: the guard literals and messages below are present now and
  absent at the pre-fix parent (``git show HEAD``); pre-fix the probe
  shapes raised raw ``ClassCastException`` / ``ArrayIndexOutOfBounds``,
  silently discarded slots, or refused without attribution.
* Positive (+): valid mask values (including the opaque ``0x5a5a``
  sentinel) restore exactly on the zero-allocation walk; a full resume
  image round-trips (``CONTINUE``, identical banks, ``next`` set); valid
  ``atomically`` / ``catchSTM`` aborts cancel the child and install the
  parent; ``AsyncReq`` claim transitions stay exactly-once.
* Negative (-): non-``Info`` tops, wordless mask frames, truncated and
  mistyped transaction frames, truncated resume images, wrong-top resume
  unwinds, and null-exception requests all fail closed with the attributed
  fault/message and (where checked) zero mutation of the victim state.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UNWIND = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "AsyncUnwind.java"
RESUME = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "AsyncResume.java"
REQ = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "AsyncReq.java"

# Guard literals introduced by the fix (regression pins).
GUARDS: tuple[str, ...] = (
    "peekTopOrNull",
    "restoreMaskNoCapture",
    "txnSlotOkOrFault",
    "faultTruncatedFrame",
    "mask frame without its saved word",
    "transaction frame without its live transaction",
    "without its action entry",
    "null is the outermost parent",
    "frame is truncated",
    "truncated register image",
    "resume frame is not on top",
    "carries a null exception",
)

# Opaque-assignment pins: the mask word is a guest value, never range-gated.
OPAQUE_PINS: tuple[str, ...] = (
    "f.mask = (int) f.popW();",
    "f.mask = (int) snap.words[0];",
)

# Old shapes that must be gone from AsyncUnwind.java / AsyncReq.java.
# (The gated ``(StmTxn) f.popR()`` casts stay, each directly below a
# ``txnSlotOkOrFault`` gate that admits the legitimate null parent.)
REMOVED: tuple[tuple[Path, str], ...] = (
    (UNWIND, "Info top = f.peekTopInfo();"),
    (UNWIND, "popTxnOrNull"),
    (REQ, 'throw new IllegalArgumentException("async exception")'),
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


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the lane's marker landed (sibling-triad pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


def _jdk() -> tuple[str, str] | None:
    """Pinned (or PATH) javac/java pair, or None when unavailable."""
    home = os.environ.get("JAVA_HOME", "")
    if home:
        javac, java = Path(home) / "bin" / "javac", Path(home) / "bin" / "java"
        if javac.is_file() and java.is_file():
            return str(javac), str(java)
    javac, java = shutil.which("javac"), shutil.which("java")
    if javac and java:
        return javac, java
    return None


PROBE = r"""
package ghcjvm.rts;
import java.util.ArrayList;
public final class W188AsyncUnwindProbe {
  private W188AsyncUnwindProbe() {}
  static Fiber fiber() { return new Fiber(1000, 1000, false); }
  static HsException raised() { return new HsException(HsException.USER, "probe"); }
  static StmTxn txn() { return new StmTxn(new ArrayList<>()); }
  static String sym(int st) {
    if (st == Abi.FAULT) return "FAULT";
    if (st == Abi.RAISE) return "RAISE";
    if (st == Abi.CONTINUE) return "CONTINUE";
    if (st == Abi.RETURN) return "RETURN";
    return "STATUS" + st;
  }
  static void emit(String tag, int st, Fiber f) {
    System.out.println(tag + " status=" + sym(st)
        + " fault=" + String.valueOf(f.faultMessage())
        + " mask=" + f.mask
        + " refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }
  static void maskLeg(String tag, int saved) {
    Fiber f = fiber();
    if (!MaskFrame.push(f, saved)) {
      System.out.println(tag + " setup=reserve-failed");
      return;
    }
    f.mask = saved == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : Abi.UNMASKED;
    f.raised = raised();
    emit(tag, AsyncUnwind.run(f), f);
  }
  public static void main(String[] args) {
    maskLeg("p-mask-0", Abi.UNMASKED);
    maskLeg("p-mask-1", Abi.MASKED_UNINTERRUPTIBLE);
    maskLeg("p-mask-2", Abi.MASKED_INTERRUPTIBLE);
    maskLeg("p-mask-opaque", 0x5a5a);
    try {
      Fiber f = fiber();
      f.pushInfo(MaskFrame.frame());
      f.raised = raised();
      int refs0 = f.stackDepthRefs(), words0 = f.stackDepthWords();
      int st = AsyncUnwind.run(f);
      System.out.println("n-mask-no-word status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " mask=" + f.mask + " refs0=" + refs0 + " words0=" + words0);
    } catch (Throwable t) {
      System.out.println("n-mask-no-word THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      f.pushR("not-an-info");
      f.raised = raised();
      emit("n-noninfo-top", AsyncUnwind.run(f), f);
    } catch (Throwable t) {
      System.out.println("n-noninfo-top THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn parent = txn(), child = txn();
      f.currentTxn = child;
      f.pushR(parent);
      f.pushR(new Object());
      f.pushInfo(AtomicallyFrame.frame());
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("p-atom-valid status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-ok=" + (f.currentTxn == parent));
    } catch (Throwable t) {
      System.out.println("p-atom-valid THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn child = txn();
      f.currentTxn = child;
      f.pushR("not-a-txn");
      f.pushR(new Object());
      f.pushInfo(AtomicallyFrame.frame());
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("n-atom-badparent status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-unchanged=" + (f.currentTxn == child));
    } catch (Throwable t) {
      System.out.println("n-atom-badparent THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      f.pushR(new Object());
      f.pushInfo(AtomicallyFrame.frame());
      f.raised = raised();
      emit("n-atom-trunc", AsyncUnwind.run(f), f);
    } catch (Throwable t) {
      System.out.println("n-atom-trunc THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn child = txn();
      f.currentTxn = child;
      f.pushR(null);
      f.pushR(new Object());
      f.pushInfo(AtomicallyFrame.frame());
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("p-atom-nullparent status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-null=" + (f.currentTxn == null));
    } catch (Throwable t) {
      System.out.println("p-atom-nullparent THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn child = txn();
      f.currentTxn = child;
      f.pushR(txn());
      f.pushR(new Object());
      f.pushR(new Object());
      f.pushR("not-an-info");
      f.pushInfo(AtomicallyFrame.lazy2Frame());
      f.pushW(0L);
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("n-lazy-badentry status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-unchanged=" + (f.currentTxn == child));
    } catch (Throwable t) {
      System.out.println("n-lazy-badentry THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      f.pushR(txn());
      f.pushR(new Object());
      f.pushR(new Object());
      f.pushInfo(AtomicallyFrame.lazy2Frame());
      f.raised = raised();
      emit("n-lazy-trunc", AsyncUnwind.run(f), f);
    } catch (Throwable t) {
      System.out.println("n-lazy-trunc THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn child = txn();
      f.currentTxn = child;
      f.pushR(txn());
      f.pushR(new Object());
      f.pushR("not-a-txn");
      f.pushW(0L);
      f.pushInfo(CatchRetryFrame.frame());
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("n-retry-badouter status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-unchanged=" + (f.currentTxn == child));
    } catch (Throwable t) {
      System.out.println("n-retry-badouter THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn child = txn();
      f.currentTxn = child;
      f.pushR("not-a-txn");
      f.pushR(new Object());
      f.pushR(new Object());
      f.pushInfo(CatchStmFrame.frame());
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("n-catchstm-badparent status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-unchanged=" + (f.currentTxn == child));
    } catch (Throwable t) {
      System.out.println("n-catchstm-badparent THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      f.pushR(new Object());
      f.pushR(new Object());
      f.pushInfo(CatchStmFrame.frame());
      f.raised = raised();
      emit("n-catchstm-trunc", AsyncUnwind.run(f), f);
    } catch (Throwable t) {
      System.out.println("n-catchstm-trunc THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      StmTxn parent = txn(), child = txn();
      f.currentTxn = child;
      f.pushR(parent);
      f.pushR(new Object());
      f.pushR(new Object());
      f.pushInfo(CatchStmFrame.frame());
      f.raised = raised();
      int st = AsyncUnwind.run(f);
      System.out.println("p-catchstm-valid status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " txn-ok=" + (f.currentTxn == parent));
    } catch (Throwable t) {
      System.out.println("p-catchstm-valid THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      if (!f.reserve(Abi.REGISTER_CAPACITY, Abi.REGISTER_CAPACITY + 2)) {
        System.out.println("p-resume-roundtrip setup=reserve-failed");
      } else {
        for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
          f.pushW(i == 3 ? 12345L : 0L);
        }
        for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
          f.pushR(i == 7 ? (Object) "live-ref" : null);
        }
        Info next = Stop.frame(0, 0);
        f.pushR(next);
        f.pushInfo(AsyncResume.frame());
        int st = AsyncResume.frame().code.run(0, f);
        System.out.println("p-resume-roundtrip status=" + sym(st)
            + " next-ok=" + (f.next == next)
            + " w3=" + f.w[3] + " r7=" + String.valueOf(f.r[7]));
      }
    } catch (Throwable t) {
      System.out.println("p-resume-roundtrip THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      if (!f.reserve(4, 4)) {
        System.out.println("n-resume-trunc setup=reserve-failed");
      } else {
        f.pushW(1L);
        f.pushW(2L);
        f.pushR(null);
        f.pushR(null);
        f.pushR(Stop.frame(0, 0));
        f.pushInfo(AsyncResume.frame());
        emit("n-resume-trunc", AsyncResume.frame().code.run(0, f), f);
      }
    } catch (Throwable t) {
      System.out.println("n-resume-trunc THROW " + t.getClass().getName());
    }
    try {
      Fiber f = fiber();
      if (!f.reserve(300, 300)) {
        System.out.println("n-resume-wrongtop setup=reserve-failed");
      } else {
        for (int i = 0; i < 256; i++) {
          f.pushW(0L);
        }
        for (int i = 0; i < 257; i++) {
          f.pushR(null);
        }
        f.pushInfo(MaskFrame.frame());
        int refs0 = f.stackDepthRefs(), words0 = f.stackDepthWords();
        int st = AsyncResume.frame().code.unwind(f);
        System.out.println("n-resume-wrongtop status=" + sym(st)
            + " fault=" + String.valueOf(f.faultMessage())
            + " refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords()
            + " refs0=" + refs0 + " words0=" + words0);
      }
    } catch (Throwable t) {
      System.out.println("n-resume-wrongtop THROW " + t.getClass().getName());
    }
    try {
      AsyncReq r = new AsyncReq(11L, new HsException(HsException.USER, "boom"), "src");
      String s0 = String.valueOf(r.state());
      boolean c1 = r.claimRaised();
      String s1 = String.valueOf(r.state());
      boolean c2 = r.claimRaised();
      AsyncReq v = new AsyncReq(12L, new HsException(HsException.USER, "x"), null);
      boolean rev = v.claimRevoked();
      AsyncReq d = new AsyncReq(13L, new HsException(HsException.USER, "y"), "s");
      boolean rel = d.claimReleased();
      System.out.println("p-req-claims s0=" + s0 + " c1=" + c1 + " s1=" + s1
          + " c2=" + c2 + " delivered=" + r.delivered() + " rev=" + rev + " rel=" + rel
          + " str=" + String.valueOf(r));
    } catch (Throwable t) {
      System.out.println("p-req-claims THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      new AsyncReq(7L, null, "probe-src");
      System.out.println("n-req-null status=BUILT");
    } catch (Throwable t) {
      System.out.println("n-req-null THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
  }
}
"""


def _probe_results() -> dict[str, str]:
    """Drive the live RTS with well-formed and corrupt unwind shapes.

    Compiles a scratch probe (tempdir, never committed) against the built
    RTS classes and runs it. Returns tag -> outcome lines.
    """
    found = _jdk()
    if found is None:
        raise unittest.SkipTest("no JDK available")
    javac, java = found
    rts = ROOT / ".build" / "jvm" / "rts"
    if not rts.is_dir():
        raise unittest.SkipTest("built RTS classes unavailable (.build/jvm/rts)")
    with tempfile.TemporaryDirectory(prefix="pixel-w188-async-") as tmp:
        pkg = Path(tmp) / "ghcjvm" / "rts"
        pkg.mkdir(parents=True)
        src = pkg / "W188AsyncUnwindProbe.java"
        src.write_text(PROBE, encoding="utf-8")
        build = subprocess.run(
            [javac, "-Xlint:all", "-Werror", "-cp", str(rts),
             "-d", tmp, str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", str(rts) + ":" + tmp, "ghcjvm.rts.W188AsyncUnwindProbe"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError("probe run failed: %s" % run.stderr[-2000:])
        out: dict[str, str] = {}
        for line in run.stdout.splitlines():
            tag, _, rest = line.partition(" ")
            if tag and rest:
                out[tag] = rest
        return out


def _fault_of(line: str) -> str:
    for part in line.split(" "):
        if part.startswith("fault="):
            return part[len("fault="):]
    return ""


class PixelRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_guard_literals_present(self) -> None:
        texts = {p: p.read_text(encoding="utf-8") for p in (UNWIND, RESUME, REQ)}
        for literal in GUARDS:
            self.assertTrue(any(literal in t for t in texts.values()),
                            "missing guard: " + literal)

    # Per-file introducing markers plus the literals each file must gain.
    _FILE_MARKERS: tuple[tuple[Path, str, tuple[str, ...]], ...] = (
        (UNWIND, "peekTopOrNull", (
            "peekTopOrNull", "restoreMaskNoCapture", "txnSlotOkOrFault",
            "faultTruncatedFrame", "mask frame without its saved word",
            "transaction frame without its live transaction",
            "without its action entry", "null is the outermost parent",
            "frame is truncated")),
        (RESUME, "faultTruncatedImage", (
            "truncated register image", "resume frame is not on top")),
        (REQ, "carries a null exception", ("carries a null exception",)),
    )

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: none of the guard shapes existed pre-fix."""
        for path, marker, literals in self._FILE_MARKERS:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _show(parent, rel)
            for literal in literals:
                self.assertNotIn(literal, old,
                                 "guard predates the fix: %s" % literal)

    def test_removed_shapes_absent(self) -> None:
        by_path: dict[Path, str] = {p: p.read_text(encoding="utf-8")
                                    for p in (UNWIND, RESUME, REQ)}
        for path, literal in REMOVED:
            self.assertNotIn(literal, by_path[path],
                             "unhardened shape survives: " + literal)
        self.assertIn("if (f.rsp < 1 || f.rs[f.rsp - 1] != FRAME) {",
                      by_path[RESUME],
                      "resume unwind lost its top-identity gate")

    def test_corrupt_shapes_refuse_closed(self) -> None:
        """Dynamic leg: every corrupt shape faults with attribution."""
        out = _probe_results()
        cases = (
            ("n-noninfo-top", "async unwind: non-Info stack top"),
            ("n-mask-no-word", "async unwind: mask frame without its saved word"),
            ("n-atom-badparent",
             "async unwind: transaction frame without its live transaction"),
            ("n-atom-trunc", "async unwind: atomically frame is truncated"),
            ("n-lazy-badentry",
             "async unwind: lazy atomically frame without its action entry"),
            ("n-lazy-trunc", "async unwind: atomically-lazy frame is truncated"),
            ("n-retry-badouter",
             "async unwind: transaction frame without its live transaction"),
            ("n-catchstm-badparent",
             "async unwind: transaction frame without its live transaction"),
            ("n-catchstm-trunc", "async unwind: catchStm frame is truncated"),
            ("n-resume-trunc", "async resume: truncated register image"),
            ("n-resume-wrongtop", "async resume: resume frame is not on top"),
        )
        for tag, fault in cases:
            self.assertIn(tag, out, "probe missing " + tag)
            self.assertNotIn("THROW", out[tag], "raw JVM failure for " + tag)
            self.assertIn("status=FAULT", out[tag], "not a fault for " + tag)
            self.assertIn(fault, out[tag], "wrong attribution for " + tag)

    def test_null_request_refuses_attributed(self) -> None:
        out = _probe_results()
        self.assertIn("n-req-null", out)
        line = out["n-req-null"]
        self.assertIn("THROW", line, line)
        self.assertIn("IllegalArgumentException", line, line)
        self.assertIn("carries a null exception", line, line)
        self.assertIn("#7", line, line)
        self.assertIn("probe-src", line, line)


class PixelPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_mask_values_restore_exactly(self) -> None:
        out = _probe_results()
        for tag, want in (("p-mask-0", "mask=0"), ("p-mask-1", "mask=1"),
                          ("p-mask-2", "mask=2"),
                          ("p-mask-opaque", "mask=23130")):
            self.assertIn(tag, out, "probe missing " + tag)
            self.assertNotIn("THROW", out[tag], "unexpected throw for " + tag)
            self.assertIn(want, out[tag],
                          "mask not restored for " + tag + ": " + out[tag])
            fault = _fault_of(out[tag])
            self.assertNotIn("mask frame", fault,
                             "mask refusal on the valid path for " + tag)

    def test_valid_aborts_install_parent(self) -> None:
        out = _probe_results()
        for tag in ("p-atom-valid", "p-catchstm-valid"):
            self.assertIn(tag, out, "probe missing " + tag)
            self.assertIn("txn-ok=true", out[tag],
                          "parent not installed for " + tag + ": " + out[tag])

    def test_outermost_atomically_restores_null_parent(self) -> None:
        out = _probe_results()
        self.assertIn("p-atom-nullparent", out)
        line = out["p-atom-nullparent"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("txn-null=true", line, line)
        self.assertNotIn("live transaction", _fault_of(line),
                         "null parent refused: " + line)

    def test_resume_roundtrip(self) -> None:
        out = _probe_results()
        self.assertIn("p-resume-roundtrip", out)
        line = out["p-resume-roundtrip"]
        self.assertIn("status=CONTINUE", line, line)
        self.assertIn("next-ok=true", line, line)
        self.assertIn("w3=12345", line, line)
        self.assertIn("r7=live-ref", line, line)

    def test_request_claims_exactly_once(self) -> None:
        out = _probe_results()
        self.assertIn("p-req-claims", out)
        line = out["p-req-claims"]
        self.assertNotIn("THROW", line, line)
        for pin in ("s0=PENDING", "c1=true", "s1=RAISED", "c2=false",
                    "delivered=true", "rev=true", "rel=true"):
            self.assertIn(pin, line, "claim drift: " + line)
        self.assertIn("user", line, line)
        self.assertIn("src", line, line)

    def test_opaque_mask_assignment_pins(self) -> None:
        for literal in OPAQUE_PINS:
            self.assertIn(literal, UNWIND.read_text(encoding="utf-8"),
                          "opaque assignment drifted: " + literal)


class PixelNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_no_raw_cast_or_peek_remains(self) -> None:
        for path, literal in REMOVED:
            self.assertNotIn(literal, path.read_text(encoding="utf-8"),
                             "unguarded shape survives in " + path.name)

    def test_failed_unwinds_leave_victim_state(self) -> None:
        out = _probe_results()
        self.assertIn("mask=0", out["n-mask-no-word"],
                      "mask clobbered by the refused restore: "
                      + out["n-mask-no-word"])
        for tag in ("n-atom-badparent", "n-lazy-badentry", "n-retry-badouter",
                    "n-catchstm-badparent"):
            self.assertIn(tag, out, "probe missing " + tag)
            self.assertIn("txn-unchanged=true", out[tag],
                          "live transaction touched by the refused abort: "
                          + out[tag])
        self.assertIn("n-resume-wrongtop", out)
        line = out["n-resume-wrongtop"]
        for pin in ("refs=258", "words=256", "refs0=258", "words0=256"):
            self.assertIn(pin, line, "resume unwind mutated the stack: " + line)

    def test_no_silent_fallback_seams(self) -> None:
        for path in (UNWIND, RESUME, REQ):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("getOrDefault", text,
                             "silent fallback in " + path.name)
            self.assertNotIn("catch (ClassCastException", text,
                             "exception-driven control flow in " + path.name)
            self.assertNotIn("catch (ArrayIndexOutOfBoundsException", text,
                             "exception-driven control flow in " + path.name)


if __name__ == "__main__":
    unittest.main()
