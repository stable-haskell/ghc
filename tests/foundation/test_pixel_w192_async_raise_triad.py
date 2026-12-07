# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel async-exception raise slice (w192-04).

Defect: the terminal-raise bridge (``RaiseOps``), the synchronous
raise-resume (``RaiseResume``), and the async raise walks
(``AsyncUnwind`` / ``AsyncResume``) let corrupt or unexpected shapes
escape as the JVM's own failures, or silently consume them, instead of
refusing closed with attribution (observed pre-fix via a scratch
``ghcjvm.rts`` probe):

* ``RaiseOps.raise(null, payload)`` escaped as a bare
  ``NullPointerException`` with no site message, and
  ``RaiseOps.raise(f, null)`` armed a meaningless ``USER`` carrier with a
  null payload (``RAISE`` instead of a refusal);
* ``RaiseResume.run`` with ``deliveringAsync`` armed returned ``RAISE``,
  routing the committed synchronous raise into ``AsyncUnwind`` (delivery
  accounting corrupted: ``noteDeath`` for a sync raise, async path taken);
* ``AsyncUnwind.run`` with no armed raise destructively walked the stack
  (popping frames, cancelling transactions) and died with the vague
  ``uncaught none`` instead of refusing before mutation; a null fiber
  escaped as a bare ``NullPointerException``;
* the capturing walk's mask arm (``captureMaskArm``) called
  ``snapAndPop`` without the word-depth gate its zero-allocation sibling
  (``restoreMaskNoCapture``) already had, so a truncated mask frame
  escaped as a raw ``IllegalStateException`` instead of the attributed
  ``mask frame without its saved word`` fault;
* ``AsyncResume.unwind`` checked only the top identity, so a truncated
  resume image escaped as a raw ``IllegalStateException`` from
  ``popFrame`` instead of the attributed ``truncated register image``
  fault its own ``run`` already produced.

Fix: null fibers throw ``NullPointerException`` with a site message at
every owned entry (``RaiseOps.raise``, ``RaiseResume.run``,
``AsyncUnwind.run``, ``AsyncResume.run``/``unwind``); null payloads
fault (``raise without an exception payload``) with zero mutation (no
wrapper allocated, no cache/``raised``/mask/delivery touched);
``RaiseResume`` faults when ``deliveringAsync`` is armed (the scheduler
arms ``skipAsyncPoll`` precisely so this never happens); ``AsyncUnwind``
faults ``async unwind: no armed raise`` before touching the stack; the
capture mask arm mirrors the zero-allocation word gate and returns a
verdict; ``AsyncResume.unwind`` mirrors ``run``'s full-image gate.

Ships the ``+`` / ``-`` / regression triad below.

* Regression: the guard literals and messages below are present now and
  absent at the pre-fix parent (``git show HEAD``); pre-fix the probe
  shapes raised bare ``NullPointerException`` / ``IllegalStateException``,
  armed null payloads, walked unarmed, or misrouted the sync raise.
* Positive (+): valid raises arm ``USER`` carriers (identical-payload
  re-raise reuses the fiber wrapper); valid sync resumes return
  ``RAISE`` untouched; capture-walk mask values (including the opaque
  ``0x5a5a`` sentinel) restore exactly; a full resume image round-trips.
* Negative (-): null fibers/payloads, unarmed unwinds, delivering sync
  resumes, truncated capture mask frames, and truncated resume unwinds
  all fail closed with the attributed fault/message and (where checked)
  zero mutation of the victim state.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RAISE_OPS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "RaiseOps.java"
RAISE_RESUME = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "RaiseResume.java"
UNWIND = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "AsyncUnwind.java"
RESUME = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "AsyncResume.java"

# Guard literals introduced by the fix (regression pins).
GUARDS: tuple[str, ...] = (
    "raise without a fiber",
    "raise without an exception payload",
    "raise-resume without a fiber",
    "raise-resume entered during async delivery",
    "async unwind without a fiber",
    "async unwind: no armed raise",
    "static boolean captureMaskArm",
    "async resume without a fiber",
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
public final class W192AsyncRaiseProbe {
  private W192AsyncRaiseProbe() {}
  static Fiber fiber() { return new Fiber(1000, 1000, false); }
  static HsException user(Object p) { return new HsException(HsException.USER, p); }
  static final class ProbeCode extends Code {
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { return Info.thunk(this, 0, "w192-probe"); }
  }
  static Thunk thunk() { return new Thunk(Info.thunk(new ProbeCode(), 0, "w192-probe")); }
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
        + " delivering=" + f.deliveringAsync
        + " refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }
  public static void main(String[] args) {
    try {
      RaiseOps.raise(null, "x");
      System.out.println("r-raise-null-fiber status=BUILT");
    } catch (Throwable t) {
      System.out.println("r-raise-null-fiber THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      int refs0 = f.stackDepthRefs(), words0 = f.stackDepthWords(), m0 = f.mask;
      int st = RaiseOps.raise(f, null);
      System.out.println("r-raise-null-payload status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " raised-null=" + (f.raised == null)
          + " delivering=" + f.deliveringAsync
          + " mask=" + f.mask + " m0=" + m0
          + " refs=" + f.stackDepthRefs() + " r0=" + refs0
          + " words=" + f.stackDepthWords() + " w0=" + words0);
    } catch (Throwable t) {
      System.out.println("r-raise-null-payload THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      Object p = new Object();
      int st = RaiseOps.raise(f, p);
      System.out.println("p-raise-valid status=" + sym(st)
          + " tag=" + (f.raised == null ? "none" : f.raised.tag())
          + " payload-same=" + (f.raised != null && f.raised.payload() == p)
          + " delivering=" + f.deliveringAsync);
    } catch (Throwable t) {
      System.out.println("p-raise-valid THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      Object p = new Object();
      RaiseOps.raise(f, p);
      HsException e1 = f.raised;
      RaiseOps.raise(f, p);
      HsException e2 = f.raised;
      System.out.println("p-raise-reraise same=" + (e1 == e2)
          + " tag=" + (e2 == null ? "none" : e2.tag()));
    } catch (Throwable t) {
      System.out.println("p-raise-reraise THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      emit("r-resume-unarmed", RaiseResume.frame().code.run(0, f), f);
    } catch (Throwable t) {
      System.out.println("r-resume-unarmed THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      RaiseResume.frame().code.run(0, null);
      System.out.println("r-resume-null-fiber status=BUILT");
    } catch (Throwable t) {
      System.out.println("r-resume-null-fiber THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      HsException armed = user("boom");
      f.raised = armed;
      f.deliveringAsync = true;
      int m0 = f.mask;
      int st = RaiseResume.frame().code.run(0, f);
      System.out.println("n-resume-delivering status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " raised-same=" + (f.raised == armed)
          + " delivering=" + f.deliveringAsync
          + " mask=" + f.mask + " m0=" + m0);
    } catch (Throwable t) {
      System.out.println("n-resume-delivering THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      HsException armed = user("ok");
      f.raised = armed;
      int m0 = f.mask;
      int st = RaiseResume.frame().code.run(0, f);
      System.out.println("p-resume-valid status=" + sym(st)
          + " raised-same=" + (f.raised == armed)
          + " delivering=" + f.deliveringAsync
          + " mask=" + f.mask + " m0=" + m0);
    } catch (Throwable t) {
      System.out.println("p-resume-valid THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      AsyncUnwind.run(null);
      System.out.println("n-unwind-null-fiber status=BUILT");
    } catch (Throwable t) {
      System.out.println("n-unwind-null-fiber THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        System.out.println("n-unwind-unarmed setup=reserve-failed");
      } else {
        int refs0 = f.stackDepthRefs(), words0 = f.stackDepthWords(), m0 = f.mask;
        int st = AsyncUnwind.run(f);
        System.out.println("n-unwind-unarmed status=" + sym(st)
            + " fault=" + String.valueOf(f.faultMessage())
            + " delivering=" + f.deliveringAsync
            + " mask=" + f.mask + " m0=" + m0
            + " refs=" + f.stackDepthRefs() + " r0=" + refs0
            + " words=" + f.stackDepthWords() + " w0=" + words0);
      }
    } catch (Throwable t) {
      System.out.println("n-unwind-unarmed THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      f.next = Stop.frame(0, 0);
      Thunk thunk = thunk();
      if (!MaskFrame.push(f, 0x5a5a)) {
        System.out.println("p-unwind-capture-mask setup=reserve-failed");
      } else {
        f.pushR(thunk);
        f.pushInfo(ThunkUpdate.frame());
        f.raised = user("async-boom");
        int st = AsyncUnwind.run(f);
        System.out.println("p-unwind-capture-mask status=" + sym(st)
            + " fault=" + String.valueOf(f.faultMessage())
            + " delivering=" + f.deliveringAsync
            + " mask=" + f.mask
            + " refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      }
    } catch (Throwable t) {
      System.out.println("p-unwind-capture-mask THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      f.next = Stop.frame(0, 0);
      Thunk thunk = thunk();
      f.pushR(thunk);
      f.pushInfo(ThunkUpdate.frame());
      f.pushInfo(MaskFrame.frame());
      f.raised = user("async-boom");
      int m0 = f.mask;
      int refs0 = f.stackDepthRefs(), words0 = f.stackDepthWords();
      int st = AsyncUnwind.run(f);
      System.out.println("n-capture-mask-no-word status=" + sym(st)
          + " fault=" + String.valueOf(f.faultMessage())
          + " delivering=" + f.deliveringAsync
          + " mask=" + f.mask + " m0=" + m0
          + " refs=" + f.stackDepthRefs() + " r0=" + refs0
          + " words=" + f.stackDepthWords() + " w0=" + words0);
    } catch (Throwable t) {
      System.out.println("n-capture-mask-no-word THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      if (!MaskFrame.push(f, Abi.MASKED_UNINTERRUPTIBLE)) {
        System.out.println("p-unwind-zeroalloc-mask setup=reserve-failed");
      } else {
        f.mask = Abi.UNMASKED;
        f.raised = user("sync-boom");
        int st = AsyncUnwind.run(f);
        System.out.println("p-unwind-zeroalloc-mask status=" + sym(st)
            + " fault=" + String.valueOf(f.faultMessage())
            + " delivering=" + f.deliveringAsync
            + " mask=" + f.mask);
      }
    } catch (Throwable t) {
      System.out.println("p-unwind-zeroalloc-mask THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      AsyncResume.frame().code.run(0, null);
      System.out.println("n-resume-run-null-fiber status=BUILT");
    } catch (Throwable t) {
      System.out.println("n-resume-run-null-fiber THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      AsyncResume.frame().code.unwind(null);
      System.out.println("n-resume-unwind-null-fiber status=BUILT");
    } catch (Throwable t) {
      System.out.println("n-resume-unwind-null-fiber THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
    try {
      Fiber f = fiber();
      if (!f.reserve(4, 4)) {
        System.out.println("n-resume-unwind-trunc setup=reserve-failed");
      } else {
        f.pushW(1L);
        f.pushW(2L);
        f.pushR(null);
        f.pushR(null);
        f.pushR(Stop.frame(0, 0));
        f.pushInfo(AsyncResume.frame());
        int refs0 = f.stackDepthRefs(), words0 = f.stackDepthWords();
        int st = AsyncResume.frame().code.unwind(f);
        System.out.println("n-resume-unwind-trunc status=" + sym(st)
            + " fault=" + String.valueOf(f.faultMessage())
            + " refs=" + f.stackDepthRefs() + " r0=" + refs0
            + " words=" + f.stackDepthWords() + " w0=" + words0);
      }
    } catch (Throwable t) {
      System.out.println("n-resume-unwind-trunc THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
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
      System.out.println("p-resume-roundtrip THROW " + t.getClass().getName()
          + ": " + String.valueOf(t.getMessage()));
    }
  }
}
"""


def _probe_results() -> dict[str, str]:
    """Drive the live RTS with well-formed and corrupt raise shapes.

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
    with tempfile.TemporaryDirectory(prefix="pixel-w192-async-raise-") as tmp:
        pkg = Path(tmp) / "ghcjvm" / "rts"
        pkg.mkdir(parents=True)
        src = pkg / "W192AsyncRaiseProbe.java"
        src.write_text(PROBE, encoding="utf-8")
        build = subprocess.run(
            [javac, "-Xlint:all", "-Werror", "-cp", str(rts),
             "-d", tmp, str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", str(rts) + ":" + tmp, "ghcjvm.rts.W192AsyncRaiseProbe"],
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
        texts = {p: p.read_text(encoding="utf-8")
                 for p in (RAISE_OPS, RAISE_RESUME, UNWIND, RESUME)}
        for literal in GUARDS:
            self.assertTrue(any(literal in t for t in texts.values()),
                            "missing guard: " + literal)

    # Per-file introducing markers plus the literals each file must gain.
    _FILE_MARKERS: tuple[tuple[Path, str, tuple[str, ...]], ...] = (
        (RAISE_OPS, "raise without an exception payload", (
            "raise without a fiber", "raise without an exception payload")),
        (RAISE_RESUME, "raise-resume entered during async delivery", (
            "raise-resume without a fiber",
            "raise-resume entered during async delivery")),
        (UNWIND, "async unwind: no armed raise", (
            "async unwind without a fiber", "async unwind: no armed raise",
            "static boolean captureMaskArm")),
        (RESUME, "async resume without a fiber", (
            "async resume without a fiber",)),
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

    def test_null_fiber_refuses_with_site(self) -> None:
        """Dynamic leg: null fibers throw an attributed NPE, never bare."""
        out = _probe_results()
        for tag, site in (
                ("r-raise-null-fiber", "raise without a fiber"),
                ("r-resume-null-fiber", "raise-resume without a fiber"),
                ("n-unwind-null-fiber", "async unwind without a fiber"),
                ("n-resume-run-null-fiber", "async resume without a fiber"),
                ("n-resume-unwind-null-fiber", "async resume without a fiber")):
            self.assertIn(tag, out, "probe missing " + tag)
            line = out[tag]
            self.assertIn("THROW", line, line)
            self.assertIn("NullPointerException", line, line)
            self.assertIn(site, line, "unattributed NPE for " + tag + ": " + line)

    def test_null_payload_and_unarmed_refuse_closed(self) -> None:
        """Dynamic leg: null payload / unarmed walks fault with attribution."""
        out = _probe_results()
        cases = (
            ("r-raise-null-payload", "raise without an exception payload"),
            ("n-unwind-unarmed", "async unwind: no armed raise"),
            ("n-resume-delivering", "raise-resume entered during async delivery"),
            ("n-capture-mask-no-word",
             "async unwind: mask frame without its saved word"),
            ("n-resume-unwind-trunc", "async resume: truncated register image"),
        )
        for tag, fault in cases:
            self.assertIn(tag, out, "probe missing " + tag)
            self.assertNotIn("THROW", out[tag], "raw JVM failure for " + tag)
            self.assertIn("status=FAULT", out[tag], "not a fault for " + tag)
            self.assertIn(fault, out[tag], "wrong attribution for " + tag)


class PixelPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_valid_raise_arms_user_carrier(self) -> None:
        out = _probe_results()
        self.assertIn("p-raise-valid", out)
        line = out["p-raise-valid"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("status=RAISE", line, line)
        self.assertIn("tag=user", line, line)
        self.assertIn("payload-same=true", line, line)
        self.assertIn("delivering=false", line, line)

    def test_identical_reraise_reuses_wrapper(self) -> None:
        out = _probe_results()
        self.assertIn("p-raise-reraise", out)
        line = out["p-raise-reraise"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("same=true", line, "wrapper not reused: " + line)
        self.assertIn("tag=user", line, line)

    def test_valid_sync_resume_returns_raise_untouched(self) -> None:
        out = _probe_results()
        self.assertIn("p-resume-valid", out)
        line = out["p-resume-valid"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("status=RAISE", line, line)
        self.assertIn("raised-same=true", line, line)
        self.assertIn("delivering=false", line, line)
        self.assertIn("mask=0 m0=0", line, line)

    def test_capture_walk_restores_opaque_mask(self) -> None:
        out = _probe_results()
        self.assertIn("p-unwind-capture-mask", out)
        line = out["p-unwind-capture-mask"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("status=FAULT", line, line)
        self.assertIn("uncaught user", line, "wrong terminal fault: " + line)
        self.assertIn("mask=23130", line,
                      "opaque mask not restored on the capture walk: " + line)
        self.assertIn("delivering=false", line, line)
        self.assertIn("refs=0 words=0", line,
                      "capture walk left residue: " + line)

    def test_zeroalloc_mask_path_intact(self) -> None:
        out = _probe_results()
        self.assertIn("p-unwind-zeroalloc-mask", out)
        line = out["p-unwind-zeroalloc-mask"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("mask=1", line,
                      "mask not restored on the zero-alloc walk: " + line)

    def test_resume_roundtrip(self) -> None:
        out = _probe_results()
        self.assertIn("p-resume-roundtrip", out)
        line = out["p-resume-roundtrip"]
        self.assertIn("status=CONTINUE", line, line)
        self.assertIn("next-ok=true", line, line)
        self.assertIn("w3=12345", line, line)
        self.assertIn("r7=live-ref", line, line)


class PixelNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_refused_paths_leave_victim_state(self) -> None:
        out = _probe_results()
        self.assertIn("r-raise-null-payload", out)
        line = out["r-raise-null-payload"]
        self.assertIn("raised-null=true", line, "raise armed anyway: " + line)
        self.assertIn("mask=0 m0=0", line, "mask touched: " + line)
        self.assertIn("refs=0 r0=0", line, "stack touched: " + line)
        self.assertIn("words=0 w0=0", line, "stack touched: " + line)
        self.assertIn("n-unwind-unarmed", out)
        line = out["n-unwind-unarmed"]
        self.assertIn("mask=0 m0=0", line, "mask restored without a raise: " + line)
        for pin in ("refs=1 r0=1", "words=1 w0=1"):
            self.assertIn(pin, line, "unarmed walk mutated the stack: " + line)
        self.assertIn("n-resume-delivering", out)
        line = out["n-resume-delivering"]
        self.assertIn("raised-same=true", line, "sync raise lost: " + line)
        self.assertIn("mask=0 m0=0", line, "mask touched: " + line)
        self.assertIn("n-capture-mask-no-word", out)
        line = out["n-capture-mask-no-word"]
        self.assertIn("mask=0 m0=0", line, "mask clobbered: " + line)
        self.assertIn("n-resume-unwind-trunc", out)
        line = out["n-resume-unwind-trunc"]
        for pin in ("refs=4 r0=4", "words=2 w0=2"):
            self.assertIn(pin, line, "resume unwind mutated the stack: " + line)

    def test_unarmed_resume_still_refuses(self) -> None:
        out = _probe_results()
        self.assertIn("r-resume-unarmed", out)
        line = out["r-resume-unarmed"]
        self.assertNotIn("THROW", line, line)
        self.assertIn("status=FAULT", line, line)
        self.assertIn("raise-resume without an armed raise", line, line)

    def test_no_silent_fallback_seams(self) -> None:
        for path in (RAISE_OPS, RAISE_RESUME, UNWIND, RESUME):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("getOrDefault", text,
                             "silent fallback in " + path.name)
            self.assertNotIn("catch (ClassCastException", text,
                             "exception-driven control flow in " + path.name)
            self.assertNotIn("catch (ArrayIndexOutOfBoundsException", text,
                             "exception-driven control flow in " + path.name)


if __name__ == "__main__":
    unittest.main()
