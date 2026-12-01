# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for SLICE A (slot12): general exception-catch-unwind fix.

Covers the three Slice A repairs (100% general-purpose, zero
benchmark/symbol/constant special-casing, INV-QUAL-006):

* ``Fiber`` + ``ThunkUpdate``: per-segment ``segLiveUpdates`` counter
  (incremented in ``pushInfoCold``, decayed in ``popThunkUpdatee`` and
  ``ThunkUpdate.unwind``) parks ``topUpdateRsp`` at ``Integer.MIN_VALUE``
  when the last transient update is gone, re-enabling
  ``tryUnwindZeroUpdateFast`` plus the lazy/fast adoption across 64-deep
  ``bracket_`` towers.
* ``Codegen``: ``emitDirectCallHead`` grants ``tryEnterApplyDirect``
  (256-deep under fast gates) instead of ``tryEnterDirect`` (24-deep);
  ``finishInlineReturnFrame`` enters ``tryEnterBoundedTail`` directly with
  no vestigial ``tryEnterDirect``/``leaveDirect`` prefix.
* ``CatchFrame``: ``unwindLazy`` / ``unwindLazyWide`` reuse a thread-local
  ``LazyCatchPop`` holder instead of allocating one per unwind.

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: source-shape pins (counter increment/decay/reset sites,
  snapshot save/restore, 256-grant emission, bounded-tail entry, zero
  ``new LazyCatchPop()``, no benchmark literals, no new flags).
* positive (+): live probe — 64-deep update push/pop decays the counter
  and the gate to ``MIN_VALUE``; raise settlement via ``ThunkUpdate.unwind``
  decays too; ``Slot12ExceptionUnwindSub2xCheck`` fast-run adopt hits are
  64 on all three geometries (the O(1) path engages across the full
  tower); ``MAX_APPLY_DIRECT_DEPTH`` is 256; compiled ``unwindLazy`` /
  ``unwindLazyWide`` contain no ``LazyCatchPop`` allocation.
* negative (-): unbalanced ``noteThunkUpdatePop`` clamps at zero (gate
  parked, no exception, slow path still delivers); a corrupt update frame
  (non-``Thunk`` updatee) faults closed; ``ThunkUpdate.unwind`` under
  async delivery faults; the checks reject CLI args.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
SLOT12_CHECK = RTS_TEST / "ghcjvm/rts/Slot12ExceptionUnwindSub2xCheck.java"
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
WAVE33G = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave33GDirectMaskCatchWrapperCheck.java"

FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
THUNK_UPDATE = ROOT / "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java"
CATCH_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

PROBE = """\
package ghcjvm.rts;

public final class SliceAExcUnwindProbe {
  private SliceAExcUnwindProbe() {}

  public static void main(String[] args) {
    if (args.length != 1) {
      System.out.println("usage: SliceAExcUnwindProbe <leg>");
      System.exit(2);
    }
    switch (args[0]) {
      case "decay" -> decay();
      case "unwind" -> unwindLeg();
      case "unbalanced" -> unbalanced();
      case "corrupt" -> corrupt();
      case "async" -> asyncLeg();
      case "caps" -> caps();
      default -> {
        System.out.println("unknown leg " + args[0]);
        System.exit(2);
      }
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static void check(boolean ok, String detail) {
    if (!ok) {
      System.out.println("FAIL " + detail);
      System.exit(1);
    }
  }

  private static void pushUpdate(Fiber f, Object updatee) {
    f.pushR(updatee);
    f.pushInfo(ThunkUpdate.frame());
  }

  // Positive: 64 transient updates push then pop; the counter and the gate
  // must decay exactly to empty (no stale-high pin).
  private static void decay() {
    Fiber f = fiber();
    check(f.reserve(0, 128), "reserve 128 refs");
    Object[] keep = new Object[64];
    for (int i = 0; i < 64; i++) {
      keep[i] = new Object();
      pushUpdate(f, keep[i]);
    }
    System.out.println("metric seg-live-after-push=" + f.segLiveUpdates);
    System.out.println("metric gate-after-push=" + f.topUpdateRsp);
    for (int i = 63; i >= 0; i--) {
      Object raw = f.popThunkUpdatee();
      if (raw != keep[i]) {
        System.out.println("FAIL updatee mismatch at " + i);
        System.exit(1);
      }
    }
    System.out.println("metric seg-live-after-pop=" + f.segLiveUpdates);
    System.out.println("metric gate-after-pop=" + f.topUpdateRsp);
    System.out.println("ok slice-a-decay");
  }

  // Positive: raise settlement through ThunkUpdate.unwind decays the count
  // too (the inline top.code.unwind(f) commits in CatchFrame funnel here).
  private static void unwindLeg() {
    Fiber f = fiber();
    check(f.reserve(0, 16), "reserve 16 refs");
    for (int i = 0; i < 8; i++) {
      pushUpdate(f, new Object());
    }
    f.raised = new HsException(HsException.USER, new Object());
    for (int i = 0; i < 8; i++) {
      int st = ThunkUpdate.frame().code.unwind(f);
      if (st != Abi.RAISE) {
        System.out.println("FAIL unwind status " + st);
        System.exit(1);
      }
    }
    System.out.println("metric seg-live-after-unwind=" + f.segLiveUpdates);
    System.out.println("metric gate-after-unwind=" + f.topUpdateRsp);
    System.out.println("metric raised-armed=" + (f.raised != null ? 1 : 0));
    System.out.println("ok slice-a-unwind");
  }

  // Negative: unbalanced pops clamp at zero and park the gate instead of
  // going negative or throwing; the fiber stays usable.
  private static void unbalanced() {
    Fiber f = fiber();
    check(f.reserve(0, 2), "reserve 2 refs");
    f.noteThunkUpdatePop();
    f.noteThunkUpdatePop();
    System.out.println("metric seg-live-unbalanced=" + f.segLiveUpdates);
    System.out.println("metric gate-unbalanced=" + f.topUpdateRsp);
    pushUpdate(f, new Object());
    Object raw = f.popThunkUpdatee();
    if (raw == null) {
      System.out.println("FAIL null updatee");
      System.exit(1);
    }
    f.noteThunkUpdatePop();
    System.out.println("metric seg-live-after=" + f.segLiveUpdates);
    System.out.println("metric gate-after=" + f.topUpdateRsp);
    System.out.println("ok slice-a-unbalanced");
  }

  // Negative: a corrupt update frame (non-Thunk updatee) faults closed.
  private static void corrupt() {
    Fiber f = fiber();
    check(f.reserve(0, 2), "reserve 2 refs");
    f.r[0] = new Object();
    pushUpdate(f, new Object());
    int st = ThunkUpdate.frame().code.run(0, f);
    System.out.println("metric corrupt-status=" + st);
    System.out.println("metric corrupt-fault=" + f.faultMessage());
    System.out.println("ok slice-a-corrupt");
  }

  // Negative: sync unwind entered during async delivery faults.
  private static void asyncLeg() {
    Fiber f = fiber();
    check(f.reserve(0, 2), "reserve 2 refs");
    pushUpdate(f, new Object());
    f.deliveringAsync = true;
    int st = ThunkUpdate.frame().code.unwind(f);
    System.out.println("metric async-status=" + st);
    System.out.println("metric async-fault=" + f.faultMessage());
    System.out.println("ok slice-a-async");
  }

  // Positive: the depth-limit contract (256 apply-direct, 24 direct).
  private static void caps() {
    System.out.println("metric max-apply-direct=" + Fiber.MAX_APPLY_DIRECT_DEPTH);
    System.out.println("metric max-direct=" + Fiber.MAX_DIRECT_DEPTH);
    System.out.println("ok slice-a-caps");
  }
}
"""


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the probe plus the Slot12 check against RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe_src = tmp / "SliceAExcUnwindProbe.java"
    probe_src.write_text(PROBE)
    sources = [str(probe_src), str(SLOT12_CHECK)]
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST),
         *sources],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, fast: bool,
         args: list[str] | None = None) -> subprocess.CompletedProcess:
    cmd = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders", "--enable-native-access=ALL-UNNAMED"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(classes), main]
    cmd += args or []
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float | str]:
    vals: dict[str, float | str] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S.*)", line.strip())
        if m:
            raw = m.group(2).strip()
            try:
                vals[m.group(1)] = float(raw)
            except ValueError:
                vals[m.group(1)] = raw
    return vals


def _method_region(src: str, start: str, end: str) -> str:
    i = src.index(start)
    j = src.index(end, i)
    return src[i:j]


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        self.assertTrue(SLOT12_CHECK.is_file(), msg="missing Slot12 check")
        for path in (FIBER, THUNK_UPDATE, CATCH_FRAME, CODEGEN, WAVE33G):
            self.assertTrue(path.is_file(), msg=f"missing {path}")
        digest = hashlib.sha256(SLOT12_CHECK.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("slot12 sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the Slice A repair sites are present and general."""

    def test_fiber_counter_shape(self) -> None:
        fiber = FIBER.read_text()
        for token in ("segLiveUpdates", "noteThunkUpdatePop",
                      "topUpdateRsp = Integer.MIN_VALUE"):
            self.assertIn(token, fiber, msg=f"missing {token}")
        push = _method_region(fiber, "private void pushInfoCold",
                              "void pushMaskInfo")
        self.assertIn("segLiveUpdates++", push, msg="push does not count")
        self.assertIn("topUpdateRsp = postPushRsp", push)
        pop = _method_region(fiber, "Object popThunkUpdatee()",
                             "void noteThunkUpdatePop")
        self.assertEqual(pop.count("noteThunkUpdatePop()"), 2,
                         msg="pop must decay on both lanes")
        self.assertIn("segLiveUpdates = 0;", fiber,
                      msg="clearSpecials must reset the count")
        self.assertIn("segLiveUpdates = d.segLiveUpdates;", fiber,
                      msg="DebugState must restore the count")
        self.assertIn("segLiveUpdates = prev.segLiveUpdates;", fiber,
                      msg="restoreSegment must restore the count")

    def test_thunk_update_decay(self) -> None:
        src = THUNK_UPDATE.read_text()
        self.assertIn("f.noteThunkUpdatePop()", src,
                      msg="unwind must decay the count")

    def test_codegen_grants(self) -> None:
        src = CODEGEN.read_text()
        head = _method_region(src, "private DirectCallSite emitDirectCallHead",
                              "emitMaterializeDirectPap")
        self.assertIn('"tryEnterApplyDirect"', head,
                      msg="emitDirectCallHead must grant apply-direct")
        self.assertNotIn('"tryEnterDirect"', head,
                         msg="emitDirectCallHead must not grant 24-deep")
        frame = _method_region(src, "void finishInlineReturnFrame",
                               "void emitBoundedTailReturnBlock")
        self.assertIn("tryEnterBoundedTail", frame,
                      msg="return continuations must enter the tail budget")
        self.assertNotIn('"tryEnterDirect"', frame,
                         msg="vestigial direct prefix must be gone")
        self.assertNotIn('"leaveDirect"', frame,
                         msg="vestigial direct release must be gone")

    def test_wave33g_contract(self) -> None:
        src = WAVE33G.read_text()
        self.assertIn("tryEnterApplyDirect", src)
        self.assertIn("MAX_APPLY_DIRECT_DEPTH", src)
        self.assertIn("deepFallback300", src, msg="300 fallback leg missing")

    def test_no_lazy_catch_alloc(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertNotIn("new LazyCatchPop()", src,
                         msg="unwind legs must not allocate the holder")
        self.assertIn("CATCH_POP_CACHE.get()", src,
                      msg="unwind legs must reuse the holder")

    def test_no_benchmark_special_casing(self) -> None:
        stripped: list[str] = []
        for path in (FIBER, THUNK_UPDATE, CATCH_FRAME):
            src = path.read_text()
            src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            stripped.append("\n".join(
                line.split("//")[0] for line in src.splitlines()))
        code = "\n".join(stripped).lower()
        for token in ("nofib", "criterion", "benchmark suite",
                      "exception-catch-unwind", "bracket_nev"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")

    def test_no_new_flags(self) -> None:
        if FLAG_REGISTRY.is_file():
            before = FLAG_REGISTRY.read_text()
            self.assertNotIn("segLiveUpdates", before)
            self.assertNotIn("slice-a", before.lower())


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    legs: dict[str, subprocess.CompletedProcess] = {}
    slot12_fast: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="slice-a-exc-unwind-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_probe(Path(tmpdir.name))
        legs: dict[str, subprocess.CompletedProcess] = {}
        for leg in ("decay", "unwind", "unbalanced", "corrupt",
                    "async", "caps"):
            proc = _run(classes, "ghcjvm.rts.SliceAExcUnwindProbe",
                        True, [leg])
            assert proc.returncode == 0, (f"probe {leg} failed:\\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            legs[leg] = proc
        slot12 = _run(classes,
                      "ghcjvm.rts.Slot12ExceptionUnwindSub2xCheck", True)
        assert slot12.returncode == 0, ("Slot12 fast failed:\\n"
                                        + (slot12.stdout or "")[-3000:])
        cls.classes = classes
        cls.legs = legs
        cls.slot12_fast = slot12
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): the decay, the 64-deep O(1) path, the 256 contract."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_decay_to_min_value(self) -> None:
        proc = ProbeCache.legs["decay"]
        vals = _metrics(proc.stdout or "")
        self.assertEqual(vals.get("seg-live-after-push"), 64.0)
        self.assertNotEqual(vals.get("gate-after-push"), float(-2**31))
        self.assertEqual(vals.get("seg-live-after-pop"), 0.0)
        self.assertEqual(vals.get("gate-after-pop"), float(-2**31))
        self.assertIn("ok slice-a-decay", proc.stdout or "")
        print("decay: push=64 gate-live, pop=0 gate=MIN_VALUE")

    def test_unwind_decay(self) -> None:
        proc = ProbeCache.legs["unwind"]
        vals = _metrics(proc.stdout or "")
        self.assertEqual(vals.get("seg-live-after-unwind"), 0.0)
        self.assertEqual(vals.get("gate-after-unwind"), float(-2**31))
        self.assertEqual(vals.get("raised-armed"), 1.0)
        print("unwind: 8 raise settlements decay to empty, raise armed")

    def test_caps_256(self) -> None:
        proc = ProbeCache.legs["caps"]
        vals = _metrics(proc.stdout or "")
        self.assertEqual(vals.get("max-apply-direct"), 256.0)
        self.assertEqual(vals.get("max-direct"), 24.0)
        print("caps: apply-direct=256 direct=24")

    def test_slot12_adopt_64(self) -> None:
        assert ProbeCache.slot12_fast is not None
        vals = _metrics(ProbeCache.slot12_fast.stdout or "")
        for key in ("s12-adopt-hits", "s12-adopt-lazy-hits",
                    "s12-adopt-wide-hits"):
            self.assertIn(key, vals, msg=f"missing {key}")
            self.assertEqual(vals[key], 64.0, msg=f"{key}={vals[key]}")
        print("adopt: 64/64/64 across compiled, narrow-lazy, wide-lazy")

    def test_no_lazy_catch_alloc_bytecode(self) -> None:
        assert ProbeCache.classes is not None
        javap = shutil.which("javap")
        self.assertIsNotNone(javap, msg="javap is required")
        assert javap is not None
        nested = sorted(ProbeCache.classes.glob("ghcjvm/rts/CatchFrame*.class"))
        self.assertTrue(nested, msg="no CatchFrame classes built")
        found_unwind = False
        for cls in nested:
            proc = subprocess.run(
                [javap, "-c", "-p", "-cp", str(ProbeCache.classes),
                 "ghcjvm.rts." + cls.stem],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, msg=f"javap {cls.stem}")
            out = proc.stdout or ""
            for name in ("unwindLazy(", "unwindLazyWide("):
                if name in out:
                    found_unwind = True
                    body = out.split(name, 1)[1].split("\n\n", 1)[0]
                    self.assertIsNone(
                        re.search(r": new\s+#\d+\s+// class \S*LazyCatchPop",
                                  body),
                        msg=f"{cls.stem} {name} allocates")
        self.assertTrue(found_unwind, msg="lazy unwind legs not found")
        print(f"bytecode: no LazyCatchPop alloc in {len(nested)} nestmates")


class NegativeTests(unittest.TestCase):
    """Negative (-): unbalanced/corrupt/async edges fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_unbalanced_clamps(self) -> None:
        proc = ProbeCache.legs["unbalanced"]
        vals = _metrics(proc.stdout or "")
        self.assertEqual(vals.get("seg-live-unbalanced"), 0.0)
        self.assertEqual(vals.get("gate-unbalanced"), float(-2**31))
        self.assertEqual(vals.get("seg-live-after"), 0.0)
        self.assertEqual(vals.get("gate-after"), float(-2**31))
        print("unbalanced: double pop clamps at zero, fiber stays usable")

    def test_corrupt_update_faults(self) -> None:
        proc = ProbeCache.legs["corrupt"]
        vals = _metrics(proc.stdout or "")
        self.assertEqual(vals.get("corrupt-status"), float(9.0),
                         msg=f"expected FAULT(9): {vals}")
        fault = str(vals.get("corrupt-fault", ""))
        self.assertIn("without a Thunk", fault, msg=f"fault={fault}")
        print("corrupt: non-Thunk updatee faults closed")

    def test_async_unwind_faults(self) -> None:
        proc = ProbeCache.legs["async"]
        vals = _metrics(proc.stdout or "")
        self.assertNotEqual(vals.get("async-status"), float(5.0),
                            msg="async unwind must not report RAISE")
        fault = str(vals.get("async-fault", ""))
        self.assertTrue(fault and fault != "None" and fault != "null",
                        msg="async unwind must record a fault")
        print("async: sync unwind under delivery faults closed")

    def test_checks_reject_args(self) -> None:
        assert ProbeCache.classes is not None
        for main in ("ghcjvm.rts.SliceAExcUnwindProbe",
                     "ghcjvm.rts.Slot12ExceptionUnwindSub2xCheck"):
            proc = _run(ProbeCache.classes, main, True, ["bogus"])
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"{main} accepted args")


if __name__ == "__main__":
    unittest.main()
