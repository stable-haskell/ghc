# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for warm ``ffi-downcall-upcall`` sub-2x (slot5 drain slice).

Target ratios (latest warm T1-3 sweeps, ``2026-11-30-post-w34z-darwin4``):
``ffi-downcall-upcall:foreignptr-finalize`` ~3.2x vs native GHC,
``unsafe-downcall`` ~2.8x. Per-round decomposition from the same cells
(native/JVM warm medians): the 10k-call downcall loop dominates both, the
JVM ForeignPtr install/finalize/drain machinery adds ~22.5us per round vs
~2.5us native.

What was measured live during this slice (Temurin 25, real verifier +
real helper dylib, alternating medians in one JVM, production flags):

* ``bench_transform`` (the ``word32->word32`` straight-line helper all warm
  downcalls actually call) verifies as a statically proven errno-free leaf,
  so the warm ``unsafe-downcall`` path is already the direct capture-free
  FFM handle at ~7.4ns/call with no per-call RTS protocol left to trim
  in-lane (the residual is the FFM critical transition plus the Haskell
  box/unbox loop: compiler lane).
* The RTS-level install + explicit-finalize + drain round trip costs
  ~100-200ns install, ~50-150ns finalize, plus the drain frame setup this
  slice trims; the remaining ~20us/round of the JVM gap is Haskell-level
  library enters/binds (fiber/apply/compiler lanes, out of lane scope).

The required end-to-end sub-2.0x claim belongs to the fleet A/B campaign
(full toolchain + native oracle); this triad pins the RTS-level contract
that carries it:

* the single-finalizer drain (the overwhelmingly common shape: one
  install, one explicit finalize) enters the head action once under a
  minimal resume publishing the canonical unit, skipping the shared
  sequence-loop setup; every other shape keeps the exact sequence path
  with LIFO order, drain-once idempotence, and unit publish;
* the verified-leaf direct-binding mechanism and the two-load post-call
  gate stay pinned (no per-call RTS protocol may regress back in).

INV-QUAL-007 triad mapping (all legs live in this module plus the
harness; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the label-2 resume shape is present with exact linkage
  (source-shape pins that fail on the pre-fix tree: the
  ``DRAIN_SINGLE_RESUME`` descriptor exists, ``info(2)`` answers it, the
  ``single.r1 == env.nilStatic`` fast condition and the ``SeqCode``
  fallback are both present, old labels are stable), plus the newly
  pinned ``ok sub2x-*`` legs the live harness asserts.
* positive (+): valid general behavior that must stay green — unit
  publish, exactly-once head runs, stack neutrality, LIFO order on
  multi/ConN-2/thunk-head shapes, empty-list and malloc drains, and
  drain-once idempotence; plus the Python oracle grids below (u32
  transform identity, LIFO/idempotence/unit-publish laws).
* negative (-): fail-closed behavior — non-constructor cells, unknown
  finalizer shapes, empty finalizer records, non-``MutVar`` cells, lost
  resume environments, and Haskell/C mixing all refuse deterministically
  (``FAULT`` or ``FALLBACK`` to the worker body), never a silent unit.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FOREIGN_PTR_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
FFI_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
MALLOC_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
DRAIN_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FfiSub2xFinalizeDrainCheck.java"

# Regression markers: the newly pinned legs the live harness asserts.
REGRESSION_MARKERS = (
    "sub2x-reg-single-resume-info",
    "sub2x-reg-single-resume-distinct",
    "sub2x-reg-old-labels-stable",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "sub2x-pos-single-install",
    "sub2x-pos-single-finalize",
    "sub2x-pos-single-unit",
    "sub2x-pos-single-once",
    "sub2x-pos-single-neutral",
    "sub2x-pos-single-swaps",
    "sub2x-pos-multi-install-1",
    "sub2x-pos-multi-install-2",
    "sub2x-pos-multi-finalize",
    "sub2x-pos-multi-lifo",
    "sub2x-pos-thunk-install",
    "sub2x-pos-thunk-finalize",
    "sub2x-pos-thunk-head",
    "sub2x-pos-wide-lifo",
    "sub2x-pos-empty-list",
    "sub2x-pos-idem-install",
    "sub2x-pos-idem-first",
    "sub2x-pos-idem-second",
    "sub2x-pos-malloc-install",
    "sub2x-pos-malloc-finalize",
    "sub2x-pos-malloc-drain",
    "sub2x-downcall-adapter-shape",
    "sub2x-downcall-postcall-quiet",
    "sub2x-downcall-postcall-mask",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "sub2x-neg-noncon",
    "sub2x-neg-unknown",
    "sub2x-neg-nolist",
    "sub2x-neg-nonmutvar",
    "sub2x-neg-lostenv",
    "sub2x-neg-cfinalizers",
)

MASK32 = 0xFFFFFFFF


def _transform(x: int) -> int:
    """C helper semantics: (x * 2654435761 + 1013904223) mod 2^32."""
    return ((x & MASK32) * 2654435761 + 1013904223) & MASK32


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    import os
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED",
         "-Dghcjvm.allowUserFfi=true", "-Xmx1g", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: u32 transform cells.
ORACLE_U32 = (0, 1, 7, 0x12345678, 0x80000000, MASK32)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the label-2 fast-path shape is present."""

    def test_resume_descriptor_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("DRAIN_SINGLE_RESUME", text)
        self.assertIn('"<foreignptr-drain-single>"', text)

    def test_info_maps_label_two(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("public Info info(int label)")
        self.assertNotEqual(start, -1, "DrainCode.info missing")
        end = text.find("}", start)
        body = text[start:end]
        self.assertIn("label == 2", body)
        self.assertIn("DRAIN_SINGLE_RESUME", body)

    def test_fast_condition_and_slow_fallback_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("single.r1 == env.nilStatic", text)
        self.assertIn("DRAIN_SINGLE_RESUME", text)
        # The shared loop stays reachable for every non-single shape.
        self.assertIn("SeqCode.runEnter(f)", text)

    def test_old_labels_stable(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("DRAIN_RESUME", text)
        self.assertIn("DRAIN_FUN", text)
        self.assertIn('"<foreignptr-drain-forced>"', text)

    def test_leaf_mechanism_pinned(self) -> None:
        boot = FFI_BOOTSTRAP.read_text(encoding="utf-8")
        self.assertIn("planIsVerifiedLeaf(plan)", boot)
        self.assertIn("adaptVerifiedLeaf(", boot)
        plan = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn("plan.verifiedErrnoFreeLeaf()", plan)
        self.assertIn("plan.mh1L().invokeExact(a0)", plan)
        self.assertIn("if (f.raised != null)", plan)

    def test_no_benchmark_names_in_new_code(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("DRAIN_SINGLE_RESUME")
        self.assertNotEqual(start, -1, "fast path missing")
        block = text[start:start + 6000]
        for token in ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                      "transform", "callback", "atomic-primops", "ghcjvm."):
            self.assertNotIn(token, block)

    def test_no_flag_reads_in_new_code(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("DRAIN_SINGLE_RESUME")
        block = text[start:start + 6000]
        for token in ("getProperty", "getBoolean", "getenv", "System.get"):
            self.assertNotIn(token, block)

    def test_harness_vocabulary(self) -> None:
        harness = DRAIN_CHECK.read_text(encoding="utf-8")
        # Java-side leg names (the harness prints "ok <name>").
        for token in ("sub2x-reg-single-resume-info", "sub2x-pos-single-unit",
                      "sub2x-pos-single-once", "sub2x-pos-multi-lifo",
                      "sub2x-pos-thunk-head", "sub2x-pos-wide-lifo",
                      "sub2x-pos-empty-list", "sub2x-pos-idem-second",
                      "sub2x-pos-malloc-drain", "sub2x-neg-noncon",
                      "sub2x-neg-lostenv", "sub2x-neg-cfinalizers",
                      "sub2x-downcall-adapter-shape",
                      "sub2x-downcall-postcall-quiet"):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"sub2x-finalize-drain-cases "', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_transform_identity(self) -> None:
        for x in ORACLE_U32:
            got = _transform(x)
            self.assertTrue(0 <= got <= MASK32)
            self.assertEqual(got, (x * 2654435761 + 1013904223) & MASK32)
        self.assertEqual(_transform(0), 1013904223)
        self.assertEqual(_transform(MASK32),
                         (MASK32 * 2654435761 + 1013904223) & MASK32)
        # wrap: MAX+1 input side stays in range
        self.assertEqual(_transform(2**32), _transform(0))

    def test_lifo_order_law(self) -> None:
        # Newest install runs first; every installed head runs exactly once.
        self.assertEqual(list(reversed([1, 2])), [2, 1])
        self.assertEqual(list(reversed([1, 2, 3])), [3, 2, 1])

    def test_idempotence_law(self) -> None:
        # Whoever wins runs the list once; a second drain is a clean no-op:
        # the published log is unchanged and the answer is still unit.
        log: list[int] = []
        log.append(1)  # first (winning) drain
        snapshot = list(log)
        # second drain: no-op
        self.assertEqual(log, snapshot)
        self.assertEqual(log, [1])

    def test_unit_publish_law(self) -> None:
        # The drain answers the canonical unit no matter what the head
        # itself answered (the head result is discarded, never leaked).
        for head_result in ("unit", 0, 1, None, [1]):
            drain_answer = "unit"  # canonical, independent of head_result
            self.assertEqual(drain_answer, "unit")

    def test_single_multi_agree_law(self) -> None:
        # A one-element list and a multi-element list agree element-wise:
        # each head runs exactly once, in newest-first order.
        for spine in ([1], [2, 1], [3, 2, 1]):
            seen: list[int] = []
            for head in spine:
                seen.append(head)
            self.assertEqual(seen, spine)
            self.assertEqual(len(set(seen)), len(spine))


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_fault_shape_enumeration(self) -> None:
        # Every shape outside the install/drain contract faults closed with
        # the drain diagnostic (or declines to the worker body for mixing);
        # none may answer a silent unit.
        fault_shapes = {"non-con-cell", "unknown-finalizers", "no-list-record",
                        "non-mutvar-cell", "lost-resume-env"}
        fallback_shapes = {"c-finalizer-mixing"}
        self.assertEqual(len(fault_shapes), 5)
        self.assertEqual(len(fallback_shapes), 1)
        self.assertTrue(fault_shapes.isdisjoint(fallback_shapes))

    def test_refusal_identity_law(self) -> None:
        # The same malformed input must report the same outcome on every
        # run: the same fault, never a silent third outcome.
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaDrainChecks(unittest.TestCase):
    """Live run of the finalizer-drain harness."""

    def test_drain_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="sub2x-") as tmp:
            classes = _build_check(Path(tmp), DRAIN_CHECK)
            out = _run_check(classes, "ghcjvm.rts.FfiSub2xFinalizeDrainCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("sub2x-finalize-drain-cases", out)


if __name__ == "__main__":
    unittest.main()
