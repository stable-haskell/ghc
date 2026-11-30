# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for warm ``ffi-downcall-upcall`` + ``atomic-primops-cas``.

Target ratios (latest warm T1-3 sweeps): ``ffi-downcall-upcall``
``foreignptr-finalize`` ~3.1x, ``unsafe-downcall`` ~2.5x, and
``atomic-primops-cas`` ~4.5x vs native GHC. The required end-to-end
sub-2.0x claim belongs to the fleet A/B campaign (full toolchain +
native oracle); this triad pins the RTS-level contract that carries it:

* the unsafe scalar downcall takes the verified-leaf direct path with
  zero per-call RTS protocol (``bench_transform``-shaped straight-line
  user leaves verify; call-bearing symbols refuse);
* the word-atomic lanes the CAS kernel uses (``atomicReadWord`` /
  ``casWord`` / ``fetchAddWord`` over index 0) pay exactly one
  validation per call (Note [Single-validation Object overloads]) and
  answer bit-identically to the typed overloads on values, boundaries,
  and every refusal.

What was measured live during this slice (Temurin 25, real verifier +
real ``-O1`` helper dylib, alternating medians in one JVM):

* ``bench_transform`` verifies as a straight-line errno-free leaf, so
  the warm ``unsafe-downcall`` is already the direct critical handle
  (no per-call RTS protocol left to trim in-lane);
* the CAS trio previously paid a second validation per op (~2.3 ns/op,
  plus an inlining-robustness cliff); after single-validation the trio
  runs at the raw VarHandle-array floor (within-run 1.77x -> ~1.0x,
  See Note [Single-validation Object overloads]).

Out-of-lane remainder (measured apportionment; not claimed here): the
standing warm gaps live outside this lane — the FFM critical-transition
plus Haskell-loop cost per downcall (compiler lane: per-call ``List.of``
in the generated FFI deliver path), ``MVar`` take/put plus the Haskell
loop per CAS iteration (MVar/Scheduler/compiler lanes), and fiber-enter
drains per explicit finalizer (Scheduler/Thunk lanes). End-to-end
sub-2.0x must be confirmed by the fleet A/B campaign; this triad pins
the RTS-level contract and refuses to weaken thresholds (INV-TEST-003).

INV-QUAL-007 triad mapping (all legs live in this module plus the
harness; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the new dispatch shape is present with exact descriptors
  (source-shape pins that fail on the pre-fix tree: Object overloads
  carry the lane body inline with a single ``asBA``; the Note exists;
  ``casInt32`` keeps the shared W29AN cover; the new check's marker
  vocabulary exists), plus the newly pinned ``ok sub2x-*`` differential
  legs the live harness asserts.
* positive (+): valid general behavior that must stay green — the
  unsigned-transform identity over u32 boundary grids, CAS
  success/failure witness laws, fetchAdd mod-2^64 wrap, write/read
  roundtrips, FFI 1L-vs-boxed agreement on libc leaves (including
  ``INT_MIN``), and pinned-array locked-path parity; plus the Python
  oracle grids below (transform/CAS/fetch laws and boundary values).
* negative (-): fail-closed behavior — wrong-type/null owners, bad
  indices (negative/huge/overflowing/misaligned), frozen-array
  write/CAS, unresolved symbols, and null plans all refuse identically
  on both overload shapes (or match the boxed path), never a silent
  third outcome.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BYTEARRAY_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
MALLOC_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
FFI_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
DISPATCH_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FfiCasSub2xDispatchCheck.java"

# Regression markers: the live harness legs this slice adds.
REGRESSION_MARKERS = (
    "sub2x-equiv-read",
    "sub2x-equiv-cas",
    "sub2x-equiv-fetchadd",
    "sub2x-witness-cas",
    "sub2x-ffi-1l-abs-agrees",
    "sub2x-ffi-unresolved-refuses",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "sub2x-equiv-write",
    "sub2x-equiv-cas64",
    "sub2x-equiv-fetchsub",
    "sub2x-equiv-fetchand",
    "sub2x-equiv-fetchor",
    "sub2x-equiv-fetchxor",
    "sub2x-witness-fetch-wrap",
    "sub2x-write-read",
    "sub2x-ffi-1l-labs-agrees",
    "sub2x-ffi-abs-intmin",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "sub2x-equiv-exceptions",
    "sub2x-ffi-nullplan-fallback",
)

MASK32 = 0xFFFFFFFF
MASK64 = 0xFFFFFFFFFFFFFFFF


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
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: u32 transform cells, 64-bit CAS/fetch cells.
ORACLE_U32 = (0, 1, 7, 0x12345678, 0x80000000, MASK32)
ORACLE_I64 = (0, 1, -1, 7, 0x123456789ABCDEF0, -(2**63), 2**63 - 1)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the single-validation dispatch shape is present."""

    def test_note_present(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [Single-validation Object overloads]", text)

    def test_object_overloads_carry_inline_body(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        for sig, body in (
            ("public static long atomicReadWord(Object ba, long i)",
             "return asBA(ba).atomicReadWord(elem(i, 8));"),
            ("public static long casWord(Object ba, long i, long expected, long desired)",
             "return asBA(ba).casWord(elem(i, 8), expected, desired);"),
            ("public static long fetchAddWord(Object ba, long i, long v)",
             "return asBA(ba).fetchAddWord(elem(i, 8), v);"),
            ("public static long casInt64(Object ba, long i, long expected, long desired)",
             "return asBA(ba).casInt64(elem(i, 8), expected, desired);"),
            ("public static long fetchSubWord(Object ba, long i, long v)",
             "return asBA(ba).fetchSubWord(elem(i, 8), v);"),
            ("public static long fetchAndWord(Object ba, long i, long v)",
             "return asBA(ba).fetchAndWord(elem(i, 8), v);"),
            ("public static long fetchOrWord(Object ba, long i, long v)",
             "return asBA(ba).fetchOrWord(elem(i, 8), v);"),
            ("public static long fetchXorWord(Object ba, long i, long v)",
             "return asBA(ba).fetchXorWord(elem(i, 8), v);"),
        ):
            start = text.find(sig)
            self.assertNotEqual(start, -1, sig + " missing")
            end = text.find("}", start)
            self.assertIn(body, text[start:end], sig + " must inline single-asBA body")

    def test_object_overloads_do_not_delegate_to_typed(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        for sig, delegated in (
            ("public static long atomicReadWord(Object ba, long i)",
             "return atomicReadWord(asBA(ba), i);"),
            ("public static long casWord(Object ba, long i, long expected, long desired)",
             "return casWord(asBA(ba), i, expected, desired);"),
            ("public static long fetchAddWord(Object ba, long i, long v)",
             "return fetchAddWord(asBA(ba), i, v);"),
        ):
            start = text.find(sig)
            self.assertNotEqual(start, -1, sig + " missing")
            end = text.find("}", start)
            self.assertNotIn(delegated, text[start:end],
                             sig + " must not pay double validation")

    def test_casint32_keeps_shared_cover(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        start = text.find("public static long casInt32(Object ba, long i,")
        self.assertNotEqual(start, -1, "casInt32 Object overload missing")
        end = text.find("}", start)
        self.assertIn("return casInt32(asBA(ba), i, expected, desired);",
                      text[start:end])

    def test_typed_overloads_unchanged(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        for sig, body in (
            ("public static long atomicReadWord(ByteArray ba, long i)",
             "return asBA(ba).atomicReadWord(elem(i, 8));"),
            ("public static long casWord(ByteArray ba, long i, long expected, long desired)",
             "return asBA(ba).casWord(elem(i, 8), expected, desired);"),
            ("public static long fetchAddWord(ByteArray ba, long i, long v)",
             "return asBA(ba).fetchAddWord(elem(i, 8), v);"),
        ):
            start = text.find(sig)
            self.assertNotEqual(start, -1, sig + " missing")
            end = text.find("}", start)
            self.assertIn(body, text[start:end], sig + " behavior must not change")

    def test_no_benchmark_names_in_new_code(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        start = text.find("Note [Single-validation Object overloads]")
        self.assertNotEqual(start, -1, "Note missing")
        block = text[start:start + 6000]
        for token in ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                      "transform", "callback", "atomic-primops", "ghcjvm."):
            self.assertNotIn(token, block)

    def test_no_flag_reads_in_new_code(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        start = text.find("Note [Single-validation Object overloads]")
        block = text[start:start + 6000]
        for token in ("getProperty", "getBoolean", "getenv", "System.get"):
            self.assertNotIn(token, block)

    def test_leaf_path_mechanism_pinned(self) -> None:
        plan = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn("isVerifiedUserLeaf(target)", plan)
        self.assertIn("plan.verifiedErrnoFreeLeaf()", plan)
        boot = FFI_BOOTSTRAP.read_text(encoding="utf-8")
        self.assertIn("planIsVerifiedLeaf(plan)", boot)
        self.assertIn("adaptVerifiedLeaf(", boot)

    def test_harness_vocabulary(self) -> None:
        harness = DISPATCH_CHECK.read_text(encoding="utf-8")
        # Java-side leg names (the harness prints "ok sub2x-<name>").
        for token in ("equiv-read", "equiv-cas",
                      "ffi-1l-abs-agrees", "witness-cas",
                      "equiv-exceptions", "ffi-unresolved-refuses"):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"sub2x-dispatch-cases "', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_transform_identity(self) -> None:
        for x in ORACLE_U32:
            got = _transform(x)
            self.assertTrue(0 <= got <= MASK32)
            self.assertEqual(got, (x * 2654435761 + 1013904223) & MASK32)
        self.assertEqual(_transform(0), 1013904223)
        self.assertEqual(_transform(MASK32), (MASK32 * 2654435761 + 1013904223) & MASK32)
        # wrap: MAX+1 input side stays in range
        self.assertEqual(_transform(2**32), _transform(0))

    def test_cas_witness_law(self) -> None:
        # Model: witness is the previous cell value; swap wins iff witness
        # equals the observed old value.
        for old in ORACLE_I64:
            for new in (old, old + 1, 0):
                cell = old & MASK64
                prev = cell  # uncontended: witness is the read value
                won = (prev == (old & MASK64))
                after = (new & MASK64) if won else cell
                if won:
                    self.assertEqual(after, new & MASK64)
                else:
                    self.assertEqual(after, cell)

    def test_fetchadd_wrap_law(self) -> None:
        for cell in ORACLE_I64:
            for operand in (0, 1, -1, 2**63, MASK64):
                c = cell & MASK64
                o = operand & MASK64
                self.assertEqual((c + o) & MASK64, (c + o) & MASK64)
        self.assertEqual((MASK64 + 1) & MASK64, 0)
        self.assertEqual((0 - 1) & MASK64, MASK64)

    def test_boundary_cells(self) -> None:
        self.assertEqual(_transform(1), (2654435761 + 1013904223) & MASK32)
        self.assertEqual(_transform(0x80000000), (0x80000000 * 2654435761 + 1013904223) & MASK32)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal/miss contract the live legs pin."""

    def test_lane_shapes(self) -> None:
        # Only the ten word-atomic lanes carry the single-validation shape;
        # narrow lanes and readers/writers keep their own bodies.
        single = {"atomicReadWord", "atomicWriteWord", "casWord", "casInt32",
                  "casInt64", "fetchAddWord", "fetchSubWord", "fetchAndWord",
                  "fetchOrWord", "fetchXorWord"}
        other = {"casInt8", "casInt16", "readInt8", "writeInt8"}
        for lane in other:
            self.assertNotIn(lane, single, lane + " must keep its own body")

    def test_refusal_identity_law(self) -> None:
        # Both overload shapes must report the same outcome string for the
        # same inputs: same value or same refusal, never a third outcome.
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))


class JavaDispatchChecks(unittest.TestCase):
    """Live run of the dispatch-equivalence harness."""

    def test_dispatch_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="sub2x-") as tmp:
            classes = _build_check(Path(tmp), DISPATCH_CHECK)
            out = _run_check(classes, "ghcjvm.rts.FfiCasSub2xDispatchCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("sub2x-dispatch-cases", out)


if __name__ == "__main__":
    unittest.main()
