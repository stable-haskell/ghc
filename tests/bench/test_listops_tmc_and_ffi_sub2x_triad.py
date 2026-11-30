# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Lane slot5 (ListOps TMC twins + FFI sub-2x pins).

Two disjoint RTS targets, one lane:

1. ``ListOps.replacePrefixEvaluated`` TMC defect: the prefix re-read lane
   hard-cast its cursor to ``Con.R2``, so any TMC-built ``[Char]`` spine
   (``Con.TmcR2`` twins, same constructor ``Info``) either refused with
   ``NO_PROGRESS`` in the scan or risked ``ClassCastException:
   Con$TmcR2 cannot be cast to Con$R2``. The lane now reads through
   ``asConsAny`` / ``consHead`` / ``consTail``: the ``Con.R2`` fast path
   keeps direct field reads and sealed ``TmcR2`` twins read through
   ``Con.ref(int)``. Fully general (no benchmark, symbol, or constant
   special-casing), no new flags, every doubt still fails closed with
   ``NO_PROGRESS``.

2. ``ffi-downcall-upcall`` verifier gate + ``ForeignPtrOps`` install
   surface: Java-level microbench evidence shows the per-call unsafe
   scalar downcall for a verified user-library leaf is already optimal
   (verified-leaf ``critical(false)`` handle bound directly at the
   ``invokedynamic`` site, ~2x raw FFM at the call level), so these legs
   pin the gate that keeps it fast — the hermetic ELF accept/refuse
   boundary of ``StaticCLeafVerifier`` — plus the Ops-layer ForeignPtr
   install/refusal surface. No root, lifetime, pinning, errno, or
   ``INV-FFI-001/002`` guard is relaxed anywhere.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: TMC ``[Char]`` replace reaches ``DONE`` with the exact
  value and charge (fails pre-fix with ``NO_PROGRESS``), TMC needle and
  replacement included; source pins (``asConsAny`` present, zero hard
  ``(Con.R2)`` casts left in ``ListOps.java``) fail on the pre-fix tree.
* positive (+): the ``R2`` fast path keeps exact value/charge/identity
  behavior, TMC zero-match shares the spine, mixed ``R2``/``TmcR2``
  spines read end to end, ForeignPtr installs accumulate LIFO, and the
  synthetic pure-leaf image verifies.
* negative (-): non-list heads, unevaluated thunks, and out-of-range
  lengths refuse with ``NO_PROGRESS`` and untouched registers;
  null/non-Con ForeignPtr shapes decline with ``FALLBACK``; call-
  containing images, unknown/errno spellings, truncated images, and
  machine/code mismatches refuse verification.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LIST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ListOps.java"
SLOT5_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Slot5ListOpsTmcAndFfiSub2xCheck.java"

# Regression legs: TMC twins take the fast path (fail pre-fix).
REGRESSION_MARKERS = (
    "slot5-reg-tmc-replace-done",
    "slot5-reg-tmc-replace-value",
    "slot5-reg-tmc-replace-charge",
    "slot5-reg-tmc-needle-repl-done",
    "slot5-reg-tmc-needle-repl-value",
)

# Positive legs: unchanged R2 behavior, TMC/mixed reads, ForeignPtr LIFO,
# verifier accept.
POSITIVE_MARKERS = (
    "slot5-pos-r2-replace-done",
    "slot5-pos-r2-replace-value",
    "slot5-pos-r2-replace-charge",
    "slot5-pos-r2-zero-match-shares",
    "slot5-pos-r2-zero-match-charge",
    "slot5-pos-tmc-zero-match-shares",
    "slot5-pos-mixed-spine-done",
    "slot5-pos-mixed-spine-value",
    "slot5-pos-fptr-install-1",
    "slot5-pos-fptr-install-2",
    "slot5-pos-fptr-accumulates-lifo",
    "slot5-pos-verifier-arch",
    "slot5-pos-verifier-leaf",
)

# Negative legs: fail-closed refusals on every lane.
NEGATIVE_MARKERS = (
    "slot5-neg-nonlist-head",
    "slot5-neg-thunk",
    "slot5-neg-overlong-needle",
    "slot5-neg-empty-needle",
    "slot5-neg-fptr-null-fiber",
    "slot5-neg-fptr-null-fin",
    "slot5-neg-fptr-noncon",
    "slot5-neg-verifier-call",
    "slot5-neg-verifier-name",
    "slot5-neg-verifier-errno-name",
    "slot5-neg-verifier-truncated",
    "slot5-neg-verifier-machine",
)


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


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str) -> str:
    run = subprocess.run(
        [shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


def _py_replace(ds: str, needle: str, repl: str) -> str:
    """Reference: greedy non-overlapping prefix replacement over codepoints."""
    out: list[str] = []
    i = 0
    while i < len(ds):
        if needle and ds.startswith(needle, i):
            out.append(repl)
            i += len(needle)
        else:
            out.append(ds[i])
            i += 1
    return "".join(out)


# Positive (+) oracle grid: the replace identities the live legs assert.
ORACLE_CASES = (
    ("abcd", "bc", "ZZ", "aZZd"),
    ("abcd", "qq", "ZZ", "abcd"),
    ("aaaa", "aa", "b", "bb"),
    ("abcabc", "abc", "x", "xx"),
    ("", "bc", "ZZ", ""),
    ("abc", "abcd", "ZZ", "abc"),
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the TMC-tolerant read shape is present (fails pre-fix)."""

    def test_helpers_present(self) -> None:
        text = LIST_OPS.read_text(encoding="utf-8")
        self.assertIn("static Con asConsAny(Object cell, Info infoCons)", text)
        self.assertIn("static Object consHead(Con cons)", text)
        self.assertIn("static Object consTail(Con cons)", text)

    def test_no_hard_r2_cast_anywhere(self) -> None:
        text = LIST_OPS.read_text(encoding="utf-8")
        self.assertNotIn("(Con.R2)", text)

    def test_replace_uses_tolerant_reads(self) -> None:
        text = LIST_OPS.read_text(encoding="utf-8")
        start = text.find("static int replacePrefixEvaluated(")
        self.assertNotEqual(start, -1, "replace lane missing")
        # The lane body runs to the next top-level method; bound generously.
        body = text[start:start + 12000]
        for token in ("asConsAny", "consHead(cons)", "consTail(cons)"):
            self.assertIn(token, body)

    def test_no_benchmark_names_in_lane(self) -> None:
        text = LIST_OPS.read_text(encoding="utf-8")
        start = text.find("static Con asConsAny(")
        self.assertNotEqual(start, -1)
        body = text[start:start + 2500]
        for token in ("bench_", "bench-", "ffi-downcall", "transform",
                      "getProperty", "getBoolean", "getenv"):
            self.assertNotIn(token, body)

    def test_harness_vocabulary(self) -> None:
        harness = SLOT5_CHECK.read_text(encoding="utf-8")
        for token in ("tmcCharList", "asConsAny", "TmcR2", "slot5-reg-",
                      "slot5-pos-", "slot5-neg-", "elfImage",
                      "isVerifiedErrnoFreeLeafImage"):
            self.assertIn(token, harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the replace identities the live legs assert."""

    def test_oracle_identities(self) -> None:
        for ds, needle, repl, want in ORACLE_CASES:
            self.assertEqual(_py_replace(ds, needle, repl), want,
                             f"ds={ds!r} needle={needle!r}")

    def test_oracle_non_overlap(self) -> None:
        # Greedy left-to-right: "aa" in "aaa" matches once, leaving "a".
        self.assertEqual(_py_replace("aaa", "aa", "b"), "ba")
        self.assertEqual(_py_replace("abc", "", "ZZ"), "abc")


class NegativeLaws(unittest.TestCase):
    """Negative (-): the fail-closed contract the live legs pin."""

    def test_refusal_leaves_registers(self) -> None:
        # Every NO_PROGRESS lane in replacePrefixEvaluated returns without
        # touching f.r[0]; the live slot5-neg-* legs assert this per shape.
        text = LIST_OPS.read_text(encoding="utf-8")
        start = text.find("static int replacePrefixEvaluated(")
        self.assertNotEqual(start, -1)
        contract = text[max(0, start - 2500):start + 12000]
        self.assertIn("with registers untouched", contract)

    def test_verifier_laws(self) -> None:
        # Fail-closed laws: unknown names, errno spellings, truncated
        # images, and machine/code mismatches never verify.
        harness = SLOT5_CHECK.read_text(encoding="utf-8")
        for token in ("slot5-neg-verifier-call", "slot5-neg-verifier-name",
                      "slot5-neg-verifier-errno-name",
                      "slot5-neg-verifier-truncated",
                      "slot5-neg-verifier-machine"):
            self.assertIn(token, harness)


class JavaSlot5Checks(unittest.TestCase):
    """Live run of the slot5 TMC + FFI harness."""

    def test_slot5_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot5-") as tmp:
            classes = _build_check(Path(tmp), SLOT5_CHECK)
            out = _run_check(
                classes, "ghcjvm.rts.Slot5ListOpsTmcAndFfiSub2xCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("slot5-listops-tmc-and-ffi-sub2x-cases", out)


if __name__ == "__main__":
    unittest.main()
