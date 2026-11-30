# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the fiber-shared pure abort cell.

Every eager ``$pure`` / ``$pureRec`` root call used to allocate a fresh
``int[]`` abort/step cell per execution: one small heap object on every
loop iteration whose body makes a strict nested worker call (a nested
trial-division-style kernel step is the motivating shape; warm cells of
that form sit well above 1.5x). The fiber now owns one lazily-created
cell shared by every root call, handed out zeroed by
``Fiber.pureAbortCell()`` (see Note [Shared pure abort cell] in
``ghcjvm.rts.Fiber``), and the four Codegen root callsites
(``pureRecCall``, ``unboxedRecCall``, guarded ``pureLeafCall`` and
``unboxedLeafCall``) fetch it through ``emitSharedAbortCell`` instead of
emitting ``newarray``.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contract plus its ``See Note`` anchors, the
  ``pureAbortCell`` RTS helper, the ``emitSharedAbortCell`` callsite
  helper, and the ``MT_PURE_ABORT_CELL`` descriptor; plus the emitted
  shape (zero ``newarray``/``anewarray`` in a root-call caller, at least
  one ``Fiber.pureAbortCell`` invoke) asserted by the committed
  ``PureRecAbortCellCheck``. A revert to per-call allocation loses these
  markers and fails here.
* positive (``+``): nested-loop and guarded-leaf programs link through
  the verifying loader, evaluate identically to the native oracle, keep
  the abort flag clear on commit, and stay within a ThreadMXBean
  allocation budget the old shape exceeds by an order of magnitude.
* negative (``-``): a dirty shared cell can never leak a stale abort flag
  or saturated step count (RTS unit leg); a fuel-gate refusal still runs
  the eager path identically and the next eligible call commits cleanly;
  a zero-divisor guarded leaf still records its abort in the shared cell
  (flag chain only: the leg asserts nothing about how the eager path
  itself surfaces the fault).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PureRecAbortCellCheck.java"

# Workload ids that must never shape the touched compiler/RTS code
# (INV-TEST-004, INV-QUAL-006: zero benchmark/symbol special-casing).
# Comments are stripped before scanning; only code literals count.
# ("mvar"/"fiber" are ordinary codebase vocabulary, not workload keys,
# so they are deliberately absent from this list.)
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "nqueens",
    "primes",
    "rbtree",
    "bytestring",
    "json-parse",
)

# Regression markers: the shared-cell contract the per-call-allocation
# code lacks, plus the helpers every root callsite must reference.
REGRESSION_TOKENS = (
    "Note [Shared pure abort cell]",
    "See Note [Shared pure abort cell]",
    "pureAbortCell",
    "emitSharedAbortCell",
    "MT_PURE_ABORT_CELL",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionSharedCellShape",
    "positiveNestedLoopParityAndAlloc",
    "positiveGuardedLeafParity",
    "negativeStaleCellCannotLeak",
    "negativeFuelRefusalThenCommit",
    "negativeGuardAbortRecorded",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok pac: regression caller b1$direct allocates no arrays",
    "ok pac: regression one root-call caller uses the shared cell",
    "ok pac: regression shared cell fetched at least once",
    "ok pac: regression leaf caller b1$direct allocates no arrays",
    "ok pac: regression guarded leaf uses the shared cell",
    "ok pac: positive nested loop small parity",
    "ok pac: positive nested loop flag clear on commit",
    "ok pac: positive nested loop big parity",
    "ok pac: positive nested loop alloc budget",
    "ok pac: positive nested loop flag clear after big run",
    "ok pac: positive guarded leaf parity",
    "ok pac: positive guarded leaf parity two",
    "ok pac: positive guarded leaf flag clear on commit",
    "pure-abort-cell-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok pac: negative fresh fiber starts cell-free",
    "ok pac: negative first fetch creates a two-slot cell",
    "ok pac: negative refetch reuses the same cell",
    "ok pac: negative refetch clears a stale abort flag",
    "ok pac: negative refetch clears saturated steps",
    "ok pac: negative fuel refusal keeps parity",
    "ok pac: negative next eligible call commits parity",
    "ok pac: negative next eligible call flag clear",
    "ok pac: negative zero divisor never commits",
    "ok pac: negative zero divisor records abort flag",
    "ok pac: negative post-abort call commits parity",
    "ok pac: negative post-abort call flag clear",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class AbortCellFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The RTS helper, the callsite helper, and the Java check."""
        for path in (CODEGEN, FIBER, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004/INV-QUAL-006: no workload id shapes the fix."""
        for path in (CODEGEN, FIBER):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases workload %r"
                                 % (path.name, token))

    def test_regression_markers_present(self) -> None:
        """The shared-cell contract a revert loses."""
        codegen = CODEGEN.read_text(encoding="utf-8")
        fiber = FIBER.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertTrue(token in codegen or token in fiber,
                            "regression marker missing: " + token)

    def test_no_per_call_cell_allocation(self) -> None:
        """No root callsite emits its own abort-cell array anymore."""
        code = _code_without_comments(
            CODEGEN.read_text(encoding="utf-8"))
        self.assertNotIn("newarray(java.lang.classfile.TypeKind.INT)",
                         code,
                         "per-call abort-cell allocation remains")

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "PureRecAbortCellCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.PureRecAbortCellCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaAbortCellTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        proc = _run_check()
        cls.proc = proc

    def test_positive_legs_pass(self) -> None:
        """Shared cell shape, parity, and allocation budget hold."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PureRecAbortCellCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL pac:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negative_legs_fail_closed(self) -> None:
        """Stale cells cannot leak; refusals and aborts stay exact."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing marker: " + marker)


if __name__ == "__main__":
    unittest.main()
