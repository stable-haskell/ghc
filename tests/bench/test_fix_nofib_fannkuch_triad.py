# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the batch-driver RTS exception CAF prune fix.

Incident: a shootout fannkuch-style workload faults its worker fiber on
the strict ``copyAddrToAddr#`` span refusal (a genuine one-byte-past
overlap read the pinned bounds checks keep refusing by design), and
fault recovery itself crashed: the main fiber, blocked on ``MVar``
takes whose producers died, receives the deadlock detector's
``blockedIndefinitelyOnMVar`` RTS placeholder, but the packaged program
jar had pruned the real exception CAF, so ``CafRegistry`` lookup missed
and the raw ``Con.C0`` (tag 1) placeholder was installed as the
``catch#`` handler argument. The handler typed at ``SomeException``
(single constructor, tag 1, three reference fields) checkcasts the
nullary placeholder to the wide shape and faults with
``ClassCastException: Con$C0 cannot be cast to Con$R3`` instead of
reporting the real exception.

Root cause: the warm batch driver's per-test ``.link.json`` pruning
rooted only the test closure plus the ``flushStdHandles`` root, so the
nine RTS exception CAFs the production ``Linker`` reaches as extra
roots were stripped from every program jar whose tests never reference
them statically. The fix seeds those nine caf-kind identities as fixed
per-test roots in ``computeReached`` (absent bindings skipped like the
linker's extra-root walk; transitive references followed; genuinely
missing references still refuse fail-closed).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: a caf-kind ``blockedIndefinitelyOnMVar`` binding with no
  test reference is reached by ``computeReached`` and survives
  ``applyPruning`` in the packaged manifest. The committed
  ``RtsExceptionCafPruneRootsCheck`` proves the exact pre-fix shape is
  pruned away (the async delivery then installs the raw placeholder).
* positive (``+``): all nine RTS exception identities are rooted when
  present, absent identities are skipped cleanly, and the walk follows
  a rooted CAF's transitive binding references.
* negative (``-``): a function-kind binding with an RTS identity is
  never rooted (caf-kind gate parity), and a rooted CAF with a
  genuinely missing transitive dependency still refuses fail-closed
  (D-139 parity).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/RtsExceptionCafPruneRootsCheck.java"

# Workload ids that must never shape the touched compiler code
# (INV-TEST-004: zero benchmark/symbol special-casing). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "mandel",
    "exact-reals",
    "hartel",
    "multiplier",
    "thunk-rbtree",
    "higher-order-pap",
    "fannkuch",
    "copyaddr",
)

# Regression markers: the fixed per-test roots the old prune lacks.
REGRESSION_TOKENS = (
    "RTS_EXCEPTION_CAF_IDENTITIES",
    "isRtsExceptionCaf",
    "blockedIndefinitelyOnMVar",
    "RTS exception CAFs are fixed per-test roots",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionCafRooted",
    "regressionPrunedManifestKeepsCaf",
    "positiveAllNineRooted",
    "positiveAbsentSkipped",
    "positiveTransitiveFollowed",
    "negativeFunctionKindDecoy",
    "negativeBrokenTransitiveRefuses",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok recr: regression caf-kind blockedIndefinitelyOnMVar rooted",
    "ok recr: regression pruned manifest keeps the CAF binding",
    "ok recr: positive all nine RTS exception CAFs rooted",
    "ok recr: positive absent identities skipped cleanly",
    "ok recr: positive transitive binding reference followed",
    "rts-exception-caf-prune-roots-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok recr: negative function-kind decoy never rooted",
    "ok recr: negative broken transitive dependency refuses fail-closed",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class PruneRootsFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The driver fix and its Java check are in place."""
        for path in (DRIVER, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no workload id shapes the touched driver code."""
        code = _code_without_comments(
            DRIVER.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, code,
                             "%s special-cases benchmark %r"
                             % (DRIVER.name, token))

    def test_regression_roots_present(self) -> None:
        """The fixed per-test exception CAF roots are in the driver."""
        text = DRIVER.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)

    def test_check_has_no_benchmark_ids(self) -> None:
        """INV-TEST-004: the check fixtures stay workload-generic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, code,
                             "%s names benchmark %r"
                             % (CHECK.name, token))


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "RtsExceptionCafPruneRootsCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check(
    main: str = "ghcjvm.compiler.RtsExceptionCafPruneRootsCheck",
) -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaPruneRootsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_positive_roots_reached_and_kept(self) -> None:
        """Fixed roots are reached and survive manifest pruning."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "RtsExceptionCafPruneRootsCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL recr:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Decoy and broken-dependency shapes fail closed."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
