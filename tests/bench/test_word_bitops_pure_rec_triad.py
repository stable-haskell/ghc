# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the recursive word-bit wrapper loop in $pureRec.

The ``sfw_go`` wrapper loop (rebox one word, scrutinize two saturated
word-bit call sites with single-alternative unboxed cases and dead case
binders, loop back on the unboxed payloads) is admitted to a ``$pureRec``
worker whose hot path allocates nothing: no ``Con.W1``, no heap charge, no
``checkcast``, no ``getfield``, no ``Thunk.unwrapIfCon``. Three clean,
general fixes in ``PureWorkerLowering.java`` deliver it: re-enabled
data-alternative binder threading (with shadowed reference binders dropped
from the evaluated set), scalarization of single-alt unboxed ``dataCase``
over word-bit sites, and forwarding of non-escaping single-field ``ConRhs``
payloads into the site/data-case consumers. Frontend-shaped ``alg`` cases
carry no declared rep, so the case lane derives from the scrutinee value
lane with every downstream agreement gate exact. Everything keys on
constructor shapes, alternative counts, binder lanes, and evaluated-ness:
no workload, module, or symbol recognition beyond the pre-existing
call-site intrinsic tables.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the data-alt threading (plus the shadowed-ref removal), the
  scalar ``dataCase`` gate, the let-payload forwarder, and the ``alg``
  lane derivation; the committed ``WordBitWrapperPureRecCheck`` pins one
  ``$pureRec`` worker for ``sfw_go`` with zero ``NEW Con$W1`` and zero
  ``Thunk.unwrapIfCon`` on the hot path, a driver that invokes it, and
  ``Loader.check`` green on every module. A revert to the boxed path loses
  these markers and fails here.
* positive (``+``): every fixture links through the verifying loader and
  evaluates exactly, including ``0``/``minBound``/``maxBound`` word edges,
  alternating-bit constants, countdown edges (``0``, ``1``, many), and
  both word-bit families (int-returning pop-count, same-box byte-swap).
* negative (``-``): an aliased box keeps its box plus the legacy unwrap, a
  returned box materializes, a default arm keeps the result box, a live
  case binder keeps exactly the call-site box, and a site over a
  never-evaluated formal or over a shadowed lazy reference field keeps the
  guard edge (``unwrapIfCon`` plus ``instanceof``) while staying exact.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/WordBitWrapperPureRecCheck.java"

# Workload ids that must never shape the added optimization code
# (INV-QUAL-006: zero workload special-casing). Scoped to the added
# lines (tagged ``slot3 slice C``). Comments are stripped before
# scanning; only code literals count. Matching is whole-word: ordinary
# vocabulary (stack, Fiber) must not trip the gate.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "nqueens",
    "rbtree",
    "rb-tree",
    "bytestring",
    "json-parse",
    "bignum",
    "tak",
    "collatz",
    "primes",
    "word-bitops",
    "thunk-sieve",
)

CHANGE_TAG = "slot3 slice C"

# Regression markers: the threading re-enable, the shadowed-ref removal,
# the scalar gate, the payload forwarder, and the alg lane derivation.
# A revert of any optimization loses these.
REGRESSION_TOKENS = (
    "innerEval.remove",
    "tryScalarWordBitCase",
    "tryForwardPayload",
    "fwdPayload",
    "emitWordBitLong",
    "emitWordBitBox",
    "boxUseEscapes",
    "mentionsKey",
    "WordBitPrep",
    "scrutinee's value lane",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "hotSfwGo",
    "aliasingBox",
    "escapingLet",
    "multiAltBox",
    "liveBinderBox",
    "guardedFormal",
    "guardedShadow",
    "scanPureRec",
    "scanPure",
    "checkLoader",
    "mkSfwGo",
    "mkBoxDriver",
    "wantSfw",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok said: regression sfw_go admits one $pureRec worker",
    "ok said: regression sfw_go hot path needs no boxes",
    "ok said: regression sfw_go hot path needs no unwrap",
    "ok said: regression sfw_go hot path keeps the Long fast path",
    "ok said: regression driver invokes $pureRec",
    "ok said: positive sfw_go corpus exact",
    "ok said: positive aliasing corpus exact",
    "ok said: positive escaping corpus exact",
    "ok said: positive multi-alt corpus exact",
    "ok said: positive live-binder corpus exact",
    "ok said: positive guarded-formal corpus exact",
    "ok said: positive guarded-shadow corpus exact",
    "word-bit-wrapper-pure-rec-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok said: negative aliasing keeps two boxes and one unwrap",
    "ok said: negative escaping let keeps one box",
    "ok said: negative multi-alt keeps three boxes and no unwrap",
    "ok said: negative live binder keeps one box",
    "ok said: negative lazy formal keeps the guard",
    "ok said: negative shadowed field keeps the guard",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _added_lines() -> str:
    """Code lines around the change tag (the only lines this slice adds)."""
    lines = LOWERING.read_text(encoding="utf-8").splitlines()
    tagged = [i for i, l in enumerate(lines) if CHANGE_TAG in l]
    assert tagged, "change tag %r absent from %s" % (CHANGE_TAG, LOWERING)
    out = []
    for i in tagged:
        out.extend(lines[max(0, i - 10): i + 11])
    return "\n".join(out)


class WordBitWrapperPureRecFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The lowering changes and their Java check are in place."""
        for path in (LOWERING, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_added_lines(self) -> None:
        """INV-QUAL-006: no workload id shapes the added optimization."""
        code = _code_without_comments(_added_lines())
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "added optimization special-cases workload %r" % token)

    def test_no_benchmark_special_casing_in_check(self) -> None:
        """INV-QUAL-006: the committed check is workload-agnostic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "check special-cases workload %r" % token)

    def test_no_module_or_symbol_recognition_in_added_lines(self) -> None:
        """The gates key on shapes and lanes, never on names."""
        code = _code_without_comments(_added_lines())
        self.assertNotIn("getModule", code)
        self.assertNotIn("getName", code)
        self.assertNotIn("module()", code)

    def test_regression_markers_present(self) -> None:
        """The threading, scalar, forwarder, and derivation a revert loses."""
        codegen = LOWERING.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, codegen,
                          "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "WordBitWrapperPureRecCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders", "--enable-native-access=ALL-UNNAMED",
           "-cp", cp, "ghcjvm.compiler.WordBitWrapperPureRecCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaWordBitWrapperPureRecTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_positive_legs_pass(self) -> None:
        """Zero-box hot path, Loader.check, linked parity hold."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "WordBitWrapperPureRecCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL said:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Retained boxes, retained unwraps, and guards behave."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
