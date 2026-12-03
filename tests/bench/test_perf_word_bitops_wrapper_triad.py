# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(word-bitops-wrapper-p0).

Warm-slowdown lane: ``word-bitops:wrapper`` is 4.43x and ``primes:default``
2.81x in the latest baseline. Prior work established that the module-local
small-wrapper and forwarder passes already fire fully on the real
``word-bitops`` JSTG (zero intra-module wrapper calls remain) and that
``primes`` is already primop-direct post-pipeline, so the residual lives in
cross-module call-site lowering and the boxed flooring-division path.

General-purpose Codegen coverage added here (zero benchmark/symbol
special-casing, zero new flags):

* ``emitBaseBitsCallSite`` admits the ``$fFiniteBits*``
  ``countLeadingZeros``/``countTrailingZeros`` selectors over all six
  fixed-width dictionaries (the ``Int``/``Word`` families in both the Bits
  and Word modules), with 32-bit lanes counted via ``Integer.*Zeros`` and
  wide lanes via ``Long.*Zeros``. Previously only ``$fBits*`` selectors and
  the two byte-swaps had this info-identity path, so the two zero-count
  selectors fell back to the full imported call whenever the
  ``ImportBootstrap``-gated unary path declined.
* Every site on that path scalarizes when its continuation scrutinizes
  exactly the result box (the same shape the two pre-existing scalarizing
  call-site paths accept); live binders and unknown shapes keep the box.
* Boxed ``divInt``/``modInt`` sites inline the flooring adjustment with the
  exact ``java.lang.Math`` formula instead of a static call, keeping the
  zero-divisor and ``MIN_VALUE / -1`` guards on the reference body.
* A caller-proven WHNF argument to the pre-existing unary
  bit-manipulation fast path skips the ``Thunk.unwrapIfCon`` round trip
  (the RTS unwrap is the identity on every non-thunk); anything else keeps
  the legacy unwrap.

INV-QUAL-007 triad mapping:

* regression: the new admission shapes absent pre-fix (the ``opClz`` /
  ``$fFiniteBits`` / ``divDone`` markers, the ``FiniteBitsCallSiteCheck``
  harness), asserted present post-fix and asserted absent at the
  pre-change parent resolved via ``git log --reverse --format=%P -S
  <marker>`` (``HEAD`` while the fix is uncommitted, never a bare ``HEAD:``
  once committed).
* positive (+): the live Java differentials (wide/narrow zero-count edges
  vs the JDK references on every path, the flooring sign grid vs
  ``Math.floorDiv``/``Math.floorMod`` including ``MIN_VALUE``, the
  proven/fast-path runtime agreement), and the allocation pins (scalar
  sites allocate no boxes).
* negative (-): refusals fail closed (unknown dictionaries, methods, and
  modules, arity mismatches, live case binders, zero divisors), plus the
  INV-QUAL-006 scan (no benchmark-id gating, no new ``-Dghcjvm.*`` flags;
  the flag-sprawl audit reports no new/unknown flag from this lane, while
  its pre-existing registry drift owned by other tracks is reported, not
  hidden).

No timing assertions: this module pins the mechanism (identical answers,
intact refusals, inlined emission, general admission), not wall-clock
ratios. This module never skips: an unavailable JDK or unbuilt classes
fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FiniteBitsCallSiteCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (CODEGEN,)
NEW_CHECKS = (CHECK,)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("opClz", CODEGEN),
    ("$fFiniteBits", CODEGEN),
    ("divDone", CODEGEN),
    ("modDone", CODEGEN),
    ("m.knownWhnf.contains(arg.local())", CODEGEN),
    ("FiniteBitsCallSiteCheck", CHECK),
    ("fbits-wide-admission-intrinsified", CHECK),
    ("fbits-divmod-inline-exact", CHECK),
)

# Positive legs the live harness must print (both JVM modes).
POSITIVE_MARKERS = (
    "fbits-wide-admission-intrinsified",
    "fbits-scalar-elides-boxes",
    "fbits-narrow-admission-intrinsified",
    "fbits-divmod-inline-exact",
    "fbits-proven-arg-skips-unwrap",
    "finitebits-callsite-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "fbits-live-binder-retains-box",
    "fbits-zero-divisor-fails-closed",
    "fbits-unknown-dict-declines",
    "fbits-unknown-method-declines",
    "fbits-unknown-module-declines",
    "fbits-arity-mismatch-declines",
    "fbits-fallbacks-fail-closed",
    "fbits-unproven-arg-keeps-unwrap",
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay; only
# code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
)


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted)."""
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    first = proc.stdout.strip().splitlines()
    if not first or not first[0].strip():
        return "HEAD"
    return first[0].strip().split()[0]


def _show_at(rev: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        if "not in" in proc.stderr or "does not exist" in proc.stderr:
            return ""
        raise AssertionError(f"git show {rev}:{rel} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("java not on PATH (JDK 25 required; no skips)")
    return java


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail on the pre-fix tree)."""

    def test_pins_present_post_fix(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                rev = _pre_change_parent(marker, path)
                old = _show_at(rev, path)
                self.assertNotIn(marker, old, f"{marker} already at {rev}")


class NoBenchmarkSpecialCasing(unittest.TestCase):
    """INV-QUAL-006: no workload-gated logic in the touched lane files."""

    def test_no_forbidden_tokens_in_code(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                code = _code_without_comments(path.read_text(encoding="utf-8")).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(token.lower(), code,
                                     "%s mentions %r outside comments" % (path.name, token))

    def test_no_new_system_properties_or_flags(self) -> None:
        # The new check file must not read configuration of its own: the
        # only property it touches is the pre-existing
        # ghcjvm.codegen.importBootstrapForce kill switch, set (not read)
        # to pin both admission regimes deterministically. (Codegen.java
        # documents dozens of pre-existing flags; the audit below proves
        # this lane registers none of its own.)
        for path in NEW_CHECKS:
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertNotIn("System.getProperty", text)
                self.assertNotIn("System.getenv", text)
                self.assertNotIn("-Dghcjvm", text)

    def test_flag_sprawl_no_new_flags_from_this_lane(self) -> None:
        # The registry audit is red on the base tree for pre-existing
        # staleness/drift owned by other tracks; regenerating it is out of
        # scope for this lane. What this lane must guarantee is zero NEW
        # flags: the audit must report no unknown/new flag and no problem
        # line touching this lane's files.
        proc = subprocess.run(
            ["python3", str(FLAG_AUDIT), "--check"],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        report = proc.stdout + proc.stderr
        print(f"flag-sprawl audit exit={proc.returncode} "
              f"(pre-existing problems elsewhere are out of scope)")
        problems = [ln.strip()[2:].strip() for ln in report.splitlines()
                    if ln.strip().startswith("- ")]
        print(f"flag-sprawl problem lines: {len(problems)}")
        for line in problems:
            low = line.lower()
            self.assertFalse(low.startswith("unregistered flag"),
                             f"new flag from this lane: {line}")
            for token in ("fbits", "finitebits", "opclz", "divdone", "moddone"):
                self.assertNotIn(token, low,
                                 f"audit problem touches this lane: {line}")


def _run_java(classpath: str, main: str, xint: bool) -> subprocess.CompletedProcess:
    cmd = [_java_or_fail(), "-Xmx384m", "-Xverify:all"]
    if xint:
        cmd += ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]
    cmd += ["-cp", classpath, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


def _built_classes() -> dict[str, Path]:
    """Built module classes; fail loudly when the batch build did not run."""
    out = {}
    for module in ("rts", "compiler", "compiler-test"):
        probe = {"rts": "ghcjvm/rts/Con.class",
                 "compiler": "ghcjvm/compiler/Jstg.class",
                 "compiler-test": "ghcjvm/compiler/FiniteBitsCallSiteCheck.class"}[module]
        p = ROOT / ".build" / "jvm" / module / probe
        if not p.is_file():
            raise AssertionError(
                f"built {module} classes absent ({probe}); "
                "run rts/compiler/compiler-test-build-fast first (no skips)")
        out[module] = ROOT / ".build" / "jvm" / module
    return out


class JavaCompilerTriad(unittest.TestCase):
    """Live compiler check in both JVM modes (built tree classes)."""

    MAIN = "ghcjvm.compiler.FiniteBitsCallSiteCheck"
    TAIL = "finitebits-callsite-cases ok"

    @classmethod
    def setUpClass(cls) -> None:
        _java_or_fail()
        mods = _built_classes()
        cls.cp = ":".join(str(mods[m]) for m in ("rts", "compiler", "compiler-test"))
        cls.outputs: dict[bool, subprocess.CompletedProcess] = {}
        for xint in (False, True):
            cls.outputs[xint] = _run_java(cls.cp, cls.MAIN, xint)

    def test_positive_markers_both_modes(self) -> None:
        for xint, proc in self.outputs.items():
            with self.subTest(xint=xint):
                self.assertEqual(proc.returncode, 0,
                                 f"xint={xint} failed:\n"
                                 + proc.stderr[-4000:] + proc.stdout[-4000:])
                self.assertIn(self.TAIL, proc.stdout, "missing tail marker")
                self.assertNotIn("FAIL ", proc.stdout, "check refusal failure")
                for marker in POSITIVE_MARKERS:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")

    def test_negative_markers_both_modes(self) -> None:
        for xint, proc in self.outputs.items():
            with self.subTest(xint=xint):
                for marker in NEGATIVE_MARKERS:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")


if __name__ == "__main__":
    unittest.main()
