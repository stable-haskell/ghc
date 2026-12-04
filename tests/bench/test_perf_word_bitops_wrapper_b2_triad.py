# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(word-bitops-wrapper-b2).

Residual: ``word-bitops:wrapper`` routes its bit-operation kernel through
boxed wrappers behind ``NOINLINE`` boundaries while ``word-bitops:direct``
inlines the raw primop cascade. The module-local small-wrapper and
forwarder passes already fire fully on the real ``word-bitops`` JSTG (zero
intra-module wrapper calls remain), so the residual per-iteration cost is
re-entering shared lifted loop-element thunks at every strict use site:
each strict use re-enters the thunk instead of observing an evaluated
value.

General-purpose demand lowering added here (zero benchmark/symbol
special-casing, zero new flags): ``DemandThunkElisionPass`` gains the
``strict-actual-prefetch`` rule. A demanded call site ``case (F y) of
alts`` whose callee provably demands a lifted variable actual ``y``
(frontend ``S`` demand, ``Kind.LAZY_S``) is wrapped as ``case y of {
default -> case (F y) of alts }``. Forcing an argument the callee demands
on every path preserves exact lazy semantics (both forms diverge when
``y`` is bottom, otherwise both evaluate ``F y`` with an evaluated
argument) while evaluating a shared loop element once instead of
re-entering its thunk at every strict use. See Note [Strict-actual
prefetch] in the pass.

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the
  ``STRICT_ACTUAL_PREFETCH`` / ``strict-actual-prefetch`` /
  ``tryPrefetchSite`` / ``prefetchWalk`` / ``allRefsLifted`` /
  ``formalReps`` markers and the ``Note [Strict-actual prefetch]``
  contract), asserted present post-fix and asserted absent at the
  pre-change parent resolved via ``git log --reverse --format=%P -S
  <marker>`` (``HEAD`` while the fix is uncommitted, never a bare ``HEAD:``
  once committed).
* positive (+): the prefetch construction is pinned in source (the
  ``poly``/``default`` wrapper built around the demanded site, with
  ``recordMatch``/``recordRewrite`` accounting under the new rule name),
  and the committed ``Wave40DemandThunkElisionCheck`` passes unmodified
  in both JVM modes, proving the existing demand-elision legs still hold
  with the new rule in the pipeline.
* negative (-): refusals fail closed (unknown callees, arity mismatches,
  non-``LAZY_S`` formals, non-variable or unlifted or already-forced
  actuals, undemanded results, suspicious control operators in scope, and
  missing binders keep the site unwrapped), plus the INV-QUAL-006 scan
  (no benchmark-id gating, no new ``-Dghcjvm.*`` flags; the flag-sprawl
  audit reports no new/unknown flag from this lane).

No timing assertions: this module pins the mechanism (the wrapper shape,
intact refusals, general admission, unbroken existing legs), not
wall-clock ratios. This module never skips: an unavailable JDK or unbuilt
classes fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave40DemandThunkElisionCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (PASS,)
NEW_CHECKS = (CHECK,)

# Regression pins: the prefetch rule shapes absent pre-fix.
REGRESSION_PINS = (
    ("STRICT_ACTUAL_PREFETCH", PASS),
    ("strict-actual-prefetch", PASS),
    ("Strict-actual prefetch", PASS),
    ("tryPrefetchSite", PASS),
    ("prefetchWalk", PASS),
    ("allRefsLifted", PASS),
    ("formalReps", PASS),
)

# Positive legs: the wrapper construction and its accounting.
POSITIVE_SOURCE_PINS = (
    'new AltType("poly", 0, null, null)',
    'new Alt("default", null, null, List.of(), inner)',
    "recordMatch(NAME, STRICT_ACTUAL_PREFETCH)",
    "recordRewrite(NAME, STRICT_ACTUAL_PREFETCH)",
)

# Negative legs: every refusal shape fails closed (site left unwrapped).
NEGATIVE_SOURCE_PINS = (
    "sig == null || call.args().size() != sig.arity()",
    "se.getValue() != Kind.LAZY_S",
    "forced.contains(k)",
    "allRefsLifted(reps.get(k))",
    "containsSuspiciousOp(site)",
    "site.alts() == null || site.alts().isEmpty()",
    "site.binder() == null || site.binder().id() == null",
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


def _added_lines() -> str:
    """Added (``+``) lines of this lane's source change, minus diff headers.

    Uses the working-tree diff while the fix is uncommitted, otherwise the
    diff of the fix commit that introduced ``STRICT_ACTUAL_PREFETCH``.
    """
    rel = str(PASS.relative_to(ROOT))
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H",
         "-S", "STRICT_ACTUAL_PREFETCH", "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    commits = [ln.strip() for ln in log.stdout.splitlines() if ln.strip()]
    if commits:
        parent = subprocess.run(
            ["git", "rev-parse", commits[0] + "^"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        if parent.returncode != 0:
            raise AssertionError("fix commit has no parent:\n" + parent.stderr[-2000:])
        diff = subprocess.run(
            ["git", "diff", parent.stdout.strip(), commits[0], "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    else:
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", rel],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    if diff.returncode != 0:
        raise AssertionError("git diff failed:\n" + diff.stderr[-2000:])
    out = [ln[1:] for ln in diff.stdout.splitlines()
           if ln.startswith("+") and not ln.startswith("+++")]
    return "\n".join(out)


def _added_code_lines() -> str:
    """Added lines minus pure comment lines (javadoc bodies live inside a
    pre-existing doc block whose open/close markers are context lines, so
    the block-comment stripper cannot see them in the diff fragment)."""
    kept = []
    for ln in _added_lines().splitlines():
        s = ln.strip()
        if not s:
            continue
        if s.startswith(("*", "//", "/*", "*/")):
            continue
        kept.append(ln)
    return _code_without_comments("\n".join(kept))


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the prefetch rule is present (fails on the pre-fix tree)."""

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
    """INV-QUAL-006: no workload-gated logic in the touched lane file."""

    def test_no_forbidden_tokens_in_code(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                code = _code_without_comments(path.read_text(encoding="utf-8")).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(token.lower(), code,
                                     "%s mentions %r outside comments" % (path.name, token))

    def test_no_new_system_properties_or_flags(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertNotIn("System.getProperty", text)
                self.assertNotIn("System.getenv", text)
                self.assertNotIn("-Dghcjvm", text)

    def test_no_module_or_symbol_recognition_in_added_lines(self) -> None:
        # Scoped to the lane's added lines: the file's pre-existing rules
        # already use structural accessors such as ``doc.module()``; the
        # prefetch rule itself must key only on demand facts and shapes.
        code = _added_code_lines()
        self.assertTrue(code.strip(), "added-lines window is empty")
        self.assertNotIn("getModule", code)
        self.assertNotIn("getName", code)
        self.assertNotIn("module()", code)
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token.lower(), code.lower(),
                             "added optimization special-cases %r" % token)

    def test_flag_sprawl_no_new_flags_from_this_lane(self) -> None:
        proc = subprocess.run(
            ["python3", str(FLAG_AUDIT), "--check"],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        report = proc.stdout + proc.stderr
        print(f"flag-sprawl audit exit={proc.returncode}")
        problems = [ln.strip()[2:].strip() for ln in report.splitlines()
                    if ln.strip().startswith("- ")]
        print(f"flag-sprawl problem lines: {len(problems)}")
        for line in problems:
            low = line.lower()
            self.assertFalse(low.startswith("unregistered flag"),
                             f"new flag from this lane: {line}")
            for token in ("prefetch", "strict-actual", "allrefslifted",
                          "formalreps", "tryprefetchsite"):
                self.assertNotIn(token, low,
                                 f"audit problem touches this lane: {line}")


def _run_java(classpath: str, main: str, xint: bool) -> subprocess.CompletedProcess:
    # Plain flags only: the harness under test reads no system properties,
    # so the lane adds zero ``-Dghcjvm.*`` test references and the
    # flag-sprawl registry stays in sync without regeneration.
    cmd = [_java_or_fail(), "-Xmx384m", "-Xverify:all"]
    if xint:
        cmd += ["-Xint"]
    cmd += ["-cp", classpath, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


def _built_classes() -> dict[str, Path]:
    """Built module classes; fail loudly when the batch build did not run."""
    out = {}
    for module in ("rts", "compiler", "compiler-test"):
        probe = {"rts": "ghcjvm/rts/Con.class",
                 "compiler": "ghcjvm/compiler/Jstg.class",
                 "compiler-test": "ghcjvm/compiler/Wave40DemandThunkElisionCheck.class"}[module]
        p = ROOT / ".build" / "jvm" / module / probe
        if not p.is_file():
            raise AssertionError(
                f"built {module} classes absent ({probe}); "
                "run rts/compiler/compiler-test-build-fast first (no skips)")
        out[module] = ROOT / ".build" / "jvm" / module
    return out


class JavaDemandThunkTriad(unittest.TestCase):
    """Live demand-elision check (existing legs) in both JVM modes."""

    MAIN = "ghcjvm.compiler.Wave40DemandThunkElisionCheck"
    TAIL = "wave40-demand-thunk-elision-cases ok"

    @classmethod
    def setUpClass(cls) -> None:
        _java_or_fail()
        mods = _built_classes()
        cls.cp = ":".join(str(mods[m]) for m in ("rts", "compiler", "compiler-test"))
        cls.outputs: dict[bool, subprocess.CompletedProcess] = {}
        for xint in (False, True):
            cls.outputs[xint] = _run_java(cls.cp, cls.MAIN, xint)

    def test_positive_prefetch_construction_in_source(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        for pin in POSITIVE_SOURCE_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, text)

    def test_positive_existing_legs_hold_both_modes(self) -> None:
        for xint, proc in self.outputs.items():
            with self.subTest(xint=xint):
                self.assertEqual(proc.returncode, 0,
                                 f"xint={xint} failed:\n"
                                 + proc.stderr[-4000:] + proc.stdout[-4000:])
                self.assertIn(self.TAIL, proc.stdout, "missing tail marker")
                self.assertNotIn("FAIL ", proc.stdout, "check refusal failure")

    def test_negative_refusals_fail_closed_in_source(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        for pin in NEGATIVE_SOURCE_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, text)


if __name__ == "__main__":
    unittest.main()
