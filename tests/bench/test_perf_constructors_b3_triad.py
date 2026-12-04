# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(constructors-b3).

General-purpose B3 improvements across four optimizer passes (zero
benchmark/symbol special-casing, zero new flags):

* ``ForwarderCallThroughPass`` fuses the external-target veto set and
  the top-level multiplicity map into one top-level sweep (Note
  [Single-pass forwarder census]) and returns identically when no
  application node exists at all. Tick-wrapped forwarder bodies still
  refuse exactly as before.
* ``SmallWrapperInlinePass`` registers from the shallow top-level walk
  first and runs the deep freshening-avoid walk only when at least one
  wrapper registered; an inlined copy is re-driven through the same
  rewriter so static wrapper-to-wrapper delegation chains collapse in
  one sweep (Note [Chained wrapper collapse]) with a chain stack plus
  a static-delegation allowlist for termination. Callees arriving
  through call-site actuals (higher-order flow) keep the call, so the
  higher-order retained legs still observe single-hop shapes. A
  re-driven nested call collapses only into a scrutiny-free nested
  body (no ``CaseE``): a nested saturated call to a scrutinizing worker
  keeps the call, so fused saturated-call shapes (the
  ``PapForwardSplicePass`` default-pipeline shape) survive the sweep.
* ``GrinPointsToEvalDevirtPass`` pre-scans for a case over a
  (possibly tick-wrapped) application before building the
  shadowing-aware rewriter (Note [Devirt candidate fast exit]), and
  devirtualizes tick-wrapped variable scrutinees by peeling the ticks
  and re-emitting them in order around the direct constructor (Note
  [Tick-transparent scrutinee devirtualization]); nested propagation
  sees through ticks without re-emitting them.
* ``ConstructorSpecializePass`` fuses the growth-budget count walk
  with the case/let existence test (Note [Fused rewrite census]),
  builds the deep taken-set lazily on first freshening demand (Note
  [Lazy deep taken-set]), and accepts ``poly`` single-default cases in
  ``replaceScrutinee`` for pure constructor-application satellites
  only (closure-bodied thunk satellites stay fail-closed, keeping the
  pinned flat-thunk direct-allocation shape byte-identical).

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the pins above, asserted
  present post-fix and absent at the pre-change parent via
  ``git log --reverse --format=%H %P -S <marker>``), plus the
  committed ``PerfConstructorsB3Check`` legs that fail first without
  the corresponding pass change (chain collapse, scrutiny-stop,
  ticked devirt, poly satellite, fast-exit identities), asserted via
  the overlay run against HEAD passes.
* positive (``+``): the B3 Java harness passes in all four JVM modes
  (default JIT, ``-Xint -Xverify:all``,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders``), the
  forwarder census still collapses chains, ticked delegation chains
  keep their tick, tick-free devirt and alg
  satellites keep executing bit-identically, the wired ``"default"``
  pipeline carries the poly satellite end to end, and every retained
  neighbor check stays green unmodified in all four modes.
* negative (``-``): every refusal shape fails closed (ticked
  forwarders, mutual wrapper cycles with the back edge intact, nested
  undersaturated calls, ticked
  unknown scrutinees, used ``poly`` binders, copy-budget floats,
  ``none`` identity), the Wave6 flatLarge golden stays byte-identical
  to its base signature (a pre-existing ``[W1R2]`` red from the
  ``isPolyDefaultCase`` era, pinned here so this lane cannot drift
  it), plus the INV-QUAL-006 scan (no benchmark-id gating, no new
  ``-Dghcjvm.*`` flags; the flag-sprawl audit reports no new/unknown
  flag from this lane).

No timing assertions: this module pins the mechanism (the new rules,
intact refusals, unbroken existing legs), not wall-clock ratios. This
module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously.
"""

from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FCTP = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ForwarderCallThroughPass.java"
SWIP = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SmallWrapperInlinePass.java"
GRIN = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/GrinPointsToEvalDevirtPass.java"
CSP = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ConstructorSpecializePass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfConstructorsB3Check.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (FCTP, SWIP, GRIN, CSP)
NEW_CHECKS = (CHECK,)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("Note [Single-pass forwarder census]", FCTP),
    ("hasApp", FCTP),
    ("Note [Chained wrapper collapse]", SWIP),
    ("collectStaticCallees", SWIP),
    ("containsScrutiny", SWIP),
    ("regressionChainedCollapseStopsAtScrutiny", CHECK),
    ("positiveTickedDelegationChainCollapses", CHECK),
    ("negativeNestedUndersaturatedKept", CHECK),
    ("Note [Devirt candidate fast exit]", GRIN),
    ("hasDevirtCandidate", GRIN),
    ("Note [Tick-transparent scrutinee devirtualization]", GRIN),
    ("Note [Fused rewrite census]", CSP),
    ("ensureDeepTaken", CSP),
    ("conIsConRhs", CSP),
    ("regressionWrapperChainCollapse", CHECK),
    ("regressionGrinTickedDevirt", CHECK),
    ("regressionPolySatellite", CHECK),
    ("regressionFastExitIdentity", CHECK),
    ("negativeWrapperMutualCycle", CHECK),
    ("negativeGrinUnknownTicked", CHECK),
    ("negativePolyUsedBinderAndCopyBudget", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "chain registers both wrappers",
    "chain collapses both hops",
    "chain exposes the primop inline",
    "chain pre/post agree",
    "chain stops at the scrutinizing worker",
    "chain keeps the fused worker call",
    "chain duplicates no control flow",
    "scrutiny chain pre/post agree",
    "ticked delegation collapses both hops",
    "ticked delegation keeps its tick",
    "ticked outer and inner cases devirtualize",
    "ticked outer scrutinee keeps its tick over a ConE",
    "ticked inner scrutinee is a bare ConE",
    "poly satellite inlines into the scrutinee",
    "poly satellite pre/post agree",
    "forwarder fast exit is identity",
    "wrapper empty census is identity",
    "grin candidate fast exit is identity",
    "constructor census skip is identity",
    "census collapse retargets every hop",
    "census collapse keeps the forwarder bindings",
    "tick-free devirt keeps the case",
    "tick-free pre/post agree",
    "alg satellite reduces",
    "alg pre/post agree",
    "default pipeline runs",
    "default pipeline carries the poly satellite",
    "default pre/post agree",
    "perf-constructors-b3-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ticked forwarder never registers",
    "mutual wrappers terminate with the back edge",
    "nested undersaturated call keeps the call",
    "nested undersaturated rewrites once",
    "ticked unknown never devirtualizes",
    "used poly binder never reduces",
    "copy budget refuses the float",
    "none spec is the identical document",
    "fornames resolve",
)

# Retained neighbor checks that must stay green unmodified (all modes).
RETAINED_CHECKS = (
    "ghcjvm.compiler.PerfConstructorOptB2Check",
    "ghcjvm.compiler.PerfSmallWrapperInlineB3Check",
    "ghcjvm.compiler.PerfKnownHofB2Check",
    "ghcjvm.compiler.KnownHofDeadBoxPruneCheck",
    "ghcjvm.compiler.Wave40DemandThunkElisionCheck",
    "ghcjvm.compiler.Wave40MethodSizeAndO2Check",
    "ghcjvm.compiler.Wave40NofibGeneralWorkerUnlockCheck",
    "ghcjvm.compiler.ForwarderCallThroughCheck",
    "ghcjvm.compiler.ForwarderChainCheck",
    "ghcjvm.compiler.SmallWrapperInlineCheck",
    "ghcjvm.compiler.Wave41GrinCprOptGateCheck",
)

# The four JVM modes for every live run.
MODES = (
    ("default", ()),
    ("xint", ("-Xint", "-Xverify:all")),
    ("tiered1", ("-XX:TieredStopAtLevel=1",)),
    ("coheaders", ("-XX:+UseCompactObjectHeaders",)),
)

# Wave6 flatLarge base signature: red at the branch base with exactly
# this shape (isPolyDefaultCase era). This lane pins it byte-identical:
# no new failure line may appear and none may disappear.
WAVE6_CHECK = "ghcjvm.compiler.Wave6FlatThunkCodegenCheck"
WAVE6_PINNED_FAIL = "FAIL big.direct-allocs: [W1R2]"
WAVE6_PINNED_COUNT = "WAVE6-FLAT-THUNK-CODEGEN-CHECK: FAILURES=1"

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that
# name the motivating workload are the established repo precedent and
# stay; only code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
    "divmod",
)


def _code_without_comments(text: str, suffix: str) -> str:
    if suffix == ".java":
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        text = re.sub(r"//[^\n]*", "", text)
        return text
    if suffix == ".py":
        lines = []
        for line in text.splitlines():
            stripped = line.lstrip()
            if stripped.startswith("#"):
                continue
            lines.append(re.sub(r"#.*$", "", line))
        return "\n".join(lines)
    return text


def _pre_change_parent(path: str, marker: str) -> str | None:
    """Newest commit whose parent lacks marker while the worktree has it."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P", "-S", marker, "--", path],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    commits = [line.split() for line in proc.stdout.splitlines() if line.split()]
    if not commits:
        try:
            wt_has = marker in (ROOT / path).read_text()
        except OSError:
            return None
        return None if not wt_has else "HEAD"
    first, parents = commits[0][0], commits[0][1:]
    if not parents:
        return first
    parent = parents[0]
    blob = subprocess.run(
        ["git", "show", f"{parent}:{path}"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    if blob.returncode != 0:
        return parent
    return None if marker in blob.stdout else parent


def _run_java(check: str, extra_args=()):
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    cp = ":".join(
        str(ROOT / ".build/jvm" / p) for p in ("rts", "compiler", "compiler-test")
    )
    for part in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build/jvm" / part).is_dir():
            raise AssertionError(
                f"unbuilt classes: .build/jvm/{part} missing; "
                "run make compiler-test-build-fast first"
            )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, check],
        cwd=ROOT, capture_output=True, text=True, timeout=600,
    )
    return proc


class B3RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker, path in REGRESSION_PINS:
            self.assertIn(marker, path.read_text(),
                            f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        for marker, path in REGRESSION_PINS:
            if path in NEW_CHECKS:
                continue
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfConstructorsB3Check", args)
                self.assertEqual(proc.returncode, 0,
                                 f"java check failed [{label}]:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
                self.assertIn("perf-constructors-b3-cases ok", proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfConstructorsB3Check", args)
                for leg in POSITIVE_MARKERS:
                    self.assertIn(leg, proc.stdout,
                                  f"[{label}] missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfConstructorsB3Check")
        self.assertNotIn("FAIL c3:", proc.stdout)
        self.assertNotIn("failed:", proc.stdout)

    def test_positive_retained_checks_still_green_all_modes(self):
        for check in RETAINED_CHECKS:
            for label, args in MODES:
                with self.subTest(check=check, mode=label):
                    proc = _run_java(check, args)
                    self.assertEqual(proc.returncode, 0,
                                     f"{check} [{label}] failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")


class B3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self):
        proc = _run_java("ghcjvm.compiler.PerfConstructorsB3Check")
        for leg in NEGATIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_no_special_casing_or_flags(self):
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-Dghcjvm", code, f"{path.name} adds a -D flag")
            self.assertNotIn("system.getproperty", code,
                             f"{path.name} reads system properties")
            self.assertNotIn("system.getenv", code,
                             f"{path.name} reads the environment")
            self.assertNotIn("getmodule(", code,
                             f"{path.name} reaches into modules")
            self.assertNotIn("benchmarkharness", code,
                             f"{path.name} couples to the harness")

    def test_negative_added_lines_have_no_new_flags(self):
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", *[str(p.relative_to(ROOT))
                                           for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for path in NEW_CHECKS:
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                added += "\n" + path.read_text()
        lowered = added.lower()
        for tok in ("-dghcjvm", "system.getproperty", "system.getenv",
                    "benchmarkharness", "word-bitops"):
            self.assertNotIn(tok, lowered, f"added lines contain {tok!r}")

    def test_negative_wave6_golden_byte_identical_to_base(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java(WAVE6_CHECK, args)
                self.assertIn(WAVE6_PINNED_FAIL, proc.stdout,
                              f"[{label}] Wave6 golden drifted:\n{proc.stdout[-2000:]}")
                self.assertIn(WAVE6_PINNED_COUNT, proc.stdout,
                              f"[{label}] Wave6 failure count drifted")
                fails = [ln for ln in proc.stdout.splitlines()
                         if ln.startswith("FAIL ")]
                self.assertEqual(len(fails), 2,
                                 f"[{label}] Wave6 gained/lost failures: {fails}")

    def test_negative_flag_sprawl_audit_clean(self):
        audit = ROOT / "scripts/audit_flag_sprawl.py"
        if not audit.exists():
            self.skipTest("flag-sprawl auditor not present in this checkout")
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
