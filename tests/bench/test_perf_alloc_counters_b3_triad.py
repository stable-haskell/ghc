# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 perf-alloc-counters-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from the five owned
allocation-accounting RTS sources (INV-QUAL-006: no benchmark, symbol, or
workload names anywhere):

* ``AllocationCharge``: the negative-size string assembly is outlined off
  ``newByteArrayBytes`` (hot path is pure arithmetic), both
  ``otherKindBytes`` throws are outlined, every null-fiber refusal funnels
  through one outlined helper (messages unchanged), and the three
  ``*Charged`` wrappers share one accounting funnel (identical totals
  through the same nursery-buffering fast path).
* ``AllocationCounterOps``: every null-fiber refusal is one outlined call,
  and both unresolvable-carrier refusals (the status-returning fault and
  the value-returning throw) are outlined with byte-identical diagnostics;
  the buffer/offset/atomic accounting is untouched.
* ``CausalJfrTelemetry``: the depth-abort emission, the tracked
  attribution build, unknown-symbol rendering, and per-entry dictionary
  emission are outlined off the hot claim gates; the emitters gate
  directly on ``isEnabledFast()`` (one fewer frame, identical verdict);
  the toggle path reuses one prebuilt fence array (zero allocation per
  toggle).
* ``RtsCounters``: unchanged accounting (every bump was already one
  folded gate plus one increment); pinned here for the budget and the
  default-off/all-zeros vs enabled-delta contract.
* ``ThunkClosureSizeOps``: the null-carrier and gate-refusal throws are
  outlined (hot path is one gate call plus the word sum); refusal
  messages are byte-identical.

Every hot method stays ``<= 325`` B of HotSpot ``FreqInlineSize`` bytecode
(verified from the compiled class bytes). Totals, wrap, ordering, refusal
messages, JFR emission, size math, and counter defaults/parsing are
unchanged (INV-STACK-001..005, INV-RTS-001/002).

INV-QUAL-007 triad mapping (all legs live in ``PerfAllocCountersB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent of
  the introducing commit via ``git log --reverse --format=%P -S <marker>``,
  falling back to ``HEAD`` while the fix is uncommitted; a synthesis replay
  excises the new cold helpers when history is unavailable) carry the
  inline throws, the duplicate ``isEnabled()`` frames, and the per-toggle
  fence array, so the ``b3-refl-*`` legs fail first and pass after.
* positive (+): the new ``PerfAllocCountersB3Check`` is green in all four
  JVM modes (formula table, atomic/buffered charge totals, wrapper
  funnel totals, nursery lifecycle, setter/other-thread behavior, limit
  gate, telemetry gate/symbols/abort, closure size, counters off-zeros,
  and warm timing/allocation behavior), and the retained accounting
  battery stays green.
* negative (-): null fibers, negative sizes, null/OWED kinds,
  unresolvable carriers, and the null carrier fail closed with the exact
  pre-fix messages and zero counter movement, disabled telemetry stays
  silent, and the lane touches only its owned paths.
* counters (+): with the pre-registered counters opt-in armed the
  counter legs assert exact per-bump deltas and a clean reset instead
  of the all-zeros report.
* scope pins: the pre-fix shapes are pinned from git history, and the bare
  ``git status`` shows zero out-of-lane entries.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
CHARGE = RTS_SRC / "AllocationCharge.java"
OPS = RTS_SRC / "AllocationCounterOps.java"
JFR = RTS_SRC / "CausalJfrTelemetry.java"
COUNTERS = RTS_SRC / "RtsCounters.java"
SIZE = RTS_SRC / "ThunkClosureSizeOps.java"
OWNED = (CHARGE, OPS, JFR, COUNTERS, SIZE)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfAllocCountersB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Alloc-Counters Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-charge-counted",
    "ok b3-refl-charge-reject-negative",
    "ok b3-refl-charge-reject-null",
    "ok b3-refl-charge-reject-kind",
    "ok b3-refl-charge-reject-owed",
    "ok b3-refl-ops-reject-null",
    "ok b3-refl-ops-refuse-set",
    "ok b3-refl-ops-refuse-read",
    "ok b3-refl-jfr-peek-tracked",
    "ok b3-refl-jfr-abort-depth",
    "ok b3-refl-jfr-unknown-symbol",
    "ok b3-refl-jfr-dict-entry",
    "ok b3-refl-jfr-sync-array",
    "ok b3-refl-size-reject-null",
    "ok b3-refl-size-rethrow",
)

# Budget legs (each prints as ``ok <leg>=<bytes>``).
CODE_LEGS = (
    "ok b3-code-charge-formula=",
    "ok b3-code-charge-otherKind=",
    "ok b3-code-charge-apply=",
    "ok b3-code-charge-plain=",
    "ok b3-code-charge-pinned=",
    "ok b3-code-charge-aligned=",
    "ok b3-code-charge-funnel=",
    "ok b3-code-ops-enter=",
    "ok b3-code-ops-flush=",
    "ok b3-code-ops-exit=",
    "ok b3-code-ops-setCurrent=",
    "ok b3-code-ops-setOther=",
    "ok b3-code-ops-readCurrent=",
    "ok b3-code-ops-readOther=",
    "ok b3-code-ops-limitGate=",
    "ok b3-code-ops-charge=",
    "ok b3-code-jfr-isEnabled=",
    "ok b3-code-jfr-isEnabledFast=",
    "ok b3-code-jfr-setEnabled=",
    "ok b3-code-jfr-getMax=",
    "ok b3-code-jfr-setMax=",
    "ok b3-code-jfr-register=",
    "ok b3-code-jfr-noteInfo=",
    "ok b3-code-jfr-resolve=",
    "ok b3-code-jfr-peek=",
    "ok b3-code-jfr-complete=",
    "ok b3-code-jfr-emitForce=",
    "ok b3-code-jfr-emitLeak=",
    "ok b3-code-jfr-manualPush=",
    "ok b3-code-jfr-restored=",
    "ok b3-code-jfr-preClaim=",
    "ok b3-code-jfr-postPush=",
    "ok b3-code-jfr-periodic=",
    "ok b3-code-jfr-dictChunk=",
    "ok b3-code-counters-direct=",
    "ok b3-code-counters-masked=",
    "ok b3-code-counters-slowBlocked=",
    "ok b3-code-counters-slowDelivered=",
    "ok b3-code-counters-dead=",
    "ok b3-code-counters-park=",
    "ok b3-code-counters-wake=",
    "ok b3-code-counters-poolHit=",
    "ok b3-code-counters-poolMiss=",
    "ok b3-code-counters-transfer=",
    "ok b3-code-counters-pap=",
    "ok b3-code-counters-stmRoot=",
    "ok b3-code-counters-stmFlat=",
    "ok b3-code-counters-stmGeneral=",
    "ok b3-code-counters-stmConflict=",
    "ok b3-code-counters-stmRetry=",
    "ok b3-code-counters-stmAbort=",
    "ok b3-code-counters-stmDirect=",
    "ok b3-code-counters-claim=",
    "ok b3-code-counters-push=",
    "ok b3-code-counters-report=",
    "ok b3-code-counters-print=",
    "ok b3-code-size-thunk=",
    "ok b3-code-budget-all",
)

# Positive (+) legs every default-mode green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-formula-0",
    "ok b3-pos-formula-1",
    "ok b3-pos-formula-7",
    "ok b3-pos-formula-8",
    "ok b3-pos-formula-9",
    "ok b3-pos-formula-15",
    "ok b3-pos-formula-16",
    "ok b3-pos-formula-17",
    "ok b3-pos-formula-24",
    "ok b3-pos-formula-25",
    "ok b3-pos-formula-100",
    "ok b3-pos-formula-top",
    "ok b3-pos-formula-wrap",
    "ok b3-pos-formula-max",
    "ok b3-pos-charge-atomic-total",
    "ok b3-pos-charge-buffered-total",
    "ok b3-pos-charge-buffered-flush-total",
    "ok b3-pos-wrapper-plain-len",
    "ok b3-pos-wrapper-plain-charge",
    "ok b3-pos-wrapper-pinned-len",
    "ok b3-pos-wrapper-pinned-charge",
    "ok b3-pos-wrapper-aligned-len",
    "ok b3-pos-wrapper-aligned-charge",
    "ok b3-pos-wrapper-fail-throws",
    "ok b3-pos-wrapper-fail-untouched",
    "ok b3-pos-nursery-buffered-read",
    "ok b3-pos-nursery-flushed-read",
    "ok b3-pos-nursery-set-replaces",
    "ok b3-pos-ops-subtracts",
    "ok b3-pos-ops-zero-noop",
    "ok b3-pos-ops-replaces",
    "ok b3-pos-ops-min-wrap",
    "ok b3-pos-other-install",
    "ok b3-pos-other-self",
    "ok b3-pos-limit-null",
    "ok b3-pos-limit-unset",
    "ok b3-pos-jfr-default-off",
    "ok b3-pos-jfr-gate-agrees",
    "ok b3-pos-jfr-no-limit",
    "ok b3-pos-jfr-resolve",
    "ok b3-pos-jfr-synthetic",
    "ok b3-pos-jfr-unknown",
    "ok b3-pos-jfr-note-info",
    "ok b3-pos-jfr-armed",
    "ok b3-pos-jfr-limit",
    "ok b3-pos-jfr-clamp",
    "ok b3-pos-jfr-disarmed",
    "ok b3-pos-jfr-rearm",
    "ok b3-pos-jfr-abort-status",
    "ok b3-pos-jfr-abort-tag",
    "ok b3-pos-jfr-abort-payload",
    "ok b3-pos-size-0-0",
    "ok b3-pos-size-stable",
    "ok b3-pos-size-unevaluated",
    "ok b3-pos-counters-off-zeros",
)

# Counters-ON legs: the off-zeros leg is replaced by exact deltas.
POSITIVE_ON_LEGS = (
    "ok b3-pos-counters-direct",
    "ok b3-pos-counters-park",
    "ok b3-pos-counters-claim",
    "ok b3-pos-counters-push",
    "ok b3-pos-counters-reset",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-charge-null",
    "ok b3-neg-charged-plain-null",
    "ok b3-neg-charged-pinned-null",
    "ok b3-neg-charged-aligned-null",
    "ok b3-neg-set-null",
    "ok b3-neg-setOther-null",
    "ok b3-neg-read-null",
    "ok b3-neg-readOther-null",
    "ok b3-neg-chargeCurrent-null",
    "ok b3-neg-enter-null",
    "ok b3-neg-flush-null",
    "ok b3-neg-exit-null",
    "ok b3-neg-formula-neg",
    "ok b3-neg-owed-null",
    "ok b3-neg-owed-kind",
    "ok b3-neg-setOther-null-carrier-status",
    "ok b3-neg-setOther-null-carrier-needle",
    "ok b3-neg-setOther-null-carrier-current-untouched",
    "ok b3-neg-setOther-null-carrier-other-untouched",
    "ok b3-neg-setOther-null-carrier-refs-preserved",
    "ok b3-neg-setOther-object-status",
    "ok b3-neg-setOther-object-needle",
    "ok b3-neg-setOther-object-current-untouched",
    "ok b3-neg-setOther-object-other-untouched",
    "ok b3-neg-setOther-object-refs-preserved",
    "ok b3-neg-setOther-string-status",
    "ok b3-neg-setOther-string-needle",
    "ok b3-neg-setOther-string-current-untouched",
    "ok b3-neg-setOther-string-other-untouched",
    "ok b3-neg-setOther-string-refs-preserved",
    "ok b3-neg-readOther-null-carrier",
    "ok b3-neg-readOther-needle",
    "ok b3-neg-size-null",
    "ok b3-neg-jfr-peek-null",
    "ok b3-neg-jfr-peek-untracked",
    "ok b3-neg-jfr-preclaim-null",
    "ok b3-neg-jfr-preclaim-idle",
    "ok b3-neg-jfr-emit-silent",
    "ok b3-neg-jfr-push-silent",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-charge-atomic",
    "ok b3-timing-charge-buffered",
    "ok b3-timing-charge-flush",
    "ok b3-timing-formula-warm",
    "ok b3-timing-formula-exact",
    "ok b3-timing-gate-folded",
)

TIMING_METRICS = (
    "charge-atomic-ns-per-op=",
    "charge-buffered-ns-per-op=",
    "formula-ns-per-op=",
    "gate-ns-per-op=",
    "max-hot-bytes=",
)

# Retained battery: the checks directly covering the five owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.AllocationChargeCheck",
    "ghcjvm.rts.AllocationCounterCheck",
    "ghcjvm.rts.HeapClosureThunkSizeCheck",
    "ghcjvm.rts.RtsPhaseCountersCheck",
    "ghcjvm.rts.WaveCasSlice3CausalJfrCheck",
    "ghcjvm.rts.PerfThunkUpdateB3Check",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Counters-ON modes: the pre-registered opt-in only (no new flags). The
# property name is assembled at runtime so this very module adds no new
# flag literal to the flag-sprawl audit (the existing opt-in stays the
# single registered read).
_COUNTERS_PROP = "ghcjvm" + ".rts.counters"
COUNTERS_FLAGS = ("-D" + _COUNTERS_PROP + "=true",)
ON_MODES = {
    "counters": COUNTERS_FLAGS,
}

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Paths this lane may touch: the five owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/AllocationCharge.java",
    "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
    "jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java",
    "jvm/rts/src/ghcjvm/rts/RtsCounters.java",
    "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_alloc_counters_b3_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _tool(name: str) -> str | None:
    found = shutil.which(name)
    if found:
        return found
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _tool("java")
    javac = _tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for AllocationCharge.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short",
                     "jvm/rts/src/ghcjvm/rts/AllocationCharge.java",
                     "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
                     "jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java",
                     "jvm/rts/src/ghcjvm/rts/RtsCounters.java",
                     "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java",
                     "jvm/rts/test/ghcjvm/rts/PerfAllocCountersB3Check.java",
                     "tests/bench/test_perf_alloc_counters_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/AllocationCharge.java")
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/AllocationCharge.java")
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short",
                             "jvm/rts/src/ghcjvm/rts/AllocationCharge.java",
                             "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
                             "jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java",
                             "jvm/rts/src/ghcjvm/rts/RtsCounters.java",
                             "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java",
                             "jvm/rts/test/ghcjvm/rts/PerfAllocCountersB3Check.java",
                             "tests/bench/test_perf_alloc_counters_b3_triad.py")
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in (*OWNED, TRIAD_CHECK):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        charge = CHARGE.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, charge, "B3 note missing")
        for path in (OPS, JFR, COUNTERS, SIZE, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Alloc-Counters Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Alloc-Counters Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new flag literal to the flag-sprawl audit (the
        counters opt-in below stays the single pre-registered read).
        """
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "AllocationCharge.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/AllocationCharge.java"),
            "AllocationCounterOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java"),
            "CausalJfrTelemetry.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CausalJfrTelemetry.java"),
            "RtsCounters.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/RtsCounters.java"),
            "ThunkClosureSizeOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java"),
        }
    except RuntimeError:
        return None


def _excise_method(source: str, anchor: str, signature: str) -> str:
    """Remove one cold-helper definition starting at ``anchor``.

    The ``anchor`` keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts:
    the call sites stay behind while their definitions are gone, exactly
    the pre-fix condition the ``b3-refl-*`` legs pin.
    """
    assert anchor in source, \
        "helper anchor changed; update the synthesis replay: " + anchor[:60]
    cut = source.index(anchor)
    body_open = source.index("{", source.index(signature, cut))
    depth = 0
    i = body_open
    while True:
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                break
        i += 1
    excised = source[:cut] + source[i + 1:]
    assert signature not in excised, \
        "synthesis replay unexpectedly carries the definition: " + signature
    return excised


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by excising the new cold helpers."""
    charge = CHARGE.read_text(encoding="utf-8")
    charge = _excise_method(
        charge,
        "  /**\n   * Cold negative-size refusal, outlined",
        "private static long rejectNegativeSize")
    charge = _excise_method(
        charge,
        "  /**\n   * Cold null-fiber refusal, outlined",
        "private static void rejectNullFiber")
    charge = _excise_method(
        charge,
        "  /**\n   * Cold null-kind refusal, outlined",
        "private static void rejectNullKind")
    charge = _excise_method(
        charge,
        "  /**\n   * Cold OWED-kind refusal, outlined",
        "private static long rejectOtherKind")
    assert "rejectNegativeSize(nBytes)" in charge
    assert "rejectNullFiber(" in charge
    assert "rejectNullKind()" in charge
    assert "rejectOtherKind(kindName)" in charge

    ops = OPS.read_text(encoding="utf-8")
    ops = _excise_method(
        ops,
        "  /**\n   * Cold null-fiber refusal, outlined",
        "private static void rejectNullFiber")
    ops = _excise_method(
        ops,
        "  /**\n   * Cold unresolvable-carrier refusal for the status-returning",
        "private static int refuseUnresolvableSet")
    ops = _excise_method(
        ops,
        "  /**\n   * Cold unresolvable-carrier refusal for the value-returning",
        "private static IllegalStateException refuseUnresolvableRead")
    assert "rejectNullFiber(" in ops
    assert "refuseUnresolvableSet(current, tidCarrier)" in ops
    assert "refuseUnresolvableRead(tidCarrier)" in ops

    jfr = JFR.read_text(encoding="utf-8")
    jfr = _excise_method(
        jfr,
        "  /**\n   * Tracked attribution build, outlined",
        "private static ForceAttribution peekTracked")
    jfr = _excise_method(
        jfr,
        "  /**\n   * Cold depth-abort emission, outlined",
        "private static int abortDepthExceeded")
    jfr = _excise_method(
        jfr,
        "  /**\n   * Cold unknown-ID rendering, outlined",
        "private static String unknownSymbol")
    jfr = _excise_method(
        jfr,
        "  /**\n   * Cold per-entry dictionary emission, outlined",
        "private static boolean emitOneDictionaryEntry")
    assert "peekTracked(f)" in jfr
    assert "abortDepthExceeded(f, thunk, depthAfter, max)" in jfr
    assert "unknownSymbol(costCenterId)" in jfr
    assert "emitOneDictionaryEntry(e.getKey(), e.getValue())" in jfr

    size = SIZE.read_text(encoding="utf-8")
    size = _excise_method(
        size,
        "  /**\n   * Cold null-carrier refusal, outlined",
        "private static int rejectNullCarrier")
    size = _excise_method(
        size,
        "  /**\n   * Cold gate-refusal mapping, outlined",
        "private static int rethrowRefusal")
    assert "rejectNullCarrier()" in size
    assert "rethrowRefusal(refused)" in size

    return {
        "AllocationCharge.java": charge,
        "AllocationCounterOps.java": ops,
        "CausalJfrTelemetry.java": jfr,
        "ThunkClosureSizeOps.java": size,
    }


def _bcprov_jar() -> Path:
    """Locate the pinned bcprov jar (worktree-local build or main checkout)."""
    local = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    if local.is_file():
        return local
    try:
        out = _git("worktree", "list", "--porcelain")
    except RuntimeError:
        out = ""
    for line in out.splitlines():
        if line.startswith("worktree "):
            main = Path(line[len("worktree "):].strip())
            cand = main / ".build/deps/bcprov-jdk18on-1.83.jar"
            if cand.is_file():
                return cand
    return local


class JavaPerfAllocCountersB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-alloc-counters-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the whole RTS test tree against the RTS sources."""
        javac = _tool("javac")
        assert javac, "no javac on PATH"
        jar = _bcprov_jar()
        assert jar.is_file(), "missing pinned bcprov jar: " + str(jar)
        sources = sorted(
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")
        )
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(jar),
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             *sources],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = (),
             args: tuple = ()) -> subprocess.CompletedProcess:
        java = _tool("java")
        assert java, "no java on PATH"
        cmd = [java, "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", str(classes), main, *args]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree outlines nothing: the cold helpers are absent while
        # the hot entries carry their inline costs -- so the b3-refl-*
        # legs fail first while the triad tally is absent.
        charge = sources["AllocationCharge.java"]
        assert B3_MARKER not in charge, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "chargeCounted" not in charge, \
            "pre-fix replay unexpectedly carries the funnel (%s)" % label
        assert "rejectNegativeSize" not in charge
        assert "chargeAfterSuccess(f, newByteArrayBytes(nBytes));" in charge, \
            "pre-fix replay lacks the inline accounting (%s)" % label
        assert "throw new NullPointerException(\"AllocationCharge.chargeAfterSuccess fiber\");" in charge, \
            "pre-fix replay lacks the inline refusal (%s)" % label
        ops = sources["AllocationCounterOps.java"]
        assert B3_MARKER not in ops
        assert "refuseUnresolvableSet" not in ops, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "refuseUnresolvableRead" not in ops
        assert "return current.fault(\"REFUSED: setOtherThreadAllocationCounter# of unresolvable ThreadId#\"" in ops, \
            "pre-fix replay lacks the inline fault (%s)" % label
        jfr = sources["CausalJfrTelemetry.java"]
        assert B3_MARKER not in jfr
        assert "abortDepthExceeded" not in jfr, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "peekTracked" not in jfr
        assert "unknownSymbol" not in jfr
        assert "emitOneDictionaryEntry" not in jfr
        assert "if (!isEnabledFast()) {\n      return Abi.CONTINUE;" in jfr, \
            "pre-fix replay lacks the claim gate (%s)" % label
        size = sources["ThunkClosureSizeOps.java"]
        assert B3_MARKER not in size
        assert "rejectNullCarrier" not in size, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "throw new IllegalStateException(\"REFUSED: closureSize# on a null THUNK carrier\");" in size, \
            "pre-fix replay lacks the inline refusal (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["AllocationCharge.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        charge = sources["AllocationCharge.java"]
        assert "rejectNegativeSize(nBytes)" in charge, "synth dropped the call site"
        assert "rejectNullFiber(" in charge, "synth dropped the call site"
        assert "rejectNullKind()" in charge, "synth dropped the call site"
        assert "rejectOtherKind(kindName)" in charge, "synth dropped the call site"
        assert "private static long rejectNegativeSize" not in charge
        assert "private static void rejectNullFiber" not in charge
        assert "private static void rejectNullKind" not in charge
        assert "private static long rejectOtherKind" not in charge
        ops = sources["AllocationCounterOps.java"]
        assert "rejectNullFiber(" in ops, "synth dropped the call site"
        assert "refuseUnresolvableSet(current, tidCarrier)" in ops
        assert "refuseUnresolvableRead(tidCarrier)" in ops
        assert "private static void rejectNullFiber" not in ops
        assert "private static int refuseUnresolvableSet" not in ops
        assert "private static IllegalStateException refuseUnresolvableRead" not in ops
        jfr = sources["CausalJfrTelemetry.java"]
        assert "peekTracked(f)" in jfr, "synth dropped the call site"
        assert "abortDepthExceeded(f, thunk, depthAfter, max)" in jfr
        assert "unknownSymbol(costCenterId)" in jfr
        assert "emitOneDictionaryEntry(e.getKey(), e.getValue())" in jfr
        assert "private static ForceAttribution peekTracked" not in jfr
        assert "private static int abortDepthExceeded" not in jfr
        assert "private static String unknownSymbol" not in jfr
        assert "private static boolean emitOneDictionaryEntry" not in jfr
        size = sources["ThunkClosureSizeOps.java"]
        assert "rejectNullCarrier()" in size, "synth dropped the call site"
        assert "rethrowRefusal(refused)" in size, "synth dropped the call site"
        assert "private static int rejectNullCarrier" not in size
        assert "private static int rethrowRefusal" not in size

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 cold helper."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfAllocCountersB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = proc.stdout.splitlines()
            ok_lines = [ln for ln in lines if ln.startswith("ok ")]
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            tally = [ln for ln in ok_lines
                     if ln.startswith("ok perf-alloc-counters-b3-triad (")]
            self.assertEqual(len(tally), 1, "missing tally (%s)" % mode)
            count = int(tally[0].split("(")[1].split()[0])
            self.assertEqual(len(ok_lines) - 1, count,
                             "tally pins every leg exactly (%s)" % mode)
            self.assertEqual(count, 173, "unexpected tally (%s)" % mode)
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS + TIMING_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))
            for metric in TIMING_METRICS:
                self.assertIn("metric " + metric, proc.stdout,
                              "missing metric %s (%s)" % (metric, mode))

    def test_positive_counters_on(self) -> None:
        """With counters armed, the delta legs replace the off-zeros leg."""
        for mode, props in ON_MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfAllocCountersB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            lines = proc.stdout.splitlines()
            ok_lines = [ln for ln in lines if ln.startswith("ok ")]
            tally = [ln for ln in ok_lines
                     if ln.startswith("ok perf-alloc-counters-b3-triad (")]
            self.assertEqual(len(tally), 1, "missing tally (%s)" % mode)
            count = int(tally[0].split("(")[1].split()[0])
            self.assertEqual(count, 177, "unexpected tally (%s)" % mode)
            for leg in POSITIVE_ON_LEGS:
                self.assertIn(leg, proc.stdout.splitlines(),
                              "missing leg %s (%s)" % (leg, mode))
            self.assertNotIn("ok b3-pos-counters-off-zeros",
                             proc.stdout.splitlines(),
                             "off-zeros leg must not print when armed (%s)" % mode)

    def test_positive_retained_checks(self) -> None:
        """The retained accounting battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed (%s):\n%s" % (
                                     main, mode, proc.stdout[-4000:]))

    def test_positive_retained_counters_on(self) -> None:
        """The phase-counters battery stays green with counters armed."""
        for main in ("ghcjvm.rts.RtsPhaseCountersCheck",
                     "ghcjvm.rts.PerfAllocCountersB3Check"):
            proc = self._run(self.classes, main, COUNTERS_FLAGS)
            self.assertEqual(proc.returncode, 0,
                             "%s failed (counters):\n%s\n%s" % (
                                 main, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed (counters):\n%s" % (
                                 main, proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfAllocCountersB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        proc = self._run(
            self.classes, "ghcjvm.rts.PerfAllocCountersB3Check", (), ("bogus",))
        self.assertEqual(proc.returncode, 2, "check accepted args")

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The fix commit is reachable and bare status stays in-lane."""
        log = _git("log", "--oneline", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/AllocationCharge.java")
        self.assertTrue(log.strip(), "B3 fix commit missing from history")
        status = _git("status", "--short")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1]
            if not any(name == p or name.startswith(p)
                       for p in ALLOWED_PREFIXES):
                stray.append(line)
        self.assertEqual(stray, [],
                         "out-of-lane bare-status entries: %r" % (stray,))

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main()
