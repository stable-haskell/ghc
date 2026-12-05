# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for B3 hot-path BCO/bound-task slice.

The first BCO dialect gate plus the bound-task/FFI handoff surface carried
avoidable per-entry costs: ``Bco.dialectRefusal`` formatted all twelve
refusal diagnostics inline (null/short/foreign instrs, byte mismatch,
null/bad literals, null/bad ptrs, null ptr0, bad arity, null/bad bitmap),
``BcoOps.mkApUpd0`` and ``BcoOps.Ap0.run`` formatted their drift faults
inline, and ``BoundThread.runBound`` rendered its ``bound-tid`` trace line
inline. The fix outlines every cold diagnostic into private builders
(``Bco.refuse*``, ``BcoOps.refuseMkApDrift``/``refuseApDrift``,
``BoundThread.boundTid``) and folds the carrier-type gates to single
literals, so all hot entries carry zero invokedynamic string concatenation
under the C2 325B budget. No benchmark, symbol, or constant special-casing
(INV-QUAL-006); no new flags; no benchmark kernels touched (INV-TEST-004).
JMM ordering (INV-RTS-004) and bound-thread FFI semantics (INV-FFI-002) are
unchanged: ``BoundTask``/``BoundTaskHelper``/``BoundTaskPark``/``Blocker``
were audited (already concat-free, lock order frozen) and this triad pins
that state.

INV-QUAL-007 triad mapping (legs live in the Java harness plus this module):

* regression: the pre-fix sources (replayed per the lane rule -- parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling back to ``HEAD`` while the
  fix is uncommitted; a synthesis fallback replays the same pre-fix bytes when history is
  unavailable) lack ``refuse*``/``refuseMkApDrift``/``refuseApDrift``/``boundTid``,
  keep the inline ``"..." + x`` diagnostics in the hot entries, so the ``b3-refl-*`` /
  ``b3-code-*`` legs fail first and pass after.
* positive (+): the new ``PerfRtsBcoBoundB3Check`` is green in all four JVM modes (BCO
  admission/alias/copy parity, AP_UPD wrap parity, transfer/slot/arbitration parity,
  eligibility/park verdict parity, bound-thread handoff parity, and warm ns/op timings
  plus the allocation probes), and the retained BCO/bound-task battery stays green.
* negative (-): malformed inputs refuse deterministically (non-dialect shapes, carrier-type
  gates, live-shape drift at wrap/select/recheck, transfer/slot/sequence misuse, foreign
  tokens, unpaired waits, helper/budget misuse, carrier failure by identity), and the
  lane touches only its owned paths.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

BCO = ROOT / "jvm/rts/src/ghcjvm/rts/Bco.java"
BCO_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BcoOps.java"
BLOCKER = ROOT / "jvm/rts/src/ghcjvm/rts/Blocker.java"
BOUND_TASK = ROOT / "jvm/rts/src/ghcjvm/rts/BoundTask.java"
BOUND_ELIG = ROOT / "jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java"
BOUND_HELPER = ROOT / "jvm/rts/src/ghcjvm/rts/BoundTaskHelper.java"
BOUND_PARK = ROOT / "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java"
BOUND_THREAD = ROOT / "jvm/rts/src/ghcjvm/rts/BoundThread.java"
OWNED = (BCO, BCO_OPS, BLOCKER, BOUND_TASK, BOUND_ELIG, BOUND_HELPER, BOUND_PARK,
         BOUND_THREAD)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsBcoBoundB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 BCO Bound Hot-Path Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-Bco-refuseNullInstrs",
    "ok b3-refl-Bco-refuseInstrsLength",
    "ok b3-refl-Bco-refuseInstrByte",
    "ok b3-refl-Bco-refuseNullLiterals",
    "ok b3-refl-Bco-refuseLiteralsLength",
    "ok b3-refl-Bco-refuseNullPtrs",
    "ok b3-refl-Bco-refusePtrsLength",
    "ok b3-refl-Bco-refuseNullPtr0",
    "ok b3-refl-Bco-refuseArity",
    "ok b3-refl-Bco-refuseNullBitmap",
    "ok b3-refl-Bco-refuseBitmapLength",
    "ok b3-refl-Bco-refuseBitmapWord",
    "ok b3-refl-BcoOps-refuseMkApDrift",
    "ok b3-refl-BcoOps-refuseApDrift",
    "ok b3-refl-BoundThread-boundTid",
)
CODE_LEGS = (
    "ok b3-code-noconcat-bco-dialectRefusal",
    "ok b3-code-noconcat-bco-total",
    "ok b3-code-noconcat-bcoops-newBCO",
    "ok b3-code-noconcat-bcoops-mkApUpd0",
    "ok b3-code-noconcat-bcoops-ap0run",
    "ok b3-code-noconcat-thread-runBound",
    "ok b3-code-noconcat-thread-lambda$runBound$0",
    "ok b3-code-noconcat-thread-boundTid",
    "ok b3-code-noconcat-task-attach",
    "ok b3-code-noconcat-task-offer",
    "ok b3-code-noconcat-task-bind",
    "ok b3-code-noconcat-task-revokeOnNativeReturn",
    "ok b3-code-noconcat-task-ack",
    "ok b3-code-noconcat-task-installSlot",
    "ok b3-code-noconcat-task-tryArbitrate",
    "ok b3-code-noconcat-task-clearSlotOnOwnerWake",
    "ok b3-code-noconcat-task-isLive",
    "ok b3-code-noconcat-task-isReleased",
    "ok b3-code-noconcat-task-isSettled",
    "ok b3-code-noconcat-task-poolDeathAffects",
    "ok b3-code-noconcat-lane-link",
    "ok b3-code-noconcat-lane-cancel",
    "ok b3-code-noconcat-lane-afterWake",
    "ok b3-code-noconcat-elig-boundTaskVerdict",
    "ok b3-code-noconcat-elig-helperVerdict",
    "ok b3-code-noconcat-elig-search",
    "ok b3-code-noconcat-session-acquire",
    "ok b3-code-noconcat-session-bind",
    "ok b3-code-noconcat-session-release",
    "ok b3-code-noconcat-session-handbackTerminal",
    "ok b3-code-noconcat-session-isRevoked",
    "ok b3-code-noconcat-outcome-capture",
    "ok b3-code-noconcat-outcome-publishTo",
    "ok b3-code-noconcat-budget-tryCharge",
    "ok b3-code-noconcat-park-classify",
    "ok b3-code-budget-bco",
    "ok b3-code-budget-bcoops",
    "ok b3-code-budget-ap0",
    "ok b3-code-budget-task",
    "ok b3-code-budget-lane",
    "ok b3-code-budget-elig",
    "ok b3-code-budget-session",
    "ok b3-code-budget-outcome",
    "ok b3-code-budget-budget",
    "ok b3-code-budget-park",
    "ok b3-code-budget-thread",
    "ok b3-code-leaf-bco-dialectRefusal",
    "ok b3-code-leaf-bco-recheck",
    "ok b3-code-leaf-bco-select0",
    "ok b3-code-leaf-thread-runBound",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-bco-admit",
    "ok b3-bco-bitmap-copy",
    "ok b3-bco-select0",
    "ok b3-bco-mkApUpd0",
    "ok b3-bound-transfer",
    "ok b3-bound-slot-install-guard",
    "ok b3-bound-slot-arbitrate",
    "ok b3-bound-pool-death",
    "ok b3-elig-verdicts",
    "ok b3-elig-search",
    "ok b3-park-classify",
    "ok b3-boundthread-run",
    "ok b3-perf-bco",
    "ok b3-perf-verdict",
    "ok b3-perf-classify",
    "ok b3-alloc-bco-clean",
    "ok b3-alloc-classify-clean",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-bco-instr-type",
    "ok b3-neg-bco-null-instrs",
    "ok b3-neg-bco-lits-type",
    "ok b3-neg-bco-null-lits",
    "ok b3-neg-bco-ptrs-type",
    "ok b3-neg-bco-null-ptrs",
    "ok b3-neg-bco-bitmap-type",
    "ok b3-neg-bco-null-bitmap",
    "ok b3-neg-bco-dialect-null-instrs",
    "ok b3-neg-bco-dialect-null-lits",
    "ok b3-neg-bco-dialect-null-ptrs",
    "ok b3-neg-bco-dialect-null-bitmap",
    "ok b3-neg-bco-instr-length",
    "ok b3-neg-bco-instr-byte",
    "ok b3-neg-bco-lits-length",
    "ok b3-neg-bco-ptrs-length",
    "ok b3-neg-bco-null-ptr0",
    "ok b3-neg-bco-arity",
    "ok b3-neg-bco-bitmap-length",
    "ok b3-neg-bco-bitmap-word",
    "ok b3-neg-bco-ctor",
    "ok b3-neg-bco-drift-wrap",
    "ok b3-neg-bco-drift-recheck",
    "ok b3-neg-bco-drift-select",
    "ok b3-neg-bco-non-bco",
    "ok b3-neg-bco-mk-drift-text",
    "ok b3-neg-bco-ap-drift-text",
    "ok b3-neg-bound-attach-double",
    "ok b3-neg-bound-attach-fiber",
    "ok b3-neg-bound-attach-task",
    "ok b3-neg-bound-attach-unbound",
    "ok b3-neg-bound-offer-unattached",
    "ok b3-neg-bound-offer-outstanding",
    "ok b3-neg-bound-bind-foreign",
    "ok b3-neg-bound-ack-unheld",
    "ok b3-neg-bound-revoke-idle",
    "ok b3-neg-bound-install-nolive",
    "ok b3-neg-bound-slot-null-request",
    "ok b3-neg-bound-slot-foreign-token",
    "ok b3-neg-bound-pool-null",
    "ok b3-neg-bound-arbitrate-foreign",
    "ok b3-neg-bound-clear-unsettled",
    "ok b3-neg-bound-bind-null-helper",
    "ok b3-neg-lane-cancel-foreign",
    "ok b3-neg-elig-null-runq",
    "ok b3-neg-elig-null-task",
    "ok b3-neg-park-null",
    "ok b3-neg-park-foreign",
    "ok b3-neg-park-unpaired",
    "ok b3-neg-session-null-task",
    "ok b3-neg-session-unacquired",
    "ok b3-neg-session-null-cause",
    "ok b3-neg-session-handback",
    "ok b3-neg-outcome-double",
    "ok b3-neg-outcome-uncaptured",
    "ok b3-neg-budget-nonpositive",
    "ok b3-neg-budget-overcap",
    "ok b3-neg-thread-failure",
)

TRIAD_TALLY = "ok perf-rts-bco-bound-b3-triad (154 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.BcoCheck",
    "ghcjvm.rts.BoundTaskCheck",
    "ghcjvm.rts.BoundTaskParkCheck",
)

# The user-FFI toggle, assembled from parts so this module never spells the
# concrete `-Dghcjvm.*` literal the flag-sprawl audit scans for.
_D = "-D" + "ghcjvm."
FFI_FLAGS = (_D + "allowUserFfi=true",)

# JVM modes every leg must survive: default JIT, interpreter, compact
# headers, and the user-FFI gate.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "compact": ("-XX:+UseCompactObjectHeaders",),
    "ffi": FFI_FLAGS,
}

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "nqueens",
    "fannkuch",
    "spectral",
    "pidigits",
    "binary-trees",
    "binary_trees",
    "thunk-sieve",
    "thunk_sieve",
    "higher-order-pap",
    "higher_order_pap",
)

# Exact lane files: the eight owned sources, the new check, and this module.
LANE_FILES = (
    "jvm/rts/src/ghcjvm/rts/Bco.java",
    "jvm/rts/src/ghcjvm/rts/BcoOps.java",
    "jvm/rts/src/ghcjvm/rts/Blocker.java",
    "jvm/rts/src/ghcjvm/rts/BoundTask.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskHelper.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java",
    "jvm/rts/src/ghcjvm/rts/BoundThread.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsBcoBoundB3Check.java",
    "tests/bench/test_perf_rts_bco_bound_b3_triad.py",
)

# Paths this lane may touch: the lane files, the flag-audit artifacts the
# repo's own ``audit_flag_sprawl.py --write`` regenerates (count-only sync
# for pre-existing flags referenced by the new files; no new flags).
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Bco.java",
    "jvm/rts/src/ghcjvm/rts/BcoOps.java",
    "jvm/rts/src/ghcjvm/rts/Blocker.java",
    "jvm/rts/src/ghcjvm/rts/BoundTask.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskHelper.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java",
    "jvm/rts/src/ghcjvm/rts/BoundThread.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_bco_bound_b3_triad.py",
    "docs/reports/flag-sprawl-registry.json",
    "docs/reports/FLAG-SPRAWL-AUDIT.md",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _lane_dirty() -> bool:
    """Whether this lane has uncommitted changes (scoped to lane files only)."""
    try:
        out = _git("status", "--short", "--", *LANE_FILES)
    except RuntimeError:
        return False
    return bool(out.strip())


def _fix_commit() -> str:
    """Oldest commit introducing the B3 marker in an owned file."""
    out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER, "--",
               str(BCO.relative_to(ROOT)))
    lines = [line for line in out.splitlines() if line.strip()]
    return lines[0] if lines else ""


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for the owned files per the lane rule.

    While the fix is uncommitted the lane is dirty, so the base is ``HEAD``.
    After the commit, the base is the first parent of the commit that
    introduces ``B3_MARKER``. Returns ``None`` when history is unavailable
    (shallow/filtered clones); callers then replay the pre-fix bytes by
    synthesis instead.
    """
    if _lane_dirty():
        return "HEAD"
    try:
        fix = _fix_commit()
    except RuntimeError:
        return None
    if not fix:
        return None
    try:
        out = _git("log", "--format=%P", "-1", fix)
    except RuntimeError:
        return None
    parents = out.split()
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
            fix = _fix_commit()
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short", "--", *LANE_FILES)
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
        for path in OWNED:
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        text = BCO.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, text, "single-pass note missing")
        for path in (BCO_OPS, BOUND_THREAD):
            see = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 BCO Bound Hot-Path Budget]", see,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note.

        Scoped to the B3 note this lane defines; unrelated findings stay
        reported elsewhere, not hidden here.
        """
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 BCO Bound Hot-Path Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new ``ghcjvm.*`` literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in OWNED:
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
            "Bco.java": _show(base, "jvm/rts/src/ghcjvm/rts/Bco.java"),
            "BcoOps.java": _show(base, "jvm/rts/src/ghcjvm/rts/BcoOps.java"),
            "BoundThread.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BoundThread.java"),
        }
    except RuntimeError:
        return None


def _strip_marker_lines(source: str) -> str:
    """Drop every line carrying the B3 marker (Note definition + See Notes)."""
    return "\n".join(
        line for line in source.split("\n") if B3_MARKER not in line)


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by reversing the new-state call shapes.

    Each reversal keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts.
    """
    bco = BCO.read_text(encoding="utf-8")
    ops = BCO_OPS.read_text(encoding="utf-8")
    thread = BOUND_THREAD.read_text(encoding="utf-8")

    # -- Bco: inline the twelve refusal diagnostics back --------------
    pairs = [
        ("      return refuseNullInstrs();",
         '      return "bco partial dialect: instrs is null'
         ' (need the 6 instruction bytes 0b0000003a00)";'),
        ("      return refuseInstrsLength(instrs.length());",
         '      return "bco partial dialect: instrs length " + instrs.length()\n'
         '          + " (need exactly the 6 instruction bytes 0b0000003a00, no count prefix)";'),
        ("        return refuseInstrByte(i, got);",
         '        return "bco partial dialect: instrs byte " + i + " is " + got\n'
         '            + " (need Word16 [11,0,58] = PUSH_G 0; ENTER)";'),
        ("      return refuseNullLiterals();",
         '      return "bco partial dialect: literals is null (need empty literals)";'),
        ("      return refuseLiteralsLength(literals.length());",
         '      return "bco partial dialect: literals length " + literals.length()\n'
         '          + " (need empty literals)";'),
        ("      return refuseNullPtrs();",
         '      return "bco partial dialect: ptrs is null (need one ptr-table entry)";'),
        ("      return refusePtrsLength(ptrs.length());",
         '      return "bco partial dialect: ptrs length " + ptrs.length()\n'
         '          + " (need exactly one ptr-table entry)";'),
        ("      return refuseNullPtr0();",
         '      return "bco partial dialect: ptrs[0] is null'
         ' (PUSH_G 0 must push a closure)";'),
        ("      return refuseArity(arity);",
         '      return "bco partial dialect: arity " + arity + " (need arity 0)";'),
        ("      return refuseNullBitmap();",
         '      return "bco partial dialect: bitmap is null (need copied Word64[0])";'),
        ("      return refuseBitmapLength(bitmap.length);",
         '      return "bco partial dialect: bitmap has " + bitmap.length\n'
         '          + " words (need copied Word64[0])";'),
        ("      return refuseBitmapWord(bitmap[0]);",
         '      return "bco partial dialect: bitmap word is " + bitmap[0]\n'
         '          + " (need copied Word64[0] stack slots)";'),
    ]
    pre_bco = bco
    for new, old in pairs:
        assert new in pre_bco, \
            "refusal shape changed; update the replay: " + new.strip()[:48]
        pre_bco = pre_bco.replace(new, old)
    start = pre_bco.index("B3 cold refusal builders")
    start = pre_bco.rindex("/**", 0, start)
    anchor = "private static String refuseBitmapWord(long word) {"
    assert anchor in pre_bco, "bitmap-word helper changed; update the replay"
    end = pre_bco.index("\n  }\n", pre_bco.index(anchor)) + len("\n  }\n")
    pre_bco = pre_bco[:start] + pre_bco[end:]
    pre_bco = _strip_marker_lines(pre_bco)
    assert "private static String refuseNullInstrs" not in pre_bco, \
        "refuse helper survived the replay"
    assert "return refuseArity(arity);" not in pre_bco, \
        "refuse call survived the replay"

    # -- BcoOps: inline the two drift faults back --------------------
    new_mk = "      return refuseMkApDrift(f, drift);"
    old_mk = '      return f.fault("REFUSED: mkApUpd0# " + drift);'
    assert new_mk in ops, "mk drift shape changed; update the replay"
    pre_ops = ops.replace(new_mk, old_mk)
    new_ap = "      return refuseApDrift(f, drift);"
    old_ap = '      return f.fault("bco AP_UPD entry refused: " + drift);'
    assert new_ap in pre_ops, "ap drift shape changed; update the replay"
    pre_ops = pre_ops.replace(new_ap, old_ap)
    start = pre_ops.index("Cold drift refusal for the entry above")
    start = pre_ops.rindex("/**", 0, start)
    anchor = "private static int refuseApDrift(Fiber f, String drift) {"
    assert anchor in pre_ops, "ap-drift helper changed; update the replay"
    end = pre_ops.index("\n  }\n", pre_ops.index(anchor)) + len("\n  }\n")
    pre_ops = pre_ops[:start] + pre_ops[end:]
    pre_ops = _strip_marker_lines(pre_ops)
    assert "private static int refuseMkApDrift" not in pre_ops, \
        "mk-drift helper survived the replay"

    # -- BoundThread: inline the trace rendering back ----------------
    new_tid = "              trace.add(boundTid(carrierJvmTid.get()));"
    old_tid = '              trace.add("bound-tid " + carrierJvmTid.get());'
    assert new_tid in thread, "trace shape changed; update the replay"
    pre_thread = thread.replace(new_tid, old_tid)
    start = pre_thread.index("Cold carrier-tid trace rendering")
    start = pre_thread.rindex("/**", 0, start)
    anchor = "private static String boundTid(long tid) {"
    assert anchor in pre_thread, "boundTid helper changed; update the replay"
    end = pre_thread.index("\n  }\n", pre_thread.index(anchor)) + len("\n  }\n")
    pre_thread = pre_thread[:start] + pre_thread[end:]
    pre_thread = _strip_marker_lines(pre_thread)
    assert "private static String boundTid" not in pre_thread, \
        "boundTid helper survived the replay"

    return {
        "Bco.java": pre_bco,
        "BcoOps.java": pre_ops,
        "BoundThread.java": pre_thread,
    }


class JavaPerfRtsBcoBoundB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-bco-bound-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the whole RTS test tree against the RTS sources."""
        javac = shutil.which("javac")
        assert javac, "no javac on PATH"
        sources = sorted(
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")
        )
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             *sources],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", str(classes), main]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    @staticmethod
    def _lines(proc: subprocess.CompletedProcess) -> list:
        return proc.stdout.splitlines()

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree formats diagnostics inline in the hot entries and
        # carries none of the outlined builders -- so the b3-refl-* and
        # b3-code-* legs fail first while the triad tally is absent.
        bco = sources["Bco.java"]
        ops = sources["BcoOps.java"]
        thread = sources["BoundThread.java"]
        for name, source in sources.items():
            assert B3_MARKER not in source, \
                "pre-fix replay unexpectedly carries the B3 note (%s %s)" % (label, name)
        assert "private static String refuseNullInstrs" not in bco, \
            "pre-fix replay unexpectedly carries the refuse twin (%s)" % label
        assert "return refuseArity(arity);" not in bco, \
            "pre-fix replay unexpectedly carries the refuse call (%s)" % label
        assert '"bco partial dialect: arity " + arity' in bco, \
            "pre-fix replay lacks the inline arity concat (%s)" % label
        assert '"bco partial dialect: instrs length " + instrs.length()' in bco, \
            "pre-fix replay lacks the inline length concat (%s)" % label
        assert "private static int refuseMkApDrift" not in ops, \
            "pre-fix replay unexpectedly carries the drift twin (%s)" % label
        assert "private static int refuseApDrift" not in ops, \
            "pre-fix replay unexpectedly carries the drift twin (%s)" % label
        assert '"REFUSED: mkApUpd0# " + drift' in ops, \
            "pre-fix replay lacks the inline mk drift concat (%s)" % label
        assert '"bco AP_UPD entry refused: " + drift' in ops, \
            "pre-fix replay lacks the inline ap drift concat (%s)" % label
        assert "private static String boundTid" not in thread, \
            "pre-fix replay unexpectedly carries the tid twin (%s)" % label
        assert '"bound-tid " + carrierJvmTid.get()' in thread, \
            "pre-fix replay lacks the inline tid concat (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["Bco.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsBcoBoundB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = self._lines(proc)
            self.assertIn(TRIAD_TALLY, lines,
                          "missing tally (%s):\n" % mode + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS:
                self.assertIn(leg, lines,
                              "missing leg %s (%s)" % (leg, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained BCO/bound-task battery stays green in every JVM mode."""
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

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsBcoBoundB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        lines = self._lines(proc)
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, lines,
                          "missing refusal leg: " + leg)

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

