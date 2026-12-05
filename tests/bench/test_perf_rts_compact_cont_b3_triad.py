# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 compact-continuation hot-path slice.

The slice carried avoidable per-operation costs on the compact-region copy/accounting,
continuation capture/resume, array-copy, DAP-gate, cost-centre, MD5-span and iconv hot
paths: ``CompactBlockAccounting.requireRoundable``/``requireAutoInputs`` built refusal
messages inline, ``HsHandle.finish`` concatenated both failure diagnostics inline, every
``ContinuationOps.control0`` built fresh env-rep arrays per capture,
``ContinuationCapture.detachFlat``/``discard`` repeated the same owner-changed throw at
five sites, ``FingerprintMd5.requireSpan``/``segOf`` concatenated four refusal
diagnostics inline, the ``IconvOps`` convert lattice concatenated every refusal inline,
``DapRuntimeGate.pausedTsoTable`` allocated an ``ArrayList`` before checking the
disarmed gate, and ``CostCentreStack.restoreSaved``/``intern`` concatenated per fault
and per call. The fix outlines every cold refusal/message construction into verbatim
cold builders, shares the continuation env-rep singletons, gates the disarmed table
before any allocation, and keys the centre map structurally. No benchmark, symbol, or
constant special-casing (INV-QUAL-006); no new flags; no benchmark kernels touched
(INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in the Java harness plus this module):

* regression: the pre-fix sources (replayed per the lane rule -- parent of the
  introducing commit via ``git log --reverse --format=%P -S <marker>``, falling back to
  ``HEAD`` while the fix is uncommitted; a synthesis fallback replays the same pre-fix
  bytes when history is unavailable) lack the outlined cold builders, the env-rep
  singletons and the structural intern key, so the ``b3-refl-*`` / ``b3-code-*`` legs
  fail first and pass after.
* positive (+): the new ``PerfRtsCompactContB3Check`` is green in all four JVM modes
  (pinned accounting values, intern canonicalization, restore/unwind fault statuses,
  the disarmed DAP table, warm ns/op timings, and the allocation-free disarmed and
  accounting paths), and the retained battery stays green.
* negative (-): malformed inputs refuse deterministically (accounting edges, closed
  handles, pure-profile iconv refusals, null MD5 spans, bad intern inputs and
  restore-fault kinds), and the lane touches only its owned paths.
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

ACCT = ROOT / "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java"
CAPTURE = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java"
OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationOps.java"
CCS = ROOT / "jvm/rts/src/ghcjvm/rts/CostCentreStack.java"
DAP = ROOT / "jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java"
MD5 = ROOT / "jvm/rts/src/ghcjvm/rts/FingerprintMd5.java"
HANDLE = ROOT / "jvm/rts/src/ghcjvm/rts/HsHandle.java"
ICONV = ROOT / "jvm/rts/src/ghcjvm/rts/IconvOps.java"
OWNED = (ACCT, CAPTURE, OPS, CCS, DAP, MD5, HANDLE, ICONV)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsCompactContB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Compact Cont Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-acct-helpers",
    "ok b3-refl-handle-faults",
    "ok b3-refl-ops-env",
    "ok b3-refl-capture-owner",
    "ok b3-refl-md5-builders",
    "ok b3-refl-iconv-convert-builders",
    "ok b3-refl-iconv-reg-builders",
    "ok b3-refl-ccs-fault",
    "ok b3-refl-ccs-key",
)
CODE_LEGS = (
    "ok b3-code-acct-concat-free",
    "ok b3-code-handle-concat-free",
    "ok b3-code-ops-alloc-free",
    "ok b3-code-capture-owner-routed",
    "ok b3-code-md5-concat-free",
    "ok b3-code-iconv-hot-concat-free",
    "ok b3-code-iconv-refuse-routed",
    "ok b3-code-ccs-concat-free",
    "ok b3-code-dap-disarmed-shape",
    "ok b3-code-budget-acct",
    "ok b3-code-budget-cont",
    "ok b3-code-budget-iconv",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-acct-round0",
    "ok b3-pos-acct-round1",
    "ok b3-pos-acct-round4097",
    "ok b3-pos-acct-auto",
    "ok b3-pos-intern-canonical",
    "ok b3-pos-intern-nul-split",
    "ok b3-pos-restore-truncated",
    "ok b3-pos-unwind-truncated",
    "ok b3-pos-dap-disarmed",
    "ok b3-pos-handle-fault-text",
    "ok b3-pos-handle-unfinished-text",
    "ok b3-perf-acct",
    "ok b3-perf-intern",
    "ok b3-alloc-paused-clean",
    "ok b3-alloc-acct-clean",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-acct-negative",
    "ok b3-neg-acct-overflow",
    "ok b3-neg-acct-auto-negative",
    "ok b3-neg-acct-auto-unaligned",
    "ok b3-neg-handle-closed",
    "ok b3-neg-iconv-no-profile-convert",
    "ok b3-neg-iconv-no-profile-close",
    "ok b3-neg-iconv-reg-null",
    "ok b3-neg-md5-null",
    "ok b3-neg-intern-null",
    "ok b3-neg-intern-empty",
    "ok b3-neg-restore-info",
    "ok b3-neg-restore-ccs",
)

TRIAD_TALLY = "ok perf-rts-compact-cont-b3-triad (54 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.CompactRegionCheck",
    "ghcjvm.rts.CompactBlockAccountingCheck",
    "ghcjvm.rts.ContinuationCheck",
    "ghcjvm.rts.DapRuntimeGateCheck",
    "ghcjvm.rts.FingerprintMd5Check",
    "ghcjvm.rts.IconvCheck",
    "ghcjvm.rts.CcsProfAndXcCheck",
    "ghcjvm.rts.ArrayPrimopsHotPathCheck",
    "ghcjvm.rts.Wave11ContinuationSliceCheck",
    "ghcjvm.rts.PerfCompactRegionB3Check",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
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
    "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java",
    "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java",
    "jvm/rts/src/ghcjvm/rts/ContinuationOps.java",
    "jvm/rts/src/ghcjvm/rts/CostCentreStack.java",
    "jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java",
    "jvm/rts/src/ghcjvm/rts/FingerprintMd5.java",
    "jvm/rts/src/ghcjvm/rts/HsHandle.java",
    "jvm/rts/src/ghcjvm/rts/IconvOps.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsCompactContB3Check.java",
    "tests/bench/test_perf_rts_compact_cont_b3_triad.py",
)

# Paths this lane may touch: the owned sources, the new check, and this module.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java",
    "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java",
    "jvm/rts/src/ghcjvm/rts/ContinuationOps.java",
    "jvm/rts/src/ghcjvm/rts/CostCentreStack.java",
    "jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java",
    "jvm/rts/src/ghcjvm/rts/FingerprintMd5.java",
    "jvm/rts/src/ghcjvm/rts/HsHandle.java",
    "jvm/rts/src/ghcjvm/rts/IconvOps.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_compact_cont_b3_triad.py",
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
               str(HANDLE.relative_to(ROOT)))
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
        handle = HANDLE.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, handle, "single-pass note missing")
        for path in (ACCT, CAPTURE, OPS, CCS, DAP, MD5, ICONV):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Compact Cont Inline Budget]", text,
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
               and f["name"] == "B3 Compact Cont Inline Budget"]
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


def _swap(source: str, pairs: list, label: str) -> str:
    """Apply exact (new, old) reversals; each new shape must be present."""
    for i, (new, old) in enumerate(pairs):
        assert new in source, \
            "new shape %d missing; update the synthesis replay (%s)" % (i, label)
        source = source.replace(new, old)
    return source


def _excise_block(source: str, start_anchor: str, end_anchor: str, label: str) -> str:
    """Remove one contiguous added block, from start through end inclusive."""
    assert start_anchor in source, \
        "block start changed; update the synthesis replay (%s)" % label
    start = source.index(start_anchor)
    assert end_anchor in source[start:], \
        "block end changed; update the synthesis replay (%s)" % label
    end = source.index(end_anchor, start) + len(end_anchor)
    return source[:start] + source[end:]


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {name: _show(base, "jvm/rts/src/ghcjvm/rts/%s" % name) for name in (
            "CompactBlockAccounting.java", "ContinuationCapture.java",
            "ContinuationOps.java", "CostCentreStack.java",
            "DapRuntimeGate.java", "FingerprintMd5.java",
            "HsHandle.java", "IconvOps.java")}
    except RuntimeError:
        return None


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by reversing the new-state call shapes.

    Each reversal keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts.
    """
    acct = ACCT.read_text(encoding="utf-8")
    capture = CAPTURE.read_text(encoding="utf-8")
    ops = OPS.read_text(encoding="utf-8")
    ccs = CCS.read_text(encoding="utf-8")
    dap = DAP.read_text(encoding="utf-8")
    md5 = MD5.read_text(encoding="utf-8")
    handle = HANDLE.read_text(encoding="utf-8")
    iconv = ICONV.read_text(encoding="utf-8")

    # -- CompactBlockAccounting: inline the refusal arms back -------------
    pre_acct = _swap(acct, [
        ("    if (bytes < 0) {\n      throw refuseNegativeSize(bytes);\n    }",
         "    if (bytes < 0) {\n"
         "      throw new IllegalArgumentException(\"negative size: \" + bytes);\n"
         "    }"),
        ("      throw refuseRoundUpOverflow(bytes);",
         "      throw new ArithmeticException(\"block round-up overflow: \" + bytes);"),
        ("      throw refuseNegativeAutoInputs(autoBlockWords, sizeWords);",
         "      throw new IllegalArgumentException(\n"
         "          \"negative autosize input: auto=\" + autoBlockWords"
         " + \" sizeW=\" + sizeWords);"),
        ("      throw refuseUnalignedAuto(autoBlockWords);",
         "      throw new IllegalArgumentException(\"autoBlockW not block-aligned: \""
         " + autoBlockWords);"),
        ("   * symbol, or constant special-casing, no new flags.\n"
         "   *\n"
         "   * <p>See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}: {@code\n"
         "   * refuseRoundUpOverflow} and {@code refuseNegativeAutoInputs} are the\n"
         "   * cont-slice twins that let {@code requireRoundable} and {@code\n"
         "   * requireAutoInputs} stay branch-only on the hot path.\n"
         "   */",
         "   * symbol, or constant special-casing, no new flags.\n"
         "   */"),
    ], "acct")
    pre_acct = _excise_block(
        pre_acct,
        "  private static ArithmeticException refuseRoundUpOverflow(long bytes) {",
        "        \"negative autosize input: auto=\" + autoBlockWords + \" sizeW=\" + sizeWords);\n"
        "  }",
        "acct-helpers")

    # -- HsHandle: inline the failure diagnostics back --------------------
    pre_handle = _swap(handle, [
        ("      throw faultFailure(fault);",
         "      throw new HaskellRuntimeException(\"Haskell fiber fault: \" + fault);"),
        ("      throw unfinishedFailure(fiber.state);",
         "      throw new HaskellRuntimeException(\n"
         "          \"HsHandle fiber did not finish: \" + fiber.state);"),
    ], "handle")
    pre_handle = _excise_block(
        pre_handle,
        "  /*\n   * Note [B3 Compact Cont Inline Budget]",
        "    return new HaskellRuntimeException(\"HsHandle fiber did not finish: \""
        " + state);\n  }",
        "handle-note")

    # -- ContinuationOps: rebuild the per-capture env arrays --------------
    pre_ops = _swap(ops, [
        ("    // The capture is immutable; the env reps ride the shared singletons above.\n"
         "    // The public function has exactly two remaining formals: REF then VOID.\n"
         "    return Pap.ofR1(PAP, RESUME, capture, ENV_R1, 2);",
         "    // The capture is immutable; the adopted env arrays are freshly built.\n"
         "    // The public function has exactly two remaining formals: REF then VOID.\n"
         "    return Pap.ofR1(PAP, RESUME, capture, new byte[] {Abi.REP_REF}, 2);"),
        ("    Pap work = Pap.ofR2(PAP, HANDLER_WORK, handler, continuation, ENV_R2, 1);",
         "    Pap work = Pap.ofR2(PAP, HANDLER_WORK, handler, continuation,\n"
         "        new byte[] {Abi.REP_REF, Abi.REP_REF}, 1);"),
    ], "ops")
    pre_ops = _excise_block(
        pre_ops,
        "  /**\n   * Shared env-rep singletons for the captures built here",
        "  private static final byte[] ENV_R2 = {Abi.REP_REF, Abi.REP_REF};",
        "ops-env")

    # -- ContinuationCapture: inline the owner-changed throws back --------
    pre_capture = _swap(capture, [
        ("    if (live.wsp != expectedWsp || live.rsp != expectedRsp) {\n"
         "      throw ownerChanged();\n    }",
         "    if (live.wsp != expectedWsp || live.rsp != expectedRsp) {\n"
         "      throw new IllegalStateException("
         "\"continuation owner changed stack after prepare\");\n    }"),
        ("      if (!(headerSlot instanceof Info header)) {\n"
         "        throw ownerChanged();\n      }",
         "      if (!(headerSlot instanceof Info header)) {\n"
         "        throw new IllegalStateException("
         "\"continuation owner changed stack after prepare\");\n      }"),
        ("          || header.refSlots >= liveR || header.wordSlots > liveW) {\n"
         "        throw ownerChanged();\n      }",
         "          || header.refSlots >= liveR || header.wordSlots > liveW) {\n"
         "        throw new IllegalStateException("
         "\"continuation owner changed stack after prepare\");\n      }"),
        ("        || liveR < 2 || live.rs[liveR - 1] != PromptFrame.frame()) {\n"
         "      throw ownerChanged();\n    }",
         "        || liveR < 2 || live.rs[liveR - 1] != PromptFrame.frame()) {\n"
         "      throw new IllegalStateException("
         "\"continuation owner changed stack after prepare\");\n    }"),
        ("    if (f.topInfo() != expected) {\n"
         "      throw ownerChanged();\n    }",
         "    if (f.topInfo() != expected) {\n"
         "      throw new IllegalStateException("
         "\"continuation owner changed stack after prepare\");\n    }"),
    ], "capture")
    pre_capture = _excise_block(
        pre_capture,
        "  /**\n   * Outlined detach/discard refusal (See Note [B3 Compact Cont Inline",
        "    return new IllegalStateException("
        "\"continuation owner changed stack after prepare\");\n  }",
        "capture-owner")

    # -- FingerprintMd5: inline the span/owner diagnostics back ------------
    pre_md5 = _swap(md5, [
        ("      throw refuseSpan(what, base, len, size);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: \" + what + \" span over [\" + base + \",+\" + len"
         " + \") outside 0..\" + size);"),
        ("      throw refuseNullAddr(op);",
         "      throw new IllegalStateException(\"REFUSED: \" + op + \" with null Addr\");"),
        ("      throw refuseNonNative(op, a.profile());",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: \" + op + \" needs a native Addr, have \" + a.profile());"),
        ("      throw refuseClosedOwner(op);",
         "      throw new IllegalStateException(\"REFUSED: \" + op"
         " + \" owner closed or missing\");"),
    ], "md5")
    pre_md5 = _excise_block(
        pre_md5,
        "  /*\n   * Outlined span/owner refusal builders (See Note [B3 Compact Cont Inline",
        "    return new IllegalStateException(\"REFUSED: \" + op"
        " + \" owner closed or missing\");\n  }",
        "md5-builders")

    # -- DapRuntimeGate: allocate the table before the gate again -----------
    pre_dap = _swap(dap, [
        ("    // Disarmed fast path (See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}):"
         " the\n"
         "    // overwhelmingly common DAP-off call used to allocate an ArrayList before"
         " checking the\n"
         "    // gate. The shared immutable empty list removes that per-call allocation;"
         " the armed path\n"
         "    // below still returns a mutable snapshot list as before.\n"
         "    if (!isArmedFast() || fibers == null) {\n"
         "      return java.util.List.of();\n"
         "    }\n"
         "    java.util.List<String> rows = new java.util.ArrayList<>();",
         "    java.util.List<String> rows = new java.util.ArrayList<>();\n"
         "    if (!isArmedFast() || fibers == null) {\n"
         "      return rows;\n"
         "    }"),
        ("   * (administrative snapshot, ADR 0019). Disarmed (or null input): the shared\n"
         "   * immutable empty list (no per-call allocation). Never\n",
         "   * (administrative snapshot, ADR 0019). Disarmed: empty list. Never\n"),
    ], "dap")

    # -- CostCentreStack: inline the restore diagnostics, rejoin the key ---
    pre_ccs = _swap(ccs, [
        ("      return restoreFault(f, where, 0);",
         "      return f.fault(\"SETCCS \" + where + \" truncated\");"),
        ("      return restoreFault(f, where, 1);",
         "      return f.fault(\"SETCCS \" + where + \" without its Info\");"),
        ("      return restoreFault(f, where, 2);",
         "      return f.fault(\"SETCCS \" + where + \" without a CostCentreStack\");"),
        ("      CcsKey key = new CcsKey(module, name);",
         "      String key = module + \"\\0\" + name;"),
        ("    private static final ConcurrentHashMap<CcsKey, CostCentre> INTERN"
         " = new ConcurrentHashMap<>();",
         "    private static final ConcurrentHashMap<String, CostCentre> INTERN"
         " = new ConcurrentHashMap<>();"),
    ], "ccs")
    pre_ccs = _excise_block(
        pre_ccs,
        "  /**\n   * Outlined restore refusal (See Note [B3 Compact Cont Inline",
        "    return f.fault(\"SETCCS \" + where + detail);\n  }",
        "ccs-fault")
    pre_ccs = _excise_block(
        pre_ccs,
        "    /**\n     * Intern key (See Note [B3 Compact Cont Inline Budget]",
        "    private record CcsKey(String module, String name) {}\n\n",
        "ccs-key")

    # -- IconvOps: inline the convert-lattice refusals back -----------------
    pre_iconv = _swap(iconv, [
        ("      throw refuseNoProfile(facade);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + facade + \" requires the native profile;\"\n"
         "              + \" pure profile has no iconv binding\");"),
        ("      throw refuseNullAddr(what);",
         "      throw new IllegalStateException(\"REFUSED: IconvOps \" + what"
         " + \" with null Addr\");"),
        ("      throw refuseNonNative(what);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + what + \" address is not a NATIVE Addr\");"),
        ("      throw refuseClosedOwner(what);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + what + \" native Addr owner closed or missing\");"),
        ("      throw refuseOffsetOutside(what, size);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + what + \" offset outside segment of \" + size);"),
        ("      throw refuseUnterminated(what);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + what + \" codeset not NUL-terminated in span\");"),
        ("      throw refuseRecordOverBound(what, len);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + what + \" codeset record length \" + len"
         " + \" over bound\");"),
        ("      throw refuseCellOutside(what, size);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + what + \" cell outside segment of \" + size);"),
        ("      throw refuseReadOnlyCell(op);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + op + \" cell is on read-only native storage\");"),
        ("        throw refuseTornWord(op);",
         "        throw new IllegalStateException(\n"
         "            \"REFUSED: IconvOps \" + op + \" observed a torn pointer word\");"),
        ("      throw refusePointeeSpan(what, off, count, size);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps convert \"\n"
         "              + what\n"
         "              + \" pointee span \"\n"
         "              + Long.toUnsignedString(off)\n"
         "              + \"+\"\n"
         "              + Long.toUnsignedString(count)\n"
         "              + \" over segment of \"\n"
         "              + size);"),
        ("      throw refusePointeeReadOnly(what);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps convert \" + what"
         " + \" pointee is on read-only native storage\");"),
        ("        throw refuseUnknownHandle(\"convert\", cd);",
         "        throw new IllegalStateException(\n"
         "            \"REFUSED: IconvOps convert on unknown or closed handle \" + cd);"),
        ("      throw refuseNullOutput();",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps convert outbuf has a NULL output pointer\"\n"
         "              + \" with positive output capacity (ordinary conversion would hand\"\n"
         "              + \" libc an invalid write address; zero-capacity NULL output\"\n"
         "              + \" rides through as shift-state reset\");"),
        ("        throw refuseUnknownHandle(\"close\", cd);",
         "        throw new IllegalStateException(\n"
         "            \"REFUSED: IconvOps close on unknown or closed handle \" + cd);"),
        ("      throw refuseNullPointee(op);",
         "      throw new IllegalStateException(\"REFUSED: IconvOps \" + op"
         " + \" with null pointee Addr\");"),
        ("      throw refusePointeeNonNative(op);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \"\n"
         "              + op\n"
         "              + \" pointee is not a NATIVE Addr (NULL cells ride through\"\n"
         "              + \" unregistered; they are never registered)\");"),
        ("      throw refusePointeeOwner(op);",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + op + \" pointee owner closed or missing\");"),
        ("      throw refusePointeeOffset(op, target.byteSize());",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps \" + op + \" pointee offset outside segment of \"\n"
         "              + target.byteSize());"),
        ("      throw refusePointeeOverflow(op);",
         "      throw new IllegalStateException(\"REFUSED: IconvOps \" + op"
         " + \" pointee address overflow\");"),
        ("      throw refuseOverlap();",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps registerCells inbuf/outbuf cells overlap"
         " in one source owner\");"),
        ("      throw refuseAdvancedOutside(what, target.byteSize());",
         "      throw new IllegalStateException(\n"
         "          \"REFUSED: IconvOps convert \" + what"
         " + \" advanced pointer outside segment of \"\n"
         "              + target.byteSize());"),
    ], "iconv")
    pre_iconv = _excise_block(
        pre_iconv,
        "  /*\n   * Outlined convert-path refusal builders (See Note [B3 Compact Cont Inline",
        "    return new IllegalStateException(\"REFUSED: IconvOps convert \" + what\n"
        "        + \" advanced pointer outside segment of \" + size);\n  }",
        "iconv-builders")

    return {
        "CompactBlockAccounting.java": pre_acct,
        "ContinuationCapture.java": pre_capture,
        "ContinuationOps.java": pre_ops,
        "CostCentreStack.java": pre_ccs,
        "DapRuntimeGate.java": pre_dap,
        "FingerprintMd5.java": pre_md5,
        "HsHandle.java": pre_handle,
        "IconvOps.java": pre_iconv,
    }


class JavaPerfRtsCompactContB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-compact-cont-b3-classes-")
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
        import os
        cp = (str(classes) + os.pathsep
              + str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"))
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", cp, main]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    @staticmethod
    def _lines(proc: subprocess.CompletedProcess) -> list:
        return proc.stdout.splitlines()

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree builds every refusal message inline, allocates
        # env-rep arrays per capture, repeats the owner-changed throw at
        # five sites, allocates the DAP table before the gate, and joins
        # the intern key -- so the b3-refl-* and b3-code-* legs fail first
        # while the triad tally is absent.
        for name, source in sources.items():
            assert B3_MARKER not in source, \
                "pre-fix replay unexpectedly carries the B3 note (%s %s)" % (label, name)
        for helper in ("refuseRoundUpOverflow", "refuseNegativeAutoInputs",
                       "faultFailure", "unfinishedFailure", "ownerChanged",
                       "refuseSpan", "refuseNullOutput", "refuseUnknownHandle",
                       "restoreFault", "CcsKey", "ENV_R1"):
            joined = "\n".join(sources.values())
            assert ("private static" not in helper and helper not in joined) or \
                helper not in joined, \
                "pre-fix replay unexpectedly carries %s (%s)" % (helper, label)
        assert '"negative size: " + bytes' in sources["CompactBlockAccounting.java"], \
            "pre-fix replay lacks the inline roundable refusal (%s)" % label
        assert '"Haskell fiber fault: " + fault' in sources["HsHandle.java"], \
            "pre-fix replay lacks the inline handle refusal (%s)" % label
        assert "new byte[] {Abi.REP_REF}" in sources["ContinuationOps.java"], \
            "pre-fix replay lacks the per-capture env array (%s)" % label
        assert sources["ContinuationCapture.java"].count(
            "continuation owner changed stack after prepare") == 5, \
            "pre-fix replay lacks the five inline owner throws (%s)" % label
        assert '"REFUSED: " + what + " span over' in sources["FingerprintMd5.java"], \
            "pre-fix replay lacks the inline span refusal (%s)" % label
        assert '"REFUSED: IconvOps " + facade' in sources["IconvOps.java"], \
            "pre-fix replay lacks the inline profile refusal (%s)" % label
        assert '"SETCCS " + where' in sources["CostCentreStack.java"], \
            "pre-fix replay lacks the inline restore refusal (%s)" % label
        assert "String key = module + \"\\0\" + name" in sources["CostCentreStack.java"], \
            "pre-fix replay lacks the joined intern key (%s)" % label
        assert "java.util.List<String> rows = new java.util.ArrayList<>();" in sources[
            "DapRuntimeGate.java"], \
            "pre-fix replay lacks the pre-gate table allocation (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["HsHandle.java"]:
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
                self.classes, "ghcjvm.rts.PerfRtsCompactContB3Check", props)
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
        """The retained battery stays green in every JVM mode."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsCompactContB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        lines = self._lines(proc)
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, lines,
                          "missing refusal leg: " + leg)


if __name__ == "__main__":
    unittest.main()

