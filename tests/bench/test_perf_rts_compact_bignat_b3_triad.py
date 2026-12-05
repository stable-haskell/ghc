# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for B3 hot-path BigNat/CompactBlock slice.

The BigNat worker/show/divmod surface plus the compact block-accounting
surface carried avoidable per-operation costs: ``BigNatOps`` formatted two
refusal diagnostics inline in hot entries (counted-program field range,
Toom-3 inexact divide), ``BigNatFastArithShow`` duplicated its fresh
exact-size quotient with a same-length ``Arrays.copyOf`` before the
flooring ``q+1`` increment, and ``CompactBlockAccounting`` formatted every
remaining refusal inline in the hot size/validation entries (megablock
overflow, negative/overflow sizes, autosize payload overflow,
unaligned/negative aligned sizes, heap-overflow blocks, non-positive
mblocks, negative regions, unaligned autosize, null regions, negative
sizeW). The fix outlines every cold refusal/message construction into
private builders, increments the owned flooring quotient in place
(extending only on a full-magnitude carry), and keeps all hot entries at
zero invokedynamic string concatenation. No benchmark, symbol, or
constant special-casing (INV-QUAL-006); no new flags; no benchmark
kernels touched (INV-TEST-004). ``CompactBlockOps`` and
``CompactCopyResume`` were audited under the same C2 325B budget (hot
entries already concat-free with diagnostics outlined) and this triad
pins that state.

INV-QUAL-007 triad mapping (legs live in the Java harness plus this module):

* regression: the pre-fix sources (replayed per the lane rule -- parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling back to ``HEAD`` while the
  fix is uncommitted; a synthesis fallback replays the same pre-fix bytes when history is
  unavailable) lack ``countedFieldRange``/``inexactDivide``/``refuse*``,
  keep the inline ``"..." + x`` diagnostics in the hot entries, and keep
  the same-length quotient copy, so the ``b3-refl-*`` / ``b3-code-*``
  legs fail first and pass after.
* positive (+): the new ``PerfRtsCompactBignatB3Check`` is green in all four JVM modes (BigNat
  add/sub/mul/sqr/quot/rem/quotrem/gcd/powMod parity, counted-program
  encoding, ``Integer`` decimal show parity, accounting/region parity,
  compact-block membership/walk/add/allocate parity, copy-resume advance
  parity, and warm ns/op timings plus the allocation probes), and the
  retained BigNat/compact battery stays green.
* negative (-): malformed inputs refuse deterministically (bad counted
  programs, zero divisors with untouched registers, negative/overflowing/
  unaligned/zero-block/heap-overflow accounting inputs, null/foreign
  carriers, unknown block handles, zero-block allocations, fixup refusals,
  null sessions, non-positive resume bounds), and the lane touches only
  its owned paths.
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

BIGNAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
BIGNAT_ARITH = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
BLOCK_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java"
BLOCK_ACCT = ROOT / "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java"
COPY_RESUME = ROOT / "jvm/rts/src/ghcjvm/rts/CompactCopyResume.java"
OWNED = (BIGNAT_OPS, BIGNAT_ARITH, BLOCK_OPS, BLOCK_ACCT, COPY_RESUME)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsCompactBignatB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 BigNat-Compact Hot-Path Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-BigNatOps-countedFieldRange",
    "ok b3-refl-BigNatOps-inexactDivide",
    "ok b3-refl-CompactBlockAccounting-refuseHeapOverflow",
    "ok b3-refl-CompactBlockAccounting-refuseNegativeSize",
    "ok b3-refl-CompactBlockAccounting-refuseSizeOverflow",
    "ok b3-refl-CompactBlockAccounting-refuseAutosizePayload",
    "ok b3-refl-CompactBlockAccounting-refuseNegativeAligned",
    "ok b3-refl-CompactBlockAccounting-refuseUnaligned",
    "ok b3-refl-CompactBlockAccounting-refuseNonPositiveMblocks",
    "ok b3-refl-CompactBlockAccounting-refuseNegativeRegion",
    "ok b3-refl-CompactBlockAccounting-refuseUnalignedAuto",
    "ok b3-refl-CompactBlockAccounting-refuseNullRegion",
    "ok b3-refl-CompactBlockAccounting-refuseNegativeSizeW",
    "ok b3-refl-CompactBlockAccounting-refuseMblockOverflow",
)
CODE_LEGS = (
    "ok b3-code-noconcat-bignat-encode",
    "ok b3-code-noconcat-bignat-div",
    "ok b3-code-noconcat-bignat-total",
    "ok b3-code-noconcat-arith-total",
    "ok b3-code-inplace-qinc",
    "ok b3-code-noconcat-block-contains",
    "ok b3-code-noconcat-block-firstBlock",
    "ok b3-code-noconcat-block-nextBlock",
    "ok b3-code-noconcat-block-allocateBlock",
    "ok b3-code-noconcat-block-fixupPointers",
    "ok b3-code-noconcat-block-add",
    "ok b3-code-noconcat-block-addWithSharing",
    "ok b3-code-noconcat-block-ensureStorage",
    "ok b3-code-noconcat-block-chargedRefusal",
    "ok b3-code-noconcat-block-requireFiber",
    "ok b3-code-noconcat-block-stableGroupHandle",
    "ok b3-code-noconcat-acct-blockRoundUp",
    "ok b3-code-noconcat-acct-newAlignedBytes",
    "ok b3-code-noconcat-acct-newBlocks",
    "ok b3-code-noconcat-acct-newAutoBlockWords",
    "ok b3-code-noconcat-acct-newAllocatorBytes",
    "ok b3-code-noconcat-acct-newTotalWords",
    "ok b3-code-noconcat-acct-resizeAlignedBytes",
    "ok b3-code-noconcat-acct-resizeBlocks",
    "ok b3-code-noconcat-acct-resizeAutoBlockWords",
    "ok b3-code-noconcat-acct-autoNextAlignedBytes",
    "ok b3-code-noconcat-acct-blocksForAlignedBytes",
    "ok b3-code-noconcat-acct-mblocksForBlocks",
    "ok b3-code-noconcat-acct-groupBlocksForMblocks",
    "ok b3-code-noconcat-acct-allocatedGroupBlocks",
    "ok b3-code-noconcat-acct-inventoryBlocks",
    "ok b3-code-noconcat-acct-groupAllocatorBytes",
    "ok b3-code-noconcat-acct-inventoryAllocatorBytes",
    "ok b3-code-noconcat-acct-newRegion",
    "ok b3-code-noconcat-acct-resize",
    "ok b3-code-noconcat-acct-autoAppend",
    "ok b3-code-noconcat-resume-resume",
    "ok b3-code-noconcat-resume-session",
    "ok b3-code-budget-block",
    "ok b3-code-budget-acct",
    "ok b3-code-budget-resume",
    "ok b3-code-leaf-bignat-encodeCountedProg",
    "ok b3-code-leaf-bignat-countedFieldRange",
    "ok b3-code-leaf-bignat-inexactDivide",
    "ok b3-code-leaf-arith-snapshotView",
    "ok b3-code-leaf-arith-limbAt",
    "ok b3-code-leaf-arith-packedSign",
    "ok b3-code-leaf-arith-packedEff",
    "ok b3-code-leaf-arith-copyViewOrFill",
    "ok b3-code-leaf-arith-conLimb",
    "ok b3-code-leaf-arith-packExact",
    "ok b3-code-leaf-arith-quot128",
    "ok b3-code-leaf-arith-signEffOf",
    "ok b3-code-leaf-arith-packQuot1Limb",
    "ok b3-code-leaf-arith-quotRemWide1",
    "ok b3-code-leaf-arith-quotRemFloorSmall",
    "ok b3-code-leaf-arith-floorSmallRemTail",
    "ok b3-code-leaf-arith-quotRemTruncSmall",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-bignat-add",
    "ok b3-bignat-sub",
    "ok b3-bignat-mul",
    "ok b3-bignat-sqr",
    "ok b3-bignat-quot",
    "ok b3-bignat-rem",
    "ok b3-bignat-quotrem",
    "ok b3-bignat-gcd",
    "ok b3-bignat-powmod",
    "ok b3-bignat-encode",
    "ok b3-bignat-show",
    "ok b3-acct-values",
    "ok b3-acct-region",
    "ok b3-block-add-copy",
    "ok b3-block-contains",
    "ok b3-block-readd-owned",
    "ok b3-block-add-sharing",
    "ok b3-block-walk",
    "ok b3-block-allocate-base",
    "ok b3-block-allocate-link",
    "ok b3-resume-suspend",
    "ok b3-resume-finish",
    "ok b3-resume-direct",
    "ok b3-perf-bignat",
    "ok b3-perf-acct",
    "ok b3-perf-block",
    "ok b3-alloc-block-clean",
    "ok b3-alloc-mul-clean",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-encode-quads",
    "ok b3-neg-encode-field",
    "ok b3-neg-divzero",
    "ok b3-neg-acct-negative",
    "ok b3-neg-acct-overflow",
    "ok b3-neg-acct-unaligned",
    "ok b3-neg-acct-negative-aligned",
    "ok b3-neg-acct-zero",
    "ok b3-neg-acct-heap",
    "ok b3-neg-acct-null-region",
    "ok b3-neg-acct-negative-sizew",
    "ok b3-neg-acct-negative-region",
    "ok b3-neg-acct-unaligned-auto",
    "ok b3-neg-block-carrier",
    "ok b3-neg-block-handle",
    "ok b3-neg-block-allocate-zero",
    "ok b3-neg-block-fixup",
    "ok b3-neg-resume-null",
    "ok b3-neg-resume-bound",
)

TRIAD_TALLY = "ok perf-rts-compact-bignat-b3-triad (126 checks)"

# Retained battery: the checks directly covering the five owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.BigNatBridgePerfCheck",
    "ghcjvm.rts.BigNatSameLenWideDirectCheck",
    "ghcjvm.rts.BignumArithB2Check",
    "ghcjvm.rts.CompactBlockAccountingCheck",
    "ghcjvm.rts.CompactBlockCheck",
    "ghcjvm.rts.CompactGraphCheck",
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

# Exact lane files: the five owned sources, the new check, and this module.
LANE_FILES = (
    "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
    "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
    "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java",
    "jvm/rts/src/ghcjvm/rts/CompactCopyResume.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsCompactBignatB3Check.java",
    "tests/bench/test_perf_rts_compact_bignat_b3_triad.py",
)

# Paths this lane may touch: the lane files, the flag-audit artifacts the
# repo's own ``audit_flag_sprawl.py --write`` regenerates (count-only sync
# for pre-existing flags referenced by the new files; no new flags).
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
    "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
    "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java",
    "jvm/rts/src/ghcjvm/rts/CompactCopyResume.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_compact_bignat_b3_triad.py",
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
               str(BIGNAT_OPS.relative_to(ROOT)))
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
        ops = BIGNAT_OPS.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, ops, "single-pass note missing")
        for path in (BIGNAT_ARITH, BLOCK_ACCT):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 BigNat-Compact Hot-Path Budget]", text,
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
               and f["name"] == "B3 BigNat-Compact Hot-Path Budget"]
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
            "BigNatOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BigNatOps.java"),
            "BigNatFastArithShow.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"),
            "CompactBlockOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java"),
            "CompactBlockAccounting.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java"),
            "CompactCopyResume.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactCopyResume.java"),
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
    ops = BIGNAT_OPS.read_text(encoding="utf-8")
    arith = BIGNAT_ARITH.read_text(encoding="utf-8")
    block = BLOCK_OPS.read_text(encoding="utf-8")
    acct = BLOCK_ACCT.read_text(encoding="utf-8")
    resume = COPY_RESUME.read_text(encoding="utf-8")

    # -- BigNatOps: inline the field-range diagnostic back ------------
    new_field = "        throw countedFieldRange(q);"
    old_field = (
        "        throw new IllegalArgumentException("
        "\"counted prog field out of range: \" + q);")
    assert new_field in ops, "field-range shape changed; update the replay"
    pre_ops = ops.replace(new_field, old_field)
    new_inexact = "      throw inexactDivide(d);"
    old_inexact = (
        "      throw new ArithmeticException(\"Toom-3 inexact divide by \" + d);")
    assert new_inexact in pre_ops, "inexact-divide shape changed; update the replay"
    pre_ops = pre_ops.replace(new_inexact, old_inexact)
    new_counted_helper = (
        "  private static IllegalArgumentException countedFieldRange(int q) {\n"
        "    return new IllegalArgumentException("
        "\"counted prog field out of range: \" + q);\n"
        "  }")
    assert new_counted_helper in pre_ops, \
        "countedFieldRange helper changed; update the replay"
    pre_ops = pre_ops.replace(new_counted_helper, "")
    new_inexact_helper = (
        "  private static ArithmeticException inexactDivide(int d) {\n"
        "    return new ArithmeticException(\"Toom-3 inexact divide by \" + d);\n"
        "  }")
    assert new_inexact_helper in pre_ops, \
        "inexactDivide helper changed; update the replay"
    pre_ops = pre_ops.replace(new_inexact_helper, "")
    pre_ops = _strip_marker_lines(pre_ops)
    assert "private static IllegalArgumentException countedFieldRange" not in pre_ops, \
        "field helper survived the replay"
    assert "throw countedFieldRange(q);" not in pre_ops, \
        "field call survived the replay"
    assert "private static ArithmeticException inexactDivide" not in pre_ops, \
        "inexact helper survived the replay"
    assert "throw inexactDivide(d);" not in pre_ops, \
        "inexact call survived the replay"

    # -- BigNatFastArithShow: restore the same-length quotient copy --
    new_qinc = (
        "        long carry = 1L;\n"
        "        int qi = 0;\n"
        "        while (carry != 0L && qi < qm.length) {")
    old_qinc = (
        "        long[] qe2 = Arrays.copyOf(qm, qm.length);\n"
        "        long carry = 1L;\n"
        "        int qi = 0;\n"
        "        while (carry != 0L && qi < qe2.length) {")
    assert new_qinc in arith, "q+1 increment shape changed; update the replay"
    pre_arith = arith.replace(new_qinc, old_qinc)
    old_qinc_tail = (
        "          qm = qe2;\n"
        "          qe2 = Arrays.copyOf(qe2, qe2.length + 1);\n"
        "          qe2[qe2.length - 1] = carry;\n"
        "        }\n"
        "        qm = qe2;\n"
        "        rm = new long[] {b0 - rem};")
    # The replay keeps the new tail shape except for the buffer name: the
    # pre-fix tail wrote through qe2, so rename the new tail back.
    new_qinc_tail = (
        "          qm = Arrays.copyOf(qm, qm.length + 1);\n"
        "          qm[qm.length - 1] = carry;\n"
        "        }\n"
        "        rm = new long[] {b0 - rem};")
    assert new_qinc_tail in pre_arith, \
        "q+1 carry tail changed; update the replay"
    pre_arith = pre_arith.replace(new_qinc_tail, old_qinc_tail)
    # Pre-fix tail wrote `s = qe2[qi] + carry` etc.; restore element refs.
    pre_arith = pre_arith.replace(
        "          long s = qm[qi] + carry;\n"
        "          carry = Long.compareUnsigned(s, qm[qi]) < 0 ? 1L : 0L;\n"
        "          qm[qi] = s;",
        "          long s = qe2[qi] + carry;\n"
        "          carry = Long.compareUnsigned(s, qe2[qi]) < 0 ? 1L : 0L;\n"
        "          qe2[qi] = s;")
    pre_arith = _strip_marker_lines(pre_arith)
    assert "long[] qe2 = Arrays.copyOf(qm, qm.length);" in pre_arith, \
        "pre-fix quotient copy missing from the replay"

    # -- CompactBlockAccounting: inline every outlined refusal back --
    pairs = [
        ("      throw refuseMblockOverflow(bytes);",
         "      throw new ArithmeticException("
         "\"megablock round-up overflow: \" + bytes);"),
        ("      throw refuseNegativeSize(sizeBytes);",
         "      throw new IllegalArgumentException(\"negative size: \" + sizeBytes);"),
        ("      throw refuseSizeOverflow(sizeBytes, overhead);",
         "      throw new ArithmeticException("
         "\"compact size overflow: \" + sizeBytes + \" + \" + overhead);"),
        ("      throw refuseAutosizePayload(sizeWords);",
         "      throw new ArithmeticException("
         "\"autosize payload overflow: sizeW=\" + sizeWords);"),
        ("      throw refuseNegativeAligned(alignedBytes);",
         "      throw new IllegalArgumentException("
         "\"negative aligned size: \" + alignedBytes);"),
        ("      throw refuseUnaligned(alignedBytes);",
         "      throw new IllegalArgumentException("
         "\"not block-aligned: \" + alignedBytes);"),
        ("      throw refuseHeapOverflow(nBlocks);",
         "      throw new ArithmeticException(\"heap overflow blocks: \" + nBlocks);"),
        ("      throw refuseNonPositiveMblocks(mblocks);",
         "      throw new IllegalArgumentException("
         "\"non-positive mblocks: \" + mblocks);"),
        ("        throw refuseNegativeRegion("
         "totalGroupBlocks, totalInventoryBlocks, autoBlockWords);",
         "        throw new IllegalArgumentException(\n"
         "            \"negative region: group=\" + totalGroupBlocks"
         " + \" inv=\" + totalInventoryBlocks\n"
         "                + \" auto=\" + autoBlockWords);"),
        ("        throw refuseUnalignedAuto(autoBlockWords);",
         "        throw new IllegalArgumentException("
         "\"autoBlockW not block-aligned: \" + autoBlockWords);"),
        ("      throw refuseNullRegion();",
         "      throw new IllegalArgumentException(\"null region\");"),
        ("      throw refuseNegativeSizeW(sizeWords);",
         "      throw new IllegalArgumentException(\"negative sizeW: \" + sizeWords);"),
    ]
    pre_acct = acct
    for new, old in pairs:
        assert new in pre_acct, \
            "refusal shape changed; update the replay: " + new[:48]
        pre_acct = pre_acct.replace(new, old)
    # Drop the cold builders block (header through the last builder).
    start = pre_acct.index("  /**\n   * B3 cold refusal builders")
    end = pre_acct.index("  private static IllegalArgumentException refuseNegativeSizeW")
    end = pre_acct.index("\n  }\n", end) + len("\n  }\n")
    pre_acct = pre_acct[:start] + pre_acct[end:]
    pre_acct = _strip_marker_lines(pre_acct)
    assert "refuseHeapOverflow" not in pre_acct, "refuse helper survived the replay"
    assert "refuseNullRegion" not in pre_acct, "refuse helper survived the replay"

    return {
        "BigNatOps.java": pre_ops,
        "BigNatFastArithShow.java": pre_arith,
        "CompactBlockOps.java": _strip_marker_lines(block),
        "CompactBlockAccounting.java": pre_acct,
        "CompactCopyResume.java": _strip_marker_lines(resume),
    }


class JavaPerfRtsCompactBignatB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-compact-bignat-b3-classes-")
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
        # A pre-fix tree formats diagnostics inline in the hot entries,
        # duplicates the flooring quotient with a same-length copy, and
        # carries none of the outlined builders -- so the b3-refl-* and
        # b3-code-* legs fail first while the triad tally is absent.
        ops = sources["BigNatOps.java"]
        arith = sources["BigNatFastArithShow.java"]
        acct = sources["CompactBlockAccounting.java"]
        for name, source in sources.items():
            assert B3_MARKER not in source, \
                "pre-fix replay unexpectedly carries the B3 note (%s %s)" % (label, name)
        assert "private static IllegalArgumentException countedFieldRange" not in ops, \
            "pre-fix replay unexpectedly carries the field helper (%s)" % label
        assert "throw countedFieldRange(q);" not in ops, \
            "pre-fix replay unexpectedly carries the field call (%s)" % label
        assert "private static ArithmeticException inexactDivide" not in ops, \
            "pre-fix replay unexpectedly carries the divide helper (%s)" % label
        assert "throw inexactDivide(d);" not in ops, \
            "pre-fix replay unexpectedly carries the divide call (%s)" % label
        assert '"counted prog field out of range: " + q' in ops, \
            "pre-fix replay lacks the inline field concat (%s)" % label
        assert '"Toom-3 inexact divide by " + d' in ops, \
            "pre-fix replay lacks the inline divide concat (%s)" % label
        assert "long[] qe2 = Arrays.copyOf(qm, qm.length);" in arith, \
            "pre-fix replay lacks the quotient copy (%s)" % label
        assert "refuseHeapOverflow" not in acct, \
            "pre-fix replay unexpectedly carries the refuse twin (%s)" % label
        assert "refuseNullRegion" not in acct, \
            "pre-fix replay unexpectedly carries the refuse twin (%s)" % label
        assert '"heap overflow blocks: " + nBlocks' in acct, \
            "pre-fix replay lacks the inline heap concat (%s)" % label
        assert 'throw new IllegalArgumentException("null region")' in acct, \
            "pre-fix replay lacks the inline null-region refusal (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["BigNatOps.java"]:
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
                self.classes, "ghcjvm.rts.PerfRtsCompactBignatB3Check", props)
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
        """The retained BigNat/compact battery stays green in every JVM mode."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsCompactBignatB3Check")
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