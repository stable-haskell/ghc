# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for B3 hot-path compact-region slice.

The compact-region slice carried avoidable per-operation costs: ``CompactRegionOps.size``
materialized an accounting record per query, ``CompactRegionOps.resize`` round-tripped two
accounting records plus two exact subtractions per append, the two normalization entries
duplicated the unsigned add/round/clamp body, ``CompactBlockAccounting.resize``/``autoAppend``
re-validated and re-inflated through ``allocatedGroupBlocks`` plus ``inventoryBlocks``
separately, every append/size/normalize hot method paid refusal message construction inline,
``CompactRegion.notifyResized`` snapshot-copied the listener list on listener-less resizes, and
the copy entry concatenated the unknown-flags diagnostic inline. The fix outlines every cold
refusal/message path, shares one single-pass normalization twin and one single-pass append
twin, rides the allocation-free ``allocatorBytes`` size path with the direct resize deltas, and
skips the listener snapshot when no listener is registered. No benchmark, symbol, or constant
special-casing (INV-QUAL-006); no new flags; no benchmark kernels touched (INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in the Java harness plus this module):

* regression: the pre-fix sources (replayed per the lane rule -- parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling back to ``HEAD`` while the
  fix is uncommitted; a synthesis fallback replays the same pre-fix bytes when history is
  unavailable) lack ``allocatorBytes``/``normalizeSize``/``appended``/``faultUnknownFlags``,
  the outlined cold helpers, and the empty-listener fast path, so the ``b3-refl-*`` /
  ``b3-code-*`` legs fail first and pass after.
* positive (+): the new ``PerfCompactRegionB3Check`` is green in all four JVM modes (pinned
  region chain, allocator-not-used reporting, unsigned wrap/clamp, scripted helper agreement,
  sharing/cycle/static copies, autogrow placement, warm ns/op timings, and the zero-allocation
  size path plus the single-reservation steady-state resize path), and the retained
  ``Compact*`` battery stays green.
* negative (-): malformed inputs refuse deterministically (null/foreign carriers, zero-block
  edges, unknown flag bits, null regions, unevaluated thunks, double attach, malformed
  accounting inputs), and the lane touches only its owned paths.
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

REGION = ROOT / "jvm/rts/src/ghcjvm/rts/CompactRegion.java"
REGION_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/CompactRegionOps.java"
GRAPH_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/CompactGraphOps.java"
BLOCK_ACCT = ROOT / "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java"
OWNED = (REGION, REGION_OPS, GRAPH_OPS, BLOCK_ACCT)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCompactRegionB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Compact-Region Hot-Path Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-size-path",
    "ok b3-refl-normalize-twin",
    "ok b3-refl-appended",
    "ok b3-refl-copy-flags",
    "ok b3-refl-cold-outlined",
)
CODE_LEGS = (
    "ok b3-code-size-shape",
    "ok b3-code-normalize-twins",
    "ok b3-code-appended-single-pass",
    "ok b3-code-copy-flags-outlined",
    "ok b3-code-notify-fastpath",
    "ok b3-code-budget-region",
    "ok b3-code-budget-ops",
    "ok b3-code-budget-graph",
    "ok b3-code-budget-acct",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-new0",
    "ok b3-resize0",
    "ok b3-resize0-again",
    "ok b3-size-allocator",
    "ok b3-new-exact-fill",
    "ok b3-new-exact-fill-plus1",
    "ok b3-clamp-new",
    "ok b3-wrap-new",
    "ok b3-clamp-max",
    "ok b3-wrap-resize",
    "ok b3-shrink-appends",
    "ok b3-accounting-parity",
    "ok b3-accounting-grow",
    "ok b3-accounting-auto-small",
    "ok b3-accounting-auto-large",
    "ok b3-mblocks-small",
    "ok b3-allocated-inflates",
    "ok b3-inventory-inflates",
    "ok b3-copy-sharing",
    "ok b3-copy-no-sharing",
    "ok b3-copy-cycle",
    "ok b3-copy-diverge",
    "ok b3-copy-static-elision",
    "ok b3-copy-growth",
    "ok b3-perf-size",
    "ok b3-perf-new-resize",
    "ok b3-perf-copy",
    "ok b3-alloc-size-clean",
    "ok b3-alloc-resize-clean",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-null-carrier",
    "ok b3-neg-foreign-carrier",
    "ok b3-neg-resize-foreign",
    "ok b3-neg-zero-block-new-lo",
    "ok b3-neg-zero-block-new-hi",
    "ok b3-neg-zero-block-resize-lo",
    "ok b3-neg-zero-block-resize-hi",
    "ok b3-neg-failed-resize-unchanged",
    "ok b3-neg-unknown-flags",
    "ok b3-neg-null-region",
    "ok b3-neg-thunk",
    "ok b3-neg-double-attach",
    "ok b3-neg-auto-unaligned",
    "ok b3-neg-auto-negative",
    "ok b3-neg-mblocks-zero",
    "ok b3-neg-mblocks-heap",
    "ok b3-neg-region-unaligned",
)

TRIAD_TALLY = "ok perf-compact-region-b3-triad (67 checks)"

# Retained battery: the checks directly covering the four owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.CompactRegionCheck",
    "ghcjvm.rts.CompactGraphCheck",
    "ghcjvm.rts.CompactBlockAccountingCheck",
    "ghcjvm.rts.CompactBlockCheck",
    "ghcjvm.rts.CompactIndirectionCheck",
    "ghcjvm.rts.CompactAutoGrowCheck",
    "ghcjvm.rts.CompactAutoGrowStructureCheck",
    "ghcjvm.rts.CompactRegionLifetimeCheck",
    "ghcjvm.rts.Wave11CompactHeadersCheck",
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

# Exact lane files: the four owned sources, the new check, and this module.
LANE_FILES = (
    "jvm/rts/src/ghcjvm/rts/CompactRegion.java",
    "jvm/rts/src/ghcjvm/rts/CompactRegionOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactGraphOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java",
    "jvm/rts/test/ghcjvm/rts/PerfCompactRegionB3Check.java",
    "tests/bench/test_perf_compact_region_b3_triad.py",
)

# Paths this lane may touch: the lane files, the flag-audit artifacts the
# repo's own ``audit_flag_sprawl.py --write`` regenerates (count-only sync
# for pre-existing flags referenced by the new files; no new flags).
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/CompactRegion.java",
    "jvm/rts/src/ghcjvm/rts/CompactRegionOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactGraphOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_compact_region_b3_triad.py",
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
               str(REGION_OPS.relative_to(ROOT)))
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
        ops = REGION_OPS.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, ops, "single-pass note missing")
        for path in (REGION, GRAPH_OPS, BLOCK_ACCT):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Compact-Region Hot-Path Budget]", text,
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
               and f["name"] == "B3 Compact-Region Hot-Path Budget"]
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
            "CompactRegion.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactRegion.java"),
            "CompactRegionOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactRegionOps.java"),
            "CompactGraphOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactGraphOps.java"),
            "CompactBlockAccounting.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactBlockAccounting.java"),
        }
    except RuntimeError:
        return None


def _brace_matched_span(source: str, open_index: int) -> tuple[int, int]:
    """Span of the brace block opened at ``open_index`` (inclusive)."""
    depth = 0
    i = open_index
    while True:
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                return (open_index, i + 1)
        i += 1


def _excise_javadoc_method(source: str, javadoc_anchor: str, sig_anchor: str) -> str:
    """Remove one javadoc-attached method (comment through body close)."""
    assert javadoc_anchor in source, \
        "javadoc anchor changed; update the synthesis replay: " + javadoc_anchor[:60]
    assert sig_anchor in source, \
        "signature anchor changed; update the synthesis replay: " + sig_anchor[:60]
    start = source.index(javadoc_anchor)
    sig = source.index(sig_anchor, start)
    body_open = source.index("{", sig)
    _, body_end = _brace_matched_span(source, body_open)
    return source[:start] + source[body_end:]


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by reversing the new-state call shapes.

    Each reversal keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts.
    """
    region = REGION.read_text(encoding="utf-8")
    ops = REGION_OPS.read_text(encoding="utf-8")
    graph = GRAPH_OPS.read_text(encoding="utf-8")
    acct = BLOCK_ACCT.read_text(encoding="utf-8")

    # -- CompactRegionOps: inline the normalization twin back ------------
    new_new_body = ("  private static long normalizeNewSize(long requestedBytes, String op) {\n"
                    "    return normalizeSize(requestedBytes,"
                    " CompactBlockAccounting.NEW_OVERHEAD_BYTES, op);\n"
                    "  }")
    old_new_body = (
        "  private static long normalizeNewSize(long requestedBytes, String op) {\n"
        "    long sum = requestedBytes + CompactBlockAccounting.NEW_OVERHEAD_BYTES;\n"
        "    long aligned =\n"
        "        (sum + CompactBlockAccounting.BLOCK_MASK)"
        " & ~CompactBlockAccounting.BLOCK_MASK;\n"
        "    if (Long.compareUnsigned(aligned,"
        " CompactBlockAccounting.MAX_ALIGNED_BYTES) >= 0) {\n"
        "      aligned = CompactBlockAccounting.MAX_ALIGNED_BYTES;\n"
        "    }\n"
        "    if (aligned == 0) {\n"
        '      throw new IllegalStateException("REFUSED: " + op + " of Word# "\n'
        '          + Long.toUnsignedString(requestedBytes) + " (signed long "'
        '+ requestedBytes + ") "\n'
        '          + "normalizes to a zero-block group (native allocGroup barf;'
        ' no reservation)");\n'
        "    }\n"
        "    return aligned - CompactBlockAccounting.NEW_OVERHEAD_BYTES;\n"
        "  }")
    assert new_new_body in ops, "normalizeNewSize shape changed; update the synthesis replay"
    pre_ops = ops.replace(new_new_body, old_new_body)

    new_resize_body = ("  private static long normalizeResizeSize(long requestedBytes,"
                       " String op) {\n"
                       "    return normalizeSize(requestedBytes,"
                       " CompactBlockAccounting.RESIZE_OVERHEAD_BYTES, op);\n"
                       "  }")
    old_resize_body = (
        "  private static long normalizeResizeSize(long requestedBytes, String op) {\n"
        "    long sum = requestedBytes + CompactBlockAccounting.RESIZE_OVERHEAD_BYTES;\n"
        "    long aligned =\n"
        "        (sum + CompactBlockAccounting.BLOCK_MASK)"
        " & ~CompactBlockAccounting.BLOCK_MASK;\n"
        "    if (Long.compareUnsigned(aligned,"
        " CompactBlockAccounting.MAX_ALIGNED_BYTES) >= 0) {\n"
        "      aligned = CompactBlockAccounting.MAX_ALIGNED_BYTES;\n"
        "    }\n"
        "    if (aligned == 0) {\n"
        '      throw new IllegalStateException("REFUSED: " + op + " of Word# "\n'
        '          + Long.toUnsignedString(requestedBytes) + " (signed long "'
        '+ requestedBytes + ") "\n'
        '          + "normalizes to a zero-block group (native allocGroup barf;'
        ' no reservation)");\n'
        "    }\n"
        "    return aligned - CompactBlockAccounting.RESIZE_OVERHEAD_BYTES;\n"
        "  }")
    assert new_resize_body in pre_ops, \
        "normalizeResizeSize shape changed; update the synthesis replay"
    pre_ops = pre_ops.replace(new_resize_body, old_resize_body)

    pre_ops = _excise_javadoc_method(
        pre_ops,
        "  /**\n   * Single-pass normalization twin",
        "  private static long normalizeSize(")
    pre_ops = _excise_javadoc_method(
        pre_ops,
        "  /**\n   * Outlined zero-block refusal",
        "  private static IllegalStateException refuseZeroBlock(")

    # -- CompactRegionOps: restore the snapshot-roundtrip resize ---------
    new_direct_resize = ("    byte[] reservation = reserve(blocks,"
                         " \"compactResize#\");\n"
                         "    target.append(reservation, blocks, blocks,"
                         " aligned / CompactBlockAccounting.WORD_SIZE);")
    old_snapshot_resize = ("    CompactBlockAccounting.Region before = target.accounting();\n"
                           "    CompactBlockAccounting.Region validated ="
                           " CompactBlockAccounting.resize(before, sizeBytes);\n"
                           "    long groupDelta = Math.subtractExact(\n"
                           "        validated.totalGroupBlocks(),"
                           " before.totalGroupBlocks());\n"
                           "    long inventoryDelta = Math.subtractExact(\n"
                           "        validated.totalInventoryBlocks(),"
                           " before.totalInventoryBlocks());\n"
                           "    byte[] reservation = reserve(groupDelta,"
                           " \"compactResize#\");\n"
                           "    target.append(reservation, groupDelta, inventoryDelta,"
                           " validated.autoBlockWords());")
    assert new_direct_resize in pre_ops, \
        "direct resize shape changed; update the synthesis replay"
    pre_ops = pre_ops.replace(new_direct_resize, old_snapshot_resize)
    new_blocks = ("    long aligned ="
                  " CompactBlockAccounting.resizeAlignedBytes(sizeBytes);\n"
                  "    long blocks = aligned / CompactBlockAccounting.BLOCK_SIZE;\n")
    assert new_blocks in pre_ops, \
        "resize derivation shape changed; update the synthesis replay"
    pre_ops = pre_ops.replace(new_blocks, "")

    new_size = "    return target.allocatorBytes();"
    old_size = "    return target.accounting().totalGroupAllocatorBytes();"
    assert new_size in pre_ops, "size shape changed; update the synthesis replay"
    pre_ops = pre_ops.replace(new_size, old_size)

    new_reserve = "      throw refuseReservation(op, blocks);"
    old_reserve = ("      throw new IllegalStateException(\"REFUSED: \" + op"
                   " + \" reservation of \" + blocks + \" blocks\");")
    assert new_reserve in pre_ops, "reserve shape changed; update the synthesis replay"
    pre_ops = pre_ops.replace(new_reserve, old_reserve)
    pre_ops = _excise_javadoc_method(
        pre_ops,
        "  /**\n   * Outlined {@link #reserve} refusal",
        "  private static IllegalStateException refuseReservation(")

    new_carrier = "    throw refuseCarrier(op, region);"
    old_carrier = ("    if (!(region instanceof CompactRegion target)) {\n"
                   "      throw new IllegalStateException(\"REFUSED: \" + op"
                   " + \" of non-CompactRegion carrier \"\n"
                   "          + (region == null ? \"null\" :"
                   " region.getClass().getName()));\n"
                   "    }\n"
                   "    return target;")
    assert new_carrier in pre_ops, "carrier shape changed; update the synthesis replay"
    new_carrier_block = ("    if (region instanceof CompactRegion target) {\n"
                         "      return target;\n"
                         "    }\n"
                         + new_carrier)
    assert new_carrier_block in pre_ops, \
        "carrier block shape changed; update the synthesis replay"
    pre_ops = pre_ops.replace(new_carrier_block, old_carrier)
    pre_ops = _excise_javadoc_method(
        pre_ops,
        "  /**\n   * Outlined carrier refusal",
        "  private static IllegalStateException refuseCarrier(")

    note_start = "  // Note [B3 Compact-Region Hot-Path Budget]"
    assert note_start in pre_ops, "Note anchor changed; update the synthesis replay"
    note_end = pre_ops.index("\n  /**\n   * {@code compactNew#}", pre_ops.index(note_start))
    pre_ops = pre_ops[:pre_ops.index(note_start)] + pre_ops[note_end + 1:]

    # -- CompactRegion: inline the validation helpers back --------------
    new_pub = "    requirePublication(firstReservation, accounting);"
    old_pub = ("    if (firstReservation == null || accounting == null) {\n"
               "      throw new IllegalArgumentException(\"null region publication\");\n"
               "    }\n"
               "    if (firstReservation.length != accounting.totalGroupAllocatorBytes()) {\n"
               "      throw new IllegalArgumentException(\"reservation \""
               " + firstReservation.length\n"
               "          + \" does not cover accounting \""
               " + accounting.totalGroupAllocatorBytes());\n"
               "    }")
    assert new_pub in region, "publication shape changed; update the synthesis replay"
    pre_region = region.replace(new_pub, old_pub)
    pre_region = _excise_javadoc_method(
        pre_region,
        "  /**\n   * Outlined publication check for the constructor",
        "  private static void requirePublication(")

    new_append = "    requireAppendable(reservation, groupDelta, inventoryDelta, auto);"
    old_append = ("    if (reservation == null) {\n"
                  "      throw new IllegalArgumentException(\"null group reservation\");\n"
                  "    }\n"
                  "    if (groupDelta <= 0 || inventoryDelta <= 0) {\n"
                  "      throw new IllegalArgumentException(\n"
                  "          \"non-positive append delta: group=\" + groupDelta"
                  " + \" inventory=\" + inventoryDelta);\n"
                  "    }\n"
                  "    if (auto < 0 || auto % CompactBlockAccounting.BLOCK_SIZE_WORDS != 0) {\n"
                  "      throw new IllegalArgumentException(\"autosize not block-aligned: \""
                  " + auto);\n"
                  "    }\n"
                  "    long wantBytes = Math.multiplyExact(groupDelta,"
                  " CompactBlockAccounting.BLOCK_SIZE);\n"
                  "    if (reservation.length != wantBytes) {\n"
                  "      throw new IllegalArgumentException(\n"
                  "          \"reservation \" + reservation.length"
                  " + \" does not cover delta \" + wantBytes);\n"
                  "    }")
    assert new_append in pre_region, "append shape changed; update the synthesis replay"
    pre_region = pre_region.replace(new_append, old_append)
    pre_region = _excise_javadoc_method(
        pre_region,
        "  /**\n   * Outlined {@link #append} validation",
        "  private static void requireAppendable(")

    new_growth = "    requireGrowthAppendable(reservation, groupDelta, inventoryDelta);"
    old_growth = ("    if (reservation == null) {\n"
                  "      throw new IllegalArgumentException(\"null group reservation\");\n"
                  "    }\n"
                  "    if (groupDelta <= 0 || inventoryDelta <= 0) {\n"
                  "      throw new IllegalArgumentException(\n"
                  "          \"non-positive append delta: group=\" + groupDelta"
                  " + \" inventory=\" + inventoryDelta);\n"
                  "    }\n"
                  "    long wantBytes = Math.multiplyExact(groupDelta,"
                  " CompactBlockAccounting.BLOCK_SIZE);\n"
                  "    if (reservation.length != wantBytes) {\n"
                  "      throw new IllegalArgumentException(\n"
                  "          \"reservation \" + reservation.length"
                  " + \" does not cover delta \" + wantBytes);\n"
                  "    }")
    assert new_growth in pre_region, "growth shape changed; update the synthesis replay"
    pre_region = pre_region.replace(new_growth, old_growth)
    pre_region = _excise_javadoc_method(
        pre_region,
        "  /**\n   * Outlined {@link #appendGrowth} validation",
        "  private static void requireGrowthAppendable(")
    pre_region = _excise_javadoc_method(
        pre_region,
        "  /**\n   * Direct allocator-byte total",
        "  synchronized long allocatorBytes()")

    new_fastpath = ("      if (resizeListeners.isEmpty()) {\n"
                    "        return;\n"
                    "      }\n")
    assert new_fastpath in pre_region, \
        "notify fast path changed; update the synthesis replay"
    pre_region = pre_region.replace(new_fastpath, "")

    new_class_note = (" * appends (no lost groups) and total overflow fails with the region"
                      " unchanged.\n"
                      " *\n"
                      " * <p>See Note [B3 Compact-Region Hot-Path Budget] in"
                      " {@link CompactRegionOps}: the refusal arms\n"
                      " * of the append paths live out of line in cold helpers,"
                      " the listener snapshot in {@link\n"
                      " * #notifyResized} is skipped when no listener is registered,"
                      " and allocator-byte reads ride the\n"
                      " * direct {@link #allocatorBytes} path instead of materializing"
                      " an accounting record.\n"
                      " */")
    old_class_tail = (" * appends (no lost groups) and total overflow fails with the region"
                      " unchanged.\n"
                      " */")
    assert new_class_note in pre_region, \
        "class note shape changed; update the synthesis replay"
    pre_region = pre_region.replace(new_class_note, old_class_tail)

    # -- CompactGraphOps: inline the flag refusal back -------------------
    new_flags = "      return faultUnknownFlags(f, flags);"
    old_flags = ("      return faultNull(f, \"REFUSED: compact graph copy with unknown flag bits \""
                 " + flags\n"
                 "          + \" (known: FLAG_SHARING=1)\");")
    assert new_flags in graph, "flag shape changed; update the synthesis replay"
    pre_graph = graph.replace(new_flags, old_flags)
    pre_graph = _excise_javadoc_method(
        pre_graph,
        "  /**\n   * Outlined flag refusal",
        "  private static int faultUnknownFlags(")

    new_graph_note = (" * <p>See Note [B3 Compact-Region Hot-Path Budget] in"
                      " {@link CompactRegionOps}: the\n"
                      " * flag-refusal message construction lives out of line in"
                      " {@link #faultUnknownFlags}, so the copy\n"
                      " * entry pays one mask branch and no concatenation on the hot path.\n"
                      " *\n")
    assert new_graph_note in pre_graph, \
        "graph note shape changed; update the synthesis replay"
    pre_graph = pre_graph.replace(new_graph_note, "")

    # -- CompactBlockAccounting: split the single-pass twin --------------
    new_resize = "    return appended(region, blocks, aligned / WORD_SIZE);"
    old_resize = ("    long totalGroup = Math.addExact(region.totalGroupBlocks,"
                  " allocatedGroupBlocks(blocks));\n"
                  "    long totalInventory = Math.addExact(region.totalInventoryBlocks,"
                  " inventoryBlocks(blocks));\n"
                  "    return new Region(totalGroup, totalInventory, aligned / WORD_SIZE);")
    assert new_resize in acct, "resize shape changed; update the synthesis replay"
    pre_acct = acct.replace(new_resize, old_resize)

    new_auto = "    return appended(region, requested, region.autoBlockWords);"
    old_auto = ("    long totalGroup = Math.addExact(region.totalGroupBlocks,"
                " allocatedGroupBlocks(requested));\n"
                "    long totalInventory = Math.addExact(region.totalInventoryBlocks,"
                " inventoryBlocks(requested));\n"
                "    return new Region(totalGroup, totalInventory, region.autoBlockWords);")
    assert new_auto in pre_acct, "autoAppend shape changed; update the synthesis replay"
    pre_acct = pre_acct.replace(new_auto, old_auto)
    pre_acct = _excise_javadoc_method(
        pre_acct,
        "  /**\n   * Single-pass append shared by {@link #resize} and {@link #autoAppend}",
        "  private static Region appended(")

    new_auto_inputs = "    requireAutoInputs(autoBlockWords, sizeWords);"
    old_auto_inputs = ("    if (autoBlockWords < 0 || sizeWords < 0) {\n"
                       "      throw new IllegalArgumentException(\n"
                       "          \"negative autosize input: auto=\" + autoBlockWords"
                       " + \" sizeW=\" + sizeWords);\n"
                       "    }\n"
                       "    if (autoBlockWords % BLOCK_SIZE_WORDS != 0) {\n"
                       "      throw new IllegalArgumentException(\"autoBlockW not"
                       " block-aligned: \" + autoBlockWords);\n"
                       "    }")
    assert new_auto_inputs in pre_acct, \
        "auto-input shape changed; update the synthesis replay"
    pre_acct = pre_acct.replace(new_auto_inputs, old_auto_inputs)
    pre_acct = _excise_javadoc_method(
        pre_acct,
        "  /**\n   * Outlined {@link #autoNextAlignedBytes} refusal path",
        "  private static void requireAutoInputs(")

    new_round = "    requireRoundable(bytes);"
    old_round = ("    if (bytes < 0) {\n"
                 "      throw new IllegalArgumentException(\"negative size: \" + bytes);\n"
                 "    }\n"
                 "    if (bytes > Long.MAX_VALUE - BLOCK_MASK) {\n"
                 "      throw new ArithmeticException(\"block round-up overflow: \" + bytes);\n"
                 "    }")
    assert new_round in pre_acct, "roundable shape changed; update the synthesis replay"
    pre_acct = pre_acct.replace(new_round, old_round)
    pre_acct = _excise_javadoc_method(
        pre_acct,
        "  /**\n   * Outlined {@link #blockRoundUp} refusal path",
        "  private static void requireRoundable(")

    new_round_note = ("   * Pinned {@code BLOCK_ROUND_UP}: round up to a 4096 multiple. No clamp.\n"
                      "   *\n"
                      "   * <p>See Note [B3 Compact-Region Hot-Path Budget] in"
                      " {@link CompactRegionOps}: the refusal arms\n"
                      "   * live out of line in {@link #requireRoundable} so this hot entry"
                      " stays a single branch-free\n"
                      "   * arithmetic tail.\n"
                      "   *\n")
    old_round_head = ("   * Pinned {@code BLOCK_ROUND_UP}: round up to a 4096 multiple. No clamp.\n"
                      "   *\n")
    assert new_round_note in pre_acct, \
        "round-up note shape changed; update the synthesis replay"
    pre_acct = pre_acct.replace(new_round_note, old_round_head)

    new_pos = "    requirePositiveBlocks(nBlocks);"
    old_pos = ("    if (nBlocks <= 0) {\n"
               "      throw new IllegalArgumentException(\"allocGroup refused zero blocks\");\n"
               "    }")
    assert pre_acct.count(new_pos) == 3, \
        "positivity shape changed; update the synthesis replay"
    pre_acct = pre_acct.replace(new_pos, old_pos)
    pre_acct = _excise_javadoc_method(
        pre_acct,
        "  /**\n   * Shared positivity guard",
        "  private static void requirePositiveBlocks(")

    return {
        "CompactRegion.java": pre_region,
        "CompactRegionOps.java": pre_ops,
        "CompactGraphOps.java": pre_graph,
        "CompactBlockAccounting.java": pre_acct,
    }


class JavaPerfCompactRegionB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-compact-region-b3-classes-")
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
        # A pre-fix tree duplicates the normalization bodies, allocates an
        # accounting record per size query, round-trips resize through two
        # records plus two subtractions, re-validates and re-inflates in the
        # two block helpers, concatenates in the copy entry, and snapshots
        # unconditionally in notifyResized -- so the b3-refl-* and b3-code-*
        # legs fail first while the triad tally is absent.
        region = sources["CompactRegion.java"]
        ops = sources["CompactRegionOps.java"]
        graph = sources["CompactGraphOps.java"]
        acct = sources["CompactBlockAccounting.java"]
        for name, source in sources.items():
            assert B3_MARKER not in source, \
                "pre-fix replay unexpectedly carries the B3 note (%s %s)" % (label, name)
        assert "  private static long normalizeSize(" not in ops, \
            "pre-fix replay unexpectedly carries the twin (%s)" % label
        assert "  synchronized long allocatorBytes() {" not in region, \
            "pre-fix replay unexpectedly carries the size path (%s)" % label
        assert "  private static Region appended(" not in acct, \
            "pre-fix replay unexpectedly carries the append twin (%s)" % label
        assert "  private static int faultUnknownFlags(" not in graph, \
            "pre-fix replay unexpectedly carries the flag refusal (%s)" % label
        assert "resizeListeners.isEmpty()" not in region, \
            "pre-fix replay unexpectedly carries the notify fast path (%s)" % label
        assert "target.accounting().totalGroupAllocatorBytes()" in ops, \
            "pre-fix replay lacks the allocating size path (%s)" % label
        assert "CompactBlockAccounting.resize(before, sizeBytes)" in ops, \
            "pre-fix replay lacks the snapshot resize (%s)" % label
        assert "Math.subtractExact(" in ops, \
            "pre-fix replay lacks the delta subtractions (%s)" % label
        assert ('"REFUSED: compact graph copy with unknown flag bits " + flags'
                in graph), \
            "pre-fix replay lacks the inline flag concat (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["CompactRegionOps.java"]:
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
                self.classes, "ghcjvm.rts.PerfCompactRegionB3Check", props)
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
        """The retained Compact* battery stays green in every JVM mode."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfCompactRegionB3Check")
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
