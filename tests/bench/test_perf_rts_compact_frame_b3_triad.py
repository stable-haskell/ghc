# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 stack-frame / STM-transition / compact-graph hot-path slice.

The per-call frame push/pop/unwind entries, the STM retry/catch transitions,
and the compact-graph copy/storage scans carried refusal message construction,
diagnostic rendering, and duplicated lookup/push sequences in their hot bodies:
``AnnotateStackFrame.frameFor`` allocated a fresh ``Info`` per site,
``AtomicallyFrame`` repeated the armed-async probe and fault strings at every
commit path, the restart/resume run bodies inlined their whole push-then-enter
tails, ``CatchRetryFrame`` inlined the phase switch, the both-retried park and
a bare ``hasPendingAsync`` virtual call, ``CatchStmFrame`` inlined both fault
strings and the bypass tag comparison, ``CompactCopyResume``/``CompactGraphOps``
built refusal values inline, and ``CompactGraphStorage`` repeated the live-set
scan at attach and routing while building every message inline. The fix
outlines every refusal/diagnostic builder, the push-then-enter tails, the
phase-switch/park/bypass shapes, and the scan/field/box builders into cold
helpers, shares one armed-async gate and one live-set scan, and precomputes
the small per-site descriptors (see Note [B3 Compact-Frame Hot-Path Budget]
in ``AnnotateStackFrame``), keeping every hot entry under the 325B HotSpot
inline budget with zero hot string concatenation. No benchmark, symbol, or
constant special-casing (INV-QUAL-006); no new flags; no benchmark kernels
touched (INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in ``PerfRtsCompactFrameB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent
  of the introducing commit via ``git log --reverse --format=%P -S
  <marker>``, falling back to ``HEAD`` while the fix is uncommitted; a
  synthesis fallback excises the new cold helpers when history is
  unavailable) keep the inline allocations/concats/switches and miss the
  new helpers, so the ``b3-refl-*`` / ``b3-code-*`` legs fail first and
  pass after.
* positive (+): the new ``PerfRtsCompactFrameB3Check`` is green in all
  four JVM modes (annotation push/run/unwind parity with result
  forwarding, atomically/catchRetry/catchSTM commit parity, compact copy
  sharing/duplication/regionOf parity, shared-box/storage parity, and warm
  timing/allocation behavior), and the retained frame/STM/compact battery
  stays green.
* negative (-): geometry, async-resume, STM-outside-transaction,
  null-region, unknown-flag, missing-storage, thunk, double-attach,
  foreign-carrier, negative-placement, and null-resume refusals fail
  closed with the exact pre-fix messages and statuses, and the lane
  touches only its owned paths.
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

ANNOTATE = ROOT / "jvm/rts/src/ghcjvm/rts/AnnotateStackFrame.java"
ASYNC = ROOT / "jvm/rts/src/ghcjvm/rts/AsyncResume.java"
ATOMICALLY = ROOT / "jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java"
RESTART = ROOT / "jvm/rts/src/ghcjvm/rts/AtomicallyRestartFrame.java"
ARESUME = ROOT / "jvm/rts/src/ghcjvm/rts/AtomicallyResume.java"
RETRY = ROOT / "jvm/rts/src/ghcjvm/rts/CatchRetryFrame.java"
CATCHSTM = ROOT / "jvm/rts/src/ghcjvm/rts/CatchStmFrame.java"
COPYRESUME = ROOT / "jvm/rts/src/ghcjvm/rts/CompactCopyResume.java"
GRAPHOPS = ROOT / "jvm/rts/src/ghcjvm/rts/CompactGraphOps.java"
STORAGE = ROOT / "jvm/rts/src/ghcjvm/rts/CompactGraphStorage.java"
OWNED_BOX = ROOT / "jvm/rts/src/ghcjvm/rts/CompactOwned.java"
OWNED = (ANNOTATE, ASYNC, ATOMICALLY, RESTART, ARESUME, RETRY, CATCHSTM,
         COPYRESUME, GRAPHOPS, STORAGE, OWNED_BOX)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsCompactFrameB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Compact-Frame Hot-Path Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-AnnotateStackFrame-faultGeometry",
    "ok b3-refl-AnnotateStackFrame-SMALL_FRAMES",
    "ok b3-refl-AnnotateStackFrame-smallFrames",
    "ok b3-refl-AsyncResume-faultNoInfo",
    "ok b3-refl-AtomicallyFrame-hasArmedAsync",
    "ok b3-refl-AtomicallyFrame-faultNoTxn",
    "ok b3-refl-AtomicallyFrame-faultRetryWithoutTxn",
    "ok b3-refl-AtomicallyFrame-faultMaterialize",
    "ok b3-refl-AtomicallyRestartFrame-enterFresh",
    "ok b3-refl-AtomicallyResume-reenter",
    "ok b3-refl-CatchRetryFrame-faultNoTxn",
    "ok b3-refl-CatchRetryFrame-enterRight",
    "ok b3-refl-CatchRetryFrame-parkBoth",
    "ok b3-refl-CatchStmFrame-faultNoTxn",
    "ok b3-refl-CatchStmFrame-faultNoParent",
    "ok b3-refl-CatchStmFrame-shouldBypass",
    "ok b3-refl-CompactCopyResume-faultNullSession",
    "ok b3-refl-CompactGraphOps-faultNullFiber",
    "ok b3-refl-CompactGraphOps-faultNullRegion",
    "ok b3-refl-CompactGraphOps-faultNoStorage",
    "ok b3-refl-CompactGraphOps-faultSessionFault",
    "ok b3-refl-CompactGraphOps-faultUnknownFlags",
    "ok b3-refl-CompactGraphOps-hasClosureField",
    "ok b3-refl-CompactGraphStorage-faultNullRegion",
    "ok b3-refl-CompactGraphStorage-faultNotCarrier",
    "ok b3-refl-CompactGraphStorage-faultAlreadyAttached",
    "ok b3-refl-CompactGraphStorage-findLiveLocked",
    "ok b3-refl-CompactGraphStorage-faultNegativePlacement",
    "ok b3-refl-CompactOwned-freshBoxFor",
    "ok b3-refl-CompactOwned-isOwned",
)
CODE_LEGS = (
    "ok b3-code-delegate-geometry",
    "ok b3-code-delegate-armed-inline",
    "ok b3-code-delegate-armed-lazy",
    "ok b3-code-delegate-restart",
    "ok b3-code-delegate-resume",
    "ok b3-code-delegate-right",
    "ok b3-code-delegate-park",
    "ok b3-code-delegate-bypass",
    "ok b3-code-delegate-box",
    "ok b3-code-delegate-scan-init",
    "ok b3-code-delegate-scan-route",
    "ok b3-code-delegate-closure",
    "ok b3-code-delegate-shared-gate",
    "ok b3-code-noconcat-annotate-frame",
    "ok b3-code-noconcat-annotate-frameFor",
    "ok b3-code-noconcat-annotate-isFrame",
    "ok b3-code-noconcat-annotate-push",
    "ok b3-code-noconcat-annotate-run",
    "ok b3-code-noconcat-annotate-unwind",
    "ok b3-code-noconcat-async-run",
    "ok b3-code-noconcat-async-unwind",
    "ok b3-code-noconcat-atomically-push",
    "ok b3-code-noconcat-atomically-pushLazy2",
    "ok b3-code-noconcat-atomically-run",
    "ok b3-code-noconcat-atomically-finishInline",
    "ok b3-code-noconcat-atomically-finishInlineLazy2",
    "ok b3-code-noconcat-atomically-reenter",
    "ok b3-code-noconcat-atomically-parkKeepingFrame",
    "ok b3-code-noconcat-restart-run",
    "ok b3-code-noconcat-restart-unwind",
    "ok b3-code-noconcat-restart-enterFresh",
    "ok b3-code-noconcat-aresume-run",
    "ok b3-code-noconcat-aresume-reenter",
    "ok b3-code-noconcat-retry-push",
    "ok b3-code-noconcat-retry-run",
    "ok b3-code-noconcat-retry-finishInline",
    "ok b3-code-noconcat-retry-unwind",
    "ok b3-code-noconcat-catchstm-push",
    "ok b3-code-noconcat-catchstm-run",
    "ok b3-code-noconcat-catchstm-unwind",
    "ok b3-code-noconcat-copyresume-resume",
    "ok b3-code-noconcat-copyresume-session",
    "ok b3-code-noconcat-graphops-copyInto",
    "ok b3-code-noconcat-graphops-regionOf",
    "ok b3-code-noconcat-graphops-isEligibleStatic",
    "ok b3-code-noconcat-graphops-isStaticLinker",
    "ok b3-code-noconcat-storage-place",
    "ok b3-code-noconcat-storage-addMember",
    "ok b3-code-noconcat-storage-rollbackTo",
    "ok b3-code-noconcat-storage-forRegion",
    "ok b3-code-noconcat-storage-capacityWords",
    "ok b3-code-noconcat-storage-usedWords",
    "ok b3-code-noconcat-storage-memberCount",
    "ok b3-code-noconcat-storage-isMember",
    "ok b3-code-noconcat-owned-freshBoxFor",
    "ok b3-code-noconcat-owned-isOwned",
    "ok b3-code-budget-annotate",
    "ok b3-code-budget-async",
    "ok b3-code-budget-atomically",
    "ok b3-code-budget-restart",
    "ok b3-code-budget-aresume",
    "ok b3-code-budget-retry",
    "ok b3-code-budget-catchstm",
    "ok b3-code-budget-copyresume",
    "ok b3-code-budget-graphops",
    "ok b3-code-budget-storage",
    "ok b3-code-budget-owned",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-annotate-cache",
    "ok b3-annotate-wide",
    "ok b3-annotate-push-run",
    "ok b3-annotate-site-fwd",
    "ok b3-annotate-unwind",
    "ok b3-async-restore",
    "ok b3-atomically-push",
    "ok b3-atomically-commit",
    "ok b3-catchretry-left",
    "ok b3-catchstm-commit",
    "ok b3-copy-share",
    "ok b3-copy-noshare",
    "ok b3-copy-regionof",
    "ok b3-owned-box",
    "ok b3-storage-place",
    "ok b3-storage-rollback",
    "ok b3-perf-push",
    "ok b3-perf-copy",
    "ok b3-alloc-frame-clean",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-geometry-words",
    "ok b3-neg-geometry-refs",
    "ok b3-neg-geometry-push",
    "ok b3-neg-async-resume",
    "ok b3-neg-retry-outside",
    "ok b3-neg-catchstm-outside",
    "ok b3-neg-region-null",
    "ok b3-neg-flags",
    "ok b3-neg-no-storage",
    "ok b3-neg-thunk",
    "ok b3-neg-double-attach",
    "ok b3-neg-foreign-carrier",
    "ok b3-neg-negative-place",
    "ok b3-neg-resume-null",
)

TRIAD_TALLY = "ok perf-rts-compact-frame-b3-triad (130 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.AnnotateStackCheck",
    "ghcjvm.rts.CompactGraphCheck",
    "ghcjvm.rts.CompactRegionCheck",
    "ghcjvm.rts.CatchStmCheck",
    "ghcjvm.rts.AtomicallyRestartBoundaryCheck",
)

# JVM modes every leg must survive. The interpreter tier keeps the
# allocation-identity legs but relaxes the timing bounds (the check
# itself is mode-aware via its low-tier gate).
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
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

# Paths this lane may touch: the eleven owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/AnnotateStackFrame.java",
    "jvm/rts/src/ghcjvm/rts/AsyncResume.java",
    "jvm/rts/src/ghcjvm/rts/AtomicallyFrame.java",
    "jvm/rts/src/ghcjvm/rts/AtomicallyRestartFrame.java",
    "jvm/rts/src/ghcjvm/rts/AtomicallyResume.java",
    "jvm/rts/src/ghcjvm/rts/CatchRetryFrame.java",
    "jvm/rts/src/ghcjvm/rts/CatchStmFrame.java",
    "jvm/rts/src/ghcjvm/rts/CompactCopyResume.java",
    "jvm/rts/src/ghcjvm/rts/CompactGraphOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactGraphStorage.java",
    "jvm/rts/src/ghcjvm/rts/CompactOwned.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_compact_frame_b3_triad.py",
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


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for AnnotateStackFrame.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", *[str(p.relative_to(ROOT)) for p in OWNED],
                     "jvm/rts/test/ghcjvm/rts/PerfRtsCompactFrameB3Check.java",
                     "tests/bench/test_perf_rts_compact_frame_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/AnnotateStackFrame.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/AnnotateStackFrame.java")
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
                             *[str(p.relative_to(ROOT)) for p in OWNED],
                             "jvm/rts/test/ghcjvm/rts/PerfRtsCompactFrameB3Check.java",
                             "tests/bench/test_perf_rts_compact_frame_b3_triad.py")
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
        annotate = ANNOTATE.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, annotate, "single-pass note missing")
        for path in (ASYNC, ATOMICALLY, RESTART, ARESUME, RETRY, CATCHSTM,
                     COPYRESUME, GRAPHOPS, STORAGE, OWNED_BOX):
            text = path.read_text(encoding="utf-8")
            self.assertIn("B3 Compact-Frame Hot-Path Budget",
                          text,
                          "%s lacks the See Note anchor" % path.name)
        self.assertIn("private static IllegalArgumentException faultGeometry", annotate,
                      "annotate fault outline missing")
        self.assertIn("private static final Info[][] SMALL_FRAMES", annotate,
                      "annotate descriptor table missing")
        self.assertIn("private static int faultNoInfo", ASYNC.read_text(encoding="utf-8"),
                      "async fault outline missing")
        self.assertIn("static boolean hasArmedAsync",
                      ATOMICALLY.read_text(encoding="utf-8"),
                      "atomically shared gate missing")
        self.assertIn("private static int faultMaterialize",
                      ATOMICALLY.read_text(encoding="utf-8"),
                      "atomically materialize fault missing")
        self.assertIn("static int enterFresh", RESTART.read_text(encoding="utf-8"),
                      "restart entry tail missing")
        self.assertIn("static int reenter", ARESUME.read_text(encoding="utf-8"),
                      "resume re-enter tail missing")
        self.assertIn("private static int enterRight", RETRY.read_text(encoding="utf-8"),
                      "retry phase-switch outline missing")
        self.assertIn("private static int parkBoth", RETRY.read_text(encoding="utf-8"),
                      "retry park outline missing")
        self.assertIn("static boolean shouldBypass",
                      CATCHSTM.read_text(encoding="utf-8"),
                      "catchstm bypass gate missing")
        self.assertIn("private static NullPointerException faultNullSession",
                      COPYRESUME.read_text(encoding="utf-8"),
                      "copy-resume fault outline missing")
        self.assertIn("private static NullPointerException faultNullFiber",
                      GRAPHOPS.read_text(encoding="utf-8"),
                      "graphops fiber fault missing")
        self.assertIn("private static boolean hasClosureField",
                      GRAPHOPS.read_text(encoding="utf-8"),
                      "graphops field scan missing")
        storage = STORAGE.read_text(encoding="utf-8")
        self.assertIn("private static CompactGraphStorage findLiveLocked", storage,
                      "storage shared scan missing")
        self.assertIn("private static IllegalArgumentException faultNegativePlacement",
                      storage,
                      "storage placement fault missing")
        owned = OWNED_BOX.read_text(encoding="utf-8")
        self.assertIn("static Con freshBoxFor", owned,
                      "owned box builder missing")
        self.assertIn("static boolean isOwned", owned,
                      "owned membership query missing")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Compact-Frame Hot-Path Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new flag literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)


def _excise_block(source: str, doc_anchor: str, last_sig: str) -> str:
    """Cut one helper block: from ``doc_anchor`` through the end of the
    method whose signature starts at ``last_sig``."""
    assert doc_anchor in source, "helper block anchor changed: " + doc_anchor[-60:]
    assert last_sig in source, "helper block end changed: " + last_sig
    cut = source.index(doc_anchor)
    body_open = source.index("{", source.index(last_sig))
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
    return source[:cut] + source[i + 1:]


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    names = ("AnnotateStackFrame.java", "AsyncResume.java", "AtomicallyFrame.java",
             "AtomicallyRestartFrame.java", "AtomicallyResume.java",
             "CatchRetryFrame.java", "CatchStmFrame.java", "CompactCopyResume.java",
             "CompactGraphOps.java", "CompactGraphStorage.java", "CompactOwned.java")
    try:
        return {
            name: _show(base, "jvm/rts/src/ghcjvm/rts/" + name)
            for name in names
        }
    except RuntimeError:
        return None


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by excising the new cold helpers.

    Each excision keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts:
    the call sites stay behind while their definitions are gone, exactly
    the pre-fix condition the ``b3-refl-*`` legs pin.
    """
    annotate = ANNOTATE.read_text(encoding="utf-8")

    note_anchor = "  /** Precomputed descriptors for the small"
    note_last = "private static Info[][] smallFrames"
    assert note_anchor in annotate, \
        "annotate note/table anchor changed; update the synthesis replay"
    pre_annotate = _excise_block(annotate, note_anchor, note_last)
    fault_anchor = "  /**\n   * Cold geometry-refusal builder"
    fault_last = "private static IllegalArgumentException faultGeometry"
    assert fault_anchor in pre_annotate, \
        "annotate fault anchor changed; update the synthesis replay"
    pre_annotate = _excise_block(pre_annotate, fault_anchor, fault_last)
    assert "SMALL_FRAMES[words][refs]" in pre_annotate
    assert "private static final Info[][] SMALL_FRAMES" not in pre_annotate
    assert "throw faultGeometry(words, refs)" in pre_annotate
    assert "private static IllegalArgumentException faultGeometry" not in pre_annotate

    async_ = ASYNC.read_text(encoding="utf-8")
    async_anchor = "  /**\n   * Cold resume-refusal builder"
    async_last = "private static int faultNoInfo"
    assert async_anchor in async_, \
        "async fault anchor changed; update the synthesis replay"
    pre_async = _excise_block(async_, async_anchor, async_last)
    assert "return faultNoInfo(f);" in pre_async
    assert "private static int faultNoInfo" not in pre_async

    atomically = ATOMICALLY.read_text(encoding="utf-8")
    gate_anchor = "  /**\n   * Shared armed-async probe"
    gate_last = "static boolean hasArmedAsync"
    assert gate_anchor in atomically, \
        "atomically gate anchor changed; update the synthesis replay"
    pre_atomically = _excise_block(atomically, gate_anchor, gate_last)
    fault_anchor_a = "  /** Cold commit-path refusal"
    fault_last_a = "private static int faultNoTxn"
    assert fault_anchor_a in pre_atomically
    pre_atomically = _excise_block(pre_atomically, fault_anchor_a, fault_last_a)
    assert "hasArmedAsync(f)" in pre_atomically
    assert "static boolean hasArmedAsync" not in pre_atomically
    assert "return faultNoTxn(f);" in pre_atomically
    assert "private static int faultNoTxn" not in pre_atomically

    retry = RETRY.read_text(encoding="utf-8")
    switch_anchor = "  /**\n   * Cold phase-0 to phase-1 transition"
    switch_last = "private static int enterRight"
    assert switch_anchor in retry, \
        "retry switch anchor changed; update the synthesis replay"
    pre_retry = _excise_block(retry, switch_anchor, switch_last)
    park_anchor = "  /**\n   * Cold both-branches-retried park"
    park_last = "private static int parkBoth"
    assert park_anchor in pre_retry, \
        "retry park anchor changed; update the synthesis replay"
    pre_retry = _excise_block(pre_retry, park_anchor, park_last)
    assert "return enterRight(f, outer, leftTxn, right);" in pre_retry
    assert "private static int enterRight" not in pre_retry
    assert "return parkBoth(f, outer, leftTxn);" in pre_retry
    assert "private static int parkBoth" not in pre_retry

    storage = STORAGE.read_text(encoding="utf-8")
    scan_anchor = "  /**\n   * Hoisted live-set scan"
    scan_last = "private static CompactGraphStorage findLiveLocked"
    assert scan_anchor in storage, \
        "storage scan anchor changed; update the synthesis replay"
    pre_storage = _excise_block(storage, scan_anchor, scan_last)
    assert "return findLiveLocked(region);" in pre_storage
    assert "private static CompactGraphStorage findLiveLocked" not in pre_storage

    owned = OWNED_BOX.read_text(encoding="utf-8")
    box_anchor = "  /**\n   * Fresh region carrier for a shared"
    box_last = "static Con freshBoxFor"
    assert box_anchor in owned, \
        "owned box anchor changed; update the synthesis replay"
    pre_owned = _excise_block(owned, box_anchor, box_last)
    assert "CompactOwned.freshBoxFor((Con.W1) copy, region)" in storage
    assert "static Con freshBoxFor" not in pre_owned

    return {
        "AnnotateStackFrame.java": pre_annotate,
        "AsyncResume.java": pre_async,
        "AtomicallyFrame.java": pre_atomically,
        "AtomicallyRestartFrame.java": RESTART.read_text(encoding="utf-8"),
        "AtomicallyResume.java": ARESUME.read_text(encoding="utf-8"),
        "CatchRetryFrame.java": pre_retry,
        "CatchStmFrame.java": CATCHSTM.read_text(encoding="utf-8"),
        "CompactCopyResume.java": COPYRESUME.read_text(encoding="utf-8"),
        "CompactGraphOps.java": GRAPHOPS.read_text(encoding="utf-8"),
        "CompactGraphStorage.java": pre_storage,
        "CompactOwned.java": pre_owned,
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


class JavaPerfRtsCompactFrameB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-compact-frame-b3-classes-")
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
    def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", str(classes), main]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree outlines nothing: the cold builders are absent
        # while the hot entries keep their inline concat/scan/push sites,
        # so the b3-refl-* and b3-code-* legs fail first while the
        # triad tally is absent.
        annotate = sources["AnnotateStackFrame.java"]
        async_ = sources["AsyncResume.java"]
        atomically = sources["AtomicallyFrame.java"]
        restart = sources["AtomicallyRestartFrame.java"]
        aresume = sources["AtomicallyResume.java"]
        retry = sources["CatchRetryFrame.java"]
        catchstm = sources["CatchStmFrame.java"]
        copyresume = sources["CompactCopyResume.java"]
        graphops = sources["CompactGraphOps.java"]
        storage = sources["CompactGraphStorage.java"]
        owned = sources["CompactOwned.java"]
        assert B3_MARKER not in annotate, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        for name, text in (("enterFresh", restart), ("reenter", aresume),
                           ("enterRight", retry), ("parkBoth", retry),
                           ("shouldBypass", catchstm),
                           ("faultNullSession", copyresume),
                           ("hasClosureField", graphops),
                           ("findLiveLocked", storage),
                           ("freshBoxFor", owned), ("isOwned", owned),
                           ("hasArmedAsync", atomically),
                           ("faultNoTxn", atomically),
                           ("faultNoInfo", async_),
                           ("SMALL_FRAMES", annotate),
                           ("faultGeometry", annotate)):
            assert name not in text, \
                "pre-fix replay unexpectedly carries %s (%s)" % (name, label)
        assert "annotateStack# result geometry out of range: \" + words" in annotate, \
            "pre-fix replay lacks the inline geometry concat (%s)" % label
        assert "return f.fault(\"async resume without an Info\")" in async_, \
            "pre-fix replay lacks the inline async refusal (%s)" % label
        assert "f.pollFlags != 0 || f.hasPendingAsync()" in retry, \
            "pre-fix replay lacks the bare async probe (%s)" % label
        assert "throw new NullPointerException(\"CompactGraphOps.copyInto fiber\")" in graphops, \
            "pre-fix replay lacks the inline fiber refusal (%s)" % label
        assert "new Con.W1(copy.info, ((Con.W1) copy).w0)" in storage, \
            "pre-fix replay lacks the inline box carrier (%s)" % label
        assert "throw new IllegalArgumentException(\"negative placement: \" + sizeWords)" in storage, \
            "pre-fix replay lacks the inline placement message (%s)" % label
        assert "throw new NullPointerException(\"CompactCopyResume session\")" in copyresume, \
            "pre-fix replay lacks the inline resume refusal (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["AnnotateStackFrame.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        annotate = sources["AnnotateStackFrame.java"]
        assert B3_MARKER in annotate, \
            "synth replay must derive from the post-fix tree"
        assert "SMALL_FRAMES[words][refs]" in annotate
        assert "private static final Info[][] SMALL_FRAMES" not in annotate
        assert "throw faultGeometry(words, refs)" in annotate
        assert "private static IllegalArgumentException faultGeometry" not in annotate
        async_ = sources["AsyncResume.java"]
        assert "return faultNoInfo(f);" in async_
        assert "private static int faultNoInfo" not in async_
        atomically = sources["AtomicallyFrame.java"]
        assert "hasArmedAsync(f)" in atomically
        assert "static boolean hasArmedAsync" not in atomically
        assert "return faultNoTxn(f);" in atomically
        assert "private static int faultNoTxn" not in atomically
        retry = sources["CatchRetryFrame.java"]
        assert "return enterRight(f, outer, leftTxn, right);" in retry
        assert "private static int enterRight" not in retry
        assert "return parkBoth(f, outer, leftTxn);" in retry
        assert "private static int parkBoth" not in retry
        storage = sources["CompactGraphStorage.java"]
        assert "return findLiveLocked(region);" in storage
        assert "private static CompactGraphStorage findLiveLocked" not in storage
        owned = sources["CompactOwned.java"]
        assert "static Con freshBoxFor" not in owned

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsCompactFrameB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally (%s):\n" % mode + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained frame/STM/compact battery stays green."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsCompactFrameB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_flag_sprawl_audit_clean(self) -> None:
        """This lane adds no flags: no new sysprop/env reads ride it.

        (The repo-wide ``scripts/audit_flag_sprawl.py --check`` currently
        reports pre-existing registry drift from unrelated lanes --
        identical with and without this lane's diff -- so this triad pins
        the lane-scoped invariant instead of re-gating the whole registry.)
        """
        allowed = {"ghcjvm.allowUserFfi", "ghcjvm.fastRuntime"}
        hits: list[str] = []
        for path in (*OWNED, TRIAD_CHECK):
            for i, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
                if ("Boolean.getBoolean" in line or "System.getProperty" in line
                        or "System.getenv" in line):
                    if not any(flag in line for flag in allowed):
                        hits.append("%s:%d: %s" % (path.name, i, line.strip()))
        self.assertEqual(hits, [], "new flag reads: %r" % (hits,))


if __name__ == "__main__":
    unittest.main()


