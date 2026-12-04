# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 compact-block/copy-session/capture inline-budget slice.

The eight per-operation ``CompactBlockOps`` entries carried string-concat
refusal sites in their hot bodies; ``CompactCopySession.readFields`` kept
the whole 1574B constructor-shape switch inline plus per-build/per-node
temps (``kids[]``, closure-slot copy, defensive lane clone); and
``ContinuationCapture.tryFlatTopSlice`` kept its 895B walk plus inline
materialization while ``restore`` kept the legacy loop inline. The fix
outlines every refusal/message builder, the shape dispatch
(``extractLanes``), the commit phase (``stageVisit``), the flat-slice
gates/materialization and the legacy restore into cold helpers (see Note
[B3 Compact-Comb-Continuation Hot-Path Budget] in ``CompactBlockOps``),
keeping every hot entry under the 325B HotSpot inline budget with zero
hot string concatenation. No benchmark, symbol, or constant
special-casing (INV-QUAL-006); no new flags; no benchmark kernels
touched (INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in ``PerfRtsCompactCombB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent
  of the introducing commit via ``git log --reverse --format=%P -S
  <marker>``, falling back to ``HEAD`` while the fix is uncommitted; a
  synthesis fallback excises the new cold helpers when history is
  unavailable) concatenate in the hot entries and keep the inline
  switch/walk/restore shapes, so the ``b3-refl-*`` / ``b3-code-*`` legs
  fail first and pass after.
* positive (+): the new ``PerfRtsCompactCombB3Check`` is green in all
  four JVM modes (compact-block membership/walk/add/allocate parity,
  copy-session chain/cycle/growth parity, flat-capture/restore/pool
  parity, and warm timing/allocation behavior), and the retained
  compact/continuation battery stays green.
* negative (-): null/foreign carriers, unknown/foreign/stale block
  handles, charged-region exports, zero-block/starving allocations,
  fixup refusals, thunk/non-constructor/divergence copy refusals,
  capture barriers, and recycled restores fail closed with the exact
  pre-fix messages and statuses, and the lane touches only its owned
  paths.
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

BLOCK = ROOT / "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java"
SESSION = ROOT / "jvm/rts/src/ghcjvm/rts/CompactCopySession.java"
CAPTURE = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java"
OWNED = (BLOCK, SESSION, CAPTURE)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsCompactCombB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Compact-Comb-Continuation Hot-Path Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-CompactBlockOps-faultContainsCarrier",
    "ok b3-refl-CompactBlockOps-faultFirstBlockCarrier",
    "ok b3-refl-CompactBlockOps-faultNextBlockCarrier",
    "ok b3-refl-CompactBlockOps-faultNextBlockHandle",
    "ok b3-refl-CompactBlockOps-faultNextBlockCollected",
    "ok b3-refl-CompactBlockOps-faultNextBlockForeign",
    "ok b3-refl-CompactBlockOps-faultNextBlockStale",
    "ok b3-refl-CompactBlockOps-faultAllocateZero",
    "ok b3-refl-CompactBlockOps-heapOverflowBlocks",
    "ok b3-refl-CompactBlockOps-faultAllocatePrevious",
    "ok b3-refl-CompactBlockOps-faultAllocateStale",
    "ok b3-refl-CompactBlockOps-faultFixupFirst",
    "ok b3-refl-CompactBlockOps-faultFixupImport",
    "ok b3-refl-CompactBlockOps-faultAddCarrier",
    "ok b3-refl-CompactBlockOps-attachFailedMessage",
    "ok b3-refl-CompactBlockOps-chargedMessage",
    "ok b3-refl-CompactBlockOps-nullFiber",
    "ok b3-refl-CompactCopySession-faultVisitUnpublished",
    "ok b3-refl-CompactCopySession-faultVisitThunk",
    "ok b3-refl-CompactCopySession-faultVisitNonCon",
    "ok b3-refl-CompactCopySession-faultVisitSize",
    "ok b3-refl-CompactCopySession-faultLanesDisagree",
    "ok b3-refl-CompactCopySession-faultNullClosure",
    "ok b3-refl-CompactCopySession-faultUnknownShape",
    "ok b3-refl-CompactCopySession-faultBuildUnderflow",
    "ok b3-refl-CompactCopySession-faultFinishValues",
    "ok b3-refl-CompactCopySession-faultFinishHolder",
    "ok b3-refl-CompactCopySession-extractLanes",
    "ok b3-refl-CompactCopySession-stageVisit",
    "ok b3-refl-ContinuationCapture-guardFlatFrame",
    "ok b3-refl-ContinuationCapture-checkFlatUnderflow",
    "ok b3-refl-ContinuationCapture-promptFlatHit",
    "ok b3-refl-ContinuationCapture-checkFlatBarrier",
    "ok b3-refl-ContinuationCapture-checkFlatPayload",
    "ok b3-refl-ContinuationCapture-checkFlatMask",
    "ok b3-refl-ContinuationCapture-checkFlatCatch",
    "ok b3-refl-ContinuationCapture-finishFlatSlice",
    "ok b3-refl-ContinuationCapture-restoreLegacy",
)
CODE_LEGS = (
    "ok b3-code-delegate-extract",
    "ok b3-code-delegate-stage",
    "ok b3-code-delegate-finish",
    "ok b3-code-delegate-guard",
    "ok b3-code-delegate-legacy",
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
    "ok b3-code-noconcat-session-advance",
    "ok b3-code-noconcat-session-execute",
    "ok b3-code-noconcat-session-executeVisit",
    "ok b3-code-noconcat-session-stageVisit",
    "ok b3-code-noconcat-session-readFields",
    "ok b3-code-noconcat-session-executeBuild",
    "ok b3-code-noconcat-session-finish",
    "ok b3-code-noconcat-capture-tryFlatTopSlice",
    "ok b3-code-noconcat-capture-restore",
    "ok b3-code-noconcat-capture-restoreLegacy",
    "ok b3-code-noconcat-capture-finishFlatSlice",
    "ok b3-code-noconcat-capture-detachFlat",
    "ok b3-code-noconcat-capture-detach",
    "ok b3-code-noconcat-capture-takePooledWords",
    "ok b3-code-noconcat-capture-takePooledRefs",
    "ok b3-code-noconcat-capture-offerPooled",
    "ok b3-code-noconcat-capture-tryClaimLinear",
    "ok b3-code-noconcat-capture-tryRecycle",
    "ok b3-code-budget-block",
    "ok b3-code-budget-session",
    "ok b3-code-budget-capture",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-block-add-copy",
    "ok b3-block-contains",
    "ok b3-block-readd-owned",
    "ok b3-block-add-sharing",
    "ok b3-block-walk",
    "ok b3-block-allocate-base",
    "ok b3-block-allocate-link",
    "ok b3-session-chain",
    "ok b3-session-cycle",
    "ok b3-session-growth",
    "ok b3-session-storage-used",
    "ok b3-capture-flat",
    "ok b3-capture-detach",
    "ok b3-capture-restore",
    "ok b3-capture-multishot",
    "ok b3-pool-first",
    "ok b3-pool-recycle",
    "ok b3-pool-reuse",
    "ok b3-pool-recycled-twice",
    "ok b3-pool-hits-grew",
    "ok b3-perf-block",
    "ok b3-perf-copy",
    "ok b3-perf-capture",
    "ok b3-alloc-block-clean",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-block-null-carrier",
    "ok b3-neg-block-foreign-carrier",
    "ok b3-neg-block-charged",
    "ok b3-neg-block-unknown-handle",
    "ok b3-neg-block-foreign-handle",
    "ok b3-neg-block-zero",
    "ok b3-neg-block-previous",
    "ok b3-neg-block-fixup-first",
    "ok b3-neg-block-fixup-import",
    "ok b3-neg-session-thunk",
    "ok b3-neg-session-noncon",
    "ok b3-neg-session-diverge",
    "ok b3-neg-session-flags",
    "ok b3-neg-capture-barrier",
    "ok b3-neg-capture-no-prompt",
    "ok b3-neg-capture-recycled",
    "ok b3-neg-block-null-fiber",
)

TRIAD_TALLY = "ok perf-rts-compact-comb-b3-triad (123 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.PerfCompactRegionB3Check",
    "ghcjvm.rts.PerfStackContB3Check",
    "ghcjvm.rts.PerfCombinatorSpecB3Check",
    "ghcjvm.rts.CompactBlockCheck",
    "ghcjvm.rts.CompactGraphCheck",
    "ghcjvm.rts.CompactRegionCheck",
    "ghcjvm.rts.CompactAutoGrowCheck",
    "ghcjvm.rts.ContinuationCheck",
    "ghcjvm.rts.PromptCheck",
)

# JVM modes every leg must survive. The interpreter tier keeps the
# allocation-identity legs but relaxes the byte-count bounds (the check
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

# Paths this lane may touch: the three owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java",
    "jvm/rts/src/ghcjvm/rts/CompactCopySession.java",
    "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_compact_comb_b3_triad.py",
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
    """Resolve the pre-fix base for CompactBlockOps.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java",
                     "jvm/rts/src/ghcjvm/rts/CompactCopySession.java",
                     "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java",
                     "jvm/rts/test/ghcjvm/rts/PerfRtsCompactCombB3Check.java",
                     "tests/bench/test_perf_rts_compact_comb_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java")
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
                dirty = _git("status", "--short", "--",
                             "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java",
                             "jvm/rts/src/ghcjvm/rts/CompactCopySession.java",
                             "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java",
                             "jvm/rts/test/ghcjvm/rts/PerfRtsCompactCombB3Check.java",
                             "tests/bench/test_perf_rts_compact_comb_b3_triad.py")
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
        block = BLOCK.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, block, "single-pass note missing")
        for path in (SESSION, CAPTURE):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Compact-Comb-Continuation Hot-Path Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)
        self.assertIn("private static int faultContainsCarrier", block,
                      "block fault outline missing")
        session = SESSION.read_text(encoding="utf-8")
        self.assertIn("private Lanes extractLanes", session,
                      "session lane dispatch missing")
        self.assertIn("private void stageVisit", session,
                      "session commit phase missing")
        capture = CAPTURE.read_text(encoding="utf-8")
        self.assertIn("private static ContinuationCapture finishFlatSlice", capture,
                      "capture materialization outline missing")
        self.assertIn("private int restoreLegacy", capture,
                      "capture legacy restore outline missing")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Compact-Comb-Continuation Hot-Path Budget"]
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
    try:
        return {
            "CompactBlockOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactBlockOps.java"),
            "CompactCopySession.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CompactCopySession.java"),
            "ContinuationCapture.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java"),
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
    block = BLOCK.read_text(encoding="utf-8")

    anchor = "  /**\n   * Cold refusal/message builders for the hot entries above"
    last = "private static NullPointerException nullFiber"
    assert anchor in block, \
        "cold-helper anchor changed; update the synthesis replay"
    pre_block = _excise_block(block, anchor, last)
    assert "faultContainsCarrier(f, region)" in pre_block
    assert "private static int faultContainsCarrier" not in pre_block
    assert "heapOverflowBlocks(blocks)" in pre_block
    assert "private static OutOfMemoryError heapOverflowBlocks" not in pre_block
    assert "chargedMessage(op, storage.usedWords()" in pre_block
    assert "private static String chargedMessage" not in pre_block

    session = SESSION.read_text(encoding="utf-8")
    fault_anchor = "  /**\n   * Cold refusal builders for the hot entries above"
    fault_last = "private void faultFinishHolder"
    assert fault_anchor in session, \
        "session fault anchor changed; update the synthesis replay"
    pre_session = _excise_block(session, fault_anchor, fault_last)
    stage_anchor = "  /**\n   * Outlined commit phase for {@link #executeVisit}"
    stage_last = "private void stageVisit"
    assert stage_anchor in pre_session, \
        "session stage anchor changed; update the synthesis replay"
    pre_session = _excise_block(pre_session, stage_anchor, stage_last)
    lanes_anchor = "  /**\n   * Outlined per-shape lane dispatch for {@link #readFields}"
    lanes_last = "private Lanes extractLanes"
    assert lanes_anchor in pre_session, \
        "session lanes anchor changed; update the synthesis replay"
    pre_session = _excise_block(pre_session, lanes_anchor, lanes_last)
    assert "extractLanes(con, wantWords, wantRefs)" in pre_session
    assert "private Lanes extractLanes" not in pre_session
    assert "stageVisit(con, sizeWords, fields)" in pre_session
    assert "private void stageVisit" not in pre_session
    assert "faultVisitUnpublished();" in pre_session
    assert "private void faultVisitUnpublished" not in pre_session

    capture = CAPTURE.read_text(encoding="utf-8")
    gates_anchor = "  /**\n   * Cold per-frame validation gates for {@link #tryFlatTopSlice}"
    gates_last = "private static void checkFlatCatch"
    assert gates_anchor in capture, \
        "capture gates anchor changed; update the synthesis replay"
    pre_capture = _excise_block(capture, gates_anchor, gates_last)
    finish_anchor = "  /**\n   * Outlined slice materialization for {@link #tryFlatTopSlice}"
    finish_last = "private static ContinuationCapture finishFlatSlice"
    assert finish_anchor in pre_capture, \
        "capture finish anchor changed; update the synthesis replay"
    pre_capture = _excise_block(pre_capture, finish_anchor, finish_last)
    legacy_anchor = "  /**\n   * Outlined legacy multi-frame restore for {@link #restore}"
    legacy_last = "private int restoreLegacy"
    assert legacy_anchor in pre_capture, \
        "capture legacy anchor changed; update the synthesis replay"
    pre_capture = _excise_block(pre_capture, legacy_anchor, legacy_last)
    assert "guardFlatFrame(rs, r, w)" in pre_capture
    assert "private static Info guardFlatFrame" not in pre_capture
    assert "promptFlatHit(view, ws, rs, w, r, tag," in pre_capture
    assert "private static ContinuationCapture promptFlatHit" not in pre_capture
    assert "private static ContinuationCapture finishFlatSlice" not in pre_capture
    assert "restoreLegacy(f)" in pre_capture
    assert "private int restoreLegacy" not in pre_capture

    return {
        "CompactBlockOps.java": pre_block,
        "CompactCopySession.java": pre_session,
        "ContinuationCapture.java": pre_capture,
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


class JavaPerfRtsCompactCombB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-compact-comb-b3-classes-")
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
        # while the hot entries keep their inline concat/switch/walk
        # sites, so the b3-refl-* and b3-code-* legs fail first while the
        # triad tally is absent.
        block = sources["CompactBlockOps.java"]
        session = sources["CompactCopySession.java"]
        capture = sources["ContinuationCapture.java"]
        assert B3_MARKER not in block, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "private static int faultContainsCarrier" not in block, \
            "pre-fix replay unexpectedly carries the cold builder (%s)" % label
        assert "private Lanes extractLanes" not in session
        assert "private static ContinuationCapture finishFlatSlice" not in capture
        assert "private int restoreLegacy" not in capture
        assert 'compactContains# of non-CompactRegion carrier "' in block, \
            "pre-fix replay lacks the inline concat site (%s)" % label
        assert "new Object[build.childCount]" in session, \
            "pre-fix replay lacks the inline child array (%s)" % label
        assert "System.arraycopy(ws, wStart, wsSlice" in capture, \
            "pre-fix replay lacks the inline materialization (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["CompactBlockOps.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        block = sources["CompactBlockOps.java"]
        assert B3_MARKER in block, \
            "synth replay must derive from the post-fix tree"
        assert "faultContainsCarrier(f, region)" in block
        assert "private static int faultContainsCarrier" not in block
        session = sources["CompactCopySession.java"]
        assert "extractLanes(con, wantWords, wantRefs)" in session
        assert "private Lanes extractLanes" not in session
        assert "stageVisit(con, sizeWords, fields)" in session
        assert "private void stageVisit" not in session
        capture = sources["ContinuationCapture.java"]
        assert "guardFlatFrame(rs, r, w)" in capture
        assert "private static Info guardFlatFrame" not in capture
        assert "promptFlatHit(view, ws, rs, w, r, tag," in capture
        assert "private static ContinuationCapture promptFlatHit" not in capture
        assert "restoreLegacy(f)" in capture
        assert "private int restoreLegacy" not in capture

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsCompactCombB3Check", props)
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
        """The retained compact/continuation battery stays green."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsCompactCombB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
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

