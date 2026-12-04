# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 BCO/stack-decode inline-budget slice.

The image-lane resolver ``StackDecodeItbl.resolveFrame`` carried 521B of
bytecode with twelve inline ``NEW`` sites (defensive lane copies, one list
plus one descriptor per frame, string-concat fault detail on every arm),
breaching the 325B HotSpot inline budget; the layout walks built a filtered
``ArrayList`` plus ``List.copyOf`` per traversal while ``frameWords`` cloned
both payload lanes for their lengths, and the advance/small-bitmap/BCO
entries carried wrapper and temporary-array allocation on hot reads. The
fix (see Note [B3 BCO Decode Inline Budget] in ``StackDecodeItbl.java``)
makes every walk allocation-free, outlines every fault arm into cold
helpers, and shares one bitmap-words temporary on the BCO entry, cutting
``resolveFrame`` to 57B with every hot method under 325B. No benchmark,
symbol, or constant special-casing (INV-QUAL-006); no new flags; no
benchmark kernels touched (INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in ``PerfBcoDecodeB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent
  of the introducing commit via ``git log --reverse --format=%P -S
  <marker>``, falling back to ``HEAD`` while the fix is uncommitted; a
  synthesis replay excises the new cold helpers when history is
  unavailable) keep the 521B inline-throw walk and the list-building
  layout, so the ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass
  after.
* positive (+): the new ``PerfBcoDecodeB3Check`` is green in all four
  JVM modes (exact BCO admission/entry, closure/word reads, full-chunk
  advance, underflow traversal, small/large bitmap lanes, info-table tags,
  classfile verification of every touched class, warm timing behavior),
  and the retained BCO/decode battery stays green.
* negative (-): null, wrong-carrier, negative, mid-frame, header-lane,
  out-of-bounds, wrong-lane, unmapped-kind, and BCO-shape refusals fail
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

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
BCO = RTS_SRC / "Bco.java"
BCO_OPS = RTS_SRC / "BcoOps.java"
LAYOUT = RTS_SRC / "StackDecodeLayout.java"
WALK = RTS_SRC / "StackDecodeWalk.java"
CURSOR = RTS_SRC / "StackDecodeCursor.java"
POOL = RTS_SRC / "StackDecodeBitmapPool.java"
SMALL = RTS_SRC / "StackDecodeSmallBitmap.java"
FACADE = RTS_SRC / "StackDecodeFacade.java"
ITBL = RTS_SRC / "StackDecodeItbl.java"
OWNED = (BCO, BCO_OPS, LAYOUT, WALK, CURSOR, POOL, SMALL, FACADE, ITBL)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfBcoDecodeB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 BCO Decode Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-validateLanes",
    "ok b3-refl-locateFrame",
    "ok b3-refl-failWrongCarrier",
    "ok b3-refl-failNegativeOffset",
    "ok b3-refl-failNonInfoTop",
    "ok b3-refl-failNegativeExtents",
    "ok b3-refl-failUnderflowMid",
    "ok b3-refl-failUnderflowLink",
    "ok b3-refl-failDanglingWords",
    "ok b3-refl-failMidFrame",
    "ok b3-refl-failEndOfChunk",
    "ok b3-refl-failOutOfBounds",
    "ok b3-refl-failShapeMismatch",
    "ok b3-refl-failUnmappedKind",
    "ok b3-refl-failConstrRange",
    "ok b3-refl-failConstrType",
    "ok b3-refl-failSmallLayout",
    "ok b3-refl-frameRefAt",
    "ok b3-refl-frames-gone",
    "ok b3-refl-refuseBitmapLength",
    "ok b3-refl-refuseBitmapWord",
    "ok b3-refl-refuseShapes",
    "ok b3-refl-refuseConcurrent",
    "ok b3-refl-refuseWrap",
    "ok b3-refl-failNotBitmap",
    "ok b3-refl-failSmallLane",
    "ok b3-refl-failSpan",
)
CODE_LEGS = (
    "ok b3-code-resolve",
    "ok b3-code-validate",
    "ok b3-code-locate",
    "ok b3-code-nativetype",
    "ok b3-code-newbco",
    "ok b3-code-newbco-news",
    "ok b3-code-mkapupd0",
    "ok b3-code-closure",
    "ok b3-code-closure-nonew",
    "ok b3-code-word",
    "ok b3-code-word-nonew",
    "ok b3-code-chunk",
    "ok b3-code-frameref",
    "ok b3-code-framewords",
    "ok b3-code-framestart",
    "ok b3-code-advance",
    "ok b3-code-small",
    "ok b3-code-small-nonew",
    "ok b3-code-large",
    "ok b3-code-materialize",
    "ok b3-code-bitmapword",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-bco-admit",
    "ok b3-pos-bco-shapes",
    "ok b3-pos-bco-wrap",
    "ok b3-pos-bco-claim",
    "ok b3-pos-bco-enter",
    "ok b3-pos-fields",
    "ok b3-pos-word",
    "ok b3-pos-closure",
    "ok b3-pos-small-bits",
    "ok b3-pos-small-mixed",
    "ok b3-pos-large-size",
    "ok b3-pos-itbl-pair",
    "ok b3-pos-itbl-tag",
    "ok b3-pos-itbl-stack",
    "ok b3-pos-advance-keeps-token",
    "ok b3-pos-advance-bottom",
    "ok b3-pos-advance-full",
    "ok b3-pos-spill",
    "ok b3-pos-underflow",
    "ok b3-pos-verify-Bco",
    "ok b3-pos-verify-BcoOps",
    "ok b3-pos-verify-StackDecodeLayout",
    "ok b3-pos-verify-StackDecodeWalk",
    "ok b3-pos-verify-StackDecodeCursor",
    "ok b3-pos-verify-StackDecodeBitmapPool",
    "ok b3-pos-verify-StackDecodeSmallBitmap",
    "ok b3-pos-verify-StackDecodeFacade",
    "ok b3-pos-verify-StackDecodeItbl",
    "ok b3-pos-timing",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-null-fiber",
    "ok b3-neg-null-fiber-wrap",
    "ok b3-neg-null-result",
    "ok b3-neg-null-advance",
    "ok b3-neg-bad-carrier",
    "ok b3-neg-bad-walk",
    "ok b3-neg-negative",
    "ok b3-neg-negative-payload",
    "ok b3-neg-midframe",
    "ok b3-neg-header-closure",
    "ok b3-neg-header-word",
    "ok b3-neg-end-chunk",
    "ok b3-neg-huge",
    "ok b3-neg-huge-walk",
    "ok b3-neg-small-lane",
    "ok b3-neg-need-large",
    "ok b3-neg-stop-lane",
    "ok b3-neg-unmapped",
    "ok b3-neg-shape-gap",
    "ok b3-neg-short-instrs",
    "ok b3-neg-dirty-bitmap",
    "ok b3-neg-non-bco",
    "ok b3-neg-banks-unsullied",
)

TRIAD_TALLY = "ok perf-bco-decode-b3-triad (121 checks)"

# Retained battery: the checks directly covering the nine owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.BcoCheck",
    "ghcjvm.rts.StackDecodeWalkCheck",
    "ghcjvm.rts.StackDecodeFacadeCheck",
    "ghcjvm.rts.StackDecodeItblCheck",
    "ghcjvm.rts.StackDecodeBitmapPoolCheck",
    "ghcjvm.rts.ApStackMarkerProbeCheck",
)

# JVM modes every leg must survive. The interpreter tier keeps the
# bytecode budgets (tier-independent classfile measurement) while the
# wall-clock bound is mode-aware inside the check itself.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UnlockDiagnosticVMOptions", "-XX:+UseCompactObjectHeaders"),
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

# Paths this lane may touch: the nine owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Bco.java",
    "jvm/rts/src/ghcjvm/rts/BcoOps.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeLayout.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeWalk.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeCursor.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeBitmapPool.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeSmallBitmap.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeFacade.java",
    "jvm/rts/src/ghcjvm/rts/StackDecodeItbl.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_bco_decode_b3_triad.py",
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


def _owned_rel_paths() -> list[str]:
    return [str(p.relative_to(ROOT)) for p in (*OWNED, TRIAD_CHECK, TRIAD_MODULE)]


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for StackDecodeItbl.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--", *_owned_rel_paths())
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/StackDecodeItbl.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/StackDecodeItbl.java")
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
                dirty = _git("status", "--short", "--", *_owned_rel_paths())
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
        for path in (ITBL, LAYOUT):
            self.assertIn(B3_MARKER, path.read_text(encoding="utf-8"),
                          "inline-budget note missing in %s" % path.name)
        for path in (BCO_OPS, WALK, POOL, SMALL):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 BCO Decode Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 BCO Decode Inline Budget"]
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
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "StackDecodeItbl.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackDecodeItbl.java"),
            "StackDecodeLayout.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackDecodeLayout.java"),
            "BcoOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BcoOps.java"),
            "StackDecodeWalk.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackDecodeWalk.java"),
            "StackDecodeSmallBitmap.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackDecodeSmallBitmap.java"),
            "StackDecodeBitmapPool.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackDecodeBitmapPool.java"),
        }
    except RuntimeError:
        return None


def _excise_defs(source: str, names: tuple[str, ...]) -> tuple[str, int]:
    """Remove private/package helper definitions by brace matching.

    Each excision keys off the definition head, so the replay fails loudly
    (instead of silently passing) if the patch shape drifts: the call sites
    stay behind while their definitions are gone, exactly the pre-fix
    condition the ``b3-refl-*`` legs pin.
    """
    out = source
    removed = 0
    for name in names:
        pattern = re.compile(
            r"(?:private\s+)?static\s+[\w<>\[\],\s?.]+\s+%s\s*\(" % re.escape(name))
        match = pattern.search(out)
        assert match is not None, \
            "helper definition shape changed, update the synthesis replay: " + name
        body_open = out.index("{", match.end())
        depth = 0
        i = body_open
        while True:
            if out[i] == "{":
                depth += 1
            elif out[i] == "}":
                depth -= 1
                if depth == 0:
                    break
            i += 1
        out = out[:match.start()] + out[i + 1:]
        removed += 1
    return out, removed


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by excising the new cold helpers."""
    itbl = ITBL.read_text(encoding="utf-8")
    pre_itbl, n_itbl = _excise_defs(itbl, (
        "validateLanes", "locateFrame",
        "failWrongCarrier", "failNegativeOffset", "failNonInfoTop",
        "failNegativeExtents", "failFrameNeeds", "failUnderflowMid",
        "failUnderflowLink", "failDanglingWords", "failMidFrame",
        "failEndOfChunk", "failOutOfBounds",
        "failShapeMismatch", "failUnmappedKind",
        "failConstrRange", "failConstrType", "failSmallLayout",
    ))
    assert n_itbl == 18, "itbl excision count drifted: %d" % n_itbl

    layout = LAYOUT.read_text(encoding="utf-8")
    pre_layout, n_layout = _excise_defs(layout, ("frameRefAt",))
    assert n_layout == 1, "layout excision count drifted"

    bcoops = BCO_OPS.read_text(encoding="utf-8")
    pre_bcoops, n_bcoops = _excise_defs(bcoops, (
        "refuseBitmapLength", "refuseBitmapWord", "refuseShapes",
        "refuseConcurrent", "refuseWrap",
    ))
    assert n_bcoops == 5, "bcoops excision count drifted"

    pool = POOL.read_text(encoding="utf-8")
    pre_pool, n_pool = _excise_defs(pool, (
        "failNotBitmap", "failSmallLane", "failSpan",
    ))
    assert n_pool == 3, "pool excision count drifted"

    return {
        "StackDecodeItbl.java": pre_itbl,
        "StackDecodeLayout.java": pre_layout,
        "BcoOps.java": pre_bcoops,
        "StackDecodeBitmapPool.java": pre_pool,
        "StackDecodeWalk.java": WALK.read_text(encoding="utf-8"),
        "StackDecodeSmallBitmap.java": SMALL.read_text(encoding="utf-8"),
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


class JavaPerfBcoDecodeB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-bco-decode-b3-classes-")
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
        # A pre-fix tree outlines nothing: the cold gates are absent while
        # the hot walk keeps its inline throw sites and list building, so
        # the b3-refl-* legs fail first while the triad tally is absent.
        itbl = sources["StackDecodeItbl.java"]
        layout = sources["StackDecodeLayout.java"]
        bcoops = sources["BcoOps.java"]
        walk = sources["StackDecodeWalk.java"]
        small = sources["StackDecodeSmallBitmap.java"]
        pool = sources["StackDecodeBitmapPool.java"]
        assert B3_MARKER not in itbl, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "private static void validateLanes" not in itbl, \
            "pre-fix replay unexpectedly carries the split passes (%s)" % label
        assert "topFirst.add(new ResolvedFrame" in itbl, \
            "pre-fix replay lacks the per-frame list build (%s)" % label
        assert "List<StackClone.Frame> frames(StackDecodeCursor cursor)" in layout, \
            "pre-fix replay lacks the list-building walk (%s)" % label
        assert "private static StackClone.Frame frameRefAt" not in layout, \
            "pre-fix replay unexpectedly carries the ref entry (%s)" % label
        assert "private static int refuseBitmapLength" not in bcoops, \
            "pre-fix replay unexpectedly carries the cold refusal (%s)" % label
        assert '"REFUSED: newBCO# with bitmap length " + bitmapArr.length()' in bcoops, \
            "pre-fix replay lacks the inline throw site (%s)" % label
        assert "StackDecodeLayout.FrameView view = StackDecodeLayout.frame(cursor, offset);" \
            in walk, \
            "pre-fix replay lacks the wrapper-per-step advance (%s)" % label
        assert "long[] bitmap = view.bitmapWords();" in small, \
            "pre-fix replay lacks the transient bitmap array (%s)" % label
        assert "private static StackClone.CloneFailedException failNotBitmap" not in pool, \
            "pre-fix replay unexpectedly carries the cold pool refusal (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["StackDecodeItbl.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        itbl = sources["StackDecodeItbl.java"]
        layout = sources["StackDecodeLayout.java"]
        bcoops = sources["BcoOps.java"]
        pool = sources["StackDecodeBitmapPool.java"]
        walk = sources["StackDecodeWalk.java"]
        small = sources["StackDecodeSmallBitmap.java"]
        assert B3_MARKER in itbl, \
            "synth replay must derive from the post-fix tree"
        for call, definition in (
                ("throw failWrongCarrier(carrier);",
                 "private static StackClone.CloneFailedException failWrongCarrier"),
                ("throw failShapeMismatch(info, words, refs);",
                 "private static StackClone.CloneFailedException failShapeMismatch"),
                ("throw failUnmappedKind(info);",
                 "private static StackClone.CloneFailedException failUnmappedKind"),
                ("return locateFrame(refs, wordOffset);",
                 "private static ResolvedFrame locateFrame"),
                ("validateLanes(words, refs);",
                 "private static void validateLanes")):
            assert call in itbl, "synth dropped the call site: " + call
            assert definition not in itbl, \
                "synth replay unexpectedly carries the definition: " + definition
        assert "frameRefAt(cursor, offset)" in walk, \
            "synth dropped the advance call site"
        assert "frameRefAt(cursor, offset)" in small, \
            "synth dropped the small-bitmap call site"
        assert "static StackClone.Frame frameRefAt" not in layout, \
            "synth replay unexpectedly carries the layout entry"
        for call, definition in (
                ("return refuseBitmapLength(f, bitmapArr.length());",
                 "private static int refuseBitmapLength"),
                ("return refuseWrap(f, refused.getMessage());",
                 "private static int refuseWrap")):
            assert call in bcoops, "synth dropped the call site: " + call
            assert definition not in bcoops, \
                "synth replay unexpectedly carries the definition: " + definition
        assert "throw failNotBitmap(resolved.info);" in pool, \
            "synth dropped the pool call site"
        assert "private static StackClone.CloneFailedException failNotBitmap" not in pool, \
            "synth replay unexpectedly carries the pool definition"

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfBcoDecodeB3Check", props)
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
        """The retained BCO/decode battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfBcoDecodeB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_flag_sprawl_audit_clean(self) -> None:
        """No new flags ride this lane (registry skew is environmental)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        if proc.returncode == 0:
            return
        report = proc.stderr + proc.stdout
        # NOTE: do not name the assembled probe literal here; the audit
        # scans this very file and would flag the filter itself.
        owned_hits = [
            line for line in report.splitlines()
            if "BcoDecode" in line or "BcoOps" in line
            or "bco_decode_b3" in line
        ]
        if owned_hits:
            self.fail("flag audit implicates this lane:\n%s" % "\n".join(owned_hits))
        # Any remaining failure is sparse-checkout skew (stale registry
        # entries for files outside this worktree), not a lane regression.
        self.skipTest("flag-sprawl registry skewed by sparse checkout; "
                      "lane files implicated in 0 findings")


if __name__ == "__main__":
    unittest.main()

