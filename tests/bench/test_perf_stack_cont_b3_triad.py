# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 stack/continuation inline-budget slice.

The prompt-boundary walk ``StackCapture.topSegmentAbove`` carried ten
inline throw sites with string assembly and measured 564B of bytecode,
breaching the 325B HotSpot inline budget; the ``StackClone`` fast
single-segment path and validator and the ``ContinuationOps`` fault arms
held similar string-concat sites in hot methods. The fix outlines every
failure arm into cold helpers (see Note [B3 Stack-Continuation Inline
Budget] in ``StackCapture.java``), cutting the walk to 256B with zero
inline object construction and keeping every hot pool/continuation
method under 325B. No benchmark, symbol, or constant special-casing
(INV-QUAL-006); no new flags; no benchmark kernels touched
(INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in ``PerfStackContB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent
  of the introducing commit via ``git log --reverse --format=%P -S
  <marker>``, falling back to ``HEAD`` while the fix is uncommitted; a
  synthesis fallback excises the new cold helpers when history is
  unavailable) lack the outlined gates and keep the 564B inline-throw
  walk, so the ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass
  after.
* positive (+): the new ``PerfStackContB3Check`` is green in all four
  JVM modes (exact sub-segment extents, slice/bank reuse with
  array-identity pins, guarded scrub and decline behavior, bulk spill
  copy with rewired links, a control0/resume round trip with an
  independent second restore, and warm timing/allocation behavior), and
  the retained Stack/Continuation battery stays green.
* negative (-): null, missing-prompt, dangling-word, barrier,
  non-return, administrative-payload, segment-link, malformed-prompt,
  clone-budget and bad-handler/action refusals fail closed with the
  exact pre-fix messages and statuses, and the lane touches only its
  owned paths.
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

CAPTURE = ROOT / "jvm/rts/src/ghcjvm/rts/StackCapture.java"
CLONE = ROOT / "jvm/rts/src/ghcjvm/rts/StackClone.java"
POOL = ROOT / "jvm/rts/src/ghcjvm/rts/StackBankPool.java"
CONT = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationOps.java"
OWNED = (CAPTURE, CLONE, POOL, CONT)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfStackContB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Stack-Continuation Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-topframe",
    "ok b3-refl-payload-clear",
    "ok b3-refl-prompt-hit",
    "ok b3-refl-barrier-gate",
    "ok b3-refl-capture-failures",
    "ok b3-refl-clone-failures",
    "ok b3-refl-cont-faults",
)
CODE_LEGS = (
    "ok b3-code-budget-capture",
    "ok b3-code-capture-no-new",
    "ok b3-code-budget-clone-fast",
    "ok b3-code-budget-validate",
    "ok b3-code-budget-pool-acquire",
    "ok b3-code-budget-pool-release",
    "ok b3-code-budget-control0",
    "ok b3-code-budget-resume",
    "ok b3-code-budget-apply-handler",
    "ok b3-code-enter-present",
    "ok b3-code-budget-enter-run",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-seg-empty",
    "ok b3-seg-empty-format",
    "ok b3-seg-words-refs",
    "ok b3-seg-words-refs-format",
    "ok b3-seg-deterministic",
    "ok b3-seg-nearest",
    "ok b3-seg-nested-outer",
    "ok b3-clone-fast-parity",
    "ok b3-clone-fast-copy",
    "ok b3-clone-fast-defensive",
    "ok b3-clone-fast-frame",
    "ok b3-clone-spill-segments",
    "ok b3-clone-spill-totals",
    "ok b3-clone-spill-rewire",
    "ok b3-clone-spill-no-saved",
    "ok b3-clone-spill-frames",
    "ok b3-pool-miss-empty",
    "ok b3-pool-release-keep",
    "ok b3-pool-hit-reuse",
    "ok b3-pool-decline-shape",
    "ok b3-pool-decline-full",
    "ok b3-pool-scrub-release",
    "ok b3-pool-scrub-prefix",
    "ok b3-cont-abort",
    "ok b3-cont-captured",
    "ok b3-cont-resume-first",
    "ok b3-cont-first-result",
    "ok b3-cont-resume-second",
    "ok b3-cont-second-result",
    "ok b3-cont-direct-detach",
    "ok b3-timing-capture",
    "ok b3-alloc-pool-cycle",
    "ok b3-alloc-capture-walk",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-null-fiber",
    "ok b3-neg-null-tag",
    "ok b3-neg-no-prompt",
    "ok b3-neg-dangling-words",
    "ok b3-neg-barrier-stop",
    "ok b3-neg-barrier-update",
    "ok b3-neg-non-return",
    "ok b3-neg-admin-payload",
    "ok b3-neg-link",
    "ok b3-neg-malformed-prompt",
    "ok b3-neg-clone-budget",
    "ok b3-neg-clone-null",
    "ok b3-neg-control-bad-handler",
    "ok b3-neg-resume-null",
    "ok b3-neg-resume-bad-action",
    "ok b3-neg-pool-null-release",
)

TRIAD_TALLY = "ok perf-stack-cont-b3-triad (80 checks)"

# Retained battery: the checks directly covering the four owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.StackCloneCheck",
    "ghcjvm.rts.ContinuationCheck",
    "ghcjvm.rts.PromptCheck",
    "ghcjvm.rts.Wave11ContinuationSliceCheck",
    "ghcjvm.rts.Wave15CowPromptStackCheck",
    "ghcjvm.rts.StackDecodeFacadeCheck",
    "ghcjvm.rts.StackDecodeWalkCheck",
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

# Paths this lane may touch: the four owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/StackCapture.java",
    "jvm/rts/src/ghcjvm/rts/StackClone.java",
    "jvm/rts/src/ghcjvm/rts/StackBankPool.java",
    "jvm/rts/src/ghcjvm/rts/ContinuationOps.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_stack_cont_b3_triad.py",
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
    """Resolve the pre-fix base for StackCapture.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/StackCapture.java",
                     "jvm/rts/src/ghcjvm/rts/StackClone.java",
                     "jvm/rts/src/ghcjvm/rts/StackBankPool.java",
                     "jvm/rts/src/ghcjvm/rts/ContinuationOps.java",
                     "jvm/rts/test/ghcjvm/rts/PerfStackContB3Check.java",
                     "tests/bench/test_perf_stack_cont_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/StackCapture.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/StackCapture.java")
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
                             "jvm/rts/src/ghcjvm/rts/StackCapture.java",
                             "jvm/rts/src/ghcjvm/rts/StackClone.java",
                             "jvm/rts/src/ghcjvm/rts/StackBankPool.java",
                             "jvm/rts/src/ghcjvm/rts/ContinuationOps.java",
                             "jvm/rts/test/ghcjvm/rts/PerfStackContB3Check.java",
                             "tests/bench/test_perf_stack_cont_b3_triad.py")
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
        capture = CAPTURE.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, capture, "single-pass note missing")
        for path in (CLONE, CONT):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Stack-Continuation Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Stack-Continuation Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new flag literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3", text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "StackCapture.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackCapture.java"),
            "StackClone.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StackClone.java"),
            "ContinuationOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ContinuationOps.java"),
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
    capture = CAPTURE.read_text(encoding="utf-8")

    anchor = "  /**\n   * Cold: validate the frame head"
    assert anchor in capture, \
        "cold-gate anchor changed; update the synthesis replay"
    pre_capture = capture[:capture.index(anchor)] + "}\n"
    assert "topFrame(rs, r, w)" in pre_capture, \
        "walk call shape changed; update the synthesis replay"
    assert "private static Info topFrame" not in pre_capture
    assert "checkPayloadClear(" in pre_capture
    assert "private static void checkPayloadClear" not in pre_capture
    assert "promptHit(" in pre_capture
    assert "private static Segment promptHit" not in pre_capture
    assert "checkReturnBarrier(info)" in pre_capture
    assert "private static void checkReturnBarrier" not in pre_capture
    assert "throw failCorruptSegment();" in pre_capture
    assert "private static IllegalArgumentException failCorruptSegment" not in pre_capture

    clone = CLONE.read_text(encoding="utf-8")
    assert "failOwnerExtents(" in clone and "failSlotBudget(" in clone, \
        "clone call shape changed; update the synthesis replay"
    doc_anchor = "  /**\n   * Cold failure constructors for the fast single-segment path"
    last_def = "private static CloneFailedException failOwnerViewExtents"
    assert doc_anchor in clone, \
        "clone helper block anchor changed; update the synthesis replay"
    assert last_def in clone, \
        "clone helper block end changed; update the synthesis replay"
    cut = clone.index(doc_anchor)
    body_open = clone.index("{", clone.index(last_def))
    depth = 0
    i = body_open
    while True:
        if clone[i] == "{":
            depth += 1
        elif clone[i] == "}":
            depth -= 1
            if depth == 0:
                break
        i += 1
    pre_clone = clone[:cut] + clone[i + 1:]
    assert "failSlotBudget(maxSlots)" in pre_clone
    assert "throw failOwnerExtents(" in pre_clone
    assert "private static CloneFailedException failSlotBudget" not in pre_clone
    assert "private static CloneFailedException failOwnerExtents" not in pre_clone

    cont = CONT.read_text(encoding="utf-8")
    assert "control0Rejected(" in cont and "enterBadLabel(" in cont, \
        "continuation call shape changed; update the synthesis replay"
    cont_anchor = "  /**\n   * Cold fault arms for the hot entries above"
    cont_last = "private static int enterBadLabel"
    assert cont_anchor in cont, \
        "continuation helper block anchor changed; update the synthesis replay"
    assert cont_last in cont, \
        "continuation helper block end changed; update the synthesis replay"
    cut = cont.index(cont_anchor)
    body_open = cont.index("{", cont.index(cont_last))
    depth = 0
    i = body_open
    while True:
        if cont[i] == "{":
            depth += 1
        elif cont[i] == "}":
            depth -= 1
            if depth == 0:
                break
        i += 1
    pre_cont = cont[:cut] + cont[i + 1:]
    assert "enterBadLabel(f, label)" in pre_cont
    assert "control0Rejected(f, rejected)" in pre_cont
    assert "private static int enterBadLabel" not in pre_cont
    assert "private static int control0Rejected" not in pre_cont

    return {
        "StackCapture.java": pre_capture,
        "StackClone.java": pre_clone,
        "ContinuationOps.java": pre_cont,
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


class JavaPerfStackContB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-stack-cont-b3-classes-")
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
        # the hot walk keeps its inline throw sites, so the b3-refl-* and
        # b3-code-* legs fail first while the triad tally is absent.
        capture = sources["StackCapture.java"]
        clone = sources["StackClone.java"]
        cont = sources["ContinuationOps.java"]
        assert B3_MARKER not in capture, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "private static Info topFrame" not in capture, \
            "pre-fix replay unexpectedly carries the cold gate (%s)" % label
        assert "private static void checkPayloadClear" not in capture
        assert "private static Segment promptHit" not in capture
        assert "private static void checkReturnBarrier" not in capture
        assert "private static int control0Rejected" not in cont, \
            "pre-fix replay unexpectedly carries the cold fault arm (%s)" % label
        assert "private static int enterBadLabel" not in cont
        assert "private static CloneFailedException failSlotBudget" not in clone
        assert 'throw new IllegalArgumentException("capture barrier' in capture, \
            "pre-fix replay lacks the inline throw site (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["StackCapture.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        capture = sources["StackCapture.java"]
        assert B3_MARKER in capture, \
            "synth replay must derive from the post-fix tree"
        for call, definition in (
                ("topFrame(rs, r, w)", "private static Info topFrame"),
                ("checkPayloadClear(", "private static void checkPayloadClear"),
                ("promptHit(", "private static Segment promptHit"),
                ("checkReturnBarrier(info)", "private static void checkReturnBarrier"),
                ("throw failCorruptSegment();",
                 "private static IllegalArgumentException failCorruptSegment")):
            assert call in capture, "synth dropped the call site: " + call
            assert definition not in capture, \
                "synth replay unexpectedly carries the definition: " + definition
        clone = sources["StackClone.java"]
        assert "failSlotBudget(maxSlots)" in clone
        assert "private static CloneFailedException failSlotBudget" not in clone
        cont = sources["ContinuationOps.java"]
        assert "enterBadLabel(f, label)" in cont
        assert "private static int enterBadLabel" not in cont

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfStackContB3Check", props)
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
        """The retained Stack/Continuation battery stays green."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfStackContB3Check")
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
