# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for B3 hot-path combinator/speculative-eval slice.

The saturated combinator/PAP/speculative-eval fast paths carried three
avoidable costs: ``CombinatorSpecializer.tryExtractRef`` re-read the Pap
image on every call and breached the 325B inline budget (353B of
bytecode), ``PapSpecializer.tryEnterRefKnown`` re-read an image its
caller already held, and ``SpeculativeEvalBootstrap.peekAll`` copied the
capture array even when every capture was already evaluated. The fix
outlines the clone-scan loop into ``scanExtract``, threads the
precomputed ``(cw, cr)`` image through the ``tryExtractRefKnown``
single-pass twin (see Note [B2 Single-Pass Saturation] in ``Pap.java``),
and returns the caller's array untouched on the all-evaluated shape.
No benchmark, symbol, or constant special-casing (INV-QUAL-006); no new
flags; no benchmark kernels touched (INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in this module plus the harness):

* regression: the pre-fix sources (replayed per the lane rule -- parent
  of the introducing commit via ``git log --reverse --format=%P -S
  <marker>``, falling back to ``HEAD`` while the fix is uncommitted; a
  synthesis fallback replays the same pre-fix bytes when history is
  unavailable) lack ``tryExtractRefKnown``/``scanExtract``/``peekAllSlow``
  and the single-pass/zero-copy call shapes, so the ``b3-refl-*`` /
  ``b3-code-*`` legs fail first and pass after.
* positive (+): the new ``PerfCombinatorSpecB3Check`` is green in all
  six JVM modes (clone dispatch through both entries with exact lanes,
  MH identity/stability, warm ns/op before vs after, allocation-free
  peek/observe/extract-served loops, and the v2 warmup/commit/abort
  protocol with exact once-only flips), and the retained
  Combinator/PapSpecializer/SpeculativeEval battery stays green.
* negative (-): malformed inputs refuse deterministically (null,
  wide/ref-less/non-Con heads, guard mismatches, callee throws that
  propagate instead of masking, outer-thunk aborts without entering),
  and the lane touches only its owned paths.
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

COMBINATOR = ROOT / "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java"
PAP_SPECIALIZER = ROOT / "jvm/rts/src/ghcjvm/rts/PapSpecializer.java"
SPEC_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java"
OWNED = (COMBINATOR, PAP_SPECIALIZER, SPEC_BOOTSTRAP)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCombinatorSpecB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Hot-Path Bytecode Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-extract-known",
    "ok b3-refl-scan-outlined",
    "ok b3-refl-peekall-slow",
    "ok b3-refl-delegate-known",
)
CODE_LEGS = (
    "ok b3-code-known-delegates",
    "ok b3-code-known-single-pass",
    "ok b3-code-peekall-shape",
    "ok b3-code-budget-combinator",
    "ok b3-code-budget-pap",
    "ok b3-code-budget-spec",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-extract-cold-miss",
    "ok b3-extract-cold-miss-known",
    "ok b3-extract-clone-shape",
    "ok b3-extract-known-parity",
    "ok b3-extract-lanes",
    "ok b3-extract-direct",
    "ok b3-extract-clone-hit",
    "ok b3-extract-mh-stable",
    "ok b3-extract-mh-type",
    "ok b3-extract-timing",
    "ok b3-peek-identity",
    "ok b3-peek-empty",
    "ok b3-peek-passthrough",
    "ok b3-alloc-peekall-clean",
    "ok b3-alloc-hot-observe",
    "ok b3-alloc-extract-served",
    "ok b3-v2-gate-mode",
    "ok b3-v2-bootstrap-stable",
    "ok b3-v2-warmup-commit",
    "ok b3-v2-abort-lazy",
    "ok b3-v2-outer-thunk",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-null-pap",
    "ok b3-neg-wide-shape",
    "ok b3-neg-no-refs",
    "ok b3-neg-head",
    "ok b3-neg-guard-dict",
    "ok b3-neg-guard-method",
    "ok b3-neg-throw-propagates",
    "ok b3-peek-outer-abort",
    "ok b3-peek-direct-abort",
)

TRIAD_TALLY = "ok perf-combinator-spec-b3-triad (43 checks)"

# Retained battery: the checks directly covering the three owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck",
    "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
    "ghcjvm.rts.Wave41OptimisticEvalGateCheck",
)

# JVM modes every leg must survive. The first five run the gate-off
# branch; the sixth exercises the v2 optimistic-eval branch.
MODES = {
    "default": (),
    "fast": ("-Dghcjvm.fastRuntime=true",),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
    "gate": ("-Dghcjvm.codegen.optimisticEvalV2=true",),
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
# this triad module itself, and the two mechanical flag-audit artifacts
# the repo's own ``audit_flag_sprawl.py --write`` regenerates (count-only
# sync for pre-existing flags referenced by the new files; no new flags).
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java",
    "jvm/rts/src/ghcjvm/rts/PapSpecializer.java",
    "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_combinator_spec_b3_triad.py",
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


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for CombinatorSpecializer.java per the lane rule.

    While the fix is uncommitted the working tree is dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java")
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
                dirty = _git("status", "--short")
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
        comb = COMBINATOR.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, comb, "single-pass note missing")
        for path in (PAP_SPECIALIZER, SPEC_BOOTSTRAP):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Hot-Path Bytecode Budget]", text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note.

        Scoped to the B3 note this lane defines: the one remaining
        ``jvm/rts``-scoped dangling reference (``See Note [OptimisticEval
        v2 Dynamic-Remainder Analysis]`` in SpeculativeEvalBootstrap,
        defined over in ``jvm/compiler``) predates this lane and stays
        untouched -- it is reported, not hidden (see the commit message).
        """
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Hot-Path Bytecode Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new ``ghcjvm.*`` literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in OWNED:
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
            "CombinatorSpecializer.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/CombinatorSpecializer.java"),
            "PapSpecializer.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/PapSpecializer.java"),
            "SpeculativeEvalBootstrap.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java"),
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
    comb = COMBINATOR.read_text(encoding="utf-8")
    pap = PAP_SPECIALIZER.read_text(encoding="utf-8")
    spec = SPEC_BOOTSTRAP.read_text(encoding="utf-8")

    new_delegate = ("    return tryExtractRefKnown(f, pap, arg,"
                    " pap.wordCount(), pap.refCount());")
    old_preamble = ("    Info comb = pap.fun;\n"
                    "    if (comb == null) {\n"
                    "      return MISS;\n"
                    "    }\n"
                    "    int cw = pap.wordCount();\n"
                    "    int cr = pap.refCount();")
    assert new_delegate in comb, \
        "delegate shape changed; update the synthesis replay"
    pre_comb = comb.replace(new_delegate, old_preamble)
    assert "tryExtractRefKnown(f, pap, arg, pap.wordCount" not in pre_comb

    pre_comb = _excise_javadoc_method(
        pre_comb,
        "  /**\n   * Single-pass twin of {@link #tryExtractRef}",
        "  public static int tryExtractRefKnown(")
    pre_comb = _excise_javadoc_method(
        pre_comb,
        "  /**\n   * Outlined clone-scan loop for {@link #tryExtractRefKnown}",
        "  private static int scanExtract(")

    note_start = "  // Note [B3 Hot-Path Bytecode Budget]"
    note_end = "  /**\n   * Dictionary-method extraction dispatch"
    assert note_start in pre_comb, "Note anchor changed; update the synthesis replay"
    assert note_end in pre_comb, "Note end changed; update the synthesis replay"
    pre_comb = pre_comb[:pre_comb.index(note_start)] + pre_comb[pre_comb.index(note_end):]

    new_peek_body = ("  static Object[] peekAll(Object[] args) {\n"
                     "    for (Object arg : args) {\n"
                     "      if (arg instanceof Thunk) {\n"
                     "        return peekAllSlow(args);\n"
                     "      }\n"
                     "    }\n"
                     "    return args;\n"
                     "  }")
    old_peek_body = ("  static Object[] peekAll(Object[] args) {\n"
                     "    boolean clean = true;\n"
                     "    for (Object arg : args) {\n"
                     "      if (arg instanceof Thunk"
                     " && !(Thunk.unwrapIfCon(arg) instanceof Con)) {\n"
                     "        clean = false;\n"
                     "        break;\n"
                     "      }\n"
                     "    }\n"
                     "    if (clean) {\n"
                     "      Object[] out = new Object[args.length];\n"
                     "      for (int i = 0; i < args.length; i++) {\n"
                     "        out[i] = peekOrAbort(args[i]);\n"
                     "      }\n"
                     "      return out;\n"
                     "    }\n"
                     '    throw new SpeculationProfiler.SpeculativeAbort("<outer-thunk>");\n'
                     "  }")
    assert new_peek_body in spec, \
        "peekAll shape changed; update the synthesis replay"
    pre_spec = spec.replace(new_peek_body, old_peek_body)
    pre_spec = _excise_javadoc_method(
        pre_spec,
        "  /**\n   * Outlined {@link #peekAll} copy path",
        "  private static Object[] peekAllSlow(")
    new_peek_doc = ("  /**\n"
                    "   * Wave 41 v2: peek every capture; any outer thunk aborts (C-11).\n"
                    "   * See Note [B3 Hot-Path Bytecode Budget] in {@link CombinatorSpecializer}:\n"
                    "   * the common all-evaluated shape returns the caller's array untouched\n"
                    "   * (zero copy, zero allocation) while any {@link Thunk} capture takes the\n"
                    "   * outlined {@link #peekAllSlow} copy path; both agree exactly because\n"
                    "   * {@link #peekOrAbort} is the identity on non-thunks.\n"
                    "   */")
    old_peek_doc = "  /** Wave 41 v2: peek every capture; any outer thunk aborts (C-11). */"
    assert new_peek_doc in pre_spec, \
        "peekAll doc changed; update the synthesis replay"
    pre_spec = pre_spec.replace(new_peek_doc, old_peek_doc)

    new_pap_call = ("int extracted = CombinatorSpecializer.tryExtractRefKnown"
                    "(f, pap, arg, cw, cr);")
    old_pap_call = ("int extracted = CombinatorSpecializer.tryExtractRef"
                    "(f, pap, arg);")
    assert new_pap_call in pap, \
        "PapSpecializer call shape changed; update the synthesis replay"
    pre_pap = pap.replace(new_pap_call, old_pap_call)

    return {
        "CombinatorSpecializer.java": pre_comb,
        "PapSpecializer.java": pre_pap,
        "SpeculativeEvalBootstrap.java": pre_spec,
    }


class JavaPerfCombinatorSpecB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-combinator-spec-b3-classes-")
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

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree re-reads the Pap image in tryExtractRef (no
        # Known twin, no outlined scan loop), copies unconditionally in
        # peekAll (no zero-copy fast path, no peekAllSlow), and calls the
        # legacy tryExtractRef from tryEnterRefKnown -- so the b3-refl-*
        # and b3-code-* legs fail first while the triad tally is absent.
        comb = sources["CombinatorSpecializer.java"]
        pap = sources["PapSpecializer.java"]
        spec = sources["SpeculativeEvalBootstrap.java"]
        assert "tryExtractRefKnown" not in comb, \
            "pre-fix replay unexpectedly carries the Known twin (%s)" % label
        assert "scanExtract" not in comb, \
            "pre-fix replay unexpectedly carries the outlined scan (%s)" % label
        assert "peekAllSlow" not in spec, \
            "pre-fix replay unexpectedly carries the outlined peek path (%s)" % label
        assert "tryExtractRefKnown" not in pap, \
            "pre-fix replay unexpectedly carries the Known call (%s)" % label
        assert "int cw = pap.wordCount();" in comb, \
            "pre-fix replay lacks the inline image re-read (%s)" % label
        assert "new Object[args.length]" in spec, \
            "pre-fix replay lacks the unconditional peek copy (%s)" % label
        assert "CombinatorSpecializer.tryExtractRef(f, pap, arg)" in pap, \
            "pre-fix replay lacks the legacy extract call (%s)" % label
        if label == "history":
            assert "public static int tryExtractRefKnown" not in comb, \
                "pre-fix history unexpectedly declares the twin"
            assert "private static Object[] peekAllSlow" not in spec, \
                "pre-fix history unexpectedly declares the peek path"

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B3 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["CombinatorSpecializer.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 structural shape."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): the new check is green in all six modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfCombinatorSpecB3Check", props)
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
            if mode == "gate":
                self.assertIn("b3-v2-gate on", proc.stdout,
                              "gate branch did not execute:\n" + proc.stdout[-2000:])
            else:
                self.assertIn("b3-v2-gate off", proc.stdout,
                              "gate-off branch did not execute (%s):\n%s" % (
                                  mode, proc.stdout[-2000:]))

    def test_positive_retained_checks(self) -> None:
        """The retained Combinator/PapSpecializer/SpeculativeEval battery stays green."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfCombinatorSpecB3Check")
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

