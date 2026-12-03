# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane perf-pap-apply-opt.

The saturated single-argument PAP enter paths (``Pap.enterWithWord`` /
``enterWithRef`` / ``enterWithVoid``, reached via ``ApplyFrame.run`` and the
``enterSaturated*`` / ``apply2*`` arity-1 tails) read the capture image
through virtual ``wordCount`` / ``refCount`` / ``copyWordsInto`` /
``copyRefsInto`` dispatch: one megamorphic call site per lane across the ten
sealed ``Pap`` subclasses (JFR ``job-0805``: ``Info.invokeDirectR3`` 4.52%,
``Pap.enterWithRef`` 3.39%, ``ApplyFrame.run`` 2.26%). They now read
``Apply.wordCountOf`` / ``Apply.refCountOf`` (the same sealed-``shapeTag``
``tableswitch`` the six ``Closure`` saturating arms and ``enterFromStack``
already use) and install captures through the shared ``installCaptures``
jump table, so flat shapes install from ``final`` fields with zero virtual
dispatch while the array-backed arm keeps the exact same bulk copy. See
``Note [Pap Saturated-Enter Devirtualization]`` in ``Pap.java``.

The ``Info.invokeDirectR*`` bridges were audited and deliberately kept:
each generated ``Code`` subclass overrides the ``runDirect*`` hook it needs
with a label ``tableswitch`` into its own scalar ``b<N>$direct`` method, so
monomorphic sites already inline through the virtual; the shared bridge must
stay virtual because one ``Info`` call site serves every callee class, and a
generic ``MethodHandle.invoke`` on the cached bound handle cannot beat the
guarded virtual (non-constant handles get no call-site PIC). No benchmark,
symbol, or constant special-casing anywhere (INV-QUAL-006); no benchmark
kernels touched (INV-TEST-004).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the pre-change ``Pap.java`` sources (resolved per the lane
  rule -- parent of the introducing commit via
  ``git log --reverse --format=%P -S <marker>``, falling back to ``HEAD``
  while the fix is uncommitted; a synthesis fallback replays the same
  pre-fix bytes when history is unavailable) carry all four virtual reads
  in all three enter methods, so the 12 ``pap-opt-novirtual-*`` legs fail
  first and pass after.
* positive (+): the new ``PapSaturatedEnterDevirtCheck`` is green in both
  runtime modes (exact saturated register images for every flat shape plus
  the array-backed shape, checking-fiber clearing, fuel YIELD parity,
  arity-1 over-application through the ``apply2*`` legs), and the retained
  battery (``SelfCheck``, ``Wave42PapSaturationFastpathCheck``,
  ``Wave10PapApplyCheck``, ``RtsPapApplyAuditTriadCheck``) stays green.
* negative (-): malformed inputs refuse deterministically (over-capacity
  images fault, malformed factories throw, formal-0 function values
  refuse), the lane touches only its owned paths, and no benchmark/symbol
  special-casing is introduced (INV-QUAL-006, INV-TEST-004).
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

PAP = ROOT / "jvm/rts/src/ghcjvm/rts/Pap.java"
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"
APPLY_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"
APPLY_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyFrame.java"
INFO = ROOT / "jvm/rts/src/ghcjvm/rts/Info.java"
QUEUE2 = ROOT / "jvm/rts/src/ghcjvm/rts/Queue2VoidApply.java"
THUNK_PAP_LAYOUT = ROOT / "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java"
PAP_SPECIALIZER = ROOT / "jvm/rts/src/ghcjvm/rts/PapSpecializer.java"
OWNED = (PAP, APPLY, APPLY_BOOTSTRAP, APPLY_FRAME, INFO, QUEUE2,
         THUNK_PAP_LAYOUT, PAP_SPECIALIZER)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PapSaturatedEnterDevirtCheck.java"
SELF_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SelfCheck.java"
RETAINED_CHECKS = (
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave42PapSaturationFastpathCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave10PapApplyCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/RtsPapApplyAuditTriadCheck.java",
)

# New-state marker introduced by the devirtualization; the commit that
# changes its occurrence count is the fix commit.
DEVIRT_MARKER = "Note [Pap Saturated-Enter Devirtualization]"

# The 12 regression legs: every virtual lane reader x every enter method.
NOVIRTUAL_LEGS = tuple(
    "ok pap-opt-novirtual-%s-%s" % (method, reader)
    for method in ("enterWithWord", "enterWithRef", "enterWithVoid")
    for reader in ("wordCount", "refCount", "copyWordsInto", "copyRefsInto"))

TRIAD_TALLY = "ok rts-pap-apply-opt-triad (37 checks)"

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Paths this lane may touch: the eight owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Pap.java",
    "jvm/rts/src/ghcjvm/rts/PapSpecializer.java",
    "jvm/rts/src/ghcjvm/rts/Apply.java",
    "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
    "jvm/rts/src/ghcjvm/rts/Info.java",
    "jvm/rts/src/ghcjvm/rts/Queue2VoidApply.java",
    "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java",
    "jvm/rts/test/",
    "tests/bench/test_rts_pap_apply_opt_triad.py",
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
    """Resolve the pre-fix base for Pap.java per the lane rule.

    While the fix is uncommitted the working tree is dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``DEVIRT_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--", "jvm/rts/src/ghcjvm/rts/Pap.java")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", DEVIRT_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/Pap.java")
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
        """All owned subjects, checks, and harnesses are in place."""
        for path in (*OWNED, TRIAD_CHECK, SELF_CHECK, *RETAINED_CHECKS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", DEVIRT_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/Pap.java")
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
                # Word-boundary match: short workload ids such as `tak`
                # must not match unrelated identifiers (`stack`, `taken`).
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        pap = PAP.read_text(encoding="utf-8")
        self.assertIn(DEVIRT_MARKER, pap, "devirtualization note missing")
        self.assertEqual(pap.count(DEVIRT_MARKER), 4,
                         "expected 1 definition + 3 canonical references")
        self.assertNotIn("see Note [Pap Saturated-Enter Devirtualization]", pap,
                         "lowercase `see Note` present")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings in the owned files."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names]
        self.assertEqual(own, [], "owned-file note findings: %r" % (own,))


def _build(classes: Path, extra_sources: tuple = ()) -> None:
    """Strict-javac the whole RTS test tree against the RTS sources.

    The full tree (not just the triad check) is compiled so package-mate
    references (e.g. ``SelfCheck`` -> sibling checks) resolve exactly as
    the repo's own ``rts-test-build`` does; the tree is strict-clean.
    """
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    sources = sorted(
        str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")) + list(extra_sources)
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *sources],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props, "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


GRANT = ("-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.fastRuntime=true")

TRIAD_CHECK_MAIN = "ghcjvm.rts.PapSaturatedEnterDevirtCheck"
RETAINED_MAINS = (
    "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
    "ghcjvm.rts.Wave10PapApplyCheck",
    "ghcjvm.rts.RtsPapApplyAuditTriadCheck",
)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix Pap.java bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {"Pap.java": _show(base, "jvm/rts/src/ghcjvm/rts/Pap.java")}
    except RuntimeError:
        return None


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes when history is unavailable."""
    pap = PAP.read_text(encoding="utf-8")
    fixed_word = ("    int nw = Apply.wordCountOf(pap);\n"
                  "    int rLen = Apply.refCountOf(pap);")
    pre_word = ("    int nw = pap.wordCount();\n"
                "    int rLen = pap.refCount();")
    assert fixed_word in pap, "enter-word shape changed; update the synthesis replay"
    fixed_ref = ("    int wLen = Apply.wordCountOf(pap);\n"
                 "    int nr = Apply.refCountOf(pap);")
    pre_ref = ("    int wLen = pap.wordCount();\n"
               "    int nr = pap.refCount();")
    assert fixed_ref in pap, "enter-ref shape changed; update the synthesis replay"
    fixed_void = ("    int wLen = Apply.wordCountOf(pap);\n"
                  "    int rLen = Apply.refCountOf(pap);")
    pre_void = ("    int wLen = pap.wordCount();\n"
                "    int rLen = pap.refCount();")
    assert fixed_void in pap, "enter-void shape changed; update the synthesis replay"
    pre = pap.replace(fixed_word, pre_word).replace(
        fixed_ref, pre_ref).replace(fixed_void, pre_void)
    # Restore the exact pre-fix installs: the word/ref arms copied each
    # lane virtually around the new-argument store; the void arm copied
    # both lanes virtually. The See Note comments go with the new state.
    pre = pre.replace(
        "    pap.installCaptures(f);\n    f.w[nw] = w;",
        "    pap.copyWordsInto(f.w, 0);\n    f.w[nw] = w;\n    pap.copyRefsInto(f.r, 0);")
    pre = pre.replace(
        "    pap.installCaptures(f);\n    f.r[nr] = arg;",
        "    pap.copyWordsInto(f.w, 0);\n    pap.copyRefsInto(f.r, 0);\n    f.r[nr] = arg;")
    pre = pre.replace(
        "    pap.installCaptures(f);\n"
        "    if (FAST_RUNTIME && !f.checking) {\n      if (rLen == 0) {",
        "    pap.copyWordsInto(f.w, 0);\n    pap.copyRefsInto(f.r, 0);\n"
        "    if (FAST_RUNTIME && !f.checking) {\n      if (rLen == 0) {")
    pre = pre.replace(
        "    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag\n"
        "    // counts plus the shared installCaptures jump table, no virtual dispatch.\n",
        "")
    # The pre-existing enterFromStack install stays (it predates the fix);
    # assert only that the three saturated-enter installs were restored.
    assert pre.count("pap.copyWordsInto(f.w, 0);") >= 3, \
        "synthesis did not restore the pre-fix virtual installs"
    assert "pap.installCaptures(f);\n    f.w[nw] = w;" not in pre, \
        "synthesis left the new-state word install"
    assert "pap.installCaptures(f);\n    f.r[nr] = arg;" not in pre, \
        "synthesis left the new-state ref install"
    # The Note definition comment may remain: it is documentation only and
    # does not affect the bytecode the regression legs inspect.
    return {"Pap.java": pre}


def _build_prefix(tmp: Path, sources: dict[str, str]) -> Path:
    """Compile the triad check against pre-fix overlay sources."""
    overlay = tmp / "overlay-src" / "ghcjvm" / "rts"
    overlay.mkdir(parents=True)
    for name, text in sources.items():
        (overlay / name).write_text(text, encoding="utf-8")
    classes = tmp / "prefix-classes"
    classes.mkdir()
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    build = subprocess.run(
        [javac, "--release", "25", "-d", str(classes),
         "--source-path",
         "%s%s%s" % (overlay.parent.parent, ":",
                      ROOT / "jvm/rts/src"),
         str(TRIAD_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "prefix javac failed:\n" + build.stderr[-4000:]
    return classes


class JavaPapApplyOptTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="pap-apply-opt-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        _build(cls.classes)

    # -- regression: pre-fix sources fail the devirtualization legs --------

    def _assert_prefix_fails(self, sources: dict[str, str], label: str) -> None:
        tmp = Path(self._tmp.name) / label
        tmp.mkdir(exist_ok=True)
        prefix_classes = _build_prefix(tmp, sources)
        proc = _run(prefix_classes, TRIAD_CHECK_MAIN)
        self.assertNotEqual(
            proc.returncode, 0,
            "pre-fix sources unexpectedly pass (%s):\n%s" % (
                label, proc.stdout[-4000:]))
        for leg in NOVIRTUAL_LEGS:
            neg = leg.replace("ok pap-opt-", "FAIL pap-opt-")
            self.assertIn(neg, proc.stdout,
                          "pre-fix run lacks failing leg %s (%s):\n%s" % (
                              neg, label, proc.stdout[-4000:]))

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources fail the devirtualization legs."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if DEVIRT_MARKER in sources["Pap.java"]:
            self.skipTest("base already carries the devirtualization")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes fail the devirtualization legs."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): valid behavior passes end to end ---------------------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in both runtime modes."""
        for props in ((), GRANT):
            proc = _run(self.classes, TRIAD_CHECK_MAIN, props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally:\n" + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed:\n" + proc.stdout[-4000:])

    def test_positive_retained_checks(self) -> None:
        """The retained PAP/apply battery stays green in both modes."""
        for main in RETAINED_MAINS:
            for props in ((), GRANT):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (
                                     main, proc.stdout[-4000:]))

    def test_positive_self_check(self) -> None:
        """SelfCheck stays green."""
        proc = _run(self.classes, "ghcjvm.rts.SelfCheck")
        self.assertEqual(proc.returncode, 0,
                         "SelfCheck failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code -----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = _run(self.classes, TRIAD_CHECK_MAIN)
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in ("ok pap-opt-neg-enter-word-overflow",
                    "ok pap-opt-neg-enter-ref-overflow",
                    "ok pap-opt-neg-enter-void-overflow",
                    "ok pap-opt-neg-applyword-saturated-kind",
                    "ok pap-opt-neg-applyword-saturated-idempotent",
                    "ok pap-opt-neg-offunction-formal0",
                    "ok pap-opt-neg-unsafeSharing-arity0",
                    "ok pap-opt-neg-ofN-null-words",
                    "ok pap-opt-neg-ofN-reps-mismatch",
                    "ok pap-opt-nullslot-ref-parity"):
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)


if __name__ == "__main__":
    unittest.main()
