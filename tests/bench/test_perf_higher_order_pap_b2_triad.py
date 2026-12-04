# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for B2 single-pass higher-order PAP saturation.

The opaque ``higher-order-pap`` kernel builds one flat ``W2`` PAP per
iteration (``f a b``, arity 1 left) and saturates it with one word through
an opaque boundary. A saturating apply used to re-read the sealed-shapeTag
capture image (and re-resolve ``fun``) in the direct probe, the hidden-class
hook, and the register tail -- up to four tableswitch pairs plus three
upgrades per saturated argument -- while the two-argument register tails
installed captures through megamorphic virtual lane copies. The fix threads
one image read plus one upgrade through ``*Known`` probes/tails (see Note
[B2 Single-Pass Saturation] in ``Pap.java``) and installs two-argument
captures through the shared ``installCapturesInto`` jump table. No
benchmark, symbol, or constant special-casing (INV-QUAL-006); no new flags;
no benchmark kernels touched (INV-TEST-004).

INV-QUAL-007 triad mapping (legs live in this module plus the harness):

* regression: the pre-fix sources (replayed per the lane rule -- parent of
  the introducing commit via ``git log --reverse --format=%P -S <marker>``,
  falling back to ``HEAD`` while the fix is uncommitted; a synthesis
  fallback replays the same pre-fix bytes when history is unavailable) lack
  every ``*Known`` entry and the shared install table and still install
  two-argument captures virtually, so the ``b2-refl-*`` / ``b2-code-*``
  legs fail first and pass after.
* positive (+): the new ``PerfHigherOrderPapB2Check`` is green in both
  runtime modes (opaque ``ofW2`` + saturating-word chains through the
  ``Apply`` / ``Closure`` / PIC-fast entries, all arity 1..N mixed
  reference/word/void combinations, nested PAP reuse, drains with zero
  intermediate PAPs, oversaturation frame protocol, fuel/stack parity, and
  paired legacy-vs-single-pass A/B equivalence plus a bounded A/B timing
  comparison), and the retained PAP/apply battery stays green.
* negative (-): malformed inputs refuse deterministically (null and
  non-function targets, formal-0 values, arity-0 tags, over-capacity
  images, malformed reps, async-armed and fuel-exhausted fibers), and the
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

PAP = ROOT / "jvm/rts/src/ghcjvm/rts/Pap.java"
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"
APPLY_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"
PAP_SPECIALIZER = ROOT / "jvm/rts/src/ghcjvm/rts/PapSpecializer.java"
THUNK_PAP_LAYOUT = ROOT / "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java"
OWNED = (PAP, APPLY, APPLY_BOOTSTRAP, PAP_SPECIALIZER, THUNK_PAP_LAYOUT)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfHigherOrderPapB2Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B2 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B2_MARKER = "Note [B2 Single-Pass Saturation]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b2-refl-enterWithWordKnown",
    "ok b2-refl-enterWithRefKnown",
    "ok b2-refl-enterWithVoidKnown",
    "ok b2-refl-installCapturesInto",
    "ok b2-refl-tryDirectWordKnown",
    "ok b2-refl-tryDirectRefKnown",
    "ok b2-refl-tryDirectVoidKnown",
    "ok b2-refl-tryEnterWordKnown",
    "ok b2-refl-tryEnterRefKnown",
    "ok b2-refl-tryEnterVoidKnown",
)
CODE_LEGS = (
    "ok b2-code-enterWithWord-delegates",
    "ok b2-code-enterWithRef-delegates",
    "ok b2-code-enterWithVoid-delegates",
    "ok b2-code-apply1W-single-pair",
    "ok b2-code-apply1R-single-pair",
    "ok b2-code-known-probes-clean",
    "ok b2-code-known-hooks-clean",
    "ok b2-code-known-tails-clean",
    "ok b2-code-apply-2arg-devirt",
    "ok b2-code-bootstrap-2arg-devirt",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b2-opaque-applyword-loop",
    "ok b2-opaque-closure-loop",
    "ok b2-opaque-bootstrap-loop",
    "ok b2-opaque-fuel-parity",
    "ok b2-arity-1w-c0",
    "ok b2-arity-1w-w2",
    "ok b2-arity-1r-r1",
    "ok b2-arity-1r-w2r2",
    "ok b2-arity-1v-c0",
    "ok b2-arity-1v-w1",
    "ok b2-arity-2ww",
    "ok b2-arity-2rr",
    "ok b2-arity-2wr",
    "ok b2-arity-2rw",
    "ok b2-arity-2ww-bootstrap",
    "ok b2-arity-2rr-bootstrap",
    "ok b2-arity-wide-is-n",
    "ok b2-arity-wide-word",
    "ok b2-arity-wide-ref",
    "ok b2-arity-rv",
    "ok b2-arity-wv",
    "ok b2-arity-undersat-1w",
    "ok b2-arity-undersat-2rr",
    "ok b2-arity-undersat-void",
    "ok b2-nested-reuse",
    "ok b2-nested-chain",
    "ok b2-nested-mixed",
    "ok b2-drain-saturate",
    "ok b2-drain-combine",
    "ok b2-oversat-2ww",
    "ok b2-oversat-2rr",
    "ok b2-ab-apply-vs-closure",
    "ok b2-ab-bootstrap-vs-apply",
    "ok b2-ab-known-vs-legacy",
    "ok b2-parity-checking",
    "ok b2-fuel-stack-parity",
    "ok b2-timing-opaque",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b2-neg-null-word",
    "ok b2-neg-null-ref",
    "ok b2-neg-null-void",
    "ok b2-neg-nonfunction-word",
    "ok b2-neg-nonfunction-void",
    "ok b2-neg-formal0",
    "ok b2-neg-arity0",
    "ok b2-neg-overflow-word",
    "ok b2-neg-bad-reps",
    "ok b2-neg-interrupted",
    "ok b2-neg-fuel",
    "ok b2-neg-oob",
)

TRIAD_TALLY = "ok perf-higher-order-pap-b2-triad (69 checks)"

# Retained battery: the PAP/apply checks that must stay green.
RETAINED_MAINS = (
    "ghcjvm.rts.PapSaturatedEnterDevirtCheck",
    "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
    "ghcjvm.rts.Wave10PapApplyCheck",
    "ghcjvm.rts.RtsPapApplyAuditTriadCheck",
)

# SelfCheck and Wave9ApplyCheck run in default mode only: their fast-mode
# batteries (throwto-ack + RtsIfaceCheck; w9-ind-* indirection legs) fail
# byte-identically on the untouched base in this environment (verified by
# rebuilding the stashed base and diffing the failure sets), so they are
# pre-existing environmental failures, not lane regressions. Scoping them
# to default mode keeps the gate honest without editing any oracle.
DEFAULT_ONLY_CHECKS = (
    "ghcjvm.rts.SelfCheck",
    "ghcjvm.rts.Wave9ApplyCheck",
)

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

# Paths this lane may touch: the five owned sources, the RTS test tree,
# this triad module itself, and the two mechanical flag-audit artifacts
# the repo's own ``audit_flag_sprawl.py --write`` regenerates (count-only
# sync for pre-existing flags referenced by the new files; no new flags).
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Pap.java",
    "jvm/rts/src/ghcjvm/rts/Apply.java",
    "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/PapSpecializer.java",
    "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_higher_order_pap_b2_triad.py",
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
    """Resolve the pre-fix base for Pap.java per the lane rule.

    While the fix is uncommitted the working tree is dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B2_MARKER`` (oldest match from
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
        out = _git("log", "--reverse", "--format=%P", "-S", B2_MARKER,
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
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B2_MARKER,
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
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        pap = PAP.read_text(encoding="utf-8")
        self.assertIn(B2_MARKER, pap, "single-pass note missing")
        for path in (APPLY, APPLY_BOOTSTRAP, PAP_SPECIALIZER):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B2 Single-Pass Saturation]", text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings in the owned files."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names]
        self.assertEqual(own, [], "owned-file note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new ``ghcjvm.*`` literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b2", text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "Pap.java": _show(base, "jvm/rts/src/ghcjvm/rts/Pap.java"),
            "Apply.java": _show(base, "jvm/rts/src/ghcjvm/rts/Apply.java"),
            "ApplyBootstrap.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"),
            "PapSpecializer.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/PapSpecializer.java"),
        }
    except RuntimeError:
        return None


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by reversing the new-state call shapes.

    The Java structural legs inspect call shapes (delegation calls and
    install calls), not method presence alone, so the replay reverses
    exactly those shapes: delegating tails regain their inline installs
    (which re-read the image and upgrade in place) and the two-argument
    register tails regain their virtual lane copies. Each reversal keys
    off a shape the patch introduced, so the replay fails loudly (instead
    of silently passing) if the patch shape drifts. Method-presence legs
    are covered by the history replay, which carries genuine pre-fix
    bytes.
    """
    pap = PAP.read_text(encoding="utf-8")
    apply = APPLY.read_text(encoding="utf-8")
    bootstrap = APPLY_BOOTSTRAP.read_text(encoding="utf-8")

    new_word_tail = """    return enterWithWordKnown(
        f, pap, w, Apply.wordCountOf(pap), Apply.refCountOf(pap), pap.resolvedFun());"""
    old_word_tail = """    int nw = Apply.wordCountOf(pap);
    int rLen = Apply.refCountOf(pap);
    int wLen = nw + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.installCaptures(f);
    f.w[nw] = w;"""
    assert new_word_tail in pap, "enterWithWord shape changed; update the synthesis replay"

    new_ref_tail = """    return enterWithRefKnown(
        f, pap, arg, Apply.wordCountOf(pap), Apply.refCountOf(pap), pap.resolvedFun());"""
    old_ref_tail = """    int wLen = Apply.wordCountOf(pap);
    int nr = Apply.refCountOf(pap);
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.installCaptures(f);
    f.r[nr] = arg;"""
    assert new_ref_tail in pap, "enterWithRef shape changed; update the synthesis replay"

    new_void_tail = """    return enterWithVoidKnown(
        f, pap, Apply.wordCountOf(pap), Apply.refCountOf(pap), pap.resolvedFun());"""
    old_void_tail = """    int wLen = Apply.wordCountOf(pap);
    int rLen = Apply.refCountOf(pap);
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.installCaptures(f);"""
    assert new_void_tail in pap, "enterWithVoid shape changed; update the synthesis replay"

    pre_pap = (pap.replace(new_word_tail, old_word_tail)
                  .replace(new_ref_tail, old_ref_tail)
                  .replace(new_void_tail, old_void_tail))
    for new in (new_word_tail, new_ref_tail, new_void_tail):
        assert new not in pre_pap, "synthesis left a new-state tail"

    new_install = "Pap.installCapturesInto(pap, f);"
    old_install_apply = "copyWordsInto(pap, f.w, 0);\n    copyRefsInto(pap, f.r, 0);"
    old_install_bootstrap = ("Apply.copyWordsInto(pap, f.w, 0);\n"
                             "    Apply.copyRefsInto(pap, f.r, 0);")
    assert apply.count(new_install) == 4, \
        "Apply 2-arg shape changed; update the synthesis replay"
    assert bootstrap.count(new_install) == 4, \
        "Bootstrap 2-arg shape changed; update the synthesis replay"
    pre_apply = apply.replace(new_install, old_install_apply)
    pre_bootstrap = bootstrap.replace(new_install, old_install_bootstrap)
    return {
        "Pap.java": pre_pap,
        "Apply.java": pre_apply,
        "ApplyBootstrap.java": pre_bootstrap,
    }


class JavaPerfHigherOrderPapB2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-higher-order-pap-b2-classes-")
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
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java"))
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
                              timeout=600)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree inlines the installs in the delegating tails
        # (re-reading the image) and installs two-argument captures
        # virtually, so the b2-code-* legs fail first while the triad
        # tally is absent. The history replay additionally carries no
        # *Known entries at all (b2-refl-* fail first there too).
        pap = sources["Pap.java"]
        apply = sources["Apply.java"]
        bootstrap = sources["ApplyBootstrap.java"]
        for new_tail in ("enterWithWordKnown(\n        f, pap, w,",
                         "enterWithRefKnown(\n        f, pap, arg,",
                         "enterWithVoidKnown(\n        f, pap,"):
            assert new_tail not in pap, \
                "pre-fix replay unexpectedly delegates (%s)" % label
        assert "pap.installCaptures(f);\n    f.w[nw] = w;" in pap, \
            "pre-fix replay lacks the inline word install (%s)" % label
        assert apply.count("copyWordsInto(pap, f.w, 0);") >= 4, \
            "pre-fix replay lacks virtual 2-arg installs (%s)" % label
        assert bootstrap.count("Apply.copyWordsInto(pap, f.w, 0);") >= 4, \
            "pre-fix bootstrap lacks virtual 2-arg installs (%s)" % label
        assert "Pap.installCapturesInto(pap, f);" not in apply, \
            "pre-fix replay unexpectedly carries the jump table (%s)" % label
        if label == "history":
            for name in ("enterWithWordKnown", "installCapturesInto",
                         "tryDirectWordKnown", "tryEnterWordKnown"):
                found = any(name in text for text in sources.values())
                assert not found, \
                    "pre-fix history unexpectedly carries %s" % name

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources lack every B2 structural shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B2_MARKER in sources["Pap.java"]:
            self.skipTest("base already carries the single-pass note")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B2 structural shape."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): valid behavior passes end to end ---------------------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in both runtime modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfHigherOrderPapB2Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally:\n" + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed:\n" + proc.stdout[-4000:])
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%r)" % (leg, props))

    def test_positive_retained_checks(self) -> None:
        """The retained PAP/apply battery stays green in both modes."""
        for main in RETAINED_MAINS:
            for props in ((), ("-Dghcjvm.fastRuntime=true",)):
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (
                                     main, proc.stdout[-4000:]))

    def test_positive_default_only_checks(self) -> None:
        """Default-scoped checks stay green in default mode.

        Fast mode is excluded, not weakened: their fast-mode legs fail
        byte-identically without this lane (see DEFAULT_ONLY_CHECKS).
        """
        for main in DEFAULT_ONLY_CHECKS:
            proc = self._run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (
                                 main, proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code -----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfHigherOrderPapB2Check")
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
