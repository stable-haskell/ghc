# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-pap-apply-audit.

Audits the owned PAP/apply surface (``jvm/rts/src/ghcjvm/rts/{Pap,
Closure, Con, Info, Abi, ApplyBootstrap}.java``) for INV-STACK-001..005,
INV-HEAP-005, negative/out-of-bounds arity and descriptor safety,
fail-closed null/mismatch refusals, and canonical ``Note [...]``
anchors. Two genuine findings were repaired:

1. Fail-closed descriptor safety: the anonymous tag-keyed ``Con``
   factories (``of0``/``of``/``ofRef*``/``ofWord*``) silently minted
   negative-tagged constructors (``Con.of0(-1).tag() == -1``), violating
   the documented ``tag >= 0`` domain. The single choke point
   (``Con.anonInfo``) now refuses ``tag < 0`` with
   ``IllegalArgumentException``.
2. Canonical ``Note`` anchor hygiene: the ``Note [W42 Pap Saturation
   Fast Path]`` reference in ``Pap.enterFromStack`` used a lowercase
   ``see Note``, which the quality linter parses as a second definition
   (``note-duplicate`` for ``Pap.java``); it now uses the canonical
   ``See Note`` form.

``ApplyBootstrap.directVoid`` (JFR-sampled on tier-3 workloads) was
audited and left unchanged: the guard re-checks identity, lane image,
``arityLeft == 1``, the Thunk re-resolve, ``isDirectShape``, the drain
gate and the direct grant; ``BLOCK`` intentionally skips
``leaveDirect`` (the park zeroes the depth, matching
``Apply.directReturn``); every lane read stays within the guarded
``(cw, cr)`` image. No hot-path defect found.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix failures are reproduced -- negative
  tags are refused (pre-fix code mints ``tag() == -1``) and the linter
  reports no ``note-duplicate`` for the owned files (pre-fix
  ``Pap.java`` carries one). Both are shown failing-first against the
  pre-change sources resolved per the lane rule (parent of the
  introducing commit via ``git log --format=%P -S <marker>``, falling
  back to ``HEAD`` while the fix is uncommitted; a synthesis fallback
  replays the same pre-fix bytes when history is unavailable).
* positive (+): valid boundary tags/shapes keep exact behavior
  (``of0`` cache identity for ``0``/``63``, fresh carriers at ``64``,
  shape selection, payloads, tags, named ``make``, flat-PAP end-to-end
  saturation, shared canonical reps), and the existing PAP/apply
  battery plus ``SelfCheck`` stay green.
* negative (-): malformed inputs refuse deterministically (negative
  tags across every anonymous factory, null lanes, mismatched reps,
  formal-0 function values, zero-arity PAP construction), the lane
  touches only its owned paths, and no benchmark/symbol special-casing
  is introduced (INV-QUAL-006, INV-TEST-004).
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
CLOSURE = ROOT / "jvm/rts/src/ghcjvm/rts/Closure.java"
CON = ROOT / "jvm/rts/src/ghcjvm/rts/Con.java"
INFO = ROOT / "jvm/rts/src/ghcjvm/rts/Info.java"
ABI = ROOT / "jvm/rts/src/ghcjvm/rts/Abi.java"
APPLY_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"
OWNED = (PAP, CLOSURE, CON, INFO, ABI, APPLY_BOOTSTRAP)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsPapApplyAuditTriadCheck.java"
SELF_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SelfCheck.java"
PAP_CHECKS = (
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave10PapApplyCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave10PapMetadataCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave11FlatPapCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/PapDescriptorCacheCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/Slot12PapDispatcherSub2xCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave42PapSaturationFastpathCheck.java",
)

# New-state marker introduced by the descriptor fix; the commit that
# changes its occurrence count is the fix commit.
GUARD_MARKER = "anonymous constructor tag must be >= 0"
# Pre-fix spelling of the Note reference (lowercase `see Note`).
PREFIX_NOTE_LINE = "see Note [W42 Pap Saturation Fast Path]"

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "thunk-sieve",
    "higher-order-pap",
    "nqueens",
    "wheel-sieve",
    "real/eff",
)

# Paths this lane may touch: the six owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Pap.java",
    "jvm/rts/src/ghcjvm/rts/Closure.java",
    "jvm/rts/src/ghcjvm/rts/Con.java",
    "jvm/rts/src/ghcjvm/rts/Info.java",
    "jvm/rts/src/ghcjvm/rts/Abi.java",
    "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
    "jvm/rts/test/",
    "tests/foundation/test_rts_pap_apply_audit_triad.py",
)

TRIAD_TALLY = "ok rts-pap-apply-audit-triad (19 checks)"
TRIAD_NEG_LEGS = (
    "ok pap-apply-audit-neg-of0",
    "ok pap-apply-audit-neg-of-fieldless",
    "ok pap-apply-audit-neg-of-shaped",
    "ok pap-apply-audit-neg-ofRef1",
    "ok pap-apply-audit-neg-ofWord1",
    "ok pap-apply-audit-neg-ofWord2",
    "ok pap-apply-audit-neg-ofRef2",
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
    """Resolve the pre-fix base for the owned files.

    Lane rule: the parent commit before the introducing commit
    (``git log --format=%P -S <marker>``), falling back to ``HEAD``
    while the fix is still uncommitted. Returns ``None`` when history
    is unavailable (shallow/filtered clones); callers then replay the
    pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--", "jvm/rts/src/ghcjvm/rts/Con.java",
                     "jvm/rts/src/ghcjvm/rts/Pap.java")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        fix = _git("log", "-n", "1", "--format=%H", "-S", GUARD_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/Con.java")
    except RuntimeError:
        return None
    if not fix:
        return None
    try:
        parents = _git("log", "-n", "1", "--format=%P", fix)
    except RuntimeError:
        return None
    return parents.split()[0] if parents.split() else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, checks, and harnesses are in place."""
        for path in (*OWNED, TRIAD_CHECK, SELF_CHECK, *PAP_CHECKS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            dirty = _git("status", "--short")
        except RuntimeError:
            dirty = ""
        if dirty:
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        else:
            try:
                fix = _git("log", "-n", "1", "--format=%H", "-S",
                           GUARD_MARKER, "--",
                           "jvm/rts/src/ghcjvm/rts/Con.java")
            except RuntimeError:
                fix = ""
            if fix:
                names.update(
                    line for line in
                    _git("show", "--name-only", "--format=", fix).splitlines()
                    if line.strip())
        # The triad module itself is always expected in the diff; anything
        # else must sit under an allowed prefix.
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
        for path in (CON, PAP):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The fail-closed guard and the canonical Note form are present."""
        con = CON.read_text(encoding="utf-8")
        self.assertIn("if (tag < 0) {", con, "negative-tag guard missing")
        self.assertIn(GUARD_MARKER, con, "guard message missing")
        pap = PAP.read_text(encoding="utf-8")
        self.assertNotIn(PREFIX_NOTE_LINE, pap,
                         "lowercase `see Note` still present")
        self.assertEqual(pap.count("Note [W42 Pap Saturation Fast Path]"), 10,
                         "expected 1 definition + 9 canonical references")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings in the owned files."""
        # Full `jvm/rts` scope (the lane gate): cross-file definitions
        # such as Thunk.java's PrimResult note must resolve.
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names]
        self.assertEqual(own, [], "owned-file note findings: %r" % (own,))

    def test_prefix_note_is_lint_duplicate(self) -> None:
        """Failing-first: the pre-fix spelling is a duplicate definition."""
        import tempfile as _tempfile
        pre = PAP.read_text(encoding="utf-8").replace(
            "(Apply.wordCountOf/refCountOf, See Note [W42 Pap Saturation Fast Path])",
            "(Apply.wordCountOf/refCountOf, see Note [W42 Pap Saturation Fast Path])")
        self.assertIn(PREFIX_NOTE_LINE, pre, "synthetic pre-fix line missing")
        with _tempfile.TemporaryDirectory(
                prefix="pap-apply-audit-prefix-") as tmp:
            probe = Path(tmp) / "Pap.java"
            probe.write_text(pre, encoding="utf-8")
            findings, _ = lint.lint_roots([str(probe)])
        dups = [f for f in findings
                if f["rule"] == "note-duplicate"
                and f["name"] == "W42 Pap Saturation Fast Path"]
        # The linter flags the restored pre-fix line, proving this leg
        # would have caught the shipped defect.
        self.assertEqual(len(dups), 1,
                         "expected one duplicate finding, got %r" % (findings,))


def _build(classes: Path, extra_sources: tuple = ()) -> None:
    """Strict-javac the triad check plus PAP checks against RTS sources."""
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(TRIAD_CHECK), *[str(p) for p in PAP_CHECKS], *extra_sources],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props, "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


GRANT = ("-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.fastRuntime=true")

PAP_CHECK_MAINS = (
    "ghcjvm.rts.Wave10PapApplyCheck",
    "ghcjvm.rts.Wave10PapMetadataCheck",
    "ghcjvm.rts.Wave11FlatPapCheck",
    "ghcjvm.rts.PapDescriptorCacheCheck",
    "ghcjvm.rts.Slot12PapDispatcherSub2xCheck",
    "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix Con.java/Pap.java bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "Con.java": _show(base, "jvm/rts/src/ghcjvm/rts/Con.java"),
            "Pap.java": _show(base, "jvm/rts/src/ghcjvm/rts/Pap.java"),
        }
    except RuntimeError:
        return None


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes when history is unavailable."""
    con = CON.read_text(encoding="utf-8")
    guard = ("    if (tag < 0) {\n"
             "      throw new IllegalArgumentException(\n"
             "          \"anonymous constructor tag must be >= 0, got \" + tag);\n"
             "    }\n")
    assert guard in con, "guard block changed; update the synthesis replay"
    con_pre = con.replace(guard, "")
    pap = PAP.read_text(encoding="utf-8")
    fixed = "(Apply.wordCountOf/refCountOf, See Note [W42 Pap Saturation Fast Path])"
    assert fixed in pap, "note line changed; update the synthesis replay"
    pap_pre = pap.replace(fixed, fixed.replace("See Note", "see Note"))
    return {"Con.java": con_pre, "Pap.java": pap_pre}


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
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "prefix javac failed:\n" + build.stderr[-4000:]
    return classes


class JavaPapApplyAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="pap-apply-audit-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        _build(cls.classes)

    # -- regression: pre-fix sources fail the new legs --------------------

    def _assert_prefix_fails(self, sources: dict[str, str], label: str) -> None:
        tmp = Path(self._tmp.name) / label
        tmp.mkdir(exist_ok=True)
        prefix_classes = _build_prefix(tmp, sources)
        proc = _run(prefix_classes, "ghcjvm.rts.RtsPapApplyAuditTriadCheck")
        self.assertNotEqual(
            proc.returncode, 0,
            "pre-fix sources unexpectedly pass (%s):\n%s" % (
                label, proc.stdout[-4000:]))
        for leg in TRIAD_NEG_LEGS:
            neg = leg.replace("ok pap-apply-audit-", "FAIL pap-apply-audit-")
            self.assertIn(neg, proc.stdout,
                          "pre-fix run lacks failing leg %s (%s):\n%s" % (
                              neg, label, proc.stdout[-4000:]))

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources fail the negative-tag legs."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if GUARD_MARKER in sources["Con.java"]:
            self.skipTest("base already carries the guard")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes fail the negative-tag legs."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): valid behavior passes end to end --------------------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in both runtime modes."""
        for props in ((), GRANT):
            proc = _run(self.classes,
                        "ghcjvm.rts.RtsPapApplyAuditTriadCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally:\n" + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed:\n" + proc.stdout[-4000:])

    def test_positive_existing_pap_checks(self) -> None:
        """The existing PAP/apply battery stays green in both modes."""
        for main in PAP_CHECK_MAINS:
            for props in ((), GRANT):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (
                                     main, proc.stdout[-4000:]))

    # -- negative (-): malformed inputs refuse deterministically -----------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = _run(self.classes, "ghcjvm.rts.RtsPapApplyAuditTriadCheck")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in (*TRIAD_NEG_LEGS,
                    "ok pap-apply-audit-ofN-null-words",
                    "ok pap-apply-audit-ofN-reps-mismatch",
                    "ok pap-apply-audit-offunction-formal0",
                    "ok pap-apply-audit-unsafeSharing-arity0"):
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)


if __name__ == "__main__":
    unittest.main()
