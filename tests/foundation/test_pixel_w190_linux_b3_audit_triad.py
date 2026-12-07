# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w190-02 Linux audit of two job-1601 B3 failures.

Defect 1 (``PerfRtsBcoBoundB3Check``): ``main()`` printed the tally line and
exited 0 even when ``FAILURES`` was non-empty, and every failing ``check()``
skips the ``checks++`` tally. job-1601 therefore recorded ``152`` checks
instead of ``>= 153`` with a green exit. Reproduced on macOS/aarch64 before
the fix: the same ``152`` tally, exit 0, and two ``FAIL`` lines, so the cause
is not Linux-specific. The two stale oracles:

* ``b3-code-noconcat-thread-boundTid`` expected one ``StringConcatFactory``
  indy site in ``BoundThread.boundTid``, but the implementation renders via
  ``String.concat`` (one plain invoke, zero indy sites). The verbatim
  ``"bound-tid <id>"`` rendering is pinned functionally by
  ``b3-boundthread-run``; the indy count is now pinned at zero.
* ``b3-elig-search`` searched ``HELPER`` from the attached carrier and
  expected ``FOUND``. The carrier-aware ``helperVerdict``/``search`` release
  gate reports ``UNBOUND_FIBER_ON_BOUND_TASK`` for every unbound fiber asked
  from the attached carrier, so the search deterministically returned
  ``ALL_INELIGIBLE``. The ``FOUND`` pin now searches from a helper carrier
  and the release gate (``ALL_INELIGIBLE`` from the attached carrier) is
  pinned explicitly in the same leg.

The perf (``b3-perf-*``), allocation (``b3-alloc-*-clean``), and 325B budget
(``b3-code-budget-*``) legs were inspected for platform/tier/warmup
sensitivity and are green on the coherent tree; they are re-pinned here.
Fix: corrected oracles plus fail-closed ``main()`` (non-zero exit with the
failure list on both stdout and stderr). No floor or budget is weakened:
``CHECK_FLOORS`` stays ``>= 153`` (the fixed tree reports 154).

Defect 2 (``PerfCodegenWeakTagB3Check``): ``main()`` already failed closed
(``rc=1``) but printed ``"failed: ..."`` only to stdout, and ``_run_java``
in ``test_pixel_w186_weak_keepalive_triad.py`` reported only stderr on
failure -- which is empty -- so job-1601's ``rc=1`` was undiagnosable.
Verified: the ``rc=1`` + empty-stderr signature is exactly what this
``main()`` produces on any leg failure, and the current tree is green in
default, ``-Xint``, and repeated runs (161 cases). Inferred (not
reproduced): the worker ran a leg failure whose stdout was discarded, most
plausibly a stale/mixed module build on that worker, since every leg is
otherwise deterministic bytecode or RTS state. Fix: duplicate ``"failed:"``
to stderr in the check and surface both streams in ``_run_java`` (same for
``_check_count`` in the BCO triad wrapper).

Triad map (INV-QUAL-007, all legs in this module):

* regression: every fix marker is present now and absent at the pre-fix
  parent (``git -S`` marker, falling back to ``HEAD`` when uncommitted);
  both B3 checks run green with their floors (the job-1601 symptom is
  gone: BCO tally ``>= 153`` with exit 0, weak-tag cases with no ``FAIL``).
* positive (``+``): the two corrected BCO legs print ``ok`` (including the
  new release-gate pin), the inspected perf/alloc/budget legs stay green,
  the weak-tag cases line reports ``>= 161`` cases, and both mains exit 0.
* negative (``-``): sabotaged temp copies of each check (one flipped
  oracle, compiled with the repo's ``-Xlint:all -Werror`` flags, never
  committed) prove both mains fail closed with ``"failed:"`` on stdout AND
  stderr; and the fixed wrapper error paths are proven to retain stdout by
  driving the real sibling ``_check_count``/``_run_java`` against a missing
  class (``rc=1`` with ``"stdout="`` in the raised error -- the pre-fix
  template had no ``stdout=``).

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003) and no
test name is special-cased (INV-QUAL-006).
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BCO_CHECK_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
                 / "PerfRtsBcoBoundB3Check.java")
WEAK_CHECK_SRC = (ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
                  / "PerfCodegenWeakTagB3Check.java")
BCO_TRIAD = ROOT / "tests" / "foundation" / "test_pixel_w186_bco_bytecode_triad.py"
WEAK_TRIAD = (ROOT / "tests" / "foundation"
              / "test_pixel_w186_weak_keepalive_triad.py")

BCO_FLOOR = 153
WEAK_CASES_FLOOR = 161

# (rel path, marker literal introduced by this fix). The marker doubles as
# the failing-first predicate: present after, absent at the pre-fix parent.
BCO_JAVA_MARKERS: tuple[str, ...] = (
    'checkQuiet("b3-code-noconcat-thread-boundTid", tidConcat == 0,',
    'Thread helperSelf = new Thread("b3-helper-search");',
    'attachedRelease.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE',
    'System.err.println("failed: " + FAILURES);',
)
WEAK_JAVA_MARKERS: tuple[str, ...] = (
    'System.err.println("failed: " + FAILURES);',
)
BCO_PY_MARKERS: tuple[str, ...] = (
    '"%s rc=%d stdout=%s stderr=%s"',
    'if "FAIL" in line]',
)
WEAK_PY_MARKERS: tuple[str, ...] = (
    '"%s rc=%d stdout=%s stderr=%s"',
)


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java_home() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env:
        home = Path(env)
        if (home / "bin" / "java").is_file():
            return home
    which = shutil.which("java")
    if which:
        return Path(which).resolve().parents[1]
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return exe.parents[1]
    return None


def _javac() -> Path | None:
    home = _java_home()
    if home is not None and (home / "bin" / "javac").is_file():
        return home / "bin" / "javac"
    which = shutil.which("javac")
    return Path(which) if which else None


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the marker landed.

    Resolves via ``git log --reverse --format=%P -S <marker>``; falls back
    to ``HEAD`` when the marker is uncommitted.
    """
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


def _load_sibling(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, str(path))
    if spec is None or spec.loader is None:
        raise AssertionError("cannot load sibling module: %s" % path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_RUN_CACHE: dict[str, tuple[int, str, str]] = {}


def _run_check(cls: str) -> tuple[int, str, str]:
    """Run one B3 check; return (rc, stdout, stderr), cached per session."""
    if cls in _RUN_CACHE:
        return _RUN_CACHE[cls]
    home = _java_home()
    if home is None or not (home / "bin" / "java").is_file():
        raise unittest.SkipTest("no java runtime available")
    mods = ("rts", "rts-test", "validator", "compiler", "compiler-test")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in mods)
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    proc = subprocess.run(
        [str(home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", cp, cls],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=600, check=False)
    result = (proc.returncode, proc.stdout, proc.stderr)
    _RUN_CACHE[cls] = result
    return result


def _sabotaged_run(src: Path, package: str, cls: str, old: str, new: str,
                   ) -> tuple[int, str, str]:
    """Compile a temp copy of a check with one flipped oracle and run it.

    Proves the fail-closed wiring end to end. The sabotage lives only in a
    temp dir; no repo file is touched.
    """
    text = src.read_text(encoding="utf-8")
    if text.count(old) != 1:
        raise AssertionError("sabotage anchor not unique in %s: %r"
                             % (src.name, old))
    javac = _javac()
    home = _java_home()
    if javac is None or home is None:
        raise unittest.SkipTest("no java toolchain available")
    mods = ("rts", "rts-test", "validator", "compiler", "compiler-test")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in mods)
    with tempfile.TemporaryDirectory(prefix="w190-sabotage-") as tmp:
        pkgdir = Path(tmp) / "src" / Path(*package.split("."))
        pkgdir.mkdir(parents=True)
        (pkgdir / (cls + ".java")).write_text(
            text.replace(old, new), encoding="utf-8")
        classes = Path(tmp) / "classes"
        classes.mkdir()
        proc = subprocess.run(
            [str(javac), "-Xlint:all", "-Werror", "--release", "25",
             "-d", str(classes), "-cp", cp,
             str(pkgdir / (cls + ".java"))],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if proc.returncode != 0:
            raise AssertionError("sabotage javac failed:\n"
                                 + proc.stdout + proc.stderr)
        proc = subprocess.run(
            [str(home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
             "-Xmx1g", "-cp", str(classes) + ":" + cp,
             package + "." + cls],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=600, check=False)
        return proc.returncode, proc.stdout, proc.stderr


class W190Regression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_fix_markers_present(self) -> None:
        bco = BCO_CHECK_SRC.read_text(encoding="utf-8")
        for marker in BCO_JAVA_MARKERS:
            self.assertIn(marker, bco, "BCO check lacks: " + marker)
        weak = WEAK_CHECK_SRC.read_text(encoding="utf-8")
        for marker in WEAK_JAVA_MARKERS:
            self.assertIn(marker, weak, "weak-tag check lacks: " + marker)
        bco_py = BCO_TRIAD.read_text(encoding="utf-8")
        for marker in BCO_PY_MARKERS:
            self.assertIn(marker, bco_py, "BCO triad wrapper lacks: " + marker)
        weak_py = WEAK_TRIAD.read_text(encoding="utf-8")
        for marker in WEAK_PY_MARKERS:
            self.assertIn(marker, weak_py,
                          "weak triad wrapper lacks: " + marker)

    def test_markers_absent_before_fix(self) -> None:
        """Failing-first: no fix marker existed at the pre-fix parent."""
        cases = ([(BCO_CHECK_SRC, m) for m in BCO_JAVA_MARKERS]
                 + [(WEAK_CHECK_SRC, m) for m in WEAK_JAVA_MARKERS]
                 + [(BCO_TRIAD, m) for m in BCO_PY_MARKERS]
                 + [(WEAK_TRIAD, m) for m in WEAK_PY_MARKERS])
        for path, marker in cases:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _show(parent, rel)
            self.assertNotIn(marker, old,
                             "marker predates the fix in %s: %s" % (rel, marker))

    def test_bco_check_green_with_floor(self) -> None:
        """job-1601 symptom gone: tally >= 153 with exit 0, no FAIL."""
        rc, out, err = _run_check("ghcjvm.rts.PerfRtsBcoBoundB3Check")
        self.assertEqual(rc, 0,
                         "BCO check rc=%d stdout=%s stderr=%s"
                         % (rc, out[-4000:], err[-2000:]))
        match = re.search(r"perf-rts-bco-bound-b3-triad \((\d+) checks\)", out)
        self.assertIsNotNone(match, "tally line missing:\n" + out[-2000:])
        self.assertGreaterEqual(int(match.group(1)), BCO_FLOOR,
                                "tally floor missed:\n" + out[-2000:])
        self.assertNotIn("FAIL", out, "failing legs remain:\n" + out[-4000:])

    def test_weak_tag_check_green(self) -> None:
        """Weak-tag check green: cases line present, no FAIL, exit 0."""
        rc, out, err = _run_check("ghcjvm.compiler.PerfCodegenWeakTagB3Check")
        self.assertEqual(rc, 0,
                         "weak-tag check rc=%d stdout=%s stderr=%s"
                         % (rc, out[-4000:], err[-2000:]))
        match = re.search(r"perf-codegen-weak-tag-b3-cases (\d+)", out)
        self.assertIsNotNone(match, "cases line missing:\n" + out[-2000:])
        self.assertGreaterEqual(int(match.group(1)), WEAK_CASES_FLOOR,
                                "cases floor missed:\n" + out[-2000:])
        self.assertNotIn("FAIL", out, "failing legs remain:\n" + out[-4000:])


class W190Positive(unittest.TestCase):
    """The corrected legs and the inspected budgets keep working."""

    def test_corrected_bco_legs_green(self) -> None:
        rc, out, err = _run_check("ghcjvm.rts.PerfRtsBcoBoundB3Check")
        self.assertEqual(rc, 0,
                         "BCO check rc=%d stdout=%s stderr=%s"
                         % (rc, out[-4000:], err[-2000:]))
        for leg in ("ok b3-code-noconcat-thread-boundTid",
                    "ok b3-elig-search",
                    "ok b3-boundthread-run"):
            self.assertIn(leg, out, "corrected leg missing: " + leg)

    def test_inspected_budgets_green(self) -> None:
        """Perf/alloc/325B legs inspected for Linux sensitivity stay green.

        These were audited (not weakened) as the platform-sensitive
        candidates; the deterministic oracle bugs above were the cause.
        """
        rc, out, err = _run_check("ghcjvm.rts.PerfRtsBcoBoundB3Check")
        self.assertEqual(rc, 0,
                         "BCO check rc=%d stdout=%s stderr=%s"
                         % (rc, out[-4000:], err[-2000:]))
        for leg in ("ok b3-perf-bco",
                    "ok b3-perf-verdict",
                    "ok b3-perf-classify",
                    "ok b3-alloc-bco-clean",
                    "ok b3-alloc-classify-clean",
                    "ok b3-code-budget-bco",
                    "ok b3-code-budget-bcoops",
                    "ok b3-code-budget-thread"):
            self.assertIn(leg, out, "budget leg missing: " + leg)

    def test_weak_tag_positive_legs_green(self) -> None:
        rc, out, err = _run_check("ghcjvm.compiler.PerfCodegenWeakTagB3Check")
        self.assertEqual(rc, 0,
                         "weak-tag check rc=%d stdout=%s stderr=%s"
                         % (rc, out[-4000:], err[-2000:]))
        for leg in ("ok weak-tag-b3-positive-fresh-distinct",
                    "ok weak-tag-b3-positive-stable-name-memoized",
                    "ok weak-tag-b3-positive-stable-ptr-deref",
                    "ok weak-tag-b3-regression-share-tag-alias"):
            self.assertIn(leg, out, "positive leg missing: " + leg)


class W190Negative(unittest.TestCase):
    """Corrupt inputs and broken oracles fail closed with both streams."""

    def test_bco_main_fails_closed(self) -> None:
        """A sabotaged BCO oracle exits non-zero with the cause on stdout."""
        rc, out, err = _sabotaged_run(
            BCO_CHECK_SRC, "ghcjvm.rts", "PerfRtsBcoBoundB3Check",
            'checkQuiet("b3-code-noconcat-thread-boundTid", tidConcat == 0,',
            'checkQuiet("b3-code-noconcat-thread-boundTid", tidConcat == 7,')
        self.assertNotEqual(rc, 0, "sabotaged BCO check exited 0")
        self.assertIn("FAIL b3-code-noconcat-thread-boundTid", out,
                      "sabotage leg missing on stdout:\n" + out[-2000:])
        self.assertIn("failed:", out, "failure list missing on stdout")
        self.assertIn("failed:", err, "failure list missing on stderr")

    def test_weak_tag_main_fails_closed(self) -> None:
        """A sabotaged weak-tag oracle exits non-zero with the cause shown."""
        rc, out, err = _sabotaged_run(
            WEAK_CHECK_SRC, "ghcjvm.compiler", "PerfCodegenWeakTagB3Check",
            'TAG.handlers().get("dataToTagSmall#")'
            ' == TAG.handlers().get("dataToTagLarge#"),',
            'TAG.handlers().get("dataToTagSmall#")'
            ' != TAG.handlers().get("dataToTagLarge#"),')
        self.assertNotEqual(rc, 0, "sabotaged weak-tag check exited 0")
        self.assertIn("FAIL weak-tag-b3-regression-share-tag-alias", out,
                      "sabotage leg missing on stdout:\n" + out[-2000:])
        self.assertIn("failed:", out, "failure list missing on stdout")
        self.assertIn("failed:", err, "failure list missing on stderr")

    def test_bco_wrapper_reports_stdout(self) -> None:
        """The fixed BCO wrapper retains stdout in its failure error."""
        mod = _load_sibling(BCO_TRIAD, "w190_bco_sibling")
        try:
            mod._check_count("ghcjvm.rts.W190NoSuchCheck")
        except AssertionError as exc:
            message = str(exc)
        else:
            self.fail("missing check class did not raise")
        self.assertIn("stdout=", message,
                      "wrapper error drops stdout: " + message[-1000:])
        self.assertIn("stderr=", message,
                      "wrapper error drops stderr: " + message[-1000:])

    def test_weak_wrapper_reports_stdout(self) -> None:
        """The fixed weak wrapper retains stdout in its failure error."""
        mod = _load_sibling(WEAK_TRIAD, "w190_weak_sibling")
        try:
            mod._run_java("ghcjvm.compiler.W190NoSuchCheck")
        except AssertionError as exc:
            message = str(exc)
        else:
            self.fail("missing check class did not raise")
        self.assertIn("stdout=", message,
                      "wrapper error drops stdout: " + message[-1000:])
        self.assertIn("stderr=", message,
                      "wrapper error drops stderr: " + message[-1000:])


if __name__ == "__main__":
    unittest.main()
