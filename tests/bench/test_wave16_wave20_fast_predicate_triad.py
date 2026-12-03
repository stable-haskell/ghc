# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Wave16/Wave20 FAST-predicate parity fix.

``job-1151`` (``d5-p0-jmm-stress-soak-64da``) invoked
``Wave20PapCoalesceAndCombinatorWidenCheck`` with
``-Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true`` (without
``-Dghcjvm.fastRuntime=true``) and failed: the RTS
(``Apply``/``PapSpecializer``/``Fiber``) arms its fast path on
``allowUserFfi || fastRuntime``, but the ``FAST`` predicates of
``Wave16PapDirectAndCombinatorCloneCheck`` and
``Wave20PapCoalesceAndCombinatorWidenCheck`` only read
``ghcjvm.fastRuntime``. The test therefore expected the non-FAST
``CONTINUE``/``MISS`` path while the RTS served ``RETURN``, and the
post-hot assertions failed. Both predicates now mirror the RTS gate::

    Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime")

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: both checks run green under the exact failing mode
  (``-Xverify:all -Dghcjvm.allowUserFfi=true
  -Dghcjvm.rts.counters=true`` with no ``fastRuntime`` flag). With the
  pre-fix bare predicate this mode fails (FAST reads false while the RTS
  gate is open); with the fix it passes.
* positive (+): both checks stay green in default mode (no props), under
  ``-Dghcjvm.fastRuntime=true``, and under
  ``-Xint -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true``.
* negative (-): ``-Dghcjvm.fastRuntime=false`` without ``allowUserFfi``
  still runs the non-FAST ``MISS`` path green, and no ``Wave*Check``
  ``FAST``-predicate declaration reads bare ``fastRuntime`` without
  ``allowUserFfi``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

WAVE16 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave16PapDirectAndCombinatorCloneCheck.java"
WAVE20 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave20PapCoalesceAndCombinatorWidenCheck.java"

MAINS = (
    ("ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck",
     "wave16-pap-direct-and-combinator-clone "),
    ("ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
     "wave20-pap-coalesce-and-combinator-widen "),
)

# The exact job-1151 failing mode: FFI userspace granted, counters on,
# fastRuntime unset (so the bare predicate misreads the open RTS gate).
FAILING_MODE = (
    "-Xverify:all",
    "-Dghcjvm.allowUserFfi=true",
    "-Dghcjvm.rts.counters=true",
)

FAST_DECL = re.compile(r"boolean\s+FAST\w*\s*=\s*([^;]*);")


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


def _build(classes: Path) -> None:
    """Strict-javac the whole RTS test tree against the RTS sources."""
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    sources = sorted(str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java"))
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


def _assert_green(testcase: unittest.TestCase, classes: Path, main: str,
                  tally: str, props: tuple) -> None:
    proc = _run(classes, main, props)
    testcase.assertEqual(
        proc.returncode, 0,
        "%s failed (%r):\n%s\n%s" % (main, props, proc.stderr[-4000:],
                                      proc.stdout[-4000:]))
    testcase.assertTrue(
        any(line.startswith(tally) for line in proc.stdout.splitlines()),
        "%s missing tally %r:\n%s" % (main, tally, proc.stdout[-4000:]))
    testcase.assertNotIn("FAIL ", proc.stdout,
                         "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))


class FastPredicateParityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="wave16-wave20-fast-pred-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        _build(cls.classes)

    def test_subjects_present(self) -> None:
        for path in (WAVE16, WAVE20):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_predicates_match_rts_gate(self) -> None:
        """Both FAST predicates mirror the RTS allowUserFfi||fastRuntime gate."""
        for path in (WAVE16, WAVE20):
            text = path.read_text(encoding="utf-8")
            match = FAST_DECL.search(text)
            self.assertIsNotNone(match, path.name + " has no FAST declaration")
            decl = match.group(1)
            self.assertIn('getBoolean("ghcjvm.fastRuntime")', decl,
                          path.name + " FAST no longer reads fastRuntime")
            self.assertIn('getBoolean("ghcjvm.allowUserFfi")', decl,
                          path.name + " FAST missing allowUserFfi arm")

    # -- regression: the exact failing mode passes after the fix ----------

    def test_regression_allow_user_ffi_alone(self) -> None:
        """Both checks pass with allowUserFfi=true and no fastRuntime flag."""
        for main, tally in MAINS:
            _assert_green(self, self.classes, main, tally, FAILING_MODE)

    # -- positive (+): valid modes stay green --------------------------------

    def test_positive_default_and_fast_runtime(self) -> None:
        for main, tally in MAINS:
            _assert_green(self, self.classes, main, tally, ())
            _assert_green(self, self.classes, main, tally,
                          ("-Dghcjvm.fastRuntime=true",))

    def test_positive_xint_allow_user_ffi_counters(self) -> None:
        for main, tally in MAINS:
            _assert_green(self, self.classes, main, tally,
                          ("-Xint", "-Dghcjvm.allowUserFfi=true",
                           "-Dghcjvm.rts.counters=true"))

    # -- negative (-): explicit non-FAST stays on the MISS path -------------

    def test_negative_explicit_non_fast_runs_miss_path(self) -> None:
        """fastRuntime=false without allowUserFfi keeps the MISS path green."""
        for main, tally in MAINS:
            _assert_green(self, self.classes, main, tally,
                          ("-Dghcjvm.fastRuntime=false",))

    def test_negative_no_bare_fast_predicate(self) -> None:
        """No Wave*Check FAST declaration reads bare fastRuntime."""
        bare: list[str] = []
        for path in sorted((ROOT / "jvm/rts/test").rglob("Wave*Check.java")):
            text = path.read_text(encoding="utf-8")
            for match in FAST_DECL.finditer(text):
                decl = match.group(1)
                if ('getBoolean("ghcjvm.fastRuntime")' in decl
                        and "allowUserFfi" not in decl):
                    bare.append("%s: %s" % (path.name, decl.strip()))
        self.assertEqual(bare, [], "bare FAST predicates remain: %r" % (bare,))


if __name__ == "__main__":
    unittest.main()
