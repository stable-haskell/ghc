from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the word-bitops pure-worker default-only fix.

``word-bitops:direct`` and ``word-bitops:wrapper`` failed at link time with
``pure worker: data case needs an alternative`` for ``Main.sfw_go_12_12``:
strictness driving leaves a default-only ``data`` ``CaseE`` (no ``data``
alternatives, only ``__DEFAULT``), which both ``PureWorkerLowering.dataCase``
(single lane) and ``PureWorkerLowering.multiDataCase`` (multi lane) refused
unconditionally. ``JvmDirectWorkerLowering`` already binds/lowers ``dflt``
in that shape and refuses only when ``dflt == null``; this lane mirrors that
general rule in both pure-worker paths (zero benchmark/symbol
special-casing, zero new flags).

INV-QUAL-007 triad mapping:

* regression: the new default-only shapes absent pre-fix (the
  ``Default-only data case`` markers, asserted present post-fix and asserted
  absent at the pre-change parent resolved via ``git log --reverse
  --format=%P -S <marker>``).
* positive (+): the live Java differentials (single-lane, void-binder, and
  multi-lane default-only lowering exact; neighboring one/two-data-arm
  paths unchanged) across four JVM modes (``default``, ``-Xint``,
  ``TieredStopAtLevel=1``, ``UseCompactObjectHeaders``).
* negative (-): refusal stays fail-closed when ``dflt == null``, plus the
  INV-QUAL-006 scan (no benchmark-id gating, no new ``-Dghcjvm.*`` flags).

This module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously.
"""

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FixWordBitopsPureWorkerCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (PURE,)
NEW_CHECKS = (CHECK,)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("Default-only data case in a multi tail", PURE),
    ("Default-only data case (strictness driving leaves only", PURE),
    ("FixWordBitopsPureWorkerCheck", CHECK),
    ("alternative-less refusal fail-closed", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "single-lane default-only exact",
    "void-binder default-only exact",
    "multi-lane default-only exact",
    "neighboring data paths exact",
    "fix-wordbitops-pureworker-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "alternative-less refusal fail-closed",
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay; only
# code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
)

# Extra JVM flags per mode (general runtime regimes, not lane-specific).
MODES: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("default", ()),
    ("xint", ("-Xint",)),
    ("c1-only", ("-XX:TieredStopAtLevel=1",)),
    ("compact-headers", ("-XX:+UseCompactObjectHeaders",)),
)


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted)."""
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    first = proc.stdout.strip().splitlines()
    if not first or not first[0].strip():
        return "HEAD"
    return first[0].strip().split()[0]


def _show_at(rev: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        if "not in" in proc.stderr or "does not exist" in proc.stderr:
            return ""
        raise AssertionError(f"git show {rev}:{rel} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("java not on PATH (JDK 25 required; no skips)")
    return java


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail on the pre-fix tree)."""

    def test_pins_present_post_fix(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                rev = _pre_change_parent(marker, path)
                old = _show_at(rev, path)
                self.assertNotIn(marker, old, f"{marker} already at {rev}")


class NoBenchmarkSpecialCasing(unittest.TestCase):
    """INV-QUAL-006: no workload-gated logic in the touched lane files."""

    def test_no_forbidden_tokens_in_code(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                code = _code_without_comments(path.read_text(encoding="utf-8")).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(token.lower(), code,
                                     "%s mentions %r outside comments" % (path.name, token))

    def test_no_new_system_properties_or_flags(self) -> None:
        for path in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertNotIn("System.getProperty", text)
                self.assertNotIn("System.getenv", text)
                self.assertNotIn("-Dghcjvm", text)

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = {str(p.relative_to(ROOT)) for p in OWNED_SOURCES + NEW_CHECKS}
        allowed.add("tests/bench/test_fix_word_bitops_pure_worker_triad.py")
        for line in proc.stdout.splitlines():
            with self.subTest(line=line):
                status, _, name = line[:2], line[2:3], line[3:].strip().strip('"')
                if name.startswith('"'):
                    name = name.strip('"')
                self.assertIn(name, allowed, f"unexpected dirty file: {line}")

    def test_flag_sprawl_no_new_flags_from_this_lane(self) -> None:
        proc = subprocess.run(
            ["python3", str(FLAG_AUDIT), "--check"],
            capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        )
        report = proc.stdout + proc.stderr
        print(f"flag-sprawl audit exit={proc.returncode} "
              f"(pre-existing problems elsewhere are out of scope)")
        problems = [ln.strip()[2:].strip() for ln in report.splitlines()
                    if ln.strip().startswith("- ")]
        print(f"flag-sprawl problem lines: {len(problems)}")
        for line in problems:
            low = line.lower()
            self.assertFalse(low.startswith("unregistered flag"),
                             f"new flag from this lane: {line}")
            for token in ("pureworker", "wordbitops", "word-bitops", "sfw_go",
                          "default-only", "defaultonly"):
                self.assertNotIn(token, low,
                                 f"audit problem touches this lane: {line}")


def _run_java(classpath: str, main: str, extra: tuple[str, ...]) -> subprocess.CompletedProcess:
    cmd = [_java_or_fail(), "-Xmx384m", "-Xverify:all", *extra,
           "-cp", classpath, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


def _built_classes() -> dict[str, Path]:
    """Built module classes; fail loudly when the batch build did not run."""
    out = {}
    for module in ("rts", "compiler", "compiler-test"):
        probe = {"rts": "ghcjvm/rts/Con.class",
                 "compiler": "ghcjvm/compiler/Jstg.class",
                 "compiler-test": "ghcjvm/compiler/FixWordBitopsPureWorkerCheck.class"}[module]
        p = ROOT / ".build" / "jvm" / module / probe
        if not p.is_file():
            raise AssertionError(
                f"built {module} classes absent ({probe}); "
                "run rts/compiler/compiler-test-build-fast first (no skips)")
        out[module] = ROOT / ".build" / "jvm" / module
    return out


class JavaCompilerTriad(unittest.TestCase):
    """Live compiler check across JVM modes (built tree classes)."""

    MAIN = "ghcjvm.compiler.FixWordBitopsPureWorkerCheck"
    TAIL = "fix-wordbitops-pureworker-cases ok"

    @classmethod
    def setUpClass(cls) -> None:
        _java_or_fail()
        mods = _built_classes()
        cls.cp = ":".join(str(mods[m]) for m in ("rts", "compiler", "compiler-test"))
        cls.outputs: dict[str, subprocess.CompletedProcess] = {}
        for mode, extra in MODES:
            cls.outputs[mode] = _run_java(cls.cp, cls.MAIN, extra)

    def test_positive_markers_all_modes(self) -> None:
        for mode, proc in self.outputs.items():
            with self.subTest(mode=mode):
                self.assertEqual(proc.returncode, 0,
                                 f"mode={mode} failed:\n"
                                 + proc.stderr[-4000:] + proc.stdout[-4000:])
                self.assertIn(self.TAIL, proc.stdout, "missing tail marker")
                self.assertNotIn("FAIL ", proc.stdout, "check refusal failure")
                for marker in POSITIVE_MARKERS:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")

    def test_negative_markers_all_modes(self) -> None:
        for mode, proc in self.outputs.items():
            with self.subTest(mode=mode):
                for marker in NEGATIVE_MARKERS:
                    self.assertIn(marker, proc.stdout, f"missing {marker}")


if __name__ == "__main__":
    unittest.main()
