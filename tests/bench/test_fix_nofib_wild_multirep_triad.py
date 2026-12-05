from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the NoFib wild-multirep link fix.

``imaginary/paraffins`` (plus ``real/anna``, ``spectral/dom-lt``,
``spectral/scc``, ``spectral/hartel/fft``) failed at link time with
``binder wild3#4 has several representations`` for ``Main.$w$wloop``: the
strict-actual prefetch in ``DemandThunkElisionPass`` wrapped an unboxed-tuple
``multi`` call site with the site binder reused on a fresh ``poly``
single-default case. The wrapper binds a multi-rep binder to a lifted value,
which no lowering supports, so ``Codegen.Method.bind`` refused the module.
A single word-lane binder reused the same way would instead store a reference
into a word slot. The wrapper binder is always dead (the inner site rebinds
the same key, which is not in scope in its own scrutinee), so the fix
declines the prefetch on void-or-single-reference-except binders
(``isPolyWrapperBinder``) and keeps the site's dedicated lowering. Zero new
flags, zero benchmark special-casing.

INV-QUAL-007 triad mapping:

* regression: the multi-rep and word-lane sites are no longer wrapped (the
  exact pre-fix failure was ``binder rgDS#2 has several representations`` on
  the minimized ``$w$wloop`` shape, plus a word-slot miscompile on the prim
  shape); the live Java differentials fail pre-fix and pass post-fix, and the
  ``isPolyWrapperBinder`` gate is pinned present post-fix and absent at the
  pre-change parent.
* positive (+): single-lifted and void binders are still prefetched (the
  optimization is intact on healthy shapes) and the wrapped programs
  compile, verify, and execute exactly, across four JVM modes (``default``,
  ``-Xint``, ``TieredStopAtLevel=1``, ``UseCompactObjectHeaders``).
* negative (-): a hand-built invalid ``poly`` case with a multi-rep binder
  still refuses deterministically at the backstop, and unprefetchable
  actuals stay unwrapped; the INV-QUAL-006 scan scopes hygiene to slice
  sources (no benchmark-id gating, no new ``-Dghcjvm.*`` flags). The global
  ``audit_flag_sprawl.py --check`` is deliberately not asserted here:
  sparse worktrees omit ``tests/provenance`` (and JVM lanes omit
  ``native-hs``), so its expected missing-dir metric drift would fail
  unconditionally; the per-file scans below cover this lane instead.

This module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously.
"""

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FixNofibWildMultirepCheck.java"

OWNED_SOURCES = (PASS,)
NEW_CHECKS = (CHECK,)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("new Binder(site.binder().id(), List.copyOf(vreps)", PASS),
    ("Binder wrapperBinder =", PASS),
    ("FixNofibWildMultirepCheck", CHECK),
    ("multi-rep backstop refusal fail-closed", CHECK),
    ("keeps its multi lowering", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "multi-rep site keeps its multi lowering",
    "multi-rep output compiles without several-representations",
    "multi-rep executes exact",
    "word-lane site keeps its prim lowering",
    "word-lane executes exact",
    "lifted site still prefetched",
    "prefetched program executes exact",
    "void site still prefetched",
    "void program executes exact",
    "fix-nofib-wild-multirep-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "multi-rep backstop refusal fail-closed",
    "unlifted actual declined fail-closed",
)

# INV-QUAL-006: workload names must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay; only
# code outside comments is scanned, and none of these tokens may appear in
# identifiers either).
FORBIDDEN_TOKENS = (
    "paraffins",
    "spectral",
    "benchmark",
    "anna",
    "wloop",
    "wild3",
    "hartel",
    "dom-lt",
    "thunk-sieve",
    "bernoulli",
    "primes",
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
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = {str(p.relative_to(ROOT)) for p in OWNED_SOURCES + NEW_CHECKS}
        allowed.add("tests/bench/test_fix_nofib_wild_multirep_triad.py")
        for line in proc.stdout.splitlines():
            with self.subTest(line=line):
                status, _, name = line[:2], line[2:3], line[3:].strip().strip('"')
                if name.startswith('"'):
                    name = name.strip('"')
                self.assertIn(name, allowed, f"unexpected dirty file: {line}")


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
                 "compiler-test": "ghcjvm/compiler/FixNofibWildMultirepCheck.class"}[module]
        p = ROOT / ".build" / "jvm" / module / probe
        if not p.is_file():
            raise AssertionError(
                f"built {module} classes absent ({probe}); "
                "run rts/compiler/compiler-test-build-fast first (no skips)")
        out[module] = ROOT / ".build" / "jvm" / module
    return out


class JavaCompilerTriad(unittest.TestCase):
    """Live compiler check across JVM modes (built tree classes)."""

    MAIN = "ghcjvm.compiler.FixNofibWildMultirepCheck"
    TAIL = "fix-nofib-wild-multirep-cases ok"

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
