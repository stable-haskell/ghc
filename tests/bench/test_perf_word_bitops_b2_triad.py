# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general word/int bit-manipulation wrapper
lowering + unboxed primop codegen slice (B2 workstream).

Covers ``jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java`` (fail-closed
admission for malformed data alternatives; canonical narrow shuffle lowering)
with ``jvm/compiler/test/ghcjvm/compiler/PerfWordBitopsB2Check.java`` as the
executable leg:

* Regression: wrapper call sites lower to the same single-intrinsic,
  branch-free sequences as the direct primop emitters with byte-identical
  64-bit unsigned outputs (high-bit words, shift counts 0/1/63/64 included);
  scalarized use sites build no box where the legacy path keeps one; the
  malformed single-data shape that used to throw now declines.
* Positive (+): exhaustive boundary values across every word bitop lane,
  unsigned compare parity, shift>=64 masking parity, and linked
  wrapper-vs-direct agreement over the same corpus.
* Negative (-): wrong arity, non-variable actuals, unknown operators, and a
  missing I# descriptor all decline deterministically; live-binder and
  default-arm shapes keep the legacy box and stay exact; no new flags,
  no workload- or width-specific recognition.

No timing assertions: this module pins the mechanism (admission verdicts,
emitted bytecode shape, linked outputs), not wall-clock ratios.
"""

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OWNED_SOURCES = [ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"]
NEW_CHECKS = [
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfWordBitopsB2Check.java"
]
CHECK = "ghcjvm.compiler.PerfWordBitopsB2Check"
TAIL = "perf-word-bit-b2-cases ok"

# Markers introduced by this slice: absent before the fix, present after.
# The narrow-shuffle line pins the canonical Long lowering; the denial code
# pins the fail-closed malformed-alternative guard.
REGRESSION_MARKERS = (
    "Canonical narrow shuffle",
    "CASE_DATA_CON",
)

# Behavioral pins the new check exercises (present post-fix).
POSITIVE_PINS = (
    "noSuchOp",
    "missing box",
    "live binder",
    "swapUseLive",
    "popUseRaw",
)

# Refusal machinery that must stay fail-closed (present post-fix).
NEGATIVE_SOURCE_PINS = (
    "a.con() == null",
    "CASE_DATA_CON",
    "wordBitSite(app, scope) < 0",
)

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


def _code_without_comments(text, suffix):
    if suffix == ".py":
        text = re.sub(r"(?m)^\s*#.*$", "", text)
    elif suffix == ".java":
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.S)
        text = re.sub(r"(?m)//.*$", "", text)
    return text.lower()


def _pre_change_parent(path, marker):
    """Revision before ``marker`` appeared in ``path`` (commit or worktree).

    Committed slices resolve through ``git log -S``; uncommitted working-tree
    changes resolve against ``HEAD`` when the tree introduces the marker.
    Returns ``None`` when absence before this slice cannot be established.
    """
    rev = subprocess.run(
        ["git", "log", "-S", marker, "--format=%H", "-1", "--", str(path)],
        cwd=ROOT, capture_output=True, text=True, check=True,
    ).stdout.strip().split()
    if rev:
        parent = subprocess.run(
            ["git", "rev-parse", rev[0] + "^"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.strip()
        blob = subprocess.run(
            ["git", "show", f"{parent}:{path}"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        if blob.returncode != 0:
            return parent
        return None if marker in blob.stdout else parent
    try:
        wt_has = marker in (ROOT / path).read_text()
    except OSError:
        return None
    if not wt_has:
        return None
    blob = subprocess.run(
        ["git", "show", f"HEAD:{path}"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    if blob.returncode != 0:
        return "HEAD"
    return None if marker in blob.stdout else "HEAD"


def _run_java(extra_args=()):
    import os
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    cp = ":".join(
        str(ROOT / ".build/jvm" / p) for p in ("rts", "compiler", "compiler-test")
    )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, CHECK],
        cwd=ROOT, capture_output=True, text=True, timeout=600,
    )
    return proc


class B2RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker in REGRESSION_MARKERS:
            found = any(marker in p.read_text()
                        for p in list(OWNED_SOURCES) + list(NEW_CHECKS))
            self.assertTrue(found, f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        targets = {
            "Canonical narrow shuffle": OWNED_SOURCES[0],
            "CASE_DATA_CON": OWNED_SOURCES[0],
        }
        for marker, path in targets.items():
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes(self):
        proc = _run_java()
        self.assertEqual(proc.returncode, 0,
                         f"java check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn(TAIL, proc.stdout)

    def test_regression_java_check_passes_interpreted(self):
        proc = _run_java(("-Xint",))
        self.assertEqual(proc.returncode, 0,
                         f"java -Xint check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn(TAIL, proc.stdout)


class B2PositiveTest(unittest.TestCase):
    def test_positive_source_pins_present(self):
        text = NEW_CHECKS[0].read_text()
        for pin in POSITIVE_PINS:
            self.assertIn(pin, text, f"missing positive pin: {pin}")

    def test_positive_java_legs_green(self):
        proc = _run_java()
        self.assertIn("positive emitter popCnt64#", proc.stdout)
        self.assertIn("positive linked wrapper parity exact", proc.stdout)
        self.assertIn("positive wrapper swap parity", proc.stdout)
        self.assertIn("positive wrapper popcount parity", proc.stdout)
        self.assertIn("positive narrow swap16 exact", proc.stdout)
        self.assertIn("positive narrow swap32 exact", proc.stdout)

    def test_positive_no_failures_reported(self):
        proc = _run_java()
        self.assertNotIn("FAIL said", proc.stdout)
        self.assertNotIn("FAILURES", proc.stdout)


class B2NegativeTest(unittest.TestCase):
    def test_negative_source_pins_present(self):
        text = OWNED_SOURCES[0].read_text()
        for pin in NEGATIVE_SOURCE_PINS:
            self.assertIn(pin, text, f"missing negative pin: {pin}")

    def test_negative_java_refusals_green(self):
        proc = _run_java()
        for leg in ("negative conless data declines",
                    "negative arity mismatch declines",
                    "negative unknown op declines",
                    "negative literal actual declines",
                    "negative missing box declines",
                    "negative live binder stays admitted"):
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_no_special_casing_or_flags(self):
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-Dghcjvm", code, f"{path.name} adds a -D flag")
            self.assertNotIn("system.getproperty", code,
                             f"{path.name} reads system properties")
            self.assertNotIn("system.getenv", code,
                             f"{path.name} reads the environment")
            self.assertNotIn("getmodule(", code,
                             f"{path.name} reaches into modules")
            self.assertNotIn("benchmarkharness", code,
                             f"{path.name} couples to the harness")

    def test_negative_added_lines_have_no_new_flags(self):
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", *[str(p.relative_to(ROOT))
                                           for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for path in NEW_CHECKS:
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                added += "\n" + path.read_text()
        lowered = added.lower()
        for tok in ("-dghcjvm", "system.getproperty", "system.getenv",
                    "benchmarkharness", "word-bitops"):
            self.assertNotIn(tok, lowered, f"added lines contain {tok!r}")

    def test_negative_flag_sprawl_audit_clean(self):
        audit = ROOT / "scripts/audit_flag_sprawl.py"
        if not audit.exists():
            self.skipTest("flag-sprawl auditor not present in this checkout")
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
