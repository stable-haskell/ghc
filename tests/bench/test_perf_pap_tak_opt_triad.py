# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for dead constructor-box pruning (P0 perf-parity).

``KnownHofSpecializePass`` box specialization rewrites a higher-order call
to pass a staged box's fields directly, but the sweep that should drop the
staging binding only pruned consumed lambdas: a completed box survived
every pipeline pass (no later pass prunes dead constructor lets), so the
specialized loop still allocated one staging box per element with no
reader. The fix (Note [Dead constructor-box pruning] in the pass) extends
the dead-bind sweep to unreferenced unticked constructor boxes -- pure
allocation over variable-or-literal fields -- so the staging allocation
disappears from the specialized path. The end state for the mixed
lambda-plus-box shape (the shape a higher-order partial-application
kernel takes after GHC worker/wrapper and join-point lowering) is a
two-round cascade to a fully unboxed clone with neither staging binding
left, Loader-clean classes, and byte-identical execution.

Honest scope: this lane owns the higher-order-application surface
(``Apply``/``Pap``/``KnownHofSpecializePass``) and the residual it can
move is the staging-box allocation on the opaque/curried application
path. The remaining per-element costs -- the enumeration spine and the
accumulator re-boxing on the fusion kernel, and the pure-recursion call
protocol on tak -- lower through files owned by other lanes
(``Codegen``, ``PureRecLowering``, ``EnumFoldFusionPass``) and are
pinned by their own triads, not this one. This triad pins the mechanism,
not wall-clock parity.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the ``Note [Dead constructor-box pruning]`` contract plus
  its ``See Note`` anchors, the mixed lambda-plus-box cascade (exactly
  one fully-unboxed clone, the consumed lambda dropped, the completed
  staging box dropped), and green ``JstgVerify`` runs. A revert loses
  the ``ConRhs`` prune and fails here.
* positive (``+``): the general mechanism fires beyond the cascade (an
  unrelated dead unticked box drops on rebuild while a live box
  survives), and the wired ``default`` pipeline carries the facade end
  to end with byte-identical execution (``entry 10 20 5 = 340``) through
  the committed ``KnownHofDeadBoxPruneCheck`` -- in BOTH the default
  ``-Xverify:all`` mode and the ``-Xint`` counters mode.
* negative (``-``): every refusal shape fails closed -- ticked boxes,
  extra-used boxes, recursive-group boxes, and ticked lambdas are all
  kept while specialization still fires around them, and ``-O0``
  (``none``) returns the document unchanged.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/KnownHofDeadBoxPruneCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

# Neighboring checks that must stay green around this lane.
PAP_FWD_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PapForwardSpliceCheck.java"
WAVE42_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42PapSaturationFastpathCheck.java"
WAVE20_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave20PapCoalesceAndCombinatorWidenCheck.java"

# Files this slice may touch; everything else must stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java",
    "jvm/compiler/test/ghcjvm/compiler/KnownHofDeadBoxPruneCheck.java",
    "tests/bench/test_perf_pap_tak_opt_triad.py",
}
FORBIDDEN_TOUCHED = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java",
    "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
    "jvm/rts/src/ghcjvm/rts/RealFastOps.java",
    "jvm/rts/src/ghcjvm/rts/MutVar.java",
    "jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java",
    "jvm/rts/src/ghcjvm/rts/ListOps.java",
    "jvm/rts/src/ghcjvm/rts/Fiber.java",
)

# Workload ids that must never shape the repaired lane (INV-QUAL-006:
# zero workload special-casing). Variant-qualified forms (``tak:``,
# ``fusion:``) avoid English false positives (``taken``, ``confusion``,
# the emission-time fusion contract). Comments are stripped before
# scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "tak:",
    "fusion:",
    "nofib",
    "sieve",
    "spectral",
    "bignum",
    "collatz",
    "nqueens",
    "rbtree",
    "rb-tree",
    "BenchmarkHarness",
    "bench.json",
)

# Regression markers: the Note contract plus its anchors.
REGRESSION_MARKERS = (
    "Note [Dead constructor-box pruning]",
    "See Note [Dead constructor-box pruning]",
    "dead-bind-drop",
    "dropDeadBinds",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok dbp: regression drops the completed staging box",
    "ok dbp: general dead box drops on rebuild",
    "ok dbp: default pipeline drops the staging box",
    "ok dbp: pre/post agree",
    "ok loader-dbp-post",
    "PASS KnownHofDeadBoxPruneCheck",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok dbp: ticked box survives the sweep",
    "ok dbp: extra-used box survives",
    "ok dbp: recursive-group box survives",
    "ok dbp: ticked lambda survives the sweep",
    "ok dbp: none is identity",
)

XINT_COUNTERS = ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


def _jdk() -> tuple[str, str] | None:
    javac = shutil.which("javac")
    java = shutil.which("java")
    if javac is None or java is None:
        return None
    try:
        probe = subprocess.run(
            [javac, "-version"], capture_output=True, text=True, timeout=60)
        probe2 = subprocess.run(
            ["java", "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0 or probe2.returncode != 0:
        return None
    return javac, java


def _strip_comments(text: str) -> str:
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


def _method_body(text: str, entry: str) -> str:
    anchor = text.index(entry)
    depth = 0
    start = text.index("{", anchor)
    for i in range(start, len(text)):
        if text[i] == "{":
            depth += 1
        elif text[i] == "}":
            depth -= 1
            if depth == 0:
                return text[start:i + 1]
    raise AssertionError("unbalanced braces for " + entry)


def _git_root() -> Path | None:
    if not (ROOT / ".git").exists():
        return None
    try:
        probe = subprocess.run(
            ["git", "rev-parse", "--show-toplevel"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0:
        return None
    return Path(probe.stdout.strip())


def _touched_files() -> list[str] | None:
    if _git_root() is None:
        return None
    try:
        probe = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=all"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0:
        return None
    files: list[str] = []
    for line in probe.stdout.splitlines():
        line = line.strip()
        if not line:
            continue
        path = line[2:].strip() if len(line) > 3 else ""
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        if path:
            files.append(path)
    return files


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac one check against the built modules (no gradle)."""
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    javac, _ = jdk
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "-cp", str(ROOT / ".build/jvm/rts") + ":" + str(ROOT / ".build/jvm/compiler"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra_args: list[str] | None = None) -> str:
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    _, java = jdk
    run = subprocess.run(
        [java, "-Xmx1g", "-Xverify:all", *(extra_args or []),
         "-cp", str(classes) + ":" + str(ROOT / ".build/jvm/rts") + ":"
         + str(ROOT / ".build/jvm/compiler") + ":" + str(ROOT / ".build/jvm/compiler-test"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class SourcePins(unittest.TestCase):
    """The Note contract and its anchors exist and stay general."""

    def test_note_anchor_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("Note [Dead constructor-box pruning]", text)

    def test_note_anchor_bidirectional(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertGreaterEqual(text.count("Note [Dead constructor-box pruning]"), 2)
        self.assertGreaterEqual(text.count("See Note [Dead constructor-box pruning]"), 2)

    def test_prune_gate_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("droppableBox", text)
        self.assertIn("ticks().isEmpty()", text)
        self.assertIn("dead-bind-drop", text)

    def test_stays_general(self) -> None:
        """No benchmark/symbol special-casing in the repaired lane.

        Only code literals count: comments are stripped first, and the
        scan covers the Note block plus the sweep body. Variant-qualified
        workload ids (``tak:``, ``fusion:``) keep English words like
        ``taken`` and the emission-time fusion contract out of scope.
        """
        text = PASS.read_text(encoding="utf-8")
        note = text[text.index("Note [Dead constructor-box pruning]"):
                     text.index("private record LamDef")]
        lane = note + _method_body(text, "private static LetE dropDeadBinds(LetE let)")
        code = _strip_comments(lane)
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, code, token + " in repaired lane")
        check_text = _strip_comments(CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, check_text, token + " in Java check")

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("Dead constructor-box pruning",
                      "KnownHofDeadBoxPruneCheck",
                      "PASS KnownHofDeadBoxPruneCheck"):
            self.assertIn(token, flat)

    def test_no_new_system_properties_or_flags(self) -> None:
        for path in (PASS, CHECK):
            with self.subTest(path=path.name):
                text = path.read_text(encoding="utf-8")
                self.assertNotIn("System.getProperty", text)
                self.assertNotIn("System.getenv", text)
                self.assertNotIn("-Dghcjvm", text)

    def test_scope_compare(self) -> None:
        """Only this slice's files are touched; forbidden files stay clean."""
        touched = _touched_files()
        if touched is None:
            self.skipTest("no git worktree")
        assert touched is not None
        for path in touched:
            self.assertIn(path, ALLOWED_TOUCHED, "unexpected touched file: " + path)
        for path in ALLOWED_TOUCHED:
            self.assertIn(path, touched, "missing slice file: " + path)
        for path in FORBIDDEN_TOUCHED:
            self.assertNotIn(path, touched, "forbidden file touched: " + path)

    def test_flag_sprawl_no_new_flags_from_this_lane(self) -> None:
        # The registry audit is red on the base tree for pre-existing
        # drift owned by other tracks; regenerating it is out of scope
        # for this lane. What this lane must guarantee is zero NEW
        # flags: the audit must report no unknown/new flag and no
        # problem line touching this lane's files.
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
            for token in ("deadbox", "dead-box", "hofspec", "knownhof",
                          "known-hof"):
                self.assertNotIn(token, low,
                                 f"audit problem touches this lane: {line}")


class JavaDeadBoxCheck(unittest.TestCase):
    """Live run of the new check, both JVM modes."""

    def test_check_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="deadbox-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            out = _run_check(classes, "ghcjvm.compiler.KnownHofDeadBoxPruneCheck")
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out)
        self.assertIn("PASS KnownHofDeadBoxPruneCheck", out)

    def test_check_live_xint_counters(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="deadboxx-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            out = _run_check(classes, "ghcjvm.compiler.KnownHofDeadBoxPruneCheck",
                             XINT_COUNTERS)
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out)
        self.assertIn("PASS KnownHofDeadBoxPruneCheck", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: neighboring Pap checks stay green, both modes."""

    def _live(self, check: Path, main: str, tail: str,
              extra_args: list[str] | None = None) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="deadboxret-") as tmp:
            classes = _build_check(Path(tmp), check)
            out = _run_check(classes, main, extra_args)
        self.assertIn(tail, out)

    def test_pap_forward_splice_live(self) -> None:
        self._live(PAP_FWD_CHECK, "ghcjvm.compiler.PapForwardSpliceCheck",
                   "pap-forward-splice-cases ok")

    def test_pap_forward_splice_live_xint_counters(self) -> None:
        self._live(PAP_FWD_CHECK, "ghcjvm.compiler.PapForwardSpliceCheck",
                   "pap-forward-splice-cases ok", XINT_COUNTERS)

    def test_wave42_pap_saturation_live(self) -> None:
        self._live(WAVE42_CHECK, "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
                   "ok w42-refuse-arity0")

    def test_wave42_pap_saturation_live_xint_counters(self) -> None:
        self._live(WAVE42_CHECK, "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
                   "ok w42-refuse-arity0", XINT_COUNTERS)

    def test_wave20_pap_coalesce_live(self) -> None:
        self._live(WAVE20_CHECK, "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
                   "ok w20-gate-legcounted")

    def test_wave20_pap_coalesce_live_xint_counters(self) -> None:
        self._live(WAVE20_CHECK, "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
                   "ok w20-gate-legcounted", XINT_COUNTERS)


if __name__ == "__main__":
    unittest.main()
