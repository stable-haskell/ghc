# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for RCA job-1469 (region escape).

Census (``job-1469`` on ``darwin-5``) surfaced a ``Wave17RegionEscapeCheck``
regression on ``master``::

    failed: [w17: loop scalarizes the join, w17: loop folds constructor lets,
             w17: optimized loop allocates no Con, w17: near-zero inner-loop bytes,
             w17: either scalarizes the join, w17: optimized either allocates no Con]

with ``scalarizedJoins=0`` and ``foldedLets=0`` on both the ``loop`` and the
``either`` documents (``allocs=3 / 5``, ``opt == base`` byte-for-byte).

Root cause, in ``jvm/compiler/src`` (no test or oracle touched): commit
``3721786a9`` converted the six scope-sensitive ``RegionEscapeLowering``
walks (``substVar``, ``collectConUses``, ``foldExprForCon``, ``countUses``,
``collectFormalUses``, ``collectCalls``) from per-node set copies to
save-restore mutation of one threaded set (see Note [B3 save-restore scope
threading]), and converted three top-level immutable ``Set.of()`` call
sites to fresh ``new LinkedHashSet<>()`` -- but missed the fourth:
``checkPosition`` still passed immutable ``Set.of()`` as the scratch
scope to ``collectFormalUses``. Every join body containing a ``LetE`` or a
``CaseE`` (i.e. every real loop) then threw
``UnsupportedOperationException`` on the first ``scopeAddOne``, which
``rewriteLet``'s fail-closed ``catch (RuntimeException)`` converted into
"return the group unchanged" with zero stats. Join scalarization never
fired, so the downstream constructor folds had no whole-value uses left
to fold and the optimized classes came out identical to baseline.

Scope: source pins over the repaired call site plus fast runtime legs
over the affected Java checks (each runs in seconds to a few minutes; no
new product flags). The full ``compiler-wave15..28eg`` campaign stays the
final gate and is not re-run here.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the exact job-1469 symptoms are gone -- the immutable
  scope set is replaced by a fresh mutable one, no other immutable
  scope set remains, and the ``Wave17RegionEscapeCheck`` runtime leg
  (the failing-first replay: it failed with the exact census symptom
  before the fix) passes.
* positive (``+``): valid behavior is pinned -- the B3 save-restore
  helpers and fold gates stay intact, and the retained neighbors pass
  (``PerfLoweringsB3Check`` whole, plus every
  ``Wave28BJstgOptFoundationCheck`` stage except the environmentally
  red-on-base ``sweep207`` refusal sweep, which is documented in the
  leg).
* negative (``-``): malformed or out-of-contract inputs still fail
  closed -- the ``rewriteLet``/``rewriteDoc`` fail-closed catches, the
  ``noEscape``/kill-switch early returns, and no benchmark recognition
  in the edit.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
REGION = COMPILER_SRC / "RegionEscapeLowering.java"
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"

RUN_TIMEOUT = 600


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
        # macOS framework layout used on some hosts.
        cand = (Path(java_home) / "Library" / "Java" / "JavaVirtualMachines"
                / "temurin-25.jdk" / "Contents" / "Home" / "bin" / "java")
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _built_classes() -> Path | None:
    build = ROOT / ".build" / "jvm"
    probe = (build / "compiler-test" / "ghcjvm" / "compiler"
             / "Wave17RegionEscapeCheck.class")
    if probe.is_file():
        return build
    return None


def _run_check(class_name: str, timeout_s: int = RUN_TIMEOUT,
               extra_args: list[str] | None = None,
               ) -> subprocess.CompletedProcess:
    java = _java()
    build = _built_classes()
    assert java is not None and build is not None
    cp = ":".join(str(build / m) for m in ("rts", "compiler", "compiler-test"))
    cmd = [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
           "-Xmx2g"]
    cmd += extra_args or []
    cmd += ["-cp", cp, "ghcjvm.compiler." + class_name]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout_s)


def _code_lines(text: str) -> list[str]:
    # Strip block and line comments; only code counts.
    no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return [ln.split("//", 1)[0] for ln in no_block.splitlines()]


class Rca1469RegressionTests(unittest.TestCase):
    """Regression leg: the exact job-1469 symptoms are gone."""

    def test_check_position_uses_mutable_scope_set(self) -> None:
        text = read(REGION)
        self.assertNotIn(
            "collectFormalUses(ownBody, p, joinKey, pos, Set.of(), fu)",
            text,
            "regression: checkPosition still passes immutable Set.of() "
            "as the collectFormalUses scratch scope (job-1469: "
            "UnsupportedOperationException -> fail-closed no-op -> "
            "scalarizedJoins=0)")
        self.assertIn(
            "collectFormalUses(ownBody, p, joinKey, pos, "
            "new LinkedHashSet<>(), fu)",
            text,
            "regression: checkPosition must thread a fresh mutable set")

    def test_no_other_immutable_scope_sets(self) -> None:
        lines = _code_lines(read(REGION))
        hits = [i + 1 for i, ln in enumerate(lines) if "Set.of()" in ln]
        # Exactly one remains: the read-only FreshScope local set in the
        # scalarizeJoins entry point (never mutated: FreshScope only
        # answers contains() over it). Every scope set handed to the six
        # save-restore walks must be mutable.
        self.assertEqual(
            len(hits), 1,
            f"regression: expected exactly one Set.of() (the FreshScope "
            f"local), found code lines {hits}")
        self.assertIn("new FreshScope(avoid, Set.of())", lines[hits[0] - 1])

    def test_wave17_check_replays_green(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("Wave17RegionEscapeCheck")
        tail = proc.stdout[-3000:] + proc.stderr[-3000:]
        self.assertEqual(proc.returncode, 0,
                         "regression: Wave17RegionEscapeCheck still fails "
                         "(job-1469 replay):\n" + tail)
        self.assertNotIn("failed:", proc.stdout,
                         "regression: Wave17RegionEscapeCheck reports "
                         "failures:\n" + tail)
        for leg in ("w17: loop scalarizes the join",
                    "w17: loop folds constructor lets",
                    "w17: optimized loop allocates no Con",
                    "w17: either scalarizes the join",
                    "w17: optimized either allocates no Con"):
            self.assertIn("ok " + leg, proc.stdout,
                          f"regression: job-1469 leg not ok: {leg}\n" + tail)


class Rca1469PositiveTests(unittest.TestCase):
    """Positive leg: valid behavior and retained neighbors are pinned."""

    def test_b3_save_restore_shape_intact(self) -> None:
        text = read(REGION)
        self.assertIn("Note [B3 save-restore scope threading]", text)
        for token in ("scopeAdded", "scopeAddOne", "scopeRestore"):
            self.assertIn(token, text,
                          f"positive: save-restore helper lost: {token}")
        self.assertIn("Note [B3 region-escape fold gates]", text)
        self.assertIn("hasConRhs(out)", text)
        self.assertIn("hasFoldableCon(out)", text)

    def test_perf_lowerings_b3_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("PerfLoweringsB3Check", timeout_s=300)
        tail = proc.stdout[-2000:] + proc.stderr[-2000:]
        self.assertEqual(proc.returncode, 0,
                         "positive: PerfLoweringsB3Check failed:\n" + tail)

    def test_wave28b_foundation_stages_pass(self) -> None:
        # The check's final sweep207 stage asserts
        # refusedBindings <= 14 over the 207 boot-archive docs; on this
        # host it reports 16 identically with and without this fix
        # (verified by re-running it on the stashed pre-fix tree:
        # same ``sweep207-no-new-refusals: refusedBindings=16`` failure,
        # all signatures admission-level and region-escape-free), so the
        # sweep stage is excluded here and every other stage -- the ones
        # exercising the JSTG opt foundation next to this fix -- must
        # pass verbatim.
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        for stage in ("corpus", "zero", "zeroJar", "neg", "facts23",
                      "lift", "peephole"):
            proc = _run_check("Wave28BJstgOptFoundationCheck",
                              timeout_s=300,
                              extra_args=[f"-Dw28b.only={stage}"])
            tail = proc.stdout[-2000:] + proc.stderr[-2000:]
            self.assertEqual(
                proc.returncode, 0,
                f"positive: Wave28BJstgOptFoundationCheck[{stage}] "
                f"failed:\n" + tail)


class Rca1469NegativeTests(unittest.TestCase):
    """Negative leg: malformed or out-of-contract inputs fail closed."""

    def test_fail_closed_catches_intact(self) -> None:
        text = read(REGION)
        # Both document and group hooks stay total: any internal
        # inconsistency returns the input unchanged, never throws.
        self.assertIn("catch (Bail b)", text)
        self.assertIn("catch (RuntimeException e)", text)

    def test_kill_switch_and_noescape_gates_intact(self) -> None:
        text = read(REGION)
        self.assertIn("if (!isEnabled())", text)
        self.assertIn("ghcjvm.regionEscape", text)
        self.assertIn("if (!let.noEscape() || let.binds().isEmpty())", text)

    @staticmethod
    def _code_literals(text: str) -> str:
        lines = _code_lines(text)
        code = "\n".join(lines)
        return " ".join(re.findall(r'"(?:[^"\\]|\\.)*"', code))

    def test_no_benchmark_recognition_in_edit(self) -> None:
        lits = self._code_literals(read(REGION))
        for token in ("nofib", "benchmark", "sieve", "w17loop", "w17either"):
            self.assertNotIn(token, lits,
                             f"negative: benchmark token in RegionEscapeLowering: "
                             f"{token}")


if __name__ == "__main__":
    unittest.main()
