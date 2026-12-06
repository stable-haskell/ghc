# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel-w166 compiler-ABI slice.

``CompilerAbiCheck`` carried one red non-sparse leg on this worktree: the
A8T-2 structural guard failed with ``at least one Primops.spec in OpE:
count=0`` (16 failures total including the sparse-artifact legs).

Root cause, in ``jvm/compiler/src`` (no test or oracle touched): the B3
front-ops throughput refactor replaced the primop arm's supported-probe
plus ``Primops.spec`` re-lookup with a single ``Primops.specOrNull``
call. Behavior and lookup count are unchanged, but the OpE arm no longer
contains the literal ``Primops.spec(`` text, so the A8T-2 guard -- which
requires at least one Spec call inside ``case "primop"`` -- went blind:
its every-Spec-after-primop leg is vacuous at count zero and a future
Spec lookup added to the foreign/primcall arms would go undetected. The
primop arm now resolves its Spec with one ``Primops.spec`` call whose
``IllegalArgumentException`` (thrown only for unknown names) converts to
the exact historical refusal; the B3 single-lookup budget is unchanged.
See Note [A8T-2 Spec anchor] in ``Admission``.

Scope: static pins over the repaired source plus runtime legs over the
affected Java checks. The full ``CompilerAbiCheck`` run stays a measured
gate (one bounded run asserting the A8T-2 legs are gone and the count
strictly decreased).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the A8T-2 symptoms are gone -- the single-lookup ``spec``
  anchor and its ``Note`` / ``See Note`` pair are present, and a bounded
  ``CompilerAbiCheck`` run reports no ``FAIL A8T-2`` leg with a strictly
  smaller failure count than the 16-leg pre-fix baseline.
* positive (``+``): supported primops admit exactly as before -- the
  ``+#`` / ``catch#`` / ``maskAsyncExceptions#`` / ``newArray#`` admit and
  Spec-shape legs stay green in the same ``CompilerAbiCheck`` run, and the
  guard's every-Spec-after-primop leg is green (non-vacuous).
* negative (``-``): unknown primops still refuse loudly -- the
  ``frobnicator#`` true-cause leg stays green (refused manifest row plus
  ``Linker`` refusal), the ``Primops.spec(`` anchor appears only after
  ``case "primop"`` (never in the foreign/primcall arms), and only
  ``IllegalArgumentException`` is converted to the historical refusal.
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
ADMISSION = COMPILER_SRC / "Admission.java"

# Pre-fix baseline on this worktree: 16 CompilerAbiCheck failures, one of
# them the A8T-2 anchor leg. The gate below pins the strict decrease.
PRE_FIX_FAILURE_COUNT = 16
A8T2_FAIL_LEGS = (
    "A8T-2: at least one Primops.spec in OpE",
    "A8T-2: every Primops.spec after case primop",
)


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _built_classes() -> Path | None:
    build = ROOT / ".build" / "jvm"
    probe = (build / "compiler-test" / "ghcjvm" / "compiler"
             / "CompilerAbiCheck.class")
    if probe.is_file():
        return build
    return None


_ABI_PROC: subprocess.CompletedProcess | None = None


def _abi_once(timeout_s: int = 600) -> subprocess.CompletedProcess:
    """One shared bounded CompilerAbiCheck run for the runtime legs."""
    global _ABI_PROC
    if _ABI_PROC is None:
        java = _java()
        build = _built_classes()
        assert java is not None and build is not None
        cp = ":".join(str(build / m) for m in ("rts", "compiler",
                                               "compiler-test"))
        cmd = [java, "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp,
               "ghcjvm.compiler.CompilerAbiCheck"]
        _ABI_PROC = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                   text=True, timeout=timeout_s)
    return _ABI_PROC


def _primop_arm(text: str) -> str:
    """Source slice of the first OpE arm up to its CaseE arm (the guard's region)."""
    ope = text.index("case OpE op ->")
    case_e = text.index("case CaseE c ->", ope)
    return text[ope:case_e]


class W166RegressionTests(unittest.TestCase):
    """Regression leg: the A8T-2 anchor is restored and the leg is gone."""

    def test_note_anchors_present(self) -> None:
        text = read(ADMISSION)
        self.assertIn("Note [A8T-2 Spec anchor]", text)
        self.assertIn("See Note [A8T-2 Spec anchor]", text)

    def test_single_spec_lookup_in_primop_arm(self) -> None:
        text = read(ADMISSION)
        region = _primop_arm(text)
        primop = region.index('case "primop"')
        # Exactly one literal Spec lookup, after the primop case: the
        # single-lookup anchor the guard requires.
        self.assertEqual(region.count("Primops.spec("), 1,
                         "regression: Spec anchor lost or duplicated")
        self.assertGreater(region.index("Primops.spec("), primop,
                           "regression: Spec anchor outside primop arm")
        self.assertNotIn("specOrNull", region,
                         "regression: stale probe still in OpE arm")

    def test_compiler_abi_check_has_no_a8t2_failures(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _abi_once()
        out = proc.stdout + proc.stderr
        for leg in A8T2_FAIL_LEGS:
            self.assertNotIn("FAIL " + leg, out,
                             f"regression: A8T-2 leg still red: {leg}")
        m = re.search(r"^failed: \[(.*?)\]", out,
                      flags=re.DOTALL | re.MULTILINE)
        self.assertIsNotNone(m, "regression: no CompilerAbiCheck summary")
        failed = m.group(1)
        for leg in A8T2_FAIL_LEGS:
            self.assertNotIn(leg, failed,
                             f"regression: A8T-2 leg still failing: {leg}")
        names = [line.split(":", 1)[0].strip()
                 for line in failed.splitlines() if line.strip()]
        self.assertLess(len(names), PRE_FIX_FAILURE_COUNT,
                        f"regression: failure count did not decrease: {names}")


class W166PositiveTests(unittest.TestCase):
    """Positive leg: supported primops admit exactly as before."""

    def test_guard_legs_green(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _abi_once().stdout + _abi_once().stderr
        self.assertIn("ok A8T-2: at least one Primops.spec in OpE", out,
                      "positive: Spec anchor leg lost")
        self.assertIn("ok A8T-2: every Primops.spec after case primop", out,
                      "positive: Spec placement leg lost")

    def test_supported_primop_legs_green(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _abi_once().stdout + _abi_once().stderr
        for leg in ("ok spec: +# arity 2",
                    "ok admit: +# with two int lits",
                    "ok admit: maskAsyncExceptions# GHC shape",
                    "ok admit: catch# wrong arity",
                    "ok admit: newArray# GHC shape"):
            self.assertIn(leg, out, f"positive: admit leg lost: {leg}")

    def test_single_lookup_budget_kept(self) -> None:
        # The B3 single-probe budget survives: exactly one lookup call in
        # the primop arm (no supported-probe plus re-lookup pair).
        text = read(ADMISSION)
        region = _primop_arm(text)
        primop = region.index('case "primop"')
        tail = region[primop:]
        self.assertNotIn("Primops.supported(", tail,
                         "positive: double lookup reintroduced")


class W166NegativeTests(unittest.TestCase):
    """Negative leg: unknown primops still refuse loudly with the true cause."""

    def test_unknown_primop_still_refused(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        out = _abi_once().stdout + _abi_once().stderr
        self.assertIn("wave5-closure[refused true cause]: ok", out,
                      "negative: unknown-primop true-cause refusal lost")

    def test_spec_anchor_absent_from_foreign_arms(self) -> None:
        text = read(ADMISSION)
        region = _primop_arm(text)
        primop = region.index('case "primop"')
        head = region[:primop]
        # The foreign/primcall prefix of the OpE arm must not resolve Specs.
        self.assertNotIn("Primops.spec(", head,
                         "negative: Spec lookup outside primop arm")

    def test_only_unknown_names_convert(self) -> None:
        # Only IllegalArgumentException (Primops.spec's unknown-name
        # signal) converts to the historical refusal; broader catches
        # would mask real defects.
        text = read(ADMISSION)
        anchor = text.index("spec = Primops.spec(opName)")
        window = text[anchor:anchor + 400]
        self.assertIn("catch (IllegalArgumentException", window,
                      "negative: refusal conversion not IAE-precise")
        self.assertIn('refuse("primop " + opName + " is not supported")',
                      window, "negative: historical refusal text changed")


if __name__ == "__main__":
    unittest.main()
