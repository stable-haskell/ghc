# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``-package containers``
build-flag repair (Pixel ``w159``).

Defect: the ``native-plan-auto-check-build``,
``native-plan-auto-ast-check-build``,
``native-plan-target-lookup-check-build`` and
``native-plan-route-check-build`` recipes omitted ``-package containers``
while compiling under ``-hide-all-packages -Wall -Werror``. The closure
reaches ``NativePlanAuto.hs`` (see
Note [Derived $lifted worker provenance]), which imports
``Data.Map.Strict`` and ``Data.Set``, so the strict build fails instead
of producing the check binaries; the ``plan-auto-ast-check`` legs of the
``w156``/``hofspec`` triads then skip. Commit ``8ac99d007`` noted the
gap (the envelope/jar recipes already carry the flag) and built the two
plan-auto binaries with the recipe argv plus ``-package containers``.

Fix (this slice, ``Makefile`` only): insert ``-package containers``
right after ``-package base`` in exactly those four recipes, matching
the ``native-jar-build`` / ``boot-native-mint-build`` precedent. No
source, flag, or test-gate change.

Failing-first evidence: the regression leg below replays the exact
pre-fix package set against a probe mirroring the
``NativePlanAuto.hs`` imports (``Data.Map.Strict`` / ``Data.Set``) and
observes the hidden-package refusal, while the post-fix set compiles
the same probe clean.

Scope (``INV-TEST-001..004``): this triad pins the build slice -- the
four recipe argv lines, the load-bearing flag, and the four check
binaries running green. Decider semantics stay with the ``w156`` and
``hofspec`` triads; full end-to-end JAR acceptance stays with the
pixel campaign.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MAKEFILE = ROOT / "Makefile"
NATIVE_PLAN_AUTO_HS = ROOT / "native-hs" / "plan" / "NativePlanAuto.hs"

BUILD = ROOT / ".build"
BINARIES = (
    BUILD / "native-cli" / "bin" / "plan-auto-check",
    BUILD / "native-cli" / "bin" / "plan-auto-ast-check",
    BUILD / "native-cli" / "bin" / "plan-target-lookup-check",
    BUILD / "native-cli" / "bin" / "plan-route-check",
)

RECIPES = (
    "native-plan-auto-check-build",
    "native-plan-auto-ast-check-build",
    "native-plan-target-lookup-check-build",
    "native-plan-route-check-build",
)

FIXED_PACKAGE_LINE = (
    "-package base -package containers -package directory "
    "-package filepath -package unix -package bytestring -package text"
)
PREFIX_PACKAGE_LINE = (
    "-package base -package directory "
    "-package filepath -package unix -package bytestring -package text"
)

PROBE_SRC = """\
module Main where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

main :: IO ()
main = print (Map.size (Map.singleton "k" (1 :: Int)), Set.size (Set.singleton (1 :: Int)))
"""

BOGUS_PROBE_SRC = """\
module Main where

import NonexistentPlanProbeModule (probeMarker)

main :: IO ()
main = print probeMarker
"""

CHECK_TIMEOUT_S = 600
PROBE_TIMEOUT_S = 300


def run_child(argv: list[str], timeout_s: int) -> tuple[int, str]:
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def have_bin(path: Path) -> str | None:
    """None when the check binary is built here, else a skip reason."""
    if not path.is_file():
        return f"check binary not built here ({path.relative_to(ROOT)})"
    if not os.access(path, os.X_OK):
        return f"check binary not executable ({path.relative_to(ROOT)})"
    return None


def recipe_block(text: str, recipe: str) -> str:
    """Return the raw recipe block for ``recipe:`` (through the first blank line)."""
    lines = text.splitlines(keepends=True)
    start = next(i for i, line in enumerate(lines) if line.startswith(recipe + ":"))
    end = next(
        (i for i in range(start + 1, len(lines)) if lines[i].strip() == ""),
        len(lines),
    )
    return "".join(lines[start:end])


def find_ghc() -> Path | None:
    """Locate the pinned GHC oracle, else ``ghc`` on PATH, else None."""
    pinned = os.environ.get(
        "PINNED_GHC",
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
    )
    if pinned and Path(pinned).is_file():
        return Path(pinned)
    which = shutil.which("ghc")
    return Path(which) if which else None


def compile_probe(ghc: Path, workdir: Path, source: str, extra_packages: list[str]) -> tuple[int, str]:
    """Compile a probe module under the recipe-like strict argv."""
    workdir.mkdir(parents=True, exist_ok=True)
    probe = workdir / "Probe.hs"
    probe.write_text(source, encoding="utf-8")
    argv = (
        [str(ghc), "--make", "-Wall", "-Werror", "-hide-all-packages"]
        + extra_packages
        + [
            str(probe),
            "-outputdir", str(workdir / "obj"),
            "-o", str(workdir / "probe"),
        ]
    )
    return run_child(argv, PROBE_TIMEOUT_S)


class PlanAutoBuildPositiveTests(unittest.TestCase):
    """Positive (+) leg: the fixed recipes build, binaries run green."""

    def test_recipes_pin_containers(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        for recipe in RECIPES:
            with self.subTest(recipe=recipe):
                block = recipe_block(text, recipe)
                self.assertIn(
                    FIXED_PACKAGE_LINE,
                    block,
                    f"positive: {recipe} lost -package containers",
                )

    def test_check_binaries_pass(self) -> None:
        for binary in BINARIES:
            with self.subTest(binary=binary.name):
                reason = have_bin(binary)
                if reason is not None:
                    self.skipTest(reason)
                code, output = run_child([str(binary)], CHECK_TIMEOUT_S)
                self.assertEqual(code, 0, f"positive: {binary.name} refused:\n{output}")
                self.assertIn(
                    "passed",
                    output,
                    f"positive: {binary.name} printed no pass line:\n{output}",
                )


class PlanAutoBuildNegativeTests(unittest.TestCase):
    """Negative (-) leg: the flag is load-bearing, strictness intact."""

    def test_recipes_keep_strict_closure(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        for recipe in RECIPES:
            with self.subTest(recipe=recipe):
                block = recipe_block(text, recipe)
                for pin in ("-hide-all-packages", "-Wall -Werror", "--make"):
                    self.assertIn(
                        pin,
                        block,
                        f"negative: {recipe} weakened {pin}",
                    )

    def test_bogus_import_still_refused(self) -> None:
        ghc = find_ghc()
        if ghc is None:
            self.skipTest("no GHC oracle on PATH here")
        with tempfile.TemporaryDirectory(prefix="plan-auto-build-neg-") as tmp:
            code, output = compile_probe(
                ghc,
                Path(tmp),
                BOGUS_PROBE_SRC,
                ["-package", "base", "-package", "containers"],
            )
        self.assertNotEqual(
            code, 0, "negative: a bogus import compiled under the fixed argv"
        )


class PlanAutoBuildRegressionTests(unittest.TestCase):
    """Regression leg: the exact pre-fix argv gap is gone."""

    def test_prefix_package_line_gone(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        for recipe in RECIPES:
            with self.subTest(recipe=recipe):
                block = recipe_block(text, recipe)
                package_lines = [
                    line.strip()
                    for line in block.splitlines()
                    if line.strip().startswith("-package base ")
                ]
                self.assertTrue(
                    package_lines, f"regression: {recipe} has no -package line"
                )
                for line in package_lines:
                    self.assertNotEqual(
                        line.rstrip("\\").strip(),
                        PREFIX_PACKAGE_LINE,
                        f"regression: {recipe} still carries the pre-fix package set",
                    )

    def test_containers_importers_covered(self) -> None:
        text = NATIVE_PLAN_AUTO_HS.read_text(encoding="utf-8")
        for marker in (
            "import qualified Data.Map.Strict as Map",
            "import qualified Data.Set as Set",
        ):
            self.assertIn(
                marker,
                text,
                f"regression: {marker} moved out of NativePlanAuto.hs",
            )

    def test_probe_argv_delta(self) -> None:
        # Failing-first evidence: the pre-fix package set (no containers)
        # refuses the probe under -hide-all-packages while the fixed set
        # compiles the identical probe clean.
        ghc = find_ghc()
        if ghc is None:
            self.skipTest("no GHC oracle on PATH here")
        with tempfile.TemporaryDirectory(prefix="plan-auto-build-reg-") as tmp:
            pre_code, pre_output = compile_probe(
                ghc, Path(tmp) / "pre", PROBE_SRC, ["-package", "base"]
            )
            post_code, post_output = compile_probe(
                ghc,
                Path(tmp) / "post",
                PROBE_SRC,
                ["-package", "base", "-package", "containers"],
            )
        self.assertNotEqual(
            pre_code, 0, "regression: the pre-fix package set already compiles"
        )
        self.assertIn(
            "containers",
            pre_output.lower(),
            f"regression: pre-fix refusal names no hidden package:\n{pre_output}",
        )
        self.assertEqual(
            post_code, 0, f"regression: the fixed package set fails:\n{post_output}"
        )


if __name__ == "__main__":
    unittest.main()
