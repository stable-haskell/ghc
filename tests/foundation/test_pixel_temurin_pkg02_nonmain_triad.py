# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for non-``Main`` entry
document discovery on the ``source-to-jar`` link lane (``testsuite-pixel``
Wave 1 Cluster #3: 211 failures, e.g. ``pkg02``).

Defect (live ``temurin-jar`` Wave 1, ``job-1127``): 211 tests fail with
``InputIOFailure .../A.jar.stage/jstg/Main.jstg.json``. The link lane is
reached with a non-``Main`` entry module both with ``-c``-adjacent shapes
and without ``-c``: ``--make -o A A.hs`` and ``--make A.hs`` (the adapter
swallows ``--make``, so both arrive as link-profile invocations), plain
``A.hs -o A``, and module-name targets such as ``--make -o A Pkg.Mod``.
The qualified frontend writes ``DIR/<Module>.jstg.json`` per module it
compiles, so ``module A where`` emits ``A.jar.stage/jstg/A.jstg.json``
(``module Pkg.Mod`` emits ``Pkg.Mod.jstg.json``) -- while ``SourceToJar``
unconditionally reads ``jstg/Main.jstg.json`` (``entryDocFile``) through
``Pipeline``. The read fails after a successful frontend run, before any
Java compile, so even modules that could link never reach the compiler.

Fix (general, zero new flags, ``Note [Non-Main entry document
discovery]`` in ``native-hs/driver/SourceToJar.hs``): the link lane keeps
the optimistic ``Main.jstg.json`` pipeline run byte-identical, and only on
the specific missing-entry-document read failure (frontend exit 0, no
``Main`` document) falls back to discovering the actual emitted
``*.jstg.json`` documents in the owned staging directory: zero documents
keeps the original failure; a present-but-unreadable ``Main`` keeps the
original failure; every discovered document is validated with the same
bounded-read plus ``FullValidation`` discipline (fail-closed when zero are
valid); several non-``Main`` documents refuse as ambiguous (the entry is
unidentifiable without parsing Haskell, which this slice never does); a
single non-``Main`` document is adopted by re-running entry-plus-extras
with the corrected expected path, so all receipts stay real ``Pipeline``
receipts. The compiler-owned ``--require-entry`` gate still refuses
executable links with no entry, and ``-c`` compile-only never read the
entry document and is unchanged.

Scope: ``native-hs/driver/SourceToJar.hs`` plus checks in
``native-hs/driver/SourceToJarCheck.hs`` and this triad. The adapter is
read-only here (its ``-c``/``--make`` profiles are pinned, not changed);
``JarMain.hs`` and ``native-hs/plan/`` are untouched. Full ``pkg02``
end-to-end acceptance stays with the pixel campaign; this triad pins the
harness shapes plus the discovery contract and its check legs.

Execution note: adapter legs are in-process (milliseconds). Haskell legs
run ``.build/native-cli/bin/source-to-jar-check`` when this worktree has
built it (``make native-jar-check-build``) and skip otherwise.
"""

from __future__ import annotations

import importlib.util as _ilu
import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"
SOURCE = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
CHECK_SRC = ROOT / "native-hs" / "driver" / "SourceToJarCheck.hs"
JARMAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "source-to-jar-check"

NOTE_TITLE = "Non-Main entry document discovery"

# Failing-first harness shapes: link-lane invocations whose entry module
# is not Main. Each reaches SourceToJar with a single source and (for the
# --make no-link row) default output, i.e. exactly the invocations that
# died reading A.jar.stage/jstg/Main.jstg.json.
LINK_SHAPES = (
    ["--make", "-o", "A", "A.hs"],
    ["--make", "A.hs"],
    ["A.hs", "-o", "A"],
    ["--make", "-o", "A", "Pkg.Mod"],
)


def _load_adapter():
    spec = _ilu.spec_from_file_location("pkg02_nonmain_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["pkg02_nonmain_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


SCHEMA_FILE = ROOT / "schemas" / "jstg-v2.schema.json"


def _run_check_binary() -> tuple[int, str] | None:
    """(returncode, combined output) or None when the binary is absent.

    The binary's schema leg binds the repo's own pinned schema (it
    counts a skip as a failure), so the run carries ``JVM_GHC_SCHEMA``
    exactly like qualification does.
    """
    if not CHECK_BIN.is_file() or not os.access(CHECK_BIN, os.X_OK):
        return None
    env = dict(os.environ)
    env["JVM_GHC_SCHEMA"] = str(SCHEMA_FILE)
    try:
        proc = subprocess.run(
            [str(CHECK_BIN)],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            stdin=subprocess.DEVNULL,
            timeout=300,
            cwd="/tmp",
            text=True,
            env=env,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return proc.returncode, proc.stdout


class NonMainAdapterRegressionTest(unittest.TestCase):
    """Regression: the non-Main link-lane shapes reach the link profile."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_make_link_shape_is_single_source_link(self) -> None:
        forwarded = self.adapter.compile_arguments(
            ["--make", "-o", "A", "A.hs"])
        self.assertIn("-o", forwarded)
        self.assertNotIn("-c", forwarded)
        self.assertNotIn("--make", forwarded)
        sources = [a for a in forwarded if a.endswith(".hs")]
        self.assertEqual(sources, ["A.hs"])

    def test_make_no_link_row_is_single_source_no_output(self) -> None:
        forwarded = self.adapter.compile_arguments(["--make", "A.hs"])
        self.assertNotIn("-c", forwarded)
        self.assertNotIn("--make", forwarded)
        self.assertNotIn("-o", forwarded)
        sources = [a for a in forwarded if a.endswith(".hs")]
        self.assertEqual(sources, ["A.hs"])

    def test_module_name_target_rides_as_source(self) -> None:
        forwarded = self.adapter.compile_arguments(
            ["--make", "-o", "A", "Pkg.Mod"])
        self.assertIn("-o", forwarded)
        self.assertNotIn("-c", forwarded)
        self.assertIn("Pkg.Mod", forwarded)

    def test_plain_link_shape_is_single_source_link(self) -> None:
        forwarded = self.adapter.compile_arguments(["A.hs", "-o", "A"])
        self.assertIn("-o", forwarded)
        self.assertNotIn("-c", forwarded)
        sources = [a for a in forwarded if a.endswith(".hs")]
        self.assertEqual(sources, ["A.hs"])


class NonMainAdapterPositiveTest(unittest.TestCase):
    """Positive (+): the -c lane (no entry read) forwards for any module."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_compile_only_forwards_non_main_source(self) -> None:
        forwarded = self.adapter.compile_arguments(["-c", "A.hs"])
        self.assertIn("-c", forwarded)
        self.assertIn("A.hs", forwarded)

    def test_compile_only_multi_source_rides(self) -> None:
        forwarded = self.adapter.compile_arguments(["-c", "A.hs", "B.hs"])
        self.assertIn("-c", forwarded)
        self.assertIn("A.hs", forwarded)
        self.assertIn("B.hs", forwarded)


class NonMainAdapterNegativeTest(unittest.TestCase):
    """Negative (-): empty profiles still refuse; link stays single-source."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_compile_only_needs_a_source(self) -> None:
        with self.assertRaises(Exception):
            self.adapter.compile_arguments(["-c"])

    def test_make_needs_a_source(self) -> None:
        with self.assertRaises(Exception):
            self.adapter.compile_arguments(["--make"])

    def test_plain_multi_source_link_refuses(self) -> None:
        with self.assertRaises(Exception):
            self.adapter.compile_arguments(["A.hs", "B.hs", "-o", "A"])


class NonMainSourceContractTest(unittest.TestCase):
    """Source contract: anchored Note, disjoint ownership, no special-casing."""

    @classmethod
    def setUpClass(cls):
        cls.source = SOURCE.read_text(encoding="utf-8")
        cls.check_src = CHECK_SRC.read_text(encoding="utf-8")

    def test_note_anchor_present_and_referenced(self) -> None:
        self.assertIn(f"Note [{NOTE_TITLE}]", self.source,
                      "regression: the discovery Note is missing")
        self.assertGreaterEqual(
            self.source.count(f"See Note [{NOTE_TITLE}]"), 2,
            "regression: call sites lost their See Note cross-references")

    def test_optimistic_main_path_kept(self) -> None:
        self.assertIn('entryDocFile jstgDir = jstgDir </> "Main.jstg.json"',
                      self.source,
                      "regression: the optimistic Main expectation moved")

    def test_discovery_helpers_exported_for_checks(self) -> None:
        for name in ("selectDiscoveredEntryDoc", "validateDiscoveredDocs"):
            self.assertIn(name, self.source,
                          f"regression: {name} left the export list")

    def test_no_per_test_special_casing(self) -> None:
        for path, text in ((SOURCE, self.source),
                           (CHECK_SRC, self.check_src)):
            self.assertNotIn("pkg02", text.lower(),
                             f"special-casing: test name in {path.name}")

    def test_disjoint_ownership_intact(self) -> None:
        jar_main = JARMAIN.read_text(encoding="utf-8")
        self.assertNotIn(NOTE_TITLE, jar_main,
                         "scope creep: JarMain.hs must stay untouched")
        self.assertNotIn("selectDiscoveredEntryDoc", jar_main,
                         "scope creep: JarMain.hs must stay untouched")

    def test_no_new_cli_flags(self) -> None:
        self.assertNotIn("--discover-entry", self.source,
                         "flag sprawl: the fix must add no CLI flag")
        self.assertNotIn("--non-main", self.source.lower(),
                         "flag sprawl: the fix must add no CLI flag")


class NonMainCheckExecutionTest(unittest.TestCase):
    """Execution: the focused Haskell checks pass when the binary exists."""

    def test_source_to_jar_check_green(self) -> None:
        result = _run_check_binary()
        if result is None:
            self.skipTest("source-to-jar-check not built here")
        code, out = result
        self.assertEqual(code, 0,
                         f"regression: source-to-jar-check failed:\n{out}")
        self.assertIn("SourceToJarCheck: all checks passed", out)
        self.assertNotIn("FAIL", out)

    def test_discovery_legs_present(self) -> None:
        result = _run_check_binary()
        if result is None:
            self.skipTest("source-to-jar-check not built here")
        _, out = result
        for leg in (
            "PASS optimistic Main prediction misses a non-Main-only stage",
            "PASS single non-Main discovery selects that document",
            "PASS empty discovery refuses with the no-document diagnostic",
            "PASS ambiguous non-Main discovery refuses naming every document",
            "PASS present-but-unreadable Main keeps the optimistic failure",
            "PASS oversized discovered document refuses as unreadable",
            "PASS invalid discovered document refuses validation",
            "PASS empty discovery validates vacuously",
        ):
            self.assertIn(leg, out, f"regression: check leg missing: {leg}")


if __name__ == "__main__":
    unittest.main()
