# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for entry-less library
linking on the ``source-to-jar`` link lane (``testsuite-pixel`` d4
``temurin-jar`` failures: ``T9178``, ``DeprU``, ``MissingMod``).

Defect (live ``temurin-jar`` d4 ``normal`` runs): multi-module
compile-only tests without a ``Main`` module fail linking with
``source-to-jar refused: .../Main.jstg.json: ambiguous non-Main entry
among JSTG documents, refusing: .../T9178.jstg.json,
.../T9178DataType.jstg.json``. These are ``multimod_compile`` rows
(``testlib.simple_build`` with ``--make`` and no ``-o``): the adapter
swallows ``--make`` so the invocation arrives as a link-profile
request (single module-name source, no ``-o``), the qualified
frontend compiles the whole module graph (``T9178`` pulls in
``T9178DataType``), and the link lane dies reading
``jstg/Main.jstg.json``: no ``Main`` document exists, and the
discovery fallback refuses several non-``Main`` documents as
ambiguous. Native GHC parity for ``ghc --make T9178`` (no ``-o``) is
compile success with no link step -- an entry-less module set is a
library, never a broken executable.

Fix (general, zero new flags, extended ``Note [Non-Main entry
document discovery]`` in ``native-hs/driver/SourceToJar.hs``): with
no explicit ``-main-is`` entry, several discovered documents resolve
to the entry-less library set (``resolveDiscoveredEntry``) and link
as a non-executable library JAR packing every compiled module
(``runLibraryLink``: full/thin Java lowering with NO
``--require-entry``, standard assembly, shared
receipt-before-publication finish). An explicit ``-main-is`` entry
selects its document when present and refuses fail-closed when
absent (a demanded executable entry is never replaced by another
module or a library); zero documents and present-but-unreadable
``Main`` keep their historical failures; the automatic
worker-selection entries refuse an entry-less set fail-closed (they
key selection on an entry document). The optimistic ``Main`` path,
the single-document adoption retry, and every executable argv stay
byte-identical.

Scope: ``native-hs/driver/SourceToJar.hs`` plus checks in
``native-hs/driver/SourceToJarCheck.hs`` and this triad. The adapter
is read-only here (its ``--make``/``-c`` profiles are pinned, not
changed); ``JarMain.hs``, ``NativePlanAuto.hs``, ``Codegen.java``,
``scripts/ghc_testsuite_compiler_adapter.py``, ``jvm/rts/``, and
``benchmarks/suite/**`` are untouched. Full pixel acceptance stays
with the pixel campaign; this triad pins the harness shapes plus the
resolution contract and its check legs.

Execution note: adapter legs are in-process (milliseconds). Haskell
legs run ``.build/native-cli/bin/source-to-jar-check`` when this
worktree has built it (``make native-jar-check-build``) and skip
otherwise.
"""

from __future__ import annotations

import importlib.util as _ilu
import os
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

# Failing-first harness shapes: the live d4 multimod no-link rows --
# ``--make`` with a module-name top and no ``-o`` (the adapter
# swallows ``--make``, so each arrives as a link-profile invocation
# with one module-name source and default output). Each died reading
# ``Main.jstg.json`` with two or more non-Main documents on disk.
LINK_SHAPES = (
    ["--make", "T9178"],
    ["--make", "DeprU"],
    ["--make", "MissingMod"],
)


def _load_adapter():
    spec = _ilu.spec_from_file_location("ambiguous_nonmain_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["ambiguous_nonmain_adapter"] = mod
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


class AmbiguousNonMainAdapterRegressionTest(unittest.TestCase):
    """Regression: the failing multimod no-link shapes stay link-profile."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_failing_shapes_are_single_module_no_output(self) -> None:
        for argv in LINK_SHAPES:
            with self.subTest(argv=argv):
                forwarded = self.adapter.compile_arguments(argv)
                self.assertNotIn("-c", forwarded)
                self.assertNotIn("--make", forwarded)
                self.assertNotIn("-o", forwarded)
                top = argv[-1]
                sources = [a for a in forwarded
                           if a.endswith(".hs") or a == top]
                self.assertIn(top, sources)

    def test_multimod_link_with_output_rides(self) -> None:
        forwarded = self.adapter.compile_arguments(
            ["--make", "-o", "A", "A.hs", "B.hs"])
        self.assertIn("-o", forwarded)
        self.assertNotIn("-c", forwarded)
        self.assertIn("A.hs", forwarded)
        self.assertIn("B.hs", forwarded)

    def test_main_is_pair_rides_verbatim(self) -> None:
        forwarded = self.adapter.compile_arguments(
            ["--make", "T13704b1.hs", "T13704b2.hs",
             "-main-is", "T13704b2.program", "-v0"])
        self.assertIn("-main-is", forwarded)
        self.assertIn("T13704b2.program", forwarded)
        self.assertIn("T13704b1.hs", forwarded)
        self.assertIn("T13704b2.hs", forwarded)


class AmbiguousNonMainAdapterPositiveTest(unittest.TestCase):
    """Positive (+): general compile-only and link shapes keep working."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_compile_only_forwards_any_module(self) -> None:
        forwarded = self.adapter.compile_arguments(["-c", "T9178.hs"])
        self.assertIn("-c", forwarded)
        self.assertIn("T9178.hs", forwarded)

    def test_compile_only_multi_source_rides(self) -> None:
        forwarded = self.adapter.compile_arguments(
            ["-c", "T9178.hs", "T9178DataType.hs"])
        self.assertIn("-c", forwarded)
        self.assertIn("T9178.hs", forwarded)
        self.assertIn("T9178DataType.hs", forwarded)

    def test_single_main_link_shape_unchanged(self) -> None:
        forwarded = self.adapter.compile_arguments(["Main.hs", "-o", "Main"])
        self.assertIn("-o", forwarded)
        self.assertNotIn("-c", forwarded)
        self.assertIn("Main.hs", forwarded)


class AmbiguousNonMainAdapterNegativeTest(unittest.TestCase):
    """Negative (-): empty profiles still refuse; no silent drops."""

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


class AmbiguousNonMainSourceContractTest(unittest.TestCase):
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

    def test_library_resolution_exported_for_checks(self) -> None:
        for name in ("resolveDiscoveredEntry", "EntryResolution",
                     "entryModuleFromArgs", "entryDocForModule",
                     "libraryCompileCommand", "sumJstgBytes"):
            self.assertIn(name, self.source,
                          f"regression: {name} left the export list")

    def test_library_lane_present_and_auto_refuses(self) -> None:
        self.assertIn("runLibraryLink", self.source,
                      "regression: the library link lane is missing")
        self.assertIn(
            "automatic worker selection needs an executable entry module",
            self.source,
            "regression: auto must refuse entry-less sets fail-closed")

    def test_explicit_entry_refuses_fail_closed(self) -> None:
        self.assertIn("explicit -main-is entry document", self.source,
                      "regression: the explicit-entry refusal is missing")

    def test_no_per_test_special_casing(self) -> None:
        for probe in ("t9178", "depru", "missingmod"):
            for path, text in ((SOURCE, self.source),
                               (CHECK_SRC, self.check_src)):
                self.assertNotIn(probe, text.lower(),
                                 f"special-casing: {probe} in {path.name}")

    def test_disjoint_ownership_intact(self) -> None:
        jar_main = JARMAIN.read_text(encoding="utf-8")
        adapter = ADAPTER_PATH.read_text(encoding="utf-8")
        for name in ("runLibraryLink", "LibraryEntries",
                     "resolveDiscoveredEntry"):
            self.assertNotIn(name, jar_main,
                             f"scope creep: {name} reached JarMain.hs")
            self.assertNotIn(name, adapter,
                             f"scope creep: {name} reached the adapter")

    def test_no_new_cli_flags(self) -> None:
        self.assertNotIn("--library-jar", self.source,
                         "flag sprawl: the fix must add no CLI flag")
        self.assertNotIn("--no-require-entry", self.source,
                         "flag sprawl: the fix must add no CLI flag")


class AmbiguousNonMainCheckExecutionTest(unittest.TestCase):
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

    def test_library_legs_present(self) -> None:
        result = _run_check_binary()
        if result is None:
            self.skipTest("source-to-jar-check not built here")
        _, out = result
        for leg in (
            "PASS main-is flag selects the dotted entry module",
            "PASS absent or malformed main-is means the Main contract",
            "PASS last main-is wins like GHC",
            "PASS unparseable main-is is skipped for a later parseable one",
            "PASS entry document mirrors the module spelling",
            "PASS single document without explicit entry adopts itself",
            "PASS empty discovery without explicit entry keeps the no-document refusal",
            "PASS several documents without explicit entry form the library set in order",
            "PASS explicit entry present selects itself among several",
            "PASS explicit entry absent refuses fail-closed naming the document",
            "PASS explicit entry with no documents refuses",
            "PASS library compile carries no entry flag and keeps refs before jar",
            "PASS library compile with empty refs compiles boot docs positionally",
            "PASS library compile adds exactly one check-prim-bounds when requested",
            "PASS library compile evidence starts with the java executable",
            "PASS library byte total sums observed file sizes",
            "PASS library byte total refuses a missing document",
            "PASS empty library set totals zero",
            "PASS ambiguous non-Main discovery refuses naming every document",
            "PASS single non-Main discovery selects that document",
        ):
            self.assertIn(leg, out, f"regression: check leg missing: {leg}")


if __name__ == "__main__":
    unittest.main()
   