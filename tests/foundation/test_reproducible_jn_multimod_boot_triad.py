# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for reproducible ``-jN`` multi-module/boot/package builds.

The dissolved-unit pipeline never observes ``.hs-boot`` files: a
boot/implementation signature drift seals the exact same digests as a
clean tree, so the SOURCE cut-point is unenforced there and no
parallel multi-module or multi-package schedule exists at all. The
fix threads module structure into the ``-jN`` contract
(``native-hs/declscc/DeclSccMultimodJn.hs``): boot files parse in
parallel and are enforced loudly (orphans, drifts, and un-broken
SOURCE-less cycles fail closed before any wave compiles), module
waves come from the SOURCE-cut graph, per-module seals and
per-package builds run on a round-robin ``forkIO`` pool, and every
merge is in canonical task order with reporting-only worker evidence.
``-j1`` keeps the exact sequential reference, so every worker count
seals bit-for-bit identical module manifests, boot seals, package
digests, and combined digests regardless of thread scheduling order.

Regression: a reversed module-manifest merge drifts the digest (the
schedule-order hazard is real and now guarded) while the canonical
merge stays fixed; the dissolved pipeline compiles the ``A <-> B``
cycle with zero boot consultation (the blindness gap); sealing boot
content moves exactly the owning module digest; ``-j8`` provably
engages parallel module and package lanes while ``-j1`` uses exactly
one; ``-j1`` vs ``-j8`` seal identical manifests and chain digests.

Positive (+): the ``A``/``B.hs-boot`` SOURCE cycle, the six-module
fan-out, and the three-package dependency chain all seal identical
module manifests, manifest digests, combined digests, and chain
digests on ``-j1``/``-j2``/``-j4``/``-j8`` plus repeated ``-j8`` runs;
SOURCE cut schedules ``A`` before ``B``; shuffled input-file order
keeps digests; boundary coverage: the empty multimodule unit and the
empty package chain seal with zero lanes.

Negative (-): drifted boot signatures, boot data without an
implementation, orphan boots, duplicate boots, empty sources,
SOURCE-less cycles, duplicate package names, and ill-typed packages
are refused loudly; a body edit moves exactly one module (one
package) digest; tampered and reordered manifests fail closed while
the intact manifest seals.

The Haskell check under test is
``native-hs/declscc/DeclSccMultimodJnCheck.hs``: it is named here so
the gating test observes a whole-token mention. It builds and runs
live via direct ``ghc --make -Wall -Werror`` (no new Makefile recipe,
no new product flags), with object files in a temporary directory so
the repository tree keeps zero build artefacts.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
LIB = ROOT / "native-hs/declscc/DeclSccMultimodJn.hs"
EDITED = ROOT / "native-hs/declscc/DeclSccToMstg.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccMultimodJnCheck.hs"
MAKEFILE = ROOT / "Makefile"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

# New .hs files owned by this slice: lint-clean means no NEW violation
# classes beyond the repo's accepted declscc style, and the edited
# library keeps its existing standing.
NEW_HS_FILES = [LIB, CHECK]


class MultimodJnFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library, the edited pipeline, and the check exist."""
        for path in NEW_HS_FILES + [EDITED]:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: order oracle, gap, lanes."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("compileMultimodJn", "compilePackageChain",
                      "parseBootParallel",
                      "Note [Deterministic Multimodule -jN Builds]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        edited = EDITED.read_text(encoding="utf-8")
        self.assertIn("compileModulesIO", edited,
                      "multimod entry point missing: compileModulesIO")
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: reversed module merge drifts the digest",
                      "regression: dissolved cycle compiles with no boots",
                      "regression: sealed boot content moves the owning module",
                      "regression: multimod refuses the drifted boot",
                      "regression: -j8 engages parallel module lanes",
                      "regression: -j8 engages parallel package lanes",
                      "regression: arrival merge carries canonical content"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: cycle, wide, chain."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: SOURCE cut schedules A before B",
                      "positive: wide fans into one module wave",
                      "positive: shuffled inputs keep combined digest",
                      "positive: chain covers three packages",
                      "positive: -j1 vs -j8 chain digest",
                      "positive: repeated -j8 seals identical chain",
                      "positive: empty multimod uses no lanes",
                      "positive: empty chain uses no lanes"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: boots, cycles, edits, tamper."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: drifted boot signature refused",
                      "negative: boot data without implementation refused",
                      "negative: orphan boot without .hs refused",
                      "negative: duplicate boot modules refused",
                      "negative: SOURCE-less cycle refused",
                      "negative: duplicate package names refused",
                      "negative: body edit moves exactly one module",
                      "negative: package edit moves exactly one package",
                      "negative: tampered manifest digest refused",
                      "negative: reordered manifest refused"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no new CLI option literals."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on slice files."""
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The multimodule Note is defined once and See-referenced."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Deterministic Multimodule -jN Builds\]",
                                        bare)), 1,
                         "multimodule Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Deterministic Multimodule -jN Builds]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class MultimodJnLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: multimod run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="multimod-jn-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "multimod-jn-check"
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-Wmissing-export-lists",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             "-main-is", "Main", str(CHECK),
             "-outputdir", str(cls._obj), "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        cls.outputs = {}
        for rts in ("-N8", "-N1"):
            proc = subprocess.run(
                [str(cls._exe), "+RTS", rts, "-RTS"],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=590)
            assert proc.returncode == 0, (
                "check failed under %s:\n%s\n%s"
                % (rts, proc.stdout[-2000:], proc.stderr[-4000:]))
            cls.outputs[rts] = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("DeclSccMultimodJn", "DeclSccMultimodJnCheck")
            for suffix in (".o", ".hi")
            for p in [ROOT / "native-hs" / "declscc" / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean_on_both_schedules(self) -> None:
        for rts, output in self.outputs.items():
            match = re.search(r"passed (\d+)/(\d+) checks", output)
            self.assertIsNotNone(match, "missing tally in output " + rts)
            assert match is not None
            self.assertEqual(match.group(1), match.group(2),
                             "tally not clean under " + rts)
            self.assertGreaterEqual(int(match.group(1)), 70,
                                    "leg count regressed under " + rts)

    def test_live_regression_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("regression: reversed module merge drifts the digest",
                       "regression: dissolved cycle compiles with no boots",
                       "regression: sealed boot content moves the owning module",
                       "regression: multimod refuses the drifted boot",
                       "regression: -j8 engages parallel module lanes",
                       "regression: -j8 engages parallel package lanes"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("positive: SOURCE cut schedules A before B",
                       "positive: wide fans into one module wave",
                       "positive: shuffled inputs keep combined digest",
                       "positive: repeated -j8 seals identical chain"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("negative: drifted boot signature refused",
                       "negative: orphan boot without .hs refused",
                       "negative: body edit moves exactly one module",
                       "negative: package edit moves exactly one package",
                       "negative: tampered manifest digest refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
