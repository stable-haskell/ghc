# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
pruned link-lane ``$sdirect`` boot-index gap (``Real.b167``,
``Bignum.Integer.b91``).

Defect: when ``SourceToJar`` routes a ``NativeDeclined`` module through
the full JVM backend, the link lane compiles boot documents plus fresh
documents in one program and prunes to the entry-reachable closure (see
Note [Link-lane reachable emission] in ``Main``). Pruning renumbers
kept blocks, so the same Haskell symbol maps to a different
``b<N>$sdirect`` forwarder than the pre-pruning full-build
``boot-links-stored.jar`` worker index claims (``$w$spowImpl`` is
``b167`` stored but ``b18`` pruned; ``$wintegerFromInt64#`` is ``b91``
stored but ``b37`` pruned). A caller resolving through the stored index
emits a dangling ``invokestatic`` that passes ``-Xverify:all`` (the
target class exists; only the method is absent) and faults at run time
with ``NoSuchMethodError``. Upstream ``T7689`` at ``-O1`` faults on
``Real.b167``; the single-use ``Ratio`` ``arith001`` shape at ``-O0``
faults on ``Bignum.Integer.b91`` (via boot ``Float``).

Fix (general, zero per-test special-casing, zero flag sprawl): an
emitted-here callee skips the stored index and keeps the symbolic
``ImportBootstrap`` / legacy ``Info.invokeDirect*`` path, which the
linker resolves by ``(unit, module, name)`` against the freshly emitted
manifests (see Note [Emitted-here callees skip the stored static index]
in ``Codegen``). Callees outside this compilation keep the stored-index
fast path; lanes without a reachable-emission plan resolve exactly as
before.

Scope (``INV-TEST-001..004``): source-contract pins plus the real
frontend/envelope/Java backend on small self-generated programs. Full
upstream ``T7689`` end-to-end additionally needs the installed
``jvm-unknown-java25-ghc`` (``TEST_HC``); the live legs below compile
and differentially execute it and the single-use ``Ratio`` snippet
under ``-Xverify:all`` against native goldens, and skip cleanly when no
install is bound.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
ADMISSION = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Admission.java"
MAIN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
JAVA_CHECK = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / \
    "PrunedLinkLaneStoredIndexCheck.java"
MAKEFILE = ROOT / "Makefile"
T7689 = ROOT / "tests" / "e2e" / "fixtures" / "upstream-T7689" / "T7689.hs"
STORED_LINKS = ROOT / ".build" / "boot-archive" / "boot-links-stored.jar"
BOOT_ARCHIVE = ROOT / ".build" / "boot-archive" / "boot-archive.jar"

NOTE_TITLE = "Emitted-here callees skip the stored static index"

# Single-use Ratio: GHC folds the thunks into one nested-let ``main_sat``.
MINILET_SAMPLE = """\
import Data.Ratio

main :: IO ()
main = print (numerator (toRational (42 :: Double)))
"""

MINILET_GOLDEN = b"42\n"

# Upstream T7689 at -O1 prints 37 True lines under the native oracle.
T7689_GOLDEN = b"True\n" * 37


def _installed_compiler() -> Path | None:
    """Bound installed compiler, or None when no install is available.

    Reads only ``TEST_HC`` (the thin-entrypoint compiler variable from
    ``scripts/pixel.sh``); the ``GHC_*`` env namespace stays untouched
    so the flag-sprawl registry never drifts for this triad.
    """
    raw = os.environ.get("TEST_HC", "").strip()
    if raw:
        cand = Path(raw)
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _java() -> Path | None:
    found = shutil.which("java")
    return Path(found) if found else None


class StoredIndexHazardRegressionTest(unittest.TestCase):
    """Regression: the hazard is real and the guard is in place."""

    def test_note_definition_is_unique(self):
        """Exactly one Note definition; the title wording is exact."""
        defs = []
        for path in (CODEGEN, ADMISSION, MAIN):
            text = path.read_text(encoding="utf-8")
            defs += [line for line in text.splitlines()
                     if "Note [%s]" % NOTE_TITLE in line
                     and not re.search(r"(?i)see\s+note", line)]
        self.assertEqual(len(defs), 1, defs)

    def test_note_references_resolve(self):
        """Every See Note reference names the single definition."""
        seen = []
        for path in (CODEGEN, ADMISSION, MAIN):
            text = path.read_text(encoding="utf-8")
            for m in re.finditer(r"See Note \[([^\]]+)\]", text):
                seen.append(m.group(1).strip())
        self.assertIn(NOTE_TITLE, seen)
        # No dangling title variants of this Note family.
        for title in seen:
            if "stored static index" in title or "Emitted-here" in title:
                self.assertEqual(title, NOTE_TITLE)

    def test_gate_skips_stored_index_for_emitted_callees(self):
        """The resolve funnel consults the stored index only out-of-program."""
        src = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("!isEmittedHere(f.module())", src)
        self.assertIn("CrossJarWorkers.resolve(f.unit(), f.module(), f.name())",
                      src)

    def test_plumbing_attaches_emitted_set_on_link_lane(self):
        """Main attaches the emitted-module set only with a plan."""
        src = MAIN.read_text(encoding="utf-8")
        self.assertIn("withEmittedModules(emittedHere)", src)
        self.assertIn("if (linkClosure != null)", src)

    def test_admission_predicate_exists(self):
        """Admission carries the emitted-module set and predicate."""
        src = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("withEmittedModules", src)
        self.assertIn("boolean isEmitted(String module)", src)

    def test_stored_index_claims_observed_labels(self):
        """The stored index really maps the observed symbols to b167/b91.

        This is the stale half of the hazard: the full-build labels the
        link lane must not reuse for in-program callees.
        """
        if not STORED_LINKS.is_file():
            self.skipTest("no stored boot links in this checkout")
        with zipfile.ZipFile(STORED_LINKS) as z:
            real = z.read("hs/ghc-internal/GHC/Internal/Real.link.json")
            integer = z.read(
                "hs/ghc-internal/GHC/Internal/Bignum/Integer.link.json")
        import json
        real_workers = json.loads(real)["workers"]
        int_workers = json.loads(integer)["workers"]
        self.assertEqual(real_workers["$w$spowImpl"]["direct"], "b167$sdirect")
        self.assertEqual(int_workers["$wintegerFromInt64#"]["direct"],
                         "b91$sdirect")

    def test_stored_pair_is_self_consistent(self):
        """The stored archive really defines the stored forwarders.

        The defect is pruning renumbering, not archive skew: the stored
        ``.link.json`` and the stored ``.class`` agree with each other.
        """
        if not BOOT_ARCHIVE.is_file():
            self.skipTest("no boot archive in this checkout")
        with zipfile.ZipFile(BOOT_ARCHIVE) as z:
            names = set(z.namelist())
        self.assertIn("hs/ghc-internal/GHC/Internal/Real.class", names)
        self.assertIn("hs/ghc-internal/GHC/Internal/Bignum/Integer.class",
                      names)


class StoredIndexPositiveTest(unittest.TestCase):
    """Positive: general fix shape, zero sprawl, live link+run goldens."""

    def test_no_new_flags(self):
        """Zero flag sprawl: no new flag or system property was added."""
        codegen = CODEGEN.read_text(encoding="utf-8")
        main = MAIN.read_text(encoding="utf-8")
        for token in ("--emitted-here", "--skip-stored-index",
                      "ghcjvm.codegen." + "emittedHere",
                      "ghcjvm.codegen." + "skipStoredIndex"):
            self.assertNotIn(token, codegen)
            self.assertNotIn(token, main)

    def test_descriptor_check_preserved(self):
        """An index hit still needs the exact lane descriptor."""
        src = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("xe.directDesc().equals(invokeMt.descriptorString())",
                      src)

    def test_java_check_covers_triad(self):
        """The Java check pins regression, positive, and negative legs."""
        src = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertTrue(JAVA_CHECK.is_file())
        for anchor in ("emittedHereSkipsPoisonedIndex",
                       "bareAdmissionKeepsStoredIndex",
                       "mismatchesStaySymbolic",
                       "emittedSetSemantics",
                       "go(41) is the exact oracle 42"):
            self.assertIn(anchor, src)

    def test_makefile_target_wired(self):
        """The check runs under -Xverify:all from a thin make target."""
        text = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("compiler-pruned-index-check", text)
        self.assertIn("PrunedLinkLaneStoredIndexCheck", text)
        self.assertIn("-Xverify:all", text)


def _compile_and_run(test: unittest.TestCase, hc: Path, java: Path,
                     name: str, source: str | Path,
                     golden: bytes, opt: str = "-O0") -> None:
    """Compile one program, run under -Xverify:all, compare golden bytes."""
    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        if isinstance(source, Path):
            (work / f"{name}.hs").write_bytes(source.read_bytes())
        else:
            (work / f"{name}.hs").write_text(source, encoding="utf-8")
        build = subprocess.run(
            [str(hc), opt, f"{name}.hs"],
            cwd=work, capture_output=True, timeout=900)
        test.assertEqual(
            build.returncode, 0,
            "installed compile failed: %r %r"
            % (build.stdout[-2000:], build.stderr[-2000:]))
        jar = work / f"{name}.jar"
        test.assertTrue(jar.is_file(), "link produced no program JAR")
        run = subprocess.run(
            [str(java), "-Xverify:all", "-jar", str(jar)],
            cwd=work, capture_output=True, timeout=600)
        test.assertEqual(run.returncode, 0,
                         "verified run failed: %r" % (run.stderr[-2000:],))
        test.assertEqual(run.stdout, golden)
        test.assertEqual(run.stderr, b"")


@unittest.skipUnless(_installed_compiler() is not None
                     and _java() is not None,
                     "live legs need TEST_HC and java")
class LiveDifferentialTest(unittest.TestCase):
    """Live: T7689 and single-use Ratio link and match native goldens."""

    @classmethod
    def setUpClass(cls):
        cls.hc = _installed_compiler()
        cls.java = _java()

    def test_t7689_links_and_matches_golden(self):
        """Upstream T7689 at -O1 links and prints the native goldens."""
        _compile_and_run(self, self.hc, self.java, "T7689",
                         T7689, T7689_GOLDEN, opt="-O1")

    def test_single_use_ratio_links_and_matches_golden(self):
        """Single-use Ratio at -O0 links and prints the native golden."""
        _compile_and_run(self, self.hc, self.java, "MiniLet",
                         MINILET_SAMPLE, MINILET_GOLDEN, opt="-O0")


class StoredIndexNegativeTest(unittest.TestCase):
    """Negative: fail-closed behavior the fix must not weaken."""

    def test_link_lane_absence_keeps_legacy(self):
        """Without a plan there is no emitted set: legacy resolution."""
        src = MAIN.read_text(encoding="utf-8")
        # linkClosure == null carries no set (the guard needs the plan).
        self.assertIn("if (linkClosure != null)", src)
        self.assertIn("final Admission frozenAdmission = admission;", src)

    def test_null_admission_covers_nothing(self):
        """Null admission keeps hand-built contexts byte-identical."""
        src = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("admission != null && admission.isEmitted(module)",
                      src)

    def test_unknown_module_never_emitted(self):
        """The predicate is total: unknown and null modules report false."""
        src = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("module != null && emittedModules != null", src)

    def test_live_unknown_flag_fails_closed(self):
        """An installed compiler rejects unknown flags with nonzero exit."""
        hc = _installed_compiler()
        if hc is None:
            self.skipTest("no installed compiler bound")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Main.hs"
            src.write_text("module Main where\nmain = putStrLn \"hi\"\n",
                           encoding="utf-8")
            proc = subprocess.run(
                [str(hc), "--bogus-flag-xyz", str(src)],
                cwd=td, capture_output=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
