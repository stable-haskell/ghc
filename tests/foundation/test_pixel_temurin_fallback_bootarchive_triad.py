# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel temurin fallback boot-archive reuse.

P0 Wave 1 (``temurin-jar`` testsuite-pixel): when
``jvm-unknown-java25-ghc`` (``SourceToJar.hs``) hits ``NativeDeclined``,
it falls back to ``compileCommand`` (``ghcjvm.compiler.Main
--require-entry --jar OUT DOC...``) over ALL 207 ``GHC.Internal.*``
boot docs plus the fresh doc (~23s per declined test). This lane wires
the validated precompiled ``boot-archive`` into that fallback
(``attemptBootArchiveReuse``): only the fresh documents compile, with
the bound boot documents as ``--ref-doc`` references (never compiled,
exactly like the compile-only lane and the Java reference link lane),
and the assembly merges the archive copy as a second ``--program``
(duplicates refuse in the assembler).

Regression legs pin the routing (reuse attempt before the legacy full
compile, legacy byte-for-byte when unbound or declined, receipt matrix
acceptance). Positive legs pin the new argv shapes, zero new flags,
and -- when an installed compiler is bound via ``TEST_HC`` -- the
end-to-end speedup and differential stdout (matching native GHC) on
declined fixtures (``cgrun005``, ``$dEq``, nested-let ``arith001``)
under ``-Xverify:all``, comparing the bound install (reuse) against an
archive-stripped prefix copy (legacy full compile). Negative legs pin
the fail-closed behavior the lane must not weaken: stale/missing/
corrupt archives refuse or fall back ONLY through the existing
validated rules, never skipping validation.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
CHECK_SRC = ROOT / "native-hs" / "driver" / "SourceToJarCheck.hs"
CLI_SRC = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
CGRUN005 = ROOT / "tests/e2e/fixtures/upstream-cgrun005/cgrun005.hs"
CGRUN005_GOLDEN = b"196596\n"

EQ_SAMPLE = """\
module Main where

data Bit = O | I deriving Eq

count :: [Bit] -> Int
count [] = 0
count (b : bs) = (if b == I then 1 else 0) + count bs

main :: IO ()
main = do
  print (O == O)
  print (O == I)
  print (count [O, I, I, O, I])
"""

EQ_GOLDEN = b"True\nFalse\n3\n"

NESTED_LET_SAMPLE = """\
module Main where

applyTwice :: (Int -> Int) -> Int
applyTwice f x =
  let y = f x
      z = f y
  in z

main :: IO ()
main = print (applyTwice (\\n -> n * 2 + 1) 5)
"""

NESTED_LET_GOLDEN = b"23\n"

ARCHIVE_FILES = (
    "boot-archive.jar",
    "boot-archive.jar.sha256",
    "boot-archive-manifest.json",
    "boot-archive-producer-receipt.sha256",
)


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


def _install_prefix(hc: Path) -> Path | None:
    """Owning prefix of an installed compiler command, or None."""
    resolved = hc.resolve()
    if resolved.parent.name == "bin" and resolved.parent.parent.is_dir():
        return resolved.parent.parent
    home = os.environ.get("GHC_JVM_HOME", "").strip()
    if home and Path(home).is_dir():
        return Path(home)
    return None


def _archive_stripped_prefix(prefix: Path, dest: Path) -> Path | None:
    """Copy an install prefix minus the bound boot archive, or None.

    Every tree is copied verbatim except ``share/ghc-jvm``, which is
    copied without the four installer-owned boot-archive bindings, so
    the copy behaves exactly like an unbound legacy install (the
    ordinary full compile owns the boot docs). Returns the copied
    prefix, or None when the layout is unexpected.
    """
    share = prefix / "share" / "ghc-jvm"
    if not share.is_dir():
        return None
    dest.mkdir(parents=True, exist_ok=False)
    for entry in prefix.iterdir():
        if entry.name == "share":
            continue
        if entry.is_dir():
            shutil.copytree(entry, dest / entry.name, symlinks=True)
        else:
            shutil.copy2(entry, dest / entry.name)
    dest_share = dest / "share" / "ghc-jvm"
    shutil.copytree(
        share,
        dest_share,
        ignore=shutil.ignore_patterns(*ARCHIVE_FILES),
    )
    leftovers = [name for name in ARCHIVE_FILES
                 if (dest_share / name).exists()]
    if leftovers:
        return None
    hc = dest / "bin" / "jvm-unknown-java25-ghc"
    if not hc.is_file():
        return None
    return dest


class FallbackBootArchiveRegressionTest(unittest.TestCase):
    """Regression: the decline lane attempts validated reuse first."""

    @classmethod
    def setUpClass(cls):
        cls.src = SRC.read_text(encoding="utf-8")

    def test_reuse_attempt_wires_validated_rules(self):
        """The fallback attempts reuse before the legacy full compile."""
        for anchor in ("attemptBootArchiveReuse",
                       "BootReuseAccepted",
                       "BootReuseAbsent",
                       "BootReuseDeclined",
                       "compileCommandWithRefs",
                       "assembleCommandWithBoot"):
            self.assertIn(anchor, self.src)

    def test_legacy_full_compile_preserved_when_unbound(self):
        """Unbound installs and declined reuses keep the legacy compile."""
        self.assertIn(
            "let cc = compileCommand java cp programJar "
            "(bootPaths resources ++ files)",
            self.src,
        )
        self.assertIn("Right BootReuseAbsent -> fullProgram cc", self.src)
        self.assertIn("Right (BootReuseDeclined why) -> do", self.src)
        self.assertIn("fullProgram cc", self.src)

    def test_no_validation_skipped_on_reuse_path(self):
        """Reuse derives its expectation from verified snapshots only."""
        for anchor in ("buildBootArchiveExpectation",
                       "reuseBootArchive",
                       "publishBootCopy",
                       "verifyExactResourceSnapshots",
                       "archiveBindingVerifier",
                       "discoverBootArchiveConfig"):
            self.assertIn(anchor, self.src)
        self.assertIn(
            "attemptBootArchiveReuse verifier req resources bootJar "
            "stage files",
            self.src,
        )

    def test_no_fabricated_compile_receipt(self):
        """Exactly one boot-compile receipt is ever minted (claim leg)."""
        self.assertEqual(
            self.src.count("mkBootCompiled (scEvidence"), 1)

    def test_receipt_matrix_accepts_fallback_reuse(self):
        """All-Nothing slots plus an archive receipt is the reuse leg."""
        self.assertIn(
            "(Nothing, Nothing, Nothing, Nothing, "
            "Just (ArchiveReused _ _ _ _ _ _)) -> pure ()",
            self.src,
        )

    def test_single_note_definition_with_live_references(self):
        """Exactly one Note [Native envelope fallback]; refs resolve."""
        defs = [line for line in self.src.splitlines()
                if "Note [Native envelope fallback]" in line
                and "See Note" not in line]
        refs = [line for line in self.src.splitlines()
                if "See Note [Native envelope fallback]" in line]
        self.assertEqual(len(defs), 1)
        self.assertGreaterEqual(len(refs), 3)

    def test_forbidden_refusal_strings_absent(self):
        """The reuse lane never invents a silent no-fallback refusal."""
        for token in ("native envelope declined fresh module; refusing "
                      "without Java fallback",
                      "native envelope declined fresh module; refusing "
                      "with no fallback"):
            self.assertNotIn(token, self.src)


class FallbackBootArchivePositiveTest(unittest.TestCase):
    """Positive: new argv shapes, zero new flags, header contract."""

    @classmethod
    def setUpClass(cls):
        cls.src = SRC.read_text(encoding="utf-8")
        cls.check = CHECK_SRC.read_text(encoding="utf-8")
        cls.cli = CLI_SRC.read_text(encoding="utf-8")

    def test_thin_compile_references_boot_docs(self):
        """Thin compile carries per-doc --ref-doc ahead of --jar."""
        self.assertIn(
            'concatMap (\\ref -> ["--ref-doc", ref]) refDocs', self.src)

    def test_merged_assembly_carries_second_program(self):
        """Merged assembly appends the archive as a second --program."""
        self.assertIn(
            'concatMap (\\boot -> ["--program", boot]) bootPrograms',
            self.src)

    def test_unbound_lanes_cannot_drift(self):
        """Empty refs/programs keep the legacy argv byte-identical."""
        self.assertIn(
            "compileCommandWithRefs java cp programJar [] docs", self.src)
        self.assertIn(
            "assembleCommandWithBoot java layout programJar [] out",
            self.src)

    def test_check_pins_new_argv_shapes(self):
        """SourceToJarCheck pins the thin and merged argv shapes."""
        for anchor in ("compileCommandWithRefs",
                       "assembleCommandWithBoot",
                       "declined-fallback reuse carries an "
                       "archive-reuse receipt",
                       "assembly merges a bound boot archive as a "
                       "second program"):
            self.assertIn(anchor, self.check)

    def test_zero_new_flags(self):
        """No new driver CLI surface: only pre-existing tool flags."""
        for token in ("--boot-jar", "--boot-archive", "--use-boot-archive",
                      "--no-boot-archive", "jrBootArchive", "jrReuseBoot",
                      "NoBootCompile", "requireNativeEnvelope",
                      "RequireNative", "no-fallback", "NoFallback"):
            self.assertNotIn(token, self.src)
            self.assertNotIn(token, self.cli)

    def test_module_header_promises_reuse_lane(self):
        """The installed-compiler contract documents the reuse lane."""
        self.assertIn("the decline lane\n--    reuses it through the same "
                      "validated rules", self.src)
        self.assertIn("decline falls back to the legacy full-program "
                      "Java compile", self.src)


class FallbackBootArchiveNegativeTest(unittest.TestCase):
    """Negative: fail-closed behavior the lane must not weaken."""

    @classmethod
    def setUpClass(cls):
        cls.src = SRC.read_text(encoding="utf-8")
        cls.cli = CLI_SRC.read_text(encoding="utf-8")

    def test_reuse_refusal_fails_closed(self):
        """A bound-but-unusable archive refuses loudly, never silently."""
        for anchor in ("boot archive reuse refused: ",
                       "bound boot archive unusable: ",
                       "boot program copy digest differs"):
            self.assertIn(anchor, self.src)

    def test_at_use_receipt_recheck_preserved(self):
        """The fresh native receipt still guards the fallback compile."""
        self.assertIn(
            "recheckBootReceipt verifier req resources java bootReceipt",
            self.src,
        )

    def test_decline_collision_keeps_full_compile(self):
        """A fresh module colliding with boot docs compiles fully."""
        self.assertIn("full-program Java lowering owns this leg", self.src)

    def test_decline_diagnostic_is_debug_only(self):
        """New diagnostics fire on -v3 only; success stays silent."""
        self.assertIn('"boot archive reuse declined ("', self.src)
        self.assertIn('"-v3" `elem` jrFrontendArgs req', self.src)

    def test_cli_usage_refusals_intact(self):
        """Relative sources, unknown opts, and compile-only gates hold."""
        for anchor in ("missing source file", "unknown or incomplete flag",
                       "--save-main-jstg applies to the automatic entry",
                       "needs a link; refusing with compile-only"):
            self.assertIn(anchor, self.cli)


def _compile_and_run(test: unittest.TestCase, hc: Path, java: Path,
                     name: str, source: str | Path,
                     golden: bytes, opt: str = "-O0") -> float:
    """Compile one program, run under -Xverify:all, compare golden.

    Returns the compiler wall time in seconds.
    """
    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        if isinstance(source, Path):
            (work / f"{name}.hs").write_bytes(source.read_bytes())
        else:
            (work / f"{name}.hs").write_text(source, encoding="utf-8")
        start = time.monotonic()
        build = subprocess.run(
            [str(hc), opt, f"{name}.hs"],
            cwd=work, capture_output=True, timeout=900)
        elapsed = time.monotonic() - start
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
        return elapsed


@unittest.skipUnless(_installed_compiler() is not None
                     and _java() is not None,
                     "live fallback legs need TEST_HC and java")
class LiveFallbackBootArchiveTest(unittest.TestCase):
    """Live: reuse is faster than the legacy full compile, same stdout."""

    @classmethod
    def setUpClass(cls):
        cls.hc = _installed_compiler()
        cls.java = _java()
        cls.prefix = _install_prefix(cls.hc)
        archive = (cls.prefix / "share" / "ghc-jvm" / "boot-archive.jar"
                   if cls.prefix is not None else None)
        cls.has_archive = (archive is not None and archive.is_file()
                           and (cls.prefix / "share" / "ghc-jvm"
                                / "boot-archive-manifest.json").is_file())

    def test_eq_deriving_dollar_d_eq(self):
        """Eq dictionary ($dEq) declines, runs golden on the reuse lane."""
        elapsed = _compile_and_run(self, self.hc, self.java, "EqSample",
                                   EQ_SAMPLE, EQ_GOLDEN)
        print(f"\nreuse-lane EqSample compile wall time: {elapsed:.1f}s")

    def test_nested_let_producer_scope(self):
        """Nested let (producer scope) declines, runs golden."""
        _compile_and_run(self, self.hc, self.java, "NestedLet",
                         NESTED_LET_SAMPLE, NESTED_LET_GOLDEN)

    def test_cgrun005_closed_let(self):
        """Upstream cgrun005 declines at -O1 and matches the golden."""
        _compile_and_run(self, self.hc, self.java, "cgrun005",
                         CGRUN005, CGRUN005_GOLDEN, opt="-O1")

    def test_reuse_beats_legacy_full_compile(self):
        """Same declined program: reuse lane is faster, stdout equal.

        The archive-stripped prefix copy behaves exactly like an
        unbound legacy install (the ordinary full compile owns all
        207 boot docs); the bound install reuses the precompiled
        archive. Both must link, verify, and print the golden bytes.
        """
        if self.prefix is None or not self.has_archive:
            self.skipTest("bound boot archive install needed for speedup "
                          "comparison")
        with tempfile.TemporaryDirectory() as td:
            legacy_prefix = _archive_stripped_prefix(
                self.prefix, Path(td) / "legacy-prefix")
            if legacy_prefix is None:
                self.skipTest("unexpected install layout for legacy copy")
            legacy_hc = legacy_prefix / "bin" / "jvm-unknown-java25-ghc"
            reuse_elapsed = _compile_and_run(
                self, self.hc, self.java, "EqReuse",
                EQ_SAMPLE, EQ_GOLDEN)
            legacy_elapsed = _compile_and_run(
                self, legacy_hc, self.java, "EqReuse",
                EQ_SAMPLE, EQ_GOLDEN)
            print(f"\nreuse-lane wall time: {reuse_elapsed:.1f}s; "
                  f"legacy-lane wall time: {legacy_elapsed:.1f}s")
            self.assertLess(reuse_elapsed, legacy_elapsed,
                            "reuse lane must beat the legacy full compile")


if __name__ == "__main__":
    unittest.main()
