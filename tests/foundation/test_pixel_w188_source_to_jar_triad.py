# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel w188-07 closure-linker JAR hardening.

Hardens the closure-linker JAR publish path across
``native-hs/driver/SourceToJar.hs``, ``native-hs/driver/BootArchiveReuse.hs``
and ``native-hs/driver/AtomicOutput.hs``:

* atomic temp-rename durability (``AtomicOutput``): the staging file must
  still exist after the callback returns (precise staging error instead of
  a bare rename failure), and the published artifact must exist carrying
  exactly the admitted staged byte count. A post-commit admission failure
  reports loudly but cannot unpublish (the rename is the commit point).
  OS-crash fencing stays an explicit non-goal: the pinned
  ``unix-2.8.8.0`` package exposes no per-file ``fsync`` binding
  (verified against its installed ``.hi`` export lists) and handwritten
  FFI is prohibited without an ADR (INV-FFI-001); ``O_SYNC`` is a
  per-open-description property and cannot cover the callback's own
  writes through the path-based API.
* strict boot-archive epoch checks (``BootArchiveReuse``): the fresh-module
  decline gate compares ``normalise``d spellings on both sides, so a
  spelling-equivalent collision (``a/./b``, ``a//b``) declines explicitly
  instead of slipping into the reuse route; the manifest profile parser
  refuses empty values at parse with the precise shape verdict.
* clean failure paths (``SourceToJar``): the caller-supplied digest
  provider call in ``publishBootCopy`` is ``try``-wrapped, so a throwing
  provider stays a precise ``boot program digest refused`` failure instead
  of escaping into a generic pipeline-internal-failure refusal.

Every defect ships its ``+`` / ``-`` / regression triad below. Source
legs pin the exact anchors; behavioral legs compile and run embedded
probes with the pinned GHC when one is available.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ATOMIC_SRC = ROOT / "native-hs" / "driver" / "AtomicOutput.hs"
REUSE_SRC = ROOT / "native-hs" / "driver" / "BootArchiveReuse.hs"
JAR_SRC = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
ATOMIC_CHECK = ROOT / "native-hs" / "driver" / "AtomicOutputCheck.hs"
REUSE_CHECK = ROOT / "native-hs" / "driver" / "BootArchiveReuseCheck.hs"

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

ATOMIC_PROBE = """\
module Main (main) where

import AtomicOutput (withAtomicOutput)
import Control.Exception (SomeException, throwIO, try)
import System.Directory
  ( createDirectory
  , doesFileExist
  , getFileSize
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = putStrLn ("FAIL " ++ name) >> exitFailure

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  (anchor, h) <- openTempFile tmp "w188-atomic-triad"
  hClose h
  removeFile anchor
  createDirectory anchor
  let final1 = anchor </> "out.jar"
  withAtomicOutput final1 $ \\staging -> writeFile staging "hello-atomic-bytes"
  content1 <- readFile final1
  check "content-exact" (content1 == "hello-atomic-bytes")
  size1 <- getFileSize final1
  check "size-admitted" (size1 == 18)
  let final2 = anchor </> "doomed.jar"
  r2 <- try (withAtomicOutput final2 $ \\staging -> do
    writeFile staging "partial"
    removeFile staging) :: IO (Either SomeException ())
  case r2 of
    Left err -> check "precise-staging-error"
      ("staging missing or unreadable before rename" `isInfixOf` show err)
    Right _ -> check "precise-staging-error" False
  check "no-final-left" =<< fmap not (doesFileExist final2)
  let final3 = anchor </> "fresh.jar"
  r3 <- try (withAtomicOutput final3 $ \\_ ->
    throwIO (userError "boom")) :: IO (Either SomeException ())
  check "exception-propagates" (either (const True) (const False) r3)
  check "fresh-no-final" =<< fmap not (doesFileExist final3)
  let final4 = anchor </> "rebuild.jar"
  writeFile final4 "OLD-BYTES-KEPT"
  r4 <- try (withAtomicOutput final4 $ \\staging -> do
    writeFile staging "new-bytes-that-must-vanish"
    throwIO (userError "rebuild-boom")) :: IO (Either SomeException ())
  check "rebuild-propagates" (either (const True) (const False) r4)
  content4 <- readFile final4
  check "old-bytes-preserved" (content4 == "OLD-BYTES-KEPT")
  removeDirectoryRecursive anchor
  putStrLn "ALL ATOMIC TRIAD PROBE CHECKS PASSED"

isInfixOf :: String -> String -> Bool
isInfixOf needle haystack = any (prefix needle) (tails haystack)
  where
    prefix [] _ = True
    prefix _ [] = False
    prefix (a : as) (b : bs) = a == b && prefix as bs
    tails [] = [[]]
    tails rest@(_ : xs) = rest : tails xs
"""

DECLINE_PROBE = """\
module Main (main) where

import BootArchiveReuse (declineForFresh)
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = putStrLn ("FAIL " ++ name) >> exitFailure

pinnedMessage :: String
pinnedMessage =
  "fresh user module collides with a bound boot document (/fixture/doc0.json)"
    ++ "; declining boot archive reuse: the colliding module stays on the ordinary compile route and never routes to semantic Java on this path"

main :: IO ()
main = do
  check "exact-collision"
    (declineForFresh ["/fixture/doc0.json"] ["/fixture/doc0.json"] == Just pinnedMessage)
  check "unrelated-normal"
    (declineForFresh ["/fixture/doc0.json"] ["Main.hs"] == Nothing)
  check "empty-normal"
    (declineForFresh ["/fixture/doc0.json"] [] == Nothing)
  check "dot-segment-declines"
    (declineForFresh ["a/b/doc.json"] ["a/./b/doc.json"] /= Nothing)
  check "doubled-separator-declines"
    (declineForFresh ["a/b/doc.json"] ["a//b/doc.json"] /= Nothing)
  check "bound-side-normalised"
    (declineForFresh ["a/./b/doc.json"] ["a/b/doc.json"] /= Nothing)
  check "different-files-normal"
    (declineForFresh ["a/b/doc.json"] ["a/c/doc.json"] == Nothing)
  check "relative-vs-absolute-normal"
    (declineForFresh ["/a/b/doc.json"] ["a/b/doc.json"] == Nothing)
  putStrLn "ALL DECLINE TRIAD PROBE CHECKS PASSED"
"""


def _ghc() -> Path | None:
    """Pinned GHC when available (env override, else the Makefile default)."""
    raw = os.environ.get("PINNED_GHC", "").strip() or PINNED_GHC_DEFAULT
    cand = Path(raw)
    if cand.is_file() and os.access(cand, os.X_OK):
        return cand
    found = shutil.which("ghc")
    if found:
        return Path(found)
    return None


def _compile_and_run(test: unittest.TestCase, ghc: Path, name: str,
                     source: str, extra_pkgs: list[str],
                     extra_dirs: list[str], golden: bytes) -> None:
    """Compile an embedded probe -Wall -Werror and run it to its golden."""
    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        obj = work / "obj"
        obj.mkdir()
        src = work / f"{name}.hs"
        src.write_text(source, encoding="utf-8")
        cmd = [str(ghc), "--make", "-Wall", "-Werror",
               "-hide-all-packages",
               "-package", "base", "-package", "directory",
               "-package", "filepath"] + \
            [arg for pkg in extra_pkgs for arg in ("-package", pkg)] + \
            [f"-i{d}" for d in extra_dirs] + \
            [str(src), "-outputdir", str(obj), "-o", str(work / name)]
        build = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                               timeout=600)
        test.assertEqual(
            build.returncode, 0,
            "probe build failed: %r %r"
            % (build.stdout[-2000:], build.stderr[-2000:]))
        run = subprocess.run([str(work / name)], capture_output=True,
                             timeout=300)
        test.assertEqual(run.returncode, 0,
                         "probe run failed: %r" % (run.stderr[-2000:],))
        test.assertIn(golden, run.stdout)


class AtomicDurabilityRegressionTest(unittest.TestCase):
    """Regression: established temp-rename semantics are unchanged."""

    @classmethod
    def setUpClass(cls):
        cls.src = ATOMIC_SRC.read_text(encoding="utf-8")
        cls.check = ATOMIC_CHECK.read_text(encoding="utf-8")

    def test_bracket_cleanup_shape_intact(self):
        """Staging is still owned by bracketOnError acquire/release."""
        for anchor in ("bracketOnError acquire release run",
                       "bracketOnError\n        (openTempFile",
                       "removeFile staging `catch`"):
            self.assertIn(anchor, self.src)

    def test_same_directory_staging_intact(self):
        """Staging still mints next to final (same filesystem rename)."""
        self.assertIn("takeDirectory final", self.src)
        self.assertIn("renameFile staging final", self.src)

    def test_commit_point_semantics_intact(self):
        """The rename is still the commit point; no post-commit rollback."""
        self.assertIn("The atomic rename is the commit point", self.src)

    def test_check_legs_still_pin_cleanup(self):
        """The frozen check still pins exception/rename/async cleanup."""
        for anchor in ("callback-exception cleanup",
                       "rename failure via callback-removed",
                       "async-during-callback",
                       "no-staging-residue on every leg"):
            self.assertIn(anchor, self.check)

    def test_decline_exact_message_intact(self):
        """The pinned decline message is byte-identical for normal paths."""
        reuse = REUSE_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "fresh user module collides with a bound boot document (",
            reuse)
        self.assertIn(
            "the colliding module stays on the ordinary compile route "
            "and never routes to semantic Java on this path", reuse)

    def test_legacy_publish_refusals_intact(self):
        """Legacy publish refusal strings are unchanged."""
        jar = JAR_SRC.read_text(encoding="utf-8")
        for anchor in ("boot program probe refused: ",
                       "boot program already present; refusing to clobber ",
                       "boot program copy refused: ",
                       "boot program copy digest differs from the bound "
                       "archive; refusing"):
            self.assertIn(anchor, jar)


class AtomicDurabilityPositiveTest(unittest.TestCase):
    """Positive: new admission, epoch, and failure-path wiring."""

    @classmethod
    def setUpClass(cls):
        cls.atomic = ATOMIC_SRC.read_text(encoding="utf-8")
        cls.reuse = REUSE_SRC.read_text(encoding="utf-8")
        cls.jar = JAR_SRC.read_text(encoding="utf-8")

    def test_pre_commit_staging_admission(self):
        """The callback must leave a readable staging file behind."""
        for anchor in ("admitStaging",
                       "atomic output staging missing or unreadable "
                       "before rename"):
            self.assertIn(anchor, self.atomic)

    def test_post_commit_size_admission(self):
        """The published artifact must carry the admitted byte count."""
        for anchor in ("admitPublished",
                       "stagedBytes <- admitStaging staging",
                       "admitPublished stagedBytes",
                       "atomic output published byte count differs from "
                       "the staged bytes"):
            self.assertIn(anchor, self.atomic)

    def test_crash_boundary_documented(self):
        """The fsync boundary names the pinned unix gap and the ADR bar."""
        for anchor in ("Note [B20 Crash-Durability Boundary]",
                       "unix-2.8.8.0",
                       "INV-FFI-001"):
            self.assertIn(anchor, self.atomic)

    def test_decline_normalises_both_sides(self):
        """Bound and fresh spellings compare in normalised form."""
        self.assertIn(
            "let boundPaths = Set.fromList (map normalise bound)",
            self.reuse)
        self.assertIn(
            "normalise path `Set.member` boundPaths", self.reuse)

    def test_profile_empty_value_refused_at_parse(self):
        """An empty profile value refuses with the shape verdict."""
        self.assertIn("profile value is empty: ", self.reuse)

    def test_provider_throw_stays_precise(self):
        """A throwing digest provider stays a boot-program refusal."""
        self.assertIn(
            "sha <- try (provider programJar) "
            ":: IO (Either IOException (Either String String))", self.jar)
        self.assertIn(
            'return (Left ("boot program digest refused: " ++ show err))',
            self.jar)

    def test_foldl_import_discipline(self):
        """Any foldl' use rides the qualified GHC 9.8.4/9.14 import."""
        for path in (ATOMIC_SRC, REUSE_SRC, JAR_SRC):
            src = path.read_text(encoding="utf-8")
            if "foldl'" in src:
                self.assertIn(
                    "import qualified Data.List (foldl')", src,
                    "unqualified foldl' in %s" % path.name)

    @unittest.skipUnless(_ghc() is not None, "needs a GHC for probes")
    def test_atomic_probe_end_to_end(self):
        """Embedded probe: publish admits bytes, failures stay clean."""
        _compile_and_run(
            self, _ghc(), "w188triadatomic", ATOMIC_PROBE, [],  # noqa: E501
            [str(ROOT / "native-hs" / "driver")],
            b"ALL ATOMIC TRIAD PROBE CHECKS PASSED")

    @unittest.skipUnless(_ghc() is not None, "needs a GHC for probes")
    def test_decline_probe_end_to_end(self):
        """Embedded probe: normalised decline, no invented collisions."""
        _compile_and_run(
            self, _ghc(), "w188triaddecline", DECLINE_PROBE,
            ["unix", "bytestring", "text", "containers"],
            [str(ROOT / "native-hs" / "driver"),
             str(ROOT / "native-hs" / "jstg")],
            b"ALL DECLINE TRIAD PROBE CHECKS PASSED")


class AtomicDurabilityNegativeTest(unittest.TestCase):
    """Negative: corrupt, missing, and throwing inputs fail closed."""

    @classmethod
    def setUpClass(cls):
        cls.atomic = ATOMIC_SRC.read_text(encoding="utf-8")
        cls.reuse = REUSE_SRC.read_text(encoding="utf-8")
        cls.jar = JAR_SRC.read_text(encoding="utf-8")

    def test_removed_staging_refuses_precisely(self):
        """A callback-removed staging refuses before the rename."""
        self.assertIn(
            "atomic output staging missing or unreadable before rename",
            self.atomic)

    def test_unreadable_publish_refuses(self):
        """An unreadable published artifact refuses after the rename."""
        self.assertIn(
            "atomic output published artifact unreadable after rename",
            self.atomic)

    def test_decline_keeps_reported_spelling(self):
        """The decline reports the caller's spelling, not a rewrite."""
        self.assertIn("-- reported path keeps the caller's original "
                      "spelling. Archive-cached", self.reuse)

    def test_empty_profile_value_is_malformed(self):
        """Empty profile values refuse as malformed, never bind."""
        self.assertIn("profile value is empty: ", self.reuse)
        self.assertIn("could never bind", self.reuse)

    def test_malformed_profile_never_stale(self):
        """The shape verdict fires at parse, ahead of binding checks."""
        idx_shape = self.reuse.index("profile value is empty: ")
        idx_stale = self.reuse.index(
            "checkManifestBindings expect boundIndex boundDocs manifest")
        self.assertLess(idx_shape, idx_stale)

    def test_no_qualified_foldl_needed(self):
        """This slice adds no folds: no new sprawl, both GHCs clean."""
        for path in (ATOMIC_SRC, REUSE_SRC, JAR_SRC):
            src = path.read_text(encoding="utf-8")
            self.assertNotIn("foldl'", src,
                             "unexpected foldl' in %s" % path.name)


if __name__ == "__main__":
    unittest.main()
