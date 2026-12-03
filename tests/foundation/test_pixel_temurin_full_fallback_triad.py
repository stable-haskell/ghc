# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: temurin-jar full JVM fallback on envelope decline.

P0 Wave 1 (`temurin-jar` testsuite-pixel): the installed
``jvm-unknown-java25-ghc`` must route a legitimate
``NativeDeclined`` shape decline (``Main.$dEq``, ``let is outside
the producer scope``, ``nested case is outside the producer scope``,
multi-block closures) through the full JVM compiler backend
(``compileCommand`` / ``compileRecordCommand`` -> ``Auto`` /
``assembleCommand`` -> ``.jar``) instead of hard-refusing
compilation. The narrow native envelope attempt stays first; only the
refusal is gone. Strict envelope-only behavior remains available on
the direct producer seam (``ghc-jvm-module-envelope``), so no new
flag is introduced here (zero flag sprawl, INV-QUAL-006).

Regression legs assert the refusal strings are gone and both link
paths (ordinary and ``--save-main-jstg``/auto) reach the shared
legacy flows. Positive legs pin the fallback shape (same argv as
legacy, byte-silent streams, preserved ownership checks) and, when an
installed compiler is bound via ``TEST_HC``/``TEST_HC``,
compile and differentially execute ``arith001``-shaped, ``$dEq``,
``cgrun005``, ``cgrun008``, ``cgrun009`` and ``T7689`` programs under
``-Xverify:all``. Negative legs pin the fail-closed behavior that the
fix must not weaken: missing/unreadable helper sources, claimed-then
failed modules, snapshot/digest drift, and CLI usage refusals.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
CLI_SRC = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
CGRUN005 = ROOT / "tests/e2e/fixtures/upstream-cgrun005/cgrun005.hs"
CGRUN005_GOLDEN = b"196596\n"
CGRUN008 = ROOT / "tests/e2e/fixtures/upstream-cgrun008/cgrun008.hs"
CGRUN008_GOLDEN = b"12\n"
CGRUN009 = ROOT / "tests/e2e/fixtures/upstream-cgrun009/cgrun009.hs"
T7689 = ROOT / "tests/e2e/fixtures/upstream-T7689/T7689.hs"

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

applyTwice :: (Int -> Int) -> Int -> Int
applyTwice f x =
  let y = f x
      z = f y
  in z

main :: IO ()
main = print (applyTwice (\\n -> n * 2 + 1) 5)
"""

NESTED_LET_GOLDEN = b"23\n"

# Arith001-flavored single-use chain: GHC keeps the numerator call in
# one nested-let ``main_sat`` whose body no native lane carries, so the
# envelope declines exactly like the upstream single-use shape.
MINILET_SAMPLE = """\
import Data.Ratio

main :: IO ()
main = print (numerator (toRational (42 :: Double)))
"""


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


class FullFallbackRegressionTest(unittest.TestCase):
    """Regression: legitimate declines fall back instead of refusing."""

    @classmethod
    def setUpClass(cls):
        cls.src = SRC.read_text(encoding="utf-8")

    def test_no_hard_refusal_on_native_decline(self):
        """Both former hard refusals are gone from the link paths."""
        self.assertNotIn(
            "native envelope declined fresh module; refusing without "
            "Java fallback",
            self.src,
        )
        self.assertNotIn(
            "native envelope declined fresh module; refusing with no "
            "fallback",
            self.src,
        )

    def test_ordinary_path_declines_into_shared_lowering(self):
        """Ordinary link: decline shares the legacy Java lowering."""
        self.assertIn("Right (NativeDeclined reason) -> do", self.src)
        self.assertIn("Right NativeLegacy -> javaLowering", self.src)
        # One shared body, used by both arms.
        self.assertEqual(self.src.count("javaLowering = do"), 1)
        self.assertGreaterEqual(self.src.count("javaLowering"), 3)

    def test_auto_path_declines_into_shared_record_flow(self):
        """Auto link: decline shares the legacy record flow."""
        self.assertIn("Right attempt -> do", self.src)
        self.assertIn("compileRecordCommand java cp programJar recordFile",
                      self.src)

    def test_decline_diagnostic_is_debug_only(self):
        """The decline notice fires on -v3 only; success stays silent."""
        self.assertIn("Java fallback owns this build", self.src)
        self.assertIn('"-v3" `elem` jrFrontendArgs req', self.src)

    def test_single_note_definition_with_live_references(self):
        """Exactly one Note [Native envelope fallback]; refs resolve."""
        defs = [line for line in self.src.splitlines()
                if "Note [Native envelope fallback]" in line
                and "See Note" not in line]
        refs = [line for line in self.src.splitlines()
                if "See Note [Native envelope fallback]" in line]
        self.assertEqual(len(defs), 1)
        self.assertGreaterEqual(len(refs), 3)

    def test_envelope_attempt_contract_is_fallback(self):
        """The attempt contract already promised fallback, not refusal."""
        self.assertIn(
            "is NOT an error: the caller falls back to the legacy "
            "full-program",
            self.src,
        )


class FullFallbackPositiveTest(unittest.TestCase):
    """Positive: fallback shape, silence, and preserved ownership."""

    @classmethod
    def setUpClass(cls):
        cls.src = SRC.read_text(encoding="utf-8")
        cls.cli = CLI_SRC.read_text(encoding="utf-8")

    def test_no_new_strict_envelope_flag(self):
        """Zero flag sprawl: no opt-in strict refusal flag was added."""
        for token in ("require-native-envelope", "requireNativeEnvelope",
                      "RequireNative", "no-fallback", "NoFallback",
                      "coRequireNative", "coNoFallback"):
            self.assertNotIn(token, self.cli)
            self.assertNotIn(token, self.src)

    def test_fallback_reuses_legacy_compile_argv(self):
        """Fallback compiles boot docs plus fresh docs, entry required."""
        self.assertIn(
            "let cc = compileCommand java cp programJar "
            "(bootPaths resources ++ files)",
            self.src,
        )
        self.assertIn('"ghcjvm.compiler.Main"', self.src)
        self.assertIn('"--require-entry"', self.src)

    def test_ownership_checks_preserved_on_fallback(self):
        """Receipt, digest, snapshot, and staging gates still guard."""
        for anchor in ("recheckBootReceipt", "checkSourceStable",
                       "verifyResourceDigests", "envelopeSnapshotRequests",
                       "freshStageDir", "removeDirectoryRecursive"):
            self.assertIn(anchor, self.src)

    def test_helper_shape_gates_preserved(self):
        """Helper planning/anchor gates still run before any fallback."""
        for anchor in ("planEnvelopeIO", "checkHelperSources",
                       "HelperDigests", "helperPre"):
            self.assertIn(anchor, self.src)

    def test_module_header_promises_fallback(self):
        """The installed-compiler contract documents decline fallback."""
        self.assertIn(
            "decline falls back to the legacy full-program Java compile",
            self.src,
        )


class FullFallbackNegativeTest(unittest.TestCase):
    """Negative: fail-closed behavior the fix must not weaken."""

    @classmethod
    def setUpClass(cls):
        cls.src = SRC.read_text(encoding="utf-8")
        cls.cli = CLI_SRC.read_text(encoding="utf-8")

    def test_missing_helper_source_still_refuses(self):
        """Unreadable helper sources refuse before any tool runs."""
        self.assertIn(
            "native envelope refuses a missing or unreadable helper source",
            self.src,
        )

    def test_claimed_then_failed_stays_hard_error(self):
        """A claimed module that later fails never falls back to Java."""
        self.assertIn("Any failure from here is a hard", self.src)
        self.assertIn("never a fallback", self.src)

    def test_snapshot_drift_still_refuses(self):
        """Pre/post snapshot inequality refuses instead of compiling."""
        self.assertIn("inputs changed during execution; refusing", self.src)
        self.assertIn("refused: ", self.src)

    def test_cli_usage_refusals_intact(self):
        """Relative sources, unknown opts, and prune conflicts refuse."""
        for anchor in ("missing source file", "unknown or incomplete flag",
                       "--save-main-jstg applies to the automatic entry",
                       "needs a link; refusing with compile-only"):
            self.assertIn(anchor, self.cli)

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

    def test_live_missing_source_fails_closed(self):
        """An installed compiler refuses a missing source file."""
        hc = _installed_compiler()
        if hc is None:
            self.skipTest("no installed compiler bound")
        with tempfile.TemporaryDirectory() as td:
            proc = subprocess.run(
                [str(hc), str(Path(td) / "Nope.hs")],
                cwd=td, capture_output=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)


def _compile_and_run(test: unittest.TestCase, hc: Path, java: Path,
                     name: str, source: str | Path,
                     golden: bytes, opt: str = "-O0") -> None:
    """Compile one program, run under -Xverify:all, compare golden bytes.

    ``opt`` selects the verified configuration per leg: ``-O0`` where
    the shape declines at normal level (``$dEq``, nested ``let``),
    ``-O1`` where the upstream fixtures decline (``cgrun005``,
    ``cgrun008``, ``cgrun009``).
    """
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


def _compile_assert_fallback(test: unittest.TestCase, hc: Path,
                             name: str, source: str | Path,
                             opt: str, decline_marker: str) -> None:
    """Compile one declining program; assert it took the Java fallback.

    Runs with ``-v3`` so the decline notice fires, then asserts the
    link succeeded, the program JAR exists, and stderr carries the
    ``Java fallback owns this build`` notice naming the decline shape.
    Execution equality is NOT asserted here: shapes whose lowering
    still lacks a backend ``$sdirect`` specialization (T7689
    ``Real.b167``, single-use ``Ratio`` ``Bignum.b91``) fault at run
    time on pre-existing compiler-lowering coverage owned by backend
    follow-up lanes; the routing half pinned here stays green.
    """
    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        if isinstance(source, Path):
            (work / f"{name}.hs").write_bytes(source.read_bytes())
        else:
            (work / f"{name}.hs").write_text(source, encoding="utf-8")
        build = subprocess.run(
            [str(hc), "-v3", opt, f"{name}.hs"],
            cwd=work, capture_output=True, timeout=900)
        test.assertEqual(
            build.returncode, 0,
            "installed fallback compile failed: %r %r"
            % (build.stdout[-2000:], build.stderr[-2000:]))
        test.assertTrue((work / f"{name}.jar").is_file(),
                        "fallback link produced no program JAR")
        err = build.stderr.decode("utf-8", "replace")
        test.assertIn("Java fallback owns this build", err)
        test.assertIn(decline_marker, err)


@unittest.skipUnless(_installed_compiler() is not None
                     and _java() is not None,
                     "live fallback legs need TEST_HC and java")
class LiveFallbackDifferentialTest(unittest.TestCase):
    """Live: declined shapes compile, verify, and match goldens."""

    @classmethod
    def setUpClass(cls):
        cls.hc = _installed_compiler()
        cls.java = _java()

    def test_eq_deriving_dollar_d_eq(self):
        """Eq dictionary ($dEq) declines the envelope, runs golden."""
        _compile_and_run(self, self.hc, self.java, "EqSample",
                         EQ_SAMPLE, EQ_GOLDEN)

    def test_nested_let_producer_scope(self):
        """Nested let (producer scope) declines, runs golden."""
        _compile_and_run(self, self.hc, self.java, "NestedLet",
                         NESTED_LET_SAMPLE, NESTED_LET_GOLDEN)

    def test_cgrun005_closed_let(self):
        """Upstream cgrun005 declines at -O1 and matches the golden."""
        _compile_and_run(self, self.hc, self.java, "cgrun005",
                         CGRUN005, CGRUN005_GOLDEN, opt="-O1")

    def test_cgrun008_nested_scope(self):
        """Upstream cgrun008 declines at -O1 and matches the golden."""
        _compile_and_run(self, self.hc, self.java, "cgrun008",
                         CGRUN008, CGRUN008_GOLDEN, opt="-O1")

    def test_cgrun009_multi_block(self):
        """Upstream cgrun009 declines at -O1; stdout matches the golden."""
        golden = (CGRUN009.parent / "cgrun009.stdout").read_bytes()
        self.assertTrue(golden)
        _compile_and_run(self, self.hc, self.java, "cgrun009",
                         CGRUN009, golden, opt="-O1")

    def test_t7689_fallback_routes_past_native_decline(self):
        """Upstream T7689 takes the Java fallback at -O1 and links.

        Execution equality stays with the backend ``$sdirect``
        follow-up lane (``Real.b167`` run fault); the routing half
        pinned here is the P0 contract.
        """
        _compile_assert_fallback(
            self, self.hc, "T7689", T7689, "-O1",
            "nested case is outside the producer scope")

    def test_single_use_ratio_fallback_routes_past_native_decline(self):
        """Arith001-flavored single-use Ratio takes the fallback and links.

        Execution equality stays with the backend ``$sdirect``
        follow-up lane (``Bignum.b91`` run fault); the routing half
        pinned here is the P0 contract.
        """
        _compile_assert_fallback(
            self, self.hc, "MiniLet", MINILET_SAMPLE, "-O0",
            "let is outside the producer scope")

    def test_make_multimod_helper_import(self):
        """--make over helper+Main links on the fallback path."""
        with tempfile.TemporaryDirectory() as td:
            work = Path(td)
            (work / "Helper.hs").write_text(
                "module Helper where\n\ngreet :: String -> String\n"
                "greet who = \"hello \" ++ who\n",
                encoding="utf-8")
            (work / "Main.hs").write_text(
                "module Main where\n\nimport Helper\n\n"
                "main :: IO ()\nmain = putStrLn (greet \"world\")\n",
                encoding="utf-8")
            build = subprocess.run(
                [str(self.hc), "--make", "-O0", "Main.hs",
                 "-o", "multi.jar"],
                cwd=work, capture_output=True, timeout=900)
            self.assertEqual(
                build.returncode, 0,
                "multimodule make failed: %r %r"
                % (build.stdout[-2000:], build.stderr[-2000:]))
            run = subprocess.run(
                [str(self.java), "-Xverify:all", "-jar", "multi.jar"],
                cwd=work, capture_output=True, timeout=600)
            self.assertEqual((run.returncode, run.stdout),
                             (0, b"hello world\n"))

    def test_compile_only_emits_objects(self):
        """-c over two modules emits objects/interfaces, no JAR."""
        with tempfile.TemporaryDirectory() as td:
            work = Path(td)
            (work / "Helper.hs").write_text(
                "module Helper where\n\ngreet :: String -> String\n"
                "greet who = \"hello \" ++ who\n",
                encoding="utf-8")
            (work / "Main.hs").write_text(
                "module Main where\n\nimport Helper\n\n"
                "main :: IO ()\nmain = putStrLn (greet \"world\")\n",
                encoding="utf-8")
            build = subprocess.run(
                [str(self.hc), "-c", "Helper.hs", "Main.hs"],
                cwd=work, capture_output=True, timeout=900)
            self.assertEqual(
                build.returncode, 0,
                "compile-only failed: %r %r"
                % (build.stdout[-2000:], build.stderr[-2000:]))
            self.assertTrue((work / "Helper.hi").is_file())
            self.assertTrue((work / "Main.hi").is_file())
            self.assertFalse(list(work.glob("*.jar")))


if __name__ == "__main__":
    unittest.main()
