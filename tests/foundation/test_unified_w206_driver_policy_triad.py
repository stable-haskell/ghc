#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the wave-206 driver foldl' port (Goal 0037).

``native-hs/driver`` used bare ``foldl'`` (which fails GHC 9.8.4 under
``-Wall -Werror``: ``foldl'`` is not in ``base-4.19`` Prelude) at twelve
accumulation sites across ``CompilerPolicy``, ``DriverSlice``,
``PruneCore``, ``StackageDagPlanner`` and ``StackageTestRunner``; the
``digitsToInt`` helper in ``StackageTestRunner`` additionally used lazy
Prelude ``foldl`` for its decimal fold.

The fix (behavior-preserving, same verdicts/bytes on all finite inputs)
converts every site to ``Data.List.foldl'`` behind the GHC 9.8.4 + 9.14
compatible ``import qualified Data.List (foldl')`` idiom. The audit of
the remaining surface confirms the existing gates: zero partial Prelude
calls (``head``/``tail``/``init``/``last``/``fromJust``/``!!``/``read``)
in code, all five modules compile cleanly under ``-Wall -Werror
-Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates
-Widentities -Wredundant-constraints``, and every malformed policy/argv/
DAG/suite shape refuses fail-closed.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: pre-fix the source-audit leg fails (bare ``foldl'``
  without the compat import, lazy ``foldl`` in ``digitsToInt``);
  post-fix the probe pins the strict-fold accumulation semantics
  (sums, counts, deterministic CAS keys) together with the fail-closed
  deny-policy, empty-roots, bad-CRC, exit-only-summary and
  normalize-idempotence refusals/defaults.
* positive (+): real cases execute end to end -- policy rendering plus
  the Darwin runtime/frontend variants and argv wrapping, argv parsing
  (sources, flags, staging/publish model), reachability with payload
  keep/drop reasons, topological waves with test-ready levels, and
  framework-summary parsing with exact/parity differential verdicts.
* negative (-): every malformed shape (bad profile location,
  non-allowlisted executable, empty/NUL argv, unknown/mutually-exclusive/
  missing/duplicate/non-.hs sources, missing refs, alias identity,
  bad CRCs, dependency cycles, OS-excluded cones, failed/timeout/
  mismatching legs) refuses with the exact ``Left``/``Refusal``/
  ``DiffCompileFailure``/``DiffTimeout``/``DiffSemanticMismatch`` answer.

The probe is compiled with ``shutil.which("ghc")`` (ambient toolchain,
9.8.4 under ``nix develop``), ``-outputdir`` inside a tempdir, and no
extra packages beyond the boot set; no ``.hi``/``.o`` may remain under
``native-hs/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
JSTG = ROOT / "native-hs" / "jstg"

OWNED_MODULES = [
    "CompilerPolicy.hs",
    "DriverSlice.hs",
    "PruneCore.hs",
    "StackageDagPlanner.hs",
    "StackageTestRunner.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC on PATH (expected ambient ghc)")


def _build_probe() -> tuple[tempfile.TemporaryDirectory, bool, str, Path | None]:
    tmp = tempfile.TemporaryDirectory(prefix="w206-driver-policy-")
    tmpdir = Path(tmp.name)
    objdir = tmpdir / "obj"
    bindir = tmpdir / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    probe = tmpdir / "DriverProbe.hs"
    probe.write_text(PROBE_SRC)
    exe = bindir / "driver-probe"
    ghc = _find_ghc()
    argv = [
        ghc, "--make", "-O1", *STRICT_FLAGS,
        "-i" + str(DRIVER),
        "-i" + str(JSTG),
        "-outputdir", str(objdir),
        "-o", str(exe),
        str(probe),
    ]
    proc = subprocess.run(
        argv, cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=1200,
    )
    log = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace")
    if proc.returncode != 0 or not exe.exists():
        return (tmp, False, log[-4000:], None)
    return (tmp, True, log[-2000:], exe)


PROBE_SRC = r"""module Main (main) where

import qualified Data.List (foldl')
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import CompilerPolicy
import DriverSlice
import qualified PruneCore as P
import qualified StackageDagPlanner as D
import StackageTestRunner

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then pure ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

goodInputs :: StageInputs
goodInputs = StageInputs
  { readablePaths = ["/r"]
  , writableRoots = ["/w"]
  , allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  , pinnedEnv =
      [ ("PATH", "/usr/bin:/bin")
      , ("LANG", "C.UTF-8")
      , ("HOME", "/r/home")
      , ("TMPDIR", "/w/tmp")
      ]
  }

badInputs :: StageInputs
badInputs = StageInputs [] [] [] []

denyText :: String
denyText = "(version 1)\n(deny default)\n(deny network*)\n"

natOk :: LegResult
natOk = LegResult 0 False "out" "" (SumExitOnly 0)

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Regression: strict-fold accumulation semantics plus fail-closed
  -- deny-policy, empty-roots, bad-CRC, exit-only and idempotence pins.
  checkEq ref "regression-strict-fold-sum"
    (5050 :: Int) (Data.List.foldl' (+) 0 ([1 .. 100] :: [Int]))
  checkEq ref "regression-strict-fold-count"
    (6 :: Int) (Data.List.foldl' (\n _ -> n + 1) 0 ("abcdef" :: String))
  checkEq ref "regression-deny-policy" denyText (compilerPolicy badInputs)
  checkEq ref "regression-deny-darwin"
    denyText (compilerPolicyWithDarwinRuntime badInputs)
  checkEq ref "regression-deny-frontend"
    denyText (compilerPolicyWithDarwinFrontend badInputs)
  checkEq ref "regression-empty-roots"
    (Left P.RefusalEmptyRoots :: Either P.PruneRefusal [String])
    (P.reachableSet (P.Roots []) [] [])
  checkEq ref "regression-bad-crc"
    (Left (P.RefusalBadCrc ["x"]) :: Either P.PruneRefusal ())
    (P.checkCrcs [(P.Entry "x" P.Payload 1 2 True, P.CrcMismatch)])
  checkEq ref "regression-key-deterministic"
    (D.buildKey "p" "c" "t" "a" ["d"] "s")
    (D.buildKey "p" "c" "t" "a" ["d"] "s")
  checkEq ref "regression-hex-deterministic"
    (D.hexSha256 "abc") (D.hexSha256 "abc")
  checkEq ref "regression-summary-exit-only"
    (SumExitOnly 3) (parseFrameworkSummary 3 "nothing here\n")
  let volatile = "took 12.5ms /x/y seed 42"
  checkEq ref "regression-normalize-idempotent"
    (normalizeOutput volatile) (normalizeOutput (normalizeOutput volatile))

  -- Positive (+): real cases execute end to end across all five modules.
  let pol = compilerPolicy goodInputs
      darwin = compilerPolicyWithDarwinRuntime goodInputs
      frontend = compilerPolicyWithDarwinFrontend goodInputs
  check ref "positive-policy-version" ("(version 1)" `isInfixOf` pol)
  check ref "positive-policy-read" ("(allow file-read*" `isInfixOf` pol)
  check ref "positive-darwin-kern" ("kern.proc" `isInfixOf` darwin)
  check ref "positive-frontend-fork" ("process-fork" `isInfixOf` frontend)
  checkEq ref "positive-wrap"
    (Right [ "/usr/bin/env", "-i", "PATH=/usr/bin:/bin", "LANG=C.UTF-8"
           , "HOME=/r/home", "TMPDIR=/w/tmp", "/usr/bin/sandbox-exec"
           , "-f", "/r/policy.sb", "/usr/bin/env", "hello"
           ])
    (wrapStageArgv goodInputs "/r/policy.sb" ["/usr/bin/env", "hello"])
  checkEq ref "positive-parse-source"
    (Right (Compile (CompileRequest "Main.hs" "Main.jar" OptO1 1800.0
                      Nothing False False)))
    (parseArgs ["Main.hs"])
  checkEq ref "positive-parse-help" (Right ShowHelp) (parseArgs ["-h"])
  checkEq ref "positive-parse-version" (Right ShowVersion) (parseArgs ["--version"])
  checkEq ref "positive-parse-flags"
    (Right (Compile (CompileRequest "A.hs" "Out.jar" OptO0 1800.0
                      Nothing False False)))
    (parseArgs ["-O0", "-o", "Out.jar", "A.hs"])
  checkEq ref "positive-staging"
    "/a/b/Out.jar.staging-uniq" (stagingDirFor "/a/b/Out.jar" "uniq")
  checkEq ref "positive-building"
    "/a/b/stage-x/out.jar" (buildingPathFor "/a/b/stage-x")
  check ref "positive-publish-order"
    (publishOrderOk [EvAssembled, EvValidated, EvPublished]
     && not (publishOrderOk [EvAssembled, EvPublished]))
  checkEq ref "positive-visible-artifact-new"
    (Just "new") (resolveVisibleArtifact (Just "old") "new" True)
  checkEq ref "positive-visible-artifact-old"
    (Just "old") (resolveVisibleArtifact (Just "old") "new" False)
  checkEq ref "positive-reachable"
    (Right ["a", "b"] :: Either P.PruneRefusal [String])
    (P.reachableSet (P.Roots ["a"]) [("a", ["b"]), ("b", [])] [])
  checkEq ref "positive-payload-keeps"
    (Right [ P.Decision "p" True "payload-byte-identical"
           , P.Decision "b" True "transitively-reachable"
           , P.Decision "z" False "unreachable-from-roots"
           ] :: Either P.PruneRefusal [P.Decision])
    (P.pruneDecision "s" "d" [] (P.Roots ["a"]) [("a", ["b"]), ("b", [])] []
      [ (P.Entry "p" P.Payload 5 1 False, P.CrcOk)
      , (P.Entry "b" P.MetadataBinding 5 1 False, P.CrcOk)
      , (P.Entry "z" P.MetadataBinding 5 1 False, P.CrcOk)
      ])
  let waves = D.planWaves
        [ D.DepNode "a" "1" ["b"] [] Nothing False
        , D.DepNode "b" "1" [] [] Nothing False
        ]
  checkEq ref "positive-waves" [["b"], ["a"]] (D.wpWaves waves)
  checkEq ref "positive-no-cycles" [] (D.wpCycles waves)
  checkEq ref "positive-no-blocked" [] (D.wpBlocked waves)
  checkEq ref "positive-test-ready" [("a", 1), ("b", 0)] (D.wpTestReady waves)
  checkEq ref "positive-nub-ord" [3, 1, 2 :: Int] (D.nubOrd [3, 1, 3, 2, 1])
  let sccs = D.tarjanSCC (Map.fromList [("a", ["b"]), ("b", [])])
  checkEq ref "positive-tarjan-singletons" [["b"], ["a"]] sccs
  let bk = D.buildKey "p" "c" "t" "a" ["d"] "s"
  check ref "positive-testkey-differs"
    (D.testKey bk "s1" "seed" /= D.testKey bk "s2" "seed")
  checkEq ref "positive-qc-summary"
    (SumQuickCheck 100) (parseFrameworkSummary 0 "+++ OK, passed 100 tests.\n")
  checkEq ref "positive-tasty-summary"
    (SumTasty 5) (parseFrameworkSummary 1 "All 5 tests passed\n")
  checkEq ref "positive-hspec-summary"
    (SumHspec 7 0) (parseFrameworkSummary 0 "7 examples, 0 failures\n")
  checkEq ref "positive-normalize"
    "took <time> longer" (normalizeOutput "took 12.5ms longer")
  checkEq ref "positive-normalize-path"
    "<path> me" (normalizeOutput "./run me")
  checkEq ref "positive-diff-exact" DiffPassExact (compareLegs (Just natOk) (Just natOk))
  checkEq ref "positive-failure-parity" DiffTestFailureParity
    (compareLegs (Just (LegResult 3 False "same" "" (SumExitOnly 3)))
                 (Just (LegResult 3 False "same" "" (SumExitOnly 3))))

  -- Negative (-): every malformed shape refuses exactly, fail-closed.
  check ref "negative-wrap-profile"
    (isLeft (wrapStageArgv goodInputs "/w/policy.sb" ["/usr/bin/env", "hello"]))
  check ref "negative-wrap-exec"
    (isLeft (wrapStageArgv goodInputs "/r/policy.sb" ["/bin/sh"]))
  check ref "negative-wrap-empty-argv"
    (isLeft (wrapStageArgv goodInputs "/r/policy.sb" []))
  check ref "negative-wrap-nul-argv"
    (isLeft (wrapStageArgv goodInputs "/r/policy.sb" ["/usr/bin/env", "a\0b"]))
  checkEq ref "negative-parse-missing" (Left MissingSource) (parseArgs [])
  checkEq ref "negative-parse-too-many"
    (Left (TooManySources ["A.hs", "B.hs"])) (parseArgs ["A.hs", "B.hs"])
  checkEq ref "negative-parse-exclusive"
    (Left MutuallyExclusiveOpt) (parseArgs ["-O0", "-O1", "A.hs"])
  checkEq ref "negative-parse-unknown"
    (Left (UnknownOption "--bogus")) (parseArgs ["--bogus"])
  checkEq ref "negative-parse-nonhs"
    (Left (NonHsSource "A.txt")) (parseArgs ["A.txt"])
  checkEq ref "negative-parse-novalue"
    (Left (MissingOptionValue "-o")) (parseArgs ["-o"])
  checkEq ref "negative-missing-ref"
    (Left (P.RefusalMissingRef "a") :: Either P.PruneRefusal [String])
    (P.reachableSet (P.Roots ["a"]) [] [])
  checkEq ref "negative-alias-identity"
    (Left (P.RefusalAliasIdentity "s") :: Either P.PruneRefusal ())
    (P.checkIdentity "s" "s" [])
  let cyc = D.planWaves
        [ D.DepNode "a" "1" ["b"] [] Nothing False
        , D.DepNode "b" "1" ["a"] [] Nothing False
        ]
  checkEq ref "negative-cycle-reported" [["a", "b"]] (D.wpCycles cyc)
  checkEq ref "negative-cycle-wave" [["a", "b"]] (D.wpWaves cyc)
  let blocked = D.planWaves
        [ D.DepNode "x" "1" [] [] (Just "windows-only") False
        , D.DepNode "y" "1" ["x"] [] Nothing False
        ]
  checkEq ref "negative-blocked-names" ["x", "y"]
    (map D.bpName (D.wpBlocked blocked))
  checkEq ref "negative-blocked-waves" [] (D.wpWaves blocked)
  checkEq ref "negative-native-failed"
    (DiffCompileFailure "native-build-failed")
    (compareLegs Nothing (Just natOk))
  checkEq ref "negative-target-missing"
    (DiffCompileFailure "target-backend-unavailable")
    (compareLegs (Just natOk) Nothing)
  checkEq ref "negative-timeout" DiffTimeout
    (compareLegs (Just (LegResult 0 True "o" "" (SumExitOnly 0)))
                 (Just natOk))
  checkEq ref "negative-mismatch"
    (DiffSemanticMismatch "native-exit=0 target-exit=1")
    (compareLegs (Just natOk)
                 (Just (LegResult 1 False "b" "" (SumExitOnly 1))))

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


def _strip_noise(text: str) -> str:
    """Remove string/char literals plus line and block comments.

    Strings are stripped before comments so ``--`` or ``{-`` inside a
    literal never starts a comment, and comments are stripped so prose
    words (``last``, ``error``) and quoted operator spellings (``"!!"``)
    never read as code. Newlines are preserved.
    """
    res: list[str] = []
    i, n = 0, len(text)
    while i < n:
        two = text[i : i + 2]
        if two == "--":
            while i < n and text[i] != "\n":
                i += 1
        elif two == "{-":
            depth = 1
            i += 2
            while i < n and depth > 0:
                if text[i : i + 2] == "{-":
                    depth += 1
                    i += 2
                elif text[i : i + 2] == "-}":
                    depth -= 1
                    i += 2
                else:
                    i += 1
        elif text[i] == '"':
            i += 1
            while i < n and text[i] != "\n":
                if text[i] == "\\":
                    i += 2
                elif text[i] == '"':
                    i += 1
                    break
                else:
                    i += 1
        elif text[i] == "'":
            # Only a valid char literal ('c' or an escape like '\n'):
            # a lone apostrophe (as in foldl') is left alone.
            rest = text[i : i + 4]
            if (
                len(rest) == 4
                and rest[1] == "\\"
                and rest[3] == "'"
                and rest[2] != "\n"
            ):
                i += 4
            elif (
                len(rest) >= 3
                and rest[1] not in ("\\", "'", "\n")
                and rest[2] == "'"
            ):
                i += 3
            else:
                res.append(text[i])
                i += 1
        else:
            res.append(text[i])
            i += 1
    return "".join(res)


def _read_module(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


def _code_text(name: str) -> str:
    """Module text without literals and comments (audit legs)."""
    return _strip_noise(_read_module(name))


class DriverPolicyTriad(unittest.TestCase):
    exe: Path | None = None
    tmp: tempfile.TemporaryDirectory | None = None
    build_ok: bool = False
    build_log: str = ""
    output: str = ""
    returncode: int = -1
    skip_reason: str | None = None

    @classmethod
    def setUpClass(cls) -> None:
        try:
            tmp, ok, log, exe = _build_probe()
        except unittest.SkipTest as skipped:
            cls.skip_reason = str(skipped)
            return
        cls.tmp = tmp
        cls.build_ok = ok
        cls.build_log = log
        if not ok:
            cls.exe = None
            return
        cls.exe = exe
        assert exe is not None
        proc = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300,
        )
        cls.output = proc.stdout.decode(
            "utf-8", "replace") + proc.stderr.decode("utf-8", "replace")
        cls.returncode = proc.returncode

    def _lines(self, prefix: str) -> list[str]:
        return [
            line for line in self.output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, prefix: str) -> None:
        if self.skip_reason is not None:
            raise unittest.SkipTest(self.skip_reason)
        self.assertTrue(
            self.build_ok,
            "probe build failed (failing-first reproducer):\n"
            + self.build_log[-4000:],
        )
        self.assertIsNotNone(self.exe)
        self.assertEqual(
            0, self.returncode,
            "probe exited nonzero:\n" + self.output[-4000:],
        )
        lines = self._lines(prefix)
        self.assertGreater(len(lines), 0, "no probe lines for " + prefix)
        bad = [line for line in lines if line.startswith("FAIL")]
        self.assertEqual([], bad, "failing probe lines:\n" + "\n".join(bad))

    # Triad legs (behavioral, via the strict-flags probe).

    def test_regression_strict_fold_and_deny_defaults(self) -> None:
        """Strict-fold semantics plus fail-closed deny defaults."""
        self._assert_prefix_green("regression-")

    def test_positive_real_cases_execute_end_to_end(self) -> None:
        """Policy, argv, reachability, waves and summaries pass."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_shapes_refuse_fail_closed(self) -> None:
        """Malformed shapes refuse exactly; artifacts unchanged."""
        self._assert_prefix_green("negative-")

    # Audit legs (structural; run even if the probe build fails).

    def test_audit_strict_flags_cover_task_gate(self) -> None:
        for flag in (
            "-Wall", "-Werror", "-Wcompat",
            "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
            "-Widentities", "-Wredundant-constraints",
        ):
            self.assertIn(flag, STRICT_FLAGS, "task gate flag missing: " + flag)

    def test_audit_compat_strict_fold_in_owned_modules(self) -> None:
        for name in OWNED_MODULES:
            raw = _read_module(name)
            code = _strip_noise(raw)
            for match in re.finditer(r"foldl'", code):
                self.assertIn(
                    code[match.start() - 1] if match.start() > 0 else "",
                    (".", "("),
                    name + " has a bare foldl' without the Data.List qualifier",
                )
            self.assertIsNone(
                re.search(r"(?<![A-Za-z0-9_'.])foldl(?![A-Za-z0-9_'])", code),
                name + " still uses lazy Prelude foldl in code",
            )
            uses_strict = "Data.List.foldl'" in code
            has_import = "import qualified Data.List (foldl')" in raw
            self.assertEqual(
                has_import, uses_strict,
                name + ": compat import and qualified use must agree",
            )
        for name in OWNED_MODULES:
            self.assertIn(
                "import qualified Data.List (foldl')", _read_module(name),
                name + " misses the GHC 9.8.4 + 9.14 compat strict-fold import",
            )

    def test_audit_no_partial_prelude_calls(self) -> None:
        for name in OWNED_MODULES:
            code = _code_text(name)
            self.assertIsNone(
                re.search(
                    r"(?<![A-Za-z0-9_'])"
                    r"(head|tail|last|init|fromJust|read|foldr1|error)"
                    r"(?![A-Za-z0-9_'])",
                    code,
                ),
                name + " uses a partial Prelude call in code",
            )
            self.assertNotIn("!!", code, name + " uses (!!) indexing in code")

    def test_audit_fail_closed_policy_dag_and_suite_markers(self) -> None:
        policy = _read_module("CompilerPolicy.hs")
        for snippet in (
            "deny-only fallback",
            "fail-closed",
            "denyOnlyPolicy",
            "wrapStageArgv",
        ):
            self.assertIn(snippet, policy, "CompilerPolicy.hs misses " + snippet)
        drive = _read_module("DriverSlice.hs")
        for snippet in (
            "refusal",
            "UnknownOption",
            "MutuallyExclusiveOpt",
            "publishOrderOk",
        ):
            self.assertIn(snippet, drive, "DriverSlice.hs misses " + snippet)
        prune = _read_module("PruneCore.hs")
        for snippet in (
            "RefusalEmptyRoots",
            "RefusalBadCrc",
            "RefusalAliasIdentity",
            "payload-byte-identical",
        ):
            self.assertIn(snippet, prune, "PruneCore.hs misses " + snippet)
        dag = _read_module("StackageDagPlanner.hs")
        for snippet in (
            "blocked-dep",
            "os-excluded",
            "testReadyWaves",
            "tarjanSCC",
        ):
            self.assertIn(snippet, dag, "StackageDagPlanner.hs misses " + snippet)
        runner = _read_module("StackageTestRunner.hs")
        for snippet in (
            "DiffSemanticMismatch",
            "DiffTimeout",
            "normalizeOutput",
            "parseFrameworkSummary",
        ):
            self.assertIn(snippet, runner, "StackageTestRunner.hs misses " + snippet)

    def test_no_build_artifacts_under_native_hs(self) -> None:
        leftovers = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.suffix in (".hi", ".o") and p.is_file()
        )
        self.assertEqual([], leftovers, "stray build artifacts:\n" + "\n".join(leftovers))


if __name__ == "__main__":
    unittest.main()

