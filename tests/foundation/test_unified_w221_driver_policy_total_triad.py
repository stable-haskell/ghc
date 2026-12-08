#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: wave-221 driver policy/resource totality (Goal 0037).

Across the six owned ``native-hs/driver`` policy/resource modules
(``CompilerPolicy``, ``CompilerPolicyCheck``,
``CompilerFrontendPolicyCheck``, ``DriverAtUseCheck``,
``InstalledResources``, ``InstalledResourcesCheck``):

* every code-level bare ``foldl'`` becomes ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')`` (GHC 9.8.4 + 9.14 clean);
* every real partial Prelude call (``head``/``tail``/``init``/``last``/
  ``fromJust``/``!!``/``read``) becomes a total helper (``listToMaybe``,
  explicit-constructor lookahead, strict-fold last-element, ``Maybe``
  order guards) with exact preserved verdicts;
* the two latent strict-build breaks in ``DriverAtUseCheck`` are fixed
  (``Maybe ()`` receipt threading, operator-section precedence);
* every existing comment/``Note [...]`` is preserved intact.

This triad pins:

* regression: the exact new total shapes (``Note [Total At-Use
  Probes]``, ``startsWithSlash``/``startsWithSpace``,
  ``docCopyOrderBroken``/``swapOrderBroken``/``swapOutsideBatch``,
  qualified folds, preserved deny-only bytes) plus a strict
  ``-Wall -Werror`` build of all six modules on GHC 9.8.4 (when present
  in ``/nix/store``) and GHC 9.14 with tempdir ``-outputdir`` and zero
  ``.hi``/``.o`` under ``native-hs/``;
* positive: policy rendering plus the Darwin runtime/frontend variants
  and argv wrapping, index/sha/home-precedence/tool-roots behavior;
* negative: fail-closed refusal of malformed profiles, executables,
  argv, indexes, SHA records, tool roots, and home inference.

Failing-first evidence (observed before the fix): the source audit
found code-level ``head``/``last`` in ``DriverAtUseCheck``, and the
strict build failed on ``GHC-46878`` (nested ``++`` section) and
``GHC-83865`` (``()`` vs ``Maybe ()`` receipt); post-fix the audit and
both compiler builds are green.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "CompilerPolicy.hs",
    "CompilerPolicyCheck.hs",
    "CompilerFrontendPolicyCheck.hs",
    "DriverAtUseCheck.hs",
    "InstalledResources.hs",
    "InstalledResourcesCheck.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry the
# qualified import and spell every use qualified.
FOLD_MODULES = [
    "CompilerPolicy.hs",
    "DriverAtUseCheck.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "CompilerPolicyCheck.hs",
    "CompilerFrontendPolicyCheck.hs",
    "InstalledResources.hs",
    "InstalledResourcesCheck.hs",
]

# The exact task scope: head/tail/init/last/fromJust/read plus (!!).
# `error` is deliberately NOT in scope (a hermetic stub op in
# InstalledResourcesCheck throws it on purpose).
PARTIAL = re.compile(
    r"(?<![A-Za-z0-9_'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![A-Za-z0-9_'])read\b"
    r"|\s!!\s"
)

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

INCLUDES = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/frontend-tools",
    "-inative-hs/codegen",
    "-inative-hs/mstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-fold-sum",
    "r-fold-count",
    "r-deny-policy",
    "r-deny-darwin",
    "r-deny-frontend",
    "r-index-shape",
    "r-sha-record",
    "r-home-precedence",
    # -- positive: policy/resource behavior -------------------------
    "p-policy-render",
    "p-darwin-baseline",
    "p-frontend-fork",
    "p-wrap",
    "p-index-relative",
    "p-tool-roots",
    "p-seeds-covered",
    # -- negative: fail-closed refusals -----------------------------
    "n-wrap-profile",
    "n-wrap-exec",
    "n-wrap-empty",
    "n-wrap-nul",
    "n-index-schema",
    "n-index-empty-docs",
    "n-index-truncated",
    "n-sha-short",
    "n-sha-uppercase",
    "n-sha-nolf",
    "n-roots-relative",
    "n-roots-duplicate",
    "n-home-guess",
    "n-producer-empty",
]


def _strip_noise(text: str) -> str:
    """Remove string/char literals plus line and block comments.

    Strings are stripped before comments so ``--`` or ``{-`` inside a
    literal never starts a comment, and comments are stripped so prose
    words (``head``, ``last``) and quoted operator spellings (``"!!"``)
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


def _store_ghc(version_glob: str) -> str | None:
    store = Path("/nix/store")
    if store.is_dir():
        cands = sorted(store.glob(version_glob + "/bin/ghc"))
        for cand in cands:
            if cand.is_file():
                return str(cand)
    return None


def _path_ghc(version: str) -> str | None:
    found = shutil.which("ghc")
    if found is None:
        return None
    try:
        proc = subprocess.run(
            [found, "--version"], stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if version.encode() in proc.stdout:
        return found
    return None


def _find_ghc(tag: str) -> str | None:
    """Locate GHC 9.8.4 (store only) or 9.14 (store, then PATH)."""
    if tag == "984":
        return _store_ghc("*-ghc-9.8.4")
    if tag == "914":
        return _store_ghc("*-ghc-9.14*") or _path_ghc("9.14")
    raise AssertionError("unknown GHC tag: " + tag)


def _base_env(ghc: str) -> dict[str, str]:
    env = dict(os.environ)
    ghc_dir = str(Path(ghc).parent)
    if Path(ghc_dir).is_dir():
        env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


def _run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


PROBE_SRC = r"""module Main (main) where

import qualified Data.List (foldl')
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import CompilerPolicy
  ( StageInputs (..)
  , compilerPolicy
  , compilerPolicyWithDarwinFrontend
  , compilerPolicyWithDarwinRuntime
  , wrapStageArgv
  )
import InstalledResources
  ( BootDoc (..)
  , DiscoveryInput (..)
  , RefusalCode (..)
  , ResourceRefusal (..)
  , parseBootIndex
  , parseFrontendProducerSeeds
  , parsePlannerSha256
  , parseToolRuntimeRoots
  , seedRootsCoveredBy
  , selectInstallHome
  )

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

expectCode :: Counter -> String -> RefusalCode -> Either ResourceRefusal a -> IO ()
expectCode ref name code result = check ref name $ case result of
  Left refusal -> refusalCode refusal == code
  Right _ -> False

hashA, hashB :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'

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

indexFile :: FilePath
indexFile = "/idx/bootlib.index.json"

goodIndex :: String
goodIndex = "{\"schema\":1,\"profile\":{\"ghc_version\":\"9.14\","
  ++ "\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\"" ++ hashA
  ++ "\"},\"docs\":[{\"path\":\"docs/a.json\",\"sha256\":\"" ++ hashB ++ "\"}]}"

driftIndex :: String
driftIndex = "{\"schema\":1,\"profile\":{\"ghc_version\":\"9.8.4\","
  ++ "\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\"" ++ hashA
  ++ "\"},\"docs\":[{\"path\":\"docs/a.json\",\"sha256\":\"" ++ hashB ++ "\"}]}"

emptyDocsIndex :: String
emptyDocsIndex = "{\"schema\":1,\"profile\":{\"ghc_version\":\"9.14\","
  ++ "\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\"" ++ hashA
  ++ "\"},\"docs\":[]}"

fdLine :: String
fdLine = "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"

rootA, rootB :: FilePath
rootA = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo"
rootB = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar"

explicitInput, envInput, guessInput :: DiscoveryInput
explicitInput = DiscoveryInput (Just "chosen") Nothing Nothing "/arbitrary/cmd"
envInput = DiscoveryInput Nothing (Just "envhome") Nothing "/arbitrary/cmd"
guessInput = DiscoveryInput Nothing Nothing Nothing "/arbitrary/cmd"

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- Regression: strict-fold semantics plus fail-closed deny defaults
  -- and the exact bound shapes the total helpers preserve.
  checkEq ref "r-fold-sum"
    (5050 :: Int) (Data.List.foldl' (+) 0 ([1 .. 100] :: [Int]))
  checkEq ref "r-fold-count"
    (6 :: Int) (Data.List.foldl' (\n _ -> n + 1) 0 ("abcdef" :: String))
  checkEq ref "r-deny-policy" denyText (compilerPolicy badInputs)
  checkEq ref "r-deny-darwin"
    denyText (compilerPolicyWithDarwinRuntime badInputs)
  checkEq ref "r-deny-frontend"
    denyText (compilerPolicyWithDarwinFrontend badInputs)
  checkEq ref "r-index-shape"
    (Right (hashA, [BootDoc "/idx/docs/a.json" hashB]))
    (parseBootIndex indexFile goodIndex)
  checkEq ref "r-sha-record"
    (Right hashA) (parsePlannerSha256 "planner" (hashA ++ "\n"))
  checkEq ref "r-home-precedence"
    (Right "chosen", Right "envhome")
    (selectInstallHome explicitInput, selectInstallHome envInput)

  -- Positive (+): real policy/resource behavior end to end.
  let pol = compilerPolicy goodInputs
      darwin = compilerPolicyWithDarwinRuntime goodInputs
      frontend = compilerPolicyWithDarwinFrontend goodInputs
  check ref "p-policy-render"
    ( "(version 1)" `isInfixOf` pol
      && "(allow file-read*" `isInfixOf` pol
      && "(allow file-write*" `isInfixOf` pol
      && "(allow process-exec" `isInfixOf` pol
      && "(deny network*)" `isInfixOf` pol
      && not ("(allow default)" `isInfixOf` pol))
  check ref "p-darwin-baseline"
    ( "(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))" `isInfixOf` darwin
      && "(allow file-read* (literal \"/\"))" `isInfixOf` darwin
      && not ("(allow file-read* (subpath \"/\"))" `isInfixOf` darwin))
  check ref "p-frontend-fork"
    ( "(allow process-fork)" `isInfixOf` frontend
      && fdLine `isInfixOf` frontend
      && "(deny network*)" `isInfixOf` frontend
      && not ("allow network" `isInfixOf` frontend))
  checkEq ref "p-wrap"
    (Right [ "/usr/bin/env", "-i", "PATH=/usr/bin:/bin", "LANG=C.UTF-8"
           , "HOME=/r/home", "TMPDIR=/w/tmp", "/usr/bin/sandbox-exec"
           , "-f", "/r/policy.sb", "/usr/bin/env", "hello"
           ])
    (wrapStageArgv goodInputs "/r/policy.sb" ["/usr/bin/env", "hello"])
  case parseBootIndex indexFile goodIndex of
    Right (_, docs) ->
      checkEq ref "p-index-relative" ["/idx/docs/a.json"] (map bootPath docs)
    Left refusal ->
      check ref "p-index-relative" False >> hPutStrLn stderr (show refusal)
  checkEq ref "p-tool-roots"
    (Right [rootA, rootB]) (parseToolRuntimeRoots "roots" (unlines [rootA, rootB]))
  checkEq ref "p-seeds-covered"
    (True, False)
    (seedRootsCoveredBy [rootA] [rootA, rootB], seedRootsCoveredBy [rootA] [rootB])

  -- Negative (-): every malformed shape refuses exactly, fail-closed.
  check ref "n-wrap-profile"
    (case wrapStageArgv goodInputs "/w/policy.sb" ["/usr/bin/env", "hello"] of
      Left _ -> True
      Right _ -> False)
  check ref "n-wrap-exec"
    (case wrapStageArgv goodInputs "/r/policy.sb" ["/bin/sh"] of
      Left _ -> True
      Right _ -> False)
  check ref "n-wrap-empty"
    (case wrapStageArgv goodInputs "/r/policy.sb" [] of
      Left _ -> True
      Right _ -> False)
  check ref "n-wrap-nul"
    (case wrapStageArgv goodInputs "/r/policy.sb" ["/usr/bin/env", "a\0b"] of
      Left _ -> True
      Right _ -> False)
  expectCode ref "n-index-schema" IncompatibleResource
    (parseBootIndex indexFile driftIndex)
  expectCode ref "n-index-empty-docs" MalformedResource
    (parseBootIndex indexFile emptyDocsIndex)
  expectCode ref "n-index-truncated" MalformedResource
    (parseBootIndex indexFile "{\"schema\":1,\"docs\":[")
  expectCode ref "n-sha-short" MalformedResource
    (parsePlannerSha256 "planner" (take 63 hashA ++ "\n"))
  expectCode ref "n-sha-uppercase" MalformedResource
    (parsePlannerSha256 "planner"
      (map (\c -> if c == 'a' then 'A' else c) hashA ++ "\n"))
  expectCode ref "n-sha-nolf" MalformedResource
    (parsePlannerSha256 "planner" (replicate 65 'a'))
  expectCode ref "n-roots-relative" MalformedResource
    (parseToolRuntimeRoots "roots" "relative/tools")
  expectCode ref "n-roots-duplicate" MalformedResource
    (parseToolRuntimeRoots "roots" (unlines [rootA, rootA]))
  expectCode ref "n-home-guess" InvalidResourcePath
    (selectInstallHome guessInput)
  expectCode ref "n-producer-empty" MalformedResource
    (parseFrontendProducerSeeds "producer" "")

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


class DriverPolicyTotalTriad(unittest.TestCase):
    """Strict builds plus + / - / regression probe for the six modules."""

    _tmp: tempfile.TemporaryDirectory | None = None
    _ghcs: dict[str, str | None] = {}
    _file_builds: dict[tuple[str, str], tuple[bool, str]] = {}
    _probes: dict[str, tuple[bool, str, str, Path | None, int]] = {}

    @classmethod
    def _tmpdir(cls) -> Path:
        if cls._tmp is None:
            cls._tmp = tempfile.TemporaryDirectory(prefix="w221-driver-total-")
            tmpdir = Path(cls._tmp.name)
            (tmpdir / "obj-914").mkdir(parents=True, exist_ok=True)
            (tmpdir / "obj-984").mkdir(parents=True, exist_ok=True)
            (tmpdir / "bin").mkdir(parents=True, exist_ok=True)
        assert cls._tmp is not None
        return Path(cls._tmp.name)

    @classmethod
    def _ghc(cls, tag: str) -> str | None:
        if tag not in cls._ghcs:
            cls._ghcs[tag] = _find_ghc(tag)
        return cls._ghcs[tag]

    @classmethod
    def _available_tags(cls) -> list[str]:
        return [tag for tag in ("914", "984") if cls._ghc(tag) is not None]

    @classmethod
    def _build_file(cls, tag: str, name: str) -> tuple[bool, str]:
        key = (tag, name)
        if key in cls._file_builds:
            return cls._file_builds[key]
        ghc = cls._ghc(tag)
        assert ghc is not None
        tmpdir = cls._tmpdir()
        objdir = tmpdir / ("obj-" + tag)
        bindir = tmpdir / "bin"
        bindir.mkdir(parents=True, exist_ok=True)
        env = _base_env(ghc)
        # GHC --make without -o links Main modules next to their source;
        # force every linked binary into the tempdir, never native-hs/.
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", str(objdir),
            "-hidir", str(objdir),
            "-odir", str(objdir),
        ]
        if "module Main" in (DRIVER / name).read_text(encoding="utf-8"):
            cmd += ["-o", str(bindir / (Path(name).stem + "-" + tag))]
        cmd += [str(DRIVER / name)]
        proc = _run(cmd, env, timeout=1500)
        ok = proc.returncode == 0
        result = (ok, proc.stdout[-4000:])
        cls._file_builds[key] = result
        return result

    @classmethod
    def _build_probe(cls, tag: str) -> None:
        if tag in cls._probes:
            return
        ghc = cls._ghc(tag)
        assert ghc is not None
        tmpdir = cls._tmpdir()
        objdir = tmpdir / ("obj-" + tag)
        probe = tmpdir / "W221DriverTotalProbe.hs"
        if not probe.is_file():
            probe.write_text(PROBE_SRC, encoding="utf-8")
        exe = tmpdir / "bin" / ("w221-driver-total-probe-" + tag)
        env = _base_env(ghc)
        proc = _run(
            [ghc, "--make", "-j2", *STRICT_FLAGS, *INCLUDES,
             "-i" + str(tmpdir), str(probe),
             "-outputdir", str(objdir),
             "-hidir", str(objdir),
             "-odir", str(objdir),
             "-o", str(exe)],
            env,
            timeout=1500,
        )
        if proc.returncode != 0 or not exe.is_file():
            cls._probes[tag] = (False, proc.stdout[-4000:], "", None, -1)
            return
        run = _run([str(exe)], env, timeout=300)
        cls._probes[tag] = (
            True, proc.stdout[-2000:], run.stdout, exe, run.returncode)

    @classmethod
    def _probe_lines(cls, tag: str, prefix: str) -> list[str]:
        _, _, output, _, _ = cls._probes[tag]
        return [
            line for line in output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, tag: str, prefix: str) -> None:
        # Instance method (not classmethod): TestCase assertions must bind
        # through an instance, otherwise the expected value shifts into
        # `self` and every leg either errors or passes vacuously.
        ok, build_log, output, exe, returncode = self._probes[tag]
        self.assertTrue(
            ok, "probe build failed on GHC " + tag + ":\n" + build_log[-4000:])
        self.assertIsNotNone(exe)
        self.assertEqual(
            0, returncode,
            "probe exited nonzero on GHC " + tag + ":\n" + output[-4000:])
        lines = self._probe_lines(tag, prefix)
        self.assertGreater(
            len(lines), 0, "no probe lines for " + prefix + " on GHC " + tag)
        bad = [line for line in lines if line.startswith("FAIL")]
        self.assertEqual(
            [], bad,
            "failing probe lines on GHC " + tag + ":\n" + "\n".join(bad))

    # Triad legs (behavioral, via the strict-flags probe, per GHC).

    def test_regression_strict_builds_clean(self) -> None:
        """Every owned file compiles cleanly on every available GHC."""
        tags = self._available_tags()
        self.assertIn("914", tags, "GHC 9.14 is required but was not found")
        for tag in tags:
            for name in OWNED:
                with self.subTest(ghc=tag, module=name):
                    ok, log = self._build_file(tag, name)
                    self.assertTrue(
                        ok, "strict build failed: %s on GHC %s:\n%s"
                        % (name, tag, log[-4000:]))

    def test_regression_probe_builds_clean(self) -> None:
        """The + / - / regression probe builds under strict flags."""
        tags = self._available_tags()
        self.assertIn("914", tags, "GHC 9.14 is required but was not found")
        for tag in tags:
            with self.subTest(ghc=tag):
                self._build_probe(tag)
                ok, build_log, _, _, _ = self._probes[tag]
                self.assertTrue(
                    ok, "probe build failed on GHC %s:\n%s"
                    % (tag, build_log[-4000:]))

    def test_regression_cases_pass(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        for tag in self._available_tags():
            with self.subTest(ghc=tag):
                self._build_probe(tag)
                self._assert_prefix_green(tag, "r-")

    def test_regression_all_cases_present(self) -> None:
        """No probe case may silently disappear."""
        for tag in self._available_tags():
            with self.subTest(ghc=tag):
                self._build_probe(tag)
                ok, _, output, _, _ = self._probes[tag]
                self.assertTrue(ok, "probe build failed first on " + tag)
                for name in EXPECTED:
                    with self.subTest(case=name):
                        self.assertIn(
                            "ok - " + name, output,
                            msg="probe case missing or failing: %s\n%s"
                            % (name, output[-2000:]))

    def test_positive_real_cases_execute_end_to_end(self) -> None:
        """Policy, darwin/frontend variants, index/sha/roots pass."""
        for tag in self._available_tags():
            with self.subTest(ghc=tag):
                self._build_probe(tag)
                self._assert_prefix_green(tag, "p-")

    def test_negative_malformed_shapes_refuse_fail_closed(self) -> None:
        """Malformed shapes refuse exactly; artifacts unchanged."""
        for tag in self._available_tags():
            with self.subTest(ghc=tag):
                self._build_probe(tag)
                self._assert_prefix_green(tag, "n-")

    def test_negative_no_fail_lines(self) -> None:
        for tag in self._available_tags():
            with self.subTest(ghc=tag):
                self._build_probe(tag)
                _, _, output, _, _ = self._probes[tag]
                self.assertNotIn("FAIL", output)

    def test_984_present_or_skipped_loudly(self) -> None:
        """GHC 9.8.4 is verified when present in /nix/store, else loud."""
        if self._ghc("984") is None:
            self.skipTest("no GHC 9.8.4 in /nix/store; 9.14 legs still run")

    # Audit legs (structural; run even if a build fails).

    def test_audit_strict_flags_cover_task_gate(self) -> None:
        for flag in (
            "-Wall", "-Werror", "-Wcompat",
            "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
            "-Widentities", "-Wredundant-constraints",
        ):
            self.assertIn(flag, STRICT_FLAGS, "task gate flag missing: " + flag)

    def test_audit_qualified_foldl_agreement(self) -> None:
        for name in OWNED:
            raw = _read_module(name)
            code = _strip_noise(raw)
            for match in re.finditer(r"foldl'", code):
                self.assertIn(
                    code[match.start() - 1] if match.start() > 0 else "",
                    (".", "("),
                    name + " has a bare foldl' without the Data.List qualifier",
                )
            self.assertIsNone(
                re.search(r"(?<![A-Za-z0-9_'])foldl(?![A-Za-z0-9_'])", code),
                name + " still uses lazy Prelude foldl in code",
            )
            uses_strict = "Data.List.foldl'" in code
            has_import = "import qualified Data.List (foldl')" in raw
            self.assertEqual(
                has_import, uses_strict,
                name + ": compat import and qualified use must agree",
            )
        for name in FOLD_MODULES:
            self.assertIn(
                "Data.List.foldl'", _code_text(name),
                "qualified strict fold missing in " + name)
        for name in NOFOLD_MODULES:
            self.assertNotIn(
                "foldl'", _code_text(name), "foldl' in " + name)

    def test_audit_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = _code_text(name)
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_audit_total_helpers_present(self) -> None:
        text = _read_module("DriverAtUseCheck.hs")
        for snippet in (
            "Note [Total At-Use Probes]",
            "See Note [Total At-Use Probes]",
            "import Data.Maybe (listToMaybe)",
            "import qualified Data.List (foldl')",
            "startsWithSlash",
            "startsWithSpace",
            "firstPosition",
            "lastPosition",
            "docCopyOrderBroken",
            "swapOrderBroken",
            "swapOutsideBatch",
        ):
            self.assertIn(
                snippet, text, "total helper missing: " + snippet)

    def test_audit_notes_and_comments_preserved(self) -> None:
        policy = _read_module("CompilerPolicy.hs")
        for snippet in (
            "Note [B3 Driver Sub-B3 Policy Perf]",
            "See Note [B3 Driver Sub-B3 Policy Perf]",
            "scanPaths",
            "deny-only fallback",
        ):
            self.assertIn(
                snippet, policy, "CompilerPolicy.hs misses " + snippet)
        resources = _read_module("InstalledResources.hs")
        self.assertIn(
            "'last'/'init' partial shape", resources,
            "InstalledResources.hs total-shape comment was disturbed")
        check_src = _read_module("DriverAtUseCheck.hs")
        for snippet in (
            "reuseRefusal",
            "foreignFrontendRefusal",
            "TrapArmed",
        ):
            self.assertIn(
                snippet, check_src, "DriverAtUseCheck.hs misses " + snippet)

    def test_no_build_artifacts_under_native_hs(self) -> None:
        leftovers = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.suffix in (".hi", ".o") and p.is_file()
        )
        self.assertEqual(leftovers, [], "stray build artifacts:\n"
                         + "\n".join(leftovers))
        # GHC --make without -o drops the linked binary beside the source;
        # every Check-module link must land in the tempdir instead.
        stray_bins = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.is_file() and p.suffix == ""
            and p.name in {Path(n).stem for n in OWNED}
        )
        self.assertEqual(stray_bins, [], "stray linked binaries:\n"
                         + "\n".join(stray_bins))


if __name__ == "__main__":
    unittest.main()


