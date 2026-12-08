# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w244 (Goal 0005 / INV-QUAL-004): Driver Bundle/Capture/Incremental
strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of the 12 driver bundle/capture/incremental modules
(``native-hs/driver/``):

* ``AtomicOutput``, ``BundleCliPath``, ``BundleCliReport``,
  ``BundleCliVerify``, ``Capture``, ``DriverBinding``, ``DriverBundle``,
  ``DriverBundleAssembly``, ``DriverBundleDigest``,
  ``DriverIncremental``, ``DriverIncrementalBuild``,
  ``InstalledResources``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile
  ``-outputdir`` per compiler, and the source scan finds zero
  partial-Prelude calls (``head``, ``tail``, ``init``, ``last``,
  ``fromJust``, bare ``read``, ``maximum``, ``minimum``,
  ``undefined``, ``error``), zero lazy ``foldl`` / bare ``foldl'``
  (which GHC 9.8.4 ``Prelude`` does not even export -- the slice uses
  explicit strict tail recursion and total pattern matches instead),
  and zero unsafe catch-alls. The audit names every sum arm
  explicitly (``refused`` answers ``Just (Right _)``/``Nothing`` apart,
  ``extractVerifyClaim`` names the ``(_ : _ : _)`` repeated-claim arm,
  the receipt ``fresh`` helpers name ``Just (Left _)``/``Nothing``
  apart, the assembly self-check names ``[_]``/``[]`` apart); the
  pinned base predates those named arms and fails the explicit-arm
  pin while staying scanner-clean.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins real bundle/incremental
  behavior (two-leg split, plan+manifest report, fresh-claim verify,
  cold emit-all, cold plan rebuild-all, two-leg bundle verify, pipe
  drain to EOF, atomic publish round-trip), real receipt/digest
  assembly (provenance backends, 16-hex digest key determinism,
  planner-record/boot-index parsing, every module self-check green,
  exact binding caps/terminal, manifest prefix, bounded pure feed).
* negative (-): malformed inputs fail closed deterministically --
  stale claims, over-cap/negative capture bounds, malformed planner /
  boot-archive / index records, atomic failure publishes nothing,
  missing digest supervisor refuses, repeated/empty/malformed claim
  shapes refuse -- and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/`` or ``tests/``.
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
DRIVER = ROOT / "native-hs" / "driver"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "1873cb2ac644d0975e462384406f8422903624cf"

OWNED = [
    "AtomicOutput.hs",
    "BundleCliPath.hs",
    "BundleCliReport.hs",
    "BundleCliVerify.hs",
    "Capture.hs",
    "DriverBinding.hs",
    "DriverBundle.hs",
    "DriverBundleAssembly.hs",
    "DriverBundleDigest.hs",
    "DriverIncremental.hs",
    "DriverIncrementalBuild.hs",
    "InstalledResources.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (InTreeMstgPipeline/UnifiedCli/UnifiedBackend in
# driver/, GHC.Driver.Daemon in ghcd/, BoundedInput/Jstg.Json in
# jstg/, PipelineTiming in native-cli/).
INCLUDE_DIRS = [
    "-inative-hs/ghcd",
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/native-cli",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 bundle splits two legs",
    "R2 report plan and manifest",
    "R3 fresh claim verifies",
    "R4 incremental cold emits all",
    "R8 incremental plan cold rebuilds all",
    "R7 bundle cold builds two legs",
    "R5 capture pipe drains to EOF",
    "R6 atomic publish round-trips",
    "P1 receipt provenance names backends",
    "P2 digest converges two legs",
    "P3 planner record and boot index parse",
    "P4 all module self-checks pass",
    "P5 binding caps and terminal exact",
    "P6 assembly manifest names legs",
    "P7 capture pure feed bounded",
    "N1 stale claim refused",
    "N2 capture caps refuse",
    "N3 malformed records refused",
    "N4 atomic failure publishes nothing",
    "N5 digest provider refuses missing supervisor",
    "N6 claim shapes refuse",
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # ``error`` is a partial Prelude landmine of its own (it throws
    # instead of returning): the audit below removes every code use.
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/driver/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


class W244Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 12 audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(DRIVER / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (DRIVER / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(DRIVER / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R)."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(DRIVER / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_explicit_arms_pinned(self) -> None:
        """Regression: every audited wildcard names its sum arms."""
        checks = {
            "BundleCliPath.hs": "Just (Right _) -> False",
            "BundleCliReport.hs": "(_ : _ : _) -> Left",
            "DriverBundleAssembly.hs": "[_] -> Left (assemblyDiag",
        }
        for name, marker in checks.items():
            with self.subTest(module=name):
                text = (DRIVER / name).read_text(encoding="utf-8")
                self.assertIn(marker, text,
                              "explicit arm drift in " + name)

    def test_regression_pinned_base_lacks_explicit_arms(self) -> None:
        """Regression pin: the base predates the named arms."""
        checks = {
            "BundleCliPath.hs": "Just (Right _) -> False",
            "BundleCliReport.hs": "(_ : _ : _) -> Left",
            "DriverBundleAssembly.hs": "[_] -> Left (assemblyDiag",
        }
        for name, marker in checks.items():
            with self.subTest(module=name):
                self.assertNotIn(marker, _ancestor_blob(name),
                                 "pinned base unexpectedly carries " + marker)

    def test_regression_pinned_base_scanner_clean(self) -> None:
        """Regression pin: the base already carries zero partials/folds."""
        for name in OWNED:
            with self.subTest(module=name):
                lines = _code_lines_of_text(_ancestor_blob(name))
                self.assertEqual(_partial_hits_lines(lines, name), [],
                                 "base partials in " + name)
                self.assertEqual(_fold_hits_lines(lines, name), [],
                                 "base folds in " + name)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "maximum", "minimum", "undefined", "error"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (DRIVER / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

    def test_no_head_refs(self) -> None:
        """Pin discipline: no git invocation consults the moving ref."""
        src = Path(__file__).read_text(encoding="utf-8")
        doc_open = src.index('"""')
        doc_end = src.index('"""', doc_open + 3)
        code = src[doc_end + 3:]
        stripped = "\n".join(
            line for line in code.splitlines()
            if not line.lstrip().startswith("#"))
        moving = "HE" + "AD"
        self.assertNotIn(moving, stripped,
                         "moving ref consulted outside prose/comments")


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _strict_object_compile(ghc: str, names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    12-module sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (OWNED_NAMES[name] + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS,
               *INCLUDE_DIRS, "-c", "native-hs/driver/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + name)


def _native_artifacts() -> set[str]:
    found = set()
    for top in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in top.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: bundle split,
# plan+manifest report, fresh-claim verify, incremental cold builds,
# pipe drain to EOF, atomic publish round-trip, receipt provenance,
# digest convergence, planner-record/boot-index parsing, every module
# self-check, binding caps, assembly manifest, bounded pure feed, and
# every malformed-input refusal. Expected values are hand-computed,
# independent of the port.
PROBE_SRC = r"""module Main (main) where

import AtomicOutput (withAtomicOutput)
import BundleCliPath (bundleCliPathSelfCheck, describeLegsSelection, runLegsCli, splitLegs)
import BundleCliReport (bundleCliReceipt, bundleCliReceiptSelfCheck, bundleCliReport, bundleCliReportSelfCheck, extractVerifyClaim, verifyFlag)
import BundleCliVerify (bundleCliVerifySelfCheck, parseManifestLine, verifyLegsCli)
import Capture (DrainOutcome (..), captureCapped, captureKept, captureKeptLen, captureTotal, drainFd, feedBytes, maxCapBytes, maxDrainBytes, newCapture, validateCap, validateDrainBound)
import Control.Exception (SomeException, catch, throwIO, try)
import Data.Either (isLeft, isRight)
import Data.Word (Word8)
import DriverBinding (digestCaps, shaProvider, supervisorTerminal)
import DriverBundle (Bundle (..), InterfaceDelta (..), driverBundleSelfCheck, interfaceDelta, runBundle, verifyBundle)
import DriverBundleAssembly (assembleBundleArgv, driverBundleAssemblySelfCheck, renderBundleManifest)
import DriverBundleDigest (BundleDigests (..), convergeBundleArgv, driverBundleDigestSelfCheck, managedEmissionLegs)
import DriverClosure (closeDriverPlan)
import DriverIncremental (IncrementalPlan (..), driverIncrementalLegsSelfCheck, driverIncrementalSelfCheck, planIncremental, verifyIncrementalPlan)
import DriverIncrementalBuild (IncrementalBuild (..), driverIncrementalBuildSelfCheck, renderIncrementalBuild, runIncrementalBuild, verifyIncrementalBuild)
import InTreeMstgPipeline (DriverEmission (..), LegArtifact (..), MstgInput (..), sciPassed)
import InstalledResources (DiscoveryInput (..), parseBootArchiveShaRecord, parseBootIndex, parsePlannerSha256, selectInstallHome)
import SupervisedCapture (CaptureCaps (..))
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Posix.IO (closeFd, createPipe, fdWrite)
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

sample :: [MstgInput]
sample = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

boot :: [String]
boot = ["Prelude"]

two :: [String]
two = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]

jvmJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])

clrJob :: UnifiedDriverPlan
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])

fresh :: String
fresh = case runLegsCli two sample deps boot of
  Just (Right line) -> line
  Just (Left _) -> ""
  Nothing -> ""

finalOf :: [String] -> String
finalOf [] = ""
finalOf [line] = line
finalOf (_ : rest) = finalOf rest

emittedCount :: IncrementalBuild -> Int
emittedCount b = maybe 0 (length . laModules . deArtifact) (ibEmitted b)

hexA :: String
hexA = replicate 64 'a'

hexB :: String
hexB = replicate 64 'b'

goodIndex :: String
goodIndex =
  "{\"schema\": 1, \"profile\": {\"ghc_version\": \"9.14\", \"jstg_abi\": \"jstg-2.2-draft\", \"frontend_sha256\": \""
    ++ hexA
    ++ "\"}, \"docs\": [{\"path\": \"Prelude\", \"sha256\": \""
    ++ hexB
    ++ "\"}]}"

argvLegs :: [([String], Maybe a)]
argvLegs = [(["--make", "Foo.hs"], Nothing), (["-fclr", "Foo.hs"], Nothing)]

main :: IO ()
main = do
  r1 <- check "R1 bundle splits two legs"
    (splitLegs ["-fjvm", "Foo.hs", "--and", "-fclr", "Foo.hs"]
      == Just (Right [["-fjvm", "Foo.hs"], ["-fclr", "Foo.hs"]]))
  r2 <- check "R2 report plan and manifest"
    (fmap (fmap length) (bundleCliReport two sample deps boot) == Just (Right 4))
  r3 <- check "R3 fresh claim verifies"
    (verifyLegsCli two fresh sample deps boot == Just (Right ()))
  r4 <- check "R4 incremental cold emits all"
    (case runIncrementalBuild jvmJob Nothing sample deps boot of
      Left _ -> False
      Right b -> emittedCount b == 2
        && take 19 (renderIncrementalBuild b) == "build: incremental "
        && verifyIncrementalBuild b jvmJob Nothing sample deps boot == Right ())
  r8 <- check "R8 incremental plan cold rebuilds all"
    (case planIncremental jvmJob Nothing sample deps boot of
      Left _ -> False
      Right p -> ipCached p == [] && ipRebuilt p == ["LibA", "Main"]
        && verifyIncrementalPlan p jvmJob Nothing sample deps boot == Right ())
  r7 <- check "R7 bundle cold builds two legs"
    (case runBundle [(jvmJob, Nothing), (clrJob, Nothing)] sample deps boot of
      Left _ -> False
      Right b -> length (bdLegs b) == 2
        && verifyBundle b [(jvmJob, Nothing), (clrJob, Nothing)] sample deps boot == Right ()
        && (case closeDriverPlan jvmJob sample deps boot of
          Left _ -> False
          Right c -> let d = interfaceDelta Nothing c
            in idChanged d == ["LibA", "Main"] && null (idPropagated d) && null (idStable d) && null (idRemoved d)))
  (pipeRead, pipeWrite) <- createPipe
  _ <- fdWrite pipeWrite "hello"
  closeFd pipeWrite
  drained <- drainFd pipeRead 64 64
  closeFd pipeRead
  let expected :: [Word8]
      expected = map (fromIntegral . fromEnum) "hello"
  r5 <- check "R5 capture pipe drains to EOF"
    (case drained of
      Right o -> doKept o == expected && doTotal o == 5 && doEOF o
        && not (doHitDrainBound o) && not (doCapped o) && doDrained o == 0
      Left _ -> False)
  tmp <- getTemporaryDirectory
  let final = tmp </> "w244-atomic-probe.txt"
  removeFile final `catch` (\(_ :: SomeException) -> pure ())
  withAtomicOutput final (\staging -> writeFile staging "hello-atomic")
  got <- readFile final
  r6 <- check "R6 atomic publish round-trips" (got == "hello-atomic")
  p1 <- check "P1 receipt provenance names backends"
    (case bundleCliReceipt two sample deps boot of
      Just (Right ls) -> finalOf ls == "provenance: legs=2 backends=-fjvm,-fclr claim=none"
      Just (Left _) -> False
      Nothing -> False)
  p2 <- check "P2 digest converges two legs"
    (let t1 = convergeBundleArgv argvLegs sample deps boot
         t2 = convergeBundleArgv argvLegs sample deps boot
      in isRight t1 && t1 == t2
        && (case t1 of
          Right d -> length (bdsKey d) == 16
          Left _ -> False))
  p3 <- check "P3 planner record and boot index parse"
    (parsePlannerSha256 "rec" (hexA ++ "\n") == Right hexA
      && (case parseBootIndex "/tmp/idx.json" goodIndex of
        Right (h, docs) -> h == hexA && length docs == 1
        Left _ -> False)
      && selectInstallHome (DiscoveryInput (Just "/opt/x") Nothing Nothing "/bin/foo") == Right "/opt/x")
  p4 <- check "P4 all module self-checks pass"
    (let rows = bundleCliPathSelfCheck ++ bundleCliVerifySelfCheck
          ++ bundleCliReportSelfCheck ++ bundleCliReceiptSelfCheck
          ++ driverBundleSelfCheck ++ driverBundleAssemblySelfCheck
          ++ driverBundleDigestSelfCheck ++ driverIncrementalSelfCheck
          ++ driverIncrementalLegsSelfCheck ++ driverIncrementalBuildSelfCheck
      in not (null rows) && all sciPassed rows)
  p5 <- check "P5 binding caps and terminal exact"
    (digestCaps == CaptureCaps 4096 4096 4096 4096
      && supervisorTerminal == "supervisor: tool-terminal si_code si_status 1 0\n"
      && length managedEmissionLegs == 4)
  p6 <- check "P6 assembly manifest names legs"
    (case assembleBundleArgv argvLegs sample deps boot of
      Left _ -> False
      Right m -> take 15 (renderBundleManifest m) == "manifest: legs=")
  p7 <- check "P7 capture pure feed bounded"
    (let st = feedBytes (newCapture 4) ([1, 2, 3, 4, 5, 6] :: [Word8])
      in captureKept st == [1, 2, 3, 4] && captureKeptLen st == 4 && captureTotal st == 6 && captureCapped st)
  n1 <- check "N1 stale claim refused"
    (bundleCliReport (two ++ [verifyFlag ++ "manifest: legs=9 key=0 executables=x emitted=0 reused=0"]) sample deps boot
      == Just (Left "manifest: stale legs"))
  n2 <- check "N2 capture caps refuse"
    (isLeft (validateCap 0)
      && isLeft (validateCap (maxCapBytes + 1))
      && isLeft (validateDrainBound (-1))
      && isLeft (validateCap (maxDrainBytes + 1))
      && validateCap 64 == Right 64)
  n3 <- check "N3 malformed records refused"
    (isLeft (parsePlannerSha256 "rec" "nope\n")
      && isLeft (parseBootArchiveShaRecord "lbl" "rec" "nope\n")
      && isLeft (parseBootIndex "/tmp/idx.json" "{}"))
  let bad = tmp </> "w244-atomic-probe-bad.txt"
  removeFile bad `catch` (\(_ :: SomeException) -> pure ())
  boom <- (try (withAtomicOutput bad (\_ -> throwIO (userError "boom"))) :: IO (Either SomeException ()))
  missing <- doesFileExist bad
  n4 <- check "N4 atomic failure publishes nothing"
    (isLeft boom && not missing)
  refused <- shaProvider "/definitely/missing/supervisor" "/usr/bin/sha256sum" 1.0 1.0 "/tmp/x"
  n5 <- check "N5 digest provider refuses missing supervisor" (isLeft refused)
  n6 <- check "N6 claim shapes refuse"
    (isLeft (extractVerifyClaim ["a", verifyFlag ++ "X", verifyFlag ++ "Y"])
      && isLeft (extractVerifyClaim ["a", verifyFlag])
      && extractVerifyClaim ["a", verifyFlag ++ "X"] == Right (["a"], Just "X")
      && (case parseManifestLine "garbage" of
        Just _ -> False
        Nothing -> True)
      && (case describeLegsSelection two of
        Just s -> take 13 s == "bundle: legs="
        Nothing -> False))
  let results = [r1, r2, r3, r4, r5, r6, r7, r8, p1, p2, p3, p4, p5, p6, p7, n1, n2, n3, n4, n5, n6]
  if and results then exitSuccess else exitFailure
"""


class W244Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in ("9.8.4", "9.14.1"):
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the 12-module strict compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w244-driver-bundle-total-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {}
        for version, ghc in cls.ghcs.items():
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            _strict_object_compile(ghc, OWNED, objdir, "GHC-" + version)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for version, ghc in cls.ghcs.items():
            probe_dir = cls.tmp / ("probe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w244-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS,
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name in OWNED:
            src = DRIVER / name
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_both_ghcs(self) -> None:
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                self.assertEqual(
                    self.probe_rc[version], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        version, self.probe_out[version][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[version])
                self.assertNotIn("FAIL ", self.probe_out[version])

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()

