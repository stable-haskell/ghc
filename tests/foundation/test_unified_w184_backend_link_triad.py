#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for unified multi-target backend link (w184-14).

Audit of ``native-hs/mstg/UnifiedMultiTargetLink.hs`` and
``native-hs/mstg/UnifiedBackendPipeline.hs`` found three gaps the
merge/dispatch layers tolerated silently:

* Cross-target objects: input modules disagreeing on ``mstgTarget``
  merged without a word (one leg's object emitted from another leg's
  bytes), a backend leg paired with a foreign target spelling was
  never agreed against the registry, and emitted artifacts were
  checked at creation but never re-verified against their own leg,
  so a swapped object could ship under the wrong extension.
* Missing linker scripts: no leg pinned a required link script, so
  a native-image leg without its link step emitted an unlinked
  object instead of refusing.
* Duplicate entry units: the same ``(unit, name)`` pair (or the same
  backend leg) entering twice merged/emitted twice instead of
  refusing.

Fix (additive only, no existing signature changed): the link module
gains ``checkUniformModuleTarget`` / ``checkDuplicateEntryUnits`` /
``requiredLinkScript`` / ``allRequiredLinkScripts`` /
``requireLinkScripts`` / ``expectedMagic`` /
``checkArtifactForTarget`` / ``checkArtifactsForTargets`` plus a
``loLinkScripts`` option defaulting to every required script, all
wired through ``linkModules`` under
``Note [W184 Multi-Target Link Hardening]``; the pipeline module
gains ``checkBackendTargetAgreement`` / ``requiredBackendScript`` /
``requireBackendScripts`` / ``checkDuplicateBackends`` /
``validateBackendLink`` under ``Note [W184 Backend Link Binding]``.

INV-QUAL-007 triad mapping (all legs live in this module, executed
against the real Haskell sources under strict ``-Wall -Werror``):

* regression: mixed-target inputs refuse, a duplicate ``(unit,
  name)`` pair refuses, a missing linker script refuses (both
  sides), a swapped artifact (PE bytes in the jar slot) refuses, a
  cross-leg ``jvm``/``clr10`` pairing refuses, and a duplicated
  backend refuses. Pre-fix the probe does not compile
  (``Variable not in scope: checkUniformModuleTarget`` and
  friends), proving the gap.
* positive (+): uniform/empty targets pass, distinct units pass,
  image legs need no script, required scripts pass (including by
  absolute-path basename), canonical ``-jN`` order holds,
  backend/target roundtrips agree, the ``-Xverify:all`` gate and
  good-magic artifacts pass.
* negative (-): unknown/empty spellings refuse, wrong-script sets
  refuse, duplicate dispatches refuse, and forbidden ``-Xverify``
  argv refuses.

The live leg compiles the embedded probe (``-Wall -Werror``)
against the real library sources and runs its 44 legs; it skips
loudly when no GHC toolchain is present. The harness works on both
macOS and Linux under ``nix develop --offline``, adding
``-optl-lcrypto`` on Linux where the CAS hasher links OpenSSL
(``sys.platform.startswith('linux')``).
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
LINK = ROOT / "native-hs/mstg/UnifiedMultiTargetLink.hs"
PIPELINE = ROOT / "native-hs/mstg/UnifiedBackendPipeline.hs"
MAKEFILE = ROOT / "Makefile"

EXPECTED_TOTAL = 44

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]

INCLUDE_DIRS = [
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/clr",
    "native-hs/codegen",
    "native-hs/declscc",
    "native-hs/wasmgc",
    "native-hs/driver",
    "native-hs/llvm",
    "native-hs/ghcd",
    "native-hs/plan",
    "native-hs/frontend-tools",
]


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """Both hardened modules exist at their owned paths."""
        for path in (LINK, PIPELINE):
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))


class RegressionLegPresent(unittest.TestCase):
    def test_fail_closed_validators_present(self) -> None:
        """The regression refusals are in place (probe fails to build without them)."""
        link = LINK.read_text(encoding="utf-8")
        for token in ("checkUniformModuleTarget",
                      "checkDuplicateEntryUnits",
                      "requiredLinkScript",
                      "allRequiredLinkScripts",
                      "requireLinkScripts",
                      "expectedMagic",
                      "checkArtifactForTarget",
                      "checkArtifactsForTargets",
                      "loLinkScripts"):
            self.assertIn(token, link, "regression leg missing: " + token)
        pipe = PIPELINE.read_text(encoding="utf-8")
        for token in ("checkBackendTargetAgreement",
                      "requiredBackendScript",
                      "requireBackendScripts",
                      "checkDuplicateBackends",
                      "validateBackendLink"):
            self.assertIn(token, pipe, "regression leg missing: " + token)

    def test_existing_request_layer_preserved(self) -> None:
        """Additive-only change: existing strict entry points keep their shape."""
        link = LINK.read_text(encoding="utf-8")
        for token in ("parseLinkTargetsStrict ::",
                      "validateLinkInputs ::",
                      "linkModules\n  :: LinkOptions -> [LinkTarget] -> [MstgModule]",
                      "sortLinkTargets = sort . nub"):
            self.assertIn(token, link, "compat signature missing: " + token)
        pipe = PIPELINE.read_text(encoding="utf-8")
        for token in ("parseBackendTargetsStrict ::",
                      "resolveBackendFlag ::",
                      "renderBackendDispatch ::"):
            self.assertIn(token, pipe, "compat signature missing: " + token)


class PositiveLegPresent(unittest.TestCase):
    def test_positive_policy_present(self) -> None:
        """Positive (+) policy: defaults carry every script; canonical order kept."""
        link = LINK.read_text(encoding="utf-8")
        for token in ("loLinkScripts = allRequiredLinkScripts",
                      "sortLinkTargets targets",
                      "checkArtifactsForTargets emitted"):
            self.assertIn(token, link, "positive (+) leg missing: " + token)
        pipe = PIPELINE.read_text(encoding="utf-8")
        for token in ("sortUnifiedBackends legs",
                      "checkVerifyArgv",
                      "renderBackendDispatch"):
            self.assertIn(token, pipe, "positive (+) leg missing: " + token)


class NegativeLegPresent(unittest.TestCase):
    def test_negative_refusals_present(self) -> None:
        """Negative (-) refusals: every defect class fails closed with a reason."""
        for path in (LINK, PIPELINE):
            text = path.read_text(encoding="utf-8")
            for token in ("cross-target",
                          "missing linker script",
                          "refusing rather than"):
                self.assertIn(token, text, "negative (-) leg missing in " + path.name + ": " + token)
        link = LINK.read_text(encoding="utf-8")
        self.assertIn("duplicate entry unit", link)
        pipe = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("duplicate backend", pipe)


class HarnessPortability(unittest.TestCase):
    def test_linux_crypto_link_flag(self) -> None:
        """The harness links CAS/OpenSSL on Linux and stays macOS-clean."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("sys.platform.startswith('linux')", text,
                      "harness must branch on sys.platform.startswith('linux')")
        self.assertIn("-optl-lcrypto", text,
                      "harness must pass -optl-lcrypto when linking on Linux")

    def test_zero_new_product_flags(self) -> None:
        """The slice adds no product CLI surface to the hardened modules."""
        for path in (LINK, PIPELINE):
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name)

    def test_notes_defined_once_and_referenced(self) -> None:
        """Each new Note is defined once and See-referenced by the new API."""
        for path, note in ((LINK, "W184 Multi-Target Link Hardening"),
                           (PIPELINE, "W184 Backend Link Binding")):
            text = path.read_text(encoding="utf-8")
            defs = re.findall(r"^-- Note \[" + re.escape(note) + r"\]",
                              text, re.M)
            self.assertEqual(len(defs), 1,
                             "Note must be defined exactly once in " + path.name)
            self.assertGreaterEqual(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", text)), 2,
                "new API must See-reference the Note in " + path.name)


PROBE_HS = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString as BS
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Backend (UnifiedBackend (..))
import MstgAst (MstgModule (..))
import UnifiedBackendPipeline
  ( checkBackendTargetAgreement
  , checkDuplicateBackends
  , checkVerifyArgv
  , parseBackendTargetsStrict
  , renderBackendDispatch
  , requireBackendScripts
  , requiredBackendScript
  , sortUnifiedBackends
  , validateBackendLink
  )
import UnifiedMultiTargetLink
  ( LinkArtifact (..)
  , LinkTarget (..)
  , allLinkTargets
  , allRequiredLinkScripts
  , checkArtifactForTarget
  , checkDuplicateEntryUnits
  , checkUniformModuleTarget
  , parseLinkTargetsStrict
  , requireLinkScripts
  , requiredLinkScript
  , sortLinkTargets
  , validateLinkInputs
  )

type Tally = IORef (Int, Int)

check :: Tally -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Tally -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

isLeft :: Either a b -> Bool
isLeft v = case v of
  Left _ -> True
  Right _ -> False

mkMod :: String -> String -> String -> MstgModule
mkMod unit name target = MstgModule unit name target "3.0" [] [] [] [] [] []

jvmMod :: MstgModule
jvmMod = mkMod "U" "A" "jvm25"

clrMod :: MstgModule
clrMod = mkMod "U" "B" "clr10"

legRegressionTargets :: Tally -> IO ()
legRegressionTargets ref = do
  check ref "regression-mixed-targets-refused"
    (isLeft (checkUniformModuleTarget [jvmMod, clrMod]))
  checkEq ref "regression-mixed-targets-message"
    (Left "link: cross-target object mismatch: input modules disagree on MSTG target clr10 vs jvm25 (refusing rather than mixing objects across ABI profiles)")
    (checkUniformModuleTarget [jvmMod, clrMod])
  check ref "regression-duplicate-unit-refused"
    (isLeft (checkDuplicateEntryUnits [jvmMod, jvmMod]))
  checkEq ref "regression-duplicate-unit-message"
    (Left "link: duplicate entry unit: U:A enters the link twice (refusing rather than merging one unit twice)")
    (checkDuplicateEntryUnits [jvmMod, jvmMod])

legRegressionScripts :: Tally -> IO ()
legRegressionScripts ref = do
  check ref "regression-missing-link-script-refused"
    (isLeft (requireLinkScripts [LinkDarwinMachO] []))
  checkEq ref "regression-missing-link-script-message"
    (Left "link: missing linker script: darwin-arm64 requires \"darwin-arm64-link.ld\" (refusing rather than emitting an unlinked object)")
    (requireLinkScripts [LinkDarwinMachO] [])
  check ref "regression-missing-backend-script-refused"
    (isLeft (requireBackendScripts [BackendNCG] []))

legRegressionObjects :: Tally -> IO ()
legRegressionObjects ref = do
  check ref "regression-swapped-artifact-refused"
    (isLeft (checkArtifactForTarget
      (LinkArtifact LinkJvmJar "x-jvm-jar.jar" (BS.pack [0x4D, 0x5A, 0x90, 0x00]) [])))
  check ref "regression-cross-leg-pair-refused"
    (isLeft (checkBackendTargetAgreement BackendJVM "clr10"))
  check ref "regression-duplicate-backend-refused"
    (isLeft (checkDuplicateBackends [BackendJVM, BackendJVM]))
  check ref "regression-empty-dispatch-refused"
    (isLeft (validateBackendLink [] []))

legPositiveTargets :: Tally -> IO ()
legPositiveTargets ref = do
  checkEq ref "positive-uniform-targets-pass"
    (Right ()) (checkUniformModuleTarget [jvmMod, mkMod "U" "B" "jvm25"])
  checkEq ref "positive-single-target-pass"
    (Right ()) (checkUniformModuleTarget [jvmMod])
  checkEq ref "positive-empty-target-agrees"
    (Right ()) (checkUniformModuleTarget [mkMod "U" "A" "", jvmMod])
  checkEq ref "positive-distinct-units-pass"
    (Right ()) (checkDuplicateEntryUnits [jvmMod, clrMod])

legPositiveScripts :: Tally -> IO ()
legPositiveScripts ref = do
  checkEq ref "positive-jar-needs-no-script"
    Nothing (requiredLinkScript LinkJvmJar)
  checkEq ref "positive-dll-needs-no-script"
    Nothing (requiredLinkScript LinkCilDll)
  checkEq ref "positive-image-legs-pass-without-scripts"
    (Right ()) (requireLinkScripts [LinkJvmJar, LinkCilDll] [])
  checkEq ref "positive-darwin-script-pinned"
    (Just "darwin-arm64-link.ld") (requiredLinkScript LinkDarwinMachO)
  checkEq ref "positive-wasm-script-pinned"
    (Just "wasmgc-link.ld") (requiredLinkScript LinkWasmGc)
  checkEq ref "positive-all-scripts-satisfy-all-targets"
    (Right ()) (requireLinkScripts allLinkTargets allRequiredLinkScripts)
  checkEq ref "positive-absolute-script-path-matches"
    (Right ()) (requireLinkScripts [LinkDarwinMachO] ["/opt/link/darwin-arm64-link.ld"])

legPositiveOrder :: Tally -> IO ()
legPositiveOrder ref = do
  checkEq ref "positive-all-expands-in-canonical-order"
    (Right allLinkTargets) (parseLinkTargetsStrict ["all"])
  checkEq ref "positive-target-order-canonical"
    [LinkJvmJar, LinkDarwinMachO] (sortLinkTargets [LinkDarwinMachO, LinkJvmJar])
  checkEq ref "positive-backend-parses"
    (Right [BackendJVM]) (parseBackendTargetsStrict ["jvm"])
  checkEq ref "positive-backend-order-canonical"
    [BackendCLR, BackendWasmGC] (sortUnifiedBackends [BackendWasmGC, BackendCLR])
  checkEq ref "positive-dispatch-render-order-independent"
    (renderBackendDispatch [BackendCLR, BackendWasmGC])
    (renderBackendDispatch [BackendWasmGC, BackendCLR])

legPositiveGates :: Tally -> IO ()
legPositiveGates ref = do
  checkEq ref "positive-agreement-roundtrip"
    (Right ()) (checkBackendTargetAgreement BackendJVM "jvm25")
  checkEq ref "positive-verify-argv"
    (Right ()) (checkVerifyArgv ["-Xverify:all"])
  checkEq ref "positive-managed-dispatch-valid"
    (Right ()) (validateBackendLink [BackendJVM] [])
  checkEq ref "positive-managed-leg-needs-no-script"
    Nothing (requiredBackendScript BackendJVM)
  checkEq ref "positive-native-leg-script-pinned"
    (Just "aarch64-apple-darwin.ld") (requiredBackendScript BackendNCG)
  checkEq ref "positive-inputs-pass-through"
    (Right [jvmMod]) (validateLinkInputs [jvmMod])
  checkEq ref "positive-good-dll-artifact-passes"
    (Right (LinkArtifact LinkCilDll "x.dll" (BS.pack [0x4D, 0x5A, 0x90, 0x00]) []))
    (checkArtifactForTarget
      (LinkArtifact LinkCilDll "x.dll" (BS.pack [0x4D, 0x5A, 0x90, 0x00]) []))
  checkEq ref "positive-good-jar-artifact-passes"
    (Right (LinkArtifact LinkJvmJar "x.jar" (BS.pack [0x50, 0x4B, 0x03, 0x04, 0x00]) []))
    (checkArtifactForTarget
      (LinkArtifact LinkJvmJar "x.jar" (BS.pack [0x50, 0x4B, 0x03, 0x04, 0x00]) []))

legNegativeSpellings :: Tally -> IO ()
legNegativeSpellings ref = do
  check ref "negative-unknown-link-target-refused"
    (isLeft (parseLinkTargetsStrict ["bogus"]))
  check ref "negative-missing-link-targets-refused"
    (isLeft (parseLinkTargetsStrict []))
  check ref "negative-unknown-backend-spelling-refused"
    (isLeft (checkBackendTargetAgreement BackendJVM "bogus"))

legNegativeScripts :: Tally -> IO ()
legNegativeScripts ref = do
  check ref "negative-wrong-link-script-refused"
    (isLeft (requireLinkScripts [LinkWasmGc] ["darwin-arm64-link.ld"]))
  check ref "negative-wrong-backend-script-refused"
    (isLeft (requireBackendScripts [BackendNCG] ["wasmgc-link.ld"]))

legNegativeDispatch :: Tally -> IO ()
legNegativeDispatch ref = do
  check ref "negative-duplicate-dispatch-refused"
    (isLeft (parseBackendTargetsStrict ["jvm", "jvm"]))
  check ref "negative-duplicate-validate-refused"
    (isLeft (validateBackendLink [BackendJVM, BackendJVM] []))

legNegativeVerify :: Tally -> IO ()
legNegativeVerify ref = do
  check ref "negative-verify-none-forbidden"
    (isLeft (checkVerifyArgv ["-Xverify:none"]))
  check ref "negative-verify-absent-refused"
    (isLeft (checkVerifyArgv []))

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  legRegressionTargets ref
  legRegressionScripts ref
  legRegressionObjects ref
  legPositiveTargets ref
  legPositiveScripts ref
  legPositiveOrder ref
  legPositiveGates ref
  legNegativeSpellings ref
  legNegativeScripts ref
  legNegativeDispatch ref
  legNegativeVerify ref
  (p, f) <- readIORef ref
  putStrLn ("probe passed " ++ show p ++ " failed " ++ show f)
  if f == 0 then exitSuccess else exitFailure
"""


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    # Anchor on the `?=` assignment: recipe lines like
    # `PINNED_GHC="$(PINNED_GHC)" ...` must not match.
    match = re.search(r"^PINNED_GHC\s*\?=\s*(\S+)", text, re.M)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


def _include_flags() -> list[str]:
    found = []
    for entry in INCLUDE_DIRS:
        path = ROOT / entry
        if path.is_dir():
            found.append("-i" + str(path))
    return found


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W184BackendLinkProbe.hs"
    src.write_text(PROBE_HS, encoding="utf-8")
    binary = bindir / "w184-backend-link-probe"
    ghc = _pinned_ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC toolchain: backend-link probe deferred")
    # The CAS hasher links OpenSSL on Linux (CC_SHA256 is macOS-only);
    # macOS needs no extra link flag.
    extra = ["-optl-lcrypto"] if sys.platform.startswith('linux') else []
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + PACKAGES
        + _include_flags() + extra
        + [str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.exists():
        return build, None
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


class BackendLinkProbeLive(unittest.TestCase):
    output: str = ""
    returncode: int = -1
    built: bool = False
    build_log: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w184-14-backend-link-"))
        cls._tmp = tmp
        try:
            finished, binary = _build_probe(tmp)
        except unittest.SkipTest:
            raise
        cls.output = finished.stdout
        cls.returncode = finished.returncode
        cls.built = binary is not None
        cls.build_log = "" if cls.built else finished.stdout[-4000:]

    def _lines(self, prefix: str) -> list[str]:
        return [
            line for line in self.output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, prefix: str) -> None:
        self.assertTrue(
            self.built,
            "probe build failed (failing-first reproducer):\n" + self.build_log,
        )
        self.assertEqual(
            0, self.returncode,
            "probe exited nonzero:\n" + self.output[-4000:],
        )
        lines = self._lines(prefix)
        self.assertGreater(len(lines), 0, "no probe lines for " + prefix)
        bad = [line for line in lines if line.startswith("FAIL")]
        self.assertEqual([], bad, "failing probe lines:\n" + "\n".join(bad))

    def test_regression_link_refusals(self) -> None:
        """Mixed targets, duplicate units, missing scripts, swapped objects refuse."""
        self._assert_prefix_green("regression-")

    def test_positive_link_policy(self) -> None:
        """Uniform inputs, pinned scripts, canonical order, gates pass."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_refused(self) -> None:
        """Unknown spellings, wrong scripts, duplicate dispatches refuse."""
        self._assert_prefix_green("negative-")

    def test_live_tally_clean(self) -> None:
        """All probe legs green under -Wall -Werror."""
        self.assertTrue(
            self.built,
            "probe build failed (failing-first reproducer):\n" + self.build_log,
        )
        self.assertEqual(
            0, self.returncode,
            "probe exited nonzero:\n" + self.output[-4000:],
        )
        match = re.search(r"probe passed (\d+) failed (\d+)", self.output)
        self.assertIsNotNone(match, "missing tally in probe output")
        assert match is not None
        self.assertEqual(match.group(2), "0", "probe failures:\n" + self.output)
        self.assertEqual(match.group(1), str(EXPECTED_TOTAL),
                         "leg count regressed:\n" + self.output)


if __name__ == "__main__":
    unittest.main()
