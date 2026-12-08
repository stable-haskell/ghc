#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot w253-06 (Goal 0005 / INV-QUAL-006..008): LLVM exception-hygiene triad.

Defect (fixed in this slice, owned ``native-hs/llvm/`` files only):

* Ten check/bench modules caught the overly broad ``SomeException``
  (which also swallows asynchronous exceptions) around external-IO
  gates (spawned tools, files, directories) and forced pure code
  (``evaluate`` of writer/reader/linter/pipeline code).

Fix (owned files only, exact semantics preserved):

* Process-spawn gates (``readProcessWithExitCode`` /
  ``readCreateProcessWithExitCode``) now catch ``IOException`` --
  the only synchronous failure a spawn can raise.
* File/directory gates (``BS.readFile``/``BS.writeFile``,
  ``listDirectory``, ``createDirectory``) now catch ``IOException``.
* Pure ``evaluate`` gates (writer/reader/linter/pipeline forcing)
  now catch ``ErrorCall`` (``error`` refusals, incomplete patterns).
* Gates mixing both modes (``BitcodePipeCheck.trySync`` used by
  ``tryBool``/``isLeftIO``/``extBattery``/``writeSized``; the
  ``f4-dirty refused by writer`` gate in ``LlvmProtoCheck``) catch
  ``ErrorCall`` inside and ``IOException`` outside via nested
  ``try``, so async exceptions propagate instead of becoming a
  silent ``False``. ``PerfNativeLlvmCoreB3Check.legUnknownGlobal``
  (pure ``evaluate``) catches ``ErrorCall``.
* No ``Prelude.read`` call sites existed (only ``readIORef`` /
  ``readProcessWithExitCode`` / ``readBits`` / string literals such
  as ``"mvar.read.loop"``); the triad pins zero unsafe ``read``.
* Every module already carried an explicit export list; the triad
  pins that property for all 49 files.

Triad layout (INV-QUAL-007):

* regression: source-level scan asserting zero ``SomeException``,
  zero unsafe ``read``, zero open exports, and zero banned
  partial/fold tokens across all 49 owned modules (block comments,
  line comments, string literals, and char literals stripped first,
  so S-expression atoms such as ``"tail"``/``"init"``, oracle embeds
  such as ``"table = foldl ..."``/``"mvar.read.loop"``/``"$w!!"``,
  dotted names, and the async-catch oracle strings in
  ``LlvmPhaseBExpandedCorpus3`` never count); exact old-spelling
  pins (``import Control.Exception (SomeException``, ``Either
  SomeException``) absent; narrowed-gate needles
  (``trySync``, ``Either IOException``, ``Either ErrorCall``,
  ``Note [Narrowed exception gates]``) present; a zero-vacuous
  scanner self-check proving the zeros are meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 49
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (shared ``-outputdir``
  under ``/tmp/`` per compiler, ``-package ghc`` per the
  ``check-llvm-bitcode`` Makefile precedent for the ``CmmLlvmToBitcode``
  closure), a live probe that links the writer/reader/sexpr/linter
  units and runs round-trip, refusal-typing (writer refusal raises
  ``ErrorCall``, missing-file read raises ``IOException``), and
  corrupt-input legs end-to-end on both compilers, export-list
  presence, oracle-embed preservation, and a crypto-free probe
  closure (no ``MstgCasHasher``, so no ``-optl-lcrypto`` needed);
* negative (-): corrupt/truncated/garbage inputs refused, missing
  files fail closed, mirrors and detector fixtures refusing bare
  partials, plus static zero-leaked-artifact checks (``.hi``/``.o``
  inside ``native-hs/`` and ``tests/`` are excluded from that scan
  by contract).

``BitcodePipeCheck`` imports ``GotInfoLlvmEmitter``
(``native-hs/codegen/``, owned by another lane), which carries a
pre-existing ``-Widentities`` warning (``fromIntegral (total `mod`
256)``) under the strict set. The slice does not touch that file;
the pipe leg therefore runs the identical strict set minus
``-Werror`` and asserts zero diagnostics located in owned
``native-hs/llvm/`` paths (``test_gotinfo_dep_workaround_still_needed``
pins the exact pre-existing warning so the workaround is dropped
the moment another lane fixes the dep).

Platform policy: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin; on non-darwin, 9.14.1 tests ``skipTest`` cleanly
when it is absent.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [
    "Adr0033FastccS390xCheck.hs",
    "BitcodeLinter.hs",
    "BitcodeOpt.hs",
    "BitcodePipeCheck.hs",
    "BitcodePipeMain.hs",
    "BitcodeSexpr.hs",
    "Bitstream.hs",
    "BitstreamReader.hs",
    "CmmLlvmToBitcode.hs",
    "CmmLlvmToBitcodeCheck.hs",
    "LlvmBitcodeAst.hs",
    "LlvmBitcodeDriver.hs",
    "LlvmBitcodeReader.hs",
    "LlvmBitcodeWriter.hs",
    "LlvmBitcodeWriterCheck.hs",
    "LlvmCastEliminator.hs",
    "LlvmIrQualityAudit.hs",
    "LlvmPhaseBExpandedCheck.hs",
    "LlvmPhaseBExpandedCorpus.hs",
    "LlvmPhaseBExpandedCorpus2.hs",
    "LlvmPhaseBExpandedCorpus3.hs",
    "LlvmPhaseBExpandedEmitter.hs",
    "LlvmPhaseBExpandedMain.hs",
    "LlvmPhaseBExpandedRunner.hs",
    "LlvmPhaseBNofibSuite.hs",
    "LlvmProtoCheck.hs",
    "LlvmProtoTable.hs",
    "LlvmTier3Clean.hs",
    "LlvmTier4Clean.hs",
    "LlvmTypedClosureBuilder.hs",
    "MbLlvmBitstreamB3Check.hs",
    "MbLlvmDriverLinkB3Check.hs",
    "MbLlvmTier2B3Check.hs",
    "MbLlvmTier3B3Check.hs",
    "MbLlvmTier4B3Check.hs",
    "MbLlvmTier5B3Check.hs",
    "MbLlvmTier6B3Check.hs",
    "MbLlvmTier7B3Check.hs",
    "MstgLlvmBenchSuite.hs",
    "MstgLlvmDriver.hs",
    "MstgLlvmMultiLink.hs",
    "MstgLlvmNofibHarness.hs",
    "MstgToLlvmBitcode.hs",
    "MstgToLlvmBitcodeCheck.hs",
    "PerfLlvmCastDriverB3Check.hs",
    "PerfLlvmEmitB3Check.hs",
    "PerfNativeLlvmCoreB3Check.hs",
    "PerfNativeLlvmCorpusB3Check.hs",
    "PerfNativeLlvmRemB3Check.hs",
]

# Files whose gates wrap process spawns: narrowed to IOException.
SPAWN_FILES = [
    "Adr0033FastccS390xCheck.hs",
    "CmmLlvmToBitcodeCheck.hs",
    "LlvmBitcodeWriterCheck.hs",
    "LlvmProtoCheck.hs",
    "MstgLlvmBenchSuite.hs",
    "MstgLlvmNofibHarness.hs",
    "MstgToLlvmBitcodeCheck.hs",
]

# Files with pure-evaluate gates: narrowed to ErrorCall.
EVALUATE_FILES = [
    "BitcodePipeCheck.hs",
    "LlvmProtoCheck.hs",
    "PerfNativeLlvmCoreB3Check.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
# The CmmLlvmToBitcode closure imports GHC internals (GHC.Utils.Logger,
# GHC.Llvm); the check-llvm-bitcode Makefile target builds it with
# -package ghc, so the strict legs do the same.
PKG_GHC = ["-package", "ghc"]
INCLUDES = [
    "-inative-hs/llvm",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
]

OBJDIR_984 = "/tmp/w253-06-obj-984"
OBJDIR_914 = "/tmp/w253-06-obj-914"

DARWIN = sys.platform == "darwin"

class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for name in OWNED:
            raw = (LLVM / name).read_text(encoding="utf-8")
            m = re.search(r"^module\b", raw, re.MULTILINE)
            self.assertIsNotNone(m, name)
            assert m is not None
            head = raw[m.start():raw.index(" where", m.start())]
            self.assertIn("(", head, name)

    def test_oracle_embeds_preserved(self) -> None:
        # String-literal benchmark sources keep their spellings: the
        # slice changed host gates, never benchmark semantics.
        corpus3 = (LLVM / "LlvmPhaseBExpandedCorpus3.hs").read_text(encoding="utf-8")
        self.assertIn('"  SomeException, mask, throwIO, try, fromException)"', corpus3)
        self.assertIn('"      :: IO (Either SomeException Int)"', corpus3)
        self.assertIn("List.foldl'", corpus3)
        corpus = (LLVM / "LlvmPhaseBExpandedCorpus.hs").read_text(encoding="utf-8")
        self.assertIn('"table = foldl (flip insertKv) [] keys"', corpus)
        nofib = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        self.assertIn('"heap = foldl (flip insertSorted) [] [1500,1499 .. 1]"', nofib)

    def test_no_crypto_link_needed(self) -> None:
        # The probe links no MstgCasHasher unit, so no -optl-lcrypto is
        # required on any platform; pin the dep chain crypto-free.
        for name in OWNED:
            self.assertNotIn("MstgCasHasher", _code(LLVM / name), name)
        self.assertNotIn("MstgCasHasher", PROBE_SRC)

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))


class NegativeTests(unittest.TestCase):
    def test_detector_refuses_someexception_fixture(self) -> None:
        self.assertTrue(
            _hits("r <- try act :: IO (Either SomeException Bool)", SOMEEXC_RE))
        self.assertEqual(
            _hits("r <- try act :: IO (Either IOException Bool)", SOMEEXC_RE), [])
        self.assertEqual(
            _hits("r <- try act :: IO (Either ErrorCall Bool)", SOMEEXC_RE), [])

    def test_detector_refuses_unsafe_read_fixture(self) -> None:
        self.assertTrue(_hits("n = read s", UNSAFE_READ_RE))
        for snippet in (
            "x = readIORef r",
            "x = readMaybe s",
            "r <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)",
            "x = readProcessWithExitCode c a i",
            "n = readVBR cur",
        ):
            self.assertEqual(_hits(snippet, UNSAFE_READ_RE), [], snippet)

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_hits(snippet, PARTIAL_RE), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "v = safeIdxB bns k",
            "w = fromMaybe d m",
            "r <- trySync act",
            "w = try (writeBitcodeFile bc m)",
        ):
            self.assertEqual(_hits(snippet, PARTIAL_RE), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_hits("-- y = head xs", PARTIAL_RE), [])
        self.assertEqual(_hits("x = SAtom \"tail\"", PARTIAL_RE), [])
        self.assertEqual(_hits('v = "last-diff"', PARTIAL_RE), [])
        self.assertEqual(_hits('w = "mvar.read.loop"', UNSAFE_READ_RE), [])
        self.assertEqual(_hits('s = "$w!!"', re.compile(r"!!")), [])
        self.assertEqual(_hits('o = "table = foldl (flip f) [] ks"', LAZY_FOLDL_RE), [])
        self.assertEqual(_hits("-- x = foldl' (+) 0 xs", BARE_FOLDL_RE), [])
        self.assertEqual(_hits('e = "  SomeException, mask, throwIO)"', SOMEEXC_RE), [])
        self.assertEqual(_hits("{-# LANGUAGE BangPatterns #-}", PARTIAL_RE), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_hits("v = xs !! k", re.compile(r"!!")))
        self.assertEqual(_hits("v = safeIdx xs k", re.compile(r"!!")), [])

    def test_no_stray_build_artifacts(self) -> None:
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            if not top.is_dir():
                continue
            for path in top.rglob("*"):
                if path.is_file() and path.suffix in {
                        ".hi", ".o", ".dyn_hi", ".dyn_o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()

class RegressionTests(unittest.TestCase):
    def test_zero_someexception_in_code_position(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(LLVM / name), SOMEEXC_RE), [],
                             f"SomeException in {name}")

    def test_zero_unsafe_read_in_code_position(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(LLVM / name), UNSAFE_READ_RE), [],
                             f"unsafe read in {name}")

    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(LLVM / name), BARE_FOLDL_RE), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(LLVM / name), LAZY_FOLDL_RE), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(
                [l for l in _hits(_code(LLVM / name), re.compile(r"!!"))], [],
                f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_hits(_code(LLVM / name), PARTIAL_RE), [],
                             f"partial Prelude call in {name}")

    def test_no_open_exports(self) -> None:
        for name in OWNED:
            raw = (LLVM / name).read_text(encoding="utf-8")
            m = re.search(r"^module\b", raw, re.MULTILINE)
            self.assertIsNotNone(m, f"no module header in {name}")
            assert m is not None
            head = raw[m.start():raw.index(" where", m.start())]
            self.assertIn("(", head, f"open export list in {name}")

    def test_old_someexception_imports_absent(self) -> None:
        for name in OWNED:
            raw = (LLVM / name).read_text(encoding="utf-8")
            self.assertNotIn("import Control.Exception (SomeException", raw, name)

    def test_old_either_someexception_absent(self) -> None:
        for name in OWNED:
            self.assertNotIn("Either SomeException", strip_noise(_code(LLVM / name)), name)

    def test_spawn_gates_narrowed_to_ioexception(self) -> None:
        for name in SPAWN_FILES:
            raw = _code(LLVM / name)
            self.assertIn("Either IOException", raw, name)

    def test_evaluate_gates_narrowed_to_errorcall(self) -> None:
        for name in EVALUATE_FILES:
            raw = _code(LLVM / name)
            self.assertIn("Either ErrorCall", raw, name)

    def test_sync_gate_present_in_pipe(self) -> None:
        raw = _code(LLVM / "BitcodePipeCheck.hs")
        for needle in (
            "Note [Narrowed exception gates]",
            "trySync :: forall a. IO a -> IO (Either String a)",
            "try (try act :: IO (Either ErrorCall a))",
            "IO (Either IOException (Either ErrorCall a))",
            "{-# LANGUAGE ScopedTypeVariables #-}",
        ):
            self.assertIn(needle, raw, f"missing narrowed gate: {needle}")

    def test_f4_refusal_gate_narrowed(self) -> None:
        raw = _code(LLVM / "LlvmProtoCheck.hs")
        self.assertIn(":: IO (Either ErrorCall ())", raw)
        self.assertIn(":: IO (Either IOException (Either ErrorCall ()))", raw)

    def test_scanner_not_vacuous(self) -> None:
        self.assertTrue(_hits("r <- try act :: IO (Either SomeException Bool)", SOMEEXC_RE))
        self.assertTrue(_hits("y = head xs", PARTIAL_RE))
        self.assertTrue(_hits("n = read s", UNSAFE_READ_RE))
        self.assertTrue(_hits("x = foldl' (+) 0 xs", BARE_FOLDL_RE))
        self.assertTrue(_hits("x = foldl (+) 0 xs", LAZY_FOLDL_RE))
        # String literals, comments, and qualified/total spellings never count.
        self.assertEqual(_hits('"r :: IO (Either SomeException Int)"', SOMEEXC_RE), [])
        self.assertEqual(_hits("-- r :: IO (Either SomeException Int)", SOMEEXC_RE), [])
        self.assertEqual(_hits("r <- try act :: IO (Either IOException Bool)", SOMEEXC_RE), [])
        self.assertEqual(_hits("x = readIORef r", UNSAFE_READ_RE), [])
        self.assertEqual(_hits("x = readMaybe s", UNSAFE_READ_RE), [])
        self.assertEqual(_hits("x = Data.List.foldl' (+) 0 xs", BARE_FOLDL_RE), [])

    def test_gotinfo_dep_workaround_still_needed(self) -> None:
        # Trip-wire: GotInfoLlvmEmitter (native-hs/codegen/, another
        # lane) carries the pre-existing -Widentities warning the pipe
        # leg works around. If another lane fixes it, drop the relaxed
        # pipe leg and compile the pipe with plain -Werror.
        dep = ROOT / "native-hs" / "codegen" / "GotInfoLlvmEmitter.hs"
        self.assertIn("fromIntegral (total `mod` 256)", dep.read_text(encoding="utf-8"))

class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = _require_ghc984(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc)}",
        )

    def test_ghc914_present_or_skipped_per_platform(self) -> None:
        ghc = _require_ghc914(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc)}",
        )

    def test_owned_set_matches_lane(self) -> None:
        on_disk = sorted(p.name for p in LLVM.glob("*.hs"))
        self.assertEqual(sorted(OWNED), on_disk,
                         "new lane file escaping the hygiene gate")

    def test_all_fortyeight_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED:
            if target == "BitcodePipeCheck.hs":
                continue
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_fortyeight_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in OWNED:
            if target == "BitcodePipeCheck.hs":
                continue
            proc = run_ghc_strict(ghc, OBJDIR_914, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.14:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_pipe_relaxed_reports_zero_owned_diagnostics_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = run_ghc_pipe_relaxed(ghc, OBJDIR_984)
        self.assertEqual(
            proc.returncode, 0,
            f"relaxed pipe build failed on GHC 9.8.4:\n{proc.stderr[-4000:]}",
        )
        self.assertEqual(owned_diagnostics(proc), [],
                         "strict diagnostics in owned paths")

    def test_pipe_relaxed_reports_zero_owned_diagnostics_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = run_ghc_pipe_relaxed(ghc, OBJDIR_914)
        self.assertEqual(
            proc.returncode, 0,
            f"relaxed pipe build failed on GHC 9.14:\n{proc.stderr[-4000:]}",
        )
        self.assertEqual(owned_diagnostics(proc), [],
                         "strict diagnostics in owned paths")

    def test_live_probe_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_probe(ghc, OBJDIR_984)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W253-PROBE-OK refusal=errorcall-ioexception", proc.stdout)

    def test_live_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_probe(ghc, OBJDIR_914)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W253-PROBE-OK refusal=errorcall-ioexception", proc.stdout)

def build_and_run_probe(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="w253-06-probe-") as tmp:
        probe = Path(tmp) / "W253Probe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        exe = Path(tmp) / "w253-probe"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            str(probe), "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=900,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=300,
        )


def tearDownModule() -> None:
    for objdir in (OBJDIR_984, OBJDIR_914):
        shutil.rmtree(objdir, ignore_errors=True)


def _require_ghc984(tc: unittest.TestCase) -> str:
    ghc = find_ghc984()
    tc.assertIsNotNone(ghc, "GHC 9.8.4 is required everywhere in this triad")
    assert ghc is not None
    return ghc


def _require_ghc914(tc: unittest.TestCase) -> str:
    ghc = find_ghc914()
    if ghc is None and not DARWIN:
        tc.skipTest("GHC 9.14.1 absent on non-darwin; skipping 9.14 leg")
    tc.assertIsNotNone(ghc, "GHC 9.14.1 is required on darwin")
    assert ghc is not None
    return ghc

PROBE_SRC = r"""-- SPDX-License-Identifier: Apache-2.0
-- | W253 probe: writer/reader/sexpr/linter run proof plus the
-- narrowed-exception typing the slice relies on: writer refusal
-- raises 'ErrorCall' (caught by the harness 'ErrorCall' gates) and a
-- missing-file read raises 'IOException' (caught by the harness
-- 'IOException' gates). Corrupt inputs refuse as 'Left'.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)
import BitcodeLinter (lintModule)

import qualified Data.ByteString as BS
import Control.Exception (ErrorCall, IOException, evaluate, try)
import Data.Either (isLeft)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

i32 :: LlvmType
i32 = TyInt 32

retZero :: LlvmFunc
retZero = LlvmFunc
  { funName = "main"
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i32
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry" [IRet (Just (i32, ValConst (ConstInt i32 0)))]]
  }

tiny :: LlvmModule
tiny = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = "tiny"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [retZero]
  , modThinLtoSummary = False
  }

plantUser :: LlvmFunc
plantUser = retZero
  { funName = "plant_user"
  , funBody = Just [LlvmBlock "entry"
      [ ICast CPtrToInt (ValGlobal "plant_ptr") (TyInt 64)
      , IRet (Just (i32, ValTmp 0))
      ]]
  }

plant :: LlvmModule
plant = tiny
  { modSourceFile = "plant"
  , modGlobals =
      [ LlvmGlobal "plant_ptr" LExternal VDefault False TyPtr
          Nothing Nothing Nothing UANone []
      ]
  , modFuncs = [plantUser]
  }

badMod :: LlvmModule
badMod = LlvmModule "" "" "bad" [] []
  [ retZero
      { funName = "bad"
      , funBody = Just [LlvmBlock "entry"
          [ ICall TailNone CCC (TyFun i32 [] False)
              (ValGlobal "missing_callee") [] []
          , IRet (Just (i32, ValTmp 0))
          ]]
      }
  ] False

check :: String -> Bool -> IO ()
check _ True = pure ()
check name False = do
  putStrLn ("W253-PROBE-FAIL: " ++ name)
  hPutStrLn stderr ("W253-PROBE-FAIL: " ++ name)
  exitFailure

main :: IO ()
main = do
  check "roundtrip" (thawBitcode (encodeModule tiny) == Right tiny)
  check "reencode-identity"
    (case thawBitcode (encodeModule tiny) of
      Right m -> encodeModule m == encodeModule tiny
      Left _ -> False)
  check "sexpr-roundtrip" (thawBcSexpr (freezeBcSexpr tiny) == Right tiny)
  check "lint-clean" (null (lintModule tiny))
  check "lint-flags-cast" (not (null (lintModule plant)))
  rRefuse <- try (evaluate (BS.length (encodeModule badMod)))
    :: IO (Either ErrorCall Int)
  check "writer-refusal-is-errorcall" (isLeft rRefuse)
  rMissing <- try (do
      bs <- BS.readFile "/tmp/w253-06-definitely-missing-9f2c/missing.bc"
      _ <- evaluate (BS.length bs)
      return bs) :: IO (Either IOException BS.ByteString)
  check "missing-file-is-ioexception" (isLeft rMissing)
  check "corrupt-refused"
    (isLeft (thawBitcode BS.empty)
      && isLeft (thawBitcode (BS.pack [0x00, 0x01, 0x02, 0x03])))
  let bs = encodeModule tiny
  check "truncated-refused"
    (isLeft (thawBitcode (BS.take (BS.length bs - 1) bs))
      && isLeft (thawBitcode (BS.take (BS.length bs `div` 2) bs)))
  putStrLn "W253-PROBE-OK refusal=errorcall-ioexception"
"""

def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: several owned files are `module Main`,
    # so a single combined `--make` would clash (duplicate Main).
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *PKG_GHC, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/llvm/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def run_ghc_pipe_relaxed(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    """Strict set minus ``-Werror`` for the pipe target.

    ``BitcodePipeCheck`` imports the unowned ``GotInfoLlvmEmitter``
    (``native-hs/codegen/``), which carries a pre-existing
    ``-Widentities`` warning. ``-Werror`` is dropped for this one leg
    so the build completes; the test then asserts zero diagnostics
    located in owned ``native-hs/llvm/`` paths instead.
    """
    cmd = [
        ghc, "--make",
        *[f for f in STRICT_FLAGS if f != "-Werror"],
        *PKG_GHC, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        "native-hs/llvm/BitcodePipeCheck.hs",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def owned_diagnostics(proc: subprocess.CompletedProcess[str]) -> list[str]:
    return [
        line.strip()
        for line in proc.stderr.splitlines()
        if OWNED_DIAG_RE.search(line)
    ]

def _safe_isfile(path: Path) -> bool:
    """Return True iff *path* is an existing regular file, failing closed."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Sorted glob failing closed on OSError."""
    try:
        return sorted(base.glob(pattern))
    except OSError:
        return []


def find_ghc_via_ghcup(version: str) -> str | None:
    """Locate ``ghc-<version>`` via the default ghcup install locations."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path("/opt/ghc/bin") / f"ghc-{version}",
    ]
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    return None


def _find_ghc_nix(major: str) -> str | None:
    cands = _safe_glob(Path("/nix/store"), f"*ghc-{major}*/bin/ghc")
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.8.4") or _find_ghc_nix("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.14.1") or _find_ghc_nix("9.14")


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()

def strip_noise(src: str) -> str:
    """Drop block/line comments, string literals, and char literals."""
    out: list[str] = []
    i, n = 0, len(src)
    depth = 0
    while i < n:
        if src.startswith("{-", i):
            depth += 1
            out.append("  ")
            i += 2
        elif depth > 0 and src.startswith("-}", i):
            depth -= 1
            out.append("  ")
            i += 2
        elif depth > 0:
            out.append("\n" if src[i] == "\n" else " ")
            i += 1
        elif src[i] == '"':
            out.append('""')
            i += 1
            while i < n and src[i] != '"':
                if src[i] == "\n":
                    out.append("\n")
                    i += 1
                elif src[i] == "\\" and i + 1 < n:
                    out.append("  ")
                    i += 2
                else:
                    out.append(" ")
                    i += 1
            i += 1
        elif src[i] == "'" and i + 2 < n and src[i + 2] == "'":
            out.append("   ")
            i += 3
        elif src[i] == "'" and i + 3 < n and src[i + 1] == "\\" and src[i + 3] == "'":
            out.append("    ")
            i += 4
        elif src.startswith("--", i):
            j = src.find("\n", i)
            if j < 0:
                break
            i = j
        else:
            out.append(src[i])
            i += 1
    return "".join(out)


def _code(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _hits(raw: str, rx: re.Pattern[str]) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if rx.search(line)]

# A SomeException token in code position (string/comment stripped first).
SOMEEXC_RE = re.compile(r"(?<![\w'])SomeException\b")
# An unsafe bare read: word-shaped; readMaybe/readIORef/readFile/
# readProcessWithExitCode/reads/readHex never match (word char follows).
UNSAFE_READ_RE = re.compile(r"(?<![\w'])read\b")
# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|undefined)\b"
    r"|(?<![\w'])read\b"
)
# A GHC diagnostic located in an owned file.
OWNED_DIAG_RE = re.compile(
    r"native-hs/llvm/\S+:\d+:\d+: (warning|error)")
