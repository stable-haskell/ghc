#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w218` codegen sim/verifier foldl'/total-head hardening.

Across the six owned `native-hs/codegen` sim/verifier modules:

* every code-level bare `foldl'` becomes `Data.List.foldl'` behind
  `import qualified Data.List (foldl')` in the 4 `*SimOracle.hs` modules
  (GHC 9.8.4 + 9.14 clean);
* every real partial `B.head` becomes the total `byteHead1` helper
  (`B.uncons` match failing closed with `Left`) in `Rv64ElfVerifier.hs`
  and `MachOVerifier.hs`;
* no other partial Prelude calls (`head`/`tail`/`init`/`last`/
  `fromJust`/`read`/`!!`) remain in code (strings/comments stripped first).

This triad pins:

* regression: the exact new shapes (qualified folds, `byteHead1`,
  `Note [Total ByteString Head]`) plus a strict `-Wall -Werror` build
  of all six modules with tempdir `-outputdir` on BOTH GHC 9.8.4 and
  GHC 9.14, and zero `.hi`/`.o` under `native-hs/`;
* positive: oracle memory/slide/decode behavior, fail-closed `Left`
  on empty inputs, GOT slot coverage;
* negative: fail-closed refusal of empty/truncated/magic-corrupt
  ELF/Mach-O bytes, truncated sim images, and uncovered slots.

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here.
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
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "Ppc64SimOracle.hs",
    "Rv64SimOracle.hs",
    "S390xSimOracle.hs",
    "X86_64SimOracle.hs",
    "Rv64ElfVerifier.hs",
    "MachOVerifier.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "Ppc64SimOracle.hs",
    "Rv64SimOracle.hs",
    "S390xSimOracle.hs",
    "X86_64SimOracle.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "Rv64ElfVerifier.hs",
    "MachOVerifier.hs",
]

# Modules whose single-byte field reads must go through the total helper.
TOTAL_HEAD_MODULES = [
    "Rv64ElfVerifier.hs",
    "MachOVerifier.hs",
]

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def find_ghc(version: str) -> str:
    """Pinned ghcup GHC for `version`, else matching PATH ghc."""
    cands = [
        Path.home() / ".ghcup" / "bin" / ("ghc-" + version),
        Path("/root/.ghcup/bin") / ("ghc-" + version),
    ]
    for cand in cands:
        # job-1646: Path("/root/.ghcup/...").is_file() raises PermissionError
        # for non-root users (/root is 0700); fail closed to the PATH probe.
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    which = shutil.which("ghc-" + version) or shutil.which("ghc")
    return which or "ghc"


GHC984 = find_ghc("9.8.4")
GHC914 = find_ghc("9.14")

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
    "-inative-hs/codegen",
    "-inative-hs/jstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-mem64-ppc64",
    "r-mem64-s390x",
    "r-slides",
    "r-slides-x86",
    "r-instrlength",
    "r-decode-ppc64-misaligned",
    "r-decode-s390x-unknown",
    # -- positive: oracle/verifier behavior -------------------------
    "p-mem-init-zero",
    "p-rv64-run-empty",
    "p-x86-run-empty",
    "p-rv64elf-empty",
    "p-macho-empty",
    "p-machodylib-empty",
    "p-machogot-empty",
    "p-patch-empty",
    "p-slot-covered",
    # -- negative: fail-closed refusals -----------------------------
    "n-rv64elf-short",
    "n-rv64elf-magic",
    "n-macho-short",
    "n-macho-magic",
    "n-machodylib-magic",
    "n-rv64-run-truncated",
    "n-x86-run-truncated",
    "n-slot-uncovered",
    "n-patch-bad-image",
]


def run(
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


def find_host_clang() -> str | None:
    """A working Clang driver for GHC's C toolchain phases.

    Under `nix develop` Apple's `/usr/bin/gcc` stub is broken, so GHC's
    `gcc` lookup fails; the environment's `clang` (nix clang-wrapper or
    system clang) accepts GHC's darwin flags verbatim. Outside nix the
    same lookup finds the system clang/cc.
    """
    for tool in ("clang", "cc"):
        found = shutil.which(tool)
        if found is not None:
            return found
    return shutil.which("gcc")


def write_gcc_shim(shim_dir: Path, clang: str) -> Path:
    """Install a `gcc` shim execing the host clang (GHC looks up `gcc`)."""
    shim_dir.mkdir(parents=True, exist_ok=True)
    shim = shim_dir / "gcc"
    shim.write_text('#!/bin/sh\nexec "' + clang + '" "$@"\n',
                    encoding="utf-8")
    os.chmod(shim, 0o755)
    return shim_dir


def base_env(extra_bin: str | None = None) -> dict[str, str]:
    env = dict(os.environ)
    if extra_bin is not None:
        env["PATH"] = extra_bin + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import Ppc64SimOracle
  ( decodeAt
  , initCpu
  )
import qualified Ppc64SimOracle as Ppc
import S390xSimOracle
  ( instrLength
  )
import qualified S390xSimOracle as S390
import Rv64SimOracle (runRv64ImageIO, simSlideAslr, simSlideUnslid)
import qualified X86_64SimOracle as X86
import Rv64ElfVerifier (patchRv64GotSlot, slotCovered, verifyRv64ElfPie)
import MachOVerifier (verifyMachO, verifyMachODylib, verifyMachOWithGot)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W218 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectLeft :: IORef Int -> String -> Either String a -> IO ()
expectLeft ref name got = case got of
  Left err -> report ref name True (take 120 err)
  Right _ -> report ref name False "want Left, got Right"

expectLeftSub :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact new total shapes -------------------------
  let cpu1 = Ppc.writeMem64 Ppc.initCpu 0x100 0x0102030405060708
  expectEq ref "r-mem64-ppc64" (0x0102030405060708 :: Word64, 0x05060708)
    (Ppc.readMem64 cpu1 0x100, Ppc.readMem32 cpu1 0x100)
  let scpu1 = S390.writeMem64 S390.initCpu 0 0x0102030405060708
  expectEq ref "r-mem64-s390x" (0x0102030405060708 :: Word64)
    (S390.readMem64 scpu1 0)
  expectEq ref "r-slides" (0 :: Word64, 0x7F0012340000 - 0x400000)
    (simSlideUnslid, simSlideAslr)
  expectEq ref "r-slides-x86" (0 :: Word64, 0x7F0012340000 - 0x400000)
    (X86.simSlideUnslid, X86.simSlideAslr)
  expectEq ref "r-instrlength" (Just 2, Just 6, Nothing)
    (instrLength 0x07, instrLength 0xC0, instrLength 0xFF)
  expectLeftSub ref "r-decode-ppc64-misaligned" "misaligned"
    (decodeAt Map.empty 0x1)
  expectLeftSub ref "r-decode-s390x-unknown" "unknown opcode"
    (fmap fst (S390.decodeAt (Map.singleton 0 0xFF) 0x0))
  -- -- positive: oracle/verifier behavior ---------------------------
  expectEq ref "p-mem-init-zero" (0 :: Word64)
    (Ppc.readMem64 initCpu 0x200)
  rEmpty <- runRv64ImageIO BS.empty 0 10
  expectLeft ref "p-rv64-run-empty" rEmpty
  xEmpty <- X86.runX86ImageIO BS.empty 0 10
  expectLeft ref "p-x86-run-empty" xEmpty
  expectLeft ref "p-rv64elf-empty" (verifyRv64ElfPie BS.empty)
  expectLeft ref "p-macho-empty" (verifyMachO BS.empty)
  expectLeft ref "p-machodylib-empty" (verifyMachODylib BS.empty)
  expectLeft ref "p-machogot-empty" (verifyMachOWithGot BS.empty)
  expectLeft ref "p-patch-empty" (patchRv64GotSlot BS.empty 0 0)
  expectEq ref "p-slot-covered" True
    (slotCovered BS.empty 0 (Set.singleton 0x1000) 0x1000)
  -- -- negative: fail-closed refusals --------------------------------
  expectLeft ref "n-rv64elf-short" (verifyRv64ElfPie (BS.replicate 10 0))
  expectLeftSub ref "n-rv64elf-magic" "magic"
    (verifyRv64ElfPie (BS.replicate 64 0))
  expectLeft ref "n-macho-short" (verifyMachO (BS.replicate 10 0))
  expectLeftSub ref "n-macho-magic" "magic"
    (verifyMachO (BS.replicate 64 0))
  expectLeft ref "n-machodylib-magic"
    (verifyMachODylib (BS.replicate 64 0))
  rTrunc <- runRv64ImageIO (BS.pack [0x7f, 0x45, 0x4c, 0x46]) 0 10
  expectLeft ref "n-rv64-run-truncated" rTrunc
  xTrunc <- X86.runX86ImageIO (BS.pack [0x7f, 0x45, 0x4c, 0x46]) 0 10
  expectLeft ref "n-x86-run-truncated" xTrunc
  expectEq ref "n-slot-uncovered" False
    (slotCovered BS.empty 0 Set.empty 0x1000)
  expectLeft ref "n-patch-bad-image"
    (patchRv64GotSlot (BS.replicate 64 0) 0 0)
  fails <- readIORef ref
  putStrLn ("W218 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w218-codegen-sim-foldl-probe: FAILURES" >> exitFailure
    else return ()
"""


def owned_text(name: str) -> str:
    return (CODEGEN / name).read_text(encoding="utf-8")


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified folds and zero partial calls in owned code."""

    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertIn(
                "import qualified Data.List (foldl')", text,
                "qualified foldl' import missing in " + name)
            self.assertIn(
                "Data.List.foldl'", text,
                "qualified foldl' use missing in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            stripped = clean.replace("Data.List.foldl'", "")
            for i, line in enumerate(stripped.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertNotIn(
                    "foldl'", line, "bare foldl' at %s:%d" % (name, i))

    def test_no_foldl_in_nofold_modules(self) -> None:
        for name in NOFOLD_MODULES:
            clean = strip_noise(owned_text(name))
            self.assertNotIn("foldl'", clean, "foldl' in " + name)

    def test_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_total_head_helpers_present(self) -> None:
        for name in TOTAL_HEAD_MODULES:
            text = owned_text(name)
            self.assertIn("Note [Total ByteString Head]", text,
                          "total-head Note missing in " + name)
            self.assertIn("byteHead1 ::", text,
                          "total byteHead1 missing in " + name)
            self.assertIn("See Note [Total ByteString Head]", text,
                          "Note reference missing in " + name)
            self.assertIn("B.uncons", text,
                          "total B.uncons match missing in " + name)

    def test_head_diag_preserved(self) -> None:
        self.assertIn("symbol is not STB_GLOBAL",
                      owned_text("Rv64ElfVerifier.hs"))
        self.assertIn("symbol is not an N_SECT definition",
                      owned_text("MachOVerifier.hs"))


class StrictBuildProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w218-codegen-sim-foldl-"))
        cls.tmp = tmp
        (tmp / "obj984").mkdir(parents=True)
        (tmp / "obj914").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W218CodegenSimFoldlProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        clang = find_host_clang()
        shim_bin = None
        if clang is not None:
            shim_bin = str(write_gcc_shim(tmp / "host-cc", clang))
        env = base_env(shim_bin)
        cls.env = env
        ghcs = {"9.8.4": GHC984, "9.14": GHC914}
        cls.build_procs = {}
        cls.probe_procs = {}
        cls.probe_outputs = {}
        for tag, ghc in ghcs.items():
            obj = tmp / ("obj" + tag.replace(".", ""))
            out = tmp / "bin" / ("w218-probe-" + tag.replace(".", ""))
            build = run(
                [ghc, "--make", "-j4", *STRICT_FLAGS,
                 *INCLUDES,
                 "-i" + str(tmp), str(probe),
                 "-outputdir", str(obj), "-o", str(out)],
                env,
                timeout=1500,
            )
            cls.build_procs[tag] = build
            if build.returncode == 0:
                proc = run([str(out)], env, timeout=600)
                cls.probe_procs[tag] = proc
                cls.probe_outputs[tag] = proc.stdout
            else:
                cls.probe_procs[tag] = None
                cls.probe_outputs[tag] = ""

    # -- regression: exact new total shapes -----------------------
    def test_regression_strict_probe_build_clean_984(self) -> None:
        build = self.build_procs["9.8.4"]
        self.assertEqual(
            build.returncode,
            0,
            msg="strict -Wall -Werror build (GHC 9.8.4) failed:\n"
            + build.stdout[-4000:],
        )

    def test_regression_strict_probe_build_clean_914(self) -> None:
        build = self.build_procs["9.14"]
        self.assertEqual(
            build.returncode,
            0,
            msg="strict -Wall -Werror build (GHC 9.14) failed:\n"
            + build.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        for tag in ("9.8.4", "9.14"):
            with self.subTest(ghc=tag):
                proc = self.probe_procs[tag]
                self.assertIsNotNone(proc, msg="strict build failed first")
                assert proc is not None
                self.assertEqual(
                    proc.returncode,
                    0,
                    msg="w218 codegen-sim-foldl probe reported failures:\n"
                    + self.probe_outputs[tag][-4000:],
                )
                self.assertIn(
                    "W218 SUMMARY failures=0", self.probe_outputs[tag])

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        for tag in ("9.8.4", "9.14"):
            for name in EXPECTED:
                with self.subTest(ghc=tag, case=name):
                    self.assertIn(
                        f"W218 {name} PASS", self.probe_outputs[tag],
                        msg=f"probe case missing or failing: {name}\n"
                        + self.probe_outputs[tag][-2000:],
                    )

    def test_regression_cases_pass(self) -> None:
        for tag in ("9.8.4", "9.14"):
            for name in [n for n in EXPECTED if n.startswith("r-")]:
                with self.subTest(ghc=tag, case=name):
                    self.assertIn(f"W218 {name} PASS",
                                  self.probe_outputs[tag])

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: oracle/verifier behavior ------------------
    def test_positive_cases_pass(self) -> None:
        for tag in ("9.8.4", "9.14"):
            for name in [n for n in EXPECTED if n.startswith("p-")]:
                with self.subTest(ghc=tag, case=name):
                    self.assertIn(f"W218 {name} PASS",
                                  self.probe_outputs[tag])

    # -- negative: fail-closed refusals ------------------------------
    def test_negative_cases_pass(self) -> None:
        for tag in ("9.8.4", "9.14"):
            for name in [n for n in EXPECTED if n.startswith("n-")]:
                with self.subTest(ghc=tag, case=name):
                    self.assertIn(f"W218 {name} PASS",
                                  self.probe_outputs[tag])


if __name__ == "__main__":
    unittest.main()
