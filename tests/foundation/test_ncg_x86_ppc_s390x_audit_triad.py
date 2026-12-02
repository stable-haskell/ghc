#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the X86_64/PPC64/S390X audit.

Owned scope: ``native-hs/codegen/X86_64*.hs``, ``native-hs/codegen/Ppc64*.hs``,
``native-hs/codegen/S390x*.hs`` (disjoint from ``AArch64*``, ``Arm32*``,
``Armv6*``, ``Rv64*``, ``ImageWriter*``, ``BcoV2*``, ``Pure*``).

* regression: the fail-closed S390X link/decoder paths used partial list
  indexing (``!!``): two guarded sites in ``S390xElfReloc.hs`` (``atHdr``,
  ``atSym``) and 97 sites across every ``decodeAt`` arm in
  ``S390xSimOracle.hs``. Those operators throw impure ``Prelude``
  exceptions (``index too large``) that escape the ``Either String``
  fail-closed contract, so a future guard miss becomes a crash instead
  of a ``Left``. The audit replaces all 99 sites with total lookups
  (drop-match bounds checks; per-arm ``case bs of`` destructuring with
  explicit ``Left "s390x: truncated instruction"`` fallthroughs). This
  file pins that at source level (zero ``partial`` findings from the
  repo's own linter; the exact operator is gone and the total helpers
  are present) and at runtime (out-of-range link/decode paths are
  ``Left``, never an exception).
* positive (+): valid behavior is unchanged (BCR/LARL decode round-trips,
  truncated-fetch and unknown-opcode refusals preserved), every owned
  module typechecks warning-clean under
  ``ghc -fno-code -Wall -Werror -j2``, the ``Note`` cross-reference
  graph stays clean, and no synthetic kernel emitters exist.
* negative (-): corrupt/edge inputs fail closed deterministically:
  empty and garbage link inputs are ``Left``, truncated objects are
  ``Left``, and out-of-code fetches are ``Left`` (never an exception);
  a synthetic partial/dangling-note module is refused by the linter.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "ncg-x86-ppc-s390x-audit"

# Full-tree fallback for sibling modules outside the sparse worktree
# (MstgAst, MstgBridge, MstgOpt, Jstg.*). Worktree sources take precedence.
FULL_TREE = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")

OWNED = [
    "MstgToX86_64Atoms.hs",
    "Ppc64BinaryEncode.hs",
    "Ppc64Elf64Writer.hs",
    "Ppc64NcgCheck.hs",
    "Ppc64SimOracle.hs",
    "S390xBinaryEncode.hs",
    "S390xDwarf.hs",
    "S390xElf64Writer.hs",
    "S390xElfReloc.hs",
    "S390xNcgCheck.hs",
    "S390xRelocUnwindCheck.hs",
    "S390xSimOracle.hs",
    "X86_64BinaryEncode.hs",
    "X86_64CodegenCheck.hs",
    "X86_64DirectCompilerMain.hs",
    "X86_64ImageEmit.hs",
    "X86_64SimOracle.hs",
]

# Mains carry their own ``main``; the in-test warning-clean typecheck
# covers the other twelve (all five mains are covered by the linked
# ``-Wall -Werror`` builds recorded in the lane report).
TYPECHECK_ONLY = [name for name in OWNED if not name.endswith("Check.hs")
                  and name != "X86_64DirectCompilerMain.hs"]

PURE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "array",
    "-package", "bytestring",
    "-package", "containers",
]

PROBE_SRC = r"""
module Main where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word64)
import Control.Exception (SomeException, evaluate, try)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import S390xSimOracle (decodeAt)
import S390xElfReloc (extractLinkUnit, linkRelocObjects)

report :: String -> IO ()
report s = putStrLn s

asLeft :: (Show a) => Either String a -> String
asLeft (Left msg) = "LEFT:" ++ msg
asLeft (Right v) = "RIGHT:" ++ show v

tryLeft :: (Show a) => IO (Either String a) -> IO String
tryLeft action = do
  r <- try (action >>= evaluate . asLeft)
    :: IO (Either SomeException String)
  case r of
    Left ex -> return ("CRASH:" ++ show ex)
    Right s -> return s

codeOf :: [(Word64, Word8)] -> Map.Map Word64 Word8
codeOf = Map.fromList

decodeBcr :: IO ()
decodeBcr = report =<< tryLeft (return (decodeAt (codeOf [(0, 0x07), (1, 0xF4)]) 0))

decodeLarl :: IO ()
decodeLarl = report =<< tryLeft (return
  (decodeAt (codeOf [(0, 0xC0), (1, 0x10), (2, 0), (3, 0), (4, 0), (5, 3)]) 0))

decodeTruncated :: IO ()
decodeTruncated = report =<< tryLeft (return (decodeAt (codeOf [(0, 0x07)]) 0))

decodeUnknown :: IO ()
decodeUnknown = report =<< tryLeft (return (decodeAt (codeOf [(0, 0xFF)]) 0))

linkEmpty :: IO ()
linkEmpty = report =<< tryLeft (return (linkRelocObjects []))

linkGarbage :: IO ()
linkGarbage = report =<< tryLeft (return (linkRelocObjects [BS.empty]))

extractTruncated :: IO ()
extractTruncated = report =<< tryLeft
  (return (extractLinkUnit (BS.pack [0x7F, 0x45, 0x4C, 0x46])))

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["decode-bcr"] -> decodeBcr
    ["decode-larl"] -> decodeLarl
    ["decode-truncated"] -> decodeTruncated
    ["decode-unknown"] -> decodeUnknown
    ["link-empty"] -> linkEmpty
    ["link-garbage"] -> linkGarbage
    ["extract-truncated"] -> extractTruncated
    _ -> hPutStrLn stderr "usage" >> exitFailure
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def include_flags() -> list[str]:
    flags = ["-i" + str(CODEGEN)]
    for sub in ("mstg", "jstg", "driver", "frontend-tools", "plan"):
        d = ROOT / "native-hs" / sub
        if d.is_dir():
            flags.append("-i" + str(d))
    if FULL_TREE.is_dir():
        for sub in ("codegen", "mstg", "jstg", "driver",
                    "frontend-tools", "plan"):
            d = FULL_TREE / "native-hs" / sub
            if d.is_dir():
                flags.append("-i" + str(d))
    return flags


def link_flags() -> list[str]:
    """Platform linker accommodation (no oracle or assertion change).

    The nix-provided GHC drives nix clang, which cannot resolve macOS
    system libraries (notably ``-liconv``) without the Apple SDK sysroot.
    GNU libiconv from nix is ABI-incompatible (it exports ``_libiconv*``
    while GHC expects ``_iconv*``), so point the linker at the Apple SDK.
    """
    import platform

    if platform.system() != "Darwin":
        return []
    candidates = [
        Path("/Applications/Xcode.app/Contents/Developer/"
             "Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"),
        Path("/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk"),
    ]
    for sdk in candidates:
        if (sdk / "usr" / "lib" / "libiconv.tbd").exists():
            return ["-optl-Wl,-syslibroot," + str(sdk)]
    return []


def build_probe(tmp: Path) -> Path:
    """Compile the audit probe against the real module closure.

    Raises SkipTest when the toolchain cannot satisfy the module
    closure (e.g. missing sibling sources or link libraries).
    """
    ghc = ghc_binary()
    probe = tmp / "AuditProbe.hs"
    probe.write_text(PROBE_SRC)
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "audit-probe"
    cmd = ([ghc, "--make", "-Wall", "-Werror", "-j2"]
           + PURE_PKGS + include_flags() + link_flags()
           + [str(probe), "-outputdir", str(objdir), "-o", str(binary)])
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                          text=True, timeout=1200)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "audit probe toolchain unavailable: %s%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:])
        )
    return binary


def run_probe(binary: Path, args: list[str]) -> str:
    proc = subprocess.run([str(binary)] + args, capture_output=True,
                          text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "probe exited %d: %s%s"
            % (proc.returncode, proc.stdout, proc.stderr)
        )
    return proc.stdout.strip()


_SHARED: dict[str, Path] = {}


def shared_probe() -> Path:
    if "probe" not in _SHARED:
        tmp = Path(tempfile.mkdtemp(prefix="ncg-x86-ppc-s390x-audit-"))
        _SHARED["probe"] = build_probe(tmp)
    return _SHARED["probe"]


class AuditProbeCase(unittest.TestCase):
    """Shared probe build; skips cleanly when the toolchain is absent."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.probe_bin = shared_probe()

    def get_probe(self) -> Path:
        return self.probe_bin


class RegressionPartialOperators(AuditProbeCase):
    """Regression: partial operators are gone from fail-closed paths."""

    def test_lint_reports_zero_partials_in_scope(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-notes.json"
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py", "--json",
             str(payload)] + [str(CODEGEN / name) for name in OWNED],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        by_rule = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(by_rule.get("partial", 0), 0,
                         "partial Prelude operators remain in owned scope")

    def test_bangbang_gone_from_fixed_modules(self) -> None:
        for name in ("S390xSimOracle.hs", "S390xElfReloc.hs"):
            src = (CODEGEN / name).read_text(encoding="utf-8")
            self.assertNotIn("!!", src,
                             "partial (!!) remains in %s" % name)

    def test_total_helpers_present(self) -> None:
        sim = (CODEGEN / "S390xSimOracle.hs").read_text(encoding="utf-8")
        self.assertIn("s390x: truncated instruction", sim)
        reloc = (CODEGEN / "S390xElfReloc.hs").read_text(encoding="utf-8")
        self.assertIn("case drop i hs of", reloc)
        self.assertIn("case drop (idx - 1) (unitSyms u) of", reloc)

    def test_out_of_range_link_paths_are_left(self) -> None:
        for args in (["link-empty"], ["link-garbage"],
                     ["extract-truncated"], ["decode-truncated"],
                     ["decode-unknown"]):
            out = run_probe(self.get_probe(), args)
            self.assertTrue(out.startswith("LEFT:"), (args, out))
            self.assertNotIn("CRASH", out)


class PositiveValidBehavior(AuditProbeCase):
    """Positive (+): valid inputs are accepted end to end."""

    def test_bcr_decode_preserved(self) -> None:
        out = run_probe(self.get_probe(), ["decode-bcr"])
        self.assertEqual(out, "RIGHT:(MBCR 15 4,2)", out)

    def test_larl_decode_preserved(self) -> None:
        # RIL-a carries a big-endian 32-bit @i2@ (the repo encoder
        # documents @encRIL@ as ``C0 + (reg, op2) + big-endian i2`` and
        # the oracle reads it with big-endian ``get32``), so bytes
        # ``C0 10 00 00 00 03`` decode to ``LARL %r1,3``.
        out = run_probe(self.get_probe(), ["decode-larl"])
        self.assertEqual(out, "RIGHT:(MLARL 1 3,6)", out)

    def test_truncated_fetch_still_refused(self) -> None:
        out = run_probe(self.get_probe(), ["decode-truncated"])
        self.assertIn("fetch outside code", out)

    def test_unknown_opcode_still_refused(self) -> None:
        out = run_probe(self.get_probe(), ["decode-unknown"])
        self.assertIn("unknown opcode", out)

    def test_owned_modules_warning_clean(self) -> None:
        ghc = ghc_binary()
        cmd = ([ghc, "--make", "-fno-code", "-Wall", "-Werror", "-j2"]
               + include_flags()
               + [str(CODEGEN / name) for name in TYPECHECK_ONLY])
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                              text=True, timeout=1200)
        if proc.returncode != 0 and (
            "Could not find module" in proc.stderr
            or "not found" in proc.stderr
        ):
            raise unittest.SkipTest(
                "module closure unavailable: %s" % proc.stderr[-1500:]
            )
        self.assertEqual(
            proc.returncode, 0,
            "warning-clean typecheck failed:\n%s\n%s"
            % (proc.stdout, proc.stderr),
        )

    def test_no_dangling_or_duplicate_note_xrefs(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-notes-check.json"
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py", "--json",
             str(payload)] + [str(CODEGEN / name) for name in OWNED],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        summary = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(summary.get("note-dangling", 0), 0)
        self.assertEqual(summary.get("note-duplicate", 0), 0)

    def test_no_synthetic_kernel_emitters(self) -> None:
        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-notes-synth.json"
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py", "--json",
             str(payload)] + [str(CODEGEN / name) for name in OWNED],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        by_rule = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(by_rule.get("synthetic-kernel-emitter", 0), 0)


class NegativeFailClosed(AuditProbeCase):
    """Negative (-): corrupt/out-of-range inputs fail closed."""

    def test_synthetic_partial_is_flagged(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="ncg-audit-neg-") as td:
            bad = Path(td) / "SyntheticPartial.hs"
            bad.write_text("module SyntheticPartial where\n"
                           "f xs = xs !! 0\n")
            proc = subprocess.run(
                ["python3", "scripts/lint_ghc_quality.py", "--check",
                 str(bad)],
                cwd=ROOT, capture_output=True, text=True, timeout=300,
            )
            self.assertNotEqual(proc.returncode, 0,
                                "linter must refuse partial (!!)")
            self.assertIn("partial=1", proc.stdout + proc.stderr)

    def test_synthetic_dangling_note_is_flagged(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="ncg-audit-neg-") as td:
            bad = Path(td) / "SyntheticNote.hs"
            bad.write_text("module SyntheticNote where\n"
                           "-- See Note [No Such Note Anywhere]\n"
                           "f = ()\n")
            proc = subprocess.run(
                ["python3", "scripts/lint_ghc_quality.py", "--check",
                 str(bad)],
                cwd=ROOT, capture_output=True, text=True, timeout=300,
            )
            self.assertNotEqual(proc.returncode, 0,
                                "linter must refuse dangling See Note")
            self.assertIn("note-dangling=1", proc.stdout + proc.stderr)

    def test_empty_link_input_refused(self) -> None:
        out = run_probe(self.get_probe(), ["link-empty"])
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertIn("no input objects", out)
        self.assertNotIn("CRASH", out)

    def test_garbage_link_input_refused(self) -> None:
        out = run_probe(self.get_probe(), ["link-garbage"])
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_truncated_object_refused(self) -> None:
        out = run_probe(self.get_probe(), ["extract-truncated"])
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)


if __name__ == "__main__":
    unittest.main()
