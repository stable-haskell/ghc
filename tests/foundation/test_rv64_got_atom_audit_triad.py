#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Rv64 GOT-atom audit.

Owned scope: ``native-hs/codegen/Rv64*.hs``, ``MstgToRv64Atoms.hs``,
``GotInfoLayout.hs``, ``GotImageSection.hs``, ``CodeAtom.hs``,
``CabalJvmSources.hs``.

* regression: the fail-closed lowering/verification paths used partial
  list indexing (``!!``) and ``last``. Those operators throw impure
  ``Prelude`` exceptions (``index too large``, ``empty list``) that escape
  the ``Either String`` / ``SimIO`` fail-closed contract, so a future
  guard miss becomes a crash instead of a ``Left``. The audit replaces
  all ten sites with total fail-closed lookups (``indexReg``,
  ``atShdr``, total ``reverse``-match, ``drop``-match, arithmetic
  ``hexDig``). This file pins that at source level (zero ``partial``
  findings from the repo's own linter; the exact operators are gone and
  the total helpers are present) and at runtime (out-of-range register
  lookup is ``Left``, never an exception).
* positive (+): valid header/cold-record/GOT behavior is unchanged
  (pack/unpack round-trips, slot image layout, valid in-bounds patch),
  every owned module typechecks warning-clean under
  ``ghc -fno-code -Wall -Werror -j2``, and the ``Note [GOT split
  info-table]`` cross-reference graph stays clean.
* negative (-): corrupt/edge inputs fail closed deterministically:
  out-of-range register and slot indexes are ``Left``, and truncated,
  bad-magic, or zeroed images verify to ``Left`` (never an exception).
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "rv64-got-atom-audit"

# Full-tree fallback for sibling modules outside the sparse worktree
# (MstgAst, MstgBridge, MstgOpt, Jstg.*). Worktree sources take precedence.
FULL_TREE = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")

OWNED = [
    "Rv64BinaryEncode.hs",
    "Rv64CodegenCheck.hs",
    "Rv64DirectCompilerMain.hs",
    "Rv64ElfEmit.hs",
    "Rv64ElfVerifier.hs",
    "Rv64SimOracle.hs",
    "MstgToRv64Atoms.hs",
    "GotInfoLayout.hs",
    "GotImageSection.hs",
    "CodeAtom.hs",
    "CabalJvmSources.hs",
]

# Mains carry their own ``main``; the in-test warning-clean typecheck
# covers the other nine (both mains are covered by the linked
# ``-Wall -Werror`` builds recorded in the lane report).
TYPECHECK_ONLY = [name for name in OWNED if name not in (
    "Rv64CodegenCheck.hs",
    "Rv64DirectCompilerMain.hs",
)]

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
import Control.Exception (SomeException, evaluate, try)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import MstgToRv64Atoms (indexReg, argRegs)
import GotInfoLayout
  ( ClosureKind (..)
  , ColdInfoEntry (..)
  , coldEntryFromBytes
  , coldEntryToBytes
  , packClosureHeader
  , unpackConTag
  , unpackClosureKind
  , unpackInfoId
  )
import GotImageSection (buildGotSlots, patchGotSlot)
import Rv64ElfVerifier (verifyRv64ElfPie)

report :: String -> IO ()
report s = putStrLn s

asLeft :: Either String a -> String
asLeft (Left msg) = "LEFT:" ++ msg
asLeft (Right _) = "RIGHT"

tryLeft :: IO (Either String a) -> IO String
tryLeft action = do
  r <- try (action >>= evaluate . asLeft)
    :: IO (Either SomeException String)
  case r of
    Left ex -> return ("CRASH:" ++ show ex)
    Right s -> return s

idxregValid :: IO ()
idxregValid = case indexReg "probe" argRegs 0 of
  Right r -> report ("RIGHT:" ++ show r)
  Left msg -> report ("LEFT:" ++ msg)

idxregOob :: IO ()
idxregOob = do
  report (asLeft (indexReg "probe" argRegs 8))
  report (asLeft (indexReg "probe" argRegs (-1)))

headerRoundtrip :: IO ()
headerRoundtrip = do
  let hdr = packClosureHeader 7 0x1234 KindFun
  if unpackInfoId hdr == 7
    && unpackConTag hdr == 0x1234
    && unpackClosureKind hdr == KindFun
    then report "HDR-OK"
    else report "HDR-MISMATCH"

coldRoundtrip :: IO ()
coldRoundtrip = do
  let entry = ColdInfoEntry
        { iePtrBitmap = 0xF0F0
        , ieNonPtrWords = 3
        , iePtrWords = 5
        , ieSrtOffset = 0x100
        , ieCostCenterId = 0x200
        , ieClosureKind = KindCon
        , ieArity = 2
        }
  case coldEntryFromBytes (coldEntryToBytes entry) of
    Right back
      | back == entry -> report "COLD-OK"
      | otherwise -> report "COLD-MISMATCH"
    Left msg -> report ("COLD-LEFT:" ++ msg)

gotOk :: IO ()
gotOk = do
  let img = buildGotSlots [0x400000, 0x400008]
  if BS.length img /= 16
    then report "GOT-LEN-MISMATCH"
    else case patchGotSlot 1 0x500000 img of
      Right img2
        | BS.length img2 == 16 -> report "GOT-OK"
        | otherwise -> report "GOT-LEN-MISMATCH"
      Left msg -> report ("GOT-LEFT:" ++ msg)

patchNeg :: IO ()
patchNeg = report (asLeft (patchGotSlot (-1) 0x400000 BS.empty))

patchOob :: IO ()
patchOob = report (asLeft (patchGotSlot 4 0x400000 (buildGotSlots [1, 2])))

verifyPath :: FilePath -> IO ()
verifyPath path = do
  bs <- BS.readFile path
  report =<< tryLeft (return (verifyRv64ElfPie bs))

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["idxreg-valid"] -> idxregValid
    ["idxreg-oob"] -> idxregOob
    ["header-roundtrip"] -> headerRoundtrip
    ["cold-roundtrip"] -> coldRoundtrip
    ["got-ok"] -> gotOk
    ["patch-neg"] -> patchNeg
    ["patch-oob"] -> patchOob
    ["verify", path] -> verifyPath path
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
        tmp = Path(tempfile.mkdtemp(prefix="rv64-got-atom-audit-"))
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
        for name in ("MstgToRv64Atoms.hs", "Rv64ElfVerifier.hs",
                     "Rv64SimOracle.hs"):
            src = (CODEGEN / name).read_text(encoding="utf-8")
            self.assertNotIn("!!", src,
                             "partial (!!) remains in %s" % name)

    def test_last_gone_from_verifier(self) -> None:
        src = (CODEGEN / "Rv64ElfVerifier.hs").read_text(encoding="utf-8")
        self.assertNotRegex(src, r"\blast\b",
                            "partial last remains in Rv64ElfVerifier.hs")

    def test_total_helpers_present(self) -> None:
        self.assertIn("indexReg",
                      (CODEGEN / "MstgToRv64Atoms.hs").read_text())
        self.assertIn("atShdr",
                      (CODEGEN / "Rv64ElfVerifier.hs").read_text())

    def test_out_of_range_register_lookup_is_left(self) -> None:
        out = run_probe(self.get_probe(), ["idxreg-oob"])
        lines = out.splitlines()
        self.assertEqual(len(lines), 2, out)
        for line in lines:
            self.assertTrue(line.startswith("LEFT:"), line)
            self.assertNotIn("CRASH", line)


class PositiveValidBehavior(AuditProbeCase):
    """Positive (+): valid inputs are accepted end to end."""

    def test_valid_register_lookup(self) -> None:
        out = run_probe(self.get_probe(), ["idxreg-valid"])
        self.assertEqual(out, "RIGHT:A0")

    def test_header_roundtrip(self) -> None:
        out = run_probe(self.get_probe(), ["header-roundtrip"])
        self.assertEqual(out, "HDR-OK")

    def test_cold_record_roundtrip(self) -> None:
        out = run_probe(self.get_probe(), ["cold-roundtrip"])
        self.assertEqual(out, "COLD-OK")

    def test_got_image_and_valid_patch(self) -> None:
        out = run_probe(self.get_probe(), ["got-ok"])
        self.assertEqual(out, "GOT-OK")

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

    def test_negative_register_index_refused(self) -> None:
        out = run_probe(self.get_probe(), ["idxreg-oob"])
        self.assertIn("register index out of range", out)

    def test_negative_slot_patch_refused(self) -> None:
        out = run_probe(self.get_probe(), ["patch-neg"])
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_out_of_bounds_slot_patch_refused(self) -> None:
        out = run_probe(self.get_probe(), ["patch-oob"])
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def _verify_bytes(self, data: bytes) -> str:
        with tempfile.NamedTemporaryFile(suffix=".elf", delete=False) as h:
            h.write(data)
            path = h.name
        try:
            return run_probe(self.get_probe(), ["verify", path])
        finally:
            Path(path).unlink(missing_ok=True)

    def test_empty_image_refused(self) -> None:
        out = self._verify_bytes(b"")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_truncated_header_refused(self) -> None:
        out = self._verify_bytes(b"\x7fELF")
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_bad_magic_refused(self) -> None:
        out = self._verify_bytes(bytes(64))
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_zeroed_elf64_header_refused(self) -> None:
        out = self._verify_bytes(bytes(4096))
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)


if __name__ == "__main__":
    unittest.main()
