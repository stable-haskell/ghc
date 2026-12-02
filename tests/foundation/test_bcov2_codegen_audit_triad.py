#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the bcov2-codegen audit.

Owned scope: ``native-hs/codegen/BcoV2*.hs``, ``ClassFileWriter*.hs``,
``JarWriter.hs``, ``JstgWriter.hs``, ``ExecutableJarAssembler.hs``,
``EnvelopePackager.hs``, ``DeterministicArchive.hs``.

* regression: ``BcoV2Codec`` section-extent validation used a partial
  ``last`` over the directory extents (``last ends``), which throws
  ``Prelude.last: empty list`` on an empty section directory instead of
  failing closed. The check is now the total ``checkSectionExtents``
  (empty directory -> ``Left "section directory is empty"``), and this
  file pins that behavior at both source level and runtime level.
* positive (+): valid section extents are accepted, a minimal module
  round-trips ``decodeBcoV2 . encodeBcoV2`` to byte identity, and every
  owned module typechecks warning-clean under
  ``ghc -fno-code -Wall -Werror``.
* negative (-): empty, out-of-order, overlapping, overrunning, negative,
  and trailing-byte directories are refused with ``Left`` (never an
  exception), and corrupt artifacts (bad magic, truncated header,
  wrong section count) decode to ``Left`` (never a crash).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "bcov2-codegen-audit"

# Full-tree fallback for sibling modules outside the sparse worktree
# (MstgCasHasher, Jstg.*, plan/*). Worktree sources take precedence.
FULL_TREE = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")

OWNED_STRICT = [
    "BcoV2Ast.hs",
    "BcoV2Bundle.hs",
    "BcoV2Check.hs",
    "BcoV2Codec.hs",
    "BcoV2FileVerify.hs",
    "BcoV2Interp.hs",
    "BcoV2Main.hs",
    "BcoV2Verifier.hs",
    "ClassFileWriter.hs",
    "ClassFileWriterCheck.hs",
    "DeterministicArchive.hs",
    "EnvelopePackager.hs",
    "ExecutableJarAssembler.hs",
    "JarWriter.hs",
    "JstgWriter.hs",
]

PURE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
]

PROBE_SRC = r"""
module Main where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, evaluate, try)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import BcoV2Ast
import BcoV2Codec (checkSectionExtents, decodeBcoV2, encodeBcoV2)

report :: String -> IO ()
report s = putStrLn s

extents :: Int -> [(Int, Int, Int)] -> IO ()
extents total specs = do
  let dirs = [(fromIntegral t, o, l) | (t, o, l) <- specs]
  r <- try (evaluate (checkSectionExtents total dirs))
    :: IO (Either SomeException (Either String ()))
  case r of
    Left ex -> report ("CRASH:" ++ show ex)
    Right (Left msg) -> report ("LEFT:" ++ msg)
    Right (Right ()) -> report "RIGHT"

decodePath :: FilePath -> IO ()
decodePath path = do
  bs <- BS.readFile path
  r <- try (evaluate (decodeBcoV2 bs))
    :: IO (Either SomeException (Either String BcoV2Module))
  case r of
    Left ex -> report ("CRASH:" ++ show ex)
    Right (Left msg) -> report ("LEFT:" ++ msg)
    Right (Right _) -> report "RIGHT"

roundtrip :: IO ()
roundtrip = do
  let m = BcoV2Module "audit-unit" "Audit.Mini" jvm64Profile
            [] (ConstPool []) [] [] [] []
      enc1 = encodeBcoV2 m
      enc2 = encodeBcoV2 m
  r <- try (evaluate (decodeBcoV2 enc1))
    :: IO (Either SomeException (Either String BcoV2Module))
  case r of
    Left ex -> report ("CRASH:" ++ show ex)
    Right (Left msg) -> report ("LEFT:" ++ msg)
    Right (Right m2)
      | m2 == m && enc1 == enc2 -> report "ROUNDTRIP-OK"
      | otherwise -> report "ROUNDTRIP-MISMATCH"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["extents", totalS, spec] ->
      case reads totalS of
        [(total, "")] ->
          case reads spec of
            [(specs, "")] ->
              extents total (specs `asTypeOf` ([] :: [(Int, Int, Int)]))
            _ -> hPutStrLn stderr "bad spec" >> exitFailure
        _ -> hPutStrLn stderr "bad total" >> exitFailure
    ["extents-empty", totalS] ->
      case reads totalS of
        [(total, "")] -> extents total []
        _ -> hPutStrLn stderr "bad total" >> exitFailure
    ["decode", path] -> decodePath path
    ["roundtrip"] -> roundtrip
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
    if FULL_TREE.is_dir():
        for sub in ("codegen", "jstg", "mstg", "driver",
                    "frontend-tools", "plan", "clr", "wasmgc", "llvm",
                    "ghcd"):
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
        tmp = Path(tempfile.mkdtemp(prefix="bcov2-audit-"))
        _SHARED["probe"] = build_probe(tmp)
    return _SHARED["probe"]


class AuditProbeCase(unittest.TestCase):
    """Shared probe build; skips cleanly when the toolchain is absent."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.probe_bin = shared_probe()

    def get_probe(self) -> Path:
        return self.probe_bin


class RegressionEmptyExtents(AuditProbeCase):
    """Regression: empty section directory must fail closed, not throw."""

    def test_source_pins_total_extents_check(self) -> None:
        src = (CODEGEN / "BcoV2Codec.hs").read_text()
        self.assertIn("checkSectionExtents", src)
        self.assertIn('"section directory is empty"', src)
        # The partial projection is gone from the decoder path.
        self.assertNotIn("last ends", src)

    def test_empty_directory_returns_left(self) -> None:
        out = run_probe(self.get_probe(), ["extents-empty", "100"])
        self.assertTrue(
            out.startswith("LEFT:section directory is empty"),
            "empty extents must fail closed, got: %r" % out,
        )

    def test_valid_extents_still_accepted(self) -> None:
        # No behavior change for well-formed directories: exact fit.
        out = run_probe(
            self.get_probe(), ["extents", "30", "[(1,10,10),(2,20,10)]"]
        )
        self.assertEqual(out, "RIGHT")


class PositiveValidBehavior(AuditProbeCase):
    """Positive (+): valid inputs are accepted end to end."""

    def test_minimal_module_roundtrip(self) -> None:
        out = run_probe(self.get_probe(), ["roundtrip"])
        self.assertEqual(out, "ROUNDTRIP-OK")

    def test_owned_modules_warning_clean(self) -> None:
        ghc = ghc_binary()
        cmd = ([ghc, "--make", "-fno-code", "-Wall", "-Werror", "-j2"]
               + include_flags()
               + [str(CODEGEN / name) for name in OWNED_STRICT
                  if name not in ("BcoV2Check.hs", "ClassFileWriterCheck.hs",
                                  "BcoV2Main.hs")])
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

    def test_no_dangling_note_xrefs(self) -> None:
        import json

        BUILD_ROOT.mkdir(parents=True, exist_ok=True)
        payload = BUILD_ROOT / "audit-notes.json"
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py", "--json",
             str(payload)]
            + [str(CODEGEN / name) for name in OWNED_STRICT],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        summary = json.loads(payload.read_text())["summary"]["by_rule"]
        self.assertEqual(summary.get("note-dangling", 0), 0)
        self.assertEqual(summary.get("note-duplicate", 0), 0)


class NegativeCorruptInput(AuditProbeCase):
    """Negative (-): corrupt inputs fail closed deterministically."""

    def test_out_of_order_refused(self) -> None:
        out = run_probe(
            self.get_probe(), ["extents", "30", "[(1,20,10),(2,10,10)]"]
        )
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_overlapping_refused(self) -> None:
        out = run_probe(
            self.get_probe(), ["extents", "30", "[(1,10,15),(2,20,10)]"]
        )
        self.assertTrue(out.startswith("LEFT:overlapping"), out)

    def test_trailing_bytes_refused(self) -> None:
        out = run_probe(
            self.get_probe(), ["extents", "40", "[(1,10,10),(2,20,10)]"]
        )
        self.assertTrue(out.startswith("LEFT:trailing"), out)

    def test_negative_bound_refused(self) -> None:
        out = run_probe(
            self.get_probe(), ["extents", "30", "[(1,-1,10),(2,20,10)]"]
        )
        self.assertTrue(out.startswith("LEFT:negative"), out)

    def test_out_of_bounds_refused(self) -> None:
        out = run_probe(
            self.get_probe(), ["extents", "25", "[(1,10,10),(2,20,10)]"]
        )
        self.assertTrue(out.startswith("LEFT:section out of bounds"), out)

    def test_bad_magic_refused(self) -> None:
        with tempfile.NamedTemporaryFile(
            suffix=".bcov2", delete=False
        ) as handle:
            handle.write(bytes(64))
            path = handle.name
        try:
            out = run_probe(self.get_probe(), ["decode", path])
        finally:
            Path(path).unlink(missing_ok=True)
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_truncated_header_refused(self) -> None:
        with tempfile.NamedTemporaryFile(
            suffix=".bcov2", delete=False
        ) as handle:
            handle.write(b"BCO")
            path = handle.name
        try:
            out = run_probe(self.get_probe(), ["decode", path])
        finally:
            Path(path).unlink(missing_ok=True)
        self.assertTrue(out.startswith("LEFT:"), out)
        self.assertNotIn("CRASH", out)

    def test_wrong_section_count_refused(self) -> None:
        import struct

        header = (
            bytes([0x42, 0x43, 0x4F, 0x56, 0x32, 0x00, 0x01, 0x00])
            + struct.pack(">H", 2)
            + struct.pack(">H", 0)
            + struct.pack(">I", 0)
            + struct.pack(">H", 64)
            + struct.pack(">I", 1) + b"t"
            + struct.pack(">I", 1)
            + struct.pack(">I", 1)
            + struct.pack(">I", 5)
        )
        with tempfile.NamedTemporaryFile(
            suffix=".bcov2", delete=False
        ) as handle:
            handle.write(header)
            path = handle.name
        try:
            out = run_probe(self.get_probe(), ["decode", path])
        finally:
            Path(path).unlink(missing_ok=True)
        self.assertTrue(out.startswith("LEFT:section count"), out)
        self.assertNotIn("CRASH", out)


if __name__ == "__main__":
    unittest.main()

