# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for bit-for-bit reproducible ``-jN`` native and LLVM artifacts.

Prior slices sealed wave scheduling (``DeclSccReproWaves``), the
``.pkg-cas`` bundle/caches, the ``.jar`` ZIP ordering/timestamps, and
the single-emission driver target list. This slice extends the same
schedule-blind contract to the native backends: Mach-O/ELF objects and
linked images (``native-hs/codegen/``), deterministic ``ar`` static
archives (``DeterministicArchive``), DWARF compilation-directory
scrubbing (``ImageWriterDwarfSections.canonicalCompDir``), and LLVM
bitcode modules (``native-hs/llvm/``).

The hazards under test are real parallelism hazards, not paperwork:

* archive members packed in thread-completion or directory-walk order
  instead of sorted-name order (the regression leg packs a reversed
  manifest and demands identical bytes);
* host ``ar`` stamps (``mtime``/``uid``/``gid``) leaking the clock and
  builder identity into ``.a`` files (the writer pins ``0``/``0``/
  ``0``/``100644`` and the auditor refuses anything else);
* symbol-index order following link discovery instead of a sorted
  index (the ``/`` member is sorted and offset-exact);
* temporary workdir prefixes (``/tmp/dir-A`` vs ``/tmp/dir-B``)
  leaking into ``DW_AT_comp_dir`` or sidecar paths (scrubbed to the
  fixed ``/build/jvm-ghc`` token);
* LLVM module/global/function order or header strings varying with
  the lowering schedule or staging directory (pinned by repeated and
  cross-directory byte identity plus ``thawBitcode`` round-trip).

Regression: a reversed/shuffled archive manifest seals identical
bytes; an unsorted or tampered archive is refused; ``/tmp/dir-A`` vs
``/tmp/dir-B`` scrub to the same ``DW_AT_comp_dir``; the
deterministic-bundle Note exists exactly once.

Positive (+): ``--jobs 1`` vs ``--jobs 8`` (+RTS -N8) seal
SHA-256-identical ``.macho``/``.elf`` images across darwin-arm64,
linux-x86_64 and linux-rv64, identical all-target trees, identical
second-workdir bytes, and identical ``.a`` packs of those images;
the bitcode fixture seals identical ``.bc`` across repeated runs and
staging directories with ``BC C0 DE`` magic, ``thawBitcode``
round-trip identity, and no embedded staging path; boundary members
(empty payload, odd length, 15/16-char names, long names, symbol
index) round-trip; ``ar -t`` lists the archive; ``otool -h``
(Mach-O, when present), ``llvm-bcanalyzer``/``llvm-readobj`` (when
present) observe the artifacts; ``audit_flag_sprawl.py --check``
stays green with zero new product flags.

Negative (-): an edited constant moves every downstream digest; a
single tampered archive/bitcode/object byte moves the digest and the
auditor/reader refuses it; empty/duplicate/slashed manifests are
refused with no output artifact.

The units under test are ``native-hs/codegen/DeterministicArchive.hs``
(archive writer/reader/auditor plus workdir scrub) and
``ImageWriterDwarfSections.canonicalCompDir`` (DWARF path scrub),
exercised live through small probes built with the pinned GHC plus
the real ``ghc-declscc-build`` driver for the ``-jN`` object lanes.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
ARCHIVE = ROOT / "native-hs/codegen/DeterministicArchive.hs"
DWARF = ROOT / "native-hs/codegen/ImageWriterDwarfSections.hs"
DRIVER = ROOT / "native-hs/declscc/DeclSccMultiTargetMain.hs"
MAKEFILE = ROOT / "Makefile"

DIAMOND = {
    "Even.hs": (
        "module Even where\n"
        "import Odd (oddN)\n"
        "evenN :: Int -> Int\n"
        "evenN 0 = 1\n"
        "evenN n = oddN (n - 1)\n"
    ),
    "Odd.hs": (
        "module Odd where\n"
        "import Even (evenN)\n"
        "oddN :: Int -> Int\n"
        "oddN 0 = 0\n"
        "oddN n = evenN (n - 1)\n"
    ),
    "Main.hs": (
        "module Main where\n"
        "import Even (evenN)\n"
        "import Odd (oddN)\n"
        "main :: Int\n"
        "main = evenN 100 + oddN 100\n"
    ),
}

# Members are (name, payload bytes, symbols): boundary coverage is
# empty payload, odd length, a 15-char short-form edge name, a 16-char
# long-form edge name, a GNU-table long name, and a multi-symbol index.
AR_MEMBERS: list[tuple[str, bytes, list[str]]] = [
    ("alpha.o", bytes([0xCA, 0xFE]), ["alpha_entry"]),
    ("beta.o", bytes(range(1, 65)), ["beta_a", "beta_b"]),
    ("zulu.o", b"odd", []),
    ("empty.o", b"", ["empty_sym"]),
    ("m12345678901234", b"fifteen", ["fifteen_sym"]),
    ("m123456789012345", b"sixteen", ["sixteen_sym"]),
    ("a-very-long-member-name-object-file.o", b"long", ["long_sym"]),
]

AR_PROBE_SRC = r"""
module Main (main) where

import qualified Data.ByteString as B
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import DeterministicArchive
import ImageWriterDwarfSections (canonicalCompDir)

hexVal :: Char -> Either String Word8
hexVal c
  | c >= '0' && c <= '9' = Right (fromIntegral (fromEnum c - fromEnum '0'))
  | c >= 'a' && c <= 'f' = Right (fromIntegral (fromEnum c - fromEnum 'a' + 10))
  | otherwise = Left "probe: bad hex digit"

hexBytes :: String -> Either String B.ByteString
hexBytes [] = Right B.empty
hexBytes [_single] = Left "probe: odd hex length"
hexBytes (hi : lo : rest) = do
  hiV <- hexVal hi
  loV <- hexVal lo
  tailBs <- hexBytes rest
  Right (B.cons (hiV * 16 + loV) tailBs)

splitField :: String -> Either String (String, String)
splitField text = go text ""
  where
    go [] _ = Left "probe: manifest line needs name|hex|syms"
    go ('|' : rest) acc = Right (reverse acc, rest)
    go (c : rest) acc = go rest (c : acc)

parseManifest :: String -> Either String [(String, B.ByteString, [String])]
parseManifest content = mapM parseLine (filter (not . null) (lines content))
  where
    parseLine line = do
      (name, rest) <- splitField line
      (hexStr, symStr) <- splitField rest
      payload <- hexBytes hexStr
      let syms = if symStr == "-" then [] else splitSyms symStr
      Right (name, payload, syms)
    splitSyms text = goSym text "" []
    goSym [] cur acc = reverse (reverse cur : acc)
    goSym (',' : rest) cur acc = goSym rest "" (reverse cur : acc)
    goSym (c : rest) cur acc = goSym rest (c : cur) acc

failWith :: String -> IO a
failWith msg = hPutStrLn stderr msg >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pack", out, manifestPath] -> do
      content <- readFile manifestPath
      case parseManifest content of
        Left err -> failWith ("probe pack manifest: " ++ err)
        Right entries -> case writeDeterministicArchive
               [ArchiveMember name syms payload | (name, payload, syms) <- entries] of
          Left err -> failWith ("probe pack: " ++ err)
          Right bs -> B.writeFile out bs
    ["audit", path] -> do
      bs <- B.readFile path
      case auditDeterministicArchive bs of
        Left err -> failWith ("probe audit refused: " ++ err)
        Right rows -> mapM_ (\(name, size) -> putStrLn (name ++ " " ++ show size)) rows
    ["readback", path] -> do
      bs <- B.readFile path
      case readArchiveMembers bs of
        Left err -> failWith ("probe readback refused: " ++ err)
        Right members -> mapM_ (\(name, payload) -> putStrLn (name ++ "=" ++ show (B.length payload))) members
    ["scrub", root, path] -> putStrLn (scrubTempPrefix root path)
    ["compdir", root, path] -> case canonicalCompDir root path of
      Left err -> failWith ("probe compdir refused: " ++ err)
      Right dirBs -> B.writeFile "/dev/stdout" dirBs
    _ -> failWith "probe usage: pack OUT MANIFEST | audit FILE | readback FILE | scrub ROOT PATH | compdir ROOT PATH"
"""

BC_PROBE_SRC = r"""
module Main (main) where

import qualified Data.ByteString as B
import Data.Word (Word8)
import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

fixture :: LlvmModule
fixture = LlvmModule
  { modTriple = "x86_64-unknown-linux-gnu"
  , modDataLayout = "e-m:e-i64:64-f80:128-n8:16:32:64-S128"
  , modSourceFile = "Main"
  , modGlobals =
      [ LlvmGlobal "mstg.hp" LExternal VDefault False
          (TyInt 64) (Just (ConstInt (TyInt 64) 0)) Nothing (Just 8) UANone []
      , LlvmGlobal "mstg.hp_lim" LExternal VDefault False
          (TyInt 64) (Just (ConstInt (TyInt 64) 0)) Nothing (Just 8) UANone []
      ]
  , modAliases = []
  , modFuncs =
      [ LlvmFunc "main" LExternal VDefault CCC
          (TyInt 32) [] [] [] Nothing Nothing UANone Nothing
          (Just [LlvmBlock "entry"
            [IRet (Just (TyInt 32, ValConst (ConstInt (TyInt 32) 0)))]])
      ]
  , modThinLtoSummary = False
  }

failWith :: String -> IO a
failWith msg = hPutStrLn stderr msg >> exitFailure

magicOk :: B.ByteString -> Bool
magicOk bs = B.take 4 bs == B.pack ([0x42, 0x43, 0xC0, 0xDE] :: [Word8])

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["emit", out] -> B.writeFile out (encodeModule fixture)
    ["verify", path] -> do
      bs <- B.readFile path
      if not (magicOk bs)
        then failWith "probe verify refused: bad bitcode magic"
        else case thawBitcode bs of
          Left err -> failWith ("probe verify refused: " ++ err)
          Right modul ->
            if encodeModule modul == bs
              then putStrLn "roundtrip-ok"
              else failWith "probe verify refused: re-encode mismatch"
    _ -> failWith "probe usage: emit OUT | verify FILE"
"""


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


# The sprawl audit's own patterns: the slice must add none of these
# literals to the two touched Haskell sources. Patterns are reused
# from the auditor (never re-spelled here) so this file stays drift-free.
flag_audit = _load("audit_flag_sprawl")

AUDITED_RES = (
    [rx for _, rx in flag_audit.COMPILER_RES]
    + list(flag_audit.ENV_GET_RES)
    + list(flag_audit.ENV_SET_RES)
    + [flag_audit.ENV_MENTION_RE,
       flag_audit.ENV_SHELL_REF_RE,
       flag_audit.CLI_FLAG_RE]
)


class NativeLlvmFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The archive writer and the DWARF scrub live where named."""
        self.assertTrue(ARCHIVE.is_file(), "missing slice file: " + str(ARCHIVE))
        self.assertTrue(DWARF.is_file(), "missing slice file: " + str(DWARF))
        self.assertTrue(DRIVER.is_file(), "missing driver file: " + str(DRIVER))

    def test_regression_determinism_contract_present(self) -> None:
        """The -jN bundle contract tokens are in place (regression leg)."""
        text = ARCHIVE.read_text(encoding="utf-8")
        for token in ("Note [Deterministic native -jN bundles]",
                      "writeDeterministicArchive",
                      "auditDeterministicArchive",
                      "readArchiveMembers",
                      "scrubTempPrefix",
                      "fixedCompDir"):
            self.assertIn(token, text, "regression leg missing: " + token)
        dwarf = DWARF.read_text(encoding="utf-8")
        for token in ("canonicalCompDir", "fixedCompDirToken"):
            self.assertIn(token, dwarf, "regression leg missing: " + token)

    def test_regression_zero_stamps_and_sorted_index(self) -> None:
        """Fixed stamps, sorted members/index are pinned in the writer."""
        text = ARCHIVE.read_text(encoding="utf-8")
        for token in ('"0"', '"100644"', '"//"', "sort ", "isPrefixOf"):
            self.assertIn(token, text, "determinism pin missing: " + token)

    def test_positive_zero_new_product_flags(self) -> None:
        """The slice adds no audited flag/env literals (positive leg)."""
        for path in (ARCHIVE, DWARF):
            text = path.read_text(encoding="utf-8")
            for rx in AUDITED_RES:
                hit = rx.search(text)
                self.assertIsNone(hit, "new flag literal in %s: %r"
                                  % (path.name, hit.group(0) if hit else ""))

    def test_positive_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on edited sources."""
        findings, _ = lint.lint_roots([ARCHIVE, DWARF])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once(self) -> None:
        """The bundle Note is defined exactly once."""
        text = ARCHIVE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertEqual(len(re.findall(r"Note \[Deterministic native -jN bundles\]",
                                        bare)), 1,
                         "bundle Note must be defined exactly once")


def _write_manifest(path, members):
    lines = []
    for name, payload, syms in members:
        lines.append("%s|%s|%s"
                     % (name, payload.hex(), ",".join(syms) if syms else "-"))
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


class NativeLlvmLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="jn-native-llvm-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._bin = tmp / "bin"
        cls._bin.mkdir(parents=True)
        cls._obj.mkdir(parents=True)
        ar_probe = tmp / "ArProbe.hs"
        ar_probe.write_text(AR_PROBE_SRC, encoding="utf-8")
        bc_probe = tmp / "BcProbe.hs"
        bc_probe.write_text(BC_PROBE_SRC, encoding="utf-8")
        for src, out in (("ArProbe", "ar-probe"), ("BcProbe", "bc-probe")):
            build = subprocess.run(
                [ghc, "--make", "-O1", "-Wall", "-Werror",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers",
                 "-inative-hs/codegen", "-inative-hs/llvm",
                 str(tmp / (src + ".hs")),
                 "-outputdir", str(cls._obj), "-o", str(cls._bin / out)],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=590)
            assert build.returncode == 0, (
                "probe ghc --make -Wall -Werror failed:\n%s\n%s"
                % (build.stdout, build.stderr))
        cls._ar_probe = cls._bin / "ar-probe"
        cls._bc_probe = cls._bin / "bc-probe"
        driver_build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-threaded", "-rtsopts",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "filepath", "-package", "process",
             "-inative-hs/declscc", "-inative-hs/mstg",
             "-inative-hs/jstg", "-inative-hs/clr",
             "-inative-hs/codegen", "-inative-hs/wasmgc",
             "-main-is", "Main", str(DRIVER),
             "-outputdir", str(cls._obj), "-o", str(cls._bin / "ghc-declscc-build")],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert driver_build.returncode == 0, (
            "driver ghc --make -Wall -Werror failed:\n%s\n%s"
            % (driver_build.stdout, driver_build.stderr))
        cls._driver = cls._bin / "ghc-declscc-build"
        assert cls._driver.is_file()
        cls._work = tmp / "work"
        cls._work.mkdir()
        for name, src in DIAMOND.items():
            (cls._work / name).write_text(src, encoding="utf-8")
        cls._away = tmp / "away"
        shutil.copytree(cls._work, cls._away)
        cls._out = tmp / "out"
        cls._out.mkdir()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _drive(self, *args: str, cwd: Path) -> subprocess.CompletedProcess:
        return subprocess.run(
            [str(self._driver), *args], cwd=str(cwd),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)

    def _build_native(self, tag: str, jobs: int, target: str,
                      files: list, cwd: Path) -> Path:
        out = self._out / (tag + ".img")
        cas = self._out / (tag + ".cas")
        argv = ["--entry", "main", "--target", target,
                "--cas-dir", str(cas), "--jobs", str(jobs),
                "-o", str(out), *files]
        if jobs > 1:
            argv += ["+RTS", "-N8", "-RTS"]
        proc = self._drive(*argv, cwd=cwd)
        self.assertEqual(proc.returncode, 0,
                         "native driver failed %s:\n%s\n%s" % (tag, proc.stdout, proc.stderr))
        self.assertTrue(out.is_file(), "no native image for " + tag)
        return out

    def _ar(self, *args: str, cwd: Path) -> subprocess.CompletedProcess:
        return subprocess.run(
            [str(self._ar_probe), *args], cwd=str(cwd),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)

    def _bc(self, *args: str, cwd: Path) -> subprocess.CompletedProcess:
        return subprocess.run(
            [str(self._bc_probe), *args], cwd=str(cwd),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)

    def test_regression_reversed_manifest_seals_identical_bytes(self) -> None:
        """Thread-order hazard: reversed input order seals the same .a."""
        fwd = self._out / "reg-fwd.manifest"
        rev = self._out / "reg-rev.manifest"
        _write_manifest(fwd, AR_MEMBERS)
        _write_manifest(rev, list(reversed(AR_MEMBERS)))
        first = self._out / "reg-fwd.a"
        second = self._out / "reg-rev.a"
        for manifest, dest in ((fwd, first), (rev, second)):
            proc = self._ar("pack", str(dest), str(manifest), cwd=self._out)
            self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(_sha256(first), _sha256(second),
                         "manifest order changed the archive bytes")

    def test_regression_unsorted_layout_refused(self) -> None:
        """A hand-shuffled archive body fails the order audit."""
        manifest = self._out / "reg-shuf.manifest"
        _write_manifest(manifest, AR_MEMBERS)
        good = self._out / "reg-shuf.a"
        proc = self._ar("pack", str(good), str(manifest), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        raw = bytearray(good.read_bytes())
        first_member = 8
        hdr = bytes(raw[first_member:first_member + 60])
        size = int(hdr[48:58].decode("ascii").strip())
        second_len = 60 + size + (size % 2)
        shuffled = (bytes(raw[:first_member])
                    + bytes(raw[first_member + second_len:])
                    + bytes(raw[first_member:first_member + second_len]))
        bad = self._out / "reg-shuf-bad.a"
        bad.write_bytes(shuffled)
        self.assertNotEqual(_sha256(good), _sha256(bad))
        proc = self._ar("audit", str(bad), cwd=self._out)
        self.assertNotEqual(proc.returncode, 0,
                            "reordered archive passed the audit")

    def test_regression_dir_scrub_identical(self) -> None:
        """dir-A vs dir-B scrub to the same compilation directory."""
        root_a = str(self._work)
        root_b = str(self._away)
        proc_a = self._ar("compdir", root_a, root_a + "/stage/x.o", cwd=self._out)
        proc_b = self._ar("compdir", root_b, root_b + "/stage/x.o", cwd=self._out)
        self.assertEqual(proc_a.returncode, 0, proc_a.stderr)
        self.assertEqual(proc_b.returncode, 0, proc_b.stderr)
        self.assertEqual(proc_a.stdout.strip().strip("\x00"),
                         "/build/jvm-ghc/stage/x.o")
        self.assertEqual(proc_a.stdout, proc_b.stdout,
                         "staging workdir leaked into the scrubbed path")
        scrub = self._ar("scrub", root_a, root_a + "/stage/x.o", cwd=self._out)
        self.assertEqual(scrub.returncode, 0, scrub.stderr)
        self.assertEqual(scrub.stdout.strip(), "/build/jvm-ghc/stage/x.o")

    def test_positive_archive_members_sorted_and_stamped(self) -> None:
        """Members land sorted with zero stamps; payloads round-trip."""
        manifest = self._out / "pos.manifest"
        _write_manifest(manifest, AR_MEMBERS)
        archive = self._out / "pos.a"
        proc = self._ar("pack", str(archive), str(manifest), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = self._ar("audit", str(archive), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        rows = [line.split() for line in proc.stdout.splitlines() if line.strip()]
        self.assertEqual([row[0] for row in rows],
                         sorted(row[0] for row in rows),
                         "archive members outside sorted order")
        self.assertEqual([row[0] for row in rows],
                         sorted(name for name, _, _ in AR_MEMBERS),
                         "archive member set changed")
        proc = self._ar("readback", str(archive), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        sizes = dict(line.split("=") for line in proc.stdout.splitlines() if line.strip())
        for name, payload, _ in AR_MEMBERS:
            self.assertEqual(int(sizes[name]), len(payload),
                             "payload drifted for " + name)

    def test_positive_archive_dir_a_vs_dir_b_identical(self) -> None:
        """Same manifest staged in two workdirs seals identical bytes."""
        dir_a = self._out / "dir-A"
        dir_b = self._out / "dir-B"
        dir_a.mkdir(exist_ok=True)
        dir_b.mkdir(exist_ok=True)
        man_a = dir_a / "pack.manifest"
        man_b = dir_b / "pack.manifest"
        _write_manifest(man_a, AR_MEMBERS)
        _write_manifest(man_b, AR_MEMBERS)
        out_a = dir_a / "pack.a"
        out_b = dir_b / "pack.a"
        for manifest, dest, cwd in ((man_a, out_a, dir_a), (man_b, out_b, dir_b)):
            proc = self._ar("pack", str(dest), str(manifest), cwd=cwd)
            self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(_sha256(out_a), _sha256(out_b),
                         "staging directory changed the archive bytes")
        self.assertNotIn(str(dir_a).encode(), out_a.read_bytes(),
                         "staging path leaked into archive bytes")

    def test_positive_archive_external_ar_lists_members(self) -> None:
        """The host ar reads the sealed archive (INV-QUAL-002)."""
        if shutil.which("ar") is None:
            self.skipTest("no host ar available")
        manifest = self._out / "pos-ar.manifest"
        _write_manifest(manifest, AR_MEMBERS)
        archive = self._out / "pos-ar.a"
        proc = self._ar("pack", str(archive), str(manifest), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        listing = subprocess.run(
            ["ar", "-t", str(archive)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(listing.returncode, 0, listing.stderr)
        self.assertIn("alpha.o", listing.stdout)
        self.assertIn("zulu.o", listing.stdout)

    def test_positive_bitcode_repeated_and_cross_dir_identical(self) -> None:
        """Repeated and cross-directory lowers seal identical .bc."""
        first = self._out / "pos-bc-a.bc"
        second = self._out / "pos-bc-b.bc"
        away_dir = self._out / "dir-B"
        away_dir.mkdir(exist_ok=True)
        third = away_dir / "pos-bc-c.bc"
        for dest, cwd in ((first, self._out), (second, self._out), (third, away_dir)):
            proc = self._bc("emit", str(dest), cwd=cwd)
            self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(_sha256(first), _sha256(second),
                         "repeated bitcode emission drifted")
        self.assertEqual(_sha256(first), _sha256(third),
                         "staging directory changed the bitcode bytes")
        raw = first.read_bytes()
        self.assertTrue(raw[:4] == bytes([0x42, 0x43, 0xC0, 0xDE]),
                        "bitcode magic is not 42 43 C0 DE")
        self.assertNotIn(b"/tmp", raw, "staging path leaked into bitcode")
        proc = self._bc("verify", str(first), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("roundtrip-ok", proc.stdout)

    def test_positive_native_j1_vs_j8_identical(self) -> None:
        """Mach-O and ELF images agree -j1 vs -j8 (linked binaries)."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        for target in ("darwin-arm64", "linux-x86_64", "linux-rv64"):
            slug = target.replace("-", "_")
            j1 = self._build_native("pos-%s-j1" % slug, 1, target, files, self._work)
            j8 = self._build_native("pos-%s-j8" % slug, 8, target, files, self._work)
            self.assertEqual(_sha256(j1), _sha256(j8),
                             "native lane drifted -j1 vs -j8: " + target)
        macho = self._out / ("pos-%s-j1.img" % "darwin-arm64".replace("-", "_"))
        elf = self._out / ("pos-%s-j1.img" % "linux-x86_64".replace("-", "_"))
        self.assertTrue(macho.read_bytes()[:4] == bytes([0xCF, 0xFA, 0xED, 0xFE]),
                        "mach-o magic is not FEEDFACF")
        self.assertTrue(elf.read_bytes()[:4] == bytes([0x7F, 0x45, 0x4C, 0x46]),
                        "elf magic is not 7F454C46")

    def test_positive_native_second_workdir_identical(self) -> None:
        """A second workdir copy seals the same native images."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        home = self._build_native("pos-wd-home", 8, "linux-x86_64", files, self._work)
        away = self._build_native("pos-wd-away", 8, "linux-x86_64", files, self._away)
        self.assertEqual(_sha256(home), _sha256(away),
                         "workdir copy changed the native image bytes")

    def test_positive_native_all_targets_j1_vs_j8_identical(self) -> None:
        """All six lanes agree -j1 vs -j8 (jar plus native images)."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        first = self._out / "pos-all-j1"
        second = self._out / "pos-all-j8"
        for tag, jobs, dest in (("pos-all-j1", 1, first),
                                ("pos-all-j8", 8, second)):
            argv = ["--entry", "main", "--target", "all",
                    "--cas-dir", str(self._out / (tag + ".cas")),
                    "--jobs", str(jobs), "-o", str(dest), *files]
            if jobs > 1:
                argv += ["+RTS", "-N8", "-RTS"]
            proc = self._drive(*argv, cwd=self._work)
            self.assertEqual(proc.returncode, 0,
                             "all-targets driver failed %s:\n%s"
                             % (tag, proc.stderr))
        names1 = sorted(p.relative_to(first).as_posix()
                        for p in first.rglob("*") if p.is_file())
        names2 = sorted(p.relative_to(second).as_posix()
                        for p in second.rglob("*") if p.is_file())
        self.assertEqual(names1, names2)
        self.assertGreaterEqual(len(names1), 6)
        for name in names1:
            self.assertEqual(_sha256(first / name), _sha256(second / name),
                             "lane drifted -j1 vs -j8: " + name)

    def test_positive_objects_pack_into_identical_archive(self) -> None:
        """Driver -j1/-j8 objects pack into identical .a files."""
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        members = []
        for lane, target in (("macho", "darwin-arm64"), ("elf", "linux-x86_64")):
            j1 = self._build_native("pack-%s-j1" % lane, 1, target, files, self._work)
            j8 = self._build_native("pack-%s-j8" % lane, 8, target, files, self._work)
            members.append(("entry-%s.o" % lane, j1.read_bytes(), ["entry_%s" % lane]))
            self.assertEqual(_sha256(j1), _sha256(j8),
                             "object drifted before packing: " + lane)
        manifest = self._out / "pos-pack.manifest"
        _write_manifest(manifest, members)
        archive = self._out / "pos-pack.a"
        proc = self._ar("pack", str(archive), str(manifest), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = self._ar("audit", str(archive), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_positive_third_party_tool_observation(self) -> None:
        """External verifiers observe the sealed artifacts (INV-QUAL-002)."""
        manifest = self._out / "pos-tools.manifest"
        _write_manifest(manifest, AR_MEMBERS)
        archive = self._out / "pos-tools.a"
        proc = self._ar("pack", str(archive), str(manifest), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        if shutil.which("ar") is not None:
            listing = subprocess.run(
                ["ar", "-t", str(archive)],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=120)
            self.assertEqual(listing.returncode, 0, listing.stderr)
        macho = self._build_native("pos-tools", 1, "darwin-arm64",
                                   ["Even.hs", "Odd.hs", "Main.hs"], self._work)
        if shutil.which("otool") is not None:
            headers = subprocess.run(
                ["otool", "-h", str(macho)],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=120)
            self.assertEqual(headers.returncode, 0, headers.stderr)
        for tool in ("llvm-bcanalyzer", "llvm-readobj"):
            if shutil.which(tool) is None:
                continue
            probe = self._out / "pos-tools.bc"
            emit = self._bc("emit", str(probe), cwd=self._out)
            self.assertEqual(emit.returncode, 0, emit.stderr)
            observed = subprocess.run(
                [tool, str(probe)],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=120)
            self.assertEqual(observed.returncode, 0,
                             tool + " rejected the sealed bitcode:\n"
                             + observed.stderr)

    def test_positive_flag_sprawl_check_green(self) -> None:
        """The flag-sprawl audit stays in sync with zero new flags."""
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "audit_flag_sprawl --check failed:\n%s\n%s"
                         % (proc.stdout, proc.stderr))

    def test_negative_edited_source_moves_native_digest(self) -> None:
        """A genuine edit changes the sealed native image."""
        variant = Path(self._tmp.name) / "variant"
        shutil.copytree(self._work, variant)
        main = variant / "Main.hs"
        main.write_text(main.read_text(encoding="utf-8").replace(
            "evenN 100 + oddN 100", "evenN 50 + oddN 50"), encoding="utf-8")
        files = ["Even.hs", "Odd.hs", "Main.hs"]
        base = self._build_native("neg-base", 8, "linux-x86_64", files, self._work)
        edited = self._build_native("neg-edit", 8, "linux-x86_64", files, variant)
        self.assertNotEqual(_sha256(base), _sha256(edited),
                            "edited source sealed the same native digest")

    def test_negative_tampered_object_moves_digest(self) -> None:
        """A tampered object byte moves the digest (no silent match)."""
        good = self._build_native("neg-good", 8, "linux-x86_64",
                                  ["Even.hs", "Odd.hs", "Main.hs"], self._work)
        bad = self._out / "neg-tampered.img"
        raw = bytearray(good.read_bytes())
        raw[64] ^= 0xFF
        bad.write_bytes(bytes(raw))
        self.assertNotEqual(_sha256(good), _sha256(bad),
                            "tampered image kept the digest")

    def test_negative_tampered_archive_refused(self) -> None:
        """A tampered archive byte fails the audit (no silent accept)."""
        manifest = self._out / "neg.manifest"
        _write_manifest(manifest, AR_MEMBERS)
        good = self._out / "neg-good.a"
        proc = self._ar("pack", str(good), str(manifest), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        raw = bytearray(good.read_bytes())
        raw[24] ^= 0x01
        bad = self._out / "neg-tampered.a"
        bad.write_bytes(bytes(raw))
        self.assertNotEqual(_sha256(good), _sha256(bad),
                            "tampered archive kept the digest")
        proc = self._ar("audit", str(bad), cwd=self._out)
        self.assertNotEqual(proc.returncode, 0,
                            "tampered archive passed the audit")

    def test_negative_tampered_bitcode_refused(self) -> None:
        """A tampered bitcode byte fails verification (no silent accept)."""
        good = self._out / "neg-good.bc"
        proc = self._bc("emit", str(good), cwd=self._out)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        raw = bytearray(good.read_bytes())
        raw[10] ^= 0xFF
        bad = self._out / "neg-tampered.bc"
        bad.write_bytes(bytes(raw))
        self.assertNotEqual(_sha256(good), _sha256(bad),
                            "tampered bitcode kept the digest")
        proc = self._bc("verify", str(bad), cwd=self._out)
        self.assertNotEqual(proc.returncode, 0,
                            "tampered bitcode passed verification")

    def test_negative_bad_manifests_refused(self) -> None:
        """Empty, duplicate, and slashed manifests fail with no artifact."""
        empty = self._out / "neg-empty.manifest"
        empty.write_text("", encoding="utf-8")
        out = self._out / "neg-empty.a"
        proc = self._ar("pack", str(out), str(empty), cwd=self._out)
        self.assertNotEqual(proc.returncode, 0, "empty manifest accepted")
        self.assertFalse(out.is_file() and out.stat().st_size > 0,
                         "empty manifest emitted an artifact")
        dupes = self._out / "neg-dupe.manifest"
        _write_manifest(dupes, [("a.o", b"one", []), ("a.o", b"two", [])])
        out = self._out / "neg-dupe.a"
        proc = self._ar("pack", str(out), str(dupes), cwd=self._out)
        self.assertNotEqual(proc.returncode, 0, "duplicate members accepted")
        slashed = self._out / "neg-slash.manifest"
        _write_manifest(slashed, [("a/b.o", b"one", [])])
        out = self._out / "neg-slash.a"
        proc = self._ar("pack", str(out), str(slashed), cwd=self._out)
        self.assertNotEqual(proc.returncode, 0, "slashed member accepted")

    def test_negative_empty_source_refused(self) -> None:
        """An empty source fails closed with no native artifact."""
        empty = self._work / "EmptyX.hs"
        try:
            empty.write_text("", encoding="utf-8")
            out = self._out / "neg-empty.img"
            cas = self._out / "neg-empty.cas"
            proc = self._drive("--entry", "main", "--target", "linux-x86_64",
                               "--cas-dir", str(cas), "--jobs", "8",
                               "-o", str(out), "EmptyX.hs", cwd=self._work)
            self.assertNotEqual(proc.returncode, 0,
                                "empty source was accepted")
            self.assertFalse(out.is_file() and out.stat().st_size > 0,
                             "empty source emitted an artifact")
        finally:
            empty.unlink(missing_ok=True)


if __name__ == "__main__":
    unittest.main()
