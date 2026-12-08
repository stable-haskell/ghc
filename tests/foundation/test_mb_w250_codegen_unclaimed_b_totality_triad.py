#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 250 Slot w250-05 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Owned files (only these Haskell sources may change in this slot)::

    native-hs/codegen/MstgToBcoV2.hs
    native-hs/codegen/MstgToJvmHostFfi.hs
    native-hs/codegen/MstgToRv64Atoms.hs
    native-hs/codegen/MstgToX86_64Atoms.hs
    native-hs/codegen/Ppc64BinaryEncode.hs
    native-hs/codegen/Ppc64Elf64Writer.hs
    native-hs/codegen/Ppc64SimOracle.hs
    native-hs/codegen/Rv64ElfVerifier.hs
    native-hs/codegen/S390xBinaryEncode.hs
    native-hs/codegen/S390xSimOracle.hs

* regression: the exact pre-fix defects fail first -- ``Data.List.foldl'``
  sites in non-comment code of ``Ppc64SimOracle`` (22 sites: mem
  load/store, ``loadProc``/``loadProcFull``/``loadProcFullTP``/
  ``loadProcMulti`` image folds, byte-insertion folds, dynamic-loader and
  IFunc folds, ``xperm`` lane folds, ``runProcFMem``/``runProcFMemSpan``
  preload folds) and ``S390xSimOracle`` (12 sites: mem load/store,
  ``laneAddW``, ``bytesToV``, ``loadProc`` image and byte-insertion
  folds, ``MVSTL``/``MSTMG``/``MLMG`` folds). Every one is now an
  explicit total strict tail-recursive loop (``foldStrict`` /
  ``foldEitherStrict`` / ``insertBytes`` with ``go``-style ``!acc``
  recursion over pattern-matched lists); the scanner below fails on the
  pre-fix tree and passes now.
* positive (+): all ten files keep explicit module export lists and
  compile clean under ``-O1 -Wall -Werror -Wcompat
  -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
  -Wredundant-constraints -Wmissing-export-lists`` on both ``ghc-9.8.4``
  and ``ghc-9.14.1`` (non-darwin skips cleanly when 9.14.1 is absent;
  darwin requires both); a probe built against the real oracles shows
  byte-exact little/big-endian memory roundtrips, sentinel-return runs
  of minimal ``PBLR`` / ``SBR %r14`` programs, and deterministic output.
* negative (-): misaligned bases, unknown labels, empty images, and
  unknown opcodes all fail closed with ``Left`` (never a crash or silent
  acceptance); the scanner ignores ``foldl``/partial mentions inside
  comments and string literals; a module without an export list is
  refused by the strict flags.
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
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "w250-totality-triad"

OWNED = [
    "MstgToBcoV2.hs",
    "MstgToJvmHostFfi.hs",
    "MstgToRv64Atoms.hs",
    "MstgToX86_64Atoms.hs",
    "Ppc64BinaryEncode.hs",
    "Ppc64Elf64Writer.hs",
    "Ppc64SimOracle.hs",
    "Rv64ElfVerifier.hs",
    "S390xBinaryEncode.hs",
    "S390xSimOracle.hs",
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
    "-Wmissing-export-lists",
]

# Banned in non-comment, non-string code (INV-QUAL-004). ``error`` and
# total ``take``/``drop``/``length``/``scanl`` remain allowed; string and
# comment mentions (``"<init>"``, ``-- tail-call``) are not code.
BANNED_RES = [
    re.compile(r"\bfoldl'?(?![\w'])"),
    re.compile(r"\b(head|tail|init|last|fromJust|read|undefined)(?![\w'])"),
    re.compile(r"!!"),
]

_EXPORT_RE = re.compile(r"^module\s+([A-Za-z0-9_.']+)\s*(\(|where)", re.M)

PROBE_SRC = r"""module Main where

import Data.Word (Word64)
import qualified Data.Map.Strict as Map
import Ppc64BinaryEncode (PpcInstr (..))
import qualified Ppc64SimOracle as P
import S390xBinaryEncode (S390xInstr (..), r14)
import qualified S390xSimOracle as S

main :: IO ()
main = do
  let p0 = P.initCpu
      p1 = P.writeMem64 p0 0x100 0x0102030405060708
  putStrLn ("PPCHL64=" ++ show (P.readMem64 p1 0x100))
  let p2 = P.writeMem32 p0 0x200 0xAABBCCDD
  putStrLn ("PPCHL32=" ++ show (P.readMem32 p2 0x200))
  let p3 = P.writeMem128 p0 0x300 (0x1122334455667788, 0x99AABBCCDDEEFF00)
      (plo, phi) = P.readMem128 p3 0x300
  putStrLn ("PPCHL128=" ++ show plo ++ "," ++ show phi)
  putStrLn ("PPCZERO=" ++ show (P.readMem64 p0 0x500))
  case P.loadProc 0x1000 [PBLR] of
    Left e -> putStrLn ("PPCPROG=load-failed:" ++ e)
    Right prog -> do
      putStrLn ("PPCENTRY=" ++ show (P.entryAddr prog "nope"))
      case P.runProc prog 0x1000 [] 0x8000 1000 of
        Left e -> putStrLn ("PPCPROG=run-failed:" ++ e)
        Right cpu -> putStrLn ("PPCPROG=pc:" ++ show (P.cpuPc cpu))
  case P.loadProc 0x1001 [PBLR] of
    Left e -> putStrLn ("PPCNEG1=" ++ e)
    Right _ -> putStrLn "PPCNEG1=UNEXPECTED-RIGHT"
  case P.loadProc 0x1000 [PB "nope"] of
    Left e -> putStrLn ("PPCNEG2=" ++ e)
    Right _ -> putStrLn "PPCNEG2=UNEXPECTED-RIGHT"
  case P.loadProc 0x1000 [] of
    Left e -> putStrLn ("PPCNEG3=load-failed:" ++ e)
    Right prog -> case P.runProc prog 0x1000 [] 0x8000 100 of
      Left _ -> putStrLn "PPCNEG3=True"
      Right _ -> putStrLn "PPCNEG3=UNEXPECTED-RIGHT"
  case P.decodeAt Map.empty 0x1000 of
    Left _ -> putStrLn "PPCDEC=True"
    Right _ -> putStrLn "PPCDEC=UNEXPECTED-RIGHT"
  let s0 = S.initCpu
      s1 = S.writeMem64 s0 0x100 0x0102030405060708
  putStrLn ("S390HL64=" ++ show (S.readMem64 s1 0x100))
  putStrLn ("S390ZERO=" ++ show (S.readMem64 s0 0x500))
  case S.loadProc 0x1000 [SBR r14] of
    Left e -> putStrLn ("S390PROG=load-failed:" ++ e)
    Right prog -> do
      putStrLn ("S390ENTRY=" ++ show (S.entryAddr prog "nope"))
      case S.runProc prog 0x1000 [] 0x8000 1000 of
        Left e -> putStrLn ("S390PROG=run-failed:" ++ e)
        Right cpu -> putStrLn ("S390PROG=pc:" ++ show (S.cpuPc cpu))
  case S.loadProc 0x1001 [SBR r14] of
    Left e -> putStrLn ("S390NEG1=" ++ e)
    Right _ -> putStrLn "S390NEG1=UNEXPECTED-RIGHT"
  case S.loadProc 0x1000 [SBRC 15 "nope"] of
    Left e -> putStrLn ("S390NEG2=" ++ e)
    Right _ -> putStrLn "S390NEG2=UNEXPECTED-RIGHT"
  case S.loadProc 0x1000 [] of
    Left e -> putStrLn ("S390NEG3=load-failed:" ++ e)
    Right prog -> case S.runProc prog 0x1000 [] 0x8000 100 of
      Left _ -> putStrLn "S390NEG3=True"
      Right _ -> putStrLn "S390NEG3=UNEXPECTED-RIGHT"
  case S.decodeAt Map.empty 0x1000 of
    Left _ -> putStrLn "S390DEC=True"
    Right _ -> putStrLn "S390DEC=UNEXPECTED-RIGHT"
"""

EXPECTED_PROBE = {
    "PPCHL64": "72623859790382856",
    "PPCHL32": "2864434397",
    "PPCHL128": "1234605616436508552,11072869122414935808",
    "PPCZERO": "0",
    "PPCENTRY": "Nothing",
    "PPCPROG": "pc:18446744073709551612",
    "PPCNEG3": "True",
    "PPCDEC": "True",
    "S390HL64": "72623859790382856",
    "S390ZERO": "0",
    "S390ENTRY": "Nothing",
    "S390PROG": "pc:18446744073709551614",
    "S390NEG3": "True",
    "S390DEC": "True",
}

_OP_CHARS = set("!#$%&*+./<=>?@\\^|~:-")


def code_lines(path: Path) -> list[tuple[int, str]]:
    """Return ``(lineno, code)`` with strings, chars, and comments stripped.

    Handles ``"..."`` literals (with escapes), ``'c'`` char literals,
    ``--`` line comments (a ``--`` followed by an operator char is an
    operator, not a comment), and nested ``{- ... -}`` block comments.
    """
    text = path.read_text(encoding="utf-8")
    out: list[tuple[int, str]] = []
    buf: list[str] = []
    lineno = 1
    i = 0
    n = len(text)
    block = 0
    while i < n:
        c = text[i]
        two = text[i : i + 2]
        if c == "\n":
            if block == 0:
                out.append((lineno, "".join(buf)))
                buf = []
            lineno += 1
            i += 1
        elif block > 0:
            if two == "{-":
                block += 1
                i += 2
            elif two == "-}":
                block -= 1
                i += 2
            else:
                i += 1
        elif two == "{-":
            block = 1
            i += 2
        elif c == '"':
            buf.append('""')
            i += 1
            while i < n and text[i] != '"':
                if text[i] == "\\":
                    i += 1
                if i < n and text[i] == "\n":
                    break
                i += 1
            i += 1
        elif c == "'" and (not buf or (buf[-1] not in
                "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'\"")):
            # char literal (a trailing prime like foldl' keeps buf[-1]
            # identifier-ish, so it is never treated as a literal start)
            j = i + 1
            if j < n and text[j] == "\\":
                j += 2
            else:
                j += 1
            if j < n and text[j] == "'":
                buf.append("''")
                i = j + 1
            else:
                buf.append(c)
                i += 1
        elif two == "--" and (i + 2 >= n or text[i + 2] not in _OP_CHARS):
            while i < n and text[i] != "\n":
                i += 1
        else:
            buf.append(c)
            i += 1
    if buf or not out or out[-1][0] != lineno:
        out.append((lineno, "".join(buf)))
    return out


def scan_hits(path: Path) -> list[tuple[int, str, str]]:
    hits = []
    for lineno, code in code_lines(path):
        for rx in BANNED_RES:
            for m in rx.finditer(code):
                hits.append((lineno, m.group(0), code.strip()[:100]))
    return hits


def include_dirs() -> list[str]:
    inc = sorted(
        str(p) for p in (ROOT / "native-hs").iterdir() if p.is_dir()
    )
    return ["-i" + d for d in inc]


def required_ghcs() -> list[str]:
    ghcs = []
    for name in ("ghc-9.8.4", "ghc-9.14.1"):
        found = shutil.which(name)
        if found is not None:
            ghcs.append(found)
    if sys.platform == "darwin":
        missing = [n for n in ("ghc-9.8.4", "ghc-9.14.1")
                   if shutil.which(n) is None]
        if missing:
            raise AssertionError(
                "darwin requires both ghc-9.8.4 and ghc-9.14.1, "
                "missing: %r" % missing
            )
    else:
        if not ghcs:
            raise unittest.SkipTest("no GHC on PATH")
        if len(ghcs) < 2:
            raise unittest.SkipTest("ghc-9.14.1 absent off-darwin")
    return ghcs


class TotalityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs = required_ghcs()
        cls.objdirs: dict[str, Path] = {}
        for ghc in cls.ghcs:
            tag = Path(ghc).name
            objdir = BUILD_ROOT / ("obj-" + tag)
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[ghc] = objdir

    def compile_strict(self, ghc: str, src: Path) -> None:
        proc = subprocess.run(
            [ghc, "--make", "-fno-code", *STRICT_FLAGS,
             *include_dirs(), str(src),
             "-outputdir", str(self.objdirs[ghc])],
            cwd=ROOT, capture_output=True, text=True, timeout=600,
        )
        self.assertEqual(
            proc.returncode, 0,
            "strict build of %s with %s failed:\n%s\n%s"
            % (src.name, ghc, proc.stdout, proc.stderr),
        )

    def build_probe(self, ghc: str) -> Path:
        work = BUILD_ROOT / ("probe-" + Path(ghc).name)
        work.mkdir(parents=True, exist_ok=True)
        src = work / "ProbeMain.hs"
        src.write_text(PROBE_SRC, encoding="utf-8")
        binary = work / "probe"
        proc = subprocess.run(
            [ghc, "--make", "-O1", *include_dirs(), str(src),
             "-outputdir", str(self.objdirs[ghc]), "-o", str(binary)],
            cwd=ROOT, capture_output=True, text=True, timeout=900,
        )
        self.assertEqual(
            proc.returncode, 0,
            "probe build with %s failed:\n%s\n%s"
            % (ghc, proc.stdout, proc.stderr),
        )
        return binary

    @staticmethod
    def run_probe(binary: Path) -> dict[str, str]:
        proc = subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=300,
        )
        assert proc.returncode == 0, "probe crashed:\n%s\n%s" % (
            proc.stdout, proc.stderr)
        got: dict[str, str] = {}
        for line in proc.stdout.splitlines():
            if "=" in line:
                key, _, val = line.partition("=")
                got[key] = val
        return got

    # -- regression: exact pre-fix defects, failing-first on the old tree --

    def test_regression_no_foldl_in_code(self) -> None:
        bad: dict[str, list] = {}
        for name in OWNED:
            hits = [h for h in scan_hits(CODEGEN / name)
                    if h[1] in ("foldl", "foldl'")]
            if hits:
                bad[name] = hits
        self.assertEqual(bad, {}, "foldl/foldl' in code: %r" % bad)

    def test_regression_no_partial_prelude_in_code(self) -> None:
        bad: dict[str, list] = {}
        for name in OWNED:
            hits = [h for h in scan_hits(CODEGEN / name)
                    if h[1] not in ("foldl", "foldl'")]
            if hits:
                bad[name] = hits
        self.assertEqual(bad, {}, "partial Prelude use in code: %r" % bad)

    def test_regression_no_qualified_foldl_import(self) -> None:
        bad = []
        for name in OWNED:
            for lineno, code in code_lines(CODEGEN / name):
                if re.search(r"import\s+.*\bfoldl'", code):
                    bad.append((name, lineno, code.strip()[:80]))
        self.assertEqual(bad, [], "foldl' import remains: %r" % bad)

    def test_regression_export_lists_present(self) -> None:
        for name in OWNED:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            m = _EXPORT_RE.search(text)
            self.assertIsNotNone(m, "%s has no module header" % name)
            assert m is not None
            self.assertEqual(
                m.group(2), "(",
                "%s lacks an explicit export list (-Wmissing-export-lists)"
                % name,
            )

    def test_regression_scanner_is_not_vacuous(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            etch = Path(tmp) / "Planted.hs"
            etch.write_text(
                "module Planted (x, y) where\n"
                "import qualified Data.List (foldl')\n"
                "-- comment mentions head and foldl' freely\n"
                'doc = "<init> head tail"\n'
                "x = Data.List.foldl' (+) 0 [1 .. 3]\n"
                "y xs = head xs + last xs + (xs !! 0) + read s + init zs\n"
                "z = undefined\n",
                encoding="utf-8",
            )
            hits = scan_hits(etch)
            found = sorted({h[1] for h in hits})
            for token in ("foldl'", "head", "last", "!!", "read",
                          "init", "undefined"):
                self.assertIn(token, found,
                              "scanner missed planted %r" % token)
            flagged = {h[0] for h in hits}
            self.assertNotIn(3, flagged, "scanner flagged a comment")
            self.assertNotIn(4, flagged, "scanner flagged a string")

    # -- positive: valid inputs across the repaired paths --

    def test_positive_strict_clean_all_files_both_ghcs(self) -> None:
        for ghc in self.ghcs:
            for name in OWNED:
                with self.subTest(ghc=Path(ghc).name, file=name):
                    self.compile_strict(ghc, CODEGEN / name)

    def test_positive_probe_behaviors_deterministic(self) -> None:
        for ghc in self.ghcs:
            with self.subTest(ghc=Path(ghc).name):
                binary = self.build_probe(ghc)
                first = self.run_probe(binary)
                second = self.run_probe(binary)
                self.assertEqual(first, second, "probe not deterministic")
                for key, want in EXPECTED_PROBE.items():
                    self.assertIn(key, first, "probe missing %s" % key)
                    self.assertEqual(first[key], want,
                                     "probe %s = %r, want %r"
                                     % (key, first[key], want))
                self.assertIn("misalign", first["PPCNEG1"])
                self.assertIn("unresolved", first["PPCNEG2"])
                self.assertIn("misalign", first["S390NEG1"])
                self.assertIn("unresolved", first["S390NEG2"])

    # -- negative: malformed inputs fail closed --

    def test_negative_probe_refusals_fail_closed(self) -> None:
        for ghc in self.ghcs:
            with self.subTest(ghc=Path(ghc).name):
                got = self.run_probe(self.build_probe(ghc))
                for key in ("PPCNEG1", "PPCNEG2",
                            "S390NEG1", "S390NEG2"):
                    self.assertNotIn("UNEXPECTED-RIGHT", got[key],
                                     "%s silently accepted" % key)
                for key in ("PPCNEG3", "PPCDEC",
                            "S390NEG3", "S390DEC"):
                    self.assertEqual(got[key], "True",
                                     "%s did not fail closed" % key)

    def test_negative_missing_export_list_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "NoExports.hs"
            src.write_text("module NoExports where\nx = 1\n",
                           encoding="utf-8")
            ghc = self.ghcs[0]
            proc = subprocess.run(
                [ghc, "--make", "-fno-code", *STRICT_FLAGS, str(src),
                 "-outputdir", tmp],
                capture_output=True, text=True, timeout=300,
            )
            self.assertNotEqual(proc.returncode, 0,
                                "export-less module built clean")
            self.assertIn("missing-export-lists",
                          proc.stderr + proc.stdout)


if __name__ == "__main__":
    unittest.main()
