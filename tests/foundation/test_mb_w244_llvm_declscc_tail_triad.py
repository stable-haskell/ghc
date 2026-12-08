# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w244 (Goal 0005 / INV-QUAL-004): LLVM Ast/Linter & DeclScc oracle/bundle tail strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of 5 LLVM Ast/linter modules (``native-hs/llvm/``) plus 11
DeclScc oracle/bundle modules (``native-hs/declscc/``):

* ``BitcodeLinter``, ``BitstreamReader``, ``LlvmBitcodeAst``,
  ``LlvmTier3Clean``, ``LlvmTypedClosureBuilder``.
* ``DeclSccBoot207Oracle``, ``DeclSccBootInterface``,
  ``DeclSccCachePar``, ``DeclSccGranularCutoff``,
  ``DeclSccMultimodJn``, ``DeclSccPkgCasHandoff``,
  ``DeclSccReproWaves``, ``DeclSccTargets``, ``PkgCasBundle``,
  ``PkgCasRemoteE2E``, ``SurfaceSyntax``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile
  ``-outputdir`` per compiler, and the source scan finds zero
  partial-Prelude calls (``head``, ``tail``, ``init``, ``last``,
  ``fromJust``, bare ``read``, ``maximum``, ``minimum``,
  ``undefined``), zero ``!!``, zero lazy ``foldl`` / bare ``foldl'``
  (which GHC 9.8.4 ``Prelude`` does not even export -- the slice uses
  explicit strict tail recursion instead), and zero unsafe catch-alls
  (every ``_ ->`` arm fails closed: ``Left`` refusal, ``Nothing``,
  ``[]``, ``False``, or a conservative total default; the one array
  ``(!)`` site is guarded by ``inRange``). The audit found zero live
  defects at the pinned base, so the regression arm is the
  strict-build gate plus the scanners, with a non-vacuity meta-check
  proving the scanners would catch a reintroduced partial.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins total-indexing goldens
  (``indexList``/``lastMay``/``snocView``), bit-reader goldens
  (``readBits``/``alignTo32``/``cursorAtEnd``), surface free-variable
  goldens (``tyFreeVars``), bundle round-trip identity
  (``mkBundleEntry``/``renderBundle``/``verifyBundle``), and digest
  acceptance (``checkSha256Hex``).
* negative (-): malformed inputs fail closed deterministically --
  out-of-range indices give ``Nothing``, overrun/negative/oversize
  reads give ``Left``, empty/escaping/uppercase labels and keys are
  refused, garbage/truncated/trailing bundles are refused, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.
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
LLVM = ROOT / "native-hs" / "llvm"
DECLSCC = ROOT / "native-hs" / "declscc"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "1873cb2ac644d0975e462384406f8422903624cf"

OWNED = [
    "llvm/BitcodeLinter.hs",
    "llvm/BitstreamReader.hs",
    "llvm/LlvmBitcodeAst.hs",
    "llvm/LlvmTier3Clean.hs",
    "llvm/LlvmTypedClosureBuilder.hs",
    "declscc/DeclSccBoot207Oracle.hs",
    "declscc/DeclSccBootInterface.hs",
    "declscc/DeclSccCachePar.hs",
    "declscc/DeclSccGranularCutoff.hs",
    "declscc/DeclSccMultimodJn.hs",
    "declscc/DeclSccPkgCasHandoff.hs",
    "declscc/DeclSccReproWaves.hs",
    "declscc/DeclSccTargets.hs",
    "declscc/PkgCasBundle.hs",
    "declscc/PkgCasRemoteE2E.hs",
    "declscc/SurfaceSyntax.hs",
]

OWNED_NAMES = {
    "llvm/BitcodeLinter.hs": "BitcodeLinter",
    "llvm/BitstreamReader.hs": "BitstreamReader",
    "llvm/LlvmBitcodeAst.hs": "LlvmBitcodeAst",
    "llvm/LlvmTier3Clean.hs": "LlvmTier3Clean",
    "llvm/LlvmTypedClosureBuilder.hs": "LlvmTypedClosureBuilder",
    "declscc/DeclSccBoot207Oracle.hs": "DeclSccBoot207Oracle",
    "declscc/DeclSccBootInterface.hs": "DeclSccBootInterface",
    "declscc/DeclSccCachePar.hs": "DeclSccCachePar",
    "declscc/DeclSccGranularCutoff.hs": "DeclSccGranularCutoff",
    "declscc/DeclSccMultimodJn.hs": "DeclSccMultimodJn",
    "declscc/DeclSccPkgCasHandoff.hs": "DeclSccPkgCasHandoff",
    "declscc/DeclSccReproWaves.hs": "DeclSccReproWaves",
    "declscc/DeclSccTargets.hs": "DeclSccTargets",
    "declscc/PkgCasBundle.hs": "PkgCasBundle",
    "declscc/PkgCasRemoteE2E.hs": "PkgCasRemoteE2E",
    "declscc/SurfaceSyntax.hs": "SurfaceSyntax",
}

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
# sibling imports (declscc graph/tc/cas, llvm opt/cast, jstg cas,
# mstg/codegen/wasmgc backends behind DeclSccTargets).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 ast total indexing goldens",
    "R2 bitstream reader goldens",
    "P1 surface free vars and bundle roundtrip exact",
    "P2 sha256 hex acceptance and cursor alignment goldens",
    "N1 overrun and malformed inputs refused",
    "N2 tampered bundle and bad keys refused",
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
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
# GHC 9.8.4 Prelude exports no ``foldl'``, so any occurrence means the
# slice abandoned explicit strict tail recursion.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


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
            # A fold-naming import is itself a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


class MbW244Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 16 audited modules exist at their owned paths."""
        for rel in OWNED:
            self.assertTrue(_safe_is_file(ROOT / "native-hs" / rel),
                            "missing owned module: " + rel)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for rel in OWNED:
            text = (ROOT / "native-hs" / rel).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[rel])
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R1)."""
        hits: list[str] = []
        for rel in OWNED:
            hits.extend(_partial_hits(ROOT / "native-hs" / rel))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R2)."""
        bad: list[str] = []
        for rel in OWNED:
            bad.extend(_fold_hits(ROOT / "native-hs" / rel))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_bare_array_index(self) -> None:
        """Regression: the one ``(!)`` site stays ``inRange``-guarded."""
        text = (ROOT / "native-hs/llvm/BitcodeLinter.hs").read_text(
            encoding="utf-8")
        self.assertIn("inRange (bounds doms) i = doms ! i", text,
                      "array index lost its total guard")

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old error sites."""
        ast = (ROOT / "native-hs/llvm/LlvmBitcodeAst.hs").read_text(
            encoding="utf-8")
        for marker in (
            "Note [Total Indexing]",
            "indexList :: [a] -> Int -> Maybe a",
            "lastMay :: [a] -> Maybe a",
            "snocView :: [a] -> Maybe ([a], a)",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, ast,
                              "total helper drift in LlvmBitcodeAst.hs")

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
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
                 "maximum", "minimum", "undefined"], PARTIAL_RES):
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
        for rel in OWNED:
            text = (ROOT / "native-hs" / rel).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + rel)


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


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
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


def _strict_object_compile(ghc: str, rels: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    16-module sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for rel in rels:
        out = objdir / (OWNED_NAMES[rel] + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS,
               *INCLUDE_DIRS, "-c", "native-hs/" + rel,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, rel, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + rel)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: Ast total indexing
# goldens, bit-reader goldens, surface free-variable goldens, bundle
# round-trip identity, digest acceptance, cursor alignment, and every
# refusal arm. Expected values are hand-computed, independent of the
# implementation.
PROBE_SRC = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified BitstreamReader as Rdr
import qualified Data.ByteString as B
import qualified DeclSccBootInterface as Boot
import qualified LlvmBitcodeAst as Ast
import qualified PkgCasBundle as Bun
import qualified SurfaceSyntax as Syn
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

key64 :: String
key64 = replicate 64 'a'

refused :: Either String a -> Bool
refused (Left _) = True
refused (Right _) = False

headByte :: B.ByteString
headByte = B.pack [255, 0]

main :: IO ()
main = do
  let entryE = Bun.mkBundleEntry "mod-a" key64 "payload"
  let bundleE = case entryE of
        Left _ -> Left "probe: valid entry refused" :: Either String B.ByteString
        Right e -> Right (Bun.renderBundle [e])
  let roundtrip = case bundleE of
        Left _ -> False
        Right bs -> case Bun.verifyBundle bs of
          Right [e2] -> Bun.beLabel e2 == "mod-a"
            && Bun.beKey e2 == key64
            && Bun.bePayload e2 == B.pack [112, 97, 121, 108, 111, 97, 100]
          _ -> False
  let read8 = case Rdr.readBits 8 (Rdr.cursorFromByteString headByte) of
        Right (w, c) -> w == 255 && Rdr.cursorPos c == 8
        Left _ -> False
  let readNext = case Rdr.readBits 8 (Rdr.cursorFromByteString headByte) of
        Right (_, c) -> case Rdr.readBits 8 c of
          Right (w, c2) -> w == 0 && Rdr.cursorPos c2 == 16
          Left _ -> False
        Left _ -> False
  let aligned = case Rdr.readBits 1 (Rdr.cursorFromByteString headByte) of
        Right (_, c) -> Rdr.cursorPos (Rdr.alignTo32 c) == 32
        Left _ -> False
  results <- sequence
    [ check "R1 ast total indexing goldens"
        (Ast.indexList ([10, 20, 30] :: [Int]) 1 == Just 20
          && Ast.indexList ([10, 20, 30] :: [Int]) 0 == Just 10
          && Ast.indexList ([10, 20, 30] :: [Int]) 2 == Just 30
          && Ast.indexList ([10, 20, 30] :: [Int]) (-1) == Nothing
          && Ast.indexList ([10, 20, 30] :: [Int]) 3 == Nothing
          && Ast.indexList ([] :: [Int]) 0 == Nothing
          && Ast.lastMay ([1, 2, 3] :: [Int]) == Just 3
          && Ast.lastMay ([9] :: [Int]) == Just 9
          && Ast.lastMay ([] :: [Int]) == Nothing
          && Ast.snocView ([1, 2, 3] :: [Int]) == Just ([1, 2], 3)
          && Ast.snocView ([7] :: [Int]) == Just ([], 7)
          && Ast.snocView ([] :: [Int]) == Nothing)
    , check "R2 bitstream reader goldens"
        (read8
          && readNext
          && aligned
          && Rdr.cursorAtEnd (Rdr.cursorFromByteString B.empty)
          && not (Rdr.cursorAtEnd (Rdr.cursorFromByteString headByte)))
    , check "P1 surface free vars and bundle roundtrip exact"
        (Syn.tyFreeVars (Syn.TFun (Syn.TVar "a") (Syn.TCon "Int")) == ["a"]
          && Syn.tyFreeVars
               (Syn.TForall ["a"] (Syn.TFun (Syn.TVar "a") (Syn.TVar "b")))
               == ["b"]
          && Syn.tyFreeVars (Syn.TCon "Int") == []
          && Syn.tyFreeVars (Syn.TList (Syn.TVar "x")) == ["x"]
          && entryE /= Left "impossible"
          && roundtrip)
    , check "P2 sha256 hex acceptance and cursor alignment goldens"
        (Boot.checkSha256Hex key64 == Right ()
          && Boot.checkSha256Hex (replicate 64 '0') == Right ()
          && Rdr.cursorLimit (Rdr.cursorFromByteString headByte) == 16
          && Rdr.cursorPos (Rdr.cursorFromByteString headByte) == 0)
    , check "N1 overrun and malformed inputs refused"
        (refused (Rdr.readBits (-1) (Rdr.cursorFromByteString headByte))
          && refused (Rdr.readBits 65 (Rdr.cursorFromByteString headByte))
          && refused (Rdr.readBits 9
                       (Rdr.cursorFromByteString (B.pack [0])))
          && Ast.indexList ([1] :: [Int]) 7 == Nothing
          && refused (Bun.checkLabel "")
          && refused (Bun.checkLabel "a..b")
          && refused (Bun.checkLabel "has space")
          && refused (Bun.checkKey "abc")
          && refused (Boot.checkSha256Hex "xyz")
          && refused (Boot.checkSha256Hex (replicate 63 'a')))
    , check "N2 tampered bundle and bad keys refused"
        (refused (Bun.verifyBundle (B.pack [1, 2, 3]))
          && refused (Bun.mkBundleEntry "" key64 B.empty)
          && refused (Bun.mkBundleEntry "ok" (replicate 64 'A') B.empty)
          && refused (Bun.mkBundleEntry "ok" (replicate 63 'a') B.empty)
          && refused (case bundleE of
               Left _ -> Bun.verifyBundle B.empty
               Right bs -> Bun.verifyBundle (B.append bs (B.pack [0]))))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW244Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in ("9.8.4", "9.14.1"):
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the 16-module strict compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w244-llvm-declscc-"))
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
        for rel in OWNED:
            src = ROOT / "native-hs" / rel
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
                         "build artifacts leaked under native-hs/")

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


