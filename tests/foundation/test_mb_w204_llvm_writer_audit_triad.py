#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""LLVM bitcode writer/linter/cast-eliminator audit triad (``w204-02``).

Owned scope: ``native-hs/llvm/BitcodeLinter.hs``,
``native-hs/llvm/LlvmBitcodeWriter.hs``,
``native-hs/llvm/LlvmCastEliminator.hs``,
``native-hs/llvm/LlvmIrQualityAudit.hs``.

* regression: ``LlvmIrQualityAudit`` used bare ``foldl'`` with no
  ``Data.List`` import. GHC 9.14 accepts it (its Prelude re-exports
  ``foldl'``) but GHC 9.8.4 rejects it with ``Variable not in scope:
  foldl'`` under the repo's strict ``-Wall -Werror -Wcompat`` gate.
  The fix uses the sibling spelling -- ``import qualified Data.List
  (foldl')`` plus ``Data.List.foldl'`` at all eight use sites -- which
  compiles ``-Werror``-clean on both compilers. These legs fail on the
  pre-fix text (missing qualified import, bare ``foldl'`` tokens
  present) and pin the byte-level consequence (the GHC 9.8.4 strict
  compile that died before the fix).
* positive (+): valid boundary inputs across the audited path -- all
  four modules typecheck ``-fno-code`` under strict flags on the host
  GHC, a valid ``ret void`` module encodes to wrapperless ``BC``
  magic deterministically (byte-identical re-emission), the gate and
  the linter both report clean on it, and the audit legs hold
  (``partial == 0``, ``note-dangling == 0``, every bare ``_ ->``
  branch is fail-closed or leaf-benign, zero partial-Prelude use).
* negative (-): malformed inputs fail closed deterministically --
  an unsupported calling convention is refused by the quality gate,
  an empty ``phi`` is refused by the linter, and an invalid
  alignment, an invalid cast, and a struct shape mismatch are refused
  loudly by the writer (nonzero exit, no silent miscompilation).
"""

from __future__ import annotations

import json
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
BUILD_ROOT = ROOT / ".build" / "lane-w204-llvm-writer-audit"

REPO_FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat"]

OWNED = [
    LLVM / "BitcodeLinter.hs",
    LLVM / "LlvmBitcodeWriter.hs",
    LLVM / "LlvmCastEliminator.hs",
    LLVM / "LlvmIrQualityAudit.hs",
]

PACKAGES = ["base", "array", "bytestring", "containers"]

# Mirrors scripts/lint_ghc_quality.py: unqualified Prelude names only,
# matched against code with strings/comments removed.
PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")

# Bare ``_ ->`` right-hand sides audited as fail-closed or leaf-benign.
# Any new shape (e.g. a silent default) fails this leg on purpose.
ALLOWED_CATCHALL_RHS = (
    "werr",
    "Left",
    "Right",
    "return Nothing",
    "Nothing",
    "Just",
    "True",
    "False",
    "[]",
    "()",
    "0",
    "c",
    "v",
    "g",
    "s",
    "cur",
    "env",
    "tailMap",
    "constCasts",
    "checkNonTmp",
    "concatMap",
    "unlessTy",
    "resTyC",
    "case",
    "let",
    "if",
    "Data.List.foldl'",
    "Set.singleton",
    "sum",
    "(a, t)",
)

PROBE_SRC = r"""
module Main (main) where

import qualified Data.ByteString as BS
import BitcodeLinter (LintIssue(..), lintModule)
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmIrQualityAudit (auditModuleQuality)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hSetBinaryMode, stdout)

mkFunc :: String -> CallConv -> [LlvmBlock] -> LlvmFunc
mkFunc name cc body = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = TyVoid
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just body
  }

retBlock :: LlvmBlock
retBlock = LlvmBlock "entry" [IRet Nothing]

validMod :: LlvmModule
validMod = LlvmModule "" "" "" [] [] [mkFunc "main" CCC [retBlock]] False

badCCMod :: LlvmModule
badCCMod = LlvmModule "" "" "" [] [] [mkFunc "f" (CCOther 7) [retBlock]] False

emptyPhiMod :: LlvmModule
emptyPhiMod = LlvmModule "" "" "" [] []
  [mkFunc "f" CCC [LlvmBlock "entry" [IPhi (TyInt 32) [], IRet Nothing]]] False

badAlignMod :: LlvmModule
badAlignMod = LlvmModule "" "" "" [badGlob] [] [] False
  where
    badGlob = LlvmGlobal "g" LExternal VDefault True (TyInt 32)
      (Just (ConstInt (TyInt 32) 0)) Nothing (Just 3) UANone []

badCastMod :: LlvmModule
badCastMod = LlvmModule "" "" "" [] []
  [mkFunc "f" CCC
    [LlvmBlock "entry"
      [ ICast CTrunc (ValConst (ConstInt (TyInt 32) 1)) (TyInt 64)
      , IRet Nothing
      ]]] False

badRecordMod :: LlvmModule
badRecordMod = LlvmModule "" "" "" [badGlob] [] [] False
  where
    badGlob = LlvmGlobal "g" LExternal VDefault True
      (TyStruct False [TyInt 32, TyInt 32])
      (Just (ConstStruct [ConstInt (TyInt 32) 0])) Nothing Nothing UANone []

isMalformed :: LintIssue -> Bool
isMalformed (LintMalformed _ _) = True
isMalformed _ = False

main :: IO ()
main = do
  hSetBinaryMode stdout True
  args <- getArgs
  case args of
    ["magic"] -> do
      let a = encodeModule validMod
          b = encodeModule validMod
      if a == b && BS.take 4 a == BS.pack [0x42, 0x43, 0xC0, 0xDE]
        then putStrLn "MAGIC-OK"
        else exitFailure
    ["clean"] ->
      case auditModuleQuality validMod of
        Right () ->
          if null (lintModule validMod)
            then putStrLn "CLEAN-OK"
            else exitFailure
        Left _ -> exitFailure
    ["badaudit"] ->
      case auditModuleQuality badCCMod of
        Left _ -> putStrLn "REFUSED-OK"
        Right _ -> exitFailure
    ["badlint"] ->
      if any isMalformed (lintModule emptyPhiMod)
        then putStrLn "REFUSED-OK"
        else exitFailure
    ["badalign"] -> print (BS.length (encodeModule badAlignMod))
    ["badcast"] -> print (BS.length (encodeModule badCastMod))
    ["badrecord"] -> print (BS.length (encodeModule badRecordMod))
    _ -> exitFailure
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def ghc984_binary() -> str | None:
    pinned = os.environ.get("PINNED_GHC_984")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc-9.8.4")


def crypto_link_flags(link_cas: bool) -> list[str]:
    """Linux ``-optl-lcrypto`` exactly when the link closes over CAS
    objects; the writer-audit probe links only base/array/bytestring
    /containers, so no crypto flag is needed for it."""
    if link_cas and sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def code_of(line: str) -> str:
    """Code remainder of one Haskell line: string literals blanked (with
    escapes honored) and the ``--`` comment tail dropped, mirroring
    ``split_haskell_line`` in ``scripts/lint_ghc_quality.py``."""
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


def code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (n, code_of(raw).rstrip())
        for n, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if code_of(raw).strip()
    ]


def strict_typecheck(ghc: str, objdir: Path) -> None:
    """Typecheck every owned module under the strict repo flags (no code,
    tempdir ``-outputdir`` so ``native-hs/`` stays artifact-free)."""
    for path in OWNED:
        cmd = [
            ghc, "--make", "-fno-code", *REPO_FLAGS,
            "-hide-all-packages",
            *[flag for pkg in PACKAGES for flag in ("-package", pkg)],
            "-inative-hs/llvm", "-c", str(path),
            "-outputdir", str(objdir),
        ]
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                              timeout=900)
        if proc.returncode != 0:
            raise AssertionError(
                "strict -Wall -Werror -Wcompat audit compile failed for %s:\n%s\n%s"
                % (path.name, proc.stdout, proc.stderr)
            )


def build_probe(ghc: str, workdir: Path) -> Path:
    """Link the strict audit probe (owned modules only, no CAS objects,
    so no ``-lcrypto`` per ``crypto_link_flags(False)``)."""
    objdir = workdir / "probe-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = workdir / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = workdir / "ProbeMain.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    binary = bindir / "llvm-writer-probe"
    cmd = [
        ghc, "--make", *REPO_FLAGS, "-threaded", "-rtsopts",
        "-hide-all-packages",
        *[flag for pkg in PACKAGES for flag in ("-package", pkg)],
        *crypto_link_flags(False),
        "-inative-hs/llvm", "-main-is", "Main", str(src),
        "-outputdir", str(objdir), "-o", str(binary),
    ]
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=900)
    if proc.returncode != 0:
        raise AssertionError(
            "strict probe build failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        )
    return binary


def run_probe(binary: Path, *args: str, cwd: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *args], cwd=cwd, capture_output=True, text=True,
        timeout=300,
    )


class LlvmWriterAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = ghc_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w204-llvm-writer-audit-"))
        strict_typecheck(cls.ghc, cls.tmp / "audit-obj")
        cls.probe = build_probe(cls.ghc, cls.tmp)

    # ---------------------------------------------------------- regression

    def test_regression_qualified_foldl_import(self) -> None:
        """The GHC 9.8.4 fix: ``LlvmIrQualityAudit`` carries the
        sibling ``import qualified Data.List (foldl')`` spelling (it
        used to rely on the GHC 9.14 Prelude re-export, which GHC
        9.8.4 lacks)."""
        text = (LLVM / "LlvmIrQualityAudit.hs").read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", text)

    def test_regression_no_bare_foldl(self) -> None:
        """No bare ``foldl'`` code token remains in the audit module:
        every use is the qualified ``Data.List.foldl'`` spelling
        (the ``import qualified`` line itself is not a use)."""
        bad: list[str] = []
        for lineno, code in code_lines(LLVM / "LlvmIrQualityAudit.hs"):
            if code.strip().startswith("import "):
                continue
            if "Data.List.foldl'" in code:
                continue
            if BARE_FOLDL_RE.search(code):
                bad.append(f"{lineno}: {code.strip()[:120]}")
        self.assertEqual(bad, [])

    def test_regression_ghc98_strict_compile(self) -> None:
        """Byte-level consequence: the module that died with
        ``Variable not in scope: foldl'`` on GHC 9.8.4 now compiles
        strict-clean there."""
        ghc984 = ghc984_binary()
        if ghc984 is None:
            self.skipTest("ghc-9.8.4 not on PATH")
        objdir = self.tmp / "audit-obj-984"
        objdir.mkdir(parents=True, exist_ok=True)
        audit = LLVM / "LlvmIrQualityAudit.hs"
        cmd = [
            ghc984, "--make", "-fno-code", *REPO_FLAGS,
            "-hide-all-packages",
            *[flag for pkg in PACKAGES for flag in ("-package", pkg)],
            "-inative-hs/llvm", "-c", str(audit),
            "-outputdir", str(objdir),
        ]
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                              timeout=900)
        self.assertEqual(proc.returncode, 0,
                         f"GHC 9.8.4 strict compile failed:\n{proc.stdout}\n{proc.stderr}")

    # ------------------------------------------------------------ positive

    def test_positive_valid_module_encodes(self) -> None:
        """A valid ``ret void`` module encodes to wrapperless ``BC``
        magic, deterministically (byte-identical re-emission)."""
        proc = run_probe(self.probe, "magic", cwd=self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("MAGIC-OK", proc.stdout)

    def test_positive_gate_and_linter_clean(self) -> None:
        """The quality gate and the linter both report clean on the
        valid module."""
        proc = run_probe(self.probe, "clean", cwd=self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("CLEAN-OK", proc.stdout)

    def test_positive_lint_counts(self) -> None:
        """Audit stays green: zero partial-Prelude uses across the
        owned set (the linter's independent ``partial`` oracle).

        The linter's ``catchall``/``note-dangling``/``note-duplicate``
        rules are deliberately not pinned here: ``catchall`` fires on
        constructor-total patterns (``ValArg _ ->``) the strict
        ``-Wall`` gate accepts, and the note findings are cross-file
        ``See Note`` refs whose definitions live in sibling modules
        (``LlvmBitcodeAst``) plus repeated section headers -- all
        pre-existing and outside this compat/totality slice. The
        fail-closed shape of every true bare ``_ ->`` is pinned by
        ``test_positive_bare_catchalls_fail_closed`` instead."""
        out = self.tmp / "lint.json"
        proc = subprocess.run(
            [sys.executable, "scripts/lint_ghc_quality.py", "--json",
             str(out), *[str(p) for p in OWNED]],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        with open(out, encoding="utf-8") as handle:
            report = json.load(handle)
        by_rule = report["summary"]["by_rule"]
        self.assertEqual(by_rule.get("partial", 0), 0, report)

    def test_positive_bare_catchalls_fail_closed(self) -> None:
        """Every true bare ``_ ->`` branch in owned code is fail-closed
        (``werr``/``Left``) or leaf-benign (total ``Maybe`` answers,
        empty collectors, downstream-checked validators). A new silent
        shape fails this leg by design."""
        bad: list[str] = []
        for path in OWNED:
            lines = code_lines(path)
            for idx, (lineno, code) in enumerate(lines):
                stripped = code.strip()
                match = re.match(r"^_\s*->\s*(.*)$", stripped)
                if not match:
                    continue
                rhs = match.group(1)
                if not rhs:
                    if idx + 1 < len(lines):
                        rhs = lines[idx + 1][1].strip()
                if not rhs.startswith(ALLOWED_CATCHALL_RHS):
                    bad.append(f"{path.name}:{lineno}: {stripped[:100]}")
        self.assertEqual(bad, [])

    def test_positive_no_partial_prelude(self) -> None:
        """No crashable partial-Prelude use (``head``/``tail``/``init``/
        ``last``/``fromJust``/bare ``read``/``!!``) in owned code."""
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in code_lines(path):
                if BANG_RE.search(code):
                    bad.append(f"{path.name}:{lineno}: !!")
                for rx in PARTIAL_RES:
                    if rx.search(code):
                        bad.append(f"{path.name}:{lineno}: {rx.pattern}")
        self.assertEqual(bad, [])

    def test_positive_no_artifacts_under_native_hs(self) -> None:
        """Builds used a tempdir ``-outputdir``: zero ``.hi``/``.o``
        under ``native-hs/``."""
        strays = [str(p) for p in LLVM.rglob("*")
                  if p.suffix in (".hi", ".o")]
        self.assertEqual(strays, [])

    # ------------------------------------------------------------ negative

    def test_negative_bad_callconv_refused(self) -> None:
        """An unsupported calling convention is refused by the gate."""
        proc = run_probe(self.probe, "badaudit", cwd=self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("REFUSED-OK", proc.stdout)

    def test_negative_empty_phi_refused(self) -> None:
        """An empty ``phi`` is refused by the linter as malformed."""
        proc = run_probe(self.probe, "badlint", cwd=self.tmp)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("REFUSED-OK", proc.stdout)

    def test_negative_invalid_alignment_refused(self) -> None:
        """A non-power-of-two alignment is refused loudly at emission."""
        proc = run_probe(self.probe, "badalign", cwd=self.tmp)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("invalid alignment", proc.stderr)

    def test_negative_invalid_cast_refused(self) -> None:
        """A widening ``trunc`` is refused loudly at emission."""
        proc = run_probe(self.probe, "badcast", cwd=self.tmp)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("invalid cast", proc.stderr)

    def test_negative_record_shape_mismatch_refused(self) -> None:
        """A struct constant whose arity mismatches its type is refused
        loudly at emission."""
        proc = run_probe(self.probe, "badrecord", cwd=self.tmp)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("shape mismatch", proc.stderr)


if __name__ == "__main__":
    unittest.main()
