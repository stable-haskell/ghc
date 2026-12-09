#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 255 task 18 triad: CoreCLR Tier-2 canonical multi-module entry fix.

Owned ``native-hs/clr/`` module: ``JstgToCil`` (new export only; no
legacy retrofit, per the hard freeze).

Defect fixed in this slice:

* ``lowerBootAssembly`` (the joint multi-document lowering behind the
  canonical ``.hs -> StgToMstg -> MstgOpt -> CilDllWriter`` Tier-2
  pipeline) hardcoded a ``Nothing`` entry point: a canonical program
  split across helper + ``Main`` modules lowered to a DLL that
  CoreCLR could never execute (``INV-TEST-004`` Tier-2 parity gap;
  single-document ``lowerDocWithEntry`` already had a runnable
  ``Main``). There was no way to produce a runnable multi-module
  entry assembly at all.

Fix (new code only, legacy behavior byte-identical):

* ``lowerBootAssemblyEntry`` (entry-optional worker;
  ``lowerBootAssembly`` delegates with ``Nothing``) plus
  ``lowerBootAssemblyWithEntry`` (new export) and ``bootEntryDef``
  (see Note [Boot Assembly Entry]): the entry name resolves across
  the joint plan list exactly like ``canonEntryMethod`` (missing or
  ambiguous refuses closed, ``:Main`` binder preferred), an entry
  that itself lowered to a link stub refuses closed instead of
  running the type default, and otherwise a dedicated
  ``<asm>.Entry`` type carries a public static ``Main(string[])``
  that invokes the entry closure in its home code class. The
  entry-less ``Nothing`` case contributes no types and no entry
  point, so existing callers are unaffected.

Triad layout (INV-QUAL-007):

* regression: legacy ``lowerBootAssembly`` stays entry-less on a
  multi-module input (``Nothing`` entry point, no ``Entry`` type,
  both home methods intact); the new symbol is additive (export
  list + delegation spelling present, legacy tail untouched).
* positive (+): ``lowerBootAssemblyWithEntry`` on helper + ``Main``
  documents yields ``CilEntryPoint "<asm>" "Entry" "Main"``, a
  single-method ``Entry`` type whose ``Main`` calls into the home
  class, and a ``writeDll``-accepted image (end-to-end
  ``checkAssembly`` + emission proof); single-document entry still
  covered by the sibling suite.
* negative (-): missing entry (``canonical entry not found``),
  ambiguous entry across modules (``canonical entry ambiguous``),
  and an entry bound to a refused (stubbed) binding
  (``boot entry refused``) all fail closed deterministically.

The runnable probe drives the real lowering engine through the
public interface with synthetic two-module JSTG documents
(``Jstg.Ast`` staged from the worktree when present, else from the
pinned ``HEAD`` blob, so sparse lanes stay clean). Strict
``-Wall -Werror`` compilation of the new path on GHC 9.14 is the
compile gate; ``writeDll`` success is the writer-acceptance gate.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = ["JstgToCil.hs"]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# JSTG model sources needed to drive the probe. Absent from sparse
# lanes; staged from the worktree when present, else from HEAD blobs.
STAGED_JSTG = [
    "native-hs/jstg/Jstg/Ast.hs",
    "native-hs/jstg/Jstg/Json.hs",
]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


def stage_jstg(dst_root: Path) -> None:
    """Materialize JSTG model sources under a scratch root (no checkout writes)."""
    for rel in STAGED_JSTG:
        src = ROOT / rel
        if src.is_file():
            data = src.read_bytes()
        else:
            proc = subprocess.run(
                ["git", "show", "HEAD:" + rel],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=120,
            )
            assert proc.returncode == 0, f"cannot stage {rel}: {proc.stderr[:500]!r}"
            data = proc.stdout
        dst = dst_root / rel
        dst.parent.mkdir(parents=True, exist_ok=True)
        dst.write_bytes(data)


# Every engine-probe case the Haskell driver must report PASS for.
EXPECTED_J = [
    # -- regression: legacy entry-less boot behavior unchanged -------
    "b-legacy-boot-entryless",
    "b-legacy-boot-homes",
    # -- positive: runnable multi-module entry assembly --------------
    "b-entry-point",
    "b-entry-type",
    "b-entry-writedll",
    # -- negative: fail-closed entry refusals ------------------------
    "b-entry-missing",
    "b-entry-ambiguous",
    "b-entry-refused",
]


PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import qualified Jstg.Ast as Ast
import CilAst
  ( CilAssembly (..)
  , CilEntryPoint (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilTypeDef (..)
  )
import CilDllWriter (writeDll)
import JstgToCil (lowerBootAssembly, lowerBootAssemblyWithEntry)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W255J " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 200 detail)

mkI :: String -> String -> Ast.AstIdent
mkI modName name =
  Ast.AstIdent Ast.BindingEntity (Just "W255") (Just modName) "" name
    Nothing Nothing

mkBinder :: String -> String -> Ast.AstBinder
mkBinder modName name = Ast.AstBinder (mkI modName name) [] Nothing

litBind :: String -> String -> String -> Ast.AstBind
litBind modName name val = Ast.AstBind (mkBinder modName name)
  (Ast.AstClosure "reentrant" "current" [] []
    (Ast.AstLit (Ast.NumberLiteral "int" val)) Nothing Nothing)

mkDoc :: String -> [Ast.AstBind] -> Ast.AstDoc
mkDoc modName binds = Ast.AstDoc "2.2-draft" "W255" modName []
  [Ast.AstBindGroup False binds] [] [] []

helperDoc, mainDoc :: Ast.AstDoc
helperDoc = mkDoc "Helper" [litBind "Helper" "helper" "42"]
mainDoc = mkDoc "Main" [litBind "Main" "main" "7"]

badCon :: Ast.AstIdent
badCon =
  Ast.AstIdent Ast.ConstructorEntity (Just "W255") (Just "Bad") "" "BadCon"
    Nothing Nothing

badDoc :: Ast.AstDoc
badDoc = Ast.AstDoc "2.2-draft" "W255" "Bad" []
  [Ast.AstBindGroup False
    [Ast.AstBind (mkBinder "Bad" "bad")
      (Ast.AstClosure "reentrant" "current" [] []
        (Ast.AstCon badCon
          [ Ast.AstLitArg (Ast.NumberLiteral "int" "1")
          , Ast.AstLitArg (Ast.NumberLiteral "int" "2")
          , Ast.AstLitArg (Ast.NumberLiteral "int" "3") ] [])
        Nothing Nothing)]]
  [] [] []

dupDocA, dupDocB :: Ast.AstDoc
dupDocA = mkDoc "DupA" [litBind "DupA" "dup" "1"]
dupDocB = mkDoc "DupB" [litBind "DupB" "dup" "2"]

methodNames :: CilAssembly -> [String]
methodNames asm = [metName m | td <- caTypes asm, m <- tdMethods td]

typeNames :: CilAssembly -> [(String, String)]
typeNames asm = [(tdNamespace td, tdName td) | td <- caTypes asm]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- regression: legacy entry-less boot assembly is unchanged --
  case lowerBootAssembly "W255Boot" [helperDoc, mainDoc] of
    Right (asm, refusals) -> do
      report ref "b-legacy-boot-entryless"
        (caEntryPoint asm == Nothing && refusals == []
          && not (("W255Boot", "Entry") `elem` typeNames asm))
        ("entry=" ++ show (caEntryPoint asm))
      report ref "b-legacy-boot-homes"
        ("helper" `elem` methodNames asm && "main" `elem` methodNames asm)
        (show (methodNames asm))
    Left err -> do
      report ref "b-legacy-boot-entryless" False err
      report ref "b-legacy-boot-homes" False err
  -- positive: multi-module entry assembly --
  case lowerBootAssemblyWithEntry "main" "W255Boot" [helperDoc, mainDoc] of
    Right (asm, refusals) -> do
      report ref "b-entry-point"
        (caEntryPoint asm == Just (CilEntryPoint "W255Boot" "Entry" "Main")
          && refusals == [])
        ("entry=" ++ show (caEntryPoint asm))
      let entryTds = [td | td <- caTypes asm
                          , (tdNamespace td, tdName td)
                            == ("W255Boot", "Entry")]
          entryOk = case entryTds of
            [td] -> case tdMethods td of
              [m] -> metName m == "Main" && length (metBody m) >= 3
                && any isCall (metBody m)
              _ -> False
            _ -> False
          isCall (ICall _) = True
          isCall _ = False
      report ref "b-entry-type" entryOk
        ("types=" ++ show (typeNames asm))
      case writeDll asm of
        Right bs -> report ref "b-entry-writedll" (not (BS.null bs))
          ("bytes=" ++ show (BS.length bs))
        Left err -> report ref "b-entry-writedll" False err
    Left err -> do
      report ref "b-entry-point" False err
      report ref "b-entry-type" False err
      report ref "b-entry-writedll" False err
  -- negative: missing / ambiguous / refused entries --
  case lowerBootAssemblyWithEntry "nope" "W255Boot" [helperDoc, mainDoc] of
    Left err -> report ref "b-entry-missing"
      (err == "canonical entry not found: nope") (show err)
    Right _ -> report ref "b-entry-missing" False "unexpected success"
  case lowerBootAssemblyWithEntry "dup" "W255Boot" [dupDocA, dupDocB] of
    Left err -> report ref "b-entry-ambiguous"
      (err == "canonical entry ambiguous: dup") (show err)
    Right _ -> report ref "b-entry-ambiguous" False "unexpected success"
  case lowerBootAssemblyWithEntry "bad" "W255Boot" [badDoc] of
    Left err -> report ref "b-entry-refused"
      (isPrefixOf "boot entry refused: bad:" err) (show err)
    Right _ -> report ref "b-entry-refused" False "unexpected success"
  fails <- readIORef ref
  putStrLn ("W255J SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w255j-probe: FAILURES" >> exitFailure
    else return ()
"""


def _code() -> str:
    return (CLR / "JstgToCil.hs").read_text(encoding="utf-8")


class RegressionTests(unittest.TestCase):
    """Legacy multi-module lowering is byte-identical in behavior."""

    def test_export_is_additive(self) -> None:
        src = _code()
        self.assertIn("  , lowerBootAssemblyWithEntry\n", src)

    def test_legacy_entrypoint_delegates_with_nothing(self) -> None:
        src = _code()
        self.assertIn(
            "lowerBootAssembly asmName docs = lowerBootAssemblyEntry Nothing asmName docs",
            src,
        )

    def test_legacy_entryless_arm_preserved(self) -> None:
        src = _code()
        self.assertIn("bootEntryDef Nothing _ _ _ _ _ = Right ([], Nothing)", src)


class PositiveTests(unittest.TestCase):
    """The new entry path exists with the documented shape."""

    def test_entry_worker_and_note_present(self) -> None:
        src = _code()
        self.assertIn("Note [Boot Assembly Entry]", src)
        self.assertIn("lowerBootAssemblyEntry", src)
        self.assertIn("bootEntryDef", src)

    def test_entry_method_shape(self) -> None:
        src = _code()
        self.assertIn('CilMethod "Main" TVoid [("args", TSzArray TString)]', src)
        self.assertIn("CilEntryPoint asmName bootEntryType", src)

    def test_entry_resolves_like_canon_entry(self) -> None:
        src = _code()
        self.assertIn('"canonical entry not found: "', src)
        self.assertIn('Just ":Main"', src)


class NegativeTests(unittest.TestCase):
    """Every bad entry input fails closed with a distinct message."""

    def test_refusal_spellings_present(self) -> None:
        src = _code()
        for needle in (
            '"canonical entry ambiguous: "',
            '"boot entry refused: "',
            '"boot entry collides with a module code class: Entry"',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)


class RuntimeProbeTest(unittest.TestCase):
    """Lowering-engine probe: real inputs through the public interface."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w255-clr-tier2-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        stage = tmp / "stage"
        stage_jstg(stage)
        probe = tmp / "W255Probe.hs"
        probe.write_text(PROBE_HS, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w255-probe"
        cls.build_proc = run(
            [
                str(ghc), "--make", "-O0", *STRICT_FLAGS,
                "-hide-all-packages",
                "-package", "base", "-package", "bytestring",
                "-package", "containers",
                "-inative-hs/clr", "-i" + str(stage / "native-hs" / "jstg"),
                "-i" + str(tmp), str(probe),
                "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin),
            ],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_engine_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w255 engine probe failed:\n"
            + self.build_proc.stderr[-4000:],
        )

    def test_engine_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every engine shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w255 clr-tier2 engine probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W255J SUMMARY failures=0", self.probe_output)

    def test_engine_all_cases_present(self) -> None:
        """No engine case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED_J:
            with self.subTest(case=name):
                self.assertIn(
                    f"W255J {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_engine_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("b-legacy-boot-entryless", "b-legacy-boot-homes"):
            with self.subTest(case=name):
                self.assertIn(f"W255J {name} PASS", self.probe_output)

    def test_engine_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("b-entry-point", "b-entry-type", "b-entry-writedll"):
            with self.subTest(case=name):
                self.assertIn(f"W255J {name} PASS", self.probe_output)

    def test_engine_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("b-entry-missing", "b-entry-ambiguous", "b-entry-refused"):
            with self.subTest(case=name):
                self.assertIn(f"W255J {name} PASS", self.probe_output)

    def test_engine_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)

    def test_engine_no_stray_build_products_in_repo(self) -> None:
        for ext in (".hi", ".o"):
            hits = [str(p) for p in CLR.rglob(f"*{ext}")]
            self.assertEqual(hits, [], msg=f"stray {ext} under native-hs/clr: {hits[:5]}")


if __name__ == "__main__":
    unittest.main()

