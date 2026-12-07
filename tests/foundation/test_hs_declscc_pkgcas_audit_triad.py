# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the hs-declscc/pkgcas audit lane.

Scope: ``native-hs/declscc/*.hs`` + ``native-hs/mstg/PkgCas*.hs`` audited
against INV-QUAL-004 (pinned GHC 9.14 ``-fno-code -Wall -Werror -j2``,
zero partial functions, canonical ``Note [...]`` via
``scripts/lint_ghc_quality.py --check``) and INV-QUAL-003 (fail-closed
corrupt/truncated/cyclic ``.pkg-cas`` decoding).

Regression: ``UnitSymbolResolver`` (value bindings and instance
methods) handed possibly-empty clause lists straight to
``SurfaceSyntax.lowerClauses``, whose ``[]`` arm was ``error``: a
degenerate binding such as ``DVal "f" []`` or an instance method
``("m", [])`` killed the process with an uncaught exception (exit 1)
instead of failing closed with ``Left [ResError ...]``. ``lowerClauses``
is now total (``Either String Expr``) and both resolver call sites lift
the refusal into an attributed ``ResError`` (fail-closed contract
documented on ``lowerClauses`` in ``SurfaceSyntax``).

Positive (+): non-empty bindings still lower and resolve ``Right`` --
single-clause values, multi-clause functions with pattern fallthrough,
and a small real-corpus module (data + class + instance with methods);
the audit probe itself compiles clean under the strict flag set with
``-j2``; the lint gate reports zero partial/flag/note/synthetic
findings with the audited catch-all snapshots pinned.

Negative (-): empty value bindings, empty instance-method clause
lists, mixed-arity clauses, and corrupt ``.pkg-cas`` images
(truncated header, bad magic) are all refused with zero crashes and
zero hangs.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
DECLSCC = ROOT / "native-hs" / "declscc"
SCRIPTS = ROOT / "scripts"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

MSTG_PKG_CAS = sorted(MSTG.glob("PkgCas*.hs"))
DECLSCC_FILES = sorted(DECLSCC.glob("*.hs"))

# Audited textual catch-all snapshots (all are exhaustive matches on
# closed local ADTs, lambda/pattern bindings, or loud Left/Nothing
# refusals -- never silent swallows on extensible sum types).
AUDITED_DECLSCC_CATCHALLS = 605
AUDITED_MSTG_CATCHALLS = 100

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PROBE_SRC = r"""-- SPDX-License-Identifier: Apache-2.0
-- | Minimal probe for the hs-declscc/pkgcas audit triad.
module Main (main) where

import qualified Data.ByteString as B
import SurfaceSyntax
import UnitSymbolResolver
import PkgCasUnitLoader (openUnitPack)
import System.Environment (getArgs)

modEmptyVal :: Module
modEmptyVal = Module "M" Nothing [] [DVal "f" []]

modEmptyMeth :: Module
modEmptyMeth =
  Module "M" Nothing []
    [ DClass "C" ["a"] [("m", TFun (TVar "a") (TVar "a"))]
    , DInst "C" (TCon "Int") [("m", [])]
    ]

modValid :: Module
modValid =
  Module "M" Nothing []
    [ DData "B" [] [ConDecl "T" [], ConDecl "F" [TCon "Int"]]
    , DVal "notB" [([PCon "T" []], EVar Nothing "F"), ([PWild], EVar Nothing "T")]
    , DVal "idB" [([PVar "x"], EVar Nothing "x")]
    , DClass "C" ["a"] [("m", TFun (TVar "a") (TVar "a"))]
    , DInst "C" (TCon "Int") [( "m", [([PVar "x"], EVar Nothing "x")])]
    ]

modArity :: Module
modArity =
  Module "M" Nothing []
    [ DVal "f" [([PVar "x"], EVar Nothing "x"), ([], EVar Nothing "x")]
    ]

reportResolve :: String -> [Module] -> IO ()
reportResolve tag mods = case resolveUnit mods of
  Left errs -> putStrLn (tag ++ "_REFUSED " ++ show (length errs))
  Right _ -> putStrLn (tag ++ "_RESOLVED")

cmdLowerDirect :: IO ()
cmdLowerDirect = case lowerClauses [] of
  Left _ -> putStrLn "LOWER_REFUSED"
  Right _ -> putStrLn "LOWER_ACCEPTED_UNEXPECTED"

cmdMemOpen :: FilePath -> IO ()
cmdMemOpen path = do
  bytes <- B.readFile path
  case openUnitPack bytes of
    Left _ -> putStrLn "MEM_REFUSED"
    Right _ -> putStrLn "MEM_OK_UNEXPECTED"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["lower-direct"] -> cmdLowerDirect
    ["empty-val"] -> reportResolve "EMPTY_VAL" [modEmptyVal]
    ["empty-meth"] -> reportResolve "EMPTY_METH" [modEmptyMeth]
    ["valid"] -> reportResolve "VALID" [modValid]
    ["arity"] -> reportResolve "ARITY" [modArity]
    ["mem-open", path] -> cmdMemOpen path
    _ -> putStrLn "USAGE: lower-direct|empty-val|empty-meth|valid|arity|mem-open"
"""


def _ghc() -> str | None:
    return shutil.which("ghc")


def _ensure_sdkroot(env: dict[str, str]) -> None:
    if not env.get("SDKROOT"):
        try:
            proc = subprocess.run(
                ["xcrun", "--show-sdk-path"],
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                text=True,
                timeout=60,
            )
            sdk = proc.stdout.strip()
            if sdk:
                env["SDKROOT"] = sdk
        except (OSError, subprocess.SubprocessError):
            pass


class _Probe(unittest.TestCase):
    """Compile the probe once per test class (strict flags, ``-j2``)."""

    probe: Path | None = None
    workdir: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("ghc not on PATH")
        cls.workdir = tempfile.TemporaryDirectory(prefix="hs-declscc-pkgcas-audit-")
        work = Path(cls.workdir.name)
        (work / "AuditProbe.hs").write_text(PROBE_SRC, encoding="utf-8")
        obj = work / "obj"
        obj.mkdir()
        exe = work / "probe"
        env = dict(os.environ)
        _ensure_sdkroot(env)
        proc = subprocess.run(
            [ghc, "--make", "-j2", *STRICT_FLAGS,
             "-hide-all-packages",
             "-package", "base", "-package", "bytestring", "-package", "containers",
             "-i" + str(DECLSCC), "-i" + str(MSTG),
             "AuditProbe.hs", "-odir", str(obj), "-hidir", str(obj),
             "-o", str(exe), *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])],
            cwd=work,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=600,
            env=env,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "probe failed to compile under -Wall -Werror -j2:\n"
                + proc.stdout + "\n" + proc.stderr
            )
        cls.probe = exe

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.workdir is not None:
            cls.workdir.cleanup()

    def run_probe(self, *argv: str, timeout: int = 120) -> str:
        assert self.probe is not None
        env = dict(os.environ)
        _ensure_sdkroot(env)
        proc = subprocess.run(
            [str(self.probe), *argv],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=timeout,
            env=env,
        )
        self.assertEqual(
            proc.returncode, 0,
            "probe crashed on %r: rc=%d stderr=%s" % (argv, proc.returncode, proc.stderr),
        )
        return proc.stdout.strip()


def _lint_scope():
    findings, note_stats = lint.lint_roots([MSTG, DECLSCC])
    wanted = [
        item for item in findings
        if item["path"].startswith("native-hs/mstg/PkgCas")
        or item["path"].startswith("native-hs/declscc/")
    ]
    return wanted, note_stats


class AuditScope(unittest.TestCase):
    def test_scope_files_present(self) -> None:
        """Owned scope exists: every PkgCas*.hs plus 45 declscc modules."""
        self.assertTrue(MSTG_PKG_CAS, "no PkgCas*.hs files")
        for name in (
            "PkgCasFormat.hs",
            "PkgCasHash.hs",
            "PkgCasReader.hs",
            "PkgCasWriter.hs",
            "PkgCasUnitLoader.hs",
        ):
            self.assertTrue((MSTG / name).is_file(), "missing " + name)
        self.assertEqual(len(DECLSCC_FILES), 45,
                         "declscc scope changed: %d files" % len(DECLSCC_FILES))

    def test_no_new_lint_classes(self) -> None:
        """No partial/synthetic/flags/note-linkage findings (were zero)."""
        findings, _ = _lint_scope()
        bad = [i for i in findings if i["rule"] in (
            "partial", "note-dangling", "note-duplicate",
            "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_catchall_snapshots_pinned(self) -> None:
        """Textual catch-all counts match the audited snapshots."""
        findings, _ = _lint_scope()
        decl = sum(1 for i in findings if i["rule"] == "catchall"
                   and i["path"].startswith("native-hs/declscc/"))
        mstg = sum(1 for i in findings if i["rule"] == "catchall"
                   and i["path"].startswith("native-hs/mstg/PkgCas"))
        self.assertEqual(decl, AUDITED_DECLSCC_CATCHALLS,
                         "declscc catchalls moved %d -> %d"
                         % (AUDITED_DECLSCC_CATCHALLS, decl))
        self.assertEqual(mstg, AUDITED_MSTG_CATCHALLS,
                         "mstg PkgCas catchalls moved %d -> %d"
                         % (AUDITED_MSTG_CATCHALLS, mstg))

    def test_fail_closed_contract_documented(self) -> None:
        """Fail-closed contract is documented at the definition + sites."""
        text = (DECLSCC / "SurfaceSyntax.hs").read_text(encoding="utf-8")
        self.assertIn("Empty clause lists fail closed", text)
        for path in (
            DECLSCC / "UnitSymbolResolver.hs",
            DECLSCC / "GhcParserExtractor.hs",
        ):
            self.assertIn(
                "Empty clause lists fail closed",
                path.read_text(encoding="utf-8"),
                "%s missing fail-closed marker" % path.name)


class AuditRegression(_Probe):
    def test_lower_clauses_total(self) -> None:
        """Direct ``lowerClauses []`` fails closed (was ``error``)."""
        out = self.run_probe("lower-direct")
        self.assertEqual(out, "LOWER_REFUSED", "lower [] accepted: %s" % out)

    def test_empty_value_binding_refused(self) -> None:
        """``DVal v []`` resolves Left (previously uncaught exception)."""
        out = self.run_probe("empty-val")
        self.assertTrue(out.startswith("EMPTY_VAL_REFUSED"),
                        "empty DVal not refused: %s" % out)

    def test_empty_instance_method_refused(self) -> None:
        """Instance method ``(v, [])`` resolves Left (was crash)."""
        out = self.run_probe("empty-meth")
        self.assertTrue(out.startswith("EMPTY_METH_REFUSED"),
                        "empty method not refused: %s" % out)

    def test_source_shape_pins_fix(self) -> None:
        """Total signature present; ``error`` arms gone from lowering."""
        text = (DECLSCC / "SurfaceSyntax.hs").read_text(encoding="utf-8")
        self.assertIn("lowerClauses :: [([Pat], Expr)] -> Either String Expr",
                      text, "lowerClauses not total")
        self.assertNotIn('error "lowerClauses', text,
                         "partial lowerClauses arm remains")


class AuditPositive(_Probe):
    def test_valid_module_resolves(self) -> None:
        """Real-corpus module (data + clauses + class + instance)."""
        out = self.run_probe("valid")
        self.assertEqual(out, "VALID_RESOLVED", "valid module: %s" % out)


class AuditNegative(_Probe):
    def test_mixed_arity_still_refused(self) -> None:
        """The pre-existing arity gate is intact (not weakened)."""
        out = self.run_probe("arity")
        self.assertTrue(out.startswith("ARITY_REFUSED"),
                        "arity gate weakened: %s" % out)

    def test_corrupt_packs_refused(self) -> None:
        """Truncated header and bad magic fail closed in-memory."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            cases = {
                "truncated": b"\x00" * 64,
                "bad-magic": b"X" + b"\x00" * 191,
            }
            for name, blob in cases.items():
                target = work / (name + ".pkg-cas")
                target.write_bytes(blob)
                out = self.run_probe("mem-open", str(target))
                self.assertEqual(out, "MEM_REFUSED",
                                 "%s accepted: %s" % (name, out))


if __name__ == "__main__":
    unittest.main()
