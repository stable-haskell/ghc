#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 227 ghcd DAP/MCP totality audit (Goal 0037).

Owned ``native-hs/ghcd/`` modules: ``DapRuntimeGate``,
``DapRuntimeGateCheck``, ``GhcdDapEngine``, ``GhcdDapSteppingCheck``,
``GhcdLspCheck``, ``GhcdLspPositionCheck``, ``GhcdMcpCore``,
``GhcdMcpEpoch``, ``GhcdMcpHs``, ``GhcdMcpJsonRpc`` and ``GhcdMcpCheck``
(unified-ghc-single-binary / INV-QUAL-004).

Audit outcome: the four folding modules (``GhcdMcpCore``,
``GhcdMcpEpoch``, ``GhcdMcpHs`` and ``GhcdMcpCheck``) fold strictly
through qualified ``Data.List.foldl'`` behind
``import qualified Data.List (foldl')`` (portable on GHC 9.8.4, whose
``Prelude`` lacks ``foldl'``, and GHC 9.14); ``GhcdDapEngine`` folds
strictly through qualified ``Data.ByteString.foldl'``; the remaining
six modules fold nothing. All real partial Prelude calls
(``head``/``tail``/``init``/``last``/``fromJust``/``!!``/``read``) and
``error``/``undefined`` are absent from real code -- the surviving
tokens live inside string literals, ``--`` comments or ``Note``
prose only. ``GhcdMcpHs`` additionally carries a 9.8/9.14 CPP
compatibility layer (``getHasLoc`` shim, ``HsUnboundVar`` hole arm,
9.8 ``HsLam``/``HsLamCase``/``HsLet``/``HsAppType``/``HsPar``/
``HsOverLabel`` shapes, ``HsRecSel``/``ApplicativeStmt`` arms,
``SpecSigE``/``HsEmbTy``/``HsForAll``/``HsQual``/``HsFunArr`` guards,
``NonEmpty``-vs-list ``GRHSs``/``MultiIf`` handling) mirroring the
thresholds of Note [GHC version compatibility] in
``GhcParserExtractor``.

INV-QUAL-007 triad mapping:

* regression: no bare ``foldl'`` token outside import lines, no lazy
  ``foldl``, every strict fold qualified (``Data.List.foldl'`` in the
  four fold modules, ``B.foldl'`` in the engine), no partial Prelude
  calls, no ``error``/``undefined``, a failing-first control (bare
  ``foldl'`` does NOT build on GHC 9.8.4, whose Prelude predates its
  export), the exact fail-closed refusal strings, the 9.8 CPP shim
  pins, and zero ``.hi``/``.o`` artefacts under ``native-hs/``.
* positive (+): the probe builds strict-clean and runs green on both
  toolchains -- core sig parse/check/eval, H_sig determinism, pure
  edit acceptance, edit clamping, resident epoch validation, and the
  empty-session DAP ``threads`` query.
* negative (-): the probe refuses garbage expressions, unknown decls,
  arity mismatches, impure edits, stale/unknown epoch tokens,
  bad frame sizes and unknown DAP threads fail-closed; the strict
  builds reject the bare-foldl control.

The gate compiles all eleven modules with ``ghc --make -fno-code``
under the strict flag set on BOTH GHC 9.8.4 and GHC 9.14 (one
invocation per file, since five owned modules are ``module Main``),
then builds and runs an 18-leg probe binary per toolchain (object
files stay in a ``tempfile.TemporaryDirectory()`` via
``-outputdir``/``-hidir``/``-odir`` so the tree keeps zero build
artefacts; a ``gcc`` symlink shim covers GHC's preprocessor and
assembler where ``nix develop`` ships only ``cc``). Toolchains resolve
from ``PATH`` (``ghc-9.8.4``/``ghc-9.14.1``/``ghc-9.14``/``ghc``),
``~/.ghcup/bin`` (every ``is_file()`` probe guarded with
``try ... except OSError``) and the ``PINNED_GHC`` ``/nix/store``
path from the root ``Makefile``. When a toolchain family is absent
its legs skip loudly; source-scan legs always run.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

OWNED = [
    "DapRuntimeGate.hs",
    "DapRuntimeGateCheck.hs",
    "GhcdDapEngine.hs",
    "GhcdDapSteppingCheck.hs",
    "GhcdLspCheck.hs",
    "GhcdLspPositionCheck.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GhcdMcpHs.hs",
    "GhcdMcpJsonRpc.hs",
    "GhcdMcpCheck.hs",
]

SLICE_FILES = [GHCD / name for name in OWNED]

MODULES = {
    "DapRuntimeGate.hs": "DapRuntimeGate",
    "DapRuntimeGateCheck.hs": "Main",
    "GhcdDapEngine.hs": "GhcdDapEngine",
    "GhcdDapSteppingCheck.hs": "Main",
    "GhcdLspCheck.hs": "Main",
    "GhcdLspPositionCheck.hs": "Main",
    "GhcdMcpCore.hs": "GhcdMcpCore",
    "GhcdMcpEpoch.hs": "GhcdMcpEpoch",
    "GhcdMcpHs.hs": "GhcdMcpHs",
    "GhcdMcpJsonRpc.hs": "GhcdMcpJsonRpc",
    "GhcdMcpCheck.hs": "Main",
}

# Modules whose only folds go through qualified Data.List.foldl'.
FOLD_MODULES = [
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GhcdMcpHs.hs",
    "GhcdMcpCheck.hs",
]

# GhcdDapEngine folds strictly through qualified Data.ByteString.foldl'.
ENGINE = "GhcdDapEngine.hs"

# Owned modules with no code-level fold at all.
NOFOLD_MODULES = [name for name in OWNED if name not in FOLD_MODULES and name != ENGINE]

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

STRICT_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "time",
    "-package", "ghc",
    "-package", "ghc-boot",
]

SLICE_INCLUDES = [
    "native-hs/ghcd",
    "native-hs/declscc",
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/codegen",
]

# A bare foldl' token: not preceded by a qualifier dot, a word
# character, or a quote (which would make it Data.List.foldl' /
# B.foldl', a comment mention, or a string fragment). Import lines are
# dropped before scanning so the qualifying import itself is not
# flagged.
BARE_FOLDL = re.compile(r"(?<![\w.'])foldl'")

# A lazy foldl token (foldl not followed by a prime).
LAZY_FOLDL = re.compile(r"(?<![\w.'])foldl(?![\w'])")

# Partial Prelude tokens (word-shaped; reads/readFile/readIORef/
# readMVar never match the trailing-boundary form).
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

CRASH = re.compile(r"(?<![\w'])error\b|(?<![\w'])undefined\b")

EXPECTED_LEGS = 18


def strip_noise(src: str, drop_imports: bool = False) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        if drop_imports and re.match(r"\s*import\b", line):
            continue
        out.append(line)
    return "\n".join(out)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _ghcup_bin(name: str) -> str | None:
    """Resolve a ghcup binary; sandbox-safe (OSError-guarded)."""
    try:
        cand = Path.home() / ".ghcup" / "bin" / name
        if cand.is_file():
            return str(cand)
    except OSError:
        return None
    return None


def _pinned_ghc() -> str | None:
    # PINNED_GHC is a $(or $(wildcard ...), ...) expression: pull the
    # literal /nix/store/.../bin/ghc paths out of it instead.
    try:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
    except OSError:
        return None
    for match in re.finditer(r"/nix/store/[A-Za-z0-9._-]+/bin/ghc", text):
        try:
            if Path(match.group(0)).is_file():
                return match.group(0)
        except OSError:
            continue
    return None


def _candidate_ghcs() -> list[str]:
    seen: list[str] = []
    for name in ("ghc-9.8.4", "ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if found and found not in seen:
            seen.append(found)
        gb = _ghcup_bin(name)
        if gb and gb not in seen:
            seen.append(gb)
    pinned = _pinned_ghc()
    if pinned and pinned not in seen:
        seen.append(pinned)
    return seen


def _ghc_family(ghc: str) -> str:
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "unknown"
    out = proc.stdout + proc.stderr
    if "9.8.4" in out:
        return "9.8"
    if "9.14" in out:
        return "9.14"
    return "unknown"


def _resolve_toolchains() -> dict[str, str]:
    """Map toolchain family ('9.8' / '9.14') to its ghc binary."""
    out: dict[str, str] = {}
    for path in _candidate_ghcs():
        family = _ghc_family(path)
        if family in ("9.8", "9.14"):
            out.setdefault(family, path)
    return out


def _include_flags() -> list[str]:
    found = []
    for entry in SLICE_INCLUDES:
        path = ROOT / entry
        try:
            if path.is_dir():
                found.append("-i" + str(path))
        except OSError:
            continue
    return found


PROBE_HS = r"""module Main (main) where

import Control.Concurrent.MVar (readMVar)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GhcdDapEngine
import GhcdDapJson (Json (..))
import GhcdMcpCore
import GhcdMcpEpoch

type Tally = (Int, Int)

bump :: Tally -> Bool -> Tally
bump (p, f) ok = if ok then (p + 1, f) else (p, f + 1)

check :: String -> Bool -> Tally -> IO Tally
check name ok tally = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return (bump tally ok)

incBodies :: Map.Map String ([String], Expr)
incBodies = Map.fromList [("inc", (["x"], Add (Var "x") (Lit 1)))]

main :: IO ()
main = do
  t00 <- check "positive-core-sig-parse"
    (parseSig "Int -> Int" == TFun TInt TInt) (0, 0)
  t01 <- check "positive-core-check-lit"
    (checkExpr Map.empty (Lit 1) TInt == Right ()) t00
  t02 <- check "positive-core-eval-inc"
    (case evalDecl incBodies "inc" [41] of
      Right (v, s) -> v == 42 && s > 0
      Left _ -> False) t01
  t03 <- check "positive-core-hsig-deterministic"
    (hsigOf "Int -> Int" [] == hsigOf "Int -> Int" []) t02
  t04 <- check "positive-epoch-pure-edit"
    (checkEditPure "(+ x 1)" 3 == Right ()) t03
  t05 <- check "positive-epoch-apply-clamp"
    (applyEditsToFile (WorkspaceFile "F" ["a", "b"])
        [TextEdit "F" 100 200 ["z"]]
      == WorkspaceFile "F" ["a", "b", "z"]) t04
  store <- newStore
  _ <- baseEpoch store [] []
  st <- readMVar store
  t06 <- check "positive-epoch-validate-resident"
    (case validateEpochToken st 0 of
      Right ep -> epId ep == 0
      Left _ -> False) t05
  t07 <- check "positive-dap-empty-threads"
    (snd (dispatch emptySession ReqThreads)
      == RespOk (JObj [("threads", JArr [])])) t06
  t08 <- check "negative-core-garbage-refuses"
    (isLeft (parseExpr "(+ 1")) t07
  t09 <- check "negative-core-eval-unknown"
    (isLeft (evalDecl Map.empty "nope" [])) t08
  t10 <- check "negative-core-arity"
    (isLeft (checkDecl Map.empty ["x"] (Lit 1) TInt)) t09
  t11 <- check "negative-epoch-impure"
    (case checkEditPure "readFile x" 1 of
      Left rej -> "CatFileIO" `isInfixOf` show rej
        && "readFile" `isInfixOf` show rej
      Right () -> False) t10
  t12 <- check "negative-epoch-stale"
    (validateEpochToken st 9999 == Left (EpochTokenUnknown 9999)) t11
  t13 <- check "negative-epoch-frame"
    (isLeft (checkFrameBytes (-1))
      && isLeft (checkFrameBytes (maxMcpFrameBytes + 1))
      && checkFrameBytes 0 == Right ()) t12
  t14 <- check "negative-dap-unknown-thread"
    (dispatch emptySession (ReqStackTrace 99)
      == (emptySession, RespError "unknown thread 99")) t13
  t15 <- check "regression-stepback-empty"
    (snd (dispatch emptySession ReqStepBack)
      == RespError "empty journal: nothing to step back to") t14
  t16 <- check "regression-hsig-fixity-sensitive"
    (hsigOf "Int" [] /= hsigOf "Int" ["(+)"]) t15
  w <- storeDiskWrites store
  t17 <- check "regression-epoch-disk-zero" (w == 0) t16
  let (p, f) = t17
  putStrLn ("probe passed " ++ show p ++ " failed " ++ show f)
  putStrLn ("unified-w227-probe: " ++ show p ++ "/" ++ show (p + f) ++ " legs green")
  if f == 0 then return () else exitFailure
"""

BARE_CONTROL_HS = r"""module BareFoldlControl where

badSum :: [Int] -> Int
badSum = foldl' (+) 0
"""


def _gcc_shim_env(tmp: Path) -> dict[str, str]:
    """Expose a `gcc` on PATH for GHC's preprocessor/assembler.

    ``nix develop`` ships ``cc``/``clang`` but no ``gcc`` binary, which
    ghcup and nix GHCs require for CPP (``GhcdMcpHs``) and for linking
    the probe. A ``gcc`` symlink to the resolved C compiler is placed
    in the build tempdir (argv-based, no shell).
    """
    env = dict(os.environ)
    cc = shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if cc is None:
        for cand in ("/usr/bin/gcc", "/usr/bin/cc"):
            try:
                if Path(cand).is_file():
                    cc = cand
                    break
            except OSError:
                continue
    if cc is None:
        return env
    bindir = tmp / "gcc-bin"
    try:
        bindir.mkdir(parents=True, exist_ok=True)
        link = bindir / "gcc"
        if not link.exists():
            os.symlink(cc, link)
        env["PATH"] = str(bindir) + os.pathsep + env.get("PATH", "")
    except OSError:
        pass
    return env


def _build_strict(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    # One invocation per owned file: five of the eleven modules are
    # `module Main`, which cannot share a single `ghc --make` target
    # list. Object dirs stay inside the caller's TemporaryDirectory.
    env = _gcc_shim_env(tmp)
    logs: list[str] = []
    code = 0
    args: list[str] = []
    for path in SLICE_FILES:
        objdir = tmp / ("obj-" + path.stem)
        objdir.mkdir(parents=True, exist_ok=True)
        args = (
            [ghc, "--make", "-fno-code"] + STRICT_FLAGS + STRICT_PACKAGES
            + _include_flags()
            + [str(path)]
            + ["-outputdir", str(objdir),
               "-hidir", str(objdir), "-odir", str(objdir)]
        )
        proc = subprocess.run(
            args, capture_output=True, text=True, timeout=900,
            cwd=str(ROOT), env=env,
        )
        logs.append(proc.stdout + proc.stderr)
        if proc.returncode != 0:
            code = proc.returncode
    return subprocess.CompletedProcess(
        args=args, returncode=code, stdout="\n".join(logs), stderr="")


def _build_bare_control(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    src = tmp / "BareFoldlControl.hs"
    src.write_text(BARE_CONTROL_HS, encoding="utf-8")
    objdir = tmp / "obj-control"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code"] + STRICT_FLAGS + STRICT_PACKAGES
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir)],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        env=_gcc_shim_env(tmp),
    )


def _build_probe(ghc: str, tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W227Probe.hs"
    src.write_text(PROBE_HS, encoding="utf-8")
    binary = bindir / "w227-probe"
    env = _gcc_shim_env(tmp)
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + STRICT_PACKAGES
        + _include_flags()
        + [str(src), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir),
           "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT), env=env,
    )
    if build.returncode != 0 or not binary.exists():
        combined = build.stdout + build.stderr
        finished = subprocess.CompletedProcess(
            args=build.args, returncode=build.returncode,
            stdout=combined, stderr="")
        return finished, None
    run = subprocess.run(
        [str(binary)],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """All eleven audited modules exist at their owned paths."""
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for name, mod in MODULES.items():
            text = (GHCD / name).read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + name)
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + name)


class RegressionPins(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        """No bare foldl' token: strict folds stay qualified on 9.8.4+9.14."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"),
                                drop_imports=True)
            self.assertEqual(
                BARE_FOLDL.findall(clean), [],
                "bare foldl' in " + path.name)

    def test_zero_lazy_foldl(self) -> None:
        """No lazy foldl token anywhere in the eleven modules."""
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"),
                                drop_imports=True)
            self.assertEqual(
                LAZY_FOLDL.findall(clean), [],
                "lazy foldl in " + path.name)

    def test_qualified_foldl_prime_spelling(self) -> None:
        """Folding modules import it qualified; the rest fold nothing."""
        for name in FOLD_MODULES:
            text = (GHCD / name).read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')",
                          text,
                          "missing qualified import: " + name)
            code = strip_noise(text, drop_imports=True)
            self.assertGreater(len(re.findall(r"Data\.List\.foldl'", code)), 0,
                               "unused qualified import: " + name)
        for name in NOFOLD_MODULES:
            code = strip_noise((GHCD / name).read_text(encoding="utf-8"),
                               drop_imports=True)
            self.assertEqual(re.findall(r"foldl", code), [],
                             "unexpected fold in " + name)

    def test_engine_folds_through_bytestring(self) -> None:
        """GhcdDapEngine folds strictly via qualified B.foldl' only."""
        code = strip_noise(
            (GHCD / ENGINE).read_text(encoding="utf-8"), drop_imports=True)
        self.assertGreater(len(re.findall(r"B\.foldl'", code)), 0,
                           "engine strict fold missing")
        self.assertEqual(re.findall(r"Data\.List\.foldl'", code), [],
                         "engine must not use Data.List.foldl'")

    def test_zero_partial_prelude(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + path.name)

    def test_zero_error_undefined(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                CRASH.findall(clean), [],
                "crash call in " + path.name)

    def test_fail_closed_refusal_strings_present(self) -> None:
        """Every corrupt/empty-input refusal carries its reason verbatim."""
        needles = {
            "DapRuntimeGate.hs": (
                "paused thread ",
                "bad breakpoint line ",
                "missing source",
            ),
            "GhcdDapEngine.hs": (
                "unknown thread ",
                "empty journal: nothing to step back to",
                "missing source",
                "bad breakpoint line ",
            ),
            "GhcdMcpCore.hs": (
                "type mismatch",
                "unbound variable",
                "unknown function",
            ),
            "GhcdMcpEpoch.hs": (
                "stale epoch ",
                "unknown epoch ",
                "oversized frame ",
            ),
            "GhcdMcpHs.hs": (
                "reserved sentinel",
                "hole span outside source text",
            ),
            "GhcdMcpJsonRpc.hs": (
                "method not found",
                "invalid request",
            ),
        }
        for name, wants in needles.items():
            text = (GHCD / name).read_text(encoding="utf-8")
            for needle in wants:
                self.assertIn(needle, text,
                              "refusal reason missing in " + name
                              + ": " + needle)

    def test_ghcdmcphs_98_compat_pins_present(self) -> None:
        """The 9.8 CPP compatibility layer stays pinned in GhcdMcpHs."""
        text = (GHCD / "GhcdMcpHs.hs").read_text(encoding="utf-8")
        for pin in (
            "{-# LANGUAGE CPP #-}",
            "import GHC.Parser.Annotation (getHasLoc)",
            "H.HsUnboundVar _ext _name",
            "H.HsRecSel _ext _fld",
            "H.ApplicativeStmt{}",
            "H.SpecSigE _ext _n _t _i",
            "H.locA . getLoc",
        ):
            self.assertIn(pin, text, "9.8 compat pin missing: " + pin)

    def test_bare_foldl_refused_on_ghc98(self) -> None:
        """Failing-first control: bare foldl' must NOT build on GHC 9.8.4.

        Prelude predates the foldl' export there, so the qualified
        spelling the audit mandates is load-bearing on that toolchain
        (on 9.14 the same spelling is a uniformity convention enforced
        by the source scan above).
        """
        toolchains = _resolve_toolchains()
        ghc = toolchains.get("9.8")
        if ghc is None:
            self.skipTest("no GHC 9.8.4 on PATH: bare-foldl control deferred")
        with tempfile.TemporaryDirectory(prefix="w227-bare-control-") as raw:
            assert ghc is not None
            proc = _build_bare_control(ghc, Path(raw))
        log = (proc.stdout + proc.stderr)[-4000:]
        self.assertNotEqual(proc.returncode, 0,
                            "bare foldl' unexpectedly built on 9.8.4")
        self.assertIn("not in scope", log,
                      "unexpected control failure mode on 9.8.4")


class StrictCompile(unittest.TestCase):
    def _check_family(self, family: str) -> None:
        toolchains = _resolve_toolchains()
        ghc = toolchains.get(family)
        if ghc is None:
            self.skipTest("no GHC " + family + " on PATH: strict leg deferred")
        with tempfile.TemporaryDirectory(prefix="w227-strict-") as raw:
            assert ghc is not None
            proc = _build_strict(ghc, Path(raw))
        log = (proc.stdout + proc.stderr)
        self.assertEqual(proc.returncode, 0,
                         "strict -fno-code build failed on GHC "
                         + family + ":\n" + log[-6000:])
        for name, mod in MODULES.items():
            if mod == "Main":
                continue
            self.assertIn("Compiling " + mod, log,
                          "owned module not compiled on GHC " + family
                          + ": " + name)
        self.assertGreaterEqual(log.count("Compiling Main"), 5,
                                "check mains not all compiled on GHC " + family)

    def test_strict_compile_98(self) -> None:
        self._check_family("9.8")

    def test_strict_compile_914(self) -> None:
        self._check_family("9.14")


POSITIVE_LEGS = (
    "positive-core-sig-parse",
    "positive-core-check-lit",
    "positive-core-eval-inc",
    "positive-core-hsig-deterministic",
    "positive-epoch-pure-edit",
    "positive-epoch-apply-clamp",
    "positive-epoch-validate-resident",
    "positive-dap-empty-threads",
)

NEGATIVE_LEGS = (
    "negative-core-garbage-refuses",
    "negative-core-eval-unknown",
    "negative-core-arity",
    "negative-epoch-impure",
    "negative-epoch-stale",
    "negative-epoch-frame",
    "negative-dap-unknown-thread",
)

REGRESSION_LEGS = (
    "regression-stepback-empty",
    "regression-hsig-fixity-sensitive",
    "regression-epoch-disk-zero",
)


class ProbeLive(unittest.TestCase):
    results: dict[str, tuple[str, int, bool, str]] = {}

    @classmethod
    def setUpClass(cls) -> None:
        toolchains = _resolve_toolchains()
        if "9.8" not in toolchains or "9.14" not in toolchains:
            raise unittest.SkipTest(
                "needs both GHC 9.8.4 and GHC 9.14 on PATH: probe deferred")
        cls._tmpdirs: list[tempfile.TemporaryDirectory[str]] = []
        cls.results = {}
        for family in ("9.8", "9.14"):
            tmp = tempfile.TemporaryDirectory(prefix="w227-probe-")
            cls._tmpdirs.append(tmp)
            finished, binary = _build_probe(toolchains[family], Path(tmp.name))
            cls.results[family] = (
                finished.stdout, finished.returncode,
                binary is not None,
                "" if binary is not None else finished.stdout[-6000:])

    @classmethod
    def tearDownClass(cls) -> None:
        for tmp in getattr(cls, "_tmpdirs", []):
            tmp.cleanup()

    def test_probe_builds_strict_clean(self) -> None:
        for family, (_, _, built, log) in self.results.items():
            self.assertTrue(
                built,
                "probe failed to build on GHC " + family + ":\n" + log)

    def test_probe_runs_green(self) -> None:
        for family, (output, returncode, _, _) in self.results.items():
            self.assertEqual(returncode, 0,
                             "probe failed on GHC " + family + ":\n" + output)

    def test_probe_leg_count(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            self.assertIn(
                "unified-w227-probe: %d/%d legs green" % (EXPECTED_LEGS, EXPECTED_LEGS),
                output, "tally missing on GHC " + family)

    def test_positive_legs_green(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            for leg in POSITIVE_LEGS:
                self.assertIn("ok - " + leg, output,
                              "positive leg missing on GHC " + family
                              + ": " + leg)

    def test_negative_legs_green(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            for leg in NEGATIVE_LEGS:
                self.assertIn("ok - " + leg, output,
                              "negative leg missing on GHC " + family
                              + ": " + leg)

    def test_regression_legs_green(self) -> None:
        for family, (output, _, _, _) in self.results.items():
            for leg in REGRESSION_LEGS:
                self.assertIn("ok - " + leg, output,
                              "regression leg missing on GHC " + family
                              + ": " + leg)


class HarnessPortability(unittest.TestCase):
    def test_ghcs_resolved_from_path(self) -> None:
        """The harness resolves toolchains via shutil.which (plus ghcup)."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc-9.8.4")', text)
        self.assertIn('shutil.which("ghc-9.14.1")', text)

    def test_ghcup_guarded_by_oserror(self) -> None:
        """Every .ghcup is_file() probe is OSError-guarded."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('".ghcup"', text)
        self.assertIn("except OSError", text)

    def test_outputdir_inside_tempdir(self) -> None:
        """Object files stay in a TemporaryDirectory via outputdir/hidir/odir."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-outputdir"', text)
        self.assertIn('"-hidir"', text)
        self.assertIn('"-odir"', text)
        self.assertIn("tempfile.TemporaryDirectory", text)

    def test_strict_flag_set_pinned(self) -> None:
        """The strict 9.8.4/9.14 flag set is pinned in this file."""
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in ('"-Wall"', '"-Werror"', '"-Wcompat"',
                     '"-Wincomplete-uni-patterns"',
                     '"-Wincomplete-record-updates"',
                     '"-Widentities"', '"-Wredundant-constraints"'):
            self.assertIn(flag, text, "strict flag missing: " + flag)

    def test_no_python_in_toolchain_probes(self) -> None:
        """Toolchain resolution is argv-based subprocesses, not shell."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertNotIn("shell" + "=True", text)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
