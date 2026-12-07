#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC writer/verifier fail-closed bounds (w194-07).

Hardens three owned modules (``native-hs/wasmgc/``):

* ``WasmGcBinaryWriter``: the checked entry points (``writeWasmEither``,
  ``writeWasmCompact``, ``writeWasmCompactB9``, ``writeWasmBuilderB3``)
  previously ran only ``checkConstBounds``, so any structurally invalid
  module -- dangling type/function/global/local/label index, ill-formed
  memory bound, duplicate export name, ``ref.func`` without declarative
  element cover -- returned ``Right`` and framed bytes that both our own
  verifier and ``wasmtime compile`` reject.  The gate is now
  ``checkEmitBounds`` (See Note [W194-07 checked emission verifies
  first]): const bounds first (historic ``writer:`` diagnostics
  unchanged), then ``verifyWasmModule`` re-prefixed to ``writer:``.
  ``writeWasm`` keeps the historic total behaviour.
* ``WasmGcVerifier``: ``checkSub`` already fails closed on cyclic
  supertype edges and ``checkHeapValid`` on dangling heap immediates
  inside bodies, but heap references in *declared* positions (struct
  fields, signature slots, global/import types, ``BT_Val`` block
  annotations) were never scope-checked, so a module naming an
  undefined type verified clean while ``wasmtime compile`` rejects it
  ("unknown type").  ``checkScopes`` (See Note [W194-07
  declaration-site heap scopes]) now refuses the first dangling heap
  index fail-closed; ``resolveBT`` validates ``BT_Val`` heaps.
* ``WasmGcMjsEmitter``: ``emitMjs`` interpolates import names, module
  names, and the file stem raw into the companion, so a hostile name
  (``foo-bar``, a quote, a newline, a reserved word in binding
  position) emitted companions that ``node --check`` rejects.  The new
  ``emitMjsEither`` twin (See Note [W194-07 JS identifier
  validation]) refuses such jobs fail-closed with an ``mjs:``
  diagnostic; ``emitMjs`` keeps historic output byte-identically on
  every accepted job.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact failing-first reproducers -- a ``wfTypeIdx``
  past the type table refused by the writer, a struct field naming an
  undefined heap type refused by the verifier, a dangling heap in an
  import signature and in a ``BT_Val`` annotation refused with the
  clear scope diagnostic, and hostile JSFFI names refused by
  ``emitMjsEither`` -- fail before the fix and pass after.  The cyclic
  self-loop/forward edges were already refused by ``checkSub``; their
  legs pin the existing guard (guard-presence, not a flipped bit).
* positive (+): a valid MVP module round-trips
  (``writeWasmEither`` agrees with ``writeWasm``, all four checked
  entry points agree, ``verifyWasmModule`` and ``verifyWasmGcBytes``
  accept), the valid companion from ``emitMjsEither`` agrees with
  ``emitMjs``, identifier shapes classify, and the emitted bytes pass
  the real engines (``wasmtime compile``, ``node --check``).
* negative (-): out-of-range ``i32``/``i64`` consts, zero/inverted/huge
  memories, a second memory, duplicate exports, uncovered
  ``ref.func``, bad labels, bad globals, and hostile
  binding/module/stem names are all refused with ``writer:``,
  ``verify-wasmgc:``, or ``mjs:`` diagnostics; the raw historic
  ``emitMjs`` output for a hostile name is pinned unescaped and fails
  ``node --check``, and the raw dangling bytes fail
  ``wasmtime compile``, proving the refused shapes were genuinely
  invalid.

Portability: the probe is pure Haskell built with
``ghc --make -Wall -Werror`` and run on the build JVM-free host; the
``_ghc_link_opts`` helper below still centralizes the Linux-only
``-optl-lcrypto`` flag for any leg that links CAS/OpenSSL
(``sys.platform.startswith('linux')``), and paths use ``pathlib`` so
the harness runs under ``nix develop --offline`` on both macOS and
Linux.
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

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# wasmtime 47 on this host; ``$WASMTIME`` and ``PATH`` win when
# present (mirrors the PINNED_GHC convention above).
WASMTIME_DEFAULT = (
    "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3"
    "/bin/wasmtime"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w194-07 probe: writer/verifier fail-closed bounds + MJS identifier gate.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import WasmGcAst
import WasmGcBinaryWriter
  ( writeWasm
  , writeWasmBuilderB3
  , writeWasmCompact
  , writeWasmCompactB9
  , writeWasmEither
  )
import WasmGcJsFfiAst (JsSafety (..))
import WasmGcJsFfiLower
  ( JsImportBinding (..)
  , LowerResult (..)
  , TypeLayout (..)
  )
import WasmGcMjsEmitter
  ( defaultMjsOptions
  , emitMjs
  , emitMjsEither
  , isJsIdentifierName
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

iiSig :: FuncType
iiSig = FuncType [VT_I32] [VT_I32]

iiGroup :: RecGroup
iiGroup = RecGroup [SubType True [] (CT_Func iiSig)]

emptyLayout :: TypeLayout
emptyLayout = TypeLayout [] Nothing Nothing Nothing

-- | Minimal valid module: one @(i32) -> [i32]@ function, exported.
validMod :: WasmModule
validMod =
  WasmModule
    { wmTypes = [iiGroup]
    , wmImports = []
    , wmFuncs = [WasmFunc 0 [] [I_LocalGet 0] "run"]
    , wmGlobals = []
    , wmExports = [ExpFunc "run" 0]
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    }

-- | Function type index past the type table.
danglingTypeMod :: WasmModule
danglingTypeMod = validMod {wmFuncs = [WasmFunc 7 [] [I_Nop] "run"]}

-- | Struct field naming an undefined heap type; no body touches it,
-- so only declaration-site scope checking can see it.
danglingHeapMod :: WasmModule
danglingHeapMod =
  WasmModule
    { wmTypes =
        [ RecGroup
            [ SubType
                True
                []
                (CT_Struct [FieldType False (ST_Val (VT_Ref (RefType True (HT_Var 9))))])
            ]
        , iiGroup
        ]
    , wmImports = []
    , wmFuncs = [WasmFunc 1 [] [I_I32Const 0] "run"]
    , wmGlobals = []
    , wmExports = [ExpFunc "run" 0]
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    }

-- | Import signature naming an undefined heap type.
importDanglingMod :: WasmModule
importDanglingMod =
  validMod
    { wmImports =
        [ WasmImport
            "jsffi"
            "ext"
            (FuncType [VT_Ref (RefType True (HT_Var 9))] [])
        ]
    }

-- | Block annotation naming an undefined heap type.
btValDanglingMod :: WasmModule
btValDanglingMod =
  validMod
    { wmFuncs =
        [ WasmFunc
            0
            []
            [I_Block (BT_Val (VT_Ref (RefType True (HT_Var 9)))) []]
            "run"
        ]
    }

-- | Supertype edge to itself.
cyclicSelfMod :: WasmModule
cyclicSelfMod =
  WasmModule
    { wmTypes = [RecGroup [SubType True [0] (CT_Struct [])]]
    , wmImports = []
    , wmFuncs = []
    , wmGlobals = []
    , wmExports = []
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    }

-- | Forward supertype edge (index 0 names super 1).
cyclicFwdMod :: WasmModule
cyclicFwdMod =
  WasmModule
    { wmTypes =
        [ RecGroup [SubType True [1] (CT_Struct [])]
        , RecGroup [SubType True [] (CT_Struct [])]
        ]
    , wmImports = []
    , wmFuncs = []
    , wmGlobals = []
    , wmExports = []
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    }

oobI32Mod :: WasmModule
oobI32Mod =
  validMod {wmFuncs = [WasmFunc 0 [] [I_I32Const (2 ^ (40 :: Int))] "run"]}

oobI64Mod :: WasmModule
oobI64Mod =
  validMod {wmFuncs = [WasmFunc 0 [] [I_I64Const (2 ^ (63 :: Int))] "run"]}

memZeroMod :: WasmModule
memZeroMod = validMod {wmMems = [WasmMem 0 2]}

memInvertedMod :: WasmModule
memInvertedMod = validMod {wmMems = [WasmMem 4 2]}

memHugeMod :: WasmModule
memHugeMod = validMod {wmMems = [WasmMem 1 65537]}

multiMemMod :: WasmModule
multiMemMod = validMod {wmMems = [WasmMem 1 1, WasmMem 1 1]}

dupExportMod :: WasmModule
dupExportMod =
  validMod {wmExports = [ExpFunc "run" 0, ExpFunc "run" 0]}

unlistedRefMod :: WasmModule
unlistedRefMod =
  validMod {wmFuncs = [WasmFunc 0 [] [I_RefFunc 0, I_Drop, I_I32Const 1] "run"]}

labelBadMod :: WasmModule
labelBadMod = validMod {wmFuncs = [WasmFunc 0 [] [I_Br 3] "run"]}

globalBadMod :: WasmModule
globalBadMod =
  validMod {wmGlobals = [WasmGlobal False VT_I32 [I_GlobalGet 5]]}

mkJob :: [JsImportBinding] -> LowerResult
mkJob binds = LowerResult validMod binds [] emptyLayout

validJob :: LowerResult
validJob =
  mkJob [JsImportBinding "getVal" "jsffi" "getVal" iiSig JsSafe "$1" False False]

hostileNameJob :: LowerResult
hostileNameJob =
  mkJob [JsImportBinding "foo-bar" "jsffi" "foo-bar" iiSig JsSafe "$1" False False]

hostileModuleJob :: LowerResult
hostileModuleJob =
  mkJob [JsImportBinding "getVal" "my-mod" "getVal" iiSig JsSafe "$1" False False]

refusesWith :: String -> Either String a -> Bool
refusesWith needle result = case result of
  Left err -> needle `isInfixOf` err
  Right _ -> False

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

emitProbeBytes :: IO Bool
emitProbeBytes = do
  mWasm <- lookupEnv "W194_WASM_OUT"
  mDangling <- lookupEnv "W194_WASM_DANGLING_OUT"
  mMjs <- lookupEnv "W194_MJS_OUT"
  mHostile <- lookupEnv "W194_MJS_HOSTILE_OUT"
  case (mWasm, mDangling, mMjs, mHostile) of
    (Just wasmPath, Just danglingPath, Just mjsPath, Just hostilePath) -> do
      BS.writeFile wasmPath (writeWasm validMod)
      BS.writeFile danglingPath (writeWasm danglingHeapMod)
      writeFile mjsPath (emitMjs "w194probe" defaultMjsOptions validJob)
      writeFile hostilePath (emitMjs "w194probe" defaultMjsOptions hostileNameJob)
      pure True
    _ -> pure True

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/dangling-type-idx-writer"
          (refusesWith "type index out of range" (writeWasmEither danglingTypeMod))
      , check "regression/dangling-heap-decl-verifier"
          (refusesWith "heap type index out of range" (verifyWasmModule danglingHeapMod))
      , check "regression/dangling-heap-import-verifier"
          (refusesWith "heap type index out of range" (verifyWasmModule importDanglingMod))
      , check "regression/btval-heap-scope"
          (refusesWith "heap type index out of range" (verifyWasmModule btValDanglingMod))
      , check "regression/cyclic-self-super"
          (refusesWith "must precede subtype" (verifyWasmModule cyclicSelfMod))
      , check "regression/cyclic-forward-super"
          (refusesWith "must precede subtype" (verifyWasmModule cyclicFwdMod))
      , check "regression/hostile-name-either"
          (refusesWith "mjs: import name"
            (emitMjsEither "w194probe" defaultMjsOptions hostileNameJob))
      , check "regression/hostile-module-either"
          (refusesWith "mjs: host module"
            (emitMjsEither "w194probe" defaultMjsOptions hostileModuleJob))
      , check "regression/hostile-stem-either"
          (refusesWith "mjs:"
            (emitMjsEither "a'b" defaultMjsOptions validJob))
      , check "positive/valid-writes"
          (writeWasmEither validMod == Right (writeWasm validMod))
      , check "positive/valid-verifies"
          (isRight (verifyWasmModule validMod))
      , check "positive/valid-roundtrip"
          (isRight (verifyWasmGcBytes (writeWasm validMod)))
      , check "positive/checked-agree"
          ( writeWasmCompact validMod == writeWasmEither validMod
              && writeWasmCompactB9 validMod == writeWasmEither validMod
              && writeWasmBuilderB3 validMod == writeWasmEither validMod
          )
      , check "positive/mjs-either-agrees"
          ( emitMjsEither "w194probe" defaultMjsOptions validJob
              == Right (emitMjs "w194probe" defaultMjsOptions validJob)
          )
      , check "positive/identifier-shapes"
          ( isJsIdentifierName "getVal"
              && isJsIdentifierName "$x1"
              && isJsIdentifierName "_tmp"
              && not (isJsIdentifierName "foo-bar")
              && not (isJsIdentifierName "")
              && not (isJsIdentifierName "9lives")
              && not (isJsIdentifierName "a'b")
          )
      , check "negative/oob-i32"
          ( all
              (refusesWith "writer: i32.const out of range")
              [ writeWasmEither oobI32Mod
              , writeWasmCompact oobI32Mod
              , writeWasmCompactB9 oobI32Mod
              , writeWasmBuilderB3 oobI32Mod
              ]
          )
      , check "negative/oob-i64"
          ( all
              (refusesWith "writer: i64.const out of range")
              [ writeWasmEither oobI64Mod
              , writeWasmCompact oobI64Mod
              , writeWasmCompactB9 oobI64Mod
              , writeWasmBuilderB3 oobI64Mod
              ]
          )
      , check "negative/mem-zero"
          (refusesWith "at least one page" (writeWasmEither memZeroMod))
      , check "negative/mem-inverted"
          (refusesWith "max below min" (writeWasmEither memInvertedMod))
      , check "negative/mem-huge"
          (refusesWith "exceeds 65536" (writeWasmEither memHugeMod))
      , check "negative/multi-mem"
          (refusesWith "at most one linear memory" (writeWasmEither multiMemMod))
      , check "negative/dup-export"
          (refusesWith "duplicate export name" (writeWasmEither dupExportMod))
      , check "negative/unlisted-reffunc"
          (refusesWith "declarative element" (writeWasmEither unlistedRefMod))
      , check "negative/bad-label"
          (refusesWith "unknown label" (writeWasmEither labelBadMod))
      , check "negative/bad-global"
          (refusesWith "global index out of range" (writeWasmEither globalBadMod))
      , check "negative/dangling-type-verifier"
          (refusesWith "type index out of range" (verifyWasmModule danglingTypeMod))
      , check "negative/hostile-name-unescaped"
          ("foo-bar:" `isInfixOf` emitMjs "w194probe" defaultMjsOptions hostileNameJob)
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "positive/bytes-emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w194-07 writer/verifier bounds"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/dangling-type-idx-writer",
    "PASS regression/dangling-heap-decl-verifier",
    "PASS regression/dangling-heap-import-verifier",
    "PASS regression/btval-heap-scope",
    "PASS regression/cyclic-self-super",
    "PASS regression/cyclic-forward-super",
    "PASS regression/hostile-name-either",
    "PASS regression/hostile-module-either",
    "PASS regression/hostile-stem-either",
)

POSITIVE_LINES = (
    "PASS positive/valid-writes",
    "PASS positive/valid-verifies",
    "PASS positive/valid-roundtrip",
    "PASS positive/checked-agree",
    "PASS positive/mjs-either-agrees",
    "PASS positive/identifier-shapes",
    "PASS positive/bytes-emit-ok",
)

NEGATIVE_LINES = (
    "PASS negative/oob-i32",
    "PASS negative/oob-i64",
    "PASS negative/mem-zero",
    "PASS negative/mem-inverted",
    "PASS negative/mem-huge",
    "PASS negative/multi-mem",
    "PASS negative/dup-export",
    "PASS negative/unlisted-reffunc",
    "PASS negative/bad-label",
    "PASS negative/bad-global",
    "PASS negative/dangling-type-verifier",
    "PASS negative/hostile-name-unescaped",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _wasmtime() -> str | None:
    """Resolve wasmtime 47, or None (the wasmtime legs skip)."""
    candidates = [os.environ.get("WASMTIME"), shutil.which("wasmtime"),
                  WASMTIME_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _node() -> str | None:
    """Resolve node, or None (the node legs skip)."""
    found = shutil.which("node")
    if found:
        return found
    return None


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    This probe links only base/bytestring/containers, so the flag is
    unused here, but every ``tests/foundation`` harness centralizes it
    so Linux (``sys.platform.startswith('linux')``) legs never drop it.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    return env


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the w194-07 probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW194Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         *_ghc_link_opts(),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        env=_env(),
    )
    if build.returncode != 0:
        return build, build
    env = _env()
    env["W194_WASM_OUT"] = str(tmp / "w194-probe.wasm")
    env["W194_WASM_DANGLING_OUT"] = str(tmp / "w194-dangling.wasm")
    env["W194_MJS_OUT"] = str(tmp / "w194probe.mjs")
    env["W194_MJS_HOSTILE_OUT"] = str(tmp / "w194probe-hostile.mjs")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return build, run


class MbW194Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.wasm_path = tmp / "w194-probe.wasm"
        cls.dangling_path = tmp / "w194-dangling.wasm"
        cls.mjs_path = tmp / "w194probe.mjs"
        cls.hostile_path = tmp / "w194probe-hostile.mjs"

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact failing-first shapes ------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited slice not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- emitted bytes validate under the real engines ---------------

    def test_bytes_emitted(self) -> None:
        for path in (self.wasm_path, self.dangling_path, self.mjs_path,
                     self.hostile_path):
            with self.subTest(path=path.name):
                self.assertTrue(path.is_file(), msg=f"{path} missing")

    def test_wasmtime_compiles_valid_module(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(self.wasm_path.is_file())
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the valid module:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    def test_wasmtime_rejects_dangling_module(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(self.dangling_path.is_file())
        out = self.dangling_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.dangling_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertNotEqual(
            run.returncode, 0,
            msg="wasmtime compile accepted the dangling-heap module")

    def test_node_checks_valid_companion(self) -> None:
        node = _node()
        if node is None:
            self.skipTest("no node available (PATH)")
        self.assertTrue(self.mjs_path.is_file())
        run = subprocess.run(
            [node, "--check", str(self.mjs_path)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="node --check rejected the valid companion:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    def test_node_rejects_hostile_companion(self) -> None:
        node = _node()
        if node is None:
            self.skipTest("no node available (PATH)")
        self.assertTrue(self.hostile_path.is_file())
        run = subprocess.run(
            [node, "--check", str(self.hostile_path)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(
            run.returncode, 0,
            msg="node --check accepted the hostile-name companion")

    # -- portability guards -------------------------------------------

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


if __name__ == "__main__":
    unittest.main(verbosity=2)


