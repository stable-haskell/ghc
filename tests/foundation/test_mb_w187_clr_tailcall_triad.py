#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR tail-call / PE-CLI verification (w187).

Hardens ``native-hs/clr/JstgToCil.hs``, ``native-hs/clr/CilDllWriter.hs``
and ``native-hs/clr/PeCliVerifier.hs``:

* a ``tail.`` prefix is refused inside protected (try/catch) contexts
  and on return-type mismatch: lowering clears ``leTail`` while lowering
  the protected sub-actions of ``catch#``, ``catchRetry#``/``catchSTM#``,
  ``maskAsyncExceptions#``/``maskUninterruptible#`` and ``atomically#``
  (their results flow into pop/handler dispatch, never directly to
  ``ret``), the new ``checkTailContextB7`` gate refuses non-call
  callees, non-terminal prefixes and mismatched returns, and the writer
  refuses the same shapes instead of emitting unverifiable IL;
* the verifier requires a ``tail.`` call to be immediately followed by
  ``ret`` and to sit outside every EH try/handler range
  (``checkTailCallRanges``, threaded through fat-body decode);
* truncated PE/CLI headers are rejected: the 72-byte CLI header and the
  metadata range must lie fully inside one section's raw data
  (``checkRangeInRaw``), instead of being misparsed past the section end.

Triad layout (INV-QUAL-007), verified against ``PeCliVerifier``:

* regression: the exact previously-accepted unsound shapes (tail prefix
  on a non-call, mismatched tail return, ``tail.`` call not followed by
  ``ret``, ``tail.`` inside a protected range, CLI header straddling its
  section's raw end) now fail closed;
* positive (+): terminal matched tail calls still lower, optimize and
  round-trip through ``writeDll``/``verifyDll``; tail-free and
  out-of-range bodies still pass the range gate;
* negative (-): empty/truncated inputs, truncated and straddling CLI
  headers, non-call/non-terminal/handler-embedded/mismatched tail
  shapes, and Tier7 gate mismatches refuse closed.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc")


def _find_ghc() -> str | None:
    # Prefer the pinned 9.14 oracle over the dev-shell PATH compiler:
    # PATH carries the ghc-9.8.4 bootstrap, which cannot build the
    # JstgToCil closure (pre-existing, non-owned
    # GhcClrRtsGen.hs uses unqualified 'foldl'' without a Data.List
    # import, a hard error on base-4.19). The oracle builds every
    # probe in this triad.
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = _find_ghc()

REGRESSION_LABELS = [
    "REGRESSION-TAIL-NONCALL",
    "REGRESSION-TAIL-RETMISMATCH",
    "REGRESSION-TAIL-NEEDS-RET",
    "REGRESSION-TAIL-PROTECTED",
    "REGRESSION-CLI-STRADDLE",
]

POSITIVE_LABELS = [
    "POSITIVE-TAIL-TERMINAL",
    "POSITIVE-RANGES-CLEAN",
    "POSITIVE-TAIL-DLL",
]

NEGATIVE_LABELS = [
    "NEGATIVE-EMPTY",
    "NEGATIVE-TRUNCATED-DOS",
    "NEGATIVE-TRUNCATED-CLI",
    "NEGATIVE-TAIL-NONCALL-CTX",
    "NEGATIVE-TAIL-NONTERMINAL",
    "NEGATIVE-TAIL-IN-HANDLER",
    "NEGATIVE-TAIL-GATE-MISMATCH",
]


def probe_source() -> str:
    return PROBE


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w187 CLR tail-call / PE-CLI verification triad probe: invalid
-- tail-prefix contexts are refused, and truncated PE/CLI headers are
-- rejected (see Note [Tail call protected contexts] in 'JstgToCil').
module Main (main) where

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import JstgToCil
  ( checkTailContextB7
  , checkTailPrefixB7
  , optMethodTier7B3
  )
import PeCliVerifier
  ( DecodedInstr (..)
  , OpEffect (..)
  , checkTailCallRanges
  , verifyDll
  )
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

refuseWith :: String -> Either String a -> String -> IO Bool
refuseWith label res frag = case res of
  Right _ -> do
    hPutStrLn stderr (label ++ " unexpectedly succeeded")
    check label False
  Left why
    | frag `isInfixOf` why -> check label True
    | otherwise -> do
        hPutStrLn stderr (label ++ " misrefused: " ++ why)
        check label False

tref :: CilTypeRef
tref = CilTypeRef Nothing "W187" "T"

mkMethod :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
mkMethod name ret params body = CilMethod
  { metName = name
  , metReturn = ret
  , metParams = params
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = body
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

mkAsm :: String -> [CilMethod] -> CilAssembly
mkAsm name ms = CilAssembly
  { caName = name
  , caVersion = version0000
  , caTypes =
      [ CilTypeDef
          { tdNamespace = "W187"
          , tdName = "T"
          , tdPublic = True
          , tdSealed = False
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods = ms
          }
      ]
  , caEntryPoint = Nothing
  }

dupSite :: CallSite
dupSite = CallSite tref "dup" False [] TInt32 [TInt32]

dupMethod :: CilMethod
dupMethod = mkMethod "dup" TInt32 [("x", TInt32)] [ILdArg 0, IRet]

ctorSite :: CallSite
ctorSite = CallSite tref ".ctor" True [] TVoid [TInt32]

mismatchAsm :: CilAssembly
mismatchAsm = mkAsm "W187Mismatch"
  [ dupMethod
  , mkMethod "f" TObject [] [ILdcI4 1, ITail (ICall dupSite), IRet]
  ]

goodAsm :: CilAssembly
goodAsm = mkAsm "W187Good"
  [ dupMethod
  , mkMethod "fwd" TInt32 [("x", TInt32)]
      [ILdArg 0, ITail (ICall dupSite), IRet]
  ]

tailAt, callAt, nopAt, retAt :: Int -> DecodedInstr
tailAt o = DecodedInstr o "tail." 2 Nothing [] True (EffFixed 0 0)
callAt o = DecodedInstr o "call" 5 (Just 0x0A000001) [] True EffCall
nopAt o = DecodedInstr o "nop" 1 Nothing [] True (EffFixed 0 0)
retAt o = DecodedInstr o "ret" 1 Nothing [] False EffRet

-- Regression: the writer refuses a terminal tail prefix on a non-call
-- (previously encoded without complaint).
regTailNonCall :: IO Bool
regTailNonCall = refuseWith "REGRESSION-TAIL-NONCALL"
  (writeDll (mkAsm "W187NonCall"
    [mkMethod "f" TInt32 [] [ILdcI4 1, ILdcI4 2, ITail IAdd, IRet]]))
  "tail prefix on non-call"

-- Regression: a tail call whose return mismatches the method return is
-- refused by the writer and by the Tier7 context gate (previously both
-- accepted it).
regTailRetMismatch :: IO Bool
regTailRetMismatch = do
  a <- refuseWith "REGRESSION-TAIL-RETMISMATCH/writer"
    (writeDll mismatchAsm)
    "tail call return type mismatch"
  b <- refuseWith "REGRESSION-TAIL-RETMISMATCH/context"
    (checkTailContextB7 TObject [ILdcI4 1, ITail (ICall dupSite), IRet])
    "tail call return type mismatch"
  check "REGRESSION-TAIL-RETMISMATCH" (a && b)

-- Regression: the verifier refuses a tail. call that is not
-- immediately followed by ret (previously accepted).
regTailNeedsRet :: IO Bool
regTailNeedsRet = refuseWith "REGRESSION-TAIL-NEEDS-RET"
  (checkTailCallRanges 0x2000 [] [tailAt 0, callAt 2, nopAt 7, retAt 8])
  "need ret"

-- Regression: the verifier refuses tail. inside a protected try range
-- (previously accepted).
regTailProtected :: IO Bool
regTailProtected = refuseWith "REGRESSION-TAIL-PROTECTED"
  (checkTailCallRanges 0x2000 [(0, 10)] [tailAt 2, callAt 4, retAt 9])
  "protected try/handler range"

-- Positive: a terminal matched tail call passes the context gate, the
-- legacy prefix gate, and the full Tier7 method optimization with its
-- body intact.
posTailTerminal :: IO Bool
posTailTerminal = case steps of
  Left why -> do
    hPutStrLn stderr ("terminal tail refused: " ++ why)
    check "POSITIVE-TAIL-TERMINAL" False
  Right body -> check "POSITIVE-TAIL-TERMINAL"
    (body == [ILdArg 0, ITail (ICall dupSite), IRet])
  where
    body0 = [ILdArg 0, ITail (ICall dupSite), IRet]
    steps = do
      checkTailContextB7 TInt32 body0
      checkTailPrefixB7 body0
      m <- optMethodTier7B3 (mkMethod "fwd" TInt32 [("x", TInt32)] body0)
      Right (metBody m)

-- Positive: tail-free bodies and tail calls outside every protected
-- range pass the range gate.
posRangesClean :: IO Bool
posRangesClean = case steps of
  Left why -> do
    hPutStrLn stderr ("clean ranges refused: " ++ why)
    check "POSITIVE-RANGES-CLEAN" False
  Right () -> check "POSITIVE-RANGES-CLEAN" True
  where
    instrs = [tailAt 2, callAt 4, retAt 9]
    steps = do
      checkTailCallRanges 0x2000 [] instrs
      checkTailCallRanges 0x2000 [(100, 10)] instrs
      checkTailCallRanges 0x2000 [] [retAt 0]

-- Positive: a genuine terminal matched tail call encodes and verifies.
posTailDll :: IO Bool
posTailDll = case writeDll goodAsm of
  Left why -> do
    hPutStrLn stderr ("good DLL refused: " ++ why)
    check "POSITIVE-TAIL-DLL" False
  Right dll -> case verifyDll dll of
    Left why -> do
      hPutStrLn stderr ("good DLL fails verify: " ++ why)
      check "POSITIVE-TAIL-DLL" False
    Right _ -> check "POSITIVE-TAIL-DLL" True

-- Negative: empty input refuses.
negEmpty :: IO Bool
negEmpty = refuseWith "NEGATIVE-EMPTY"
  (verifyDll BS.empty)
  "unexpected end of file"

-- Negative: a bare MZ magic (truncated DOS header) refuses.
negTruncatedDos :: IO Bool
negTruncatedDos = refuseWith "NEGATIVE-TRUNCATED-DOS"
  (verifyDll (BS.pack [0x4D, 0x5A]))
  "unexpected end of file"

-- Negative: tail prefixes on newobj/ret callees refuse at the context
-- gate (a prefix must wrap call/callvirt).
negTailNonCallCtx :: IO Bool
negTailNonCallCtx = do
  a <- refuseWith "NEGATIVE-TAIL-NONCALL-CTX/newobj"
    (checkTailContextB7 TVoid [ILdcI4 1, ITail (INewObj ctorSite), IRet])
    "tail prefix on non-call"
  b <- refuseWith "NEGATIVE-TAIL-NONCALL-CTX/ret"
    (checkTailContextB7 TVoid [ITail IRet, IRet])
    "tail prefix on non-call"
  check "NEGATIVE-TAIL-NONCALL-CTX" (a && b)

-- Negative: a non-terminal tail prefix refuses at the context gate
-- (only tail-call-then-ret verifies).
negTailNonTerminal :: IO Bool
negTailNonTerminal = refuseWith "NEGATIVE-TAIL-NONTERMINAL"
  (checkTailContextB7 TInt32 [ITail (ICall dupSite), ILdcI4 1, IRet])
  "non-terminal or misplaced tail prefix"

-- Negative: tail. inside a handler range refuses (a tail call must not
-- discard a live handler frame).
negTailInHandler :: IO Bool
negTailInHandler = refuseWith "NEGATIVE-TAIL-IN-HANDLER"
  (checkTailCallRanges 0x2000 [(20, 10)] [tailAt 22, callAt 24, retAt 29])
  "protected try/handler range"

-- Negative: the Tier7 method gate refuses a mismatched tail return
-- even when the prefix is terminal.
negTailGateMismatch :: IO Bool
negTailGateMismatch = refuseWith "NEGATIVE-TAIL-GATE-MISMATCH"
  (optMethodTier7B3
    (mkMethod "f" TObject [] [ILdcI4 1, ITail (ICall dupSite), IRet]))
  "tail call return type mismatch"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["build-good", out] -> case writeDll goodAsm of
      Left why -> do
        hPutStrLn stderr ("build-good refused: " ++ why)
        exitFailure
      Right dll -> BS.writeFile out dll
    ["verify-refuses", label, path, frag] -> do
      bs <- BS.readFile path
      ok <- refuseWith label (verifyDll bs) frag
      if ok then exitSuccess else exitFailure
    _ -> do
      rs <- sequence
        [ regTailNonCall, regTailRetMismatch, regTailNeedsRet
        , regTailProtected
        , posTailTerminal, posRangesClean, posTailDll
        , negEmpty, negTruncatedDos, negTailNonCallCtx
        , negTailNonTerminal, negTailInHandler, negTailGateMismatch
        ]
      if and rs then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W187Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w187-probe"
    build = subprocess.run(
        [GHC, "--make", "-j4", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package",
         "containers",
         "-inative-hs/clr", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT, capture_output=True, text=True, timeout=900,
    )
    return build, binary


def _pe_layout(dll: bytes) -> dict:
    """Minimal PE walk: CLI header file offset, section table, sections."""
    e_lfanew = struct.unpack_from("<I", dll, 0x3C)[0]
    co = e_lfanew + 4
    num_secs = struct.unpack_from("<H", dll, co + 2)[0]
    size_opt = struct.unpack_from("<H", dll, co + 16)[0]
    opt = co + 20
    opt_magic = struct.unpack_from("<H", dll, opt)[0]
    dir_base = 96 if opt_magic == 0x10B else 112
    cli_rva, cli_size = struct.unpack_from(
        "<II", dll, opt + dir_base + 14 * 8)
    sectab = opt + size_opt
    sections = []
    for i in range(num_secs):
        base = sectab + i * 40
        name = bytes(dll[base:base + 8]).split(b"\0")[0].decode("ascii")
        vsize, vaddr, raw_size, raw_ptr = struct.unpack_from(
            "<IIII", dll, base + 8)
        sections.append({"index": i, "base": base, "name": name,
                         "vsize": vsize, "vaddr": vaddr,
                         "raw_size": raw_size, "raw_ptr": raw_ptr})
    cli_file_off = None
    for s in sections:
        if s["vaddr"] <= cli_rva < s["vaddr"] + max(s["vsize"],
                                                    s["raw_size"]):
            cli_file_off = s["raw_ptr"] + (cli_rva - s["vaddr"])
    assert cli_file_off is not None, "CLI header section not found"
    return {"cli_rva": cli_rva, "cli_size": cli_size,
            "cli_file_off": cli_file_off, "sections": sections}


def _patch_cli_straddle(dll: bytes) -> bytes:
    """Shrink the CLI section's raw size so the trailing header byte
    overruns raw data (in-file straddle, not end-of-file truncation)."""
    layout = _pe_layout(dll)
    holder = next(s for s in layout["sections"]
                  if s["raw_ptr"] <= layout["cli_file_off"]
                  < s["raw_ptr"] + s["raw_size"])
    new_raw = (layout["cli_file_off"] - holder["raw_ptr"]) + 71
    assert new_raw < holder["raw_size"], "fixture already straddles"
    out = bytearray(dll)
    struct.pack_into("<I", out, holder["base"] + 16, new_raw)
    return bytes(out)


def _truncate_cli(dll: bytes) -> bytes:
    """Cut the file in the middle of the CLI header."""
    layout = _pe_layout(dll)
    assert layout["cli_size"] >= 72, "fixture CLI directory too small"
    return dll[:layout["cli_file_off"] + 40]


class MbW187ClrTailcallTriad(unittest.TestCase):
    """CLR tail-call / PE-CLI verification triad (w187)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w187-"))
        cls.build, cls.binary = _build_probe(cls.tmp)
        cls.probe_run = None
        cls.straddle_run = None
        cls.trunc_run = None
        if cls.build.returncode == 0:
            cls.probe_run = subprocess.run(
                [str(cls.binary)], capture_output=True, text=True,
                timeout=600)
            good_dll = cls.tmp / "good.dll"
            build_good = subprocess.run(
                [str(cls.binary), "build-good", str(good_dll)],
                capture_output=True, text=True, timeout=600)
            assert build_good.returncode == 0, (
                "build-good failed:\n" + build_good.stdout
                + build_good.stderr)
            dll = good_dll.read_bytes()
            straddle_dll = cls.tmp / "straddle.dll"
            straddle_dll.write_bytes(_patch_cli_straddle(dll))
            trunc_dll = cls.tmp / "trunc.dll"
            trunc_dll.write_bytes(_truncate_cli(dll))
            cls.straddle_run = subprocess.run(
                [str(cls.binary), "verify-refuses",
                 "REGRESSION-CLI-STRADDLE", str(straddle_dll),
                 "extends past raw data"],
                capture_output=True, text=True, timeout=600)
            cls.trunc_run = subprocess.run(
                [str(cls.binary), "verify-refuses",
                 "NEGATIVE-TRUNCATED-CLI", str(trunc_dll),
                 "extends past end of file"],
                capture_output=True, text=True, timeout=600)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror + compat, -j4) build failed:\n"
            + self.build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        assert self.probe_run is not None
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_tail_contexts(self) -> None:
        assert self.probe_run is not None
        for label in REGRESSION_LABELS[:4]:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_regression_cli_straddle(self) -> None:
        assert self.straddle_run is not None
        self.assertEqual(self.straddle_run.returncode, 0,
                         "straddle refusal failed:\n"
                         + self.straddle_run.stdout
                         + self.straddle_run.stderr)
        self.assertIn("PASS REGRESSION-CLI-STRADDLE",
                      self.straddle_run.stdout)

    def test_positive_valid_lowering(self) -> None:
        assert self.probe_run is not None
        for label in POSITIVE_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_negative_refusals(self) -> None:
        assert self.probe_run is not None
        for label in [n for n in NEGATIVE_LABELS
                      if n != "NEGATIVE-TRUNCATED-CLI"]:
            self.assertIn("PASS " + label, self.probe_run.stdout)
        assert self.trunc_run is not None
        self.assertEqual(self.trunc_run.returncode, 0,
                         "truncated-CLI refusal failed:\n"
                         + self.trunc_run.stdout + self.trunc_run.stderr)
        self.assertIn("PASS NEGATIVE-TRUNCATED-CLI",
                      self.trunc_run.stdout)

    def test_no_probe_failures(self) -> None:
        assert self.probe_run is not None
        self.assertNotIn("FAIL ", self.probe_run.stdout)
        assert self.straddle_run is not None
        self.assertNotIn("FAIL ", self.straddle_run.stdout)
        assert self.trunc_run is not None
        self.assertNotIn("FAIL ", self.trunc_run.stdout)

    def test_fix_source_pins(self) -> None:
        jstg = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        writer = (ROOT / "native-hs" / "clr" / "CilDllWriter.hs").read_text()
        verifier = (ROOT / "native-hs" / "clr"
                    / "PeCliVerifier.hs").read_text()
        for pin in ("Note [Tail call protected contexts]",
                    "checkTailContextB7",
                    "clearProtectedTail"):
            self.assertIn(pin, jstg, "missing JstgToCil pin: " + pin)
        self.assertGreaterEqual(
            jstg.count("localEnv clearProtectedTail"), 4,
            "protected lowerings must clear the tail flag")
        for pin in ("checkTailTerminal",
                    "CilDllWriter: tail prefix on non-call",
                    "CilDllWriter: tail call return type mismatch",
                    "CilDllWriter: non-terminal or misplaced tail prefix",
                    "import qualified Data.List (foldl')",
                    "Data.List.foldl'"):
            self.assertIn(pin, writer, "missing writer pin: " + pin)
        self.assertNotIn("import Data.List (foldl')", writer,
                         "unqualified foldl' breaks GHC 9.14 -Werror")
        self.assertNotIn("MIN_VERSION_base", writer,
                         "CPP-bounded foldl' import must be gone")
        for pin in ("checkTailCallRanges",
                    "checkRangeInRaw",
                    "is inside a protected try/handler range",
                    "(need ret)",
                    "truncated header"):
            self.assertIn(pin, verifier, "missing verifier pin: " + pin)


if __name__ == "__main__":
    unittest.main()
