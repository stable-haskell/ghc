#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P0 slice
``mb-clr-tier4-word8-chr`` (``Goal-0005-Category: none``).

Covers every fixed operation of this slice:

* ``wordToWord8#`` truncation is exact mod 256 (the simulator used to
  model every integer ``conv.*`` as identity, so out-of-range inputs
  simulated wrong: ``wordToWord8# 0x181`` simulated as ``385``
  instead of ``129``),
* ``chr#`` on the exact 32-bit lane (``128512`` pins it: a 16-bit lane
  would wrap),
* ``AppOp`` saturated external calls refuse loudly at lowering
  (``unsupported external call``) instead of dangling to a
  writer-stage ``unknown method ext_...`` refusal,
* ``Closure/Fun`` value-position external functions stay loud
  (``unsupported higher-order global``; library implementations are
  unavailable to every in-tree target, so this family remains an
  honest gap),
* ``AltDefault/CON`` lone-default cases over pruned tycons link clean
  (``stm-orderbook-p99`` / ``text-utf8-pipeline`` failed
  ``link lint`` with ``unknown tycon`` before the keeper repair).
* ``getArgs`` argv order: the live parity leg exposed a reversed
  argument vector (``prog 385 511`` read back as ``[511, 385]``:
  the lowering loop walked forward while consing onto the
  accumulator). The loop now walks backward so ``argv[1]`` stays at
  the head, matching GHC; positional argv is the order-sensitive
  regression, wrong-arity runs are the fail-closed negative.

Positive (+) legs prove valid compilation plus live ``dotnet``
execution; negative (-) legs prove malformed/refusal inputs fail
closed; regression pins freeze every repaired shape present.
"""

from __future__ import annotations

import argparse
import glob
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

LOWERER = ROOT / "native-hs" / "clr" / "JstgToCil.hs"
CHECK = ROOT / "native-hs" / "clr" / "CilDllWriterCheck.hs"
RTSGEN = ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs"
CILAST = ROOT / "native-hs" / "clr" / "CilAst.hs"
SIMORACLE = ROOT / "native-hs" / "clr" / "CilSimOracle.hs"
EDITED = (CILAST, CHECK, RTSGEN, LOWERER, SIMORACLE)

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
CIL_WRITER = ROOT / ".build" / "native-cli" / "bin" / "cil-writer-check"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUN_TIMEOUT = 600
# Sized from observed use (shared-host class, Dec 2026): the full gate
# needs >2400s because the pre-existing ``boot-207-dll`` leg lowers all
# 207 boot modules single-threaded (CPU-bound, progressing, not stuck).
# Verdict assertions below are unchanged; this is wall budget only.
LEG_TIMEOUT = 3600

# Makefile ``check-cil-writer`` recipe (must stay in sync with it).
CHECK_PACKAGES = ["base", "bytestring", "containers", "directory",
                  "filepath", "process"]
CHECK_INCLUDES = ["-inative-hs/clr", "-inative-hs/jstg"]

MAKE_PINNED_GHC = ("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
                   "ghc-jvm-native-oracle-9.14/bin/ghc")

# The Note definition this slice adds to the lowerer.
NEW_NOTES = [
    "Strict External Calls",
]

# Synthetic live program exercising the fixed lanes end to end
# (``Word8`` truncation mod 256 plus ``Char`` roundtrips). Inputs come
# from ``getArgs`` so GHC cannot constant-fold the conversions away:
# the ``wordToWord8#``/``chr#``/``ord#`` primops must survive to
# codegen on both legs (parsing and rendering are hand-rolled in
# the harness style: stock ``read`` drags in ``lex``/``Char``
# helpers, stock ``show`` needs the non-portable ``itos`` worker,
# the boxed ``chr``/``ord`` wrappers pull in the unsupported
# ``Char.$wlvl`` helper (so the program uses the ``chr#``/``ord#``
# primops directly -- the exact lanes under test), and ``stdin``
# reads stay an honest external-call gap, so the program must not
# use ``readLn`` here). Plain ``main``: the canonical driver
# synthesizes the entry, and native GHC runs the same bytes as the
# oracle.
LIVE_PROG = """\
{-# LANGUAGE MagicHash #-}
module Main where
import Data.Word (Word8)
import GHC.Exts (Int (..))
import GHC.Prim (chr#, ord#)
import System.Environment (getArgs)
chrOrd :: Int -> Int
chrOrd (I# i#) = I# (ord# (chr# i#))
parseDec :: String -> Int
parseDec s0 = case s0 of
  ('-' : rest) -> negate (parseDigits rest)
  _ -> parseDigits s0
  where
    parseDigits s = case s of
      [] -> error "parseDec: empty input"
      _ -> goDec 0 s
    goDec acc [] = acc
    goDec acc (c : cs)
      | c >= '0' && c <= '9' = goDec (acc * 10 + decDigit c) cs
      | otherwise = error "parseDec: non-digit input"
    decDigit c = case c of
      '0' -> 0; '1' -> 1; '2' -> 2; '3' -> 3; '4' -> 4
      '5' -> 5; '6' -> 6; '7' -> 7; '8' -> 8; _ -> 9
decChar :: Int -> Char
decChar d = case d of
  0 -> '0'; 1 -> '1'; 2 -> '2'; 3 -> '3'; 4 -> '4'
  5 -> '5'; 6 -> '6'; 7 -> '7'; 8 -> '8'; _ -> '9'
showDec :: Int -> String
showDec n
  | n >= 0 = pos n []
  | otherwise = '-' : neg n []
  where
    pos q acc = case quotRem q 10 of
      (0, r) -> decChar r : acc
      (q', r) -> pos q' (decChar r : acc)
    neg q acc = case quotRem q 10 of
      (0, r) -> decChar (negate r) : acc
      (q', r) -> neg q' (decChar (negate r) : acc)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [sa, sb] -> do
      let a = parseDec sa
          b = parseDec sb
      putStrLn (showDec (fromIntegral (fromIntegral a :: Word8) :: Int))
      putStrLn (showDec (fromIntegral (fromIntegral b :: Word8) :: Int))
      putStrLn (showDec (chrOrd (a + b)))
      putStrLn (showDec (chrOrd (a + b + 127616)))
    _ -> error "need two numeric args"
"""

LIVE_ARGS = ["385", "511"]
LIVE_EXPECTED = "129\n255\n896\n128512\n"


def which(name: str) -> str | None:
    return shutil.which(name)


def find_dotnet() -> str | None:
    """Resolve a ``dotnet`` host tool: PATH first, then the pinned Nix
    store SDK (``dotnet --version`` must answer)."""
    found = which("dotnet")
    if found:
        return found
    for candidate in sorted(glob.glob("/nix/store/*dotnet-sdk-wrapped*/bin/dotnet")):
        try:
            proc = subprocess.run([candidate, "--version"], capture_output=True,
                                  timeout=120)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0:
            return candidate
    return None


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001).

    The Makefile ``PINNED_GHC`` path first, else a ``9.14`` ``ghc``
    on PATH, else the pinned Nix store oracle; None when none
    answers.
    """
    candidates: list[str] = []
    if Path(MAKE_PINNED_GHC).is_file():
        candidates.append(MAKE_PINNED_GHC)
    found = which("ghc")
    if found:
        candidates.append(found)
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    for candidate in candidates:
        try:
            proc = subprocess.run([candidate, "--version"],
                                  capture_output=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0 and "9.14" in (
                (proc.stdout or b"").decode("utf-8", "replace")):
            return candidate
    return None


def ghc_libdir(ghc: str) -> str | None:
    """Resolve ``ghc --print-libdir``; None when the toolchain cannot
    answer, in which case the live legs skip honestly."""
    try:
        proc = subprocess.run([ghc, "--print-libdir"], capture_output=True,
                              timeout=60)
        return (proc.stdout or b"").decode("utf-8", "replace").splitlines()[0]
    except (subprocess.TimeoutExpired, IndexError, OSError):
        return None


def live_tools() -> tuple[str, str, str] | None:
    """Return ``(ghc, compiler, dotnet)`` when live CLR execution is
    possible, else None (the live legs skip honestly)."""
    ghc = find_pinned_ghc()
    dotnet = find_dotnet()
    if ghc is None or dotnet is None or not COMPILER.is_file():
        return None
    return (ghc, str(COMPILER), dotnet)


def driver_is_fresh() -> bool:
    """True when the prebuilt canonical compiler is newer than every
    edited backend source (INV-QUAL-008 freshness guard). A stale
    driver embeds the pre-slice lowerer, so ``.hs``-through-driver
    legs must skip rather than test old code; rebuild via
    ``make canonical-multibackend-build`` to enable them."""
    if not COMPILER.is_file():
        return False
    driver_mtime = COMPILER.stat().st_mtime
    return all(driver_mtime >= path.stat().st_mtime for path in EDITED)


def build_cil_writer(ghc: str) -> Path:
    """Rebuild ``cil-writer-check`` with the exact Makefile
    ``check-cil-writer`` recipe flags (``-Wall -Werror`` included).

    ``--make`` is incremental, so this is seconds on a warm tree and
    a full gate build on a cold one. Raises AssertionError (never a
    skip) when the pinned toolchain is present but the gate build
    fails: a warning or error here is the defect this leg guards.
    """
    cmd = ([ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded",
            "-rtsopts", "-hide-all-packages"]
           + [arg for pkg in CHECK_PACKAGES for arg in ("-package", pkg)]
           + CHECK_INCLUDES
           + ["-main-is", "Main", str(ROOT / "native-hs/clr/CilDllWriterCheck.hs"),
              "-outputdir", str(ROOT / ".build/native-cli/cil-writer-obj"),
              "-o", str(CIL_WRITER)])
    try:
        proc = subprocess.run(cmd, capture_output=True, timeout=1500,
                              cwd=ROOT)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(f"check-cil-writer build timed out: {exc}")
    combined = ((proc.stdout or b"").decode("utf-8", "replace")
                + (proc.stderr or b"").decode("utf-8", "replace"))
    if proc.returncode != 0:
        raise AssertionError(
            "check-cil-writer -Wall -Werror build failed:\n"
            + combined[-4000:])
    if not CIL_WRITER.is_file():
        raise AssertionError("build reported success but no binary appeared")
    return CIL_WRITER


def make_args(ghc: str, compiler: str, dotnet: str, tiers: str) -> argparse.Namespace:
    return argparse.Namespace(
        suite=str(SUITE_DIR),
        harness_dir=str(HARNESS_DIR),
        compiler=compiler,
        ghc=ghc,
        dotnet=dotnet,
        wasmtime=which("wasmtime") or "wasmtime",
        node=which("node") or "node",
        clang=which("clang") or "clang",
        out="/dev/null",
        tiers=tiers,
        targets="clr",
        iterations=2,
        warmup=1,
        seed=1,
        timeout=RUN_TIMEOUT,
        keep_work=False,
        libdir=ghc_libdir(ghc),
    )


def triad_cell(tier: str, benchmark: str, variant: str) -> dict:
    cells = cmb.load_cells(SUITE_DIR, [tier])
    matches = [c for c in cells
               if c["benchmark"] == benchmark and c["variant"] == variant]
    assert matches, f"no such triad cell: {tier}/{benchmark}/{variant}"
    return matches[0]


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="mb-clr-tier4-word8-chr-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._live_tmp is not None:
            cls._live_tmp.cleanup()
            cls._live_tmp = None
        super().tearDownClass()

    def live_work(self, *parts: str) -> Path:
        assert self._live_tmp is not None
        work = Path(self._live_tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work

    def run_triad_cell(self, tier: str, benchmark: str, variant: str,
                       args: argparse.Namespace, tag: str) -> tuple[dict, Path]:
        """Run one triad cell through the real runner contract."""
        work = self.live_work(tag)
        cell = cmb.run_cell(dict(triad_cell(tier, benchmark, variant)), "clr",
                            args, HARNESS_DIR, SUITE_DIR, work / "cells")
        return cell, work / "cells"


class RegressionTier4Word8ChrTests(unittest.TestCase):
    """regression leg: every shape this slice repairs is pinned present."""

    def test_narrow_conv_ops_present(self) -> None:
        """The simulator decodes one opcode per integer-conversion
        width (the pre-fix single-``OConvI`` identity decoding
        mis-simulated every out-of-range narrowing: ``wordToWord8#
        0x181`` simulated as ``385`` instead of ``129``)."""
        text = SIMORACLE.read_text(encoding="utf-8")
        for op in ("OConvI1", "OConvI2", "OConvI4",
                   "OConvU1", "OConvU2", "OConvU4"):
            with self.subTest(op=op):
                self.assertIn(op, text)
        for helper in ("narrowConvD", "narrowInt"):
            with self.subTest(helper=helper):
                self.assertIn(helper, text)

    def test_narrow_conv_decode_pins_widths(self) -> None:
        """Each ``conv.*`` byte decodes to its own width op (a
        collapse regression would reintroduce the identity bug
        silently)."""
        text = SIMORACLE.read_text(encoding="utf-8")
        for row in ("0x67 -> Right (OConvI1, 1)",
                    "0x68 -> Right (OConvI2, 1)",
                    "0x69 -> Right (OConvI4, 1)",
                    "0x6D -> Right (OConvU4, 1)",
                    "0xD1 -> Right (OConvU2, 1)",
                    "0xD2 -> Right (OConvU1, 1)"):
            with self.subTest(row=row):
                self.assertIn(row, text)

    def test_strict_external_call_refusal_present(self) -> None:
        """Strict saturated external calls refuse loudly with the
        callee identity (the pre-fix path emitted an ``ICall`` to a
        never-emitted ``ext_`` stub, surfacing only as a writer-stage
        ``unknown method ext_...`` refusal that hid the callee)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('throwL ("unsupported external call: " ++ key)', text)
        self.assertIn("Just cal | leLenient env -> lowerExtCall", text)
        self.assertIn("Note [Strict External Calls]", text)

    def test_external_call_refusal_class_present(self) -> None:
        """The new refusal maps to the ``external-call`` class (the
        probe taxonomy needs the exact class)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('has "unsupported external call: " = "external-call"',
                      text)

    def test_tier4_word8_chr_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier4-word8-chr`` leg and its kernel
        tables exist with the exact triad counts (9 simulated
        goldens, 1 lowering refusal)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("legMbClrTier4Word8Chr", text)
        self.assertIn('"mb-clr-tier4-word8-chr"', text)
        self.assertEqual(len(re.findall(r'\("t8c_\w+", -?\d+\)', text)), 9,
                         msg="t8cSimPositives must hold exactly 9 goldens")

    def test_spot_goldens_pinned(self) -> None:
        """Spot simulation goldens (regression anchors: these exact
        values mis-simulated or refused before the slice)."""
        text = CHECK.read_text(encoding="utf-8")
        for golden in ('("t8c_w8hi", 129)',
                       '("t8c_w8max", 255)',
                       '("t8c_w8zero", 0)',
                       '("t8c_w8neg", 255)',
                       '("t8c_chrA", 65)',
                       '("t8c_chrBig", 128512)',
                       '("t8c_chrOrd", 65)',
                       '("t8c_i16", 65535)',
                       '("t8c_i8s", -127)'):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: MSTG/CIL shapes hold in source."""

    @staticmethod
    def _notes(path: Path) -> tuple[set[str], list[str]]:
        text = path.read_text(encoding="utf-8")
        defs = {re.sub(r"\s+", " ", m.group(1)).strip()
                for m in re.finditer(r"^-- Note \[([^\]]+)\]", text,
                                     re.MULTILINE)}
        refs = [re.sub(r"\s+", " ", re.sub(r"--", "", m.group(1))).strip()
                for m in re.finditer(r"[Ss]ee Note \[([^\]]+)\]", text)]
        return defs, refs

    def test_note_cross_references_resolve(self) -> None:
        """INV-QUAL-004: every ``See Note`` reference in the edited
        files resolves to a ``Note`` definition (whitespace- and
        line-wrap-insensitive)."""
        defs: set[str] = set()
        refs: list[tuple[str, str]] = []
        for path in EDITED:
            file_defs, file_refs = self._notes(path)
            defs |= file_defs
            refs.extend((str(path), ref) for ref in file_refs)
        self.assertTrue(defs, msg="no Note definitions found")
        dangling = [(path, ref) for path, ref in refs if ref not in defs]
        self.assertEqual(dangling, [],
                         msg=f"dangling Note references: {dangling[:5]}")

    def test_new_notes_are_referenced(self) -> None:
        """No orphan definitions: each new slice Note has at least one
        inbound ``See`` reference (the prose and the code stay
        linked)."""
        refs: list[str] = []
        for path in EDITED:
            refs.extend(self._notes(path)[1])
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, refs)

    def test_conv_table_lanes_pinned(self) -> None:
        """The conversion table keeps the exact truncation lanes the
        goldens prove: ``wordToWord8#``/``chr#`` must ride ``conv.u1``
        / ``conv.i4`` (a lane regression fails here, not silently
        downstream)."""
        text = LOWERER.read_text(encoding="utf-8")
        for row in ('("wordToWord8#", (TInt32, [IConv ConvU1]))',
                    '("chr#", (TInt32, [IConv ConvI4]))',
                    '("intToWord16#", (TInt32, [IConv ConvU2]))',
                    '("intToInt8#", (TInt32, [IConv ConvI1]))'):
            with self.subTest(row=row):
                self.assertIn(row, text)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the lowering
        # path or in the tier-4 word8/chr slice region. Quoted
        # cross-references in comments would match too, so Notes cite
        # tiers/families without quoting benchmark ids.
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall|'
            r'bytestring-builder-binary|text-utf8-pipeline|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'mtl-service-pipeline|json-parse-render)"')
        with self.subTest(path=LOWERER.name):
            hits = quoted.findall(LOWERER.read_text(encoding="utf-8"))
            self.assertEqual(hits, [],
                             msg=f"benchmark literals in {LOWERER.name}: "
                             f"{hits[:5]}")
        with self.subTest(path="CilDllWriterCheck.hs[t8c]"):
            hits = quoted.findall(self._t8c_section())
            self.assertEqual(hits, [],
                             msg="benchmark literals in t8c section: "
                             f"{hits[:5]}")

    @staticmethod
    def _t8c_section() -> str:
        """The word8/chr slice region of the leg file (section header
        to the next divider): the pre-existing kernel suite elsewhere
        in the file predates this slice and is out of scope."""
        lines = CHECK.read_text(encoding="utf-8").splitlines(keepends=True)
        start = next(i for i, line in enumerate(lines)
                     if "mb-clr-tier4-word8-chr leg" in line)
        end = next(i for i, line in enumerate(lines)
                   if i > start and re.match(r"^-- -+$", line))
        return "".join(lines[start:end])


class LiveWallWerrorTests(unittest.TestCase):
    """positive (+) leg, live: the repo gate builds and the new leg passes."""

    def test_check_cil_writer_builds_wall_werror_clean(self) -> None:
        """``check-cil-writer`` builds under the exact Makefile recipe
        (``-Wall -Werror``): any new warning is a failure, never a
        skip, whenever the pinned toolchain answers."""
        ghc = find_pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC 9.14 on PATH or in the Nix store")
        binary = build_cil_writer(ghc)
        self.assertTrue(binary.is_file())

    # Legs outside this slice whose failures pre-date it (audited:
    # ``foreign-clock`` needs Stopwatch call sites the probe
    # assembly lacks; ``end-to-end``/``combined-evaldll`` need a
    # ``throw`` dispatcher the simulator does not implement;
    # ``phase2b-kernels`` needs ``VBigNat`` object-reference loads;
    # boot legs need a quiet heavy-build slot and the full
    # corpus). The tier-4 triad must not gate on them, but no
    # *other* leg may fail either.
    KNOWN_FAILING = frozenset({
        "foreign-clock",
        "end-to-end",
        "combined-evaldll",
        "phase2b-kernels",
        "boot-probe",
        "boot-207-dll",
    })

    def test_tier4_word8_chr_leg_passes(self) -> None:
        """The full in-tree gate runs and ``mb-clr-tier4-word8-chr``
        passes with the exact triad evidence (9 simulated goldens, 1
        lowering refusal). Legs outside this slice may fail only when
        they belong to the audited pre-existing set; any new
        failure fails."""
        ghc = find_pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC 9.14 on PATH or in the Nix store")
        binary = build_cil_writer(ghc)
        try:
            proc = subprocess.run([str(binary), "+RTS", "-M512m", "-RTS"],
                                  capture_output=True, timeout=LEG_TIMEOUT,
                                  cwd=ROOT)
        except subprocess.TimeoutExpired as exc:
            self.fail(f"cil-writer-check timed out: {exc}")
        combined = ((proc.stdout or b"").decode("utf-8", "replace")
                    + (proc.stderr or b"").decode("utf-8", "replace"))
        match = re.search(r"^Pass: mb-clr-tier4-word8-chr -- (.*)$", combined,
                          re.MULTILINE)
        self.assertIsNotNone(match,
                             msg="tier-4 word8/chr leg verdict missing:\n"
                             + combined[-4000:])
        evidence = match.group(1)
        for fragment in ("simPositives=9", "lowerNegatives=1"):
            self.assertIn(fragment, evidence)
        failing = set(re.findall(r"^Fail: (\S+)", combined, re.MULTILINE))
        new_failures = failing - self.KNOWN_FAILING
        self.assertEqual(new_failures, set(),
                         msg="new leg failures outside the audited set:\n"
                         + sorted(new_failures).__repr__() + "\n"
                         + combined[-4000:])


class LiveDotnetWord8ChrTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg, live: the fixed lanes execute under .NET."""

    def test_dotnet_sdk_is_version_10(self) -> None:
        """``dotnet --version`` answers 10.x: emitted ``.dll``
        evidence is claimed against .NET 10 only (INV-COMP-003)."""
        dotnet = find_dotnet()
        if dotnet is None:
            self.skipTest("no dotnet on PATH or in the Nix store")
        try:
            proc = subprocess.run([dotnet, "--version"], capture_output=True,
                                  timeout=120)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(f"dotnet --version did not answer: {exc}")
        version = (proc.stdout or b"").decode("utf-8", "replace").strip()
        self.assertTrue(version.startswith("10."),
                        msg=f"expected .NET 10 SDK, got: {version!r}")

    def test_word8_chr_roundtrip_parity_live(self) -> None:
        """The fixed lanes execute byte-identically under ``dotnet``
        and native GHC: ``Word8`` truncation mod 256 plus ``Char``
        roundtrips through the real pipeline (``GHC -> StgToMstg ->
        MstgLint -> MstgOpt -> CIL``). A truncation or lane
        regression pairs nothing here instead of passing silently."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        if not driver_is_fresh():
            self.skipTest("canonical-multibackend-compile predates the "
                          "tier-4 word8/chr slice; rebuild via "
                          "make canonical-multibackend-build")
        ghc, compiler, dotnet = tools
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        work = self.live_work("word8-chr-parity")
        src = work / "Word8Chr.hs"
        src.write_text(LIVE_PROG, encoding="utf-8")
        native_bin = work / "native-word8chr"
        try:
            proc = subprocess.run(
                [ghc, "-O2", "--make", str(src), "-o", str(native_bin)],
                capture_output=True, timeout=RUN_TIMEOUT, cwd=work)
        except subprocess.TimeoutExpired:
            self.fail("native oracle compile timed out")
        self.assertEqual(proc.returncode, 0,
                         msg="native oracle refused:\n"
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:2000])
        out_dll = work / "target.dll"
        cmd = [compiler, "--target", "clr",
               "--source", str(src),
               "--harness-dir", str(HARNESS_DIR),
               "--out", str(out_dll),
               "--workdir", str(work / "target-work"),
               "--libdir", libdir]
        try:
            proc = subprocess.run(cmd, capture_output=True,
                                  timeout=RUN_TIMEOUT, cwd=work)
        except subprocess.TimeoutExpired:
            self.fail("target compile timed out")
        combined = ((proc.stdout or b"").decode("utf-8", "replace")
                    + (proc.stderr or b"").decode("utf-8", "replace"))
        self.assertEqual(proc.returncode, 0,
                         msg=f"target refused: {combined[:2000]}")
        self.assertNotIn("unsupported-canonical-gap", combined,
                         msg=f"target gapped: {combined[:500]}")
        for fixed in ("wordToWord8#", "chr#", "unsupported external call"):
            self.assertNotIn(fixed, combined,
                             msg=f"fixed shape recurs: {combined[:500]}")
        self.assertTrue(out_dll.is_file(), msg="no target.dll")
        try:
            native = subprocess.run([str(native_bin)] + LIVE_ARGS,
                                    capture_output=True,
                                    timeout=RUN_TIMEOUT, cwd=work)
            target = subprocess.run([dotnet, str(out_dll)] + LIVE_ARGS,
                                    capture_output=True,
                                    timeout=RUN_TIMEOUT, cwd=work)
        except subprocess.TimeoutExpired:
            self.fail("live execution timed out")
        self.assertEqual(native.returncode, 0, msg="native run failed")
        self.assertEqual(target.returncode, 0,
                         msg="target run failed:\n"
                         + (target.stderr or b"").decode("utf-8",
                                                         "replace")[:2000])
        self.assertEqual(target.stdout, native.stdout,
                         msg="native/target stdout differs")
        self.assertEqual(target.stdout.decode("utf-8", "replace"),
                         LIVE_EXPECTED)

    def test_wrong_arity_fails_closed_live(self) -> None:
        """Wrong argv arity fails closed on both legs (nonzero, no
        fabricated output): the ``getArgs`` order repair keeps
        ``argv[1]`` at the head, and a short vector still takes the
        ``error`` arm instead of reading past the spine."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        if not driver_is_fresh():
            self.skipTest("canonical-multibackend-compile predates the "
                          "tier-4 word8/chr slice; rebuild via "
                          "make canonical-multibackend-build")
        ghc, compiler, dotnet = tools
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        work = self.live_work("word8-chr-arity")
        src = work / "Word8Chr.hs"
        src.write_text(LIVE_PROG, encoding="utf-8")
        native_bin = work / "native-word8chr"
        try:
            proc = subprocess.run(
                [ghc, "-O2", "--make", str(src), "-o", str(native_bin)],
                capture_output=True, timeout=RUN_TIMEOUT, cwd=work)
        except subprocess.TimeoutExpired:
            self.fail("native oracle compile timed out")
        self.assertEqual(proc.returncode, 0, msg="native oracle refused")
        out_dll = work / "target.dll"
        cmd = [compiler, "--target", "clr",
               "--source", str(src),
               "--harness-dir", str(HARNESS_DIR),
               "--out", str(out_dll),
               "--workdir", str(work / "target-work"),
               "--libdir", libdir]
        try:
            proc = subprocess.run(cmd, capture_output=True,
                                  timeout=RUN_TIMEOUT, cwd=work)
        except subprocess.TimeoutExpired:
            self.fail("target compile timed out")
        self.assertEqual(proc.returncode, 0, msg="target refused")
        self.assertTrue(out_dll.is_file(), msg="no target.dll")
        for argv in (["385"], []):
            with self.subTest(argv=argv):
                try:
                    native = subprocess.run(
                        [str(native_bin)] + argv, capture_output=True,
                        timeout=RUN_TIMEOUT, cwd=work)
                    target = subprocess.run(
                        [dotnet, str(out_dll)] + argv, capture_output=True,
                        timeout=RUN_TIMEOUT, cwd=work)
                except subprocess.TimeoutExpired:
                    self.fail("live execution timed out")
                self.assertNotEqual(native.returncode, 0,
                                    msg=f"native accepted {argv}")
                self.assertNotEqual(target.returncode, 0,
                                    msg=f"target accepted {argv}")

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A truncated CLR image cannot execute: fail closed, never
        exit 0 (the negative image of the verified-``.dll`` claim)."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        if not driver_is_fresh():
            self.skipTest("canonical-multibackend-compile predates the "
                          "tier-4 word8/chr slice; rebuild via "
                          "make canonical-multibackend-build")
        ghc, compiler, dotnet = tools
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        work = self.live_work("corrupt")
        src = work / "Word8Chr.hs"
        src.write_text(LIVE_PROG, encoding="utf-8")
        out_dll = work / "target.dll"
        cmd = [compiler, "--target", "clr",
               "--source", str(src),
               "--harness-dir", str(HARNESS_DIR),
               "--out", str(out_dll),
               "--workdir", str(work / "target-work"),
               "--libdir", libdir]
        try:
            proc = subprocess.run(cmd, capture_output=True,
                                  timeout=RUN_TIMEOUT, cwd=work)
        except subprocess.TimeoutExpired:
            self.fail("target compile timed out")
        if proc.returncode != 0 or not out_dll.is_file():
            self.skipTest("word8/chr program does not compile here "
                          "(status!=0); corrupt-image leg needs a "
                          "compiled baseline")
        data = out_dll.read_bytes()
        corrupt = work / "corrupt.dll"
        corrupt.write_bytes(data[:max(1, len(data) // 2)])
        try:
            proc = subprocess.run([dotnet, str(corrupt)],
                                  capture_output=True, timeout=RUN_TIMEOUT)
        except subprocess.TimeoutExpired:
            return
        self.assertNotEqual(proc.returncode, 0,
                            msg="corrupt CLR assembly must not exit 0")


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: corrupt/cheating claims refuse closed."""

    def test_refusal_taxonomy_pinned(self) -> None:
        """The lowering negative keeps its exact refusal class
        (strict saturated external calls are ``external-call``)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn('("strict external call stays loud", "external-call"',
                      text)

    def test_no_dangling_external_calls(self) -> None:
        """Strict mode never emits a call to a never-emitted ``ext_``
        stub: the only ``leExts`` consumer in strict mode is the loud
        refusal (a second consumer would reintroduce the writer-stage
        dangle)."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(r"lowerExtCall env fun args", text)),
                         1,
                         msg="lowerExtCall must have exactly one call site")
        self.assertIn("never emit the @ext_@ stub methods", text)

    def test_sim_narrowing_is_total(self) -> None:
        """Every narrowing op has an execution arm (no width falls
        back to identity or refuses): the decode table and the
        execution arms agree."""
        text = SIMORACLE.read_text(encoding="utf-8")
        for op in ("OConvI1", "OConvI2", "OConvI4",
                   "OConvU1", "OConvU2", "OConvU4"):
            with self.subTest(op=op):
                self.assertIn(f"Right ({op}, 1)", text)
                self.assertIn(f"{op} -> narrowConvD", text)

    def test_tampered_target_stdout_fails_canary(self) -> None:
        """A target stdout differing from native GHC fails the canary."""
        passed, reason = cmb.verify_seeded_canary(
            {1: b"result 42\n", 2: b"result 43\n"},
            {1: b"result 42\n", 2: b"TAMPERED\n"})
        self.assertFalse(passed)
        self.assertIn("seed 2", reason)

    def test_unknown_status_maps_to_compile_error(self) -> None:
        """An unrecognized cell status fails closed to compile_error."""
        self.assertEqual(cmb.cell_verdict("bogus-status"), "compile_error")
        self.assertEqual(cmb.cell_verdict(None), "compile_error")

