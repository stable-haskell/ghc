# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend CLR Tier-4 float/memory/address triad (INV-QUAL-007).

The ``mb-clr-tier4-opt`` slice generalizes the CLR backend
(``native-hs/clr/JstgToCil.hs``) past scalar words: unboxed element
lanes over frozen ``ByteArray#`` (``index*``), mutable
``MutableByteArray#`` (``read*``/``write*``), absolute byte offsets
(``*Word8ArrayAs*``), and address-relative offsets (``*OffAddr*``,
including the absolute ``*Word8OffAddrAs*`` family); scalar bit
operations (``clz#``/``ctz#``/``popCnt#``/``bitReverse#``/
``byteSwap#``); unboxed float transcendentals and decoding
(``sqrtDouble#``, ``decodeDouble_*#``); 128-bit multiply/divide
helpers; interior-address arithmetic (``byteArrayContents#``,
``*OffAddr*``, ``setAddrRange#``, ``copyAddrToByteArray#``); the
Bignum float-encoding foreign family (``__word_encodeDouble`` /
``__int_encodeDouble``); divergence raisers; the ``GhcByteArray``
``Freeze`` object-lane snapshot (``GhcClrRtsGen.hs``); and the
``System.MathF`` single-precision site (``CilAst.hs``).

Defects fixed in this slice (each fails on the pre-slice lowerer):

1. Pure-position ``byteArrayContents#`` refused as an unknown primop.
2. ``copyAddrToByteArray#`` decomposed its destination as the source
   address.
3. ``setAddrRange#`` filled ``(off, len, val)`` instead of zeroing
   ``(base + off, len)``.
4. ``__word_encodeDouble`` / ``__int_encodeDouble`` refused as
   unsupported foreign operations.
5. Address-relative ``Word8`` accesses (``indexWord8OffAddr#`` with
   its ``read``/``write`` siblings) had no element-lane row: the
   ``Word8`` family generated only the ``OffAddrAs`` row, so every
   ``*Word8OffAddr#`` access refused as an unknown primop. The fix
   admits the ``ElOffAddr`` row for ``Word8``; dispatch
   (``isAddrIndexOp`` / ``isAddrMemOp`` / ``lowerAddrIndexOp`` /
   ``lowerAddrMemOp``) and codegen (``laneSubOff`` raw byte offset,
   ``GetByte``/``SetByte``) are width-generic, so no new code paths
   were needed. The in-tree leg caught this: ``t4o_addrAlias``
   failed with ``unknown primop: indexWord8OffAddr#`` before the
   fix and simulates ``171`` after it; the ``read`` sibling is
   covered by the new ``t4o_addrRead`` kernel (also ``171``).
6. Stateful address-relative kernels refused with primop-arity
   mismatches: the entry guards never dropped the trailing
   ``NullAddrLiteral`` state token (unlike ``lowerStatefulOp``).
   The fix adds ``stripAddrState`` at both addr entry guards.
7. The ``plusDouble#`` kernel spelled bit patterns in uppercase
   while the JSTG contract is lowercase hex (``StgToMstg`` emits
   ``showHex``). The kernel is fixed; an uppercase-bits negative
   pins the contract.
8. The home-Pap kernels (``t4o_pap``, ``t4o_mapPap``) refused as
   unknown Pap targets: strict call-position under-application
   never consulted the home Pap table (value position already
   did). The fix unifies the ``LT`` arm to consult it; missing
   homes still refuse at resolution (new negative pins
   ``unbound``).
9. The mapped-Pap kernel applied an unboxed two-argument worker
   to a boxed spine: the Pap captured a raw ``I#`` constructor
   object, which is not a CLR-boxed integer, so completing the
   Pap failed. The kernels now take boxed integers (the real
   ``$fApplicativeNonEmpty1`` shape) and project the ``Int#``
   result at the end.
10. The structural expectations named BCL members
    (``LeadingZeroCount``/``TrailingZeroCount``/``PopCount``) the
    software bit lanes never emit (see the scalar-bit-ops Note).
    ``clz#``/``ctz#``/``popCnt#`` prove values instead (new sim
    goldens ``63``/``0``/``3``).
11. The simulator rejected the widening multiply in the software
    population count: ``mul`` wraps mod 2^64 on real CLR but the
    sim guarded the range. ``OMul`` now wraps (``mulWrap``);
    add/sub/div stay guarded.

Test triad (INV-QUAL-007):

* Regression: every fixed shape is pinned present in source (the six
  new ``Note`` blocks, ``sysMathF``, the ``Freeze`` object-lane
  copy, the ``Word8``/``ElOffAddr`` row, the ``t4o_*`` kernels with
  exact golden counts and spot values); the old Word8 row spelling
  is pinned absent.
* Positive (+): structural/MSTG/CIL checks run unconditionally
  (``Note`` cross-reference closure, BCL member shapes, the
  ``elemName`` spelling rule mirrored for the ``Word8OffAddr#``
  trio, the ``clr-kernels``/``RuntimeConSpec`` doc shape); live legs
  prove the repo's own ``check-cil-writer`` gate builds ``-Wall
  -Werror`` clean and the ``mb-clr-tier4-opt`` leg passes (26
  simulated goldens, 6 structural shapes, 7 lowering refusals, 2
  fail-closed simulations), the .NET SDK is 10.x, and a
  representative ``.hs`` compiles to a verified ``.dll``.
* Negative (-): every refusal stays loud (unknown primop, bad
  arity three times including the two new ``Word8OffAddr#`` cases,
  an uppercase-hex literal, a missing home Pap (unbound), wrong foreign
  shape) and every fault stays a fault
  (division-by-zero
  and negative-literal simulations never produce values);
  tampered/constant canaries, source mismatches, and unknown
  statuses fail closed; truncated assemblies never exit 0.

Zero benchmark-name special-casing is used anywhere (INV-QUAL-006):
no triad benchmark id appears as a code literal on the lowering
path; Notes cite tiers and families, never quoted benchmark ids.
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
EDITED = (CILAST, CHECK, RTSGEN, LOWERER)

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

# The six Note definitions this slice adds to the lowerer.
NEW_NOTES = [
    "Foreign Encode-Double Calls",
    "Unboxed Element Lanes",
    "Scalar Bit Operations",
    "Unboxed Float Transcendentals and Decoding",
    "Pointer Arithmetic on Interior Addresses",
    "Divergence Raisers",
]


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
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="mb-clr-tier4-opt-")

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


class RegressionTier4OptTests(unittest.TestCase):
    """regression leg: every shape this slice repairs is pinned present."""

    def test_new_notes_defined(self) -> None:
        """The six slice Notes are defined in the lowerer (INV-QUAL-004:
        every definition the triad cites must exist)."""
        text = LOWERER.read_text(encoding="utf-8")
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(f"-- Note [{note}]", text)

    def test_mathf_site_present(self) -> None:
        """The single-precision transcendental lane has its BCL site."""
        text = CILAST.read_text(encoding="utf-8")
        self.assertIn("sysMathF", text)
        self.assertIn('mscorlibRef "System" "MathF"', text)

    def test_freeze_object_lane_snapshot_present(self) -> None:
        """``Freeze`` copies the object lane alongside the bytes (the
        frozen-``Addr#``/``StablePtr#`` fix in ``GhcClrRtsGen``)."""
        text = RTSGEN.read_text(encoding="utf-8")
        self.assertIn("freeze$obj", text)
        self.assertIn("byteArrayObuf", text)

    def test_word8_offaddr_row_present(self) -> None:
        """The ``Word8`` family admits the plain address-relative row.

        Before the fix this row read ``[ElOffAddrAs]`` only, so
        ``indexWord8OffAddr#`` (and its ``read``/``write`` siblings)
        refused as an unknown primop and ``t4o_addrAlias`` failed.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('("Word8", 1, ElWord, [ElOffAddr, ElOffAddrAs])', text)

    def test_word8_lone_as_row_absent(self) -> None:
        """The old Word8 row spelling (``As``-only) is gone: leaving it
        would reintroduce the ``*Word8OffAddr#`` refusals on every
        address-relative ``Word8`` access."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertNotIn('("Word8", 1, ElWord, [ElOffAddrAs])', text)

    def test_lane_entry_points_present(self) -> None:
        """Table-driven dispatch and lowering entry points exist (no
        per-primop special cases on the admission path)."""
        text = LOWERER.read_text(encoding="utf-8")
        for symbol in ("elemLaneTable", "lookupElemLane", "isAddrElemOp",
                       "isAddrIndexOp", "isAddrMemOp", "lowerAddrIndexOp",
                       "lowerAddrMemOp", "laneSubOff", "decomposeAddr",
                       "stripAddrState",
                       "isWordBitOp", "lowerWordBitOp",
                       "isEncodeDoubleCall", "lowerEncodeDouble",
                       "lowerDivRaise"):
            with self.subTest(symbol=symbol):
                self.assertIn(symbol, text)

    def test_strict_home_pap_arm_present(self) -> None:
        """Strict call-position under-application consults the home
        Pap table (the multi-arg home-Pap repair): the ``LT`` arm
        without the leniency guard must still exist, so ``t4o_pap``
        and ``t4o_mapPap`` lower instead of refusing."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("A home closure under-applied in call position builds its",
                      text)
        self.assertIn('t4oMissingPap', CHECK.read_text(encoding="utf-8"))

    def test_sim_mul_wraps_present(self) -> None:
        """The simulator models unchecked ``mul`` wraparound (the
        software population count overflows ``int64`` by
        construction): ``OMul`` routes to ``mulWrap``, while
        add/sub/div keep their range guards."""
        text = SIMORACLE.read_text(encoding="utf-8")
        self.assertIn("mulWrap", text)
        self.assertIn("OMul -> mulWrap", text)
        self.assertIn("software population-count widening multiply", text)

    def test_tier4_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier4-opt`` leg and its kernel tables
        exist with the exact triad counts (26 simulated goldens, 6
        structural shapes, 7 lowering refusals, 2 fail-closed
        simulations)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("legMbClrTier4Opt", text)
        self.assertIn('"mb-clr-tier4-opt"', text)
        self.assertEqual(len(re.findall(r'\("t4o_\w+", -?\d+\)', text)), 26,
                         msg="t4oSimPositives must hold exactly 26 goldens")
        self.assertIn('"t4o_sqrt", ["Sqrt"]', text)
        self.assertNotIn("LeadingZeroCount",
                         NegativeFailClosedTests._tier4_section())

    def test_spot_goldens_pinned(self) -> None:
        """Spot simulation goldens (regression anchors: these exact
        values failed or refused before the slice)."""
        text = CHECK.read_text(encoding="utf-8")
        for golden in ('("t4o_bswap64", 578437695752307201)',
                       '("t4o_clz", 63)',
                       '("t4o_ctz", 0)',
                       '("t4o_popcnt", 3)',
                       '("t4o_addrAlias", 171)',
                       '("t4o_addrRead", 171)',
                       '("t4o_freeze", 171)',
                       '("t4o_mapPap", 11)',
                       '("t4o_qrIntQ", 14)'):
            with self.subTest(golden=golden):
                self.assertIn(golden, text)

    def test_regression_coverage_comment_names_word8_gap(self) -> None:
        """The leg header records the ``Word8OffAddr#`` gap alongside
        the older bypass defects (the contract future regressions are
        checked against)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn("indexWord8OffAddr#", text)
        self.assertIn("no\n-- element-lane row", text)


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
        """INV-QUAL-004: every ``See Note`` reference in the four
        edited files resolves to a ``Note`` definition (whitespace-
        and line-wrap-insensitive)."""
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

    def test_structural_bcl_members_pinned(self) -> None:
        """Structural positives assert the exact BCL member each
        external lane must carry (the simulator cannot execute
        externals, so these lanes prove shape plus verification)."""
        text = CHECK.read_text(encoding="utf-8")
        for member in ("Sqrt", "Add", "BitConverter", "ScaleB", "SetObj"):
            with self.subTest(member=member):
                self.assertIn(f'"{member}"', text)

    def test_word8_offaddr_spellings_generated(self) -> None:
        """The ``elemName`` spelling rule admits exactly the
        ``Word8OffAddr#`` trio (mirrors ``elemName ElIndex/ElRead/
        ElWrite ElOffAddr "Word8"`` so a table-shape regression that
        drops the row fails here, not silently downstream). The
        index and write siblings are kernel-covered; the read
        sibling is admitted by the same row (``t4o_addrRead`` covers
        it end to end in the leg)."""
        src = LOWERER.read_text(encoding="utf-8")
        match = re.search(
            r'\(\"Word8\", 1, ElWord, \[([^\]]+)\]\)', src)
        self.assertIsNotNone(match, msg="Word8 elemSpecs row missing")
        row_srcs = [part.strip() for part in match.group(1).split(",")]
        self.assertIn("ElOffAddr", row_srcs)
        generated = {prefix + "Word8OffAddr#"
                     for prefix in ("index", "read", "write")
                     if "ElOffAddr" in row_srcs}
        self.assertEqual(generated,
                         {"indexWord8OffAddr#", "readWord8OffAddr#",
                          "writeWord8OffAddr#"})
        check = CHECK.read_text(encoding="utf-8")
        for stem in ("indexWord8OffAddr#", "readWord8OffAddr#",
                     "writeWord8OffAddr#"):
            with self.subTest(primop=stem):
                self.assertIn(stem, check)

    def test_doc_shape_pins_fallback_row(self) -> None:
        """The synthetic doc stays on the ``clr-kernels`` shape with
        empty constructor tables, so the ``(,)`` pair kernel keeps
        proving the ``RuntimeConSpec`` fallback row."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn('"clr-kernels"', text)
        self.assertIn("RuntimeConSpec", text)


class LiveWallWerrorTests(unittest.TestCase):
    """positive (+) leg, live: the repo gate builds and the tier-4 leg passes."""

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

    def test_tier4_opt_leg_passes(self) -> None:
        """The full in-tree gate runs and ``mb-clr-tier4-opt`` passes
        with the exact triad evidence (26 simulated goldens, 6
        structural shapes, 7 lowering refusals, 2 fail-closed
        simulations). Legs outside this slice may fail only when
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
        match = re.search(r"^Pass: mb-clr-tier4-opt -- (.*)$", combined,
                          re.MULTILINE)
        self.assertIsNotNone(match,
                             msg="tier-4 leg verdict missing:\n"
                             + combined[-4000:])
        evidence = match.group(1)
        for fragment in ("simPositives=26", "structural=6",
                         "lowerNegatives=7", "simNegatives=2"):
            self.assertIn(fragment, evidence)
        failing = set(re.findall(r"^Fail: (\S+)", combined, re.MULTILINE))
        new_failures = failing - self.KNOWN_FAILING
        self.assertEqual(new_failures, set(),
                         msg="new leg failures outside the audited set:\n"
                         + sorted(new_failures).__repr__() + "\n"
                         + combined[-4000:])


class LiveDotnetTenTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg, live: the .NET 10 execution host is pinned."""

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

    def test_hs_to_clr_wordbitops_compiles(self) -> None:
        """A representative ``.hs`` compiles to a verified ``.dll``
        through the real pipeline (``GHC -> StgToMstg -> MstgLint ->
        MstgOpt -> CIL``): ``word-bitops`` exercises the new
        ``clz#``/``ctz#``/``popCnt#`` scalar lanes, so a lane
        regression refuses here instead of pairing silently."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        if not driver_is_fresh():
            self.skipTest("canonical-multibackend-compile predates the "
                          "tier-4 slice; rebuild via "
                          "make canonical-multibackend-build")
        ghc, compiler, _ = tools
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        for variant in ("direct", "wrapper"):
            with self.subTest(variant=variant):
                cell = triad_cell("tier2", "word-bitops", variant)
                with tempfile.TemporaryDirectory(
                        prefix=f"mb-clr-tier4-{variant}-") as tmp:
                    work = Path(tmp)
                    out = work / "target.dll"
                    cmd = [compiler, "--target", "clr",
                           "--source", str(cell["source"]),
                           "--harness-dir", str(HARNESS_DIR),
                           "--out", str(out),
                           "--workdir", str(work / "target-work"),
                           "--libdir", libdir]
                    try:
                        proc = subprocess.run(cmd, capture_output=True,
                                              timeout=RUN_TIMEOUT)
                    except subprocess.TimeoutExpired:
                        self.fail(f"{variant}: target compile timed out")
                    combined = ((proc.stdout or b"")
                                .decode("utf-8", "replace")
                                + (proc.stderr or b"")
                                .decode("utf-8", "replace"))
                    self.assertEqual(proc.returncode, 0,
                                     msg=f"{variant} refused: "
                                     f"{combined[:2000]}")
                    self.assertNotIn("unsupported-canonical-gap", combined,
                                     msg=f"{variant} gapped: "
                                     f"{combined[:500]}")
                    for fixed in ("clz#", "ctz#", "popCnt#", "realWorld#",
                                  "primop arity mismatch"):
                        self.assertNotIn(fixed, combined,
                                         msg=f"{variant}: fixed shape recurs: "
                                         f"{combined[:500]}")
                    self.assertTrue(out.is_file(),
                                    msg=f"{variant}: no target.dll")

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A truncated CLR image cannot execute: fail closed, never
        exit 0 (the negative image of the verified-``.dll`` claim)."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        if not driver_is_fresh():
            self.skipTest("canonical-multibackend-compile predates the "
                          "tier-4 slice; rebuild via "
                          "make canonical-multibackend-build")
        ghc, _, dotnet = tools
        args = make_args(ghc, tools[1], dotnet, "tier1")
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        cell, cells_root = self.run_triad_cell("tier1", "tail-sum", "int64",
                                               args, "corrupt")
        if cell["status"] != cmb.STATUS_PAIRED:
            self.skipTest(f"tail-sum/int64 does not pair here "
                          f"(status={cell['status']}); "
                          f"corrupt-image leg needs a paired baseline")
        dlls = list(cells_root.rglob("target.dll"))
        self.assertTrue(dlls, msg="no target.dll under cells root")
        corrupt = self.live_work("corrupt") / "corrupt.dll"
        data = dlls[0].read_bytes()
        corrupt.write_bytes(data[:max(1, len(data) // 2)])
        try:
            proc = subprocess.run([dotnet, str(corrupt), "--seed=1"],
                                  capture_output=True, timeout=RUN_TIMEOUT)
        except subprocess.TimeoutExpired:
            return
        self.assertNotEqual(proc.returncode, 0,
                            msg="corrupt CLR assembly must not exit 0")


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: corrupt/cheating claims refuse closed."""

    def test_refusal_taxonomy_pinned(self) -> None:
        """The seven lowering negatives keep their exact refusal
        classes (unknown primop, bad arity three times including the
        two new ``Word8OffAddr#`` cases, an uppercase-hex literal,
        a missing home Pap (unbound), wrong foreign shape)."""
        text = CHECK.read_text(encoding="utf-8")
        for label, cls in (("unknown primop stays loud", "unknown-primop"),
                           ("bad arity stays loud", "primop-arity"),
                           ("Word8 OffAddr bad arity stays loud",
                            "primop-arity"),
                           ("Word8 OffAddr int tail stays loud",
                            "primop-arity"),
                           ("Uppercase double bits stay loud",
                            "internal-error"),
                           ("Missing home Pap stays loud",
                            "unbound"),
                           ("wrong foreign shape stays loud", "foreign")):
            with self.subTest(label=label):
                self.assertIn(f'("{label}", "{cls}"', text)

    def test_sim_negatives_are_faults(self) -> None:
        """Division-by-zero and negative-literal simulations are
        pinned as fail-closed simulations (fault evidence, never a
        value)."""
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn('t4oSimNegatives = ["t4o_divZero", "t4o_crossMinus"]',
                      text)

    def test_divergence_raisers_lower(self) -> None:
        """``raiseDivZero#``/``raiseOverflow#``/``raiseUnderflow#``
        lower through the divergence-raiser lane (fail loudly, never
        produce a value)."""
        text = LOWERER.read_text(encoding="utf-8")
        for raiser in ("raiseDivZero#", "raiseOverflow#",
                       "raiseUnderflow#"):
            with self.subTest(raiser=raiser):
                self.assertIn(f'"{raiser}"', text)

    @staticmethod
    def _tier4_section() -> str:
        """The tier-4 slice region of the leg file (section header to
        the next divider): the pre-existing kernel suite elsewhere in
        the file (``tak``, ``nqueens``, ...) predates this slice and
        is out of scope."""
        lines = CHECK.read_text(encoding="utf-8").splitlines(keepends=True)
        start = next(i for i, line in enumerate(lines)
                     if "Tier-4 float/memory/address slice" in line)
        end = next(i for i, line in enumerate(lines)
                   if i > start and re.match(r"^-- -+$", line))
        return "".join(lines[start:end])

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the lowering
        # path or in the tier-4 slice region. Quoted
        # cross-references in comments would match too, so Notes cite
        # tiers/families without quoting benchmark ids.
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall)"')
        with self.subTest(path=LOWERER.name):
            hits = quoted.findall(LOWERER.read_text(encoding="utf-8"))
            self.assertEqual(hits, [],
                             msg=f"benchmark literals in {LOWERER.name}: "
                             f"{hits[:5]}")
        with self.subTest(path="CilDllWriterCheck.hs[tier-4]"):
            hits = quoted.findall(self._tier4_section())
            self.assertEqual(hits, [],
                             msg="benchmark literals in tier-4 section: "
                             f"{hits[:5]}")

    def test_tampered_target_stdout_fails_canary(self) -> None:
        """A target stdout differing from native GHC fails the canary."""
        passed, reason = cmb.verify_seeded_canary(
            {1: b"result 42\n", 2: b"result 43\n"},
            {1: b"result 42\n", 2: b"TAMPERED\n"})
        self.assertFalse(passed)
        self.assertIn("seed 2", reason)

    def test_constant_stdout_is_prebaking_suspect(self) -> None:
        """Seed-ignoring (constant) output fails closed on both sides."""
        for native, target in (({1: b"same\n", 2: b"same\n"},
                               {1: b"same\n", 2: b"same\n"}),
                              ({1: b"a\n", 2: b"b\n"},
                               {1: b"flat\n", 2: b"flat\n"})):
            passed, _ = cmb.verify_seeded_canary(native, target)
            self.assertFalse(passed)

    def test_source_pairing_mismatch_raises(self) -> None:
        """Mismatched or missing source hashes refuse pairing loudly."""
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, "b" * 64)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(None, "b" * 64)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, None)

    def test_unknown_status_maps_to_compile_error(self) -> None:
        """An unrecognized cell status fails closed to compile_error."""
        self.assertEqual(cmb.cell_verdict("bogus-status"), "compile_error")
        self.assertEqual(cmb.cell_verdict(None), "compile_error")
