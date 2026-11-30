# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend .NET 10 Tier 1-2 triad (INV-QUAL-007).

Covers the Batch 70 Slot 8 retained ``mb-dotnet`` slice: general .NET 10
IL-verification (``InvalidProgramException``) and missing-primop lowerings
across the Tier 1-2 canonical benchmarks (``nqueens``, ``tail-sum``,
``primes``, ``word-bitops``, ``carry-overflow``,
``bytearray-compare-copy``).

Defects fixed in this slice (``native-hs/clr/JstgToCil.hs`` primop and
list/power workers; ``native-hs/mstg/MstgAst.hs`` closure-parameter fix;
``native-hs/mstg/MstgOptGeneral.hs`` fusion capture-list refresh):

1. Missing 64-bit word-bitop primops: ``byteSwap64#``, ``popCnt64#``,
   ``clz64#`` and ``ctz64#`` had no lowering, so ``tier2/word-bitops``
   (direct variant) refused at compile time. The fix adds
   ``lowerByteSwap64``/``lowerPopCnt64``/``lowerClz64``/``lowerCtz64``
   over a shared single-spill ``wordLane`` and a shared narrowing-sum
   ``popCntCode`` sequence (Hacker's Delight), verified against pinned
   native GHC on ``0``, ``1``, extrema and limb-boundary values.
2. Missing canonical list/power workers: ``GHC.Internal.List.$wunsafeTake``
   (``take`` in ``nqueens``), ``GHC.Internal.Real.$w$spowImpl`` /
   ``$w$spowImpl1`` (``(^)``) and the floated empty-list error closures
   ``GHC.Internal.List.lvl`` (``tail``) / ``cycle1`` (``cycle``) survive
   ``-O2`` with no exposed unfolding, so canonical programs referenced
   them as unlowered external calls. The fix matches them exactly in
   ``matchCanonBuiltin`` and lowers them per the pinned library
   semantics (see Note [Canonical List and Power Workers]).
3. Unverifiable ``Integer`` limb fold: ``unboxCell`` kept the
   ``GhcByteArray`` limb buffer in an ``object``-typed slot, but the
   ``GetLen``/``GetWord`` helpers resolve by exact signature, so the
   host verifier rejected the method at JIT time with
   ``InvalidProgramException``; the negative-limb path additionally
   passed a raw ``int64`` to ``BigNatAdd`` (and double-wrapped the
   carrier), misaligning the call-site stack. The fix types the slot
   ``TClass byteArrayRef`` with a single narrowing ``castclass`` at
   the store; each fold path converts once, adds ``2^64`` on the
   negative path only, and spills through the single shared join
   point into ``limbSlot``.
4. Depth-budget exhaustion on deep tail loops: every self-call passed
   ``depth+1``, so ``tier1/tail-sum`` and ``tier2/primes`` workers
   (object lanes, thousands deep) died with an uncaught
   ``BounceException`` once ``depth`` reached ``maxClrDirectDepth``.
   The integrated fix is the upstream back-edge design (see Note
   [Tail cycles and depth threading]): a direct self-tail call
   compiles to a CIL loop back-edge (``emitSelfLoop``) that retains
   no frame and consumes no budget on any lane; remaining
   tail-position calls into the depth set keep ``tail.`` with the
   threaded token unchanged (``tailEdge``), leave method-terminally
   via ``endArm``, and ``fixTailCalls`` strips every other prefix
   (see Note [Tail call verification]). No tail loop can burn
   budget, on any lane.
5. Closure parameters reported as free (``native-hs/mstg/MstgAst.hs``):
   ``freeVarsRhsSet`` reported a closure's parameters as free at its
   definition site, so once capture lists were recomputed bottom-up,
   every enclosing closure declared the nested join's parameters and
   the pipeline failed closed (``closure free variable out of scope``
   on ``BenchmarkHarness`` for every Tier 1-2 cell). The fix subtracts
   the parameter set from the closure's frees.
6. Boxed conversion inputs passed through as ``object``: the
   ``convDomain`` catch-all returned ``TObject`` for a boxed conversion
   input, so a lambda-lifted free variable (``object``-typed after
   ``boxCanon`` widening) flowed into the scalar conversion sequence as
   a live reference. The fix unboxes through ``convBoxedSource``
   (``Int64`` for integer-family, ``Double`` for float/double-family,
   ``Int32`` for ``castWord32ToFloat#``) and fails closed in
   ``coerceTo`` otherwise.
7. Stale capture lists after fusion substitution
   (``native-hs/mstg/MstgOptGeneral.hs``): every fusion substitution
   (R-join ``inlineJoinSite``, R1 ``substVarExpr``, the R2 sink, R5
   projection, case floating) rewrote nested closure bodies while
   preserving their declared capture lists, so a removed binder stranded
   in some nested list and the pipeline failed closed (``closure free
   variable out of scope`` on ``tier2/bytearray-compare-copy``, whose
   single-use joins inline inside nested closures). The fix
   (``refreshFrees``, see Note [Capture-List Refresh After Fusion])
   recomputes every closure's local declared list bottom-up at the end
   of every fusion iteration as exactly the locals free in its body
   minus its parameters, preserving declared globals verbatim.

Test triad (INV-QUAL-007):

* Regression: each exact pre-fix shape is asserted absent and the
  fixed shape present; the live Tier 1-2 CLR cells below are the live
  reproducers (they cannot pair while any defect is present).
* Positive (+): valid lowering shapes are present and the live CLR
  cells pair with byte-identical stdout plus a passing 2-seed canary
  against pinned native GHC; every paired image is ``ilverify``-clean
  where the verifier is installed.
* Negative (-): tampered/constant canaries, SHA mismatches, unknown
  statuses and corrupt assemblies refuse deterministically (fail
  closed, no pairing, no ratio).
"""

from __future__ import annotations

import argparse
import glob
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
MSTG_AST = ROOT / "native-hs" / "mstg" / "MstgAst.hs"
MSTG_OPT = ROOT / "native-hs" / "mstg" / "MstgOptGeneral.hs"
COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUN_TIMEOUT = 600

# (tier, benchmark, variant) cells this triad owns. One representative
# variant per benchmark keeps the live matrix bounded; word-bitops
# exercises both lanes because the direct/wrapper split is the point
# of the primop fix.
TRIAD_CELLS: tuple[tuple[str, str, str], ...] = (
    ("tier1", "nqueens", "default"),
    ("tier1", "tail-sum", "int64"),
    ("tier1", "tail-sum", "integer-tail"),
    ("tier2", "primes", "default"),
    ("tier2", "word-bitops", "direct"),
    ("tier2", "word-bitops", "wrapper"),
    ("tier2", "carry-overflow", "default"),
    ("tier2", "bytearray-compare-copy", "eq"),
)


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


def find_ilverify() -> str | None:
    """Resolve an ``ilverify`` IL verifier where installed, else None.

    The SDK does not ship ILVerify; host JIT verification (which
    rejects unverifiable images with ``InvalidProgramException`` at
    run time, failing the live pairing legs below) is the primary
    oracle. This hook runs the external verifier wherever a host
    provides one and skips honestly otherwise.
    """
    return which("ilverify")


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001).

    ``PATH`` order depends on the shell: inside ``nix develop`` plain
    ``ghc`` is the 9.8.4 devshell compiler, which the in-tree
    pipeline honestly refuses (``unsupported-canonical-gap``). Prefer
    a ``9.14`` ``ghc`` on PATH, else fall back to the pinned Nix
    store oracle; return None when neither answers.
    """
    candidates: list[str] = []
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


def live_tools() -> tuple[str, str, str] | None:
    """Return ``(ghc, compiler, dotnet)`` when live CLR execution is
    possible, else None (the live legs skip honestly)."""
    ghc = find_pinned_ghc()
    dotnet = find_dotnet()
    if ghc is None or dotnet is None or not COMPILER.is_file():
        return None
    return (ghc, str(COMPILER), dotnet)


def ghc_libdir(ghc: str) -> str | None:
    """Resolve ``ghc --print-libdir``; None when the toolchain cannot
    answer, in which case the live legs skip honestly."""
    try:
        proc = subprocess.run([ghc, "--print-libdir"], capture_output=True,
                              timeout=60)
        return (proc.stdout or b"").decode("utf-8", "replace").splitlines()[0]
    except (subprocess.TimeoutExpired, IndexError, OSError):
        return None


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
    """One class-scoped scratch dir shared by a class's live CLR legs.

    Every live leg still compiles and executes in its own disjoint
    per-cell subdirectory, so cells stay isolated and deterministic;
    sharing only the parent directory avoids recreating the OS
    temporary directory per benchmark.
    """

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="mb-dotnet-tier12-")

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


class RegressionWordPrimopTests(unittest.TestCase):
    """regression leg: the 64-bit word-bitop primops lower."""

    def test_word_lane_and_popcnt_sequence_present(self) -> None:
        """The shared spill lane and narrowing-sum sequence exist.

        Both ``popCnt64#`` and the ``clz64#``/``ctz64#`` counters are
        built on ``wordLane`` (one spill) and ``popCntCode``
        (Hacker's Delight narrowing sums); without them the direct
        ``word-bitops`` variant has no lowering at all.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("wordLane :: Ast.AstArg -> Lower ([CilInstr], Word32)", text)
        self.assertIn("popCntCode :: Word32 -> [CilInstr]", text)
        self.assertIn("0x5555555555555555", text)
        self.assertIn("0x0101010101010101", text)

    def test_all_four_primop_dispatch_arms_present(self) -> None:
        """All four primop names dispatch to their lowerers.

        The pre-fix lowerer had no arm for any of these names, so the
        direct ``word-bitops`` variant refused at compile time with
        an unlowered-primop error.
        """
        text = LOWERER.read_text(encoding="utf-8")
        for primop, lowerer in (("byteSwap64#", "lowerByteSwap64"),
                               ("popCnt64#", "lowerPopCnt64"),
                               ("clz64#", "lowerClz64"),
                               ("ctz64#", "lowerCtz64")):
            self.assertIn(f'"{primop}"', text,
                          msg=f"dispatch arm for {primop} is missing")
            self.assertIn(f"{lowerer} :: [Ast.AstArg] -> Lower (CilType, [CilInstr])",
                          text, msg=f"{lowerer} is missing")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the canonical
        # path. Quoted cross-references in comments would match too,
        # so Notes cite tiers/families without quoting benchmark ids.
        # Disjointness: MstgOptGeneral.hs is owned by a sibling slot
        # and is not asserted on here; this slice owns the CLR lowerer
        # and MstgAst.hs only.
        import re
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz)"')
        hits = quoted.findall(LOWERER.read_text(encoding="utf-8"))
        self.assertEqual(hits, [],
                         msg=f"benchmark literal on canonical path "
                         f"in {LOWERER.name}: {hits[:5]}")


class RegressionCanonWorkerTests(unittest.TestCase):
    """regression leg: the canonical list/power workers lower."""

    def test_canon_builtin_constructors_present(self) -> None:
        """All five worker constructors exist on the sum type."""
        text = LOWERER.read_text(encoding="utf-8")
        for ctor in ("CanonUnsafeTake", "CanonIntPow", "CanonIntegerPow",
                     "CanonTailEmpty", "CanonCycleEmpty"):
            self.assertIn(f"| {ctor}", text,
                          msg=f"{ctor} is missing from CanonBuiltin")

    def test_canon_match_arms_present(self) -> None:
        """The exact (unit, module, name, arity) matches exist.

        These workers survive ``-O2`` with no exposed unfolding, so
        without exact-identity matches the canonical programs that
        reference them (``take`` in nqueens, ``(^)``, ``tail``,
        ``cycle``) fail with unlowered external calls.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("$wunsafeTake", text)
        self.assertIn("$w$spowImpl", text)
        self.assertIn("$w$spowImpl1", text)
        self.assertIn('"lvl"', text)
        self.assertIn('"cycle1"', text)
        self.assertIn("CanonTailEmpty -> lowerListEmpty", text)
        self.assertIn("CanonCycleEmpty -> lowerListEmpty", text)

    def test_power_loop_shared_between_lanes(self) -> None:
        """Both power lanes share one square-and-multiply loop.

        Separate per-lane loop code would risk the Int64 lane and the
        BigNat lane disagreeing on out-of-contract exponents; the
        shared ``powLoop`` keeps the wrapping-arithmetic and
        BigNat-carrier equations identical by construction.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("powLoop :: String -> [CilInstr] -> [CilInstr] -> [CilInstr]",
                      text)
        self.assertIn('powLoop "canon$pow"', text)
        self.assertIn('powLoop "canon$ipow"', text)


class RegressionCanonDedupTests(unittest.TestCase):
    """regression leg: no duplicate ``CanonBuiltin`` constructors.

    The ``integerMod`` entry point was declared twice on the sum type
    (and matched twice), which is a hard GHC compile error, so the
    backend could not build at all. The fix keeps exactly one
    declaration and one match arm.
    """

    def test_no_duplicate_constructors_in_sum_type(self) -> None:
        """Every ``| Canon<Name>`` declaration appears exactly once.

        The check is structural over the ``data CanonBuiltin`` span,
        not a name list, so any future duplicate fails the same way.
        """
        import re
        text = LOWERER.read_text(encoding="utf-8")
        start = text.index("data CanonBuiltin")
        end = text.index("deriving (Eq, Show)", start)
        span = text[start:end]
        ctors = re.findall(r"^\s*\|\s+(Canon\w+)", span, re.MULTILINE)
        self.assertTrue(ctors, msg="no CanonBuiltin constructors found")
        seen: set[str] = set()
        for ctor in ctors:
            self.assertNotIn(ctor, seen,
                             msg=f"duplicate constructor declaration: {ctor}")
            seen.add(ctor)

    def test_integer_mod_declared_matched_and_lowered_once(self) -> None:
        """``integerMod`` keeps one declaration, one match, one lowering.

        The boxed ``integerMod`` entry point has a single
        (unit, module, name, arity) identity, so exactly one match arm
        is both necessary and sufficient; the lowering projects the
        floored-remainder carrier through ``lowerIntegerMod``.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertEqual(text.count("-> Just CanonIntegerMod"), 1,
                         msg="integerMod must match exactly once")
        self.assertIn("CanonIntegerMod -> lowerIntegerMod", text)


class RegressionIntegerFoldTests(unittest.TestCase):
    """regression leg: the Integer limb fold verifies on .NET 10."""

    def test_limb_buffer_slot_carries_bytearray_class(self) -> None:
        """The fold buffer slot is typed ``GhcByteArray``, not object.

        The ``GetLen``/``GetWord`` helpers resolve by exact MemberRef
        signature; an ``object``-typed argument fails host
        verification with ``InvalidProgramException`` at JIT time.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("bufSlot <- freshSlot (TClass byteArrayRef)", text)
        self.assertIn("ICastClass (TClass byteArrayRef), IStLoc bufSlot", text)
        self.assertNotIn("bufSlot <- freshSlot TObject", text,
                         msg="untyped limb buffer must not remain")

    def test_negative_limb_accumulates_without_rewrap(self) -> None:
        """A negative limb joins the fold already wrapped, spilled once.

        The pre-fix sequence passed the raw ``int64`` limb to
        ``BigNatAdd`` (misaligned call-site stack); the interim
        sequence converted the shared fallthrough a second time,
        double-converting the non-negative path. The integrated shape
        converts once per path, adds ``2^64`` on the negative path
        only, and spills through the single shared join point, so
        each path leaves exactly one carrier for ``joinL`` to store.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            "ICall bigNatFromInt64, ILdLoc twoSlot, ICall bigNatAdd",
            text)
        self.assertIn("IBr joinL", text)
        self.assertNotIn(
            "ICall bigNatFromInt64, IStLoc limbSlot", text,
            msg="shared spill must not double-convert either path")


class RegressionTailDepthTests(unittest.TestCase):
    """regression leg: deep tail loops keep the depth budget exact."""

    def test_self_tail_loops_consume_no_budget(self) -> None:
        """Direct self-tail calls compile to CIL back-edges.

        The pre-fix guard admitted only scalar lanes to ``tail.``
        self-calls, so object-lane workers (tail-sum, primes) never
        kept ``tail.``. The integrated upstream design (see Note
        [Tail cycles and depth threading]) removes the lane question
        entirely: a direct self-tail call in tail position becomes a
        loop back-edge (``emitSelfLoop``) that reassigns the parameter
        slots and branches to the method head, consuming neither
        stack nor budget on any lane.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            "emitSelfLoop :: Label -> CilType -> Word32 -> [CilType]",
            text)
        self.assertIn("(Just loopL, True, True) ->", text)
        self.assertIn("tailEdge = leTail env && workerTarget", text)
        self.assertNotIn("isTailArgType", text,
                         msg="lane gating is superseded by back-edges")

    def test_tail_edges_thread_depth_unchanged(self) -> None:
        """Tail edges reuse the incoming depth token; others count.

        Passing ``depth+1`` on a call that releases its frame burns
        budget for no live frame; thousands-deep tail loops
        (tail-sum, primes) then die uncaught at ``maxClrDirectDepth``.
        The integrated design threads the incoming token unchanged on
        tail edges, counts ``depth+1`` only on frame-growing calls,
        ends method-terminal tails directly (``endArm``), and strips
        every other ``tail.`` prefix (see Note [Tail call
        verification]).
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("Note [Tail call verification]", text)
        self.assertIn("endArm :: Label -> [CilInstr] -> [CilInstr]", text)
        self.assertIn("fixTailCalls (ITail c : IRet : rest)", text)
        self.assertIn("then return [ILdArg (leDepthIdx env)]", text)
        self.assertNotIn("shedSleds", text,
                         msg="sled shedding is superseded by endArm")
        self.assertNotIn("isLabelsThenRet", text,
                         msg="epilogue sniffing is superseded by endArm")
        self.assertNotIn("Note [Tail call depth accounting]", text,
                         msg="token-reuse note is superseded by back-edges")


# NOTE (disjointness): the fusion capture-list refresh (``refreshFrees``
# in MstgOptGeneral.hs, see Note [Capture-List Refresh After Fusion])
# landed in this slice because the ``tier2/bytearray-compare-copy`` live
# leg cannot pair without it; this slice also covers the MstgAst.hs
# parameter-subtraction primitive the refresh builds on. No other
# MstgOptGeneral.hs rule behavior is in scope here.


class RegressionFreeVarsParamTests(unittest.TestCase):
    """regression leg: closure parameters are not free variables.

    The pre-fix ``freeVarsRhsSet`` reported a closure's parameters as
    free at its definition site, so once ``refreshFreesItem``
    recomputed declared capture lists bottom-up, every enclosing
    closure declared the nested join's parameters and ``strict-fusion``
    failed closed (``closure free variable out of scope`` on
    ``BenchmarkHarness`` for every Tier 1-2 cell). The live
    ``tier1/tail-sum`` CLR cell below is the live reproducer: the
    harness module is linked into every cell, so no cell can pair
    while the parameters leak.
    """

    def test_closure_case_subtracts_parameters(self) -> None:
        """The ``MClosure`` case reports frees minus parameters.

        A parameter binds its closure's body, so it can never appear
        in an outer scope; reporting it as free leaks it outward.
        """
        text = MSTG_AST.read_text(encoding="utf-8")
        start = text.index("freeVarsRhsSet :: MstgRhs -> Set.Set MstgIdent")
        body = text[start:start + 1200]
        self.assertIn("MClosure _ _ free args body", body,
                      msg="the closure case must name its parameters")
        self.assertIn("`Set.difference` Set.fromList (map binderIdent args)",
                      body,
                      msg="parameters must be subtracted from rhs frees")

    def test_param_leak_shape_absent(self) -> None:
        """The old wildcard-argument shape is gone.

        The pre-fix line ignored the parameter list entirely, unioning
        the declared list with the raw body frees (parameters
        included).
        """
        text = MSTG_AST.read_text(encoding="utf-8")
        self.assertNotIn(
            "MClosure _ _ free _ body _ _ -> Set.fromList free",
            text, msg="parameter-ignoring rhs frees must not remain")

class RegressionCaptureRefreshTests(unittest.TestCase):
    """regression leg: fusion refreshes stale capture lists.

    Every fusion substitution rewrites nested closure bodies while
    preserving their declared capture lists, so a removed binder strands
    in some nested list and the pipeline fails closed (``closure free
    variable out of scope`` on ``tier2/bytearray-compare-copy``). The
    live ``tier2/bytearray-compare-copy`` CLR cell below is the live
    reproducer; these legs pin the static shape of the fix.
    """

    def test_refresh_frees_present_and_wired(self) -> None:
        """The bottom-up refresh exists and runs in both fixpoints.

        Without the end-of-iteration recompute, the R-join inline of a
        join point used inside a nested closure strands the removed
        binder in that closure's declared list.
        """
        text = MSTG_OPT.read_text(encoding="utf-8")
        self.assertIn("Note [Capture-List Refresh After Fusion]", text)
        self.assertIn("refreshFrees :: MstgModule -> MstgModule", text)
        self.assertIn("m2 = refreshFrees (fuseOnce m)", text)
        self.assertIn("m2 = refreshFrees (projOnce m)", text)

    def test_refresh_recomputes_locals_preserves_globals(self) -> None:
        """Locals are recomputed from the body; globals are kept.

        The local declared list must be exactly the locals free in the
        refreshed body minus parameters (a union with the stale list
        would keep the stranded binder); declared globals need no
        capture and stay verbatim.
        """
        text = MSTG_OPT.read_text(encoding="utf-8")
        self.assertIn("`Set.difference` params", text)
        self.assertIn("filter (not . isLocalIdent) free", text)
        self.assertIn("Set.toAscList locals ++ globals", text)


class RegressionBoxedConvTests(unittest.TestCase):
    """regression leg: conversion primops unbox lifted captures.

    The pre-fix ``convDomain`` catch-all returned ``TObject`` for a
    boxed conversion input, so a lambda-lifted free variable (which
    rides lifted-method parameters as ``object`` after ``boxCanon``
    widening) flowed through the conversion sequence -- and into its
    consumer -- as a live object reference while ``TInt64`` was
    claimed. Full-trust CLR execution then xored the reference bits
    instead of failing, and ``tier1/tail-sum`` (both variants)
    mismatched native stdout deterministically with no crash and no
    ``InvalidProgramException``. The live ``tier1/tail-sum`` CLR
    cells below are the live reproducers: the loop seed is captured
    by the worker join point and converted by ``int64ToWord64#`` on
    every iteration, so no seed-carrying cell can pair while boxed
    inputs pass through.
    """

    def test_boxed_source_mapping_present(self) -> None:
        """``convBoxedSource`` maps boxed inputs to scalar lanes.

        Integer-family conversions unbox the canonical ``Int64``
        carrier; float/double sources unbox ``Double``; the 32-bit
        bit-cast narrows first. A catch-all ``TObject`` return would
        reintroduce the silent reference-into-scalar-IL miscompile.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("convBoxedSource :: String -> CilType", text)
        self.assertIn('"double2Int#"', text)
        self.assertIn('"float2Int#"', text)
        self.assertIn('"castDoubleToWord64#"', text)
        self.assertIn('name == "castWord32ToFloat#"', text)
        self.assertIn("| otherwise = TInt64", text)

    def test_domain_fallback_unboxes_instead_of_passing_through(self) -> None:
        """The ``convDomain`` fallback no longer claims ``TObject``.

        The pre-fix fallback passed any boxed value straight into the
        conversion sequence. The fixed fallback unboxes through
        ``convBoxedSource``; anything unboxable fails closed in
        ``coerceTo`` instead.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("convDomain prim _ = convBoxedSource prim", text)
        self.assertNotIn(
            "convDomain _ _ = TObject",
            text, msg="object pass-through fallback must not remain")


class PositiveTier12LiveTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg: Tier 1-2 CLR cells pair byte-identically."""

    def _pair_and_prove(self, tier: str, benchmark: str, variant: str,
                        args: argparse.Namespace, tag: str) -> dict:
        cell, cells_root = self.run_triad_cell(tier, benchmark, variant,
                                               args, tag)
        self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                         msg=f"{tier}/{benchmark}/{variant} did not pair: "
                         f"{cell.get('note')}")
        self.assertTrue(cell["stdout_byte_identical"],
                        msg=f"{tag}: CLR/native stdout diverged")
        self.assertTrue(cell["seeded_canary_passed"],
                        msg=f"{tag}: seeded canary failed: "
                        f"{cell.get('seeded_canary_note')}")
        self.assertIsNotNone(cell.get("canonical_source_sha256"),
                             msg=f"{tag}: missing source provenance")
        dlls = sorted(cells_root.rglob("target.dll"))
        self.assertTrue(dlls, msg=f"{tag}: no target.dll under {cells_root}")
        ilverify = find_ilverify()
        if ilverify is not None:
            proc = subprocess.run([ilverify, str(dlls[0])],
                                  capture_output=True, timeout=RUN_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                msg=f"{tag}: ilverify rejected {dlls[0].name}: "
                + (proc.stderr or b"").decode("utf-8", "replace")[:1000])
        else:
            print("verifier ilverify: unavailable; host-JIT pairing is "
                  "the verification oracle (unverifiable IL dies with "
                  "InvalidProgramException and cannot pair)")
        return cell

    def test_live_tier1_cells_pair(self) -> None:
        """Live valid-corpus proof: nqueens + both tail-sum variants."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet, "tier1")
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        for tier, benchmark, variant in (("tier1", "nqueens", "default"),
                                        ("tier1", "tail-sum", "int64"),
                                        ("tier1", "tail-sum", "integer-tail")):
            with self.subTest(benchmark=benchmark, variant=variant):
                self._pair_and_prove(tier, benchmark, variant, args,
                                     f"{benchmark}-{variant}")

    def test_live_tier2_cells_pair(self) -> None:
        """Live valid-corpus proof: primes/word-bitops/carry/bytearray."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet, "tier2")
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        for tier, benchmark, variant in (
                ("tier2", "primes", "default"),
                ("tier2", "word-bitops", "direct"),
                ("tier2", "word-bitops", "wrapper"),
                ("tier2", "carry-overflow", "default"),
                ("tier2", "bytearray-compare-copy", "eq")):
            with self.subTest(benchmark=benchmark, variant=variant):
                self._pair_and_prove(tier, benchmark, variant, args,
                                     f"{benchmark}-{variant}")

    def test_execution_honesty_reports_toolchain(self) -> None:
        """Execution honesty: dotnet/ilverify availability recorded.

        Live CLR execution runs only when the pinned toolchain is
        installed; this leg records what was found so a green run
        without live legs cannot be mistaken for live coverage.
        """
        record = {
            "dotnet": find_dotnet() or "unavailable",
            "ilverify": find_ilverify() or "unavailable",
            "compiler": str(COMPILER) if COMPILER.is_file() else "unbuilt",
        }
        if live_tools() is None:
            self.skipTest(f"live CLR unavailable: {record}")
        self.assertNotEqual(record["dotnet"], "unavailable")


class NegativeRefusalTests(SharedLiveWorkdir, unittest.TestCase):
    """negative (-) leg: corrupt/cheating CLR claims refuse closed."""

    def test_tampered_target_stdout_fails_canary(self) -> None:
        """A target stdout differing from native GHC fails the canary.

        This is the anti-substitution guard: a CLR image that prints
        anything other than the exact native bytes on any seed is
        refused (False), never paired.
        """
        passed, reason = cmb.verify_seeded_canary(
            {1: b"result 42\n", 2: b"result 43\n"},
            {1: b"result 42\n", 2: b"TAMPERED\n"})
        self.assertFalse(passed)
        self.assertIn("seed 2", reason)

    def test_constant_stdout_is_prebaking_suspect(self) -> None:
        """Seed-ignoring (constant) output fails closed on both sides.

        A CLR image that ignores its seed -- the classic prebaked-output
        cheat -- can never verify, even when it matches on one seed.
        """
        for native, target in (({1: b"same\n", 2: b"same\n"},
                               {1: b"same\n", 2: b"same\n"}),
                              ({1: b"a\n", 2: b"b\n"},
                               {1: b"flat\n", 2: b"flat\n"})):
            passed, _ = cmb.verify_seeded_canary(native, target)
            self.assertFalse(passed)

    def test_source_pairing_mismatch_raises(self) -> None:
        """Mismatched or missing source hashes refuse pairing loudly.

        A CLR timing may never pair with a native timing from
        different source bytes (INV-TEST-003); the guard raises
        instead of returning a verdict.
        """
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, "b" * 64)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(None, "b" * 64)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, None)

    def test_unknown_status_maps_to_compile_error(self) -> None:
        """An unrecognized cell status fails closed to compile_error.

        No unknown runner outcome may ever read as ``ok`` or
        ``unsupported`` (which would smuggle an unproven ratio).
        """
        self.assertEqual(cmb.cell_verdict("bogus-status"), "compile_error")
        self.assertEqual(cmb.cell_verdict(None), "compile_error")

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A truncated CLR image cannot execute: fail closed, no pairing.

        Malformed assemblies (bit-flip/truncation analog) must die at
        the host loader with a nonzero exit -- never produce stdout
        that could pair against native GHC.
        """
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet, "tier1")
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        cell, cells_root = self.run_triad_cell("tier1", "tail-sum", "int64",
                                               args, "corrupt")
        self.assertEqual(cell["status"], cmb.STATUS_PAIRED)
        artifact = next(cells_root.rglob("target.dll"))
        corrupt = self.live_work("corrupt") / "corrupt.dll"
        data = artifact.read_bytes()
        corrupt.write_bytes(data[:max(1, len(data) // 2)])
        proc = subprocess.run(
            [dotnet, str(corrupt), "--seed=1"], capture_output=True,
            timeout=RUN_TIMEOUT)
        self.assertNotEqual(
            proc.returncode, 0,
            msg="corrupt CLR assembly must not exit 0")


if __name__ == "__main__":
    unittest.main()
