# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend .NET 10 Tier 2-3 atomics/state-token triad (INV-QUAL-007).

Extends the Tier 1-2 ``mb-dotnet`` slice (``test_mb_dotnet_tier12_triad``)
toward Tier 2-3: general ``realWorld#`` state-token erasure plus the
``atomic-primops-cas`` word-lane atomics (``atomicReadIntArray#``,
``casIntArray#``) in ``native-hs/clr/JstgToCil.hs``.

Defects fixed in this slice:

1. Trailing ``realWorld#`` state tokens refused every stateful lowering:
   ``isVoidStateArg`` stripped only ``void#``, so any primop, stateful
   primop, or external call whose STG threads the global ``realWorld#``
   token (library unfoldings such as ``newSTRef``, ``newMVar``,
   ``newEmptyMVar`` thread it explicitly where user-written primop code
   threads ``void#``) failed with an arity mismatch, surfacing as
   ``unknown primop: <name>`` (stateful path) or ``unsupported
   higher-order global: <name>`` (external path, e.g. ``throwIO``,
   ``forkIO2``). The fix strips ``realWorld#`` exactly like ``void#``,
   mirroring ``MstgToJvmClass.isVoidToken`` and the in-file
   ``isClockStateArg`` rule. The token carries no runtime content in
   any spelling, so no previously compiling program changes meaning.
2. Missing atomic word-lane primops: ``atomicReadIntArray#`` and
   ``casIntArray#`` (``tier3/atomic-primops-cas`` CAS loop) had no
   lowering and refused at compile time. The fix adds an
   ``atomicReadIntArray#`` ``statefulCode`` arm over the shared
   ``readWordOp`` word lane and a ``lowerCasIntArray`` read-compare-write
   sequence returning the previously stored value, exactly as the
   native primop specifies. The sequence is single-capability exact
   (this tier has no preemptive scheduler: ``HsThread.Spawn`` verifies
   the child action but never schedules it); true multi-threaded
   atomicity arrives with the scheduler and its memory model.
3. Opaque refusals: a refused primop named only its own name, forcing
   pipeline dumps to recover the offending argument shapes. The strict
   ``lowerPrimStub`` refusal now carries the argument count and each
   argument's variable name (or ``lit``), keeping the
   ``unknown-primop`` prefix classification stable.

Test triad (INV-QUAL-007):

* Regression: each exact pre-fix shape is asserted absent and the fixed
  shape present (``realWorld#`` stripping, both atomic arms, the CAS
  sequence, the enriched refusal).
* Positive (+): valid lowering shapes are present; live CLR legs prove
  no previously pairing cell regressed (byte-identical stdout plus a
  passing 2-seed canary against pinned native GHC) and the repaired
  cells advance past the fixed gaps (compile to a verified ``.dll``;
  execution pairs wherever the tier honestly supports it).
* Negative (-): arity mismatches still refuse deterministically
  (``casIntArray#`` needs exactly four value arguments), tampered /
  constant canaries fail, source mismatches and unknown statuses refuse,
  and corrupt assemblies fail closed (no pairing, no ratio).

Scope notes (honest gaps, not this slice): live Tier 3 concurrency
needs a real scheduler (``fork#`` children verify but never run) and
blocking MVars; ``rb-tree-map`` needs the future dispatcher loop
(depth-64 non-tail guard); ``ffi-downcall-upcall`` needs the C library
plus real FFI; ``exception-catch-unwind`` needs the ``Typeable`` tycon
in the MSTG census (link-lint stage); ``bernoulli`` needs the
``integerAbs``/``integerSignum`` entries the suite-extension triad
reserves for its follow-up chain; ``$fEqThreadId``-style dictionary
PAPs need dictionary support. Each stays loudly refused.

Defect #4 (this slice): ``tier2/primes/default`` died at runtime with
``System.InvalidCastException: Int64 -> GhcClr.Rts.Pap`` inside
``main_$s$wgo$fiber``. The MstgOpt lambda-lift turns the isPrime loop
into a top-level worker whose captured join continuations become
``Int64`` parameters; the backend materialized those continuations as
``Pap`` objects and coerced them with ``unbox.any Int64`` (plus
``emitApply`` boxed scalar function values into ``PapApplyK``). The
fix re-types join-continuation parameters to ``TObject`` by a
structural use/call-site analysis (see Note [Join continuations as
parameters] in ``JstgToCil.hs``) and dispatches their uses through
``PapApply0``, while ``emitApply`` refuses scalar function values and
the unsound ``TClass -> scalar`` coercions are removed. The triad
below pins the guard, the Note, and the analysis in source
(regression), drives a minimal unit-level IR case through ``lowerDoc``
(negative: malformed shapes refuse closed; positive: valid unboxed-int
worker, closure/``Pap``, and value-position ``Pap`` shapes lower), and
keeps the live ``tier2/primes/default`` pairing as the execution leg.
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
COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUN_TIMEOUT = 600

PROBE = ROOT / "tests" / "bench" / "fixtures" / "ClrPapScalarProbe.hs"
CLRDIR = ROOT / "native-hs" / "clr"
JSTGDIR = ROOT / "native-hs" / "jstg"

_scalar_probe_cache: dict[str, str] | None = None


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

    Prefer a ``9.14`` ``ghc`` on PATH, else fall back to the pinned Nix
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


def run_scalar_probe() -> dict[str, str]:
    """Compile and run the ``ClrPapScalarProbe`` unit-level IR fixture
    (Note [Join continuations as parameters]). Returns the probe's
    ``name: status`` lines. Cached per process; the probe is
    self-checking (nonzero exit when any property fails, so a stale
    lowerer fails here, not silently)."""
    global _scalar_probe_cache
    if _scalar_probe_cache is not None:
        return _scalar_probe_cache
    ghc = which("ghc")
    if ghc is None:
        raise unittest.SkipTest("ghc not on PATH: cannot build IR probe")
    work = Path(tempfile.mkdtemp(prefix="clr-pap-scalar-probe-"))
    exe = work / "probe"
    build = subprocess.run(
        [ghc, "--make", "-Wall", "-inative-hs/clr", "-inative-hs/jstg",
         str(PROBE), "-outputdir", str(work / "obj"), "-o", str(exe)],
        capture_output=True, text=True, timeout=300, cwd=ROOT)
    if build.returncode != 0:
        raise AssertionError(f"probe build failed:\n{build.stderr[-4000:]}")
    proc = subprocess.run([str(exe)], capture_output=True, text=True,
                          timeout=120)
    if proc.returncode != 0:
        raise AssertionError(
            f"probe FAILED:\n{proc.stdout[-4000:]}\n{proc.stderr[-4000:]}")
    parsed: dict[str, str] = {}
    for line in proc.stdout.splitlines():
        if ":" not in line:
            continue
        name, _, rest = line.partition(":")
        parsed[name.strip()] = rest.strip()
    _scalar_probe_cache = parsed
    return parsed


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="mb-dotnet-tier23-")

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


class RegressionStateTokenTests(unittest.TestCase):
    """regression leg: the erased state token drops in every spelling."""

    def test_real_world_token_stripped(self) -> None:
        """``isVoidStateArg`` covers both erased-state spellings.

        The pre-fix predicate matched only ``void#``, so any primop,
        stateful primop, or external call whose STG threads the global
        ``realWorld#`` token (library unfoldings such as ``newSTRef``,
        ``newMVar``, ``newEmptyMVar``) failed with an arity mismatch.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            'Ast.identName v == "void#" || Ast.identName v == "realWorld#"',
            text)

    def test_void_only_shape_absent(self) -> None:
        """The old void-only predicate is gone.

        A lone ``void#`` comparison would reintroduce the
        ``realWorld#`` arity refusals on every library-unfolded state
        threader.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertNotIn(
            'isVoidStateArg (Ast.AstVar v) = Ast.identName v == "void#"\n'
            'isVoidStateArg _ = False',
            text,
            msg="void-only state predicate must not remain")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the canonical
        # path. Quoted cross-references in comments would match too, so
        # Notes cite tiers/families without quoting benchmark ids.
        import re
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall)"')
        hits = quoted.findall(LOWERER.read_text(encoding="utf-8"))
        self.assertEqual(hits, [],
                         msg=f"benchmark literal on canonical path "
                         f"in {LOWERER.name}: {hits[:5]}")


class RegressionAtomicPrimopTests(unittest.TestCase):
    """regression leg: the atomic word-lane primops lower."""

    def test_atomic_read_arm_present(self) -> None:
        """``atomicReadIntArray#`` rides the shared word lane.

        The pre-fix lowerer had no arm at all, so the CAS loop's
        atomic read refused at compile time with an unlowered-primop
        error.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('"atomicReadIntArray#"', text,
                      msg="atomicReadIntArray# must join isStatefulPrimop")
        self.assertIn(
            '("atomicReadIntArray#", [(aty, acode), (ity, icode)]) ->',
            text)
        self.assertIn(
            "directBoxed <$> readWordOp byteArrayGetWord aty acode ity icode",
            text)

    def test_cas_lowering_present(self) -> None:
        """``lowerCasIntArray`` implements read-compare-write.

        Without it the CAS loop's ``casIntArray#`` refuses at compile
        time; the sequence must compare against the expected word,
        replace only on equality, and return the previously stored
        word on every path.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn(
            "lowerCasIntArray :: [Ast.AstArg] -> Lower (CilType, [CilInstr])",
            text)
        self.assertIn(
            '| name == "casIntArray#" ->\n          lowerCasIntArray (stripVoidArgs args)',
            text)
        self.assertIn("cas$skip", text)
        self.assertIn("ICall byteArrayGetWord", text)
        self.assertIn("ICall byteArraySetWord", text)
        self.assertIn("repairState boxed", text)

    def test_cas_arity_refuses(self) -> None:
        """``casIntArray#`` still needs exactly four value arguments.

        Erased-state stripping must not swallow a genuine arity error:
        anything but ``[arr, idx, old, new]`` fails closed.
        """
        text = LOWERER.read_text(encoding="utf-8")
        tail = text.split("lowerCasIntArray args = case args of")[1]
        self.assertIn("_ -> throwL", tail)
        self.assertIn('_ -> throwL "primop arity mismatch: casIntArray#"',
                      tail)


class RegressionRefusalShapeTests(unittest.TestCase):
    """regression leg: refusals carry the offending argument shapes."""

    def test_arg_brief_helper_present(self) -> None:
        """``argBrief`` summarizes refused applications.

        A refused primop previously named only its own name, forcing
        pipeline dumps to recover which argument shapes failed. The
        strict stub refusal now carries the count and names.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("argBrief :: Ast.AstArg -> String", text)
        self.assertIn('argBrief (Ast.AstVar v) = Ast.identName v', text)
        self.assertIn('argBrief (Ast.AstLitArg _) = "lit"', text)

    def test_stub_refusal_carries_shapes(self) -> None:
        """The strict stub message keeps its prefix and adds shapes.

        The ``unknown primop: <name>`` prefix classification the
        sibling check and the boot probe rely on stays intact; the
        parenthesized shape suffix is the new evidence.
        """
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('"unknown primop: " ++ name', text)
        self.assertIn('show (map argBrief bare)', text)


class PositiveTier23LiveTests(SharedLiveWorkdir, unittest.TestCase):
    """positive (+) leg: repaired cells advance; paired cells keep pairing."""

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
        return cell

    def _compile_and_verify(self, tier: str, benchmark: str, variant: str,
                            args: argparse.Namespace, tag: str) -> dict:
        """Compile-level advance: verified ``.dll``, no honest-gap text."""
        cell, cells_root = self.run_triad_cell(tier, benchmark, variant,
                                               args, tag)
        note = str(cell.get("note") or "")
        self.assertNotIn("unsupported-canonical-gap", note,
                         msg=f"{tag}: still gapped: {note!r}")
        dlls = sorted(cells_root.rglob("target.dll"))
        self.assertTrue(dlls, msg=f"{tag}: no target.dll under {cells_root}")
        return cell

    def _compile_only(self, tier: str, benchmark: str, variant: str,
                      compiler: str, libdir: str | None, tag: str) -> None:
        """Compile-level guard: the cell still lowers to a ``.dll``.

        Direct ``canonical-multibackend-compile`` invocation (no CLR
        or native execution): fast, deterministic, and sufficient to
        prove the strip change introduces no new refusal. A nonzero
        exit, an honest gap, or any refusal naming a fixed shape
        fails.
        """
        cell = triad_cell(tier, benchmark, variant)
        with tempfile.TemporaryDirectory(prefix=f"mb-dotnet-noreg-{tag}-") as tmp:
            work = Path(tmp)
            out = work / "target.dll"
            cmd = [compiler, "--target", "clr",
                   "--source", str(cell["source"]),
                   "--harness-dir", str(HARNESS_DIR),
                   "--out", str(out),
                   "--workdir", str(work / "target-work")]
            if libdir is not None:
                cmd += ["--libdir", libdir]
            try:
                proc = subprocess.run(cmd, capture_output=True,
                                      timeout=RUN_TIMEOUT)
            except subprocess.TimeoutExpired as exc:
                self.fail(f"{tag}: target compile timed out: {exc}")
            combined = ((proc.stdout or b"").decode("utf-8", "replace")
                        + (proc.stderr or b"").decode("utf-8", "replace"))
            self.assertEqual(proc.returncode, 0,
                             msg=f"{tag}: target compile failed: "
                             f"{combined[:2000]}")
            self.assertNotIn("unsupported-canonical-gap", combined,
                             msg=f"{tag}: newly gapped: {combined[:500]}")
            for fixed in ("atomicReadIntArray#", "casIntArray#", "newMVar#",
                          "realWorld#", "primop arity mismatch"):
                self.assertNotIn(fixed, combined,
                                 msg=f"{tag}: fixed shape recurs: "
                                 f"{combined[:500]}")
            self.assertTrue(out.is_file(), msg=f"{tag}: no target.dll")

    def test_no_regression_tier12_cells_hold(self) -> None:
        """No-regression proof: the strip change regresses nothing.

        ``primes`` still pairs byte-identically through the shared
        path. The other Tier 1-2 cells do not pair reliably at HEAD
        (the Tier 1-2 triad commits document the pre-existing live
        gaps: ``InvalidCast`` in the wrapper/object lanes,
        ``BounceException`` past the depth budget, one word-bitops
        stdout mismatch), so for those cells this leg proves the
        next-strongest deterministic claim: each still compiles to
        a ``.dll`` with no honest gap and no refusal naming a
        fixed shape. Full pairing returns with the Tier 1-2 live
        repair, which is out of scope for this slice.
        """
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        args = make_args(ghc, compiler, dotnet, "tier2")
        self._pair_and_prove("tier2", "primes", "default", args,
                             "noreg-primes-pair")
        for tier, benchmark, variant in (
                ("tier1", "nqueens", "default"),
                ("tier1", "tail-sum", "int64"),
                ("tier1", "tail-sum", "integer-tail"),
                ("tier2", "word-bitops", "direct"),
                ("tier2", "word-bitops", "wrapper"),
                ("tier2", "carry-overflow", "default"),
                ("tier2", "bytearray-compare-copy", "eq")):
            with self.subTest(benchmark=benchmark, variant=variant):
                self._compile_only(tier, benchmark, variant, compiler,
                                   libdir, f"noreg-{benchmark}-{variant}")

    def test_atomic_primops_cas_advances(self) -> None:
        """``atomic-primops-cas`` advances past the fixed primop gaps.

        The word-lane atomics (``atomicReadIntArray#``,
        ``casIntArray#``) and the ``realWorld#`` state threads no
        longer refuse: the cell compiles past every one of them and
        stops (if at all) at the known out-of-scope ``throwIO``
        higher-order gap. Live execution stays scheduler-gated
        (child actions verify but never run), so the leg accepts
        pairing, scheduler-gated execution failure, or that exact
        honest gap, never a fabricated pairing.
        """
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        args = make_args(ghc, compiler, dotnet, "tier3")
        if args.libdir is None:
            self.skipTest("live CLR needs ghc --print-libdir to answer")
        cell, _ = self.run_triad_cell("tier3", "atomic-primops-cas",
                                      "default", args, "atomic-advance")
        note = str(cell.get("note") or "")
        for fixed in ("atomicReadIntArray#", "casIntArray#", "newMVar#"):
            self.assertNotIn(fixed, note,
                             msg=f"fixed gap recurs: {note!r}")
        if cell["status"] == cmb.STATUS_PAIRED:
            self.assertTrue(cell["seeded_canary_passed"],
                            msg="paired without a passing canary")
            return
        if cell["status"] == cmb.STATUS_TARGET_EXEC_FAILED:
            return
        # Honest advance: the cell compiles past every fixed word-lane
        # gap and stops at the known out-of-scope exception gap
        # (``throwIO`` as a higher-order global: exception support
        # arrives with its own slice). Any other status, a gap naming
        # a fixed primop, or a gap naming nothing known fails.
        self.assertEqual(cell["status"], cmb.STATUS_GAP,
                         msg=f"unexpected status: {cell!r}")
        self.assertIn("throwIO", note,
                      msg=f"advanced to an unknown gap: {note!r}")

    def test_execution_honesty_reports_toolchain(self) -> None:
        """Execution honesty: dotnet/compiler availability recorded."""
        record = {
            "dotnet": find_dotnet() or "unavailable",
            "compiler": str(COMPILER) if COMPILER.is_file() else "unbuilt",
        }
        if live_tools() is None:
            self.skipTest(f"live CLR unavailable: {record}")
        self.assertNotEqual(record["dotnet"], "unavailable")


class NegativeRefusalTests(SharedLiveWorkdir, unittest.TestCase):
    """negative (-) leg: corrupt/cheating CLR claims refuse closed."""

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

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A truncated CLR image cannot execute: fail closed, no pairing."""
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

    def test_scalar_pap_apply_refuses_closed(self) -> None:
        """Negative (-) leg: an unboxed value in Pap position (scalar
        worker over-applied so the call result flows into
        ``PapApplyK``) refuses at compile time instead of crashing the
        target with ``InvalidCastException``."""
        parsed = run_scalar_probe()
        refusal = parsed.get("overapply-scalar", "")
        self.assertTrue(
            refusal.startswith("refused:higher-order apply of scalar value"),
            msg=f"over-applied scalar must refuse closed, got: {refusal!r}")

    def test_joincont_miscompile_shape_absent(self) -> None:
        """Negative (-) leg: lowering a join-continuation parameter
        shape never emits ``INewObj`` immediately followed by
        ``IUnboxAny`` (the exact miscompile that boxed a ``Pap`` and
        unboxed it as ``Int64`` in ``main_$s$wgo$fiber``)."""
        parsed = run_scalar_probe()
        self.assertEqual(parsed.get("joincont-no-unbox-after-newobj"),
                         "absent")


class RegressionScalarPapApplyTests(unittest.TestCase):
    """Regression leg for the ``tier2/primes/default``
    ``InvalidCastException`` (``Int64`` vs ``GhcClr.Rts.Pap`` in
    ``main_$s$wgo$fiber``). The probe's ``joincont`` legs reproduce
    the reported failure shape pre-fix (a ``Pap`` built for the
    continuation then unboxed as ``Int64``) and pass post-fix; the
    source pins below fail without the guard, the Note, and the
    continuation-parameter analysis."""

    def test_emit_apply_guard_present(self) -> None:
        """``emitApply`` refuses statically scalar function values."""
        text = LOWERER.read_text()
        self.assertIn("higher-order apply of scalar value", text)

    def test_note_defined(self) -> None:
        """Note [Join continuations as parameters] is defined and
        referenced from the lowering sites it governs."""
        text = LOWERER.read_text()
        self.assertIn("Note [Join continuations as parameters]", text)
        self.assertGreaterEqual(
            text.count("See Note [Join continuations as parameters]"), 2)

    def test_cont_param_analysis_present(self) -> None:
        """The continuation-parameter analysis and its plumbing exist:
        use/call-site fixpoint, plan field, environment threading, and
        the ``PapApply0`` use-site dispatch."""
        text = LOWERER.read_text()
        for needle in ("contParamMarks", "bpCont", "leContParams",
                       "papApplyCont", "applyContMarks"):
            self.assertIn(needle, text)

    def test_unsound_coercions_removed(self) -> None:
        """No blind ``TClass -> scalar`` unbox arm remains: a reference
        is never an unboxed scalar."""
        text = LOWERER.read_text()
        self.assertNotIn(
            "(TClass _, TInt64) -> Right (code ++ [IUnboxAny TInt64])", text)
        self.assertNotIn("(TClass _, TFloat64)", text)

    def test_joincont_probe_shapes(self) -> None:
        """The minimal unit-level IR case: a worker taking join
        continuations as ``Int64`` parameters lowers with no
        unbox-after-``newobj`` and dispatches the continuations
        through ``PapApply0``."""
        parsed = run_scalar_probe()
        self.assertEqual(parsed.get("joincont-no-unbox-after-newobj"),
                         "absent")
        self.assertEqual(parsed.get("joincont-dispatch-via-papapply"),
                         "present")


class PositiveScalarPapProbeTests(unittest.TestCase):
    """Positive (+) leg: valid unboxed-int worker calls, object
    closure/``Pap`` dispatch, and defunctionalized value-position
    ``Pap`` shapes lower cleanly (the compile half; the live
    ``tier2/primes/default`` pairing in
    ``PositiveTier23LiveTests`` covers execution)."""

    def test_valid_shapes_lower(self) -> None:
        parsed = run_scalar_probe()
        self.assertEqual(parsed.get("saturated-int-worker"), "lowered")
        self.assertEqual(parsed.get("higher-order-object-apply"), "lowered")
        self.assertEqual(parsed.get("pap-value-lenient"), "lowered")


if __name__ == "__main__":
    unittest.main()
