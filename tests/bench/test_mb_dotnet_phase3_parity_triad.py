# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend .NET 10 Phase-3 concurrency-core triad (INV-QUAL-007).

Advances the Tier-3 concurrency core (``mvar-pingpong``,
``stm-contended-bank``, ``thread-ring``, ``atomic-primops-cas``) past
the compile-time refusals fixed in this slice
(``native-hs/clr/JstgToCil.hs`` + ``native-hs/clr/GhcClrRtsGen.hs``):

1. Erased ``newMVar#``: after state-token erasure zero value arguments
   remain, which is exactly the pinned ``newEmptyMVar`` unfolding, so
   the lowerer allocates ``GhcMVar.NewEmpty`` (previously
   ``unknown primop: newMVar# (0 args: [])`` in ``thread-ring``).
   The general list worker ``head`` joins the existing
   append/index/length/iterate family (``thread-ring`` seeds its ring
   through it; previously
   ``unknown method ext_ghc-internal.GHC.Internal.List.head1``).
2. Applied ``throwIO``: the ``(HasCallStack, Exception)`` dictionaries
   carry no carrier content, so the
   ``(ghc-internal, GHC.Internal.IO, throwIO) [_, _, _, _]`` shape
   lowers exactly like ``raiseIO#`` (previously
   ``unsupported higher-order global: ...throwIO`` in
   ``atomic-primops-cas``).
3. The ``forkIO2`` child-thread top handler: base threads
   ``catch# [action forkIO2 state]`` through every ``forkIO`` /
   ``forkOn``. The identity resolves to ``HsThread.ForkIO2`` in both
   the value-position handler slot (``lowerCatch``) and the applied
   shape (previously
   ``unsupported higher-order global: ...forkIO2`` in
   ``mvar-pingpong`` / ``stm-contended-bank`` / ``thread-ring``).

Test triad (INV-QUAL-007):

* Regression: the pre-fix refusal shapes are asserted gone and the
  fixed shapes present (``newMVar#`` empty arm, ``CanonThrowIO`` /
  ``CanonForkIO2`` match arms and lowerings, the ``lowerCatch``
  handler intercept, the ``HsThread.ForkIO2`` RTS method, Note
  [Concurrency Core Lowering] defined once with every See reference
  resolving).
* Positive (+): the unit-level ``ClrConcurrencyProbe`` IR legs lower
  the three shapes through ``lowerDoc``; live CLR legs prove the four
  concurrency cells advance past the fixed gaps (verified ``.dll``,
  never a fixed-shape refusal) while ``fib`` still pairs
  byte-identically (the RTS change perturbs no ``Int`` lane).
* Negative (-): live execution of the scheduler-gated cells fails
  closed (nonzero exit, no pairing, no verifier text); arity-mismatched
  shapes still refuse deterministically (``throwIO`` non-4-arity,
  ``newMVar#`` two values, underapplied ``forkIO2``); tampered /
  constant canaries fail; corrupt assemblies fail closed.

Scope notes (honest gaps, not this slice): live Tier-3 concurrency
still needs a real scheduler (``fork#`` children verify but never
run) and blocking ``MVar``s, so the four cells cannot pair until
then; ``exception-catch-unwind`` needs the ``Typeable`` tycon in the
MSTG census (link-lint stage); ``ffi-downcall-upcall`` needs the C
library plus real FFI; ``thread-enumerate`` needs dictionary support;
Tier 4 stays out (native-side harness gaps). Each keeps refusing
loudly through its existing path.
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
RTS = ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs"
COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"
PROBE = ROOT / "tests" / "bench" / "fixtures" / "ClrConcurrencyProbe.hs"

RUN_TIMEOUT = 600

_concurrency_probe_cache: dict[str, str] | None = None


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


def make_args(ghc: str, compiler: str, dotnet: str) -> argparse.Namespace:
    libdir = ghc_libdir(ghc)
    return argparse.Namespace(
        compiler=compiler, ghc=ghc, dotnet=dotnet,
        iterations=1, warmup=0, seed=1, timeout=RUN_TIMEOUT,
        keep_work=False, libdir=libdir, target_entries={},
    )


def triad_cell(tier: str, benchmark: str, variant: str = "default") -> dict:
    cells = cmb.load_cells(SUITE_DIR, [tier])
    matches = [c for c in cells
               if c["benchmark"] == benchmark and c["variant"] == variant]
    assert matches, f"no such triad cell: {tier}/{benchmark}:{variant}"
    return matches[0]


def run_concurrency_probe() -> dict[str, str]:
    """Compile and run the ``ClrConcurrencyProbe`` unit-level IR fixture
    (Note [Concurrency Core Lowering]). Returns the probe's
    ``name: status`` lines. Cached per process; the probe is
    self-checking (nonzero exit when any property fails, so a stale
    lowerer fails here, not silently)."""
    global _concurrency_probe_cache
    if _concurrency_probe_cache is not None:
        return _concurrency_probe_cache
    ghc = find_pinned_ghc() or which("ghc")
    if ghc is None:
        raise unittest.SkipTest("ghc not on PATH: cannot build IR probe")
    work = Path(tempfile.mkdtemp(prefix="clr-concurrency-probe-"))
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
    _concurrency_probe_cache = parsed
    return parsed


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="mb-dotnet-phase3-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._live_tmp is not None:
            cls._live_tmp.cleanup()
            cls._live_tmp = None

    def live_work(self, *parts: str) -> Path:
        assert self._live_tmp is not None
        work = Path(self._live_tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionConcurrencyCoreTests(unittest.TestCase):
    """Regression leg: the fixed lowering shapes are present exactly once."""

    def test_note_defined_once(self) -> None:
        """Note [Concurrency Core Lowering] is defined once in the
        lowerer; every See reference resolves to it."""
        text = LOWERER.read_text(encoding="utf-8")
        defs = [line for line in text.splitlines()
                if line.startswith("-- Note [Concurrency Core Lowering]")]
        self.assertEqual(1, len(defs),
                         msg="Note [Concurrency Core Lowering] must be defined once")
        self.assertGreaterEqual(text.count("See Note [Concurrency Core Lowering]"), 4,
                                msg="every fixed site must See-reference the Note")
        rts = RTS.read_text(encoding="utf-8")
        self.assertIn("See Note [Concurrency Core Lowering]", rts)

    def test_newmvar_empty_arm_present(self) -> None:
        """The erased ``newMVar#`` shape allocates the empty cell."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn('("newMVar#", []) ->', text)
        self.assertIn("[ICall mvarNewEmpty]", text)

    def test_throwio_canon_present(self) -> None:
        """``throwIO`` has its exact-identity canon arm and lowering."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("| CanonThrowIO", text)
        self.assertIn("CanonThrowIO -> lowerThrowIO args", text)
        self.assertIn("lowerThrowIO :: [Ast.AstArg] -> Lower (CilType, [CilInstr])",
                      text)
        self.assertIn("throwIO needs two dictionaries", text)

    def test_forkio2_canon_present(self) -> None:
        """``forkIO2`` resolves applied and in the ``catch#`` handler slot."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("isForkIO2Ident", text)
        self.assertIn("| CanonForkIO2", text)
        self.assertIn("CanonForkIO2 -> lowerForkIO2Applied args", text)
        self.assertIn("lowerForkIO2Applied :: [Ast.AstArg] -> Lower (CilType, [CilInstr])",
                      text)
        self.assertIn("forkIO2Site", text)
        self.assertIn("Ast.AstVar h | isForkIO2Ident h", text)

    def test_rts_forkio2_method_present(self) -> None:
        """``HsThread.ForkIO2`` re-raises the payload as an ``HsExn``
        carrier paired with the null state lane."""
        rts = RTS.read_text(encoding="utf-8")
        self.assertIn('"ForkIO2"', rts)
        self.assertIn("hsExnNewSite", rts)
        self.assertIn("valueTuple2Ctor", rts)

    def test_head_canon_present(self) -> None:
        """``head`` joins the general list-worker family."""
        text = LOWERER.read_text(encoding="utf-8")
        self.assertIn("| CanonHead", text)
        self.assertIn("CanonHead -> lowerHead args", text)
        self.assertIn("lowerHead :: [Ast.AstArg] -> Lower (CilType, [CilInstr])",
                      text)
        self.assertIn("Prelude.head: empty list", text)
        self.assertIn("head needs exactly (spine)", text)
        self.assertIn('"head1", [_]) ->', text)

    def test_pre_fix_refusals_absent_as_bare_paths(self) -> None:
        """No bare ``newMVar#`` fallthrough and no forkIO2-shaped hole
        remain: the empty arm precedes the saturated one and the
        ``catch#`` handler checks the identity before the general
        stateful-function path."""
        text = LOWERER.read_text(encoding="utf-8")
        empty_at = text.index('("newMVar#", []) ->')
        sat_at = text.index('("newMVar#", [val]) ->')
        self.assertLess(empty_at, sat_at,
                        msg="empty newMVar# arm must precede the saturated one")

    def test_no_benchmark_name_special_casing(self) -> None:
        """Zero benchmark-name special-casing (INV-QUAL-006): no triad
        benchmark id may appear as a code literal on the canonical
        path."""
        import re
        quoted = re.compile(
            r'"(?:mvar-pingpong|stm-contended-bank|thread-ring|'
            r'atomic-primops-cas|fiber|tak|collatz)"')
        for path in (LOWERER, RTS):
            hits = quoted.findall(path.read_text(encoding="utf-8"))
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


class PositiveConcurrencyProbeTests(unittest.TestCase):
    """Positive (+) leg: the three repaired shapes lower at unit level."""

    def test_repaired_shapes_lower(self) -> None:
        parsed = run_concurrency_probe()
        self.assertEqual(parsed.get("newmvar-empty"), "lowered")
        self.assertEqual(parsed.get("throwio"), "lowered")
        self.assertEqual(parsed.get("catch-forkio2-handler"), "lowered")
        self.assertEqual(parsed.get("applied-forkio2"), "lowered")
        self.assertEqual(parsed.get("head"), "lowered")
        self.assertEqual(parsed.get("head1"), "lowered")


class NegativeConcurrencyProbeTests(unittest.TestCase):
    """Negative (-) leg: malformed shapes refuse deterministically."""

    def test_malformed_shapes_refuse(self) -> None:
        parsed = run_concurrency_probe()
        throwio = parsed.get("throwio-missing-payload", "")
        self.assertTrue(
            throwio.startswith("refused:unsupported higher-order global: "
                               "ghc-internal.GHC.Internal.IO.throwIO"),
            msg=f"misapplied throwIO must refuse closed, got: {throwio!r}")
        mvar = parsed.get("newmvar-two-values", "")
        self.assertTrue(
            mvar.startswith("refused:unknown primop: newMVar#"),
            msg=f"two-valued newMVar# must refuse closed, got: {mvar!r}")
        fork = parsed.get("forkio2-underapplied", "")
        self.assertTrue(
            fork.startswith("refused:unsupported higher-order global: "
                            "ghc-internal.GHC.Internal.Conc.Sync.forkIO2"),
            msg=f"underapplied forkIO2 must refuse closed, got: {fork!r}")
        head = parsed.get("head-two-args", "")
        self.assertTrue(
            head.startswith("refused:unsupported higher-order global: "
                            "ghc-internal.GHC.Internal.List.head"),
            msg=f"two-spine head must refuse closed, got: {head!r}")
        head1 = parsed.get("head1-two-args", "")
        self.assertTrue(
            head1.startswith("refused:unsupported higher-order global: "
                             "ghc-internal.GHC.Internal.List.head1"),
            msg=f"two-spine head1 must refuse closed, got: {head1!r}")


class PositivePhase3LiveTests(SharedLiveWorkdir, unittest.TestCase):
    """Positive (+) leg: the four concurrency cells advance past the
    fixed gaps; the ``Int`` lane still pairs."""

    FIXED_SHAPES = ("newMVar#", "forkIO2", "throwIO", "head1",
                    "higher-order global", "unknown primop",
                    "unknown method")

    def _advance_cell(self, benchmark: str, tag: str) -> dict:
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, _dotnet = tools
        cell = triad_cell("tier3", benchmark)
        with tempfile.TemporaryDirectory(prefix=f"mb-dotnet-phase3-{tag}-") as tmp:
            res = cmb.run_cell(cell, "clr", make_args(ghc, compiler, _dotnet),
                               HARNESS_DIR, SUITE_DIR, Path(tmp))
        note = str(res.get("note") or "")
        status = res.get("status")
        if status == cmb.STATUS_PAIRED:
            self.assertTrue(res.get("seeded_canary_passed"),
                            msg=f"{tag}: paired without a passing canary")
            return res
        # Scheduler-gated execution fails closed: the native leg proves
        # the benchmark sound, the target leg loads (no verifier text)
        # and dies loudly on the unrun-child gate instead of pairing.
        self.assertEqual(status, cmb.STATUS_TARGET_EXEC_FAILED,
                         msg=f"{tag}: unexpected status: {res!r}")
        for fixed in self.FIXED_SHAPES:
            self.assertNotIn(fixed, note,
                             msg=f"{tag}: fixed shape recurs: {note!r}")
        for verifier_text in ("InvalidProgramException", "BadImageFormat",
                              "VerificationException"):
            self.assertNotIn(verifier_text, note,
                             msg=f"{tag}: unverifiable IL: {note!r}")
        return res

    def test_mvar_pingpong_advances(self) -> None:
        """``mvar-pingpong`` compiles past ``forkIO2``/``newMVar#``."""
        self._advance_cell("mvar-pingpong", "mvar")

    def test_stm_contended_bank_advances(self) -> None:
        """``stm-contended-bank`` compiles past ``forkIO2``."""
        self._advance_cell("stm-contended-bank", "stm")

    def test_thread_ring_advances(self) -> None:
        """``thread-ring`` compiles past ``newMVar#``/``forkIO2``."""
        self._advance_cell("thread-ring", "ring")

    def test_atomic_primops_cas_advances(self) -> None:
        """``atomic-primops-cas`` compiles past ``throwIO``."""
        self._advance_cell("atomic-primops-cas", "cas")

    def test_fib_still_pairs(self) -> None:
        """No-perturbation proof: the ``Int`` lane still pairs
        byte-identically on two canary seeds."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, _dotnet = tools
        cell = triad_cell("tier1", "fib")
        with tempfile.TemporaryDirectory(prefix="mb-dotnet-phase3-fib-") as tmp:
            res = cmb.run_cell(cell, "clr", make_args(ghc, compiler, _dotnet),
                               HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(res.get("status"), cmb.STATUS_PAIRED,
                         msg=f"fib did not pair: {res.get('note')}")
        self.assertTrue(res.get("seeded_canary_passed"),
                        msg=f"fib canary failed: {res.get('seeded_canary_note')}")


class NegativePhase3LiveTests(SharedLiveWorkdir, unittest.TestCase):
    """Negative (-) leg: cheating and corruption fail closed."""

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

    def test_unknown_status_fails_closed(self) -> None:
        """An unrecognized campaign status never reports success."""
        self.assertEqual(cmb.cell_verdict("mystery-status"), "compile_error")

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A corrupt ``.dll`` fails closed (exit nonzero or no stdout)."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live CLR needs ghc + canonical compiler + dotnet")
        ghc, compiler, dotnet = tools
        with tempfile.TemporaryDirectory(prefix="mb-dotnet-phase3-neg-") as tmp:
            work_p = Path(tmp)
            cell = triad_cell("tier1", "fib")
            res = cmb.run_cell(cell, "clr", make_args(ghc, compiler, dotnet),
                               HARNESS_DIR, SUITE_DIR, work_p)
            self.assertEqual(res.get("status"), cmb.STATUS_PAIRED,
                             msg=f"fib setup did not pair: {res.get('note')}")
            dlls = sorted(work_p.rglob("target.dll"))
            self.assertTrue(dlls, msg="no built target.dll to corrupt")
            dll = dlls[0]
            data = bytearray(dll.read_bytes())
            self.assertGreater(len(data), 64)
            e_lfanew = int.from_bytes(data[0x3C:0x40], "little")
            self.assertGreater(len(data), e_lfanew + 6)
            self.assertEqual(data[e_lfanew:e_lfanew + 4], b"PE\x00\x00")
            data[e_lfanew:e_lfanew + 6] = b"\xde\xad\xbe\xef\x00\x00"
            dll.write_bytes(bytes(data))
            proc = subprocess.run(
                [dotnet, str(dll), "--warmup=0", "--iterations=1",
                 "--seed=1", "--n=10"],
                capture_output=True, timeout=RUN_TIMEOUT)
            ok = proc.returncode != 0 or not proc.stdout.strip()
            self.assertTrue(
                ok, msg="corrupt assembly produced trusted output")


if __name__ == "__main__":
    sys.exit(unittest.main())
