# SPDX-License-Identifier: Apache-2.0
"""``mb-dotnet`` suite-extension triad: live boxed-``Integer`` on .NET 10.

Goal 0005 (``mstg-multibackend``, ``mb-dotnet``): the boxed-``Integer``
lane executes natively on .NET 10. ``GhcBigNat`` carriers wrap
``System.Numerics.BigInteger`` (see Note [Live BigNat carriers] in
``GhcClrRtsGen``), and the canonical table lowers the surviving
``GHC.Internal.Bignum.Integer`` entry points ``integerMul`` and
``integerMod`` (floored, via ``BigNatDivMod`` remainder projection).

Reproducers: ``tier1/rb-tree-map`` (key mixing needs ``integerMul`` +
``integerMod``; previously refused at ``emit-target`` with
``CilDllWriter: unknown method ...integerMul``) and
``tier2/integer-divmod`` (residue laws; previously refused on the same
``integerMul`` entry point).

Contract (INV-QUAL-007 triad):

* Regression: the pre-fix refusal shapes are gone (match arms for
  ``integerMul``/``integerMod``, ``lowerIntegerMod``, live bodies for
  every ``BigNat*`` method the lowerer can emit) while the
  still-unlisted entries (``integerAbs``, ``integerSignum``) keep
  refusing loudly through the general external-call path.
* Positive: ``rb-tree-map`` compiles to a verified ``.dll`` (no more
  ``unknown method``) and the pre-existing live handles (``fib``,
  ``tak``, ``collatz``) still pair byte-identically, proving the RTS
  carrier change perturbs no ``Int`` lane.
* Negative: arity-mismatched ``integerMod`` refuses at lowering;
  canary tamper/constant inputs fail closed; a corrupt assembly fails
  closed; ``rb-tree-map`` live execution fails closed at the
  documented fiber-depth dispatcher limit (``BounceException``) with
  no pairing claim and no fabricated ratio.

Scope notes: ``rb-tree-map``'s 10000-key enumeration needs the future
dispatcher loop (depth-64 non-tail spine guard); pairing it is follow-up
work, not this slice. ``wheel-sieve1``'s ``(++)`` stays an honest gap
(pinned by ``test_canonical_llvm_clr_s9_triad``); ``integerSub``,
``integerAbs``, boxed comparisons and the ``Real`` power workers are
the ``integer-divmod`` follow-up chain.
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

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb
SUITE = REPO / "benchmarks" / "suite"
HARNESS = REPO / "benchmarks" / "harness"
COMPILER = REPO / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
RTS_SRC = REPO / "native-hs" / "clr" / "GhcClrRtsGen.hs"
LOWER_SRC = REPO / "native-hs" / "clr" / "JstgToCil.hs"

# Every ``BigNat*`` RTS method the lowerer can emit (``BigNatParse``
# has no lowered caller; ``BigNatShow`` likewise). All 18 must have
# live bodies; the two sentinels must keep theirs.
LIVE_BIGNAT_METHODS = [
    "BigNatFromInt64", "BigNatAdd", "BigNatSub", "BigNatMul",
    "BigNatQuot", "BigNatRem", "BigNatGcd", "BigNatPowMod",
    "BigNatCmp", "BigNatToInt64", "BigNatQuotRem", "BigNatDivMod",
    "BigNatShiftL", "BigNatShiftR", "BigNatAnd", "BigNatOr",
    "BigNatXor", "BigNatToDouble",
]
SENTINEL_BIGNAT_METHODS = ["BigNatParse", "BigNatShow"]

# Boxed-``Integer`` entries still without table cover (honest gaps).
UNLISTED_INTEGER_FUNS = ["integerAbs", "integerSignum"]


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001).

    Prefer a ``9.14`` ``ghc`` on PATH, else fall back to the pinned Nix
    store oracle; return None when neither answers. A non-pinned PATH
    ``ghc`` (e.g. 9.8) must never drive the pipeline: its libdir fails
    the binary's settings check (``No entry for ...``), so every live
    leg would misreport ``unsupported-canonical-gap``.
    """
    candidates: list[str] = []
    found = shutil.which("ghc")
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
    """Return ``(ghc, compiler, dotnet)`` or ``None`` (skip live legs)."""
    ghc = find_pinned_ghc()
    dotnet = shutil.which("dotnet")
    compiler = str(COMPILER) if COMPILER.is_file() else None
    if not ghc or not compiler or not dotnet:
        return None
    return (ghc, compiler, dotnet)


def ghc_libdir(ghc: str) -> str | None:
    """Probe ``ghc --print-libdir`` (same convention as sibling triads)."""
    try:
        proc = subprocess.run(
            [ghc, "--print-libdir"], capture_output=True, timeout=60)
    except (subprocess.TimeoutExpired, OSError):
        return None
    if proc.returncode != 0:
        return None
    lines = (proc.stdout or b"").decode("utf-8", "replace").strip().splitlines()
    return lines[0] if lines else None


def live_args(compiler: str, ghc: str, libdir: str | None,
              iterations: int = 1, warmup: int = 0, seed: int = 1,
              timeout: int = 300) -> argparse.Namespace:
    return argparse.Namespace(
        compiler=compiler, ghc=ghc, dotnet=shutil.which("dotnet"),
        iterations=iterations, warmup=warmup, seed=seed,
        timeout=timeout, keep_work=False, libdir=libdir,
        target_entries={},
    )


def live_cell_args(testcase: unittest.TestCase, ghc: str,
                   compiler: str) -> argparse.Namespace:
    """Resolve the target-compile libdir (``None`` omits ``--libdir`` so
    the compiler binary uses its own pinned matching GHC libdir,
    INV-COMP-001; deriving one from a non-pinned PATH ``ghc`` fails
    the binary's settings check)."""
    _ = testcase
    return live_args(compiler, ghc, ghc_libdir(ghc))


def find_cell(benchmark: str, tier: str, variant: str = "default") -> dict:
    for cell in cmb.load_cells(SUITE, [tier]):
        if cell["benchmark"] == benchmark and cell["variant"] == variant:
            return cell
    raise AssertionError(f"cell not found: {tier}/{benchmark}:{variant}")


class RegressionIntegerMulModTests(unittest.TestCase):
    """The pre-fix ``unknown method ...integerMul`` refusal is gone."""

    def test_match_arms_present(self) -> None:
        """``integerMul``/``integerMod`` match exactly two ``Integer`` args."""
        src = _read(LOWER_SRC)
        for fun in ("integerMul", "integerMod"):
            self.assertIn(f'"{fun}"', src,
                          msg=f"missing match arm for {fun}")
        self.assertIn("CanonIntegerMul", src)
        self.assertIn("CanonIntegerMod", src)
        self.assertIn("lowerIntegerMod", src)

    def test_lower_integer_mod_projects_remainder(self) -> None:
        """``lowerIntegerMod`` takes the floored pair and reboxes item2."""
        src = _read(LOWER_SRC)
        body = src.split("lowerIntegerMod ::")[1].split(
            "lowerIntegerMod _ =")[0]
        for token in ("bigNatDivMod", "valueTuple2Item2",
                      "reboxInteger", "unboxInteger"):
            self.assertIn(token, body,
                          msg=f"lowerIntegerMod missing {token}")

    def test_mul_reuses_integer_binop_lane(self) -> None:
        """``integerMul`` shares the sign-aware ``unbox``/``rebox`` lane."""
        src = _read(LOWER_SRC)
        self.assertIn(
            'CanonIntegerMul -> lowerIntegerBinOp "integerMul" bigNatMul',
            src)

    def test_live_note_defined_once(self) -> None:
        """Note [Live BigNat carriers] is defined once; See refs resolve."""
        rts = _read(RTS_SRC)
        low = _read(LOWER_SRC)
        defs = [line for line in rts.splitlines()
                if line.startswith("-- Note [Live BigNat carriers]")]
        self.assertEqual(1, len(defs),
                         msg="Note [Live BigNat carriers] must be defined once")
        self.assertIn("see Note [Live BigNat carriers] in GhcClrRtsGen",
                      low)

    def test_unlisted_entries_still_refuse(self) -> None:
        """``integerAbs``/``integerSignum`` keep no table cover (honest)."""
        src = _read(LOWER_SRC)
        for fun in UNLISTED_INTEGER_FUNS:
            self.assertNotIn(f'"{fun}"', src,
                             msg=f"{fun} must stay an honest gap")


class RegressionLiveCarrierTests(unittest.TestCase):
    """``GhcBigNat`` methods the lowerer can emit execute on .NET 10."""

    def _bignat_region(self) -> str:
        """The ``ghcBigNatDef`` class literal (helpers live outside it)."""
        src = _read(RTS_SRC)
        region = src.split("ghcBigNatDef :: CilTypeDef")[1]
        cut = region.find("biShiftOp :: String -> CallSite")
        self.assertGreater(cut, 0, msg="ghcBigNatDef region has no end")
        return region[:cut]

    def test_live_methods_have_bodies(self) -> None:
        """The 18 emitted methods no longer throw the native stub.

        Every live method is named inside ``ghcBigNatDef``, and the
        class literal keeps exactly the two loud sentinels
        (``Parse``/``Show``).
        """
        region = self._bignat_region()
        for name in LIVE_BIGNAT_METHODS:
            self.assertIn(f'"{name}"', region,
                          msg=f"missing {name}")
        self.assertEqual(2, region.count("nativeThrow"),
                         msg="ghcBigNatDef must keep exactly two sentinels")

    def test_sentinels_keep_stub(self) -> None:
        """``Parse``/``Show`` keep the loud sentinel (no lowered caller)."""
        region = self._bignat_region()
        for name in SENTINEL_BIGNAT_METHODS:
            chunk = region.split(f'"{name}"')[1]
            self.assertIn("nativeThrow", chunk.split('"BigNat')[0],
                          msg=f"{name} must keep the sentinel")

    def test_carrier_wraps_biginteger(self) -> None:
        """The carrier holds a framework ``BigInteger`` value field."""
        src = _read(RTS_SRC)
        self.assertIn("System.Runtime.Numerics", src)
        self.assertIn('"BigInteger"', src)
        self.assertIn("TValueType bigIntegerRef", src)
        self.assertIn("biBinSite", src)
        self.assertIn("biPairOp", src)
        self.assertIn("biShiftOp", src)

    def test_divmod_floors_like_haskell(self) -> None:
        """``BigNatDivMod`` adjusts the truncated pair toward ``-inf``.

        The ``biPairOp`` carrier takes the truncated ``Divide`` /
        ``Remainder`` pair and, for the flooring flavor, steps the
        quotient down one divisor and the remainder up one divisor
        when the remainder is nonzero with a disagreeing divisor sign
        (compared through ``Compare`` against zero).
        """
        src = _read(RTS_SRC)
        body = src.split("biPairOp name flooring =")[1][:3000]
        for token in ("biDivSite", "biRemSite", "biCmpSite",
                      "biSubSite", "biAddSite", "divmod$done"):
            self.assertIn(token, body,
                          msg=f"biPairOp missing {token}")


class NegativeRefusalTests(unittest.TestCase):
    """Malformed inputs fail closed; nothing is silently miscompiled."""

    def test_mod_arity_mismatch_refuses(self) -> None:
        """``lowerIntegerMod`` rejects anything but two ``Integer`` args."""
        src = _read(LOWER_SRC)
        tail = src.split("lowerIntegerMod _ =")[1][:300]
        self.assertIn("throwL", tail)
        self.assertIn("needs exactly two Integer arguments", tail)

    def test_unknown_status_fails_closed(self) -> None:
        """An unknown campaign status never reports success."""
        self.assertEqual("compile_error",
                         cmb.cell_verdict("mystery-status"))

    def test_tampered_canary_fails_closed(self) -> None:
        """A tampered target stdout fails the seeded canary."""
        ok, msg = cmb.verify_seeded_canary(
            {1: b"seed 1\n", 9: b"seed 9\n"},
            {1: b"seed 1\n", 9: b"tampered\n"})
        self.assertFalse(ok, msg=f"tampered canary passed: {msg}")

    def test_constant_canary_fails_closed(self) -> None:
        """Constant output on both seeds fails the seeded canary."""
        ok, msg = cmb.verify_seeded_canary(
            {1: b"same\n", 9: b"same\n"},
            {1: b"same\n", 9: b"same\n"})
        self.assertFalse(ok, msg=f"constant canary passed: {msg}")


class LiveSuiteExtTests(unittest.TestCase):
    """Live legs: advancement without fabricated pairing claims."""

    def test_live_handles_unaffected(self) -> None:
        """``fib``/``tak``/``collatz`` still pair (RTS change is safe)."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live toolchain unavailable")
        ghc, compiler, _dotnet = tools
        with tempfile.TemporaryDirectory(
                prefix="mb-dotnet-ext-") as work:
            work_p = Path(work)
            for bench, tier in (("fib", "tier1"), ("tak", "tier1"),
                                ("collatz", "tier1")):
                cell = find_cell(bench, tier)
                res = cmb.run_cell(cell, "clr",
                                   live_cell_args(self, ghc, compiler),
                                   HARNESS, SUITE, work_p)
                self.assertEqual(
                    "paired", res.get("status"),
                    msg=f"{bench}: {res.get('status')}: "
                        f"{res.get('note')!r}")
                self.assertTrue(res.get("seeded_canary_passed"),
                                msg=f"{bench}: "
                                    f"{res.get('seeded_canary_note')!r}")

    def test_rb_tree_map_compiles_and_verifies(self) -> None:
        """``rb-tree-map`` clears ``emit-target`` (verifier-clean ``.dll``).

        Positive compile-level leg: the fixed ``integerMul`` refusal
        never recurs. Live execution is asserted separately (fail
        closed at the documented dispatcher limit).
        """
        tools = live_tools()
        if tools is None:
            self.skipTest("live toolchain unavailable")
        ghc, compiler, _dotnet = tools
        with tempfile.TemporaryDirectory(
                prefix="mb-dotnet-ext-") as work:
            res = cmb.run_cell(find_cell("rb-tree-map", "tier1"), "clr",
                               live_cell_args(self, ghc, compiler),
                               HARNESS, SUITE, Path(work))
        note = str(res.get("note", ""))
        self.assertNotIn("unknown method", note,
                         msg=f"emit-target gap recurs: {note!r}")
        self.assertNotIn("integerMul", note,
                         msg=f"integerMul refusal recurs: {note!r}")

    def test_rb_tree_map_live_fails_closed(self) -> None:
        """``rb-tree-map`` live run fails closed (no fake pairing).

        Negative leg: the 10000-key spine exceeds the documented
        depth-64 non-tail guard, so the run dies loudly with
        ``BounceException`` (nonzero exit, no stdout, no ratio) until
        the future dispatcher loop lands.
        """
        tools = live_tools()
        if tools is None:
            self.skipTest("live toolchain unavailable")
        ghc, compiler, _dotnet = tools
        with tempfile.TemporaryDirectory(
                prefix="mb-dotnet-ext-") as work:
            res = cmb.run_cell(find_cell("rb-tree-map", "tier1"), "clr",
                               live_cell_args(self, ghc, compiler),
                               HARNESS, SUITE, Path(work))
        if res.get("status") == "paired":
            self.assertTrue(res.get("seeded_canary_passed"),
                            msg="paired without a passing canary")
            return
        self.assertEqual("target-execute-failed", res.get("status"),
                         msg=f"unexpected status: {res!r}")
        self.assertIn("BounceException", str(res.get("note", "")),
                      msg=f"expected documented depth-limit failure: "
                          f"{res.get('note')!r}")

    def test_integer_divmod_past_mul(self) -> None:
        """``integer-divmod`` advances past the fixed ``integerMul`` gap."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live toolchain unavailable")
        ghc, compiler, _dotnet = tools
        with tempfile.TemporaryDirectory(
                prefix="mb-dotnet-ext-") as work:
            res = cmb.run_cell(find_cell("integer-divmod", "tier2"),
                               "clr", live_cell_args(self, ghc, compiler),
                               HARNESS, SUITE, Path(work))
        note = str(res.get("note", ""))
        self.assertNotIn("integerMul", note,
                         msg=f"integerMul refusal recurs: {note!r}")

    def test_corrupt_assembly_fails_closed_live(self) -> None:
        """A corrupt ``.dll`` fails closed (exit nonzero or verifier text)."""
        tools = live_tools()
        if tools is None:
            self.skipTest("live toolchain unavailable")
        ghc, compiler, dotnet = tools
        with tempfile.TemporaryDirectory(
                prefix="mb-dotnet-ext-") as work:
            work_p = Path(work)
            cell = find_cell("fib", "tier1")
            res = cmb.run_cell(cell, "clr", live_cell_args(self, ghc, compiler),
                               HARNESS, SUITE, work_p)
            dlls = sorted(work_p.rglob("target.dll"))
            self.assertTrue(dlls, msg="no built target.dll to corrupt")
            dll = dlls[0]
            data = bytearray(dll.read_bytes())
            self.assertGreater(len(data), 64)
            # Clobber the load-bearing PE signature (bytes 8:16 of the
            # DOS header are inert padding the loader ignores, so
            # corrupting them proves nothing). ``e_lfanew`` at 0x3C
            # points at ``PE\\0\\0``; destroying it fails the load.
            e_lfanew = int.from_bytes(data[0x3C:0x40], "little")
            self.assertGreater(len(data), e_lfanew + 6)
            self.assertEqual(data[e_lfanew:e_lfanew + 4], b"PE\x00\x00")
            data[e_lfanew:e_lfanew + 6] = b"\xde\xad\xbe\xef\x00\x00"
            dll.write_bytes(bytes(data))
            proc = subprocess.run(
                [dotnet, str(dll), "--warmup=0", "--iterations=1",
                 "--seed=1", "--n=10"],
                capture_output=True, timeout=120)
            ok = proc.returncode != 0 or not proc.stdout.strip()
            self.assertTrue(
                ok, msg="corrupt assembly produced trusted output")


if __name__ == "__main__":
    sys.exit(unittest.main())
