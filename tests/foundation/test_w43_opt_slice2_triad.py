# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 2 (single-division unsigned quotRem).

Diagnosis (Wave 43 general arithmetic optimization, INV-QUAL-006): warm
``word-bitops:wrapper`` regressed ~11.9ms -> ~16.7ms across
``ca3013650..2dd0f9a7e``. Window inspection (``git log -p`` over
``benchmarks/harness/BenchmarkHarness.hs``, ``jvm/rts/``,
``jvm/compiler/``, ``benchmarks/suite/tier*/word-bitops/``) shows the hot
closure-entry path untouched (``Thunk``/``Closure``/``Info``/``Apply``/``Con``
have zero diffs in the window), the codegen profiling delta provably emits
zero instructions when profiling is off, and the harness inline-discipline
restore (``46137a5b8``) is necessary but insufficient. ``javap -c`` on the
built RTS shows the remaining general per-iteration cost class: every
simultaneous unsigned divmod pair in the compiler emitters paid TWO
out-of-line ``Long.divideUnsigned``/``Long.remainderUnsigned`` divisions,
while the RTS small-magnitude divmod (``BigNatOps.quotRemMagSmall``, W34AD:
"1x1 needs one divideUnsigned plus a multiply-subtract instead of a second
hardware division") and the constant-divisor legs
(``EmitterSupport.emitQuotRemIntConst``) already use single-division plus a
multiply-subtract. The two compiler emitters were the last double-division
sites: ``WordFamily.quotRemWord#`` and the ``quotRemWord2#`` single-limb
fast path (the ``Integer``/``BigNat`` 1-limb lane).

Fix: each site now emits one ``divideUnsigned`` (still first, so a zero
divisor raises before any result store, exactly like before) plus
``r = n - q*d`` via ``lmul``/``lsub``. Java longs wrap mod 2^64 and
``q*d + r == n`` holds over the integers with ``0 <= r < d``, so the
recovered remainder is exact for every dividend/divisor pair. General
closure/shape dispatch only: no benchmark, symbol, or posture names in the
touched regions. Out of scope by construction (pinned boundary): the signed
``quotRemInt#``/narrow pairs keep their single ``ldiv``/``lrem`` instructions
and the single-need ``quotWord#``/``remWord#`` legs keep their lone calls.

Positive (+): the single-division shape exists in both emitters with the
division first, the exactness oracle below proves ``r = n - q*d`` recovers
the true unsigned remainder on boundary plus seeded-random pairs, the
single-need legs stay lone-call, no benchmark/symbol special-casing exists
in the touched regions, and the live ``WordArithmeticCheck`` (which emits
the real ``quotRemWord#`` emitter, bytecode-verifies it, and runs it) plus
the neighboring divmod/budget checks stay green.

Negative (-): a zero divisor still raises from the leading division before
any store (fail closed, no partial pair); the ``quotRemWord2#`` zero-divisor
and high-word guards still decline with ``ArithmeticException``; oversized
shapes still return null via the same fallback; ``d > n`` and ``n = 0``
answer ``q = 0, r = n``; adversarial extrema (2^64-1, 2^63, powers of two
around 2^32) match the unsigned oracle.

Regression: the pre-fix double-division shape (a ``remainderUnsigned`` call
inside either simultaneous-quotRem emitter body) is gone -- this file fails
on it -- while admission, result order, guards, and the neighboring checks
stay intact.
"""

from __future__ import annotations

import os
import random
import shutil
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
COMP_SRC = REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

MASK64 = (1 << 64) - 1


def _read(name: str) -> str:
    return (COMP_SRC / name).read_text(encoding="utf-8")


def _quotrem_word_body() -> str:
    text = _read("WordFamily.java")
    start = text.index('out.put("quotRemWord#"')
    end = text.index("});", start)
    return text[start:end]


def _quotrem2_fastpath_body() -> str:
    text = _read("WordQuotRem2Family.java")
    start = text.index("var fullLoop = cb.newLabel();")
    end = text.index("cb.goto_(done);", start)
    return text[start:end]


def _classes_dirs() -> tuple[Path, Path, Path] | None:
    rts = REPO_ROOT / ".build" / "jvm" / "rts"
    comp = REPO_ROOT / ".build" / "jvm" / "compiler"
    compt = REPO_ROOT / ".build" / "jvm" / "compiler-test"
    rtst = REPO_ROOT / ".build" / "jvm" / "rts-test"
    if (
        (rts / "ghcjvm" / "rts" / "Fiber.class").exists()
        and (comp / "ghcjvm" / "compiler" / "Codegen.class").exists()
        and (compt / "ghcjvm" / "compiler" / "WordArithmeticCheck.class").exists()
        and (rtst / "ghcjvm" / "rts" / "Wave33NBigNatDivModFastCheck.class").exists()
    ):
        return (rts, comp, rtst)
    return None


def _run_java_check(cp: str, main: str, fast: bool = False) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    cmd = [str(java)]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", cp, main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice2SingleDivisionShape(unittest.TestCase):
    """Positive (+): the single-division shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((COMP_SRC / "WordFamily.java").is_file())
        self.assertTrue((COMP_SRC / "WordQuotRem2Family.java").is_file())
        self.assertTrue((COMP_SRC / "EmitterSupport.java").is_file())

    def test_quotrem_word_single_division(self) -> None:
        # Quoted counts target emitted calls, never prose (comments may name
        # the intrinsic while describing the shape).
        body = _quotrem_word_body()
        self.assertEqual(body.count('"divideUnsigned"'), 1)
        self.assertNotIn('"remainderUnsigned"', body)
        self.assertIn("cb.lmul();", body)
        self.assertIn("cb.lsub();", body)
        # The quotient store precedes the remainder recovery, and the
        # recovery reloads the dividend, the stored quotient, and the
        # divisor in order (no recomputed division, no clobbered slot).
        div_at = body.index("divideUnsigned")
        store_q = body.index("cb.lstore(r[0]);")
        reload_n = body.index("cb.lload(a[0]);", store_q)
        reload_q = body.index("cb.lload(r[0]);", store_q)
        self.assertLess(div_at, store_q)
        self.assertLess(store_q, reload_n)
        self.assertLess(reload_n, reload_q)

    def test_quotrem2_fastpath_single_division(self) -> None:
        body = _quotrem2_fastpath_body()
        self.assertEqual(body.count('"divideUnsigned"'), 1)
        self.assertNotIn('"remainderUnsigned"', body)
        self.assertIn("cb.lmul();", body)
        self.assertIn("cb.lsub();", body)
        div_at = body.index('"divideUnsigned"')
        store_q = body.index("cb.lstore(r[0]);")
        self.assertLess(div_at, store_q)

    def test_division_still_first_fail_closed(self) -> None:
        # A zero divisor raises from the leading division before any result
        # store, exactly like the two-division shape (no partial pair).
        for body in (_quotrem_word_body(), _quotrem2_fastpath_body()):
            first_store = body.index("cb.lstore(")
            self.assertLess(body.index('"divideUnsigned"'), first_store)

    def test_single_need_legs_untouched(self) -> None:
        import re

        text = _read("WordFamily.java")
        # Each single-need leg is one lone out-of-line call on its own
        # statement (whitespace-tolerant; fails if anyone adds work there).
        legs = {
            "quotWord#": r'out\.put\("quotWord#",\s*EmitterSupport\.binary\(\s*'
            r'cb\s*->\s*cb\.invokestatic\(CD_Long,\s*"divideUnsigned",\s*'
            r'EmitterSupport\.JJ_J\)\)\);',
            "remWord#": r'out\.put\("remWord#",\s*EmitterSupport\.binary\(\s*'
            r'cb\s*->\s*cb\.invokestatic\(CD_Long,\s*"remainderUnsigned",\s*'
            r'EmitterSupport\.JJ_J\)\)\);',
        }
        for name, pattern in legs.items():
            with self.subTest(leg=name):
                self.assertIsNotNone(re.search(pattern, text))

    def test_signed_pairs_out_of_scope_pinned(self) -> None:
        # Boundary pin: signed pairs keep their single ldiv/lrem
        # instructions (one JVM instruction each, C2-friendly); only the
        # out-of-line unsigned library-call pairs are single-divisioned.
        text = (REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "IntFamily.java").read_text(encoding="utf-8")
        start = text.index('out.put("quotRemInt#"')
        body = text[start : text.index("});", start)]
        self.assertIn("cb.ldiv();", body)
        self.assertIn("cb.lrem();", body)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched regions dispatch only on operand/rep
        # shape, never on benchmark, symbol, or posture names.
        for body in (_quotrem_word_body(), _quotrem2_fastpath_body()):
            for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()",
                          "word-bitops", "divmod", "bernoulli", "sieve"):
                self.assertNotIn(token, body, token)


class Slice2ExactnessOracle(unittest.TestCase):
    """Positive (+): r = n - q*d recovers the exact unsigned remainder."""

    @staticmethod
    def _model(n: int, d: int) -> tuple[int, int]:
        q = n // d
        # The emitted sequence: q mod 2^64 is exact (q < 2^64 always), then
        # one wrapping multiply and one wrapping subtract.
        r = (n - ((q * d) & MASK64)) & MASK64
        return (q & MASK64, r)

    def _check_pair(self, n: int, d: int) -> None:
        self.assertNotEqual(d, 0)
        q, r = self._model(n, d)
        self.assertEqual(q, (n // d) & MASK64)
        self.assertEqual(r, n % d)
        # Reconstruction holds over the integers (no wrap in the true math).
        self.assertEqual(q * d + r, n)
        self.assertLess(r, d)

    def test_boundary_pairs(self) -> None:
        edges = [
            0, 1, 2, 3, 7, 255, 256, 65535, 65536, 1000003,
            0xFFFFFFFF, 0x100000000, 0x100000001,
            (1 << 63) - 1, 1 << 63, (1 << 63) + 1,
            (1 << 64) - 2, (1 << 64) - 1,
            0x0123456789ABCDEF, 0xFEDCBA9876543210,
        ]
        for n in edges:
            for d in edges:
                if d == 0:
                    continue
                with self.subTest(n=hex(n), d=hex(d)):
                    self._check_pair(n, d)

    def test_divisor_above_dividend_and_zero_dividend(self) -> None:
        # d > n answers q = 0, r = n; n = 0 answers q = 0, r = 0.
        for n, d in ((5, 1 << 63), (1, MASK64), (0, 1), (0, MASK64), (7, 1000003)):
            with self.subTest(n=n, d=d):
                self._check_pair(n, d)
                q, r = self._model(n, d)
                self.assertEqual((q, r), (0, n))

    def test_adversarial_extrema(self) -> None:
        # Adversarial (-) inputs from the 64-bit corners.
        cases = [
            (MASK64, MASK64, 1, 0),
            (MASK64, 1, MASK64, 0),
            (MASK64, 3, 6148914691236517205, 0),
            (1 << 63, 1, 1 << 63, 0),
            ((1 << 63) + 1, 1 << 63, 1, 1),
            (0xFFFFFFFFFFFFFFFF, 0x100000000, 0xFFFFFFFF, 0xFFFFFFFF),
        ]
        for n, d, q0, r0 in cases:
            with self.subTest(n=hex(n), d=hex(d)):
                self.assertEqual(self._model(n, d), (q0, r0))

    def test_seeded_random_pairs(self) -> None:
        rng = random.Random(0x2341)
        for _ in range(2000):
            n = rng.getrandbits(64)
            d = rng.getrandbits(64)
            if d == 0:
                continue
            self._check_pair(n, d)


class Slice2GatesIntact(unittest.TestCase):
    """Negative (-) + boundary: refusals and guards stay fail-closed."""

    def test_quotrem2_guards_intact(self) -> None:
        text = _read("WordQuotRem2Family.java")
        # Zero divisor and high-word overflow still decline loudly before
        # any division runs.
        self.assertIn('throwArithmetic(cb, "/ by zero");', text)
        self.assertIn('throwArithmetic(cb, "quotRemWord2#: high word >= divisor");', text)
        self.assertIn("compareUnsigned", text)

    def test_old_double_division_gone(self) -> None:
        # Regression: the pre-fix shape paid a second out-of-line division
        # per pair. This fails on the pre-fix bodies and passes after.
        self.assertNotIn('"remainderUnsigned"', _quotrem_word_body())
        self.assertNotIn('"remainderUnsigned"', _quotrem2_fastpath_body())

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to either touched file.
        for name in ("WordFamily.java", "WordQuotRem2Family.java"):
            text = _read(name)
            self.assertNotIn("getProperty", text)
            self.assertNotIn("getenv", text)
            self.assertNotIn("-fprof", text)
            self.assertNotIn("-Dghcjvm", text)


class Slice2LiveCheck(unittest.TestCase):
    """Live legs: the changed emitter plus neighboring divmod/budget checks."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> tuple[Path, Path, Path]:
        if self.dirs is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS/compiler classes "
                "(.build/jvm/rts + .build/jvm/compiler + tests); "
                "static legs above still ran"
            )
        assert self.dirs is not None
        return self.dirs

    def _assert_green(self, cp: str, main: str, fast: bool) -> None:
        proc = _run_java_check(cp, main, fast=fast)
        self.assertEqual(
            proc.returncode,
            0,
            f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )

    def _compiler_cp(self) -> str:
        rts, comp, _ = self._require_live()
        compt = REPO_ROOT / ".build" / "jvm" / "compiler-test"
        return os.pathsep.join((str(rts), str(comp), str(compt)))

    def _rts_cp(self) -> str:
        rts, _, rtst = self._require_live()
        return os.pathsep.join((str(rts), str(rtst)))

    def test_changed_emitter_verified_and_run(self) -> None:
        """WordArithmeticCheck emits the real quotRemWord# emitter, bytecode-
        verifies it (Loader gate), and runs the adjacent unsigned pair."""
        self._assert_green(self._compiler_cp(), "ghcjvm.compiler.WordArithmeticCheck", False)

    def test_bignat_divmod_neighbors_default(self) -> None:
        for main in (
            "ghcjvm.rts.Wave33NBigNatDivModFastCheck",
            "ghcjvm.rts.Wave41GeneralBignatDivModCheck",
            "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)

    def test_bignat_divmod_neighbors_fast(self) -> None:
        for main in (
            "ghcjvm.rts.Wave33NBigNatDivModFastCheck",
            "ghcjvm.rts.Wave41GeneralBignatDivModCheck",
            "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, True)

    def test_wave42_budgets_stay_green(self) -> None:
        for main in (
            "ghcjvm.rts.Wave42HotPathC2BudgetCheck",
            "ghcjvm.rts.Wave42DirectForceBudgetCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)


if __name__ == "__main__":
    unittest.main()
