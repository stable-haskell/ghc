# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 4 (single-division Natural small-word quotRem).

Diagnosis (Wave 43 general bignum optimization, INV-QUAL-006): the RTS
``Natural`` simultaneous pair ``BigNatOps.naturalQuotRem`` paid TWO
out-of-line ``Long.divideUnsigned``/``Long.remainderUnsigned`` divisions on
its hottest ``NS``/``NS`` small-word fast path, while every neighboring
simultaneous pair already uses one division plus a multiply-subtract: the
pure-limb ``quotRemMagSmall`` (W34AD: "1x1 needs one divideUnsigned plus a
multiply-subtract instead of a second hardware division"), the compiler
``WordFamily.quotRemWord#`` and ``quotRemWord2#`` single-limb emitters
(slice 2), and ``EmitterSupport.emitQuotRemIntConst``. The wide
``Natural``/``Integer`` legs share one division through their ``NEED_Q |
NEED_R`` kernels (``quotRemMagSmall``/``div22``/``truncShortCon``), so the
``NS``/``NS`` fast path was the last double-division site in the RTS.

Fix: the small-word path now runs one ``divideUnsigned`` (still first, so a
zero divisor declines before any division or store, exactly like before)
plus ``r = x - q*y`` via wrapping ``*``/``-``. Java longs wrap mod 2^64
and ``q*y + r == x`` holds over the integers with ``0 <= r < y``, so the
recovered remainder is exact for every dividend/divisor pair. General
magnitude dispatch only: no benchmark, symbol, or posture names in the
touched region. Out of scope by construction (pinned boundary): the wide
``NEED_Q | NEED_R`` kernels are untouched, the single-need ``naturalQuot``
/``naturalRem`` legs keep their lone calls, and the signed
``integerQuotRem``/``IntegerFastOps`` small legs keep their single ``ldiv``
/``lrem`` JVM instructions (slice-2 pin).

Positive (+): the single-division shape exists with its pins, the exactness
oracle below proves ``r = x - q*y`` recovers the true unsigned remainder
on boundary plus seeded-random pairs, the native GHC 9.14 oracle agrees on
the same ``Word64`` pair vectors, and the live ``Wave9BigNatCheck``,
``Wave34ADBignumAndFfiCheck``, and ``Wave10IntegerPathsCheck`` legs
(which drive ``naturalQuotRem`` directly, including its divide-by-zero
refusal) stay green in default and fastRuntime modes with ``-Xverify:all``
bytecode verification (Loader gate) plus the production-loader
``AssembleExecutableLoaderCheck`` on every run.

Negative (-): a zero divisor still returns ``false`` before any division,
charge, or register store (fail closed, no partial pair); ``d > n`` and
``n = 0`` answer ``q = 0, r = n``; oversized shapes still fall through to
the shared kernels via the same ``null`` view checks; adversarial extrema
(2^64-1, 2^63, powers of two around 2^32) match the unsigned oracle; no new
flags, system properties, or environment reads.

Regression: the pre-fix shape (a ``Long.remainderUnsigned`` call inside
the ``naturalQuotRem`` small-word body) is gone -- this file fails on it --
while admission, charge pairing, result order, guards, and the neighboring
checks stay intact.
"""

from __future__ import annotations

import os
import random
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"

sys.path.insert(0, str(REPO_ROOT / "scripts"))
import run_stackage_live_closure as probe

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


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _quotrem_small_body() -> str:
    """The NS/NS small-word fast path of ``naturalQuotRem``.

    Spans from the method entry to the wide-leg ``natView`` decode, so the
    counted division calls are exactly the fast-path pair (comments in the
    region never spell the ``Long.``-qualified call names).
    """
    text = _read("BigNatOps.java")
    start = text.index("public static boolean naturalQuotRem(")
    end = text.index("NatView va = natView(ca);", start)
    return text[start:end]


def _run_java_check(cp: str, main: str, fast: bool = False) -> subprocess.CompletedProcess[str]:
    java = JAVA_HOME / "bin" / "java" if JAVA_HOME.name != "" else Path("java")
    cmd = [str(java), "-Xverify:all"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", cp, main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


def _classes_dirs() -> tuple[Path, Path, Path] | None:
    rts = REPO_ROOT / ".build" / "jvm" / "rts"
    comp = REPO_ROOT / ".build" / "jvm" / "compiler"
    rtst = REPO_ROOT / ".build" / "jvm" / "rts-test"
    if (
        (rts / "ghcjvm" / "rts" / "Fiber.class").exists()
        and (comp / "ghcjvm" / "compiler" / "Codegen.class").exists()
        and (rtst / "ghcjvm" / "rts" / "Wave9BigNatCheck.class").exists()
    ):
        return (rts, comp, rtst)
    return None


ORACLE_VECTORS: list[tuple[int, int]] = [
    (0, 1),
    (0, MASK64),
    (1, 1),
    (5, 1 << 63),
    (1, MASK64),
    (7, 1000003),
    ((1 << 63) - 1, 1 << 63),
    (1 << 63, 1 << 63),
    ((1 << 63) + 1, 1 << 63),
    (MASK64, MASK64),
    (MASK64, 1),
    (MASK64, 3),
    (MASK64, 0x100000000),
    (0xFFFFFFFF, 0x100000000),
    (0x0123456789ABCDEF, 0xFEDCBA9876543210),
    (12345678901234567890, 987654321),
]


class Slice4SingleDivisionShape(unittest.TestCase):
    """Positive (+): the single-division shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "BigNatOps.java").is_file())
        self.assertTrue((RTS_TEST / "Wave9BigNatCheck.java").is_file())

    def test_small_word_single_division(self) -> None:
        # Operation-count gate: exactly one out-of-line division call in the
        # fast-path pair. Fails on the pre-fix double-division shape.
        body = _quotrem_small_body()
        self.assertEqual(body.count("Long.divideUnsigned"), 1)
        self.assertNotIn("Long.remainderUnsigned", body)
        self.assertIn("qv * y", body)

    def test_division_still_first_fail_closed(self) -> None:
        # The zero-divisor refusal precedes the division, and the division
        # precedes every charge and register store (no partial pair).
        body = _quotrem_small_body()
        refuse_at = body.index("if (y == 0L) {")
        div_at = body.index("Long.divideUnsigned")
        first_charge = body.index("chargeCon(f, infoNS);")
        first_store = body.index("f.r[0] = q;")
        self.assertLess(refuse_at, div_at)
        self.assertLess(div_at, first_charge)
        self.assertLess(div_at, first_store)

    def test_single_need_legs_untouched(self) -> None:
        # Boundary pin: naturalQuot/naturalRem keep their lone out-of-line
        # calls; only the simultaneous pair is single-divisioned.
        text = _read("BigNatOps.java")
        for name, call in (
            ("naturalQuot", "Long.divideUnsigned(x, y)"),
            ("naturalRem", "Long.remainderUnsigned(x, y)"),
        ):
            start = text.index(f"public static boolean {name}(")
            end = text.index("NatView va = natView(ca);", start)
            with self.subTest(leg=name):
                self.assertIn(call, text[start:end])

    def test_signed_pairs_out_of_scope_pinned(self) -> None:
        # Boundary pin (slice-2 discipline): the signed integerQuotRem
        # IS/IS leg keeps its single ldiv/lrem JVM instructions.
        text = _read("BigNatOps.java")
        start = text.index("public static boolean integerQuotRem(")
        end = text.index("UnboxedRet.RetRR dd =", start)
        body = text[start:end]
        self.assertIn("x / y", body)
        self.assertIn("x % y", body)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched region dispatches only on magnitude
        # shape, never on benchmark, symbol, or posture names.
        body = _quotrem_small_body()
        for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()",
                      "sieve", "divmod", "bernoulli", "stm", "ecosystem"):
            self.assertNotIn(token, body, token)


class Slice4ExactnessOracle(unittest.TestCase):
    """Positive (+): r = x - q*y recovers the exact unsigned remainder."""

    @staticmethod
    def _model(n: int, d: int) -> tuple[int, int]:
        q = n // d
        # The fixed sequence: q mod 2^64 is exact (q < 2^64 always), then
        # one wrapping multiply and one wrapping subtract.
        r = (n - ((q * d) & MASK64)) & MASK64
        return (q & MASK64, r)

    def _check_pair(self, n: int, d: int) -> None:
        self.assertNotEqual(d, 0)
        q, r = self._model(n, d)
        self.assertEqual(q, (n // d) & MASK64)
        self.assertEqual(r, n % d)
        # Reconstruction holds over the integers (no wrap in true math).
        self.assertEqual(q * d + r, n)
        self.assertLess(r, d)

    def test_boundary_pairs(self) -> None:
        edges = [
            0, 1, 2, 3, 7, 255, 256, 65535, 65536, 1000003,
            0xFFFFFFFF, 0x10000000, 0x100000000, 0x100000001,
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
        rng = random.Random(0x434)
        for _ in range(2000):
            n = rng.getrandbits(64)
            d = rng.getrandbits(64)
            if d == 0:
                continue
            self._check_pair(n, d)

    def test_ghc914_oracle_parity(self) -> None:
        """Native GHC 9.14 oracle agrees on the same Word64 pair vectors."""
        ghc = probe.resolve_ghc(None)
        if ghc is None:
            self.skipTest("needs the pinned native oracle ghc")
        src = (
            "import Data.Word (Word64)\n"
            "main :: IO ()\n"
            "main = mapM_ (\\(x, y) -> putStrLn (show (quot x y) "
            "++ \" \" ++ show (rem x y))) pairs\n"
            "  where pairs = [" + ",".join(f"({n},{d})" for n, d in ORACLE_VECTORS)
            + "] :: [(Word64, Word64)]\n"
        )
        with tempfile.TemporaryDirectory(prefix="w43-slice4-oracle-") as tmp:
            hs = Path(tmp) / "Qr.hs"
            hs.write_text(src, encoding="utf-8")
            exe = Path(tmp) / "qr"
            comp = subprocess.run(
                [str(ghc), "-O1", str(hs), "-o", str(exe)],
                capture_output=True, text=True, timeout=300,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr)
            run = subprocess.run(
                [str(exe)], capture_output=True, text=True, timeout=120
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            lines = run.stdout.split()
            self.assertEqual(len(lines), 2 * len(ORACLE_VECTORS))
            for i, (n, d) in enumerate(ORACLE_VECTORS):
                q, r = self._model(n, d)
                with self.subTest(n=hex(n), d=hex(d)):
                    self.assertEqual((int(lines[2 * i]), int(lines[2 * i + 1])), (q, r))


class Slice4GatesIntact(unittest.TestCase):
    """Negative (-): refusals and fallbacks stay fail-closed."""

    def test_zero_divisor_refuses_before_work(self) -> None:
        # Fail closed: the y == 0L refusal precedes the division, the
        # charges, and every register store (no partial pair, no charge).
        body = _quotrem_small_body()
        refuse_at = body.index("return false;")
        self.assertLess(refuse_at, body.index("Long.divideUnsigned"))
        self.assertLess(refuse_at, body.index("chargeCon(f, infoNS);"))
        self.assertLess(refuse_at, body.index("f.r[0] = q;"))

    def test_wide_legs_fall_through_unchanged(self) -> None:
        # Boundary: oversized shapes still fall through to the shared
        # NEED_Q | NEED_R kernels via the same null-view checks.
        text = _read("BigNatOps.java")
        start = text.index("public static boolean naturalQuotRem(")
        tail = text[start:start + 4000]
        self.assertIn("NatView va = natView(ca);", tail)
        self.assertIn("NEED_Q | NEED_R", tail)

    def test_old_double_division_gone(self) -> None:
        # Regression: the pre-fix shape paid a second out-of-line division
        # per pair. This fails on the pre-fix body and passes after.
        self.assertNotIn("Long.remainderUnsigned", _quotrem_small_body())

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to the touched file region.
        body = _quotrem_small_body()
        self.assertNotIn("getProperty", body)
        self.assertNotIn("getenv", body)
        self.assertNotIn("-Dghcjvm", body)


class Slice4LiveCheck(unittest.TestCase):
    """Live legs: Natural/Integer divmod parity plus neighbors, Loader-gated."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(JAVA_HOME / "bin" / "java") if JAVA_HOME.name != "" else "java"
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

    def _rts_cp(self) -> str:
        rts, _, rtst = self._require_live()
        return os.pathsep.join((str(rts), str(rtst)))

    def _full_cp(self) -> str:
        rts, comp, rtst = self._require_live()
        return os.pathsep.join((str(rts), str(comp), str(rtst)))

    def test_natural_quotrem_parity_default(self) -> None:
        """Wave9BigNatCheck drives naturalQuotRem directly (JVM verifies
        every class on load: the Loader gate, here explicit -Xverify:all)."""
        self._assert_green(self._rts_cp(), "ghcjvm.rts.Wave9BigNatCheck", False)

    def test_natural_quotrem_parity_fast(self) -> None:
        self._assert_green(self._rts_cp(), "ghcjvm.rts.Wave9BigNatCheck", True)

    def test_bignum_neighbors_default(self) -> None:
        for main in (
            "ghcjvm.rts.Wave34ADBignumAndFfiCheck",
            "ghcjvm.rts.Wave10IntegerPathsCheck",
            "ghcjvm.rts.Wave33NBigNatDivModFastCheck",
            "ghcjvm.rts.Wave41GeneralBignatDivModCheck",
            "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)

    def test_bignum_neighbors_fast(self) -> None:
        for main in (
            "ghcjvm.rts.Wave34ADBignumAndFfiCheck",
            "ghcjvm.rts.Wave10IntegerPathsCheck",
            "ghcjvm.rts.Wave33NBigNatDivModFastCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, True)

    def test_production_loader_gate(self) -> None:
        """AssembleExecutableLoaderCheck: the production loader gate."""
        self._assert_green(
            self._full_cp(), "ghcjvm.compiler.AssembleExecutableLoaderCheck", False
        )

    def test_wave42_budgets_stay_green(self) -> None:
        for main in (
            "ghcjvm.rts.Wave42HotPathC2BudgetCheck",
            "ghcjvm.rts.Wave42DirectForceBudgetCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)


if __name__ == "__main__":
    unittest.main()
