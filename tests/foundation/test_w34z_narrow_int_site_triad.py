# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W34Z narrow int-carrier FFI downcall sites.

Diagnosis (general FFI linkage fast path, INV-QUAL-006): a verified
32-bit C leaf (``int32``/``word32``) already carries a pristine
exact-type FFM downcall handle, but the bootstrap bound every scalar
site through the adapted long-lane handle: an ``explicitCastArguments``
widening/narrowing layer plus per-call carrier work on each call, even
when the site type (``(int)int``, ``(int,int)int``,
``(int,long)long``, ``(int)void``) already matched the leaf exactly.

Fix: ``FfiDowncallBootstrap.planSite`` prefers
``MallocOps.planExactLeafHandle`` (reference equality with the plan's
own ``critical(false)`` handle when its type equals the site type, and
``null`` otherwise) before the cached long-lane ``planLeafHandle`` /
``adaptVerifiedLeaf`` fallback. Dispatch is purely on plan shape and
handle-type equality: no benchmark, symbol, or posture names anywhere
near the touched region, and the fixtures below use dedicated ``w34z_``
C leaves so no real workload is special-cased.

Positive (+): 32-bit and mixed-width sites bind the pristine handle
(reference equality), agree bit-for-bit with the long-lane path on
signed/unsigned boundary values, preserve errno, and run void leaves;
the Python oracle below pins the leaf math independently.

Negative (-): ``word8``/``int16`` (and by extension every non-32-bit
narrow lane) keep the long carrier -- no fake pristine handle exists
for an ``(int)int`` site, and the linked ``(long)long`` target is the
cached masked handle; an unresolvable symbol refuses loudly at call
time (``REFUSED``) and never synthesizes a result.

Regression: the linked 32-bit target must *be* the pristine handle,
not the adapted long-lane handle -- the ``site-is-pristine`` /
``site-not-adapted-long`` legs fail if binding ever reverts to
adaptation-only (the pre-W34Z shape). The compiler-emission half is out
of scope for this slice: current emission stays longs-only, pinned by
the ``Wave20FfiIndyAndSmallMemIntrinsicCheck`` narrow-rep indy count;
this triad pins the linkage half, which binds pristine for any
int-carrier site the moment one is emitted.
"""

from __future__ import annotations

import os
import random
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

MASK32 = (1 << 32) - 1


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _region(text: str, start_marker: str, end_marker: str) -> str:
    start = text.index(start_marker)
    end = text.index(end_marker, start)
    return text[start:end]


def _exact_handle_body() -> str:
    return _region(
        _read("MallocOps.java"),
        "public static java.lang.invoke.MethodHandle planExactLeafHandle(",
        "public static java.lang.invoke.MethodHandle directUnboxedHandle(",
    )


def _plan_site_body() -> str:
    return _region(
        _read("FfiDowncallBootstrap.java"),
        "private static CallSite planSite(",
        "private static MethodHandle adaptVerifiedLeaf(",
    )


def _check_body() -> str:
    return _read("Wave34ZNarrowIntSiteCheck.java", base=RTS_TEST)


def _strip_comments(src: str) -> str:
    """Remove block and line comments so token scans test code, not prose.

    The check's own generality statement legitimately names the concept
    ("no benchmark ... is special-cased"); dispatch is what must be clean.
    """
    import re
    no_block = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
    no_text_block = re.sub(r'"""[\s\S]*?"""', '""', no_block)
    return "\n".join(
        line.split("//", 1)[0] for line in no_text_block.splitlines()
    )


class W34ZPristineShape(unittest.TestCase):
    """Positive (+): the pristine exact-type binding shape exists."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_TEST / "Wave34ZNarrowIntSiteCheck.java").is_file())
        self.assertIn(
            "rts-w34z-narrow-int-site-check",
            (REPO_ROOT / "Makefile").read_text(encoding="utf-8"),
        )

    def test_exact_handle_equality_gate(self) -> None:
        # The pristine handle binds iff the plan's own handle already has
        # the site type: exact equality, else null (keep the adapted path).
        body = _exact_handle_body()
        self.assertIn("exact.type().equals(type)", body)
        self.assertIn("return exact;", body)
        self.assertIn("return null;", body)

    def test_plan_site_prefers_pristine(self) -> None:
        # Link order: pristine exact first, cached long-lane second,
        # explicit-cast adaptation last. Fails if binding reverts to
        # adaptation-only (the pre-W34Z shape).
        body = _plan_site_body()
        pristine_at = body.index("planExactLeafHandle")
        long_at = body.index("planLeafHandle")
        adapt_at = body.index("adaptVerifiedLeaf")
        self.assertLess(pristine_at, long_at)
        self.assertLess(long_at, adapt_at)
        self.assertIn("new ConstantCallSite(exact)", body)

    def test_malformed_and_unlinkable_refuse(self) -> None:
        body = _plan_site_body()
        self.assertIn("REFUSED: malformed", body)
        self.assertIn("REFUSED: cannot link", body)


def _transform(x: int) -> int:
    """Independent oracle for ``w34z_transform`` (mod-2^32 long math)."""
    return ((x & MASK32) * 2654435761 + 1013904223) & MASK32


def _i32_add(a: int, b: int) -> int:
    """Independent oracle for ``w34z_i32_add`` (wrapping, signed)."""
    s = ((a & MASK32) + (b & MASK32)) & MASK32
    return s - (1 << 32) if s >= (1 << 31) else s


TRANSFORM_GOLDENS: list[tuple[int, int]] = [
    (0x0, 0x3C6EF35F),
    (0x1, 0xDAA66D10),
    (0x2, 0x78DDE6C1),
    (0x7FFFFFFF, 0x1E3779AE),
    (0x80000000, 0xBC6EF35F),
    (0xFFFFFFFF, 0x9E3779AE),
    (0xDEADBEEF, 0xD927ED9E),
]

I32_ADD_VECTORS: list[tuple[int, int, int]] = [
    (0x7FFFFFFF, 1, -0x80000000),
    (-100, 42, -58),
    (-0x80000000, -1, 0x7FFFFFFF),
    (0, 0, 0),
]


class W34ZLeafOracle(unittest.TestCase):
    """Positive (+): the leaf math the agreement legs check."""

    def test_transform_goldens(self) -> None:
        for x, want in TRANSFORM_GOLDENS:
            with self.subTest(x=hex(x)):
                self.assertEqual(_transform(x), want)

    def test_transform_boundary_corpus(self) -> None:
        for x in (0, 1, 2, 0x7FFFFFFF, 0x80000000, 0xFFFFFFFF, 0xDEADBEEF):
            with self.subTest(x=hex(x)):
                got = _transform(x)
                self.assertGreaterEqual(got, 0)
                self.assertLessEqual(got, MASK32)

    def test_transform_seeded_random(self) -> None:
        rng = random.Random(0x34665A)
        for _ in range(2000):
            x = rng.getrandbits(32)
            got = _transform(x)
            self.assertGreaterEqual(got, 0)
            self.assertLessEqual(got, MASK32)
            # Deterministic: the same input always maps to the same word.
            self.assertEqual(_transform(x), got)

    def test_i32_add_wrap_vectors(self) -> None:
        for a, b, want in I32_ADD_VECTORS:
            with self.subTest(a=a, b=b):
                self.assertEqual(_i32_add(a, b), want)

    def test_mix_u8_i16_models(self) -> None:
        self.assertEqual((0xFFFFFFFF + 10) & ((1 << 64) - 1), 4294967305)
        self.assertEqual(~0 & 0xFF, 255)
        self.assertEqual(~0xFF & 0xFF, 0)
        self.assertEqual(-(1), -1)
        wrapped = (-(-32768)) & 0xFFFF
        self.assertEqual(wrapped - (1 << 16) if wrapped >= 32768 else wrapped, -32768)


class W34ZGenerality(unittest.TestCase):
    """INV-QUAL-006: rep-driven linkage, never benchmark/symbol-gated."""

    _BANNED = (
        "nofib", "NoFib", "benchmark", "Benchmark", "sieve", "bernoulli",
        "divmod", "stm", "ecosystem", "getName()",
    )

    def test_product_regions_have_no_special_casing(self) -> None:
        for body in (_exact_handle_body(), _plan_site_body()):
            for token in self._BANNED + ("w34z", "W34Z",):
                with self.subTest(token=token):
                    self.assertNotIn(token, body)

    def test_check_uses_dedicated_fixtures(self) -> None:
        # The live check drives dedicated w34z_ leaves, never real
        # workload, benchmark, or helper symbols. Scanned on
        # comment-stripped code: prose may name the generality concept,
        # and site.getClass().getName() is a ConstantCallSite type
        # assertion, not name-based dispatch.
        body = _strip_comments(_check_body())
        self.assertIn("w34z_transform", body)
        for token in (
            "nofib", "NoFib", "benchmark", "Benchmark", "sieve", "bernoulli",
            "divmod", "stm", "ecosystem",
        ):
            with self.subTest(token=token):
                self.assertNotIn(token, body)


class W34ZRefusalsAndRegression(unittest.TestCase):
    """Negative (-) refusal legs and the adaptation-only regression pin."""

    def test_narrow_lanes_keep_long_carrier(self) -> None:
        body = _check_body()
        for leg in (
            "w34z-u8-no-fake-pristine",
            "w34z-u8-binds-masked-long",
            "w34z-i16-no-fake-pristine",
            "w34z-i16-binds-long",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, body)

    def test_missing_symbol_refuses(self) -> None:
        body = _check_body()
        self.assertIn("w34z-missing-refuses", body)
        self.assertIn("REFUSED", body)

    def test_pristine_regression_pinned(self) -> None:
        # Fail on the pre-W34Z adaptation-only binding: the linked
        # target must be the pristine handle, never the long-lane one.
        body = _check_body()
        self.assertIn("w34z-site-is-pristine", body)
        self.assertIn("w34z-site-not-adapted-long", body)


def _classes_dirs() -> tuple[Path, Path] | None:
    rts = REPO_ROOT / ".build" / "jvm" / "rts"
    rtst = REPO_ROOT / ".build" / "jvm" / "rts-test"
    if (
        (rts / "ghcjvm" / "rts" / "Fiber.class").exists()
        and (rtst / "ghcjvm" / "rts" / "Wave34ZNarrowIntSiteCheck.class").exists()
    ):
        return (rts, rtst)
    return None


def _run_java_check(cp: str, main: str, fast: bool = False) -> subprocess.CompletedProcess[str]:
    java = JAVA_HOME / "bin" / "java" if JAVA_HOME.name != "" else Path("java")
    cmd = [str(java), "--enable-native-access=ALL-UNNAMED", "-Xmx1g"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", cp, main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class W34ZLiveCheck(unittest.TestCase):
    """Live legs: the linkage check plus FFI downcall/upcall neighbors."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(JAVA_HOME / "bin" / "java") if JAVA_HOME.name != "" else "java"
        )
        cls.cc_ok = (
            shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
        )

    def _require_live(self) -> tuple[Path, Path]:
        if self.dirs is None or self.java_ok is None or self.cc_ok is None:
            self.skipTest(
                "live legs need a JDK, a C compiler, and built RTS/test "
                "classes (.build/jvm/rts + .build/jvm/rts-test); "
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
        rts, rtst = self._require_live()
        return os.pathsep.join((str(rts), str(rtst)))

    def test_narrow_int_sites_default(self) -> None:
        self._assert_green(self._rts_cp(), "ghcjvm.rts.Wave34ZNarrowIntSiteCheck", False)

    def test_narrow_int_sites_fast(self) -> None:
        self._assert_green(self._rts_cp(), "ghcjvm.rts.Wave34ZNarrowIntSiteCheck", True)

    def test_ffi_downcall_upcall_neighbors(self) -> None:
        # ffi-downcall-upcall / unsafe-downcall neighbors stay green:
        # leaf verification, indy leaves, and the unsafe fast path share
        # the planSite / planLeafHandle linkage this slice prefers.
        for main in (
            "ghcjvm.rts.Wave16FfiLeafVerifierAndIndyCheck",
            "ghcjvm.rts.Wave29ALIndyLeafCheck",
            "ghcjvm.rts.Wave42UnsafeFfiFastPathCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)


if __name__ == "__main__":
    unittest.main()

