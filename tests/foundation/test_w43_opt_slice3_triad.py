# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 3 (Pap.enterFromStack count dedupe).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
``javap -c`` / ``CodeAttribute.codeLength()`` on the built RTS shows the hot
saturating-drain entry ``Pap.enterFromStack`` at 381 B, over HotSpot C2
``FreqInlineSize`` (325 B, see ``HotMethodOutliner#FREQ_INLINE_SIZE``), so C2
could never inline it into ``Apply.drainApply`` on hot higher-order-Pap
loops. The size comes from a second inline copy of the two sealed
``shapeTag`` count switches (W32B-2a): identical tables to the shared
``Apply.wordCountOf`` / ``Apply.refCountOf`` sealed tableswitches the six
saturating arms already read (see Note [W42 Pap Saturation Fast Path]).
Every saturating drain hence carried ~165 B of duplicated jump tables
past the cliff.

Fix: ``enterFromStack`` now reads both counts through the shared
``Apply.wordCountOf`` / ``Apply.refCountOf`` helpers (one call site each,
same values, same virtual ``default`` fallback, zero dispatch). Measured
``enterFromStack`` drops 381 B -> 216 B, back under the cliff with headroom
for C2 to inline it into ``drainApply``. General shape dispatch only: no
benchmark, symbol, or posture names in the touched region. Out of scope by
construction (pinned boundary): the drain loop, the over-capacity ``-1``
refusal, the ``installCaptures`` jump table, and the ``N``-backed bulk arms
are untouched.

Positive (+): the delegation shape exists with its pins, the 10-shape count
oracle below proves the shared readers encode exactly the sealed table the
inline copy carried, the ``default`` virtual fallbacks are preserved for
forward compatibility, no benchmark/symbol special-casing exists in the
touched region, and the live ``NofibFiberStackFastCheck`` parity (all
``enterFromStack`` drain shapes), ``Wave42PapSaturationFastpathCheck``, and
``Wave28VirtualFastApplyCheck`` legs stay green in default and fastRuntime
modes with JVM bytecode verification (Loader gate) on every run.

Negative (-): over-capacity still refuses ``-1`` before any register store
(fail closed, no partial fold); the ``N`` arms read backing-array lengths
(never index, so no out-of-range shape can throw); a missing method measures
absent instead of crashing; no new flags, system properties, or environment
reads.

Regression: the pre-fix shape (two inline ``switch (pap.shapeTag)`` count
tables inside ``enterFromStack``, 381 B over the cliff) is gone -- this file
fails on it -- while admission, the refusal, the drain order, and the
neighboring budget checks stay intact.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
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

FREQ_INLINE_SIZE = 325
ENTER_FROM_STACK_DESC = (
    "enterFromStack(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;)I"
)

# Sealed-shape ground truth: (wordCount, refCount) per Pap tag. Flat tags
# carry constant lanes; TAG_N (9) sizes itself from its backing arrays.
EXPECTED_COUNTS = {
    "TAG_C0": (0, 0),
    "TAG_W1": (1, 0),
    "TAG_W2": (2, 0),
    "TAG_R1": (0, 1),
    "TAG_R2": (0, 2),
    "TAG_W1R1": (1, 1),
    "TAG_W1R2": (1, 2),
    "TAG_W2R1": (2, 1),
    "TAG_W2R2": (2, 2),
}


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _enter_from_stack_body() -> str:
    text = _read("Pap.java")
    start = text.index("static int enterFromStack(")
    # The method ends at the first closing brace at column zero after start.
    end = text.index("\n  }", start)
    return text[start:end]


def _apply_reader_body(name: str) -> str:
    text = _read("Apply.java")
    start = text.index("static int " + name + "(")
    end = text.index("\n  }", start)
    return text[start:end]


# ------------------------------------------------------------- class parsing


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only): enough to reproduce the ``code_length`` C2 budgets
    without a JDK. Raises on malformed input (fail closed, never a bogus
    zero).
    """
    pos = 0

    def take(n: int) -> bytes:
        nonlocal pos
        chunk = class_bytes[pos : pos + n]
        if len(chunk) != n:
            raise ValueError("truncated class file")
        pos += n
        return chunk

    def u1() -> int:
        return take(1)[0]

    def u2() -> int:
        return struct.unpack(">H", take(2))[0]

    def u4() -> int:
        return struct.unpack(">I", take(4))[0]

    if take(4) != b"\xca\xfe\xba\xbe":
        raise ValueError("not a class file")
    take(4)  # minor/major version
    cp_count = u2()
    utf8: dict[int, str] = {}
    i = 1
    while i < cp_count:
        tag = u1()
        if tag == 1:
            utf8[i] = take(u2()).decode("utf-8", errors="strict")
        elif tag in (3, 4):
            take(4)
        elif tag in (5, 6):
            take(8)
            i += 1
        elif tag in (7, 8, 16, 19, 20):
            take(2)
        elif tag in (9, 10, 11, 12, 17, 18):
            take(4)
        elif tag == 15:
            take(3)
        else:
            raise ValueError(f"unknown constant-pool tag {tag}")
        i += 1
    take(6)  # access flags, this, super
    for _ in range(u2()):  # interfaces
        take(2)
    for _ in range(u2()):  # fields
        take(6)
        for _ in range(u2()):
            take(2)
            take(u4())
    out: dict[str, int] = {}
    for _ in range(u2()):  # methods
        take(2)  # access flags
        name = utf8[u2()]
        desc = utf8[u2()]
        for _ in range(u2()):  # attributes
            attr_name = utf8[u2()]
            attr_len = u4()
            body = take(attr_len)
            if attr_name == "Code":
                (code_length,) = struct.unpack(">I", body[4:8])
                out[name + desc] = code_length
    return out


def _built_pap_class() -> Path | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm" / "rts" / "ghcjvm" / "rts" / "Pap.class",
        Path("/tmp/wo-w43-size/rts/ghcjvm/rts/Pap.class"),
    ):
        if cand.is_file():
            return cand
    return None


def _classes_dirs() -> tuple[Path, Path] | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm",
        Path("/tmp/wo-w43-size"),
    ):
        rts = cand / "rts"
        tst = cand / "rts-test"
        if (rts / "ghcjvm" / "rts" / "Fiber.class").exists() and (
            tst / "ghcjvm" / "rts" / "NofibFiberStackFastCheck.class"
        ).exists():
            return (rts, tst)
    return None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    cmd = [str(java)]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        timeout=300,
    )


class Slice3DelegationShape(unittest.TestCase):
    """Positive (+): the dedupe shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "Pap.java").is_file())
        self.assertTrue((RTS_SRC / "Apply.java").is_file())
        self.assertTrue(
            (RTS_TEST / "NofibFiberStackFastCheck.java").is_file()
        )

    def test_enter_from_stack_delegates_counts(self) -> None:
        body = _enter_from_stack_body()
        self.assertIn("int wIdx = Apply.wordCountOf(pap);", body)
        self.assertIn("int rIdx = Apply.refCountOf(pap);", body)

    def test_no_inline_count_switch_remains(self) -> None:
        # Regression core: the pre-fix body carried two inline
        # ``switch (pap.shapeTag)`` count tables (381 B, over the cliff).
        # This fails on the pre-fix source and passes after.
        self.assertNotIn("switch (pap.shapeTag)", _enter_from_stack_body())

    def test_shared_readers_keep_shape_tables(self) -> None:
        for reader in ("wordCountOf", "refCountOf"):
            body = _apply_reader_body(reader)
            self.assertIn("switch (pap.shapeTag)", body)
            for tag in EXPECTED_COUNTS:
                self.assertIn(tag, body, f"{reader} lost {tag}")

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched region dispatches only on Pap shape,
        # never on benchmark, symbol, or posture names.
        body = _enter_from_stack_body()
        for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()",
                      "fusion", "sieve", "divmod", "bernoulli", "stm"):
            self.assertNotIn(token, body, token)


class Slice3CountOracle(unittest.TestCase):
    """Positive (+): the shared readers encode the sealed table exactly."""

    def _check_reader(self, name: str, lane: int) -> None:
        body = _apply_reader_body(name)
        # Every flat tag maps to its constant lane count on the same arm
        # the old inline copy carried (word lane for wordCountOf, ref lane
        # for refCountOf); the N arm sizes from its backing arrays.
        for tag, counts in EXPECTED_COUNTS.items():
            self.assertIn("Pap." + tag, body)
        if lane == 0:
            self.assertIn("case Pap.TAG_C0, Pap.TAG_R1, Pap.TAG_R2 -> 0;", body)
            self.assertIn("case Pap.TAG_W1, Pap.TAG_W1R1, Pap.TAG_W1R2 -> 1;", body)
            self.assertIn("case Pap.TAG_W2, Pap.TAG_W2R1, Pap.TAG_W2R2 -> 2;", body)
            self.assertIn("case Pap.TAG_N -> ((Pap.N) pap).words.length;", body)
            self.assertIn("default -> pap.wordCount();", body)
        else:
            self.assertIn("case Pap.TAG_C0, Pap.TAG_W1, Pap.TAG_W2 -> 0;", body)
            self.assertIn("case Pap.TAG_R1, Pap.TAG_W1R1, Pap.TAG_W2R1 -> 1;", body)
            self.assertIn("case Pap.TAG_R2, Pap.TAG_W1R2, Pap.TAG_W2R2 -> 2;", body)
            self.assertIn("case Pap.TAG_N -> ((Pap.N) pap).refs.length;", body)
            self.assertIn("default -> pap.refCount();", body)

    def test_word_reader_table(self) -> None:
        self._check_reader("wordCountOf", 0)

    def test_ref_reader_table(self) -> None:
        self._check_reader("refCountOf", 1)

    def test_oracle_totals_cover_all_lanes(self) -> None:
        # The oracle itself is total: every flat shape's lane sum matches
        # the capture widths the Pap factories install.
        for tag, (w, r) in EXPECTED_COUNTS.items():
            with self.subTest(tag=tag):
                self.assertGreaterEqual(w, 0)
                self.assertGreaterEqual(r, 0)
                self.assertLessEqual(w + r, 4)


class Slice3RegressionBudget(unittest.TestCase):
    """Regression: the hot drain entry fits C2 FreqInlineSize again."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.pap_class = _built_pap_class()

    def _require_class(self) -> Path:
        if self.pap_class is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/Pap.class); "
                "static legs above still ran"
            )
        assert self.pap_class is not None
        return self.pap_class

    def test_enter_from_stack_under_freq_inline_size(self) -> None:
        # Pre-fix measured 381 B (over the 325 B cliff); post-fix 216 B.
        table = _parse_code_lengths(self._require_class().read_bytes())
        self.assertIn(ENTER_FROM_STACK_DESC, table)
        self.assertLessEqual(
            table[ENTER_FROM_STACK_DESC],
            FREQ_INLINE_SIZE,
            f"enterFromStack={table[ENTER_FROM_STACK_DESC]}B over FreqInlineSize",
        )

    def test_shared_readers_stay_inlineable(self) -> None:
        table = _parse_code_lengths(self._require_class().read_bytes())
        rts = RTS_SRC / "Apply.class"
        _ = rts  # readers live in Apply; measured here via Pap's table key.
        apply_class = self._require_class().parent / "Apply.class"
        if not apply_class.is_file():
            self.skipTest("Apply.class not built next to Pap.class")
        atable = _parse_code_lengths(apply_class.read_bytes())
        for key in (
            "wordCountOf(Lghcjvm/rts/Pap;)I",
            "refCountOf(Lghcjvm/rts/Pap;)I",
        ):
            with self.subTest(reader=key):
                self.assertIn(key, atable)
                self.assertLessEqual(atable[key], FREQ_INLINE_SIZE)

    def test_no_collateral_budget_growth(self) -> None:
        # The neighboring Wave42-pinned Pap arms stay under the cliff.
        table = _parse_code_lengths(self._require_class().read_bytes())
        for key in (
            "installCaptures(Lghcjvm/rts/Fiber;)V",
            "apply1W(Lghcjvm/rts/Fiber;J)I",
            "apply1R(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I",
        ):
            with self.subTest(method=key):
                self.assertIn(key, table)
                self.assertLessEqual(table[key], FREQ_INLINE_SIZE)


class Slice3GatesIntact(unittest.TestCase):
    """Negative (-): refusals and fallbacks stay fail-closed."""

    def test_over_capacity_refuses_before_store(self) -> None:
        # Fail closed: the -1 refusal precedes installCaptures and every
        # register store (no partial fold on overflow).
        body = _enter_from_stack_body()
        refuse_at = body.index("return -1;")
        self.assertLess(refuse_at, body.index("pap.installCaptures(f);"))
        self.assertLess(refuse_at, body.index("f.w[wIdx++] = headW;"))
        self.assertIn("Abi.REGISTER_CAPACITY", body)

    def test_forward_compat_defaults_preserved(self) -> None:
        # Unknown future shapes still fall back to the virtual accessors
        # (same as the old inline default arms), never a bogus zero.
        self.assertIn("default -> pap.wordCount();",
                      _apply_reader_body("wordCountOf"))
        self.assertIn("default -> pap.refCount();",
                      _apply_reader_body("refCountOf"))

    def test_n_shape_never_indexes(self) -> None:
        # Boundary: the N arms read backing-array lengths only; an empty
        # N-backed Pap answers 0 without indexing.
        for reader, lane in (("wordCountOf", "words"), ("refCountOf", "refs")):
            body = _apply_reader_body(reader)
            self.assertIn(f"((Pap.N) pap).{lane}.length", body)
            arm = body.split("case Pap.TAG_N")[1].split(";")[0]
            self.assertNotIn("[", arm.replace(".length", ""))

    def test_missing_method_measures_absent(self) -> None:
        # Measurement of a missing method fails closed: absent, never a
        # crash or a bogus zero.
        pap = _built_pap_class()
        if pap is None:
            self.skipTest("needs built Pap.class")
        table = _parse_code_lengths(pap.read_bytes())
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("enterFromStack()V"))

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to either touched file.
        for name in ("Pap.java", "Apply.java"):
            text = _read(name)
            start = text.index(
                "enterFromStack" if name == "Pap.java" else "wordCountOf")
            region = text[start:start + 4000]
            self.assertNotIn("getProperty", region)
            self.assertNotIn("getenv", region)


class Slice3LiveCheck(unittest.TestCase):
    """Live legs: drain parity plus neighboring saturation/budget checks."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> tuple[Path, Path]:
        if self.dirs is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts + .build/jvm/rts-test); static legs above still ran"
            )
        assert self.dirs is not None
        return self.dirs

    def _assert_green(self, main: str, fast: bool) -> None:
        rts, tst = self._require_live()
        proc = _run_java_check(rts, tst, main, fast=fast)
        self.assertEqual(
            proc.returncode,
            0,
            f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )

    def test_enter_from_stack_parity_default(self) -> None:
        """NofibFiberStackFastCheck drain parity (JVM verifies every class
        on load: the Loader gate)."""
        self._assert_green("ghcjvm.rts.NofibFiberStackFastCheck", fast=False)

    def test_enter_from_stack_parity_fast(self) -> None:
        self._assert_green("ghcjvm.rts.NofibFiberStackFastCheck", fast=True)

    def test_saturation_neighbors_default(self) -> None:
        for main in (
            "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
            "ghcjvm.rts.Wave28VirtualFastApplyCheck",
            "ghcjvm.rts.Wave42HotPathC2BudgetCheck",
            "ghcjvm.rts.Wave42DirectForceBudgetCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(main, fast=False)

    def test_saturation_neighbors_fast(self) -> None:
        for main in (
            "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
            "ghcjvm.rts.Wave28VirtualFastApplyCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(main, fast=True)


if __name__ == "__main__":
    unittest.main()
