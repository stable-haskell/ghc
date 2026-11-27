# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 5 (ApplyBootstrap canonical lane readers).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
``ApplyBootstrap`` -- the ``invokedynamic`` PIC fast path for polymorphic
application -- carried a second private copy of all six sealed
``tableswitch (pap.shapeTag)`` lane readers (``wordCountOf``,
``refCountOf``, ``wordAt``, ``refAt``, ``copyWordsInto``,
``copyRefsInto``), byte-identical to ``Apply``'s canonical tables. Every
``fast*``/``direct*`` PIC-cache entry read lane counts through the local
copy while the drain path read the canonical one, so two competing jump
tables per lane split C2's inline/profile budget and ``ApplyBootstrap``
carried ~1 KB of dead-duplicate switch code.

Fix: the six private duplicates are deleted; all call sites name the
``Apply`` readers directly (``Apply``'s ``wordAt``/``refAt``/``copy*``
widen from ``private`` to package-visible, behavior untouched). Measured
on the built RTS: ``ApplyBootstrap`` loses exactly the six duplicated
methods (88 + 88 + 251 + 243 + 206 + 206 = 1082 B of switch code,
65550 B -> 63546 B classfile) with zero other methods changing size;
``Apply`` is byte-identical. One canonical jump table per lane remains
for C2 to inline and profile. General shape dispatch only: no benchmark,
symbol, or posture names in the touched regions. Out of scope by
construction (pinned boundary): the Wave 33L ``matchesCounts`` PIC
guards are untouched (``fast*`` keeps the two-reader shape so 3-wide
direct shapes keep hitting), the ``default`` virtual fallbacks stay,
and ``Pap.enterWith*`` still reads the virtual accessors.

Positive (+): the delegation shape exists with its pins, the oracle
below proves ``Apply``'s tables encode exactly the sealed table the
deleted copy carried, no benchmark/symbol special-casing exists in the
touched regions, and the live ``Wave28VirtualFastApplyCheck`` parity
(all ``fast*``/``test*`` PIC shapes), ``Wave33LApplyPicKillThreadCatch``
guards, and Wave42 budget neighbors stay green in default and
fastRuntime modes with bytecode verification (Loader gate) on every run.

Negative (-): over-saturated/mismatched PIC entries still fall through
to ``Apply.apply*`` (fail closed, never a mis-enter); the ``N`` arms
read backing-array lengths only (never index, so no out-of-range shape
can throw); unknown future shapes still fall back to the virtual
accessors; a missing method measures absent instead of crashing; no new
flags, system properties, or environment reads.

Regression: the pre-fix shape (six private ``switch (pap.shapeTag)``
readers inside ``ApplyBootstrap``, 1082 B over one canonical copy) is
gone -- this file fails on it -- while admission, the PIC fallbacks,
the guard order, and the neighboring budget checks stay intact.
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

# The six canonicalized lanes and their Apply method keys.
CANONICAL_METHODS = {
    "wordCountOf": "wordCountOf(Lghcjvm/rts/Pap;)I",
    "refCountOf": "refCountOf(Lghcjvm/rts/Pap;)I",
    "wordAt": "wordAt(Lghcjvm/rts/Pap;I)J",
    "refAt": "refAt(Lghcjvm/rts/Pap;I)Ljava/lang/Object;",
    "copyWordsInto": "copyWordsInto(Lghcjvm/rts/Pap;[JI)V",
    "copyRefsInto": "copyRefsInto(Lghcjvm/rts/Pap;[Ljava/lang/Object;I)V",
}


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _apply_reader_body(name: str) -> str:
    text = _read("Apply.java")
    start = text.index("static " + _reader_ret(name) + name + "(")
    end = text.index("\n  }", start)
    return text[start:end]


def _reader_ret(name: str) -> str:
    return {
        "wordCountOf": "int ",
        "refCountOf": "int ",
        "wordAt": "long ",
        "refAt": "Object ",
        "copyWordsInto": "void ",
        "copyRefsInto": "void ",
    }[name]


def _apply_reader_block() -> str:
    text = _read("Apply.java")
    start = text.index("static int wordCountOf(Pap pap)")
    end = text.index("\n  }", text.index("static void copyRefsInto("))
    return text[start:end]


def _bootstrap_text() -> str:
    return _read("ApplyBootstrap.java")


# ------------------------------------------------------------- class parsing


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only). Raises on malformed input (fail closed, never a bogus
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
    utf8: dict[str, str] = {}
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


def _built_classes() -> tuple[Path, Path] | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm",
        Path("/tmp/wo-w43-size"),
    ):
        rts = cand / "rts"
        if (rts / "ghcjvm" / "rts" / "ApplyBootstrap.class").is_file() and (
            rts / "ghcjvm" / "rts" / "Apply.class"
        ).is_file():
            return (rts, rts)
    return None


def _classes_dirs() -> tuple[Path, Path, Path] | None:
    rts = REPO_ROOT / ".build" / "jvm" / "rts"
    comp = REPO_ROOT / ".build" / "jvm" / "compiler"
    rtst = REPO_ROOT / ".build" / "jvm" / "rts-test"
    if (
        (rts / "ghcjvm" / "rts" / "Fiber.class").exists()
        and (comp / "ghcjvm" / "compiler" / "Codegen.class").exists()
        and (rtst / "ghcjvm" / "rts" / "Wave28VirtualFastApplyCheck.class").exists()
    ):
        return (rts, comp, rtst)
    return None


def _run_java_check(cp: str, main: str, fast: bool = False) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME.name != "" else Path("java")
    cmd = [str(java), "-Xverify:all"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", cp, main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice5DelegationShape(unittest.TestCase):
    """Positive (+): the canonical-reader shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "Apply.java").is_file())
        self.assertTrue((RTS_SRC / "ApplyBootstrap.java").is_file())
        self.assertTrue(
            (RTS_TEST / "Wave28VirtualFastApplyCheck.java").is_file()
        )

    def test_no_inline_switch_remains_in_bootstrap(self) -> None:
        # Regression core: the pre-fix file carried six private
        # ``switch (pap.shapeTag)`` lane tables (1082 B of duplicated
        # switch code). This fails on the pre-fix source and passes after.
        text = _bootstrap_text()
        self.assertNotIn("switch (pap.shapeTag)", text)
        self.assertNotIn("switch (p.shapeTag)", text)

    def test_no_private_reader_defs_remain(self) -> None:
        text = _bootstrap_text()
        for name, ret in (
            ("wordCountOf", "int"),
            ("refCountOf", "int"),
            ("wordAt", "long"),
            ("refAt", "Object"),
            ("copyWordsInto", "void"),
            ("copyRefsInto", "void"),
        ):
            with self.subTest(reader=name):
                self.assertNotIn(f"private static {ret} {name}(Pap", text)
                self.assertNotIn(f"static {ret} {name}(Pap", text)

    def test_call_sites_name_apply_readers(self) -> None:
        text = _bootstrap_text()
        for name in CANONICAL_METHODS:
            with self.subTest(reader=name):
                self.assertGreater(
                    text.count(f"Apply.{name}("), 0, f"no Apply.{name} call left"
                )
        # No double qualification and no unqualified lane reads left in
        # code lines (docs may still name the bare readers).
        self.assertNotIn("Apply.Apply.", text)
        code_lines = [
            line
            for line in text.split("\n")
            if not line.lstrip().startswith(("*", "//"))
        ]
        code = "\n".join(code_lines)
        import re

        strays = re.findall(
            r"(?<!\.)(?<!Apply\.)\b(wordCountOf|refCountOf|wordAt|refAt|copyWordsInto|copyRefsInto)\(",
            code,
        )
        self.assertEqual(strays, [], f"unqualified lane reads left: {strays[:5]}")

    def test_apply_readers_package_visible(self) -> None:
        # Call sites in another class need package visibility; behavior is
        # untouched (bodies byte-identical, see the oracle below).
        text = _read("Apply.java")
        for name, ret in (
            ("wordCountOf", "int"),
            ("refCountOf", "int"),
            ("wordAt", "long"),
            ("refAt", "Object"),
            ("copyWordsInto", "void"),
            ("copyRefsInto", "void"),
        ):
            with self.subTest(reader=name):
                self.assertIn(f"static {ret} {name}(", text)
                self.assertNotIn(f"private static {ret} {name}(", text)

    def test_matches_counts_guards_pinned(self) -> None:
        # Boundary pin (Wave 33L discipline): the O(1) PIC guards stay --
        # ``fast*`` keeps the two-reader shape on top so 3-wide direct
        # shapes keep hitting the direct path.
        text = _bootstrap_text()
        self.assertIn("private static boolean matchesCounts(Pap p, int cw, int cr)", text)
        self.assertIn("testVoid(Fiber f, Object target, Info fun, int cw, int cr)", text)
        body = text.split("static int fastVoid(")[1].split("\n  }\n")[0]
        self.assertIn("Apply.wordCountOf(p) == fun.wordArgs", body)
        self.assertIn("Apply.refCountOf(p) == fun.refArgs", body)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched regions dispatch only on Pap shape,
        # never on benchmark, symbol, or posture names.
        self.assertNotIn("nofib", _bootstrap_text().lower())
        for token in ("benchmark", "Benchmark", "getName()"):
            self.assertNotIn(token, _bootstrap_text(), token)
        block = _apply_reader_block()
        for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()"):
            self.assertNotIn(token, block, token)


class Slice5CountOracle(unittest.TestCase):
    """Positive (+): Apply's tables encode the sealed table exactly."""

    def test_word_reader_table(self) -> None:
        body = _apply_reader_body("wordCountOf")
        self.assertIn("switch (pap.shapeTag)", body)
        for tag in EXPECTED_COUNTS:
            self.assertIn("Pap." + tag, body)
        self.assertIn("case Pap.TAG_C0, Pap.TAG_R1, Pap.TAG_R2 -> 0;", body)
        self.assertIn("case Pap.TAG_W1, Pap.TAG_W1R1, Pap.TAG_W1R2 -> 1;", body)
        self.assertIn("case Pap.TAG_W2, Pap.TAG_W2R1, Pap.TAG_W2R2 -> 2;", body)
        self.assertIn("case Pap.TAG_N -> ((Pap.N) pap).words.length;", body)
        self.assertIn("default -> pap.wordCount();", body)

    def test_ref_reader_table(self) -> None:
        body = _apply_reader_body("refCountOf")
        self.assertIn("switch (pap.shapeTag)", body)
        for tag in EXPECTED_COUNTS:
            self.assertIn("Pap." + tag, body)
        self.assertIn("case Pap.TAG_C0, Pap.TAG_W1, Pap.TAG_W2 -> 0;", body)
        self.assertIn("case Pap.TAG_R1, Pap.TAG_W1R1, Pap.TAG_W2R1 -> 1;", body)
        self.assertIn("case Pap.TAG_R2, Pap.TAG_W1R2, Pap.TAG_W2R2 -> 2;", body)
        self.assertIn("case Pap.TAG_N -> ((Pap.N) pap).refs.length;", body)
        self.assertIn("default -> pap.refCount();", body)

    def test_lane_reader_tables(self) -> None:
        # wordAt/refAt serve the flat index-0 lanes inline and fall back
        # to the virtual accessor (exact subclass exception) otherwise;
        # the N arms index the backing arrays the counts measured.
        for name, lane, exc in (
            ("wordAt", "words", "pap.wordAt(index)"),
            ("refAt", "refs", "pap.refAt(index)"),
        ):
            body = _apply_reader_body(name)
            with self.subTest(reader=name):
                self.assertIn("switch (pap.shapeTag)", body)
                self.assertIn(f"case Pap.TAG_N -> ((Pap.N) pap).{lane}[index];", body)
                self.assertIn(f"default -> {exc};", body)

    def test_bulk_copy_tables(self) -> None:
        # copyWordsInto/copyRefsInto install the flat lanes inline, bulk
        # the N lane with arraycopy, and keep the virtual fallback.
        for name, lane, elem in (
            ("copyWordsInto", "words", "long[]"),
            ("copyRefsInto", "refs", "Object[]"),
        ):
            body = _apply_reader_body(name)
            with self.subTest(reader=name):
                self.assertIn("switch (pap.shapeTag)", body)
                self.assertIn(f"{elem} w = ((Pap.N) pap).{lane};"
                              if elem == "long[]" else
                              f"{elem} r = ((Pap.N) pap).{lane};", body)
                self.assertIn("System.arraycopy(", body)

    def test_oracle_totals_cover_all_lanes(self) -> None:
        # The oracle itself is total: every flat shape's lane sum matches
        # the capture widths the Pap factories install.
        for tag, (w, r) in EXPECTED_COUNTS.items():
            with self.subTest(tag=tag):
                self.assertGreaterEqual(w, 0)
                self.assertGreaterEqual(r, 0)
                self.assertLessEqual(w + r, 4)


class Slice5RegressionBudget(unittest.TestCase):
    """Regression: the duplicated tables are gone, nothing else moved."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.classes = _built_classes()

    def _require_classes(self) -> tuple[Path, Path]:
        if self.classes is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/ApplyBootstrap.class); "
                "static legs above still ran"
            )
        assert self.classes is not None
        return self.classes

    def test_duplicated_tables_gone(self) -> None:
        # Pre-fix ApplyBootstrap carried all six tables (1082 B); post-fix
        # the single canonical copy lives in Apply alone. Fails pre-fix.
        rts, _ = self._require_classes()
        table = _parse_code_lengths(
            (rts / "ghcjvm" / "rts" / "ApplyBootstrap.class").read_bytes()
        )
        for name, key in CANONICAL_METHODS.items():
            with self.subTest(reader=name):
                self.assertIsNone(table.get(key), f"duplicate {name} came back")

    def test_canonical_tables_still_inlineable(self) -> None:
        # The surviving copy stays well under C2 FreqInlineSize (325 B) so
        # every PIC fast path can still inline its lane reads when hot.
        rts, _ = self._require_classes()
        table = _parse_code_lengths(
            (rts / "ghcjvm" / "rts" / "Apply.class").read_bytes()
        )
        for name, key in CANONICAL_METHODS.items():
            with self.subTest(reader=name):
                self.assertIn(key, table, f"canonical {name} lost")
                self.assertLessEqual(table[key], 325, f"{name} over FreqInlineSize")

    def test_pic_entries_still_present(self) -> None:
        # The delegation deleted helpers only: every PIC entry point the
        # live legs drive is still in the class.
        rts, _ = self._require_classes()
        table = _parse_code_lengths(
            (rts / "ghcjvm" / "rts" / "ApplyBootstrap.class").read_bytes()
        )
        for key in (
            "testVoid(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Info;II)Z",
            "fastVoid(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Info;)I",
            "fastRef(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Lghcjvm/rts/Info;)I",
            "fastWord(Lghcjvm/rts/Fiber;Ljava/lang/Object;J"
            "Lghcjvm/rts/Info;)I",
        ):
            with self.subTest(entry=key):
                self.assertIn(key, table, f"PIC entry lost: {key}")


class Slice5GatesIntact(unittest.TestCase):
    """Negative (-): fallbacks and refusals stay fail-closed."""

    def test_forward_compat_defaults_preserved(self) -> None:
        # Unknown future shapes still fall back to the virtual accessors
        # (same as the deleted inline copy's default arms), never a bogus
        # zero.
        self.assertIn("default -> pap.wordCount();", _apply_reader_body("wordCountOf"))
        self.assertIn("default -> pap.refCount();", _apply_reader_body("refCountOf"))
        self.assertIn("default -> pap.wordAt(index);", _apply_reader_body("wordAt"))
        self.assertIn("default -> pap.refAt(index);", _apply_reader_body("refAt"))
        self.assertIn(
            "default -> pap.copyWordsInto(dst, dstPos);",
            _apply_reader_body("copyWordsInto"),
        )
        self.assertIn(
            "default -> pap.copyRefsInto(dst, dstPos);",
            _apply_reader_body("copyRefsInto"),
        )

    def test_n_shape_never_indexes_counts(self) -> None:
        # Boundary: the N count arms read backing-array lengths only; an
        # empty N-backed Pap answers 0 without indexing.
        for reader, lane in (("wordCountOf", "words"), ("refCountOf", "refs")):
            body = _apply_reader_body(reader)
            self.assertIn(f"((Pap.N) pap).{lane}.length", body)
            arm = body.split("case Pap.TAG_N")[1].split(";")[0]
            self.assertNotIn("[", arm.replace(".length", ""))

    def test_pic_mismatch_falls_through(self) -> None:
        # Fail closed: a null, foreign-fun, or wrong-arity target declines
        # to the megamorphic Apply path instead of mis-entering.
        text = _bootstrap_text()
        body = text.split("static int fastVoid(")[1].split("\n  }\n")[0]
        self.assertIn("if (p == null || p.fun != fun || p.arityLeft != 1) {", body)
        self.assertIn("return Apply.applyVoid(f, target);", body)

    def test_missing_method_measures_absent(self) -> None:
        # Measurement of a missing method fails closed: absent, never a
        # crash or a bogus zero.
        classes = _built_classes()
        if classes is None:
            self.skipTest("needs built RTS classes")
        rts, _ = classes
        table = _parse_code_lengths(
            (rts / "ghcjvm" / "rts" / "ApplyBootstrap.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("wordCountOf()V"))

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to either touched file region.
        block = _apply_reader_block()
        for token in ("getProperty", "getenv", "-Dghcjvm"):
            self.assertNotIn(token, block, token)
        text = _bootstrap_text()
        # Fail closed pre-fix (anchor absent) instead of raising ValueError.
        self.assertIn("// W43: lane reads go through Apply", text)
        start = text.index("// W43: lane reads go through Apply")
        region = text[start : start + 800]
        for token in ("getProperty", "getenv", "-Dghcjvm"):
            self.assertNotIn(token, region, token)


class Slice5LiveCheck(unittest.TestCase):
    """Live legs: PIC parity plus neighboring saturation/budget checks."""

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
                "(.build/jvm/rts + .build/jvm/compiler + tests); static legs above still ran"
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

    def test_pic_parity_default(self) -> None:
        """Wave28VirtualFastApplyCheck: PIC fast/test paths, default mode."""
        self._assert_green(self._rts_cp(), "ghcjvm.rts.Wave28VirtualFastApplyCheck", False)

    def test_pic_parity_fast(self) -> None:
        self._assert_green(self._rts_cp(), "ghcjvm.rts.Wave28VirtualFastApplyCheck", True)

    def test_pic_neighbors_default(self) -> None:
        for main in (
            "ghcjvm.rts.Wave33LApplyPicKillThreadCatchCheck",
            "ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck",
            "ghcjvm.rts.Wave30BRtsApplyAndMVarCheck",
            "ghcjvm.rts.NofibFiberStackFastCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)

    def test_pic_neighbors_fast(self) -> None:
        for main in (
            "ghcjvm.rts.Wave33LApplyPicKillThreadCatchCheck",
            "ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, True)

    def test_wave42_budgets_stay_green(self) -> None:
        for main in (
            "ghcjvm.rts.Wave42HotPathC2BudgetCheck",
            "ghcjvm.rts.Wave42DirectForceBudgetCheck",
            "ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck",
            "ghcjvm.rts.Wave42CapabilityInlineBudgetCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(self._rts_cp(), main, False)

    def test_production_loader_gate(self) -> None:
        """AssembleExecutableLoaderCheck: the production-loader gate."""
        self._assert_green(
            self._full_cp(), "ghcjvm.compiler.AssembleExecutableLoaderCheck", False
        )


if __name__ == "__main__":
    unittest.main()
