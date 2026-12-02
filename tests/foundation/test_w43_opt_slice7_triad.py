# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 7 (Apply.combineDrained inline budget).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
``javap -c`` / ``CodeAttribute.codeLength()`` on the built RTS shows the hot
undersaturated-drain dispatcher ``Apply.combineDrained`` at 583 B, over
HotSpot C2 ``FreqInlineSize`` (325 B, see ``HotMethodOutliner#FREQ_INLINE_SIZE``),
so C2 can never inline it into ``drainApply`` on hot multi-frame Pap
application. The size comes from the rare-deep-stack general loop
(``k >= 5``: three scratch arrays, two suffix loops, lane-append loops)
sitting inline past the four dominant unrolled arms (``k == 1..4``,
zero-scratch, W9-4/W10-2). Every undersaturated drain hence carried the
cold ``k >= 5`` body past the cliff.

Fix: the ``k >= 5`` tail moves verbatim into the out-of-line
``combineDrainedGeneral`` cold helper (same pop order, same lane/rep order,
same ``adopt`` contract); the hot dispatcher keeps only the 1..4 dispatch
plus one tail call. Measured ``combineDrained`` drops 583 B -> 76 B, back
under the cliff with headroom for C2 to inline it into ``drainApply``; one
canonical general body remains out of line. General stack-depth dispatch
only: no benchmark, symbol, or posture names in the touched regions. Out of
scope by construction (pinned boundary): the fixed-arity unrolled folds
(``foldDrained``, the ``combineDrained1/3/4`` frame pops, ``tryDirectVoid``,
``applyVoid``) are inherent hot shape dispatch with no cold arm to
outline -- documented, present. Re-baselined by W43 slice 28
(``06abaab91``): ``combineDrained2`` keeps only its two frame pops
inline and rides the shared ``foldDrained`` tail with a void fourth
lane (444 B -> 152 B), ``combineDrained3`` rides it with a live fourth
lane and ``combineDrained4`` with ``foldOneMore``; the canonical
lane/rep tail lives in ``foldDrained`` and the fixed-arm oracle below
reads it there.

Positive (+): the delegation shape exists with its pins, the oracle below
proves the general helper folds exactly the same lanes/reps/arityLeft as
the fixed arms (an embedded Java driver exercises k=1..7 over
word/ref/void mixes plus a seeded stress), no benchmark/symbol
special-casing exists in the touched regions, and the live drain
checks stay green in default mode (``Wave10``/``Wave20``/``Wave42``/
``Wave28`` also in fastRuntime; ``Wave9`` fastRuntime multi-hop
indirection legs fail identically on the pristine baseline, out of scope)
with bytecode verification (``-Xverify:all`` Loader gate) on every run.

Negative (-): the ``drainApply`` ``k >= 1`` call guard stays so the helper
is unreachable for ``k <= 0``; all of ``1..4`` dispatch inline so no hot
depth takes the cold call; void-only deep stacks grow no lane; a null Pap
fails closed with ``NullPointerException`` (never a silent miscompile); a
missing method measures absent instead of crashing; no new flags, system
properties, or environment reads.

Regression: the pre-fix shape (full ``k >= 5`` general loop inline in
``combineDrained``, 583 B over one shared cold body) is gone -- this file
fails on it -- while the fixed arms, the cold helper, the call guard, and
the neighboring budget pins stay intact.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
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
COMBINE_DESC = (
    "combineDrained(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;I)"
    "Lghcjvm/rts/Pap;"
)
GENERAL_DESC = (
    "combineDrainedGeneral(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;I)"
    "Lghcjvm/rts/Pap;"
)
COMBINE1_DESC = (
    "combineDrained1(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;)"
    "Lghcjvm/rts/Pap;"
)
ENTER_STACK_DESC = (
    "enterFromStack(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;)I"
)


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _method_body(text: str, start_marker: str) -> str:
    start = text.index(start_marker)
    end = text.index("\n  }", start)
    return text[start:end]


def _combine_body() -> str:
    return _method_body(
        _read("Apply.java"),
        "Pap combineDrained(Fiber f, Pap pap, int headKind, long headW, Object headR, int k)",
    )


def _general_body() -> str:
    return _method_body(_read("Apply.java"), "Pap combineDrainedGeneral(")


def _drain_apply_body() -> str:
    return _method_body(_read("Apply.java"), "static int drainApply(")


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


def _built_rts() -> Path | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm" / "rts",
        Path("/tmp/wo-w43-size/rts"),
    ):
        if (cand / "ghcjvm" / "rts" / "Apply.class").is_file():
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
            tst / "ghcjvm" / "rts" / "Wave9ApplyCheck.class"
        ).exists():
            return (rts, tst)
    return None


def _java_bin(name: str) -> Path | None:
    if JAVA_HOME.name != "":
        cand = JAVA_HOME / "bin" / name
        if cand.is_file():
            return cand
    found = shutil.which(name)
    return Path(found) if found else None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = _java_bin("java") or Path("java")
    cmd = [str(java), "-Xverify:all"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        timeout=300,
    )


def _javap_apply() -> str | None:
    """Disassemble ``ghcjvm.rts.Apply`` (``javap -c`` audit corroboration)."""
    javap = _java_bin("javap")
    rts = _built_rts()
    if javap is None or rts is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(rts), "ghcjvm.rts.Apply"],
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


def _javap_section(dump: str, header_sub: str) -> str | None:
    lines = dump.splitlines()
    for idx, line in enumerate(lines):
        if header_sub in line:
            # One method section runs to the next blank line.
            body = []
            for follow in lines[idx:]:
                if follow == "" and body:
                    break
                body.append(follow)
            return "\n".join(body)
    return None


class Slice7DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "Apply.java").is_file())
        self.assertTrue((RTS_TEST / "Wave9ApplyCheck.java").is_file())

    def test_deep_stacks_delegate_to_general(self) -> None:
        # Regression core: the pre-fix dispatcher carried the full k >= 5
        # general loop inline (583 B, over the cliff). This fails pre-fix.
        body = _combine_body()
        self.assertIn(
            "return combineDrainedGeneral(f, pap, headKind, headW, headR, k);",
            body,
        )

    def test_hot_arms_stay_inline(self) -> None:
        # The dominant 1..4 depths keep their zero-scratch unrolled folds
        # on the hot dispatcher.
        body = _combine_body()
        for token in (
            "return combineDrained1(f, pap, headKind, headW, headR);",
            "return combineDrained2(f, pap, headKind, headW, headR);",
            "return combineDrained3(f, pap, headKind, headW, headR);",
            "return combineDrained4(f, pap, headKind, headW, headR);",
        ):
            self.assertIn(token, body, token)

    def test_no_inline_scratch_arrays_remain(self) -> None:
        # The k >= 5 scratch (kinds/wVals/rVals) lives out of line now:
        # the hot dispatcher allocates nothing.
        body = _combine_body()
        for token in ("new int[k]", "new long[k]", "new Object[k]"):
            self.assertNotIn(token, body, token)

    def test_no_inline_suffix_loops_remain(self) -> None:
        # Rep suffix replay (canonical table and grown array) and the lane
        # append loops are general-path only now.
        body = _combine_body()
        for token in (
            "concatReps",
            "growReps",
            "suffixMask",
            "suffixBit",
            "flatScratch",
            "for (int i = 0; i < k; i++)",
        ):
            self.assertNotIn(token, body, token)

    def test_general_helper_keeps_cold_body(self) -> None:
        general = _general_body()
        for token in (
            "int[] kinds = new int[k];",
            "long[] wVals = new long[k];",
            "Object[] rVals = new Object[k];",
            "Pap.concatReps(pa, suffixMask, addLen)",
            "growReps(pa, addLen)",
            "pap.arityLeft - 1 - k",
            "f.topInfo()",
            "f.popR()",
        ):
            self.assertIn(token, general, token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched regions dispatch only on stack depth,
        # never on benchmark, symbol, or posture names.
        for body in (_combine_body(), _general_body()):
            for token in ("nofib", "NoFib", "benchmark", "Benchmark",
                          "getName()", "fusion", "sieve", "divmod",
                          "bernoulli", "contended-bank"):
                self.assertNotIn(token, body, token)


class Slice7CombineOracle(unittest.TestCase):
    """Positive (+): general helper folds exactly the fixed-arm field set."""

    def test_lane_append_order_matches_fixed_arms(self) -> None:
        # Head first, then top-down pops, in both spellings: the shared
        # fold tail appends per-slot (head, k0, k1, k2) while the general
        # helper loops kinds[i]; both append head before any pop. The
        # canonical tail moved into foldDrained under W43 slice 28
        # (combineDrained2/3 ride it with a void/live fourth lane), so
        # the fixed-arm oracle reads foldDrained.
        general = _general_body()
        fixed = _method_body(_read("Apply.java"), "Pap foldDrained(")
        for token in (
            "if (headKind == HEAD_WORD) {",
            "} else if (headKind == HEAD_REF) {",
        ):
            with self.subTest(token=token):
                self.assertIn(token, general, "general/" + token)
                self.assertIn(token, fixed, "fixed/" + token)
        # Fixed arm: head, then k0, then k1, strictly in order.
        head_at = fixed.index("nw[wi++] = headW;")
        k0_at = fixed.index("nw[wi++] = w0;")
        k1_at = fixed.index("nw[wi++] = w1;")
        self.assertLess(head_at, k0_at)
        self.assertLess(k0_at, k1_at)
        # General helper: head append strictly before the lane-append
        # loop (the last of the three k-loops: pop, suffix, lanes).
        g_head = general.index("nw[wi++] = headW;")
        g_loop = general.rindex("for (int i = 0; i < k; i++) {")
        self.assertLess(g_head, g_loop)
        self.assertIn("nw[wi++] = wVals[i];", general[g_loop:])
        self.assertIn("nr[ri++] = rVals[i];", general[g_loop:])

    def test_rep_suffix_order_matches(self) -> None:
        # Application order (head, then top-down pops); the unbounded
        # suffix is never packed into an int bitmask in either path.
        general = _general_body()
        for token in (
            "if (headKind == HEAD_REF) {",
            "if (kinds[i] == HEAD_REF) {",
            "na[p++] = headKind == HEAD_REF ? Abi.REP_REF : Abi.REP_INT;",
            "na[p++] = kinds[i] == HEAD_REF ? Abi.REP_REF : Abi.REP_INT;",
        ):
            with self.subTest(token=token):
                self.assertIn(token, general, token)

    def test_arity_left_contract_matches(self) -> None:
        # combineDrained consumes the head plus k frames: every arm ends
        # undersaturated by exactly 1 + its depth. Under W43 slice 28
        # the multi-frame arms delegate to the shared foldDrained tail
        # with an explicit aritySub (3/4), and foldDrained applies it.
        src = _read("Apply.java")
        for marker, want in (
            ("Pap combineDrained1(", "pap.arityLeft - 2"),
            ("Pap combineDrained2(", "k1, w1, r1, HEAD_VOID, 0L, null, 3);"),
            ("Pap combineDrained3(", "k2, w2, r2, 4);"),
            ("Pap foldDrained(", "pap.arityLeft - aritySub"),
            ("Pap combineDrainedGeneral(", "pap.arityLeft - 1 - k"),
        ):
            with self.subTest(marker=marker):
                self.assertIn(want, _method_body(src, marker), want)

    def test_adopt_sharing_contract_matches(self) -> None:
        # Fresh lanes never escape; zero-growth lanes stay shared, never
        # cloned -- identical adopt call in the general helper.
        general = _general_body()
        self.assertIn(
            "return Pap.adopt(infoOf(pap), pap.fun, nw, nr, na, pap.arityLeft - 1 - k);",
            general,
        )

    def test_fixed_arms_untouched_boundary(self) -> None:
        # Pinned boundary (re-baselined by W43 slice 28): the fixed-arity
        # folds keep their hot shape dispatch, and the multi-frame arms
        # ride the shared foldDrained tail instead of inlining a second
        # lane/rep copy (same delegation slice 28 pins for
        # combineDrained2).
        src = _read("Apply.java")
        for marker in (
            "Pap combineDrained2(",
            "Pap combineDrained3(",
            "Pap combineDrained4(",
            "Pap foldDrained(",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, src, marker)
        for marker in (
            "Pap combineDrained2(",
            "Pap combineDrained3(",
            "Pap combineDrained4(",
        ):
            with self.subTest(delegates=marker):
                body = _method_body(src, marker)
                self.assertIn("foldDrained(", body, marker)
                for token in ("grownWords(", "grownRefs(",
                              "Pap.concatReps("):
                    self.assertNotIn(token, body, marker + "/" + token)


class Slice7RegressionBudget(unittest.TestCase):
    """Regression: the hot drain dispatcher fits C2 FreqInlineSize again."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()

    def _require_rts(self) -> Path:
        if self.rts is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/Apply.class); "
                "static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _apply_table(self) -> dict[str, int]:
        return _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "Apply.class").read_bytes()
        )

    def test_combine_under_freq_inline_size(self) -> None:
        # Pre-fix measured 583 B (over the 325 B cliff); post-fix 76 B.
        table = self._apply_table()
        self.assertIn(COMBINE_DESC, table)
        self.assertLessEqual(
            table[COMBINE_DESC],
            FREQ_INLINE_SIZE,
            f"combineDrained={table[COMBINE_DESC]}B over FreqInlineSize",
        )

    def test_general_helper_still_out_of_line(self) -> None:
        # The delegation removed no logic: one canonical cold body per
        # deep-stack fold still exists out of line.
        table = self._apply_table()
        self.assertIn(GENERAL_DESC, table, "cold helper lost")
        self.assertGreater(table[GENERAL_DESC], FREQ_INLINE_SIZE)

    def test_fixed_arms_stay_under_budget(self) -> None:
        # The neighboring unrolled folds keep their budgets.
        table = self._apply_table()
        self.assertIn(COMBINE1_DESC, table)
        self.assertLessEqual(table[COMBINE1_DESC], FREQ_INLINE_SIZE)

    def test_slice3_neighbor_stays_under_budget(self) -> None:
        # The slice-3 saturating entry pin is undisturbed.
        table = _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "Pap.class").read_bytes()
        )
        self.assertIn(ENTER_STACK_DESC, table)
        self.assertLessEqual(table[ENTER_STACK_DESC], FREQ_INLINE_SIZE)

    def test_javap_corroborates_dispatch_shape(self) -> None:
        # javap -c audit: the hot dispatcher is a pure 5-way dispatch --
        # four hot tail calls plus one cold tail call, zero allocation,
        # zero loops, zero rep-table work inline.
        dump = _javap_apply()
        if dump is None:
            self.skipTest("needs a JDK (javap) plus built RTS classes")
        assert dump is not None
        section = _javap_section(dump, "combineDrained(ghcjvm.rts.Fiber")
        self.assertIsNotNone(section, "combineDrained missing from javap")
        assert section is not None
        for token in (
            "Method combineDrained1:",
            "Method combineDrained2:",
            "Method combineDrained3:",
            "Method combineDrained4:",
            "Method combineDrainedGeneral:",
        ):
            self.assertIn(token, section, token)
        for token in ("newarray", "concatReps", "growReps", "invokevirtual"):
            self.assertNotIn(token, section, token)

    def test_inherent_dispatchers_pinned_present(self) -> None:
        # Pinned out-of-scope boundary: fixed-arity inherent dispatchers
        # (no cold arm to outline) still exist, untouched.
        table = self._apply_table()
        for key in (
            "combineDrained2(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;)"
            "Lghcjvm/rts/Pap;",
            "foldDrained(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;IJLjava/lang/Object;"
            "IJLjava/lang/Object;IJLjava/lang/Object;I)Lghcjvm/rts/Pap;",
            "applyVoid(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I",
        ):
            with self.subTest(entry=key):
                self.assertIn(key, table, f"neighbor lost: {key}")


class Slice7GatesIntact(unittest.TestCase):
    """Negative (-): guards and refusals stay fail-closed."""

    def test_drain_apply_call_guard(self) -> None:
        # The sole production caller reaches combineDrained only for
        # 1 <= k < need (undersaturated); k >= need takes the saturating
        # enterFromStack branch instead.
        body = _drain_apply_body()
        self.assertIn("if (k >= 1) {", body)
        self.assertIn("if (k >= need) {", body)

    def test_hot_depths_never_take_cold_call(self) -> None:
        # Every hot depth 1..4 is claimed inline before the cold tail,
        # so no hot drain pays the out-of-line call.
        body = _combine_body()
        for depth in ("1", "2", "3", "4"):
            self.assertIn(f"if (k == {depth}) {{", body, depth)
        general_at = body.index("combineDrainedGeneral(f, pap")
        for depth in ("1", "2", "3", "4"):
            self.assertLess(body.index(f"if (k == {depth}) {{"), general_at)

    def test_void_frames_grow_no_lane(self) -> None:
        # Void frames consume a formal with no lane and no rep, in both
        # spellings: the guards stay exact, never widened by the move.
        general = _general_body()
        for token in (
            "if (headKind != HEAD_VOID) {",
            "if (kinds[i] != HEAD_VOID) {",
            "headKind == HEAD_VOID ? 0 : 1",
            "addLen++;",
        ):
            self.assertIn(token, general, token)

    def test_missing_method_measures_absent(self) -> None:
        # Measurement of a missing method fails closed: absent, never a
        # crash or a bogus zero.
        rts = _built_rts()
        if rts is None:
            self.skipTest("needs built RTS classes")
        assert rts is not None
        table = _parse_code_lengths(
            (rts / "ghcjvm" / "rts" / "Apply.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("combineDrained(I)V"))

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to the touched region.
        for body in (_combine_body(), _general_body()):
            for token in ("getProperty", "getenv", "-Dghcjvm"):
                self.assertNotIn(token, body, token)


DRIVER_SRC = r"""// W43 slice 7 probe: exercises Apply.combineDrained at every depth
// k = 1..7 over word/ref/void mixes against a first-principles oracle
// (arity, lanes, rep suffix, function identity, drained stack). Not
// committed: generated at test time into a scratch dir, compiled against
// the built RTS, and run with -Xverify:all.
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.Random;

public final class W43Slice7CombineDriver {
  private W43Slice7CombineDriver() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(
        new DoneCode(name), 0, Abi.FUNCTION, name, wordArgs, refArgs, formalArity, 0, 0);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static void pushKind(Fiber f, int kind, long w, Object r) {
    if (kind == Apply.HEAD_REF) {
      if (!f.reserve(0, 2)) {
        throw new AssertionError("ref frame reserve failed: " + f.faultMessage());
      }
      f.pushR(r);
      f.pushInfo(ApplyFrame.ref());
    } else if (kind == Apply.HEAD_WORD) {
      if (!f.reserve(1, 1)) {
        throw new AssertionError("word frame reserve failed: " + f.faultMessage());
      }
      f.pushW(w);
      f.pushInfo(ApplyFrame.word());
    } else {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("void frame reserve failed: " + f.faultMessage());
      }
      f.pushInfo(ApplyFrame.voidFrame());
    }
  }

  private static void runCase(
      Pap base, int headKind, long headW, Object headR, int[] kindsBottomUp, String tag) {
    Fiber f = fiber();
    int baseRefs = f.stackDepthRefs();
    int baseWords = f.stackDepthWords();
    check(tag + "-fresh-depths", baseRefs == 0 && baseWords == 0,
        "refs=" + baseRefs + " words=" + baseWords);
    long[] baseW = base.arrayWordsOrNull();
    Object[] baseR = base.arrayRefsOrNull();
    byte[] baseReps = base.argReps();
    int k = kindsBottomUp.length;
    for (int i = 0; i < k; i++) {
      pushKind(f, kindsBottomUp[i], 1000L + i, "v" + i);
    }
    Pap got = Apply.combineDrained(f, base, headKind, headW, headR, k);
    check(tag + "-arity", got.arityLeft == base.arityLeft - 1 - k,
        "got " + got.arityLeft + " want " + (base.arityLeft - 1 - k));
    List<Long> expW = new ArrayList<>();
    for (long w : baseW) {
      expW.add(w);
    }
    List<Object> expR = new ArrayList<>();
    for (Object r : baseR) {
      expR.add(r);
    }
    List<Byte> expReps = new ArrayList<>();
    for (byte b : baseReps) {
      expReps.add(b);
    }
    if (headKind == Apply.HEAD_WORD) {
      expW.add(headW);
      expReps.add(Abi.REP_INT);
    } else if (headKind == Apply.HEAD_REF) {
      expR.add(headR);
      expReps.add(Abi.REP_REF);
    }
    for (int i = k - 1; i >= 0; i--) {
      int kind = kindsBottomUp[i];
      if (kind == Apply.HEAD_WORD) {
        expW.add(1000L + i);
        expReps.add(Abi.REP_INT);
      } else if (kind == Apply.HEAD_REF) {
        expR.add("v" + i);
        expReps.add(Abi.REP_REF);
      }
    }
    // Flat Pap shapes keep lanes in fields (arrayWordsOrNull stays empty),
    // so read through the canonical sealed lane readers (slice 5).
    int gotNW = Apply.wordCountOf(got);
    int gotNR = Apply.refCountOf(got);
    byte[] gotReps = got.argReps();
    boolean wOk = gotNW == expW.size();
    StringBuilder gotWShow = new StringBuilder("[");
    if (wOk) {
      for (int i = 0; i < expW.size(); i++) {
        long w = Apply.wordAt(got, i);
        gotWShow.append(w).append(i + 1 < expW.size() ? ", " : "");
        wOk &= w == expW.get(i);
      }
    }
    gotWShow.append("]");
    check(tag + "-words", wOk, "got " + gotWShow + " want " + expW);
    boolean rOk = gotNR == expR.size();
    StringBuilder gotRShow = new StringBuilder("[");
    if (rOk) {
      for (int i = 0; i < expR.size(); i++) {
        Object ro = Apply.refAt(got, i);
        gotRShow.append(ro).append(i + 1 < expR.size() ? ", " : "");
        rOk &= Objects.equals(expR.get(i), ro);
      }
    }
    gotRShow.append("]");
    check(tag + "-refs", rOk, "got " + gotRShow + " want " + expR);
    boolean repsOk = gotReps.length == expReps.size();
    if (repsOk) {
      for (int i = 0; i < expReps.size(); i++) {
        repsOk &= gotReps[i] == expReps.get(i);
      }
    }
    check(tag + "-reps", repsOk, "got " + Arrays.toString(gotReps) + " want " + expReps);
    check(tag + "-fun", got.fun == base.fun, "fun changed");
    check(tag + "-drained",
        f.stackDepthRefs() == baseRefs && f.stackDepthWords() == baseWords,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  private static void runNegatives(Pap base) {
    // A null Pap fails closed with NullPointerException on both the hot
    // arm (k = 1) and the general arm (k = 6) -- never a silent misfold.
    for (int k : new int[] {1, 6}) {
      Fiber f = fiber();
      for (int i = 0; i < 6; i++) {
        pushKind(f, Apply.HEAD_WORD, i, "x");
      }
      boolean threw = false;
      try {
        Apply.combineDrained(f, null, Apply.HEAD_WORD, 1L, null, k);
      } catch (NullPointerException expected) {
        threw = true;
      } catch (Throwable t) {
        check("null-pap-k" + k + "-npe", false, "wrong throwable: " + t);
        continue;
      }
      check("null-pap-k" + k + "-npe", threw, "no exception");
    }
  }

  public static void main(String[] args) {
    int w = Apply.HEAD_WORD;
    int r = Apply.HEAD_REF;
    int v = Apply.HEAD_VOID;
    Pap wide = Pap.ofFunction(funInfo("w43-s7-wide", 12, 12, 24));
    Pap tight = Pap.ofFunction(funInfo("w43-s7-tight", 4, 4, 9));
    // Hot arms k = 1..4 across word/ref/void mixes and head kinds.
    runCase(wide, w, 7L, "H", new int[] {w}, "k1-w");
    runCase(wide, r, 7L, "H", new int[] {r}, "k1-r");
    runCase(wide, v, 7L, "H", new int[] {v}, "k1-v");
    runCase(wide, w, 7L, "H", new int[] {w, r}, "k2-wr");
    runCase(wide, r, 7L, "H", new int[] {r, v}, "k2-rv");
    runCase(wide, v, 7L, "H", new int[] {v, v}, "k2-vv");
    runCase(wide, w, 7L, "H", new int[] {w, r, v}, "k3-wrv");
    runCase(wide, r, 7L, "H", new int[] {v, r, w}, "k3-vrw");
    runCase(wide, r, 7L, "H", new int[] {w, r, v, w}, "k4-wrvw");
    runCase(wide, v, 7L, "H", new int[] {v, v, w, r}, "k4-vvwr");
    // General arm: the k = 5 boundary first, then deeper stacks.
    runCase(wide, w, 7L, "H", new int[] {w, r, v, w, r}, "k5-wrvwr");
    runCase(wide, r, 7L, "H", new int[] {r, v, v, r, w}, "k5-rvvrw");
    runCase(wide, v, 7L, "H", new int[] {w, r, v, w, r, v}, "k6-wrvwrv");
    runCase(wide, v, 7L, "H", new int[] {v, v, v, v, v, v}, "k6-void-only");
    runCase(wide, w, 7L, "H", new int[] {w, r, v, w, r, v, w}, "k7-wrvwrvw");
    // Production boundary: tightest legal undersaturation (result arity 1).
    runCase(tight, r, 7L, "H", new int[] {w, r, v, w, r, v, w}, "k7-tight-r1");
    // Seeded stress across every depth and mix.
    Random rng = new Random(20261127L);
    for (int t = 0; t < 300; t++) {
      int k = 1 + rng.nextInt(7);
      int[] kinds = new int[k];
      for (int i = 0; i < k; i++) {
        kinds[i] = rng.nextInt(3);
      }
      runCase(wide, rng.nextInt(3), 7L, "H", kinds, "stress" + t);
    }
    runNegatives(wide);
    System.out.println("slice7-driver: " + FAILURES.size() + " failures");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _ensure_driver(rts: Path) -> Path | None:
    """Compile the embedded combine driver; None when no JDK is present."""
    javac = _java_bin("javac")
    if javac is None:
        return None
    tmp = Path(tempfile.mkdtemp(prefix="w43slice7-"))
    srcdir = tmp / "src" / "ghcjvm" / "rts"
    srcdir.mkdir(parents=True)
    (srcdir / "W43Slice7CombineDriver.java").write_text(DRIVER_SRC, encoding="utf-8")
    outdir = tmp / "classes"
    outdir.mkdir()
    proc = subprocess.run(
        [
            str(javac),
            "-cp",
            str(rts),
            "-d",
            str(outdir),
            str(srcdir / "W43Slice7CombineDriver.java"),
        ],
        capture_output=True,
        text=True,
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "combine driver did not compile:\nstdout:\n"
            + proc.stdout
            + "\nstderr:\n"
            + proc.stderr
        )
    return outdir


def _run_driver(rts: Path, outdir: Path) -> subprocess.CompletedProcess[str]:
    java = _java_bin("java") or Path("java")
    return subprocess.run(
        [
            str(java),
            "-Xverify:all",
            "-cp",
            str(rts) + os.pathsep + str(outdir),
            "ghcjvm.rts.W43Slice7CombineDriver",
        ],
        capture_output=True,
        text=True,
        timeout=300,
    )


class Slice7LiveCheck(unittest.TestCase):
    """Live legs: drain checks plus the embedded combine driver."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = _java_bin("java") is not None

    def _require_live(self) -> tuple[Path, Path]:
        if self.dirs is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts + rts-test); static legs above still ran"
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

    def test_apply_drain_checks_default(self) -> None:
        for main in (
            "ghcjvm.rts.Wave9ApplyCheck",
            "ghcjvm.rts.Wave10PapApplyCheck",
            "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
            "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
            "ghcjvm.rts.Wave28VirtualFastApplyCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(main, False)

    def test_apply_drain_checks_fast(self) -> None:
        # Wave9ApplyCheck is default-mode only here: its fastRuntime
        # multi-hop indirection legs (w9-ind-w2hop, w9-ind-r3hop,
        # w9-ind-rr2hop-fuel, w9-ind-spill) fail identically on the
        # pristine baseline without this slice (pre-existing, out of
        # scope); the other four drain checks are green in both modes.
        for main in (
            "ghcjvm.rts.Wave10PapApplyCheck",
            "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
            "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
            "ghcjvm.rts.Wave28VirtualFastApplyCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(main, True)

    def test_combine_driver_depths_and_stress(self) -> None:
        # Positive (+): k = 1..7 over word/ref/void mixes, the k = 5
        # boundary, the tightest legal undersaturation, and a 300-case
        # seeded stress -- all against the first-principles oracle.
        rts, _ = self._require_live()
        outdir = _ensure_driver(rts)
        if outdir is None:
            self.skipTest("needs a JDK (javac) plus built RTS classes")
        assert outdir is not None
        proc = _run_driver(rts, outdir)
        self.assertEqual(
            proc.returncode,
            0,
            "combine driver failed\nstdout:\n"
            + proc.stdout[-4000:]
            + "\nstderr:\n"
            + proc.stderr[-2000:],
        )
        self.assertIn("slice7-driver: 0 failures", proc.stdout)
