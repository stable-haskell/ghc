# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: perf(FoldShow/ShowBytes/Char-b3) parity for
``bernoulli``, ``json-parse-render`` and ``digits-of-e``.

Defects repaired (regression legs: each fails on the pre-fix tree):

* ``FoldShowLowering`` admitted a ``C#`` home from any module merely
  *containing* ``Types`` (``String.contains`` scan). The B3 gate
  (``isTypesModule``) probes the two real spellings plus an anchored
  suffix and refuses anything else fail-closed.
* ``FoldShowLowering.literalRep`` drove its miss path through a thrown
  ``IllegalArgumentException`` (exception-as-control-flow, one allocation
  per miss). B3 consults the flat ``scalarLaneOrNull`` switch instead
  (bit-identical outcomes, no throw).
* ``Inliner.freshBinder`` copied the whole rename map per freshened
  binder (copy-clear-repopulate with identical contents). B3 records the
  rename in place.
* ``CharPredTables.isSpace`` carried three dead legs on the
  ``uc <= 0x377`` arm (``cp == 32``, ``9..13``, ``0xA0`` all lie below
  the 256 floor the table check already established). B3 answers the
  bare ``false``, bit-identical on every int, with two fewer branches.
* ``CharPredTables.isAlpha``/``isAlphaNum`` dispatched on a
  ``lookupswitch``; B3 uses a flat ``||`` chain (no jump table, smaller
  ``Code`` under the C2 ``FreqInlineSize`` budget), bit-identical.
* The five slow-path predicates now short-circuit negative and
  above-maximum codepoints with one unsigned comparison instead of
  consulting ``CharacterData`` for a plane that holds no character.

Positive (+) legs: fusion parity (boxed/unboxed/literal seeds, both real
``C#`` spellings, shadowing-consumer binder uniqueness), Latin-1
anchors, mathematical range-oracle sweeps, a stable Unicode slow-path
corpus, show-byte fold value parity (the digit loops behind the three
target workloads), family primop ownership, and per-method ``Code``
sizes under 325 bytes measured from the real class bytes.

Negative (-) legs: every refusal shape stays fail-closed with a pinned
reason (char/unknown/void seeds, unbound seed, non-show producer,
missing ``C#``, interior-``Types`` module); Unicode traps
(``U+2028``/``U+2029``/``U+200B``/``U+FEFF``/NEL not spaces,
letter-like ``So`` not alpha, titlecase/Nl/full-width edges); totality
(no-throw ``false`` for negatives and above-maximum inputs); no new
flags; scope confinement; and the retained neighbors
(``FoldShowLiteralAccumCheck``, ``FoldShowBoxedCharInlineCheck``,
``Wave28ECharBuilderSinkCheck``,
``Wave34QJsonAndByteStringSub2xCheck``) stay green.
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FOLD_SHOW = ROOT / "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java"
CHAR_PREDS = ROOT / "jvm/rts/src/ghcjvm/rts/CharPredTables.java"
CHAR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/CharFamily.java"
INDEX_CHAR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java"
SHOW_BYTES_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ShowBytesFamily.java"
B3_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfFoldShowCharB3Check.java"

LITERAL_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FoldShowLiteralAccumCheck.java"
BOXED_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FoldShowBoxedCharInlineCheck.java"
WAVE28E_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave28ECharBuilderSinkCheck.java"
WAVE34Q_CHECK = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave34QJsonAndByteStringSub2xCheck.java"
)

# Regression legs: B3 shapes the pre-fix tree lacks.
REGRESSION_TOKENS = (
    "scalarLaneOrNull",
    "isTypesModule",
    'endsWith("Types")',
    "no jump table",
    "bare {@code false}",
)

# Positive legs: pins the live Java harness must print.
POSITIVE_MARKERS = (
    "ok parity: boxed-char fuses",
    "ok parity: GHC.Types spelling fuses",
    "ok parity: fused binders stay unique",
    "ok parity: range-oracle sweep clean",
    "ok parity: slow-path corpus exact",
    "ok parity: show-byte folds exact",
    "ok parity: char family owns 7 primops",
    "ok parity: hot helpers fit FreqInlineSize",
    "ok anchor: isHexDigit legs",
    "ok trap: U+2028 not space",
    "PerfFoldShowCharB3Check ok",
)

# Negative legs: pins the live Java harness must print.
NEGATIVE_MARKERS = (
    "ok refusal: unknown lane refuses",
    "ok refusal: void lane refuses",
    "ok refusal: missing C# refuses",
    "ok regression: interior-Types module refuses",
    "ok regression: totality-no-throw ffffffff",
    "ok regression: totality-no-throw 110000",
    "ok trap: U+24B6 not alpha",
    "ok trap: U+FF11 not digit",
)

# Workload literals that must never appear in the repaired code paths
# (INV-QUAL-006: zero benchmark/symbol special-casing). Prose in this
# triad and the check's doc comment may name workloads; the repaired
# methods may not dispatch on them.
FORBIDDEN_LITERALS = (
    "bernoulli", "json-parse-render", "digits-of-e", "nofib",
    "BenchmarkHarness", "bench.json",
)

# Repaired method bodies (not file prose): the only regions allowed to
# change behavior. Forbidden literals are scoped to these.
REPAIRED_REGIONS = (
    (FOLD_SHOW, ("private static Rep literalRep",
                 "private static Rep scalarLaneOrNull",
                 "private static Constructor findCharConstructor",
                 "private static boolean isTypesModule",
                 "private Binder freshBinder")),
    (CHAR_PREDS, ("public static boolean isSpace",
                  "public static boolean isUpper",
                  "public static boolean isLower",
                  "public static boolean isAlpha",
                  "public static boolean isAlphaNum")),
)

# Files this slice may touch; everything else must stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java",
    "jvm/rts/src/ghcjvm/rts/CharPredTables.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfFoldShowCharB3Check.java",
    "tests/bench/test_perf_foldshow_char_b3_triad.py",
}
FORBIDDEN_TOUCHED = (
    "Codegen.java",
    "CharFamily.java",
    "IndexCharFamily.java",
    "ShowBytesFamily.java",
)
FORBIDDEN_PREFIXES = ("ByteArray", "ByteString")


def _jdk() -> tuple[str, str] | None:
    """JAVA_HOME-aware JDK lookup (Nix lane sets JAVA_HOME; else PATH)."""
    import os

    home = os.environ.get("JAVA_HOME", "")
    names: list[str] = []
    if home:
        names = [str(Path(home) / "bin" / "javac"), str(Path(home) / "bin" / "java")]
    else:
        jc, jv = shutil.which("javac"), shutil.which("java")
        if jc is None or jv is None:
            return None
        names = [jc, jv]
    try:
        probe = subprocess.run(
            [names[0], "-version"], capture_output=True, text=True, timeout=60)
        probe2 = subprocess.run(
            [names[1], "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0 or probe2.returncode != 0:
        return None
    return names[0], names[1]


def _method_region(text: str, anchor: str) -> str:
    """The exact method body starting at anchor (brace-matched).

    Skips string/char literals and line/block comments while counting,
    so braces in prose or literals cannot end the region early or late.
    """
    start = text.index(anchor)
    i = text.index("{", start)
    depth = 0
    n = len(text)
    in_str = in_char = in_line = in_block = esc = False
    while i < n:
        c = text[i]
        nxt = text[i + 1] if i + 1 < n else ""
        if in_line:
            if c == "\n":
                in_line = False
        elif in_block:
            if c == "*" and nxt == "/":
                in_block = False
                i += 1
        elif in_str:
            if esc:
                esc = False
            elif c == "\\":
                esc = True
            elif c == '"':
                in_str = False
        elif in_char:
            if esc:
                esc = False
            elif c == "\\":
                esc = True
            elif c == "'":
                in_char = False
        else:
            if c == "/" and nxt == "/":
                in_line = True
                i += 1
            elif c == "/" and nxt == "*":
                in_block = True
                i += 1
            elif c == '"':
                in_str = True
            elif c == "'":
                in_char = True
            elif c == "{":
                depth += 1
            elif c == "}":
                depth -= 1
                if depth == 0:
                    return text[start:i + 1]
        i += 1
    raise AssertionError(f"unbalanced method {anchor}")


def _git_root() -> Path | None:
    if not (ROOT / ".git").exists():
        return None
    try:
        probe = subprocess.run(
            ["git", "rev-parse", "--show-toplevel"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0:
        return None
    return Path(probe.stdout.strip())


def _touched_files() -> list[str] | None:
    if _git_root() is None:
        return None
    try:
        intro = subprocess.run(
            ["git", "log", "-n", "1", "--grep=^perf(foldshow-char-b3):", "--format=%H"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        rev = intro.stdout.strip() if intro.returncode == 0 else ""
        if rev:
            diff = subprocess.run(
                ["git", "diff-tree", "--no-commit-id", "--name-only", "-r", rev],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if diff.returncode == 0:
                return [ln.strip() for ln in diff.stdout.splitlines() if ln.strip()]
        probe = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0:
        return None
    files: list[str] = []
    for line in probe.stdout.splitlines():
        line = line.strip()
        if not line:
            continue
        path = line[2:].strip() if len(line) > 3 else ""
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        if path:
            files.append(path)
    return files


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail on the pre-fix tree)."""

    def test_b3_tokens_present(self) -> None:
        fold = FOLD_SHOW.read_text(encoding="utf-8")
        preds = CHAR_PREDS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertTrue(token in fold or token in preds, token)

    def test_no_throw_miss_path(self) -> None:
        """The literal-lane miss path throws nothing (flat switch)."""
        fold = FOLD_SHOW.read_text(encoding="utf-8")
        region = _method_region(fold, "private static Rep literalRep")
        self.assertNotIn("try {", region)
        self.assertNotIn("catch (", region)
        self.assertIn("scalarLaneOrNull", region)

    def test_no_contains_scan(self) -> None:
        """The C# gate never scans module names with contains()."""
        fold = FOLD_SHOW.read_text(encoding="utf-8")
        region = _method_region(fold, "private static Constructor findCharConstructor")
        region += _method_region(fold, "private static boolean isTypesModule")
        self.assertNotIn(".contains(", region)

    def test_no_map_copy_per_binder(self) -> None:
        """The inliner renames in place (no per-binder map copy)."""
        fold = FOLD_SHOW.read_text(encoding="utf-8")
        region = _method_region(fold, "private Binder freshBinder")
        self.assertNotIn("new LinkedHashMap", region)
        self.assertNotIn(".clear()", region)

    def test_stays_general(self) -> None:
        """Repaired methods carry no benchmark/symbol special-casing."""
        for path, anchors in REPAIRED_REGIONS:
            text = path.read_text(encoding="utf-8")
            for anchor in anchors:
                region = _method_region(text, anchor)
                for lit in FORBIDDEN_LITERALS:
                    self.assertNotIn(lit, region, f"{anchor}: {lit}")

    def test_no_new_flags(self) -> None:
        """No new system-property/env/flag reads in the repaired sources."""
        for path in (FOLD_SHOW, CHAR_PREDS,
                     CHAR_FAMILY, INDEX_CHAR_FAMILY, SHOW_BYTES_FAMILY):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("System.getProperty", text, path.name)
            self.assertNotIn("System.getenv", text, path.name)

    def test_scope_compare(self) -> None:
        """Only this slice's files are touched; forbidden files stay clean."""
        touched = _touched_files()
        if touched is None:
            self.skipTest("no .git available for scope compare")
            return
        for path in touched:
            self.assertIn(path, ALLOWED_TOUCHED, f"unexpected touch: {path}")
            base = path.rsplit("/", 1)[-1]
            for forbidden in FORBIDDEN_TOUCHED:
                self.assertNotEqual(base, forbidden, f"forbidden touch: {path}")
            for prefix in FORBIDDEN_PREFIXES:
                self.assertFalse(base.startswith(prefix),
                                 f"forbidden touch: {path}")
            self.assertFalse(path.startswith("benchmarks/suite/"),
                             f"benchmark corpus touch: {path}")


class PositiveRangeOracle(unittest.TestCase):
    """Positive (+): independent CPython-unicodedata oracle for the corpus.

    The JVM check hard-codes GHC-parity expectations; this leg re-derives
    them from an independent Unicode data source (CPython's
    ``unicodedata``, not the JDK's ``CharacterData``), so a shared data
    bug on either side shows up as a mismatch here.
    """

    CORPUS = (
        # cp -> (space, upper, lower, alpha, alphanum)
        (0x0100, (False, True, False, True, True)),
        (0x0101, (False, False, True, True, True)),
        (0x01C5, (False, True, False, True, True)),
        (0x02B0, (False, False, False, True, True)),
        (0x0391, (False, True, False, True, True)),
        (0x03B1, (False, False, True, True, True)),
        (0x03C2, (False, False, True, True, True)),
        (0x0416, (False, True, False, True, True)),
        (0x0436, (False, False, True, True, True)),
        (0x05D0, (False, False, False, True, True)),
        (0x0627, (False, False, False, True, True)),
        (0x0905, (False, False, False, True, True)),
        (0x3042, (False, False, False, True, True)),
        (0x30A2, (False, False, False, True, True)),
        (0x4E2D, (False, False, False, True, True)),
        (0xFF21, (False, True, False, True, True)),
        (0xFF41, (False, False, True, True, True)),
        (0xFF11, (False, False, False, False, True)),
        (0x2167, (False, False, False, False, True)),
        (0x2173, (False, False, False, False, True)),
        (0x00B2, (False, False, False, False, True)),
        (0x00BD, (False, False, False, False, True)),
        (0x0300, (False, False, False, False, False)),
        (0x1680, (True, False, False, False, False)),
        (0x2000, (True, False, False, False, False)),
        (0x200A, (True, False, False, False, False)),
        (0x202F, (True, False, False, False, False)),
        (0x205F, (True, False, False, False, False)),
        (0x3000, (True, False, False, False, False)),
        (0x2028, (False, False, False, False, False)),
        (0x2029, (False, False, False, False, False)),
        (0x200B, (False, False, False, False, False)),
        (0x24B6, (False, False, False, False, False)),
    )

    @staticmethod
    def _oracle(cp: int) -> tuple[bool, bool, bool, bool, bool]:
        import unicodedata

        ch = chr(cp)
        cat = unicodedata.category(ch)
        if cp < 256:
            space = cp in (9, 10, 11, 12, 13, 32, 160)
        else:
            space = cat == "Zs"
        upper = cat in ("Lu", "Lt")
        lower = cat == "Ll"
        alpha = cat in ("Lu", "Ll", "Lt", "Lm", "Lo")
        alphanum = alpha or cat in ("Nd", "Nl", "No")
        return (space, upper, lower, alpha, alphanum)

    def test_corpus_matches_independent_oracle(self) -> None:
        for cp, want in self.CORPUS:
            self.assertEqual(self._oracle(cp), want, f"U+{cp:04X}")

    def test_latin1_space_set(self) -> None:
        # The only Latin-1 spaces GHC admits: HT LF VT FF CR SP NBSP.
        got = {c for c in range(256) if self._oracle(c)[0]}
        self.assertEqual({9, 10, 11, 12, 13, 32, 160}, got)


class JavaB3Check(unittest.TestCase):
    """Live run of the new B3 harness (strict javac, hermetic)."""

    @classmethod
    def setUpClass(cls) -> None:
        tools = _jdk()
        if tools is None:
            raise unittest.SkipTest("no JDK available")
        cls.javac, cls.java = tools
        cls.tmp = Path(tempfile.mkdtemp(prefix="foldshow-b3-"))
        cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        cls.classes = cls.tmp / "classes"
        cls.classes.mkdir()
        src_path = (str(ROOT / "jvm/rts/src") + ":"
                    + str(ROOT / "jvm/compiler/src"))
        build = subprocess.run(
            [cls.javac, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), "--source-path", src_path,
             str(B3_CHECK), str(LITERAL_CHECK), str(BOXED_CHECK)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    def _run(self, main: str, extra: tuple[str, ...] = ()) -> str:
        run = subprocess.run(
            [self.java, *extra, "-cp", str(self.classes),
             main],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
        return run.stdout

    def test_b3_live_verify_all(self) -> None:
        out = self._run("ghcjvm.compiler.PerfFoldShowCharB3Check",
                        ("-Xverify:all",))
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out, marker)

    def test_b3_live_xint(self) -> None:
        """Same harness under -Xint (interpreter): semantics, not speed."""
        out = self._run("ghcjvm.compiler.PerfFoldShowCharB3Check",
                        ("-Xverify:all", "-Xint"))
        self.assertIn("PerfFoldShowCharB3Check ok", out)

    def test_fold_show_neighbors_live(self) -> None:
        out = self._run("ghcjvm.compiler.FoldShowLiteralAccumCheck",
                        ("-Xverify:all",))
        self.assertIn("FoldShowLiteralAccumCheck ok", out)
        out = self._run("ghcjvm.compiler.FoldShowBoxedCharInlineCheck",
                        ("-Xverify:all",))
        self.assertIn("FoldShowBoxedCharInlineCheck ok", out)


class JavaRetainedHeavyChecks(unittest.TestCase):
    """Retained gates: Wave28E/Wave34Q stay green on the lane build.

    Both mains link the full boot archive per variant; without the lane
    artifacts below they fail identically on the untouched baseline
    (pre-existing environmental blocker, verified via ``git show``
    baseline classes -- not a slice regression), so the legs skip
    explicitly instead of misreporting red.
    """

    LANE_ARTIFACTS = (
        ".build/jvm/rts",
        ".build/jvm/compiler",
        ".build/jvm/compiler-test",
        ".build/boot-archive/docs",
        ".build/boot-archive/boot-archive.jar",
        ".build/testsuite-closure",
    )

    @classmethod
    def setUpClass(cls) -> None:
        tools = _jdk()
        if tools is None:
            raise unittest.SkipTest("no JDK available")
        _, cls.java = tools
        missing = [a for a in cls.LANE_ARTIFACTS if not (ROOT / a).exists()]
        if missing:
            raise unittest.SkipTest(
                "missing lane artifacts (no boot archive in this worktree): "
                + ", ".join(missing))
        cls.cp = ":".join(str(ROOT / ".build" / p)
                          for p in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"))

    def test_wave28e_char_builder_sink_live(self) -> None:
        run = subprocess.run(
            [self.java, "-Xmx2g", "-Xverify:all", "-cp", self.cp,
             "ghcjvm.compiler.Wave28ECharBuilderSinkCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert run.returncode == 0, "Wave28E failed:\n" + run.stderr[-4000:]
        self.assertIn("Wave28ECharBuilderSinkCheck: ", run.stdout)
        self.assertIn("assertions passed", run.stdout)

    def test_wave34q_json_bytestring_live(self) -> None:
        run = subprocess.run(
            [self.java, "-Xmx2g", "-Xverify:all", "-cp", self.cp,
             "ghcjvm.compiler.Wave34QJsonAndByteStringSub2xCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert run.returncode == 0, "Wave34Q failed:\n" + run.stderr[-4000:]
        self.assertIn("Wave34QJsonAndByteStringSub2xCheck: ", run.stdout)
        self.assertIn("assertions passed", run.stdout)


if __name__ == "__main__":
    unittest.main()
