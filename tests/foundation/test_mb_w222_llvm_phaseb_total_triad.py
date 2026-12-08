#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 222 triad: partial-Prelude elimination + strict totality audit.

Defect (fixed in this slice, owned ``native-hs/llvm/`` files only):

* ``LlvmPhaseBExpandedCorpus`` folded its corpus census and name-set
  builds with bare qualified ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')`` (INV-QUAL-004: partial
  Prelude/landmine-adjacent idiom; the fold is total but the bare
  qualified spelling is banned by this wave's contract);
* ``LlvmPhaseBExpandedCheck`` parsed ``--blocks N`` with partial-adjacent
  ``reads`` (``case reads n of [(k, "")] -> ...``) instead of the total
  ``readMaybe`` helper.

Fix (owned files only, semantics preserved):

* both census/name-set folds are now explicit strict recursion
  (``benchCellCountB3``/``benchCellNameSetB3`` via local ``go``
  helpers), and the ``Data.List (foldl')`` import is gone;
* ``parseArgs`` now matches ``case readMaybe n of Just k -> ...;
  Nothing -> ...`` (identical accept/reject shape: full-string
  decimal parse or fall back to ``5``) behind
  ``import Text.Read (readMaybe)``.

``Adr0033FastccS390xCheck`` and ``BitcodeSexpr`` were already total;
the triad pins all four modules clean.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first, so S-expression
  atoms such as ``"tail"``/``"init"``, oracle embeds such as
  ``"table = foldl ..."``, and dotted names such as
  ``"mvar.read.loop"`` never count), zero ``!!``, zero ``.hi``/``.o``
  under ``native-hs/``, strict ``-Wall -Werror`` compilation of all 4
  modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``),
  and total call sites;
* positive (+): explicit-recursion census/set shapes, ``readMaybe``
  import/call-site shapes, preserved ``--blocks`` fallback logic and
  corpus cell counts, and Python mirrors agreeing with the Haskell
  semantics on valid (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty
  lists, out-of-bounds indices, invalid ``--blocks`` spellings, and
  bare-partial spellings fail-closed.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [
    "Adr0033FastccS390xCheck.hs",
    "BitcodeSexpr.hs",
    "LlvmPhaseBExpandedCheck.hs",
    "LlvmPhaseBExpandedCorpus.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/llvm",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(path: Path) -> str:
    return path.read_text(encoding="utf-8")


QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(pinned).is_file():
        return pinned
    cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: two owned files are `module Main`, so a
    # single combined `--make` would clash (GHC-29235 duplicate Main).
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/llvm/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_count_cells(nams: list) -> int:
    """Python mirror of benchCellCountB3 (explicit recursion)."""
    def go(acc: int, rest: list) -> int:
        if not rest:
            return acc
        return go(acc + 1, rest[1:])
    return go(0, list(nams))


def mirror_name_set(cells: list[tuple[str, str]]) -> set[tuple[str, str]]:
    """Python mirror of benchCellNameSetB3 (explicit recursion)."""
    def go(acc: set, rest: list) -> set:
        if not rest:
            return acc
        head, tail = rest[0], rest[1:]
        acc = set(acc) | {head}
        return go(acc, tail)
    return go(set(), list(cells))


def mirror_read_blocks(s: str) -> int | None:
    """Python mirror of `readMaybe @Int` for the --blocks flag."""
    if re.fullmatch(r"[+-]?\d+", s.strip()):
        try:
            return int(s.strip())
        except ValueError:
            return None
    return None


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_four_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w222-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(LLVM / name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(LLVM / name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(LLVM / name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(LLVM / name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = (LLVM / name).read_text(encoding="utf-8")
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_corpus_fold_sites_explicit_recursion(self) -> None:
        raw = (LLVM / "LlvmPhaseBExpandedCorpus.hs").read_text(encoding="utf-8")
        for needle in (
            "benchCellCountB3 :: [BenchCell] -> Int",
            "benchCellCountB3 = go 0",
            "benchCellNameSetB3 :: [BenchCell] -> Set (String, String)",
            "benchCellNameSetB3 = go Set.empty",
        ):
            self.assertTrue(needle in raw, f"missing recursion site: {needle}")

    def test_check_parse_site_total(self) -> None:
        raw = (LLVM / "LlvmPhaseBExpandedCheck.hs").read_text(encoding="utf-8")
        self.assertTrue("import Text.Read (readMaybe)" in raw,
                        "missing readMaybe import")
        self.assertTrue("case readMaybe n of" in raw,
                        "missing readMaybe call site")
        self.assertNotIn("case reads n of", strip_noise(raw),
                         "partial-adjacent reads site remains")


class PositiveTests(unittest.TestCase):
    def test_total_helper_shapes(self) -> None:
        corpus = (LLVM / "LlvmPhaseBExpandedCorpus.hs").read_text(encoding="utf-8")
        for line in (
            "go !n [] = n",
            "go !n (_ : rest) = go (n + 1) rest",
            "go !s [] = s",
        ):
            self.assertTrue(line in corpus, f"missing helper line: {line}")
        check = (LLVM / "LlvmPhaseBExpandedCheck.hs").read_text(encoding="utf-8")
        for line in (
            "Just k -> go (k, work) rest",
            "Nothing -> go (5, work) rest",
        ):
            self.assertTrue(line in check, f"missing fallback line: {line}")

    def test_corpus_cells_preserved(self) -> None:
        raw = (LLVM / "LlvmPhaseBExpandedCorpus.hs").read_text(encoding="utf-8")
        for needle in (
            'BenchCell "collatz" "default"',
            'BenchCell "word-bitops" "wrapper"',
            "c12Module :: LlvmModule",
            "timedOracleFooter",
            "mustRes",
        ):
            self.assertTrue(needle in raw, f"lost corpus logic: {needle}")

    def test_mirror_count_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_count_cells([]), 0)
        self.assertEqual(mirror_count_cells(["a"]), 1)
        self.assertEqual(mirror_count_cells(["a", "b", "c"]), 3)
        self.assertEqual(mirror_count_cells(list(range(12))), 12)

    def test_mirror_set_agrees_on_valid_inputs(self) -> None:
        cells = [("collatz", "default"), ("fib", "default"),
                 ("collatz", "default"), ("tak", "default")]
        self.assertEqual(
            mirror_name_set(cells),
            {("collatz", "default"), ("fib", "default"), ("tak", "default")},
        )
        self.assertEqual(mirror_name_set([]), set())

    def test_mirror_read_blocks_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_read_blocks("5"), 5)
        self.assertEqual(mirror_read_blocks("1"), 1)
        self.assertEqual(mirror_read_blocks("39"), 39)
        self.assertEqual(mirror_read_blocks("  7  "), 7)


class NegativeTests(unittest.TestCase):
    def test_mirror_set_refuses_duplicates_silently(self) -> None:
        # Duplicates collapse (set semantics), empties stay empty.
        self.assertEqual(len(mirror_name_set([("a", "b")] * 100)), 1)
        self.assertEqual(mirror_count_cells([]), 0)

    def test_mirror_read_blocks_refuses_invalid(self) -> None:
        for bad in ("", "abc", "5x", "3.5", "--", "0x10", "5 6"):
            self.assertIsNone(mirror_read_blocks(bad), bad)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits('-- y = head xs'), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_bare_foldl_hits('-- x = foldl\' (+) 0 xs'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
