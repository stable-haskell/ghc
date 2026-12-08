#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 214 triad: partial-Prelude elimination + strict totality audit.

Defect (fixed in this slice, owned ``native-hs/llvm/`` files only):

* ``MstgToLlvmBitcode`` folded its recursive-group free-variable
  closure with lazy ``foldl`` (thunk chain over ``expandRecFree``),
  while the sibling convention (``LlvmBitcodeWriter``,
  ``LlvmCastEliminator``, ``LlvmIrQualityAudit``) is strict qualified
  ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')`` (portable on GHC 9.8.4,
  whose ``Prelude`` lacks ``foldl'``, and GHC 9.14, whose ``Prelude``
  re-exports it);
* ``LlvmPhaseBExpandedCorpus2`` cell 16/17 oracles used partial
  ``head``/``last`` over the first-diff/last-diff index lists
  (``first16``, ``f s``, ``last17``, ``f``).

Fix (owned files only, semantics preserved):

* both ``foldl`` sites go through ``Data.List.foldl'`` with the
  qualified import (same result, strict accumulator);
* the oracles define total ``safeHead16``/``safeLast17`` helpers that
  fail closed (``error "bytearray-compare-copy: empty diff"``) and
  call them at all four sites (output unchanged: the diff lists are
  non-empty by construction).

``BitcodeSexpr`` and ``LlvmBitcodeWriter`` were already total; the
triad pins all four modules clean.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first, so S-expression
  atoms such as ``"tail"``/``"init"`` and dotted names such as
  ``"mvar.read.loop"`` never count), zero ``!!``, zero ``.hi``/``.o``
  under ``native-hs/``, strict ``-Wall -Werror`` compilation of all 4
  modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``),
  and total oracle call sites;
* positive (+): qualified-``foldl'`` idiom where folds are used,
  total helper shapes, preserved oracle diff logic and kernel names,
  and Python mirrors agreeing with ``head``/``last`` on valid
  (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty
  lists, out-of-bounds indices, and bare-partial spellings
  fail-closed.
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
    "BitcodeSexpr.hs",
    "LlvmBitcodeWriter.hs",
    "LlvmPhaseBExpandedCorpus2.hs",
    "MstgToLlvmBitcode.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "LlvmBitcodeWriter.hs",
    "MstgToLlvmBitcode.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "BitcodeSexpr.hs",
    "LlvmPhaseBExpandedCorpus2.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = ["-inative-hs/llvm", "-inative-hs/jstg"]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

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
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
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


def run_ghc_strict(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-fno-code",
        *(f"native-hs/llvm/{n}" for n in OWNED),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_safe_head16(xs: list):
    """Python mirror of the cell-16 oracle helper (fail-closed)."""
    if not xs:
        raise IndexError("bytearray-compare-copy: empty diff")
    return xs[0]


def mirror_safe_last17(xs: list):
    """Python mirror of the cell-17 oracle helper (fail-closed)."""
    if not xs:
        raise IndexError("bytearray-compare-copy: empty diff")
    acc = xs[0]
    for x in xs[1:]:
        acc = x
    return acc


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
            with tempfile.TemporaryDirectory(prefix=f"w214-strict-{tag}-") as out:
                proc = run_ghc_strict(ghc, out)
                self.assertEqual(
                    proc.returncode, 0,
                    f"strict compile failed on GHC {tag}:\n"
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

    def test_oracle_call_sites_total(self) -> None:
        raw = (LLVM / "LlvmPhaseBExpandedCorpus2.hs").read_text(encoding="utf-8")
        for bad in ("head [i |", "last [i |"):
            self.assertTrue(bad not in raw, f"partial oracle call remains: {bad}")
        for needle in (
            "first16 = safeHead16 [i |",
            "f s = safeHead16 [i |",
            "last17 = safeLast17 [i |",
            "f = safeLast17 [i |",
        ):
            self.assertTrue(needle in raw, f"missing oracle call site: {needle}")

    def test_mstg_fold_sites_strict_qualified(self) -> None:
        raw = (LLVM / "MstgToLlvmBitcode.hs").read_text(encoding="utf-8")
        for needle in (
            "expandRecFree roots = reverse "
            "(snd (Data.List.foldl' step (Set.empty, []) roots))",
            "Data.List.foldl' step (Set.insert key seen, acc) subFree",
        ):
            self.assertTrue(needle in raw, f"missing strict fold site: {needle}")


class PositiveTests(unittest.TestCase):
    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            raw = (LLVM / name).read_text(encoding="utf-8")
            for needle in (QUALIFIED_IMPORT, "Data.List.foldl'"):
                self.assertTrue(needle in raw, f"{name}: missing {needle}")

    def test_no_fold_spelling_where_unused(self) -> None:
        for name in NOFOLD_MODULES:
            self.assertNotIn("foldl'", _code(LLVM / name), name)

    def test_safe_helper_shape_total(self) -> None:
        raw = (LLVM / "LlvmPhaseBExpandedCorpus2.hs").read_text(encoding="utf-8")
        for line in (
            '"safeHead16 :: [a] -> a"',
            '"safeHead16 (y : _) = y"',
            '"safeLast17 :: [a] -> a"',
            '"safeLast17 [y] = y"',
            '"safeLast17 (_ : ys) = safeLast17 ys"',
        ):
            self.assertTrue(line in raw, f"missing helper line: {line}")
        self.assertEqual(raw.count("empty diff"), 2)

    def test_oracle_diff_logic_preserved(self) -> None:
        raw = (LLVM / "LlvmPhaseBExpandedCorpus2.hs").read_text(encoding="utf-8")
        for needle in (
            "2654435761",
            "take 1234 buf16 ++ [999] ++ drop 1235 buf16",
            "take 3000 buf17 ++ [777] ++ drop 3001 buf17",
            "blast_find",
            "bafirst_fillcopy",
            "bytearray-compare-copy/first-diff",
            "bytearray-compare-copy/last-diff",
        ):
            self.assertTrue(needle in raw, f"lost oracle logic: {needle}")

    def test_mirror_agrees_with_head_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_safe_head16([7]), 7)
        self.assertEqual(mirror_safe_head16([1234, 5, 9]), 1234)
        self.assertEqual(mirror_safe_head16(list(range(4096))), 0)

    def test_mirror_agrees_with_last_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_safe_last17([7]), 7)
        self.assertEqual(mirror_safe_last17([3, 5, 3000]), 3000)
        self.assertEqual(mirror_safe_last17(list(range(4096))), 4095)


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_empty(self) -> None:
        with self.assertRaises(IndexError):
            mirror_safe_head16([])
        with self.assertRaises(IndexError):
            mirror_safe_last17([])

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
            "y = safeHead16 xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits('-- y = head xs'), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
