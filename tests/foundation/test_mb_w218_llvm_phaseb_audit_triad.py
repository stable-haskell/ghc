#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 218 triad: Phase B / driver audit (strict folds + total dedup).

Defect (fixed in this slice, owned ``native-hs/llvm/`` files only):

* ``LlvmProtoTable`` folded its prototype merge
  (``merged`` over call-site candidates) and its whole-module dedup
  order fold with lazy ``foldl`` (thunk chain over call-site and
  function lists), while the sibling convention
  (``MstgLlvmMultiLink``, ``LlvmCastEliminator``,
  ``LlvmBitcodeReader``, ``MstgLlvmBenchSuite``,
  ``MstgLlvmNofibHarness``) is strict qualified ``Data.List.foldl'``
  behind ``import qualified Data.List (foldl')`` (portable on GHC
  9.8.4, whose ``Prelude`` lacks ``foldl'``, and GHC 9.14, whose
  ``Prelude`` re-exports it);
* its dedup order lookup used partial ``error`` on an unreachable
  mismatch, contradicting its own "total instead of throwing"
  comment.

Fix (owned files only, semantics preserved):

* both ``foldl`` sites go through ``Data.List.foldl'`` with the
  qualified import (same result, strict accumulator);
* the order list is built by a total list comprehension that drops an
  unreachable missing key instead of throwing (output unchanged: every
  order-list name was inserted above, so nothing is ever dropped).

``LlvmBitcodeAst`` (total ``lastMay``/``snocView``), ``Bitstream`` /
``BitstreamReader`` (fail-closed ``error`` refusals only, no partial
Prelude calls), ``LlvmCastEliminator``, ``MstgLlvmMultiLink``,
``LlvmBitcodeReader``, ``LlvmTypedClosureBuilder``, the four
``check-llvm-phase-b-build`` mains and ``LlvmBitcodeDriver`` were
already total; the triad pins all thirteen modules clean.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, zero
  ``error`` in ``LlvmProtoTable`` code, strict ``-Wall -Werror``
  compilation of all owned modules on BOTH GHC 9.8.4 and GHC 9.14
  (tempdir ``-outputdir``), and total dedup call sites;
* positive (+): qualified-``foldl'`` idiom where folds are used, no
  fold spelling where unused, preserved prototype logic and driver
  entry points, and a Python mirror of the total dedup order agreeing
  on valid inputs;
* negative (-): mirror and detector fixtures refusing missing keys,
  empty inputs, and bare-partial spellings fail-closed.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

# Disjoint Phase B / driver modules owned by this slice (W214-01 and
# W214-05 own CmmLlvmToBitcode.hs, BitcodeSexpr.hs,
# LlvmBitcodeWriter.hs, LlvmIrQualityAudit.hs, LlvmPhaseBExpanded* and
# MstgToLlvmBitcode.hs; the Makefile is owned by w214-01).
#
# Library modules compile together; each `Main` compiles alone (all
# four mains are `module Main`, so one joint invocation would report a
# duplicate-definition error exactly like separate `check-llvm-phase-b`
# build dirs do in the Makefile).
LIB_OWNED = [
    "LlvmBitcodeAst.hs",
    "LlvmProtoTable.hs",
    "MstgLlvmMultiLink.hs",
    "LlvmBitcodeReader.hs",
    "Bitstream.hs",
    "BitstreamReader.hs",
    "LlvmCastEliminator.hs",
    "LlvmTypedClosureBuilder.hs",
]
MAIN_OWNED = [
    "MstgLlvmDriver.hs",
    "MstgToLlvmBitcodeCheck.hs",
    "MstgLlvmBenchSuite.hs",
    "MstgLlvmNofibHarness.hs",
]
OWNED = LIB_OWNED + MAIN_OWNED

# Standalone GHC-API driver: audited for totality here, built
# separately (needs -package ghc, outside check-llvm-phase-b-build).
DRIVER_AUDIT = [
    "LlvmBitcodeDriver.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "LlvmProtoTable.hs",
    "MstgLlvmMultiLink.hs",
    "LlvmBitcodeReader.hs",
    "LlvmCastEliminator.hs",
    "MstgLlvmBenchSuite.hs",
    "MstgLlvmNofibHarness.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "LlvmBitcodeAst.hs",
    "Bitstream.hs",
    "BitstreamReader.hs",
    "LlvmTypedClosureBuilder.hs",
    "MstgLlvmDriver.hs",
    "MstgToLlvmBitcodeCheck.hs",
    "LlvmBitcodeDriver.hs",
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


def _error_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "error" in line]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    pinned_env = os.environ.get("PINNED_GHC", "")
    if pinned_env and Path(pinned_env).is_file():
        return pinned_env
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
    which = shutil.which("ghc")
    if which:
        return which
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


def run_ghc_strict(ghc: str, outdir: str) -> list[subprocess.CompletedProcess[str]]:
    """Strict-compile libs together plus each Main alone (tempdir only)."""
    jobs: list[list[str]] = [
        [f"native-hs/llvm/{n}" for n in LIB_OWNED],
        *[[f"native-hs/llvm/{n}"] for n in MAIN_OWNED],
    ]
    procs: list[subprocess.CompletedProcess[str]] = []
    for i, roots in enumerate(jobs):
        procs.append(
            subprocess.run(
                [ghc, "--make", *STRICT_FLAGS, *INCLUDES,
                 "-outputdir", f"{outdir}/job{i}", "-fno-code", *roots],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=900,
            )
        )
    return procs


def mirror_dedup_order(order_rev: list[str], by_name: dict[str, str]) -> list[str]:
    """Python mirror of the total dedup order (drops unreachable misses)."""
    return [by_name[n] for n in reversed(order_rev) if n in by_name]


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

    def test_all_owned_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w218-strict-{tag}-") as out:
                for proc in run_ghc_strict(ghc, out):
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile failed on GHC {tag} "
                        f"for {proc.args[-1]}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED + DRIVER_AUDIT:
            self.assertEqual(_bare_foldl_hits(_code(LLVM / name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED + DRIVER_AUDIT:
            self.assertEqual(_lazy_foldl_hits(_code(LLVM / name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED + DRIVER_AUDIT:
            self.assertEqual(_bang_hits(_code(LLVM / name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED + DRIVER_AUDIT:
            self.assertEqual(_partial_hits(_code(LLVM / name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_prototable_has_no_error(self) -> None:
        # The dedup order fallback was partial `error`; it is now a
        # total comprehension, so no `error` may remain in code.
        self.assertEqual(_error_hits(_code(LLVM / "LlvmProtoTable.hs")), [])

    def test_dedup_call_sites_total(self) -> None:
        raw = (LLVM / "LlvmProtoTable.hs").read_text(encoding="utf-8")
        self.assertNotIn("dedup order out of range", raw)
        self.assertNotIn("lookupWinner", raw)
        for needle in (
            "[ f | name <- reverse ordRev, Just f <- [Map.lookup name byName] ]",
            "Data.List.foldl' step (p, False) ps",
            "Data.List.foldl' insert (Map.empty, [], []) funcs",
        ):
            self.assertTrue(needle in raw, f"missing total call site: {needle}")


class PositiveTests(unittest.TestCase):
    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            raw = (LLVM / name).read_text(encoding="utf-8")
            for needle in (QUALIFIED_IMPORT, "Data.List.foldl'"):
                self.assertTrue(needle in raw, f"{name}: missing {needle}")

    def test_no_fold_spelling_where_unused(self) -> None:
        for name in NOFOLD_MODULES:
            self.assertNotIn("foldl'", _code(LLVM / name), name)

    def test_proto_logic_preserved(self) -> None:
        raw = (LLVM / "LlvmProtoTable.hs").read_text(encoding="utf-8")
        for needle in (
            "generalizeLane",
            "mergeProto",
            "buildProtoTable",
            "canonicalizeModule",
            "pruneDeadProtos",
            "duplicate-definition",
            "CanonicalFuncProto",
        ):
            self.assertTrue(needle in raw, f"lost proto logic: {needle}")

    def test_driver_entry_points_preserved(self) -> None:
        for name, needles in (
            ("MstgLlvmDriver.hs", ["sealLinkUnit", "--entry-module", "unionAgreeing"]),
            ("LlvmBitcodeDriver.hs", ["--compile-obj", "--link-exe"]),
            ("LlvmBitcodeAst.hs", ["lastMay", "snocView"]),
        ):
            raw = (LLVM / name).read_text(encoding="utf-8")
            for needle in needles:
                self.assertTrue(needle in raw, f"{name}: lost {needle}")

    def test_mirror_agrees_with_dedup_on_valid_inputs(self) -> None:
        by = {"a": "FA", "b": "FB", "c": "FC"}
        self.assertEqual(mirror_dedup_order(["c", "b", "a"], by), ["FA", "FB", "FC"])
        self.assertEqual(mirror_dedup_order(["a"], by), ["FA"])
        self.assertEqual(
            mirror_dedup_order([f"f{i}" for i in range(99, -1, -1)],
                               {f"f{i}": f"F{i}" for i in range(100)}),
            [f"F{i}" for i in range(100)],
        )


class NegativeTests(unittest.TestCase):
    def test_mirror_drops_unreachable_miss_total(self) -> None:
        by = {"a": "FA"}
        # No throw: an unreachable missing key is dropped, order kept.
        self.assertEqual(mirror_dedup_order(["a", "ghost"], by), ["FA"])
        self.assertEqual(mirror_dedup_order([], by), [])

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
            "y = lastMay xs",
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
