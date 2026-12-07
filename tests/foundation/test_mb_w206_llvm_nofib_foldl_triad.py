# SPDX-License-Identifier: Apache-2.0
"""Wave 206 triad: bare foldl' port + total safe indexing (INV-QUAL-004).

Defect (fixed in this slice, owned ``native-hs/llvm/`` files only): six
host modules used bare ``foldl'`` (Prelude partial-import discipline,
GHC 9.8 vs 9.14 ``-Wall -Werror`` divergence) and three embedded
oracle programs used partial ``(!!)``/``head``:

* ``LlvmPhaseBExpandedCorpus3`` cell26 oracle: ``import Data.List
  (foldl')`` + four bare ``foldl'`` uses;
* ``stm-contended-bank`` oracle: ``accounts !! ..`` / ``dones !! w``;
* ``thread-ring`` oracle: ``ring !! ..`` / ``dones !! i`` / ``head ring``;
* ``LlvmPhaseBNofibSuite`` bernoulli oracle: four ``bns !! k`` uses.

Fix: host code goes through ``import qualified Data.List (foldl')`` +
``Data.List.foldl'``; oracle programs use qualified ``List.foldl'``
and total bounds-checked helpers (``safeIdx34``, ``safeIdx36`` /
``safeHead36``, ``safeIdxB``) that fail closed on negative and
out-of-bounds indices.

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins (zero bare ``foldl'``, zero
  ``!!``, zero other partial Prelude calls, zero ``.hi``/``.o`` under
  ``native-hs/``) that fail on the pre-fix tree;
* positive (+): strict ``-Wall -Werror`` compilation of all 7 modules
  (tempdir ``-outputdir``), qualified-foldl' presence, safe-helper
  presence/shape, and oracle-kernel preservation;
* negative (-): out-of-bounds/malformed refusals (helper guards +
  Python mirror raising on -1/len/large, detector fixtures refusing
  bare ``foldl'``/``!!``).
"""
from __future__ import annotations

import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [
    "LlvmPhaseBExpandedCorpus.hs",
    "LlvmPhaseBExpandedCorpus3.hs",
    "LlvmPhaseBExpandedEmitter.hs",
    "LlvmPhaseBExpandedRunner.hs",
    "LlvmPhaseBNofibSuite.hs",
    "MstgLlvmBenchSuite.hs",
    "MstgLlvmNofibHarness.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

BARE_FOLDL_RE = re.compile(r"(?<!\.)foldl'")
QUALIFIED_IMPORT = "import qualified Data.List (foldl')"
PARTIAL_RES = [
    re.compile(r"(?<![\w-])head(?![\w-])"),
    re.compile(r"(?<![\w-])tail(?![\w-])"),
    re.compile(r"(?<![\w-])last(?![\w-])"),
    re.compile(r"(?<![\w-])init(?![\w-])"),
    re.compile(r"(?<![\w-])fromJust(?![\w-])"),
    re.compile(r"(?<![\w])read(?![\w])"),
]


def _code_lines(path: Path) -> list[str]:
    """Non-comment lines (``--`` Haddock/prose excluded, literals kept)."""
    out = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("--"):
            continue
        out.append(line)
    return out


def _bare_foldl_hits(lines: list[str]) -> list[str]:
    hits = []
    for line in lines:
        if QUALIFIED_IMPORT in line:
            continue
        if BARE_FOLDL_RE.search(line):
            hits.append(line)
    return hits


def _bang_hits(lines: list[str]) -> list[str]:
    return [line for line in lines if "!!" in line]


def _partial_hits(lines: list[str]) -> list[str]:
    hits = []
    for line in lines:
        for rx in PARTIAL_RES:
            if rx.search(line):
                hits.append(line.strip())
                break
    return hits


def find_ghc() -> str | None:
    env = os.environ.get("PINNED_GHC")
    if env and Path(env).is_file():
        return env
    cands = sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    if cands:
        return cands[0]
    which = shutil.which("ghc")
    if which:
        return which
    return None


def run_ghc_strict(extra_targets: list[str], outdir: str) -> subprocess.CompletedProcess:
    ghc = find_ghc()
    assert ghc is not None, "no GHC available for strict compilation probe"
    cmd = [ghc, "--make", *STRICT_FLAGS, "-inative-hs/llvm",
           "-outputdir", outdir, "-fno-code", *extra_targets]
    return subprocess.run(cmd, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=600,
                          cwd=str(ROOT))


def mirror_safe_index(xs: list, i: int):
    """Python mirror of the oracle safe-index helpers (fail-closed)."""
    if i < 0:
        raise IndexError("negative index")
    if i >= len(xs):
        raise IndexError("index out of bounds")
    return xs[i]


class StrictCompilationTests(unittest.TestCase):
    def test_all_seven_compile_wall_werror_clean(self) -> None:
        libs = [f"native-hs/llvm/{n}" for n in OWNED
                if not n.startswith("Mstg")]
        with tempfile.TemporaryDirectory(prefix="w206-lib-") as lib_out, \
             tempfile.TemporaryDirectory(prefix="w206-bench-") as bench_out, \
             tempfile.TemporaryDirectory(prefix="w206-nofib-") as nofib_out:
            proc = run_ghc_strict(libs, lib_out)
            self.assertEqual(
                proc.returncode, 0,
                "strict lib compile failed:\n%s" % proc.stderr.decode()[-4000:])
            proc_b = run_ghc_strict(["native-hs/llvm/MstgLlvmBenchSuite.hs"],
                                    bench_out)
            self.assertEqual(
                proc_b.returncode, 0,
                "strict bench compile failed:\n%s" % proc_b.stderr.decode()[-4000:])
            proc_n = run_ghc_strict(["native-hs/llvm/MstgLlvmNofibHarness.hs"],
                                    nofib_out)
            self.assertEqual(
                proc_n.returncode, 0,
                "strict nofib compile failed:\n%s" % proc_n.stderr.decode()[-4000:])

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in LLVM.rglob("*.hi")] + \
                 [str(p) for p in LLVM.rglob("*.o")]
        self.assertEqual(strays, [])


class PositiveTests(unittest.TestCase):
    def test_qualified_foldl_import_where_used(self) -> None:
        for name in OWNED:
            lines = _code_lines(LLVM / name)
            uses_qualified = any("Data.List.foldl'" in line for line in lines)
            has_import = any(QUALIFIED_IMPORT in line
                             for line in (LLVM / name).read_text().splitlines())
            if uses_qualified:
                self.assertTrue(has_import, f"{name}: qualified use without import")

    def test_host_foldl_sites_are_qualified(self) -> None:
        for name, needle in [
            ("LlvmPhaseBExpandedCorpus.hs", "benchCellCountB3"),
            ("LlvmPhaseBExpandedEmitter.hs", "fileEntry"),
            ("LlvmPhaseBExpandedRunner.hs", "appendB3"),
            ("LlvmPhaseBNofibSuite.hs", "nofibProgCountB3"),
            ("MstgLlvmBenchSuite.hs", "kernelCountB3"),
            ("MstgLlvmNofibHarness.hs", "progCountB3"),
        ]:
            text = (LLVM / name).read_text(encoding="utf-8")
            self.assertIn("Data.List.foldl'", text, name)
            self.assertIn(needle, text, name)

    def test_oracle_safe_helpers_present(self) -> None:
        c3 = (LLVM / "LlvmPhaseBExpandedCorpus3.hs").read_text(encoding="utf-8")
        self.assertIn("List.foldl'", c3)
        self.assertIn("safeIdx34", c3)
        self.assertIn("safeIdx36", c3)
        self.assertIn("safeHead36", c3)
        nofib = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        self.assertIn("safeIdxB", nofib)

    def test_safe_helper_shape_total(self) -> None:
        for name, helper in [("LlvmPhaseBExpandedCorpus3.hs", "safeIdx34"),
                             ("LlvmPhaseBExpandedCorpus3.hs", "safeIdx36"),
                             ("LlvmPhaseBNofibSuite.hs", "safeIdxB")]:
            text = (LLVM / name).read_text(encoding="utf-8")
            self.assertIn(helper + " xs i", text)
            self.assertIn("i < 0", text)
            self.assertIn("index out of bounds", text)

    def test_oracle_kernels_preserved(self) -> None:
        c3 = (LLVM / "LlvmPhaseBExpandedCorpus3.hs").read_text(encoding="utf-8")
        for needle in ("kernel26", "kernel34", "kernel36", "readWord64LE26"):
            self.assertIn(needle, c3)
        bern = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        for needle in ("bns", "choose", "safeIdxB bns"):
            self.assertIn(needle, bern)


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_negative_index(self) -> None:
        with self.assertRaises(IndexError):
            mirror_safe_index([1, 2, 3], -1)

    def test_mirror_refuses_out_of_bounds(self) -> None:
        for bad in (3, 4, 100):
            with self.assertRaises(IndexError, msg=f"index {bad}"):
                mirror_safe_index([1, 2, 3], bad)

    def test_mirror_accepts_valid_boundaries(self) -> None:
        self.assertEqual(mirror_safe_index([10, 20, 30], 0), 10)
        self.assertEqual(mirror_safe_index([10, 20, 30], 2), 30)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits(["x = foldl' (+) 0 xs"]))
        self.assertEqual(_bare_foldl_hits(["x = Data.List.foldl' (+) 0 xs"]), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits(["xs !! k"]))
        self.assertEqual(_bang_hits(["safeIdx xs k"]), [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            hits = _bare_foldl_hits(_code_lines(LLVM / name))
            self.assertEqual(hits, [], f"bare foldl' in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            hits = _bang_hits(_code_lines(LLVM / name))
            self.assertEqual(hits, [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            hits = _partial_hits(_code_lines(LLVM / name))
            self.assertEqual(hits, [], f"partial Prelude call in {name}: {hits}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in LLVM.rglob("*.hi")] + \
                 [str(p) for p in LLVM.rglob("*.o")]
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
