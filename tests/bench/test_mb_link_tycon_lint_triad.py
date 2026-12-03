# SPDX-License-Identifier: Apache-2.0
"""Cross-backend link-lint tycon keep-set triad (INV-QUAL-007).

``benchmarks/suite/tier3/exception-catch-unwind`` failed before target
emission on all three multibackends (``clr``, ``wasmgc``, ``llvm-pb``)
with ``link lint failed: ... unknown tycon: t:Typeable``. GHC compiles
``Exception.fromException`` to a lone-``__DEFAULT__`` case over the
superclass dictionary, whose ``MAlgAlt`` case type is the class tycon
``Typeable`` -- a tycon that declares zero constructors. Link pruning
(``pruneDeadFromEntry`` in ``native-hs/mstg/StgMultiTargetPipeline.hs``)
kept tycon rows only when they parented a kept constructor, so the
still-referenced ``Typeable`` row was dropped and the link lint refused
the reachable slice. The same drop hit any ``MAlgAlt``/``MOp`` result
tycon whose constructors are all unreferenced (e.g. a ``tagToEnum#``
site consumed by a default-only case).

The repair keeps every tycon the entry-reachable slice references
(``tyconIdentsOf``: ``MAlgAlt`` case types and ``MOp`` result tycons),
unioned with the kept constructors' parent tycons (see Note [Prune
Keeps Referenced Tycons]). Only declared rows are ever kept, so a
reference to a tycon with no declaration still fails link lint loudly.

INV-QUAL-007 triad mapping:

* regression: the ``Note [Prune Keeps Referenced Tycons]`` contract,
  the ``tyconIdentsOf`` helper, and the keep-set union in
  ``StgMultiTargetPipeline.hs`` are pinned at source level; the live
  leg compiles the exact reporting benchmark on all three targets and
  asserts the link lint stage passes with no ``unknown tycon`` (this
  leg fails on the pre-fix pipeline).
* positive (+): the committed ``MstgLinkTyconCheck`` builds
  ``-Wall -Werror`` clean and passes -- ordinary ADT case types keep
  their parent tycon, genuinely dead constructor/tycon rows still
  prune, and merge deduplicates shared rows.
* negative (-): ``MstgLinkTyconCheck`` proves dangling ``MAlgAlt`` and
  ``MOp`` tycon references still fail lint loudly after pruning, and
  the end-to-end leg proves a genuinely broken source is still refused
  (fail-closed is preserved; the repair never weakens the lint and
  carries zero benchmark/symbol special-casing per INV-QUAL-006).

Environment mirrors ``test_mstg_strictfusion_fv_triad.py``:
``PINNED_GHC`` overrides the pinned compiler,
``CANONICAL_MULTIBACKEND_COMPILE`` points at a built
``canonical-multibackend-compile`` binary, and binary-dependent legs
SKIP when absent. This module never writes under
``benchmarks/suite`` (all outputs go to temporary workdirs).
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PIPELINE_SRC = REPO / "native-hs" / "mstg" / "StgMultiTargetPipeline.hs"
LINT_SRC = REPO / "native-hs" / "mstg" / "MstgLint.hs"
CHECK_SRC = REPO / "native-hs" / "mstg" / "MstgLinkTyconCheck.hs"

BENCH_SOURCE = (
    REPO / "benchmarks" / "suite" / "tier3" / "exception-catch-unwind"
    / "Main.hs"
)
HARNESS_DIR = REPO / "benchmarks" / "harness"

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = REPO / ".build" / "link-tycon-triad-probe"

BUILD_PACKAGES = ["base", "containers", "bytestring", "directory", "filepath"]
BUILD_INCLUDES = [
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/codegen",
    "native-hs/clr",
    "native-hs/wasmgc",
    "native-hs/llvm",
    "native-hs/driver",
    "frontend/src",
]

NOTE_TITLE = "Note [Prune Keeps Referenced Tycons]"
TARGETS = ("clr", "wasmgc", "llvm-pb")


def pinned_ghc():
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(cand).is_file():
        return cand
    return None


def find_checker():
    cand = os.environ.get("MSTG_LINK_TYCON_CHECK")
    if cand and Path(cand).is_file():
        return cand
    build_root = os.environ.get("BUILD_ROOT", str(REPO / ".build"))
    cand = Path(build_root) / "native-cli" / "bin" / "mstg-link-tycon-check"
    if cand.is_file():
        return str(cand)
    probe = PROBE_BUILD_DIR / "mstg-link-tycon-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc, out_dir):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "mstg-link-tycon-check"
    # ``-O0``: the checker binary needs no optimization; the link
    # pipeline closure is large and ``-O1`` codegen is what pushes cold
    # builds past the timeout. ``-Wall -Werror`` is the repository
    # warning gate (the extended per-file set from the task is verified
    # separately for the two touched files, since pre-existing
    # out-of-scope ``native-hs/clr`` sources do not satisfy
    # ``-Widentities``).
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + inc for inc in
           [str(REPO / inc) for inc in BUILD_INCLUDES]]
        + ["-main-is", "Main", str(CHECK_SRC),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(REPO),
    )
    return proc, str(binary)


def find_compiler():
    cand = os.environ.get("CANONICAL_MULTIBACKEND_COMPILE")
    if cand and Path(cand).is_file():
        return cand
    build_root = os.environ.get("BUILD_ROOT", str(REPO / ".build"))
    cand = (Path(build_root) / "native-cli" / "bin"
            / "canonical-multibackend-compile")
    if cand.is_file():
        return str(cand)
    return None


def compile_benchmark(compiler, target, source, extra_args=()):
    workdir = Path(tempfile.mkdtemp(prefix=f"link-tycon-{target}-"))
    suffix = {"clr": ".dll", "wasmgc": ".wasm", "llvm-pb": ".bc"}[target]
    out = workdir / ("target" + suffix)
    cmd = [compiler, "--target", target,
           "--source", str(source),
           "--harness-dir", str(HARNESS_DIR),
           "--out", str(out),
           "--workdir", str(workdir / "target-work")]
    cmd += list(extra_args)
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600,
        cwd=str(REPO),
    )
    return proc, out


class RegressionContractTest(unittest.TestCase):
    """Pin the tycon keep-set contract in ``StgMultiTargetPipeline.hs``."""

    def _src(self):
        return PIPELINE_SRC.read_text(encoding="utf-8")

    def test_note_present(self):
        self.assertIn(NOTE_TITLE, self._src())

    def test_tycon_helper_present(self):
        src = self._src()
        self.assertIn("tyconIdentsOf :: MstgRhs -> Set.Set MstgIdent", src)
        self.assertIn("tyconIdentsOfExpr :: MstgExpr -> Set.Set MstgIdent", src)
        # Both tycon reference sites are collected: case types and
        # operation result tycons.
        self.assertIn("altTycon (MAlgAlt tc) = Set.singleton tc", src)
        self.assertIn("MOp _ _ _ tycon -> maybe Set.empty Set.singleton tycon",
                      src)

    def test_keep_set_unions_referenced_tycons(self):
        src = self._src()
        self.assertIn("reachTcs = Set.unions [tyconIdentsOf rhs", src)
        self.assertIn("`Set.union` reachTcs", src)

    def test_lint_still_fails_closed(self):
        # The repair keeps declared rows only; the lint itself is
        # untouched and still refuses genuinely missing tycons.
        lint = LINT_SRC.read_text(encoding="utf-8")
        self.assertIn('"unknown tycon: "', lint)
        self.assertIn("(MPrimOp \"tagToEnum#\", Just ty) -> checkTycon ctx path ty",
                      lint)
        self.assertIn("MAlgAlt tycon -> checkTycon ctx path tycon", lint)

    def test_no_benchmark_special_casing(self):
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. The Note documents the trigger
        # shape (a superclass-dictionary case) in generic library terms;
        # benchmark-specific identities must appear nowhere.
        src = self._src()
        for token in ("BenchExc", "exception-catch", "suite35",
                      "cfromException", "fException"):
            self.assertNotIn(token, src)


class PositiveCheckerTest(unittest.TestCase):
    """The committed checker builds clean and its live legs pass."""

    def test_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        proc, _ = build_checker(ghc, PROBE_BUILD_DIR)
        self.assertEqual(
            proc.returncode, 0,
            "link-tycon checker must build warning-clean: "
            + proc.stderr[-3000:],
        )

    def test_checker_passes(self):
        # Order-independent: build on demand when no binary is present
        # yet (incremental, so this is cheap after the first build).
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("mstg-link-tycon-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "link-tycon checker must build warning-clean: "
                + proc.stderr[-3000:],
            )
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in ("regression-class-tycon-kept",
                     "regression-enum-tycon-kept",
                     "positive-dead-rows-pruned",
                     "positive-dead-con-pruned",
                     "positive-link-lint-clean",
                     "negative-missing-algalt-tycon-refused",
                     "negative-missing-op-tycon-refused"):
            self.assertIn("PASS " + name, proc.stdout)


class LinkLintRegressionTest(unittest.TestCase):
    """The reporting benchmark links lint-clean on every multibackend."""

    def _link_stage_passes(self, target):
        # Pins the repair: the link lint stage passes (no ``unknown
        # tycon``). The terminal state stays an honest per-backend
        # ``emit-target`` capability gap on exception-machinery metadata
        # (``emptyExceptionContext``, ``TrNameS`` externref layouts,
        # ``krep$*`` kind-representation metadata) -- out of scope for a
        # link-pipeline repair, and recorded as gaps downstream.
        compiler = find_compiler()
        if compiler is None:
            self.skipTest("canonical-multibackend-compile not found")
        self.assertTrue(BENCH_SOURCE.is_file(), str(BENCH_SOURCE))
        proc, _ = compile_benchmark(compiler, target, BENCH_SOURCE)
        combined = (proc.stdout or "") + (proc.stderr or "")
        self.assertNotIn(
            "unknown tycon", combined,
            f"{target}: link lint still reports an unknown tycon",
        )
        self.assertNotIn(
            "stage=link", combined,
            f"{target}: link stage still refuses: " + combined[-2000:],
        )

    def test_sync_variant_clr_link_stage_passes(self):
        self._link_stage_passes("clr")

    def test_sync_variant_wasmgc_link_stage_passes(self):
        self._link_stage_passes("wasmgc")

    def test_sync_variant_llvm_link_stage_passes(self):
        self._link_stage_passes("llvm-pb")

    def test_broken_source_still_refused(self):
        # Fail-closed end to end: a genuinely broken source is refused,
        # never silently accepted.
        compiler = find_compiler()
        if compiler is None:
            self.skipTest("canonical-multibackend-compile not found")
        with tempfile.TemporaryDirectory(
                prefix="link-tycon-negative-") as tmp:
            bad = Path(tmp) / "BadMain.hs"
            bad.write_text(
                "module Main (main) where\n"
                "main :: IO ()\n"
                "main = putStrLn (show (1 + True))\n",
                encoding="utf-8",
            )
            proc, _ = compile_benchmark(compiler, "clr", bad)
        combined = (proc.stdout or "") + (proc.stderr or "")
        self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", combined)
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
