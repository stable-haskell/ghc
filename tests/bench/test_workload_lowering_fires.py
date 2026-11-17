# SPDX-License-Identifier: Apache-2.0
"""Gate-1 real-workload lowering-firing test (Waves 28B + 28D).

Compiles three real ``-O1`` benchmark ``.hs`` workloads through the real
``ghc-jvm-frontend`` and the real ``FullBackendDriver``
(``UpstreamTestsuiteBatchDriver`` + ``JstgOpt`` + ``Main.compileModule``,
the exact pipeline ``run_native_vs_jvm_bench.py`` and ``run_nofib.py`` run),
plus a direct ``ghcjvm.compiler.Main --stats-json`` check, then verifies the
Gate-1 receipt and ``scripts/audit_jar_fastpaths.py``:

- ``word-bitops``: ``stream-fold`` fires (``rewrote >= 1``), ``lambda-lift``
  fires (``rewrote >= 2``), and ``$pureRec`` is emitted in ``Main.class``.
- ``fib``: ``$pureRec`` and/or ``$unboxed`` fires in ``Main.class``.
- ``tail-sum``: ``$sdirect`` static direct workers fire in ``Main.class``
  (carrying the inlined ``let-no-escape`` ``goto`` loop).
- ``nqueens``: ``$jvmDirect`` fires in ``Main.class``.

Fails closed (no skips): a missing frontend, compiler classes, or silent
frontend/AST/driver drift that stops a pass or fast-path worker from firing
is an error.
"""
from __future__ import annotations

import concurrent.futures
import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
for _p in (str(SCRIPTS), str(HARNESS_DIR)):
    if _p not in sys.path:
        sys.path.insert(0, _p)

import audit_jar_fastpaths as audit  # noqa: E402
from compile_adapters import FullBackendDriver  # noqa: E402

FRONTEND_FLAGS = [
    "-O1",
    "-fdicts-strict",
    "-fspec-constr",
    "-flate-dmd-anal",
    "-funbox-small-strict-fields",
]

WORKLOADS = ("word-bitops", "fib", "tail-sum", "nqueens")

WORKLOAD_SRC = {
    "word-bitops": ROOT / "benchmarks/suite/tier2/word-bitops/Main.hs",
    "fib": ROOT / "benchmarks/suite/tier1/fib/Main.hs",
    "tail-sum": ROOT / "benchmarks/suite/tier1/tail-sum/Main.hs",
    "nqueens": ROOT / "benchmarks/suite/tier1/nqueens/Main.hs",
}
HARNESS_SRC = ROOT / "benchmarks/harness/BenchmarkHarness.hs"
FALLBACK_REPO = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")


def resolve_build_root() -> Path:
    """Private build root first; never writes to the shared ``.build``."""
    env = os.environ.get("BUILD_ROOT")
    if env:
        return Path(env)
    for cand in (ROOT / ".build-local", ROOT / ".build"):
        if (cand / "jvm" / "compiler").is_dir():
            return cand
    return FALLBACK_REPO / ".build"


def resolve_source_repo_for_toolchain() -> Path:
    """Repo root carrying ``.build/boot-archive`` and ``.build/frontend``."""
    if (ROOT / ".build" / "boot-archive" / "boot-archive.jar").is_file():
        return ROOT
    if (FALLBACK_REPO / ".build" / "boot-archive" / "boot-archive.jar").is_file():
        return FALLBACK_REPO
    return ROOT


def resolve_frontend(build_root: Path, toolchain_repo: Path) -> Path:
    cands = [
        build_root / "frontend/bin/ghc-jvm-frontend",
        toolchain_repo / ".build/frontend/bin/ghc-jvm-frontend",
    ]
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    raise AssertionError(
        "Gate-1 needs ghc-jvm-frontend; tried "
        + ", ".join(str(c) for c in cands)
    )


def resolve_java() -> str:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin/java"
        if cand.is_file():
            return str(cand)
    found = shutil.which("java")
    if found:
        return found
    raise AssertionError("Gate-1 needs a java launcher (JAVA_HOME or PATH)")


def pass_rewrote(stats: dict, module: str, pname: str) -> int:
    """``rewrote`` count for a pass, tolerating the ``rewrittenSites`` spelling."""
    try:
        entry = stats["modules"][module]["passes"][pname]
    except KeyError as exc:
        raise AssertionError(
            f"Gate-1 stats have no passes entry for {module}/{pname}: {exc}"
        ) from exc
    for key in ("rewrote", "rewrittenSites", "rewritten"):
        if key in entry:
            return int(entry[key])
    raise AssertionError(f"Gate-1 stats pass {pname} has no rewrite count: {sorted(entry)}")


def main_class_methods(report: dict[str, list[str]], family_key: str) -> list[str]:
    """Audit entries of one method family scoped to the workload ``Main.class``."""
    return [
        hit for hit in report.get(family_key, [])
        if hit.split("#", 1)[0].endswith("Main.class")
    ]


def stage_frontend(workload: str, frontend: Path, tmp: Path) -> tuple[Path, list[Path]]:
    src = WORKLOAD_SRC[workload]
    if not src.is_file():
        raise AssertionError(f"missing workload source: {src}")
    if not HARNESS_SRC.is_file():
        raise AssertionError(f"missing harness source: {HARNESS_SRC}")
    work = tmp / workload
    work.mkdir(parents=True)
    shutil.copy(src, work / "Main.hs")
    shutil.copy(HARNESS_SRC, work / "BenchmarkHarness.hs")

    frontend_proc = subprocess.run(
        [str(frontend), "--jstg-out", str(work), *FRONTEND_FLAGS,
         str(work / "Main.hs"), str(work / "BenchmarkHarness.hs")],
        capture_output=True, text=True, timeout=240.0,
    )
    if frontend_proc.returncode != 0:
        raise AssertionError(
            f"frontend failed for {workload} "
            f"(exit {frontend_proc.returncode}): "
            f"{frontend_proc.stderr[-2000:]}"
        )
    docs = [work / "Main.jstg.json", work / "BenchmarkHarness.jstg.json"]
    for doc in docs:
        if not doc.is_file():
            raise AssertionError(f"frontend emitted no {doc.name} for {workload}")
    return work, docs


class WorkloadLoweringFiresTests(unittest.TestCase):
    """Gate-1: optimizer + fast-path workers fire on real ``-O1`` workloads."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._build_root = resolve_build_root()
        cls._toolchain_repo = resolve_source_repo_for_toolchain()
        cls._frontend = resolve_frontend(cls._build_root, cls._toolchain_repo)
        cls._java = resolve_java()
        cls._tmp = tempfile.TemporaryDirectory(prefix="w28ab-gate1-")
        tmp = Path(cls._tmp.name)
        started = time.monotonic()

        # When BUILD_ROOT is a private worktree build without its own
        # boot-archive, assemble a read-only symlinked view in tmp so
        # FullBackendDriver finds both newly built jvm/* classes and
        # boot-archive without touching any shared directory.
        driver_build_root = cls._build_root
        if not (driver_build_root / "boot-archive" / "boot-archive.jar").is_file():
            staged_root = tmp / "build-root"
            staged_root.mkdir(parents=True)
            (staged_root / "jvm").symlink_to(cls._build_root / "jvm")
            (staged_root / "boot-archive").symlink_to(
                cls._toolchain_repo / ".build" / "boot-archive"
            )
            driver_build_root = staged_root

        # Run frontend for the 3 workloads in parallel while starting the
        # real FullBackendDriver once for the batch.
        cls._driver = FullBackendDriver(
            java=cls._java,
            source_repo=cls._toolchain_repo,
            build_root=driver_build_root,
        )
        try:
            with concurrent.futures.ThreadPoolExecutor(max_workers=len(WORKLOADS) + 1) as pool:
                drv_fut = pool.submit(cls._driver.start, 240.0)
                fe_futs = {
                    pool.submit(stage_frontend, workload, cls._frontend, tmp): workload
                    for workload in WORKLOADS
                }
                drv_fut.result()
                staged: dict[str, tuple[Path, list[Path]]] = {}
                for fut in concurrent.futures.as_completed(fe_futs):
                    staged[fe_futs[fut]] = fut.result()

            cls._evidence: dict[str, dict] = {}
            for workload in WORKLOADS:
                work, docs = staged[workload]
                jar = work / f"{workload}.jar"
                stats_json = work / f"{workload}.lowering-stats.json"
                resp = cls._driver.compile(
                    f"gate1:{workload}", docs, jar, stats_json=stats_json,
                )
                if resp.get("status") != "ok" or not jar.is_file():
                    raise AssertionError(
                        f"FullBackendDriver failed for {workload}: {resp}"
                    )
                if not stats_json.is_file():
                    raise AssertionError(
                        f"FullBackendDriver wrote no stats_json for {workload}"
                    )
                stats = json.loads(stats_json.read_text(encoding="utf-8"))
                report = audit.audit_jar(jar)
                cls._evidence[workload] = {
                    "stats": stats,
                    "report": report,
                    "jar": str(jar),
                    "docs": docs,
                    "work": work,
                }
        finally:
            cls._driver.stop()

        # Also exercise ghcjvm.compiler.Main --stats-json CLI directly.
        wb_work = cls._evidence["word-bitops"]["work"]
        wb_docs = cls._evidence["word-bitops"]["docs"]
        cli_jar = wb_work / "word-bitops-cli.jar"
        cli_stats = wb_work / "word-bitops-cli.stats.json"
        cp = os.pathsep.join([
            str(cls._build_root / "jvm/compiler"),
            str(cls._build_root / "jvm/rts"),
        ])
        cli_proc = subprocess.run(
            [cls._java, "--enable-native-access=ALL-UNNAMED",
             "-Xmx1g", "-XX:ActiveProcessorCount=4",
             "-cp", cp, "ghcjvm.compiler.Main",
             "--opt-jstg=default", "--jar", str(cli_jar),
             "--stats-json", str(cli_stats),
             *[str(d) for d in wb_docs]],
            capture_output=True, text=True, timeout=120.0,
        )
        if cli_proc.returncode != 0 or not cli_stats.is_file():
            raise AssertionError(
                f"Main --stats-json CLI failed ({cli_proc.returncode}): "
                f"{cli_proc.stderr[-1000:]}"
            )
        cls._cli_stats = json.loads(cli_stats.read_text(encoding="utf-8"))
        cls._elapsed = time.monotonic() - started
        print(f"\nGate-1 workloads compiled in {cls._elapsed:.1f}s")

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_word_bitops_stream_fold_fires(self) -> None:
        for label, stats in (
            ("FullBackendDriver", self._evidence["word-bitops"]["stats"]),
            ("Main CLI", self._cli_stats),
        ):
            self.assertGreaterEqual(
                pass_rewrote(stats, "Main", "stream-fold"), 1,
                f"{label}: stream-fold must fire on word-bitops",
            )

    def test_word_bitops_lambda_lift_fires(self) -> None:
        for label, stats in (
            ("FullBackendDriver", self._evidence["word-bitops"]["stats"]),
            ("Main CLI", self._cli_stats),
        ):
            self.assertGreaterEqual(
                pass_rewrote(stats, "Main", "lambda-lift"), 2,
                f"{label}: lambda-lift must float both fused loops on word-bitops",
            )

    def test_word_bitops_pure_rec_emitted(self) -> None:
        report = self._evidence["word-bitops"]["report"]
        self.assertGreaterEqual(
            len(main_class_methods(report, "methods_pure_rec")), 1,
            "audit_jar_fastpaths must find $pureRec in word-bitops Main.class",
        )

    def test_fib_purerec_or_unboxed_fires(self) -> None:
        report = self._evidence["fib"]["report"]
        fired = len(main_class_methods(report, "methods_pure_rec")) + len(
            main_class_methods(report, "methods_unboxed")
        )
        self.assertGreaterEqual(
            fired, 1,
            "fib must emit $pureRec and/or $unboxed in Main.class",
        )

    def test_tail_sum_sdirect_fires(self) -> None:
        report = self._evidence["tail-sum"]["report"]
        self.assertGreaterEqual(
            len(main_class_methods(report, "methods_sdirect")), 5,
            "tail-sum must emit $sdirect workers in Main.class",
        )

    def test_nqueens_jvmdirect_fires(self) -> None:
        report = self._evidence["nqueens"]["report"]
        self.assertGreaterEqual(
            len(main_class_methods(report, "methods_jvm_direct")), 1,
            "nqueens list backtracking must emit $jvmDirect in Main.class",
        )


if __name__ == "__main__":
    unittest.main()
