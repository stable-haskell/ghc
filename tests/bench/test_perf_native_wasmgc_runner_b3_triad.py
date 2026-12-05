from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 136 native WasmGC runner perf (B3).

Optimizes the remaining untouched ``native-hs/wasmgc/`` corpus, sim,
and runner modules from quadratic ``(++)``/``intercalate``/``nub``/
``elem``/linear-scan shapes to ``ShowS``/``BB.Builder`` single passes
and strict ``Map``/``IntMap``/``Set`` probes with O(N log N) worst
case (see Note [B3 WasmGC Runner Perf] in ``WasmGcLiveJson``;
INV-QUAL-006: zero new flags, zero benchmark/symbol special-casing):

* ``WasmGcLiveJson``: ``ShowS`` renderers (``escapeJsonB3``,
  ``renderBenchCellB3``, ``renderBenchSummaryB3``,
  ``renderNofibResultB3``, ``renderNofibPayloadB3``,
  ``renderBenchCellLiveB3``, ``renderBenchSummaryLiveB3``,
  ``renderNofibResultLiveB3``, ``renderNofibPayloadLiveB3``).
* ``WasmGcLiveWasiEmitter``: Builder framers (``blkB3``, ``lopB3``,
  ``eifB3``, ``mkLocB3``, ``assembleB3``).
* ``WasmGcPhase2Sim``: ``Set``-based ``supersClosureSetB3`` /
  ``heapMatchesB3``, single-lookup ``lookupTB3``, single-pass
  ``spliceStackB3``.
* ``WasmGcSimOracle``: ``Set``-based ``supersClosureSetB3`` /
  ``heapMatchesB3`` / ``dupSectionsB3``, single-lookup ``lookupTB3``,
  single-pass ``concatSegsB3``.
* ``WasmGcArraySimd``: Builder ``encodeVecB3`` /
  ``encodeVecBytesB3``, ``canonVecTableB3``, ``checkPrimopTableB3``.
* ``WasmGcLiveRunner``: ``Map`` index ``kernelIndexB3`` /
  ``kernelByProgramNameB3``, strict ``meanDoubleB3``, single-scan
  ``parseLiveStdoutB3``, single-cons ``interleavePairsB3``.
* ``WasmGcBenchCorpus`` / ``WasmGcLiveNofibCorpus`` /
  ``WasmGcPrograms``: ``Map`` indexes (``kernelIndexB3``,
  ``nofibIndexB3``, ``programIndexB3``) with identical probes.
* ``WasmGcLiveBenchCorpus``: ``ShowS`` ``cellIdB3`` and ``Map``
  (``cellIndexB3``, ``cellByLiveNameB3``).
* ``WasmGcBenchRun``: O(1) ``needsLinkB3`` link-path decision.
* ``WasmGcBenchMain`` / ``WasmGcLiveMain``: ``ShowS`` JSON and note
  rendering (``jsonStringB3``, ``rowJsonB3``, ``rowsJsonB3``,
  ``countNoteB3``), compiled and smoked standalone (a second
  ``Main`` cannot link into the checker).

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/wasmgc/PerfNativeWasmgcRunnerB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the fix's
  parent (``git show``), plus the byte-identical agreement legs
  (``A1``-``A71``) which fail pre-fix (B3 twins missing) and pass
  here, including the scaled 2000-entry dedup and 500-local framings.
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and is fully green (``fail=0``) in
  every run mode with byte-deterministic output across repeated runs;
  the two ``Main`` modules build warning-clean and smoke
  (``--list-kernels`` / ``--list``).
* negative (-): non-finite means render as ``0``, garbage/short
  stdout is refused, unknown kernels/types miss with pinned
  refusals, duplicate sections refuse, corrupt/truncated bytes fail
  closed; the slice gains no toggles, flags, or
  benchmark/symbol special-casing.
"""

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_REL = (
    "native-hs/wasmgc/WasmGcArraySimd.hs",
    "native-hs/wasmgc/WasmGcBenchCorpus.hs",
    "native-hs/wasmgc/WasmGcBenchMain.hs",
    "native-hs/wasmgc/WasmGcBenchRun.hs",
    "native-hs/wasmgc/WasmGcLiveBenchCorpus.hs",
    "native-hs/wasmgc/WasmGcLiveJson.hs",
    "native-hs/wasmgc/WasmGcLiveMain.hs",
    "native-hs/wasmgc/WasmGcLiveNofibCorpus.hs",
    "native-hs/wasmgc/WasmGcLiveRunner.hs",
    "native-hs/wasmgc/WasmGcLiveWasiEmitter.hs",
    "native-hs/wasmgc/WasmGcPhase2Sim.hs",
    "native-hs/wasmgc/WasmGcPrograms.hs",
    "native-hs/wasmgc/WasmGcSimOracle.hs",
)
B3_CHECK_REL = "native-hs/wasmgc/PerfNativeWasmgcRunnerB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_wasmgc_runner_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_MODIFIED = frozenset(OWNED_REL)
ALLOWED_NEW = frozenset((B3_CHECK_REL, TRIAD_REL))

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-wasmgc-runner-b3-probe"

BUILD_PACKAGES = [
    "base", "bytestring", "containers", "directory",
    "filepath", "process", "time",
]

STRICT_FLAGS = ["-Wall", "-Werror", "-Wincomplete-patterns"]

RUN_MODES = (
    (),
    ("+RTS", "-N2", "-RTS"),
)

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_parent). One pin per owned
# module, each covering the linearization the slice introduces.
REGRESSION_TOKENS = (
    ("native-hs/wasmgc/WasmGcArraySimd.hs", "encodeVecBytesB3"),
    ("native-hs/wasmgc/WasmGcBenchCorpus.hs", "kernelIndexB3"),
    ("native-hs/wasmgc/WasmGcBenchMain.hs", "rowsJsonB3"),
    ("native-hs/wasmgc/WasmGcBenchRun.hs", "needsLinkB3"),
    ("native-hs/wasmgc/WasmGcLiveBenchCorpus.hs", "cellIndexB3"),
    ("native-hs/wasmgc/WasmGcLiveJson.hs", "escapeJsonB3"),
    ("native-hs/wasmgc/WasmGcLiveMain.hs", "countNoteB3"),
    ("native-hs/wasmgc/WasmGcLiveNofibCorpus.hs", "nofibIndexB3"),
    ("native-hs/wasmgc/WasmGcLiveRunner.hs", "interleavePairsB3"),
    ("native-hs/wasmgc/WasmGcLiveWasiEmitter.hs", "assembleB3"),
    ("native-hs/wasmgc/WasmGcPhase2Sim.hs", "spliceStackB3"),
    ("native-hs/wasmgc/WasmGcPrograms.hs", "programIndexB3"),
    ("native-hs/wasmgc/WasmGcSimOracle.hs", "concatSegsB3"),
    ("native-hs/wasmgc/PerfNativeWasmgcRunnerB3Check.hs",
     "A71 needsLinkB3 agrees"),
    ("native-hs/wasmgc/PerfNativeWasmgcRunnerB3Check.hs",
     "B3CHECK pass="),
)

# Every leg the Haskell checker must print (``ok `` prefix asserted
# by the test; the full leg names below).
CHECK_PASS_LINES = (
    "A1 renderBenchCellB3 agrees on the sample",
    "A2 renderBenchCellB3 agrees on cold mode",
    "A3 renderBenchCellB3 agrees on tricky escapes",
    "A4 renderBenchSummaryB3 agrees on empty cells",
    "A5 renderBenchSummaryB3 agrees on three cells",
    "A6 renderNofibResultB3 agrees on the sample",
    "A7 renderNofibPayloadB3 agrees on empty",
    "A8 renderNofibPayloadB3 agrees with mixed ratios",
    "A9 renderBenchCellLiveB3 agrees on the sample",
    "A10 renderBenchSummaryLiveB3 agrees on empty",
    "A11 renderBenchSummaryLiveB3 agrees on two cells",
    "A12 renderNofibResultLiveB3 agrees on the sample",
    "A13 renderNofibPayloadLiveB3 agrees on empty",
    "A14 renderNofibPayloadLiveB3 agrees on two results",
    "A15 escapeJsonB3 agrees on control chars",
    "A15b escapeJsonB3 agrees on empty",
    "A16 encodeVecBytesB3 agrees on samples",
    "A17 encodeVecBytesB3 agrees on the scaled corpus",
    "A18 canonVecTableB3 agrees on samples",
    "A19 canonVecTableB3 agrees on the scaled corpus",
    "A20 checkPrimopTableB3 agrees",
    "A21 blkB3 agrees",
    "A22 lopB3 agrees",
    "A23 eifB3 agrees with else",
    "A24 eifB3 agrees without else",
    "A25 mkLocB3 agrees on plain locals",
    "A26 mkLocB3 agrees on the 0x63 pair path",
    "A27 mkLocB3 agrees on empty",
    "A28 mkLocB3 agrees on 500 locals",
    "A29 assembleB3 agrees without table",
    "A30 assembleB3 agrees with table",
    "A31 lookupTB3 agrees in range",
    "A31b lookupTB3 agrees at index 0",
    "A32 lookupTB3 agrees out of range",
    "A32b lookup refusal string is pinned",
    "A33 supersClosureSetB3 matches the legacy set",
    "A33b closure set is pinned",
    "A34 supersClosureSetB3 matches the legacy leaf",
    "A35 heapMatchesB3 equals the legacy matrix",
    "A37 spliceStackB3 agrees on middle drops",
    "A38 spliceStackB3 agrees on empty and full keeps",
    "A39 lookupTB3 agrees in range",
    "A40 lookupTB3 agrees out of range",
    "A40b lookup refusal string is pinned",
    "A41 supersClosureSetB3 matches the legacy set",
    "A41b closure set is pinned",
    "A41c closure agrees on a 2-cycle (self reachable)",
    "A42 supersClosureSetB3 matches the legacy leaf",
    "A43 heapMatchesB3 equals the legacy matrix",
    "A44 dupSectionsB3 accepts fresh ids",
    "A45 dupSectionsB3 exempts custom section 0",
    "A46 dupSectionsB3 refuses duplicates",
    "A47 concatSegsB3 agrees with concat",
    "A48 corrupt bytes fail closed",
    "A49 truncated magic fails closed",
    "A50 meanDoubleB3 agrees on empty",
    "A51 meanDoubleB3 agrees on samples",
    "A52 meanDoubleB3 agrees on 10000 blocks",
    "A53 parseLiveStdoutB3 agrees on unix lines",
    "A54 parseLiveStdoutB3 agrees on CRLF",
    "A55 parseLiveStdoutB3 agrees on short input",
    "A56 parseLiveStdoutB3 agrees on garbage",
    "A57 interleavePairsB3 agrees",
    "A58 interleavePairsB3 agrees on 500 pairs",
    "A59 kernelByProgramNameB3 agrees on every kernel",
    "A60 kernelByProgramNameB3 agrees on missing",
    "A61 kernelByProgramNameB3 agrees on empty",
    "A62 cellIdB3 agrees on every cell",
    "A63 cellByLiveNameB3 agrees with the legacy scan",
    "A64 cellByLiveNameB3 agrees on missing",
    "A65 kernelByNameB3 agrees on every kernel",
    "A66 kernelByNameB3 agrees on missing",
    "A67 nofibKernelByNameB3 agrees on every kernel",
    "A68 nofibKernelByNameB3 agrees on missing",
    "A69 programByNameB3 agrees with the linear scan",
    "A70 programByNameB3 agrees on missing",
    "A71 needsLinkB3 agrees on every corpus kernel",
    "P1 bench cell rendering is deterministic",
    "P2 scaled vec table keeps dense first-occurrence order",
    "P3 kernel indexes cover every kernel",
    "P4 every live cell resolves through the B3 index",
    "P5 every live kernel resolves through the B3 index",
    "P6 empty mean stays 0",
    "P7 program index covers the corpus",
    "N1 non-finite means render as 0 in B3 cells",
    "N2 infinite target renders as 0 in B3 live cells",
    "N3 garbage stdout is refused",
    "N4 short stdout is refused",
    "N5 unknown kernel names miss",
    "N6 unknown type lookups refuse with pinned strings",
    "N7 duplicate ids in a pre-seeded set refuse",
)

# INV-QUAL-006: workload, symbol, and value identities that must never
# be ADDED by this slice. Compared as a delta against the fix's
# parent over the owned sources only (the new check/triad carry the
# leg names as data, so they are out of scope here), so pre-existing
# corpus data never fails this gate. (``nofib`` is the corpus module
# name prefix throughout, including in the new B3 index names, so it
# is out of scope here; benchmark VALUE special-casing is what this
# gate pins.)
BANNED_TOKENS = (
    "bernoulli", "bignum", "primes", "queens",
    "spectral", "rfib", "ackermann", "tak:", "collatz",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent, so pre-existing uses (``getArgs``
# in the two ``Main`` drivers) never fail this gate.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getOpt",
    "System.Environment", "setEnv", "getenv",
)


def run(cmd, **kwargs):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=kwargs.pop("timeout", 120), cwd=str(ROOT), **kwargs)


DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)


def ghc_cmd():
    if Path(DEFAULT_GHC).is_file():
        return [DEFAULT_GHC]
    found = shutil.which("ghc")
    if found:
        return [found]
    return ["nix", "develop", "--offline", "-c", "ghc"]


def ensure_dep_includes():
    """Materialize ``native-hs/mstg`` + ``native-hs/jstg`` for sparse worktrees.

    Full checkouts carry these trees; sparse ``wasmgc``-only worktrees
    do not. The blobs are in git either way, so extract them under
    ``.build`` (never committed) and return the extra ``-i`` flags.
    """
    need = ("native-hs/mstg/MstgAst.hs", "native-hs/jstg/MstgCasHasher.hs")
    if all((ROOT / rel).is_file() for rel in need):
        return []
    dest = PROBE_BUILD_DIR / "deps"
    stamp = dest / ".extracted"
    if not stamp.is_file():
        dest.mkdir(parents=True, exist_ok=True)
        archive = subprocess.run(
            ["git", "archive", "HEAD", "native-hs/mstg", "native-hs/jstg"],
            capture_output=True, timeout=300, cwd=str(ROOT),
        )
        assert archive.returncode == 0, "git archive failed:\n" + archive.stderr.decode()
        import io as _io
        import tarfile
        with tarfile.open(fileobj=_io.BytesIO(archive.stdout), mode="r:") as tar:
            tar.extractall(path=str(dest), filter="data")
        stamp.write_text("ok\n")
    return ["-i" + str(dest / "native-hs" / "mstg"),
            "-i" + str(dest / "native-hs" / "jstg")]


def build_flags(extra_includes):
    return (
        ghc_cmd() + ["--make"]
        + STRICT_FLAGS
        + ["-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / "native-hs" / "wasmgc")]
        + list(extra_includes)
    )


def ghc_build(extra_includes, src: Path, out_dir: Path, binary_name: str):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / binary_name
    cmd = (
        build_flags(extra_includes)
        + ["-main-is", "Main", str(src),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = run(cmd, timeout=900)
    return proc, str(binary)


def build_checker(extra_includes):
    return ghc_build(extra_includes, ROOT / B3_CHECK_REL, PROBE_BUILD_DIR, "perf-native-wasmgc-runner-b3-check")


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_WASMGC_RUNNER_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-wasmgc-runner-b3-check"
    if probe.is_file():
        return probe
    return None


def checker_output(binary: str, extra: tuple[str, ...]) -> subprocess.CompletedProcess:
    return run([binary, *extra], timeout=300)


def typecheck_batch(extra_includes, out_name: str, srcs: tuple[str, ...]):
    out_dir = PROBE_BUILD_DIR / out_name
    out_dir.mkdir(parents=True, exist_ok=True)
    cmd = (
        build_flags(extra_includes)
        + ["--make", "-fno-code"]
        + ["-outputdir", str(out_dir)]
        + [str(ROOT / src) for src in srcs]
    )
    return run(cmd, timeout=900)


class TestPerfNativeWasmgcRunnerB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.extra = ensure_dep_includes()
        proc, binary = build_checker(cls.extra)
        assert proc.returncode == 0, (
            "B3 checker must build -Wall -Werror clean:\n"
            + proc.stdout + proc.stderr
        )
        cls.binary = binary
        cls.outputs = [checker_output(binary, mode) for mode in RUN_MODES]
        for mode, out in zip(RUN_MODES, cls.outputs):
            assert out.returncode == 0, (
                f"checker must exit 0 in mode {mode}:\n" + out.stdout + out.stderr
            )

    def test_checker_all_pass_lines(self):
        """Positive (+): every checker leg passes in every RTS mode."""
        for mode, out in zip(RUN_MODES, self.outputs):
            for line in CHECK_PASS_LINES:
                self.assertIn("ok " + line, out.stdout, f"missing ok {line} in mode {mode}")

    def test_checker_no_fail_lines(self):
        """Positive (+): zero FAIL lines in every RTS mode."""
        for mode, out in zip(RUN_MODES, self.outputs):
            self.assertNotIn("FAIL", out.stdout, f"FAIL in mode {mode}")
            self.assertIn("fail=0", out.stdout, f"missing fail=0 in mode {mode}")

    def test_checker_byte_identical_across_modes(self):
        """Positive (+): stdout is byte-identical across runtime modes."""
        first = self.outputs[0].stdout
        for mode, out in zip(RUN_MODES[1:], self.outputs[1:]):
            self.assertEqual(out.stdout, first, f"output drift in mode {mode}")

    def test_checker_deterministic_across_runs(self):
        """Positive (+): a fresh run repeats the exact output."""
        again = checker_output(self.binary, RUN_MODES[0])
        self.assertEqual(again.returncode, 0)
        self.assertEqual(again.stdout, self.outputs[0].stdout)

    def test_pins_present(self):
        """Regression: B3 pins are present post-fix."""
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text()
            self.assertIn(token, text, f"missing pin {token!r} in {rel}")

    def test_pins_absent_at_parent(self):
        """Regression: the B3 pins were absent before this slice."""
        for rel, token in REGRESSION_TOKENS:
            if "PerfNativeWasmgcRunnerB3Check" in rel or "triad" in rel:
                continue
            parent = run(["git", "show", f"HEAD:{rel}"])
            self.assertEqual(parent.returncode, 0, f"cannot show parent of {rel}")
            self.assertNotIn(token, parent.stdout, f"pin {token!r} predates slice in {rel}")

    def test_no_benchmark_special_casing(self):
        """Negative (-): no workload/symbol/value special-casing.

        Compared as a delta against the fix's parent over the owned
        sources only, so pre-existing corpus data never fails this
        gate.
        """
        for token in BANNED_TOKENS:
            now = sum((ROOT / rel).read_text().count(token) for rel in OWNED_REL)
            parent = 0
            for rel in OWNED_REL:
                proc = run(["git", "show", f"HEAD:{rel}"])
                if proc.returncode == 0:
                    parent += proc.stdout.count(token)
            self.assertLessEqual(now, parent, f"new special-casing {token!r}: {parent} -> {now}")

    def test_no_new_toggle_mechanisms(self):
        """Negative (-): no new flags, env toggles, or CLI mechanisms."""
        for token in MECHANISM_TOKENS:
            now = sum((ROOT / rel).read_text().count(token) for rel in OWNED_REL)
            parent = 0
            for rel in OWNED_REL:
                proc = run(["git", "show", f"HEAD:{rel}"])
                if proc.returncode == 0:
                    parent += proc.stdout.count(token)
            self.assertLessEqual(now, parent, f"new mechanism {token!r}: {parent} -> {now}")

    def test_no_new_cli_flags(self):
        """Negative (-): the slice adds no `--` flags or `-D` defines."""
        proc = run(["git", "diff", "--unified=0", "--", *OWNED_REL])
        self.assertEqual(proc.returncode, 0)
        for line in proc.stdout.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            body = line[1:]
            if "Note [B3" in body:
                continue
            self.assertNotRegex(body, r"--\[a-z\]", f"new flag in: {body}")
            self.assertNotIn(" -D", body, f"new define in: {body}")

    def test_owned_modules_typecheck(self):
        """Regression: every owned module typechecks warning-clean."""
        batches = (
            ("typecheck-t1", (
                "native-hs/wasmgc/WasmGcLiveJson.hs",
                "native-hs/wasmgc/WasmGcArraySimd.hs",
                "native-hs/wasmgc/WasmGcLiveWasiEmitter.hs",
            )),
            ("typecheck-t2", (
                "native-hs/wasmgc/WasmGcPhase2Sim.hs",
                "native-hs/wasmgc/WasmGcSimOracle.hs",
            )),
            ("typecheck-t3", (
                "native-hs/wasmgc/WasmGcBenchCorpus.hs",
                "native-hs/wasmgc/WasmGcLiveBenchCorpus.hs",
                "native-hs/wasmgc/WasmGcLiveNofibCorpus.hs",
                "native-hs/wasmgc/WasmGcPrograms.hs",
                "native-hs/wasmgc/WasmGcLiveRunner.hs",
                "native-hs/wasmgc/WasmGcBenchRun.hs",
            )),
            ("typecheck-t4", ("native-hs/wasmgc/WasmGcBenchMain.hs",)),
            ("typecheck-t5", ("native-hs/wasmgc/WasmGcLiveMain.hs",)),
        )
        for out_name, srcs in batches:
            proc = typecheck_batch(self.extra, out_name, srcs)
            self.assertEqual(proc.returncode, 0,
                             f"{out_name} failed:\n" + proc.stdout + proc.stderr)

    def test_no_untouched_file_diffs(self):
        """Scope hygiene: only owned files plus the two new files differ."""
        proc = run(["git", "status", "--porcelain", "--untracked-files=no",
                    "--", "jvm", "native-hs", "scripts", "tests"])
        self.assertEqual(proc.returncode, 0)
        for line in proc.stdout.splitlines():
            parts = line.split()
            self.assertTrue(len(parts) >= 2, f"unparsable status line: {line!r}")
            self.assertIn(parts[1], ALLOWED_MODIFIED, f"unexpected diff: {line!r}")
        proc_all = run(["git", "status", "--porcelain",
                        "--", B3_CHECK_REL, TRIAD_REL])
        self.assertEqual(proc_all.returncode, 0)
        for line in proc_all.stdout.splitlines():
            parts = line.split()
            if len(parts) >= 2:
                self.assertIn(parts[1], ALLOWED_NEW, f"unexpected file: {line!r}")


if __name__ == "__main__":
    unittest.main()


