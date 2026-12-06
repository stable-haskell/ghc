from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native WasmGC perf remainder slice (rem-b3).

Optimizes the remaining untouched hot paths over the nine owned
``native-hs/wasmgc/`` corpus, sim, runner and emitter modules from
quadratic ``(++)``/``filter``+``lines`` double passes, linear scans
and ``length``/(``!!``) probes to single-pass ``ShowS``/``BB.Builder``
framers, strict ``Map``/``Set`` probes and one-traversal stack splices
(see Note [B3 WasmGC Runner Perf] in ``WasmGcLiveJson``;
INV-QUAL-006: zero new flags, zero benchmark/symbol special-casing):

* ``WasmGcLiveRunner``: every shipping call site routes through its B3
  twin (``requireKernel``/``cellKernel``/``nofibKernelOf`` probe
  ``kernelByProgramNameB3``, ``mustParse`` scans via
  ``parseLiveStdoutB3``, campaign means fold via ``meanDoubleB3``,
  ``runBenchCampaign`` interleaves via ``interleavePairsB3``, the
  constant-stack probe resolves its cell via ``cellByLiveNameB3``,
  both first-line reads scan via the new ``firstLineOfB3``).
* ``WasmGcPhase2Sim``: subtype probes route through ``lookupTB3``,
  casts/struct guards match through
  ``heapMatchesB3``/``supersClosureSetB3``, finishes drain through the
  new single-pass ``takeTopB3``, block exits splice through the new
  ``truncateStackB3``.
* ``WasmGcLiveWasiEmitter``: the new ``stdModB3`` frames a whole
  standard module through ``assembleB3``, and the ``assembleB3`` code
  section renders each body through one ``BB.Builder`` (no ``(++)``).

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the fix's
  parent (``git show``), plus the byte-identical agreement legs
  (``R1``-``E7``) which fail pre-fix (B3 twins missing) and pass here,
  including the scaled 200KB/8000-block/2000-pair/5000-deep/3000-deep
  single-pass legs.
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and is fully green (``fail=0``) in
  every run mode with byte-deterministic output across repeated runs.
* negative (-): garbage/short stdout is refused, empty input misses,
  unknown kernels/types miss with pinned refusals, underflows fail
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
    "native-hs/wasmgc/WasmGcBenchCorpus.hs",
    "native-hs/wasmgc/WasmGcBenchRun.hs",
    "native-hs/wasmgc/WasmGcLiveBenchCorpus.hs",
    "native-hs/wasmgc/WasmGcLiveJson.hs",
    "native-hs/wasmgc/WasmGcLiveNofibCorpus.hs",
    "native-hs/wasmgc/WasmGcLiveRunner.hs",
    "native-hs/wasmgc/WasmGcLiveWasiEmitter.hs",
    "native-hs/wasmgc/WasmGcPhase2Sim.hs",
    "native-hs/wasmgc/WasmGcPrograms.hs",
)
B3_CHECK_REL = "native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_wasmgc_rem_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_MODIFIED = frozenset(OWNED_REL)
ALLOWED_NEW = frozenset((B3_CHECK_REL, TRIAD_REL))

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-wasmgc-rem-b3-probe"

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
# the fix's parent by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/wasmgc/WasmGcLiveRunner.hs", "firstLineOfB3"),
    ("native-hs/wasmgc/WasmGcPhase2Sim.hs", "takeTopB3"),
    ("native-hs/wasmgc/WasmGcPhase2Sim.hs", "truncateStackB3"),
    ("native-hs/wasmgc/WasmGcLiveWasiEmitter.hs", "stdModB3"),
    ("native-hs/wasmgc/WasmGcLiveWasiEmitter.hs", "codeB3"),
    ("native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs",
     "R16 cellKernel equals the legacy scan on every cell"),
    ("native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs",
     "S5 truncateStackB3 agrees on a middle drop"),
    ("native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs",
     "E1 stdModB3 agrees on arity 1 without table"),
    ("native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs",
     "B3CHECK pass="),
)

# Every leg the Haskell checker must print (``ok `` prefix asserted
# by the test; the full leg names below).
CHECK_PASS_LINES = (
    "R1 firstLineOfB3 agrees on unix lines",
    "R2 firstLineOfB3 agrees on CRLF",
    "R3 firstLineOfB3 agrees without trailing newline",
    "R4 firstLineOfB3 misses on empty input",
    "R5 firstLineOfB3 agrees on a leading newline",
    "R6 firstLineOfB3 agrees on a 200KB single-line blob",
    "R7 parseLiveStdoutB3 agrees on unix and CRLF samples",
    "R8 parseLiveStdoutB3 refuses short input",
    "R9 parseLiveStdoutB3 refuses garbage times",
    "R10 meanDoubleB3 agrees on samples and empty",
    "R11 meanDoubleB3 agrees on 8000 blocks",
    "R12 interleavePairsB3 agrees on three pairs",
    "R13 interleavePairsB3 agrees on 2000 pairs",
    "R14 kernelByProgramNameB3 agrees on every kernel",
    "R15 kernelByProgramNameB3 misses unknown and empty",
    "R16 cellKernel equals the legacy scan on every cell",
    "R17 nofibKernelOf equals the legacy scan on every kernel",
    "R18 cellByLiveNameB3 misses unknown",
    "S1 takeTopB3 agrees on an exact take",
    "S2 takeTopB3 agrees on an empty take",
    "S3 takeTopB3 refuses underflow with the pinned string",
    "S4 takeTopB3 agrees on a 5000-deep stack",
    "S5 truncateStackB3 agrees on a middle drop",
    "S6 truncateStackB3 agrees on empty and full keeps",
    "S7 truncateStackB3 refuses underflow with the pinned string",
    "S8 heapMatchesB3 equals the legacy matrix",
    "S9 supersClosureSetB3 matches legacy on a diamond and a 3000-deep chain",
    "S9b closure set is pinned",
    "S10 lookupTB3 agrees in range",
    "S10b lookup refusal string is pinned",
    "E1 stdModB3 agrees on arity 1 without table",
    "E2 stdModB3 agrees on arity 2 with entry params",
    "E3 stdModB3 agrees with table and helpers",
    "E4 stdModB3 agrees on an empty kernel body",
    "E5 whole-module framing agrees on 200 functions",
    "E6 every live kernel starts with the wasm magic prefix",
    "E7 both tail-sum kernels carry return_call",
)

# Scaled single-pass legs: each exercises a large input through both
# the legacy and B3 paths, so completion plus agreement proves the
# hot path stays linear (no quadratic blowup within the run bound).
SCALED_LINES = (
    "R6 firstLineOfB3 agrees on a 200KB single-line blob",
    "R11 meanDoubleB3 agrees on 8000 blocks",
    "R13 interleavePairsB3 agrees on 2000 pairs",
    "S4 takeTopB3 agrees on a 5000-deep stack",
    "S9 supersClosureSetB3 matches legacy on a diamond and a 3000-deep chain",
    "E5 whole-module framing agrees on 200 functions",
)

# INV-QUAL-006: workload, symbol, and value identities that must never
# be ADDED by this slice. Compared as a delta against the fix's
# parent over the owned sources only (the new check/triad carry the
# leg names as data, so they are out of scope here), so pre-existing
# corpus data never fails this gate.
BANNED_TOKENS = (
    "bernoulli", "bignum", "primes", "queens",
    "spectral", "rfib", "ackermann", "tak:", "collatz",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent, so pre-existing uses never fail.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getOpt",
    "System.Environment", "setEnv", "getenv",
)


def run(cmd, **kwargs):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=kwargs.pop("timeout", 120), cwd=str(ROOT), **kwargs)


TASK_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
ORACLE_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)


def ghc_cmd():
    env = os.environ.get("GHC")
    if env and Path(env).is_file():
        return [env]
    if Path(TASK_GHC).is_file():
        return [TASK_GHC]
    found = shutil.which("ghc")
    if found:
        return [found]
    if Path(ORACLE_GHC).is_file():
        return [ORACLE_GHC]
    raise unittest.SkipTest("no pinned GHC available (GHC env, task GHC, PATH ghc, oracle ghc)")


def ensure_dep_includes():
    """Return ``-i`` flags for ``native-hs/mstg`` + ``native-hs/jstg``.

    Full checkouts carry these trees in place; sparse ``wasmgc``-only
    worktrees do not. The blobs are in git either way, so extract them
    under ``.build`` (never committed) when absent. Either way the
    caller needs the explicit ``-i`` flags, since the build only adds
    ``-i native-hs/wasmgc`` by default.
    """
    need = ("native-hs/mstg/MstgAst.hs", "native-hs/jstg/MstgCasHasher.hs")
    if all((ROOT / rel).is_file() for rel in need):
        return ["-i" + str(ROOT / "native-hs" / "mstg"),
                "-i" + str(ROOT / "native-hs" / "jstg")]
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
    return ghc_build(extra_includes, ROOT / B3_CHECK_REL, PROBE_BUILD_DIR, "perf-native-wasmgc-rem-b3-check")


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_WASMGC_REM_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-wasmgc-rem-b3-check"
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


class TestPerfNativeWasmgcRemB3Triad(unittest.TestCase):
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
        """Parity: stdout is byte-identical across runtime modes."""
        first = self.outputs[0].stdout
        for mode, out in zip(RUN_MODES[1:], self.outputs[1:]):
            self.assertEqual(out.stdout, first, f"output drift in mode {mode}")

    def test_checker_deterministic_across_runs(self):
        """Positive (+): a fresh run repeats the exact output."""
        again = checker_output(self.binary, RUN_MODES[0])
        self.assertEqual(again.returncode, 0)
        self.assertEqual(again.stdout, self.outputs[0].stdout)

    def test_scaled_legs_present(self):
        """O(N) scaling: every scaled single-pass leg passes."""
        for mode, out in zip(RUN_MODES, self.outputs):
            for line in SCALED_LINES:
                self.assertIn("ok " + line, out.stdout, f"missing scaled leg {line} in mode {mode}")

    def test_pins_present(self):
        """Regression: B3 pins are present post-fix."""
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text()
            self.assertIn(token, text, f"missing pin {token!r} in {rel}")

    def test_pins_absent_at_parent(self):
        """Regression: the B3 pins were absent before this slice."""
        for rel, token in REGRESSION_TOKENS:
            if rel in (B3_CHECK_REL, TRIAD_REL):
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
                "native-hs/wasmgc/WasmGcLiveBenchCorpus.hs",
                "native-hs/wasmgc/WasmGcLiveNofibCorpus.hs",
            )),
            ("typecheck-t2", (
                "native-hs/wasmgc/WasmGcLiveWasiEmitter.hs",
            )),
            ("typecheck-t3", (
                "native-hs/wasmgc/WasmGcLiveRunner.hs",
            )),
            ("typecheck-t4", (
                "native-hs/wasmgc/WasmGcBenchCorpus.hs",
                "native-hs/wasmgc/WasmGcPrograms.hs",
                "native-hs/wasmgc/WasmGcBenchRun.hs",
            )),
            ("typecheck-t5", (
                "native-hs/wasmgc/WasmGcPhase2Sim.hs",
            )),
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
