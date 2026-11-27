# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend Slice 12: wasmgc live execution + 7-benchmark matrix.

End-to-end proof that ``scripts/run_canonical_multibackend.py`` drives
live ``wasmgc`` worker-entry execution (``MstgToWasmGc.hs`` /
``canonical-multibackend-compile --target wasmgc``) with 2-seed canary
validation, failing closed cleanly (``runtime-unavailable`` vs
``emit-target`` vs ``ok``) without synthesizing fake timing ratios,
alongside the expanded CLR/LLVM comparison matrix over the canonical
``benchmarks/suite`` ``.hs`` programs ``fib``/``tak``/``rfib``/
``collatz``/``higher-order-pap``/``primes``/``thunk-sieve``.

Slot 12 wires what earlier slices left open: every prior ``wasmgc``
leg stopped at emission (or at an honest ``emit-target`` gap) because
the runner spoke harness argv/stdout to worker-entry modules and
defaulted every compile to ``--entry main``. Two root-caused gaps in
the old runner path close here (both general, zero benchmark-name
special-casing):

* Entry plumbing: the runner never passed ``--entry``, so every
  ``wasmgc`` compile linked ``main`` and refused at ``emit-target``
  (the full lifted harness IO surface in value position). Entries are
  now data-driven per benchmark (``bench.json`` ``target_entries``,
  default ``main``); ``fib``/``tak``/``rfib`` link ``$wfib``/``$wtak``/
  ``$wrfib`` and emit verified ``.wasm``.
* Execution model: the old ``wasmtime run <artifact> -- <argv>`` form
  addresses WASI commands, but canonical worker images export a pure
  ``main`` function and take no argv. The runner now resolves a host
  executor (``wasmtime`` preferred, else ``node`` for import-free
  modules) and invokes the export on bounded inputs derived from both
  canary seeds. Invocation outputs must be decimal and distinct across
  seeds (the INV-TEST-004 anti-prebaking rule, adapted); anything else
  -- missing executor (``runtime-unavailable``), unparseable export,
  non-decimal or constant output -- closes honestly with no timing
  and no ratio. Raw canary seeds reach ~2^31 and would hang
  naive-exponential workers, so invocation inputs stay in ``[2, 16]``
  (see Note [WasmGC worker-entry live legs] in the runner).

``collatz``/``primes`` keep honest ``wasmgc`` gaps (no worker survives
``-O2`` STG: the kernels dissolve into the prepared closures, so no
small entry links); ``higher-order-pap`` (``applyPAP``) and
``thunk-sieve`` (``main_sieve``) refuse at ``emit-target`` with
``refuse-wasmgc`` (lifted entry representations), pinned below by
direct compiler probes. The 7-benchmark CLR/LLVM matrix records the
honest per-cell outcome: LLVM pairs ``fib``/``tak``/``rfib``/
``collatz``/``higher-order-pap`` live (new: ``fib``/``tak``/``rfib``)
and ``primes`` (new: the in-progress backend tail-call work holds
O(1) native stack where Slot 10 saw a SIGSEGV); ``thunk-sieve``
compiles but its result mismatches the oracle (``0`` versus
``1223097`` on seed ``104731``) -- a wrong-code signal that arrived
with the same uncommitted backend change, pinned here as an honest
``stdout-mismatch`` (no pairing, no ratio) and owned by that lane,
not repaired in this slice. CLR emits all seven verified images
while execution honestly needs the absent ``dotnet`` host tool.

Test triad (INV-QUAL-007) for the Slot 12 defects:

* Regression: on the pre-fix tree the runner built a harness-style
  ``wasmtime`` command with no ``--entry`` support, so every
  ``wasmgc`` leg below closed as an ``emit-target`` gap (or crashed
  on the dead command); the source-contract legs (``--node``,
  ``runtime-unavailable``/``wasm-invoke-ok`` statuses, verdict
  mapping, ``target_entries`` plumbing, pinned ``bench.json`` entries)
  fail there and pass here. The ``--target llvm-pb``/``clr`` JSON
  schemas are pinned against future drift.
* Positive (+): ``fib``/``tak``/``rfib`` emit ``.wasm`` through the
  runner's own ``run_cell`` path with structural validation
  (``WasmGcVerifier``-equivalent section checks plus host
  ``wasm-tools``/``wasmtime`` when present, ``node`` always);
  ``wasm_main_signature`` agrees with independent ``node`` reflection
  on every image; all three invoke live under ``node`` with 2-seed
  native parity (each native per-iteration result equals the worker
  invoked on the source-documented input for that runtime seed, on
  both canary seeds); the LLVM matrix pairs six (``thunk-sieve``
  mismatches honestly under the uncommitted backend change) and the
  CLR matrix emits seven.
* Negative (-): SHA-256 mismatch refuses pairing; single-seed,
  seed-tampered and constant (prebaked) canaries fail closed; no
  hand-coded kernel marker appears on the canonical product path;
  missing executors close as ``runtime-unavailable`` (no ratio, no
  timing); tampered/truncated ``.wasm`` never verifies or invokes
  clean; unknown statuses map to ``compile_error``.
"""

from __future__ import annotations

import hashlib
import json
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUNNER = ROOT / "scripts" / "run_canonical_multibackend.py"
WASM_BACKEND = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
DRIVER = ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs"
LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"

# (tier, benchmark, wasmgc entry): every canonical program with a live
# wasmgc worker entry. The entries are GHC worker/wrapper spellings
# pinned by the emission legs (a rename fails closed at stage=link,
# which lists the available top-level vocabulary); they are recorded
# data-driven in each bench.json ``target_entries`` map, never in the
# runner. collatz/primes/higher-order-pap/thunk-sieve have no linkable
# worker entry (honest gaps, pinned below).
WASM_LIVE_CASES: tuple[tuple[str, str, str], ...] = (
    ("tier1", "fib", "$wfib"),
    ("tier1", "tak", "$wtak"),
    ("tier2", "rfib", "$wrfib"),
)

# (tier, benchmark): wasmgc legs that honestly refuse. collatz/primes
# dissolve their kernels into the prepared closures (no worker links);
# higher-order-pap/thunk-sieve keep lifted entries the backend refuses.
WASM_GAP_CASES: tuple[tuple[str, str], ...] = (
    ("tier1", "collatz"),
    ("tier2", "primes"),
    ("tier1", "higher-order-pap"),
    ("tier1", "thunk-sieve"),
)

# Expanded comparison matrix: (tier, benchmark, parameters) exactly as
# the canonical bench.json files declare (cross-checked live below).
MATRIX_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "fib", {"n": 26}),
    ("tier1", "tak", {"x": 18, "y": 12, "z": 6}),
    ("tier2", "rfib", {"n": 100000}),
    ("tier1", "collatz", {"starts": 10000}),
    ("tier1", "higher-order-pap", {"items": 50000}),
    ("tier2", "primes", {"count": 2000}),
    ("tier1", "thunk-sieve", {"primes": 600}),
)

# Expected llvm-pb outcome per benchmark (S12 matrix pins).
LLVM_PAIRED = ("fib", "tak", "rfib", "collatz", "higher-order-pap")

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def ghc_libdir(ghc: str) -> str | None:
    try:
        proc = run_capture([ghc, "--print-libdir"], 60)
        return (proc.stdout or b"").decode("utf-8", "replace").strip().splitlines()[0]
    except (subprocess.TimeoutExpired, IndexError, OSError):
        return None


def make_args(**over: object) -> object:
    """An argparse-like namespace matching what ``main()`` threads into
    ``run_cell`` (only the attributes ``_run_cell_inner`` reads)."""
    import argparse

    ns = argparse.Namespace(
        suite=str(SUITE_DIR),
        harness_dir=str(HARNESS_DIR),
        compiler=str(COMPILER),
        ghc=which("ghc") or "ghc",
        dotnet=which("dotnet") or "dotnet",
        wasmtime=which("wasmtime") or "wasmtime",
        node=which("node") or "node",
        clang=which("clang") or "clang",
        out="/dev/null",
        tiers="tier1",
        targets="llvm-pb",
        iterations=1,
        warmup=1,
        seed=1,
        timeout=RUN_TIMEOUT,
        keep_work=False,
        libdir=None,
    )
    for key, value in over.items():
        setattr(ns, key, value)
    return ns


def seed_for(base: int, i: int) -> int:
    """Replica of BenchmarkHarness.seedFor (deterministic schedule)."""
    return 1 + ((base + 104729 * i) % 2147483646)


def parse_native_results(stdout: bytes) -> dict[int, int]:
    """Parse harness ``SEED RESULT`` lines into ``{seed: result}``."""
    out: dict[int, int] = {}
    for line in stdout.decode("utf-8", "replace").splitlines():
        match = re.fullmatch(r"(-?\d+) (-?\d+)", line.strip())
        if match:
            out[int(match.group(1))] = int(match.group(2))
    return out


def compile_target(compiler: str, target: str, source: Path,
                   work: Path, artifact: Path,
                   entry: str | None = None) -> subprocess.CompletedProcess:
    cmd = [compiler, "--target", target,
           "--source", str(source),
           "--harness-dir", str(HARNESS_DIR),
           "--out", str(artifact),
           "--workdir", str(work / "target-work")]
    if entry is not None:
        cmd += ["--entry", entry]
    libdir = ghc_libdir(which("ghc") or "ghc")
    if libdir:
        cmd += ["--libdir", libdir]
    return run_capture(cmd, COMPILE_TIMEOUT)


def split_sections(image: bytes) -> list[tuple[int, bytes]]:
    """Split a Wasm image into (section-id, payload) pairs (test-local
    structural oracle, independent of the runner's parser)."""
    if image[:4] != b"\x00asm":
        raise ValueError("missing \\0asm magic")
    if image[4:8] != b"\x01\x00\x00\x00":
        raise ValueError("unsupported Wasm version")
    sections: list[tuple[int, bytes]] = []
    pos = 8
    while pos < len(image):
        section_id = image[pos]
        pos += 1
        if section_id > 12:
            raise ValueError(f"unknown section id: {section_id}")
        result, shift = 0, 0
        while True:
            if pos >= len(image):
                raise ValueError("truncated LEB128")
            byte = image[pos]
            pos += 1
            result |= (byte & 0x7F) << shift
            if not byte & 0x80:
                break
            shift += 7
        payload = image[pos:pos + result]
        if len(payload) != result:
            raise ValueError("truncated section payload")
        sections.append((section_id, payload))
        pos += result
    if pos != len(image):
        raise ValueError("trailing bytes after sections")
    return sections


def reflect_with_node(node_bin: str, artifact: Path,
                      work: Path) -> tuple[int, int]:
    """Independent oracle: node WebAssembly reflection reports
    (import-count, exported-main arity)."""
    probe = work / "reflect_main.mjs"
    probe.write_text(
        "import { readFileSync } from 'node:fs';\n"
        "const bytes = readFileSync(process.argv[2]);\n"
        "const mod = new WebAssembly.Module(bytes);\n"
        "const inst = new WebAssembly.Instance(mod, {});\n"
        "const fn = inst.exports.main;\n"
        "if (typeof fn !== 'function') { process.exit(3); }\n"
        "process.stdout.write("
        "WebAssembly.Module.imports(mod).length + ' ' + fn.length + '\\n');\n",
        encoding="utf-8")
    proc = run_capture([node_bin, str(probe), str(artifact)], 120)
    if proc.returncode != 0:
        raise AssertionError(
            "node reflection failed: "
            + (proc.stderr or b"").decode("utf-8", "replace")[:500])
    parts = (proc.stdout or b"").decode("utf-8", "replace").strip().split()
    return (int(parts[0]), int(parts[1]))


def invoke_worker(args: object, artifact: Path,
                  inputs: list[int], work: Path) -> str:
    """Invoke the exported main through the runner's own executor path."""
    executor = cmb.resolve_wasm_executor(args)  # type: ignore[arg-type]
    if executor is None:
        raise AssertionError("no wasmgc executor installed")
    rc, out, err, _ = cmb.invoke_wasm_entry(
        executor, artifact, inputs, work, RUN_TIMEOUT)
    if rc != 0:
        raise AssertionError(
            "worker invocation failed: "
            + (err or b"").decode("utf-8", "replace")[:500])
    return (out or b"").decode("utf-8", "replace").strip()


def build_native_oracle(ghc: str, source: Path, work: Path) -> Path:
    objdir = work / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    exe = work / "native-exe"
    proc = run_capture(
        [ghc, "-O2", str(source),
         "-i" + str(HARNESS_DIR),
         "-i" + str(source.parent),
         "-odir", str(objdir), "-hidir", str(objdir),
         "-o", str(exe)],
        COMPILE_TIMEOUT)
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            "pinned ghc -O2 failed: "
            + (proc.stderr or b"").decode("utf-8", "replace")[:1000])
    return exe


class SliceContractTests(unittest.TestCase):
    """Regression (source contract): the Slot 12 runner wiring exists.

    Fails on the pre-fix tree, whose runner built a harness-style
    ``wasmtime run <artifact> -- <argv>`` command (unusable for worker
    entries), accepted no ``--entry`` and no ``--node``, and knew only
    the ``paired``/``unsupported``/``compile_error`` vocabulary with no
    data-driven ``target_entries``.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_runner_wasm_wiring(self) -> None:
        src = self._read(RUNNER)
        for symbol in ("--node", "STATUS_RUNTIME_UNAVAILABLE",
                       "STATUS_WASM_INVOKE_OK", "runtime-unavailable",
                       "wasm-invoke-ok", "target_entries",
                       "resolve_wasm_executor", "wasm_main_signature",
                       "finish_wasmgc_cell", "wasm_invoke_inputs",
                       "Note [WasmGC worker-entry live legs]"):
            self.assertIn(symbol, src,
                          msg=f"missing Slot 12 runner wiring: {symbol}")

    def test_runner_verdict_mapping(self) -> None:
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_WASM_INVOKE_OK),
                         cmb.VERDICT_OK)
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_RUNTIME_UNAVAILABLE),
                         cmb.VERDICT_COMPILE_ERROR)

    def test_cells_carry_target_entries(self) -> None:
        cells = {c["benchmark"]: c
                 for c in cmb.load_cells(SUITE_DIR, ["tier1", "tier2"])}
        for tier, bench, entry in WASM_LIVE_CASES:
            self.assertEqual(cells[bench].get("target_entries", {}).get(
                "wasmgc"), entry,
                msg=f"bench.json target_entries missing for {bench}")
        # Gap legs take the default harness main (no entry override).
        for tier, bench in WASM_GAP_CASES:
            self.assertEqual(cells[bench].get("target_entries", {}), {},
                             msg=f"unexpected entry override for {bench}")

    def test_bench_params_match_matrix(self) -> None:
        """The matrix below runs the canonical suite parameters: any
        drift between the table and ``bench.json`` fails loudly instead
        of silently running stale inputs."""
        specs = {}
        for tier in ("tier1", "tier2"):
            for bench_json in (SUITE_DIR / tier).glob("*/bench.json"):
                spec = json.loads(bench_json.read_text(encoding="utf-8"))
                specs[spec["id"]] = spec.get("parameters", {})
        for tier, bench, params in MATRIX_CASES:
            self.assertEqual(dict(params), dict(specs[bench]),
                             msg=f"matrix params drifted from bench.json "
                             f"for {bench}")

    def test_no_benchmark_name_special_casing(self) -> None:
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'mandelbrot|fannuch|spectral|digits-of|wheel-sieve)"')
        for path in (RUNNER, WASM_BACKEND, DRIVER):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


class WasmEmissionTests(unittest.TestCase):
    """Positive (+): canonical programs emit .wasm via the runner path.

    Each leg compiles the exact same canonical bytes through
    ``GHC -> StgToMstg -> MstgLint -> MstgOpt -> wasmgc`` using the
    runner's own ``run_cell`` (entry from ``bench.json``), then checks
    the image structurally and against host validators. Failing-first
    history: on the pre-fix tree every leg below refused at
    ``emit-target`` (no ``--entry`` reached the compiler).
    """

    def emit(self, tier: str, bench: str, work: Path) -> tuple[Path, dict]:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        cells = {c["benchmark"]: c
                 for c in cmb.load_cells(SUITE_DIR, [tier])}
        cell = cells[bench]
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("emission leg needs ghc for the native check")
        assert ghc is not None
        args = make_args(ghc=ghc, libdir=ghc_libdir(ghc))
        record = cmb.run_cell(cell, "wasmgc", args,  # type: ignore[arg-type]
                              HARNESS_DIR, SUITE_DIR, work)
        self.assertEqual(record.get("status"), cmb.STATUS_WASM_INVOKE_OK,
                         msg=f"{bench} did not reach wasm-invoke-ok: "
                         f"{record.get('status')}: {record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_OK)
        self.assertTrue(record.get("seeded_canary_passed"),
                        msg=f"canary failed: "
                        f"{record.get('seeded_canary_note')}")
        self.assertNotIn("ratio_target_over_native", record,
                         msg="worker-entry legs must never pair a ratio")
        artifact = work / cell["tier"] / bench / "default" / "wasmgc" / "target.wasm"
        self.assertTrue(artifact.is_file(),
                        msg=f"missing emitted artifact: {artifact}")
        return artifact, record

    def check_image(self, bench: str, artifact: Path,
                    work: Path) -> bytes:
        image = artifact.read_bytes()
        self.assertGreater(len(image), 0, msg="emitted empty artifact")
        sections = split_sections(image)
        by_id = {sid for (sid, _) in sections}
        # A linked worker module always carries types, functions, an
        # export and code.
        for required in (1, 3, 7, 10):
            self.assertIn(required, by_id,
                          msg=f"missing section {required} in {bench}")
        self.assertNotIn(2, by_id,
                         msg="worker modules take no imports")
        sig = cmb.wasm_main_signature(image)
        self.assertIsNotNone(sig, msg="runner parser must resolve main")
        assert sig is not None
        arity, params = sig
        self.assertTrue(all(p == "i64" for p in params),
                        msg=f"non-i64 worker params: {params}")
        # Independent oracle: node WebAssembly reflection agrees with
        # the runner's parser on imports and arity (INV-TEST-002: two
        # routes, one fact).
        node = which("node")
        self.assertIsNotNone(node, msg="node is required on this host")
        assert node is not None
        imports, reflected = reflect_with_node(node, artifact, work)
        self.assertEqual(imports, 0)
        self.assertEqual(reflected, arity,
                         msg=f"parser/node arity disagree for {bench}: "
                         f"{arity} vs {reflected}")
        return image

    def check_external_validators(self, bench: str,
                                  artifact: Path) -> None:
        versions = {
            "wasmtime": which("wasmtime"),
            "wasm-tools": which("wasm-tools"),
        }
        for tool, state in sorted(versions.items()):
            print(f"s12 {tool}: {state or 'unavailable'}")
        if versions["wasmtime"] is not None:
            with tempfile.TemporaryDirectory(
                    prefix="canon-s12-wasmtime-") as tmp:
                compiled = Path(tmp) / f"{bench}.cwasm"
                proc = run_capture(
                    [versions["wasmtime"], "compile", str(artifact),
                     "-o", str(compiled)], RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="wasmtime compile rejected emission: "
                                 + (proc.stderr or b"").decode(
                                     "utf-8", "replace")[:1000])
                self.assertTrue(compiled.is_file())
        if versions["wasm-tools"] is not None:
            proc = run_capture(
                [versions["wasm-tools"], "validate", str(artifact)],
                RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="wasm-tools validate rejected emission: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:1000])

    def run_case(self, tier: str, bench: str) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s12-wasm-") as tmp:
            work = Path(tmp)
            artifact, _ = self.emit(tier, bench, work)
            self.check_image(bench, artifact, work)
            self.check_external_validators(bench, artifact)

    def test_fib_emits_and_invokes(self) -> None:
        self.run_case("tier1", "fib")

    def test_tak_emits_and_invokes(self) -> None:
        self.run_case("tier1", "tak")

    def test_rfib_emits_and_invokes(self) -> None:
        self.run_case("tier2", "rfib")


class WasmLiveParityTests(unittest.TestCase):
    """Positive (+): 2-seed live native parity where runtime is present.

    For each runtime seed the pinned native oracle prints a ``SEED
    RESULT`` line; invoking the linked worker on the source-documented
    input for that seed (``prepare`` in each ``Main.hs``) must return
    exactly the oracle's result, on both canary seeds. Worker and
    oracle compile the exact same canonical bytes (SHA-256 checked);
    no ratio is recorded anywhere (worker results versus harness
    stdout are incomparable programs).
    """

    # Source-documented input mappings (each Main.hs ``prepare``):
    # fib: fib (n + seed mod 2); tak: tak (x+o) (y+o) (z+o);
    # rfib: rfib 0 1 (n + seed mod 2), o = seed mod 2.
    INPUTS = {
        "fib": lambda p, s: [p["n"] + s % 2],
        "tak": lambda p, s: [p["x"] + s % 2,
                             p["y"] + s % 2,
                             p["z"] + s % 2],
        "rfib": lambda p, s: [0, 1, p["n"] + s % 2],
    }

    def live_parity(self, tier: str, bench: str, entry: str) -> None:
        ghc = which("ghc")
        node = which("node")
        if ghc is None or node is None:
            self.skipTest("parity leg needs ghc and node on PATH")
        assert ghc is not None and node is not None
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file())
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            source.read_bytes()).hexdigest(), src_hash)
        specs = {c["benchmark"]: c
                 for c in cmb.load_cells(SUITE_DIR, [tier])}
        params = dict(specs[bench]["parameters"])
        self.assertEqual(specs[bench].get("target_entries", {}).get(
            "wasmgc"), entry)
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s12-parity-{bench}-") as tmp:
            work = Path(tmp)
            exe = build_native_oracle(ghc, source, work / "noracle")
            artifact = work / f"{bench}.wasm"
            proc = compile_target(str(COMPILER), "wasmgc", source,
                                  work / "wbuild", artifact, entry)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg=f"{bench} wasmgc emission failed: "
                             + stdout[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            args = make_args(ghc=ghc, libdir=ghc_libdir(ghc))
            native_results: dict[int, int] = {}
            for base in (1, cmb.canary_seed(1)):
                argv = (cmb.build_argv(params, 1, 1, base)
                        + [f"--metrics-out={work / f'n-{base}.txt'}"])
                got = run_capture([str(exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"oracle failed seed-base={base}")
                native_results.update(
                    parse_native_results(got.stdout or b""))
            # Non-vacuous: the oracle answers distinctly per seed.
            self.assertGreaterEqual(len(native_results), 2,
                                    msg="oracle printed no result lines")
            self.assertGreater(len(set(native_results.values())), 1,
                               msg="oracle constant across seeds: "
                               "parity would be vacuous")
            for runtime_seed, expected in sorted(native_results.items()):
                inputs = self.INPUTS[bench](params, runtime_seed)
                actual = invoke_worker(args, artifact, inputs,
                                       work / "invoke")
                self.assertEqual(actual, str(expected),
                                 msg=f"{bench} parity failed for "
                                 f"runtime seed {runtime_seed}: worker"
                                 f"{inputs} -> {actual}, oracle "
                                 f"{expected}")

    def test_fib_two_seed_live_parity(self) -> None:
        self.live_parity("tier1", "fib", "$wfib")

    def test_tak_two_seed_live_parity(self) -> None:
        self.live_parity("tier1", "tak", "$wtak")

    def test_rfib_two_seed_live_parity(self) -> None:
        self.live_parity("tier2", "rfib", "$wrfib")


class LlvmMatrixTests(unittest.TestCase):
    """Positive (+) and honest gaps: the 7-benchmark LLVM matrix.

    ``fib``/``tak``/``rfib`` pair live here for the first time (Slot
    10 paired ``collatz``/``higher-order-pap`` on the same path), and
    ``primes`` pairs where Slot 10 saw a SIGSEGV (the uncommitted
    backend tail-call work now holds O(1) native stack at the
    canonical ``count=2000``). ``thunk-sieve`` compiles under that
    same change but its result mismatches the oracle -- pinned as an
    honest ``stdout-mismatch`` (no pairing, no ratio), a wrong-code
    signal owned by the backend lane. Every honest leg records zero
    paired ratios.
    """

    def live_pair(self, tier: str, bench: str,
                  params: dict[str, int]) -> None:
        ghc = which("ghc")
        clang = which("clang")
        if ghc is None or clang is None:
            self.skipTest("live leg needs ghc and clang on PATH")
        assert ghc is not None and clang is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file())
        cell = {"benchmark": bench, "variant": "default", "tier": tier,
                "source": str(source), "parameters": dict(params)}
        args = make_args(ghc=ghc, clang=clang, libdir=libdir)
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s12-llvm-{bench}-") as tmp:
            record = cmb.run_cell(cell, "llvm-pb", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"), cmb.STATUS_PAIRED,
                         msg=f"{bench} did not pair: "
                         f"{record.get('status')}: "
                         f"{record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_OK)
        self.assertTrue(record.get("seeded_canary_passed"))
        self.assertGreater(record.get("ratio_target_over_native", 0), 0)

    def honest_leg(self, tier: str, bench: str, params: dict[str, int],
                   status: str, verdict: str) -> dict:
        ghc = which("ghc")
        clang = which("clang")
        if ghc is None or clang is None:
            self.skipTest("leg needs ghc and clang on PATH")
        assert ghc is not None and clang is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        source = SUITE_DIR / tier / bench / "Main.hs"
        cell = {"benchmark": bench, "variant": "default", "tier": tier,
                "source": str(source), "parameters": dict(params)}
        args = make_args(ghc=ghc, clang=clang, libdir=libdir)
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s12-llvm-{bench}-") as tmp:
            record = cmb.run_cell(cell, "llvm-pb", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"), status,
                         msg=f"{bench}: want {status}, got "
                         f"{record.get('status')}: {record.get('note')}")
        self.assertEqual(record.get("verdict"), verdict)
        self.assertNotIn("ratio_target_over_native", record,
                         msg="no ratio may pair on an honest leg")
        return record

    def test_fib_pairs(self) -> None:
        self.live_pair("tier1", "fib", {"n": 26})

    def test_tak_pairs(self) -> None:
        self.live_pair("tier1", "tak", {"x": 18, "y": 12, "z": 6})

    def test_rfib_pairs(self) -> None:
        self.live_pair("tier2", "rfib", {"n": 100000})

    def test_collatz_pairs(self) -> None:
        self.live_pair("tier1", "collatz", {"starts": 10000})

    def test_higher_order_pap_pairs(self) -> None:
        self.live_pair("tier1", "higher-order-pap", {"items": 50000})

    def test_primes_pairs(self) -> None:
        self.live_pair("tier2", "primes", {"count": 2000})

    def test_thunk_sieve_stdout_mismatch_no_pairing(self) -> None:
        # Wrong-code signal from the uncommitted backend change (seed
        # 104731: target prints 0, oracle prints 1223097). Pinned as
        # an honest mismatch -- no pairing, no ratio -- owned by the
        # backend lane; a backend fix flips this leg back to paired.
        record = self.honest_leg("tier1", "thunk-sieve", {"primes": 600},
                                 cmb.STATUS_MISMATCH,
                                 cmb.VERDICT_COMPILE_ERROR)
        self.assertIn("stdout differs", record.get("note", ""))


def pe_facts(dll: bytes) -> dict[str, object]:
    """Minimal structural PE facts (not a verifier; the verifier is the
    emission-time ``verifyDll`` gate the driver observes)."""
    facts: dict[str, object] = {}
    facts["mz"] = dll[:2] == b"MZ"
    e_lfanew = struct.unpack_from("<I", dll, 0x3C)[0]
    facts["pe_sig"] = dll[e_lfanew:e_lfanew + 4] == b"PE\x00\x00"
    machine = struct.unpack_from("<H", dll, e_lfanew + 4)[0]
    facts["machine"] = machine
    facts["anycpu"] = machine == 0x014C
    facts["has_main"] = b"Main" in dll
    return facts


class ClrEmissionTests(unittest.TestCase):
    """Positive (+): all seven matrix programs emit verified CLR images.

    The legs compile the exact same canonical bytes through
    ``GHC -> StgToMstg -> MstgLint -> MstgOpt -> clr``; the
    emission-time ``verifyDll`` gate passes before the driver reports
    success. Live CLR execution needs ``dotnet``, absent on this host:
    execution honesty is pinned once (schema tests) instead of per
    leg.
    """

    def emit(self, tier: str, bench: str, work: Path) -> Path:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file())
        artifact = work / f"{bench}.dll"
        proc = compile_target(str(COMPILER), "clr", source, work,
                              artifact)
        stdout = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         msg=f"{bench} clr emission failed: "
                         + stdout[:1000]
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1000])
        self.assertIn("CANONICAL_COMPILE_OK", stdout)
        self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
        self.assertTrue(artifact.is_file())
        return artifact

    def check_image(self, bench: str, artifact: Path) -> None:
        dll = artifact.read_bytes()
        self.assertGreater(len(dll), 0, msg="emitted empty artifact")
        facts = pe_facts(dll)
        self.assertTrue(facts["mz"], msg="missing MZ magic")
        self.assertTrue(facts["pe_sig"], msg="missing PE signature")
        self.assertTrue(facts["anycpu"],
                        msg=f"not an AnyCPU image: {facts}")
        self.assertTrue(facts["has_main"],
                        msg="no Main entry in image")
        sidecar = artifact.with_suffix(".runtimeconfig.json")
        self.assertTrue(sidecar.is_file(),
                        msg=f"missing framework sidecar: {sidecar}")
        config = json.loads(sidecar.read_text(encoding="utf-8"))
        self.assertEqual(config["runtimeOptions"]["tfm"], "net10.0")
        self.assertEqual(config["runtimeOptions"]["framework"]["name"],
                         "Microsoft.NETCore.App")

    def run_case(self, tier: str, bench: str) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s12-clr-") as tmp:
            artifact = self.emit(tier, bench, Path(tmp))
            self.check_image(bench, artifact)

    def test_fib_emits_verified_dll(self) -> None:
        self.run_case("tier1", "fib")

    def test_tak_emits_verified_dll(self) -> None:
        self.run_case("tier1", "tak")

    def test_rfib_emits_verified_dll(self) -> None:
        self.run_case("tier2", "rfib")

    def test_collatz_emits_verified_dll(self) -> None:
        self.run_case("tier1", "collatz")

    def test_higher_order_pap_emits_verified_dll(self) -> None:
        self.run_case("tier1", "higher-order-pap")

    def test_primes_emits_verified_dll(self) -> None:
        self.run_case("tier2", "primes")

    def test_thunk_sieve_emits_verified_dll(self) -> None:
        self.run_case("tier1", "thunk-sieve")


class HonestGapTests(unittest.TestCase):
    """Negative (-): unexecutable wasmgc legs fail closed, no artifacts.

    ``collatz``/``primes`` dissolve their kernels into the prepared
    closures (no worker links from any small entry); the surviving
    ``higher-order-pap``/``thunk-sieve`` entries (``applyPAP`` /
    ``main_sieve``) are lifted values the backend honestly refuses.
    The runner records every leg as ``unsupported-canonical-gap``
    with the refusing stage named and zero paired ratios.
    """

    def gap_leg(self, tier: str, bench: str) -> dict:
        self.assertTrue(COMPILER.is_file())
        cells = {c["benchmark"]: c
                 for c in cmb.load_cells(SUITE_DIR, [tier])}
        cell = cells[bench]
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("gap leg needs ghc for the native check")
        assert ghc is not None
        args = make_args(ghc=ghc, libdir=ghc_libdir(ghc))
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s12-gap-{bench}-") as tmp:
            record = cmb.run_cell(cell, "wasmgc", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"), cmb.STATUS_GAP,
                         msg=f"{bench}: want honest gap, got "
                         f"{record.get('status')}: {record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_UNSUPPORTED)
        self.assertIn("CANONICAL_COMPILE_UNSUPPORTED",
                      record.get("note", ""))
        self.assertNotIn("ratio_target_over_native", record)
        self.assertIsNot(record.get("seeded_canary_passed"), True)
        return record

    def test_collatz_gap(self) -> None:
        self.gap_leg("tier1", "collatz")

    def test_primes_gap(self) -> None:
        self.gap_leg("tier2", "primes")

    def test_higher_order_pap_gap(self) -> None:
        self.gap_leg("tier1", "higher-order-pap")

    def test_thunk_sieve_gap(self) -> None:
        self.gap_leg("tier1", "thunk-sieve")

    def test_lifted_entries_refused_at_emit_target(self) -> None:
        """Direct probes document WHY no worker entry links: the
        surviving higher-order-pap/thunk-sieve entries are lifted
        values, refused at ``emit-target`` (not silently miscompiled).
        A future backend change that accepts them fails these probes
        loudly instead of slipping a new leg past the matrix."""
        self.assertTrue(COMPILER.is_file())
        for tier, bench, entry in (
                ("tier1", "higher-order-pap", "applyPAP"),
                ("tier1", "thunk-sieve", "main_sieve")):
            with self.subTest(bench=bench):
                with tempfile.TemporaryDirectory(
                        prefix="canon-s12-lifted-") as tmp:
                    work = Path(tmp)
                    artifact = work / f"{bench}.wasm"
                    proc = compile_target(
                        str(COMPILER), "wasmgc",
                        SUITE_DIR / tier / bench / "Main.hs",
                        work, artifact, entry)
                    self.assertEqual(proc.returncode, 3,
                                     msg="expected honest gap (exit 3)")
                    stdout = (proc.stdout or b"").decode(
                        "utf-8", "replace")
                    self.assertIn("CANONICAL_COMPILE_UNSUPPORTED",
                                  stdout)
                    self.assertIn("refuse-wasmgc", stdout)
                    self.assertFalse(artifact.exists(),
                                     msg="honest gap emits no artifact")

    def test_missing_executors_close_as_runtime_unavailable(self) -> None:
        """A wasmgc emission with no host executor closes as
        ``runtime-unavailable`` (verdict ``compile_error``): no timing,
        no ratio, and the note names the missing tools. Regression:
        the pre-fix runner had no such state (missing ``wasmtime``
        crashed or mis-executed the leg)."""
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("leg needs ghc on PATH")
        assert ghc is not None
        cells = {c["benchmark"]: c
                 for c in cmb.load_cells(SUITE_DIR, ["tier1"])}
        args = make_args(ghc=ghc, libdir=ghc_libdir(ghc),
                         wasmtime="/nonexistent-wasmtime-s12",
                         node="/nonexistent-node-s12")
        with tempfile.TemporaryDirectory(prefix="canon-s12-nort-") as tmp:
            record = cmb.run_cell(cells["fib"], "wasmgc", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"),
                         cmb.STATUS_RUNTIME_UNAVAILABLE)
        self.assertEqual(record.get("verdict"), cmb.VERDICT_COMPILE_ERROR)
        self.assertIsNone(record.get("wasm_executor"))
        self.assertNotIn("ratio_target_over_native", record)
        self.assertNotIn("target_ms", record)
        note = record.get("note", "")
        self.assertIn("wasmtime", note)
        self.assertIn("node", note)


class TamperEvidenceTests(unittest.TestCase):
    """Negative (-): tampered evidence fails closed (INV-TEST-004).

    SHA-256 mismatch refuses pairing; a single-seed, seed-tampered or
    constant (prebaked) canary never passes; hand-coded benchmark
    kernels never enter the canonical path; tampered ``.wasm`` never
    verifies or invokes clean; unknown statuses map to
    ``compile_error`` so no ratio renders on them.
    """

    def test_sha256_mismatch_fails_closed(self) -> None:
        good = cmb.sha256_file(SUITE_DIR / "tier2" / "primes" / "Main.hs")
        bad = ("0" if good[0] != "0" else "1") + good[1:]
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(good, bad)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(bad, good)
        # Identical hashes pair silently (no exception).
        cmb.check_source_pairing(good, good)

    def test_single_seed_canary_fails_closed(self) -> None:
        native = {1: b"seed=1 checksum=10\n"}
        target = {1: b"seed=1 checksum=10\n"}
        passed, reason = cmb.verify_seeded_canary(dict(native),
                                                  dict(target))
        self.assertFalse(passed, msg="single-seed canary must fail")
        self.assertIn("two distinct seeds", reason)

    def test_seed_tampered_canary_fails_closed(self) -> None:
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 checksum=10\n",
                  seed2: b"seed=2 checksum=20\n"}
        tampered = {1: b"seed=1 checksum=10\n",
                    seed2: b"seed=2 checksum=20 TAMPERED\n"}
        passed, reason = cmb.verify_seeded_canary(dict(native),
                                                  dict(tampered))
        self.assertFalse(passed)
        self.assertIn("differs from native", reason)

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 5582118\n",
                seed2: b"checksum 5582118\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)

    def test_hand_coded_kernels_absent_from_canonical_path(self) -> None:
        markers = ("LiveKernels", "ExpandedCorpus", "LiveBenchCorpus",
                   "LiveKernelsTier", "LiveWasiEmitter", "LiveNofibCorpus",
                   "WasmGcLive", "WasmGcBench", "BenchMain", "BenchRun",
                   "hand-coded", "hand_emitted")
        for path in (RUNNER, WASM_BACKEND, DRIVER,
                     ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"):
            src = path.read_text(encoding="utf-8")
            for marker in markers:
                self.assertNotIn(marker, src,
                                 msg=f"hand-coded kernel marker "
                                 f"{marker!r} on canonical path in "
                                 f"{path.name}")

    def test_tampered_wasm_never_invokes_clean(self) -> None:
        """A truncated image fails validation; a type-section
        byte-flip fails signature resolution and host validation, so
        the tampered module never invokes (never silently passes)."""
        node = which("node")
        ghc = which("ghc")
        if node is None or ghc is None:
            self.skipTest("leg needs ghc and node on PATH")
        assert node is not None and ghc is not None
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s12-tamper-") as tmp:
            work = Path(tmp)
            source = SUITE_DIR / "tier1" / "fib" / "Main.hs"
            artifact = work / "fib.wasm"
            proc = compile_target(str(COMPILER), "wasmgc", source,
                                  work, artifact, "$wfib")
            self.assertEqual(proc.returncode, 0)
            image = artifact.read_bytes()
            original_sig = cmb.wasm_main_signature(image)
            self.assertEqual(original_sig, (1, ["i64"]))
            # Truncation: structural validation must refuse.
            self.assertIsNone(
                cmb.wasm_main_signature(image[:-10]),
                msg="truncated image must not resolve a signature")
            with self.assertRaises(ValueError):
                split_sections(image[:-10])
            # Byte flip inside the type section (first i32 field tag):
            # the tampered module must fail validation and never
            # invoke (0x7f ^ 0xff = 0x80 is never a valid valtype).
            tampered = bytearray(image)
            flip_at = bytes(tampered[8:60]).index(b"\x7f") + 8
            tampered[flip_at] ^= 0xFF
            tampered_path = work / "fib-tampered.wasm"
            tampered_path.write_bytes(bytes(tampered))
            self.assertIsNone(
                cmb.wasm_main_signature(bytes(tampered)),
                msg="type-tampered image must not resolve a signature")
            args = make_args(ghc=ghc, libdir=ghc_libdir(ghc))
            executor = cmb.resolve_wasm_executor(args)  # type: ignore[arg-type]
            self.assertIsNotNone(executor)
            assert executor is not None
            rc, _, _, _ = cmb.invoke_wasm_entry(
                executor, tampered_path, [3], work, RUN_TIMEOUT)
            self.assertNotEqual(rc, 0,
                                msg="tampered module invoked cleanly: "
                                "validation must refuse it")

    def test_unknown_status_verdict_fails_closed(self) -> None:
        self.assertEqual(cmb.cell_verdict("bogus-status"),
                         cmb.VERDICT_COMPILE_ERROR)
        self.assertEqual(cmb.cell_verdict(None),
                         cmb.VERDICT_COMPILE_ERROR)
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_PAIRED),
                         cmb.VERDICT_OK)
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_GAP),
                         cmb.VERDICT_UNSUPPORTED)

    def test_provenance_ignores_wasm_invoke_ok(self) -> None:
        """``wasm-invoke-ok`` cells prove execution, not parity: the
        receipt-level provenance gate (which guards dashboard ratios)
        must stay fail-closed over them."""
        seed2 = cmb.canary_seed(1)
        wasm_cell = {"status": cmb.STATUS_WASM_INVOKE_OK,
                     "benchmark": "fib", "variant": "default",
                     "same_argv": False, "stdout_byte_identical": False,
                     "seeded_canary_passed": True,
                     "canonical_source_sha256": "x"}
        prov = cmb.receipt_provenance([wasm_cell])
        self.assertFalse(prov["seeded_canary_passed"])
        self.assertFalse(prov["same_argv"])
        self.assertFalse(prov["stdout_byte_identical"])
        self.assertEqual(prov["paired_cells"], 0)


class RunnerSchemaPinTests(unittest.TestCase):
    """Regression: the ``--target llvm-pb``/``clr`` JSON schemas hold.

    Any future runner change that renames, drops, or weakens a receipt
    field fails here instead of silently shifting the comparison
    matrix.
    """

    def check_paired_schema(self, record: dict) -> None:
        for key in ("benchmark", "variant", "tier", "target", "source",
                    "status", "verdict", "argv",
                    "native_source_sha256", "target_source_sha256",
                    "canonical_source_sha256", "same_argv",
                    "stdout_byte_identical", "seeded_canary_passed",
                    "seeded_canary_seeds", "native_ms", "target_ms",
                    "ratio_target_over_native"):
            self.assertIn(key, record,
                          msg=f"paired record lost schema key: {key}")
        self.assertEqual(record["status"], cmb.STATUS_PAIRED)
        self.assertEqual(record["verdict"], cmb.VERDICT_OK)
        self.assertTrue(record["same_argv"])
        self.assertTrue(record["stdout_byte_identical"])
        self.assertTrue(record["seeded_canary_passed"])
        self.assertIsInstance(record["ratio_target_over_native"], float)
        self.assertGreater(record["ratio_target_over_native"], 0)
        self.assertRegex(record["canonical_source_sha256"],
                         r"\A[0-9a-f]{64}\Z")

    def test_llvm_paired_schema(self) -> None:
        ghc = which("ghc")
        clang = which("clang")
        if ghc is None or clang is None:
            self.skipTest("leg needs ghc and clang on PATH")
        assert ghc is not None and clang is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        source = SUITE_DIR / "tier1" / "collatz" / "Main.hs"
        cell = {"benchmark": "collatz", "variant": "default",
                "tier": "tier1", "source": str(source),
                "parameters": {"starts": 10000}}
        args = make_args(ghc=ghc, clang=clang, libdir=libdir)
        with tempfile.TemporaryDirectory(prefix="canon-s12-schema-") as tmp:
            record = cmb.run_cell(cell, "llvm-pb", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.check_paired_schema(record)

    def test_clr_exec_failed_schema(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("leg needs ghc on PATH")
        assert ghc is not None
        libdir = ghc_libdir(ghc)
        if libdir is None:
            self.skipTest("cannot determine ghc libdir")
        self.assertTrue(COMPILER.is_file())
        source = SUITE_DIR / "tier1" / "collatz" / "Main.hs"
        cell = {"benchmark": "collatz", "variant": "default",
                "tier": "tier1", "source": str(source),
                "parameters": {"starts": 10000}}
        args = make_args(ghc=ghc, libdir=libdir,
                         dotnet="/nonexistent-dotnet-s12")
        with tempfile.TemporaryDirectory(prefix="canon-s12-schema-") as tmp:
            record = cmb.run_cell(cell, "clr", args,  # type: ignore[arg-type]
                                  HARNESS_DIR, SUITE_DIR, Path(tmp))
        self.assertEqual(record.get("status"),
                         cmb.STATUS_TARGET_EXEC_FAILED,
                         msg=f"missing dotnet must close honestly, got "
                         f"{record.get('status')}: {record.get('note')}")
        self.assertEqual(record.get("verdict"), cmb.VERDICT_COMPILE_ERROR)
        for key in ("benchmark", "variant", "tier", "target", "source",
                    "status", "verdict", "argv",
                    "native_source_sha256", "target_source_sha256"):
            self.assertIn(key, record,
                          msg=f"exec-failed record lost schema key: {key}")
        self.assertIn("dotnet", record.get("note", ""))
        self.assertNotIn("ratio_target_over_native", record)


if __name__ == "__main__":
    unittest.main()

