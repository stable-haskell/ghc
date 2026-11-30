#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WasmGC suite35 emitter: general lowerings unblocking Tier 1-2 cells.

Batch Slot 10 extends ``MstgToWasmGc`` with four 100%-general lowerings
(zero benchmark, workload, or library special-casing; INV-QUAL-006):

* lifted/thunk bodies with lets and cases (Note [Lifted bodies with
  lets and cases in WasmGC]): the old ``synthetic function bodies
  must be let-free and case-free`` gate refused every non-trivial
  lifted worker (``tail-sum``); nested lets/cases now recurse like
  top-level closures, and only the nodes every other pass rejects
  stay refused;
* bottom globals trap (Note [Bottom globals trap in WasmGC]): GHC's
  nullary ``divZeroError``/``overflowError``/``error``/
  ``errorWithoutStackTrace``/``exitFailure`` (exact GHC identity,
  nullary values only) lower to ``unreachable`` (``primes``);
* no-escape lets as ordinary lets (Note [No-escape lets in WasmGC]):
  non-recursive single-binding ``MLetNoEscape`` rides the ordinary
  let path in every pass, mirroring ``JvmProductionLower``;
  recursive/multi-binding groups stay refused;
* exhaustive default-less cases trap (Note [Exhaustive cases without
  a default in WasmGC]): boolean guards and full-coverage dispatches
  with no trailing ``MDefaultAlt`` lower the fallthrough to
  ``unreachable`` instead of refusing.

Triad layout (INV-QUAL-007): regression pins fail on the pre-fix tree
(the old refusal strings fire and the Notes/helpers do not exist
there); positive tests drive the real pipeline end to end
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> MstgToWasmGc``) on the
newly compiling canonical cells and validate the artifact with an
independent third-party verifier (V8 via ``node``); negative tests
verify the fail-closed refusals that remain (multi-result primops,
recursive no-escape groups, bottom calls with arguments, Integer
layouts, corrupt artifacts). Live ``wasmtime`` parity is exercised
separately by ``run_canonical_multibackend_suite35.py --targets
wasmgc`` (the ``wasmtime`` execution leg skips here when the tool is
absent, per the repo's external-validator convention).
"""
from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGCDIR = ROOT / "native-hs" / "wasmgc"
SUITE_DIR = ROOT / "benchmarks" / "suite"
HARNESS_DIR = ROOT / "benchmarks" / "harness"

EMITTER = WASMGCDIR / "MstgToWasmGc.hs"
COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"

SELF = Path("tests/bench/test_wasmgc_suite35_emitter_triad.py")

FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


class EmitterRegression(unittest.TestCase):
    """Failing-first reproducers: the general lowerings exist."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.src = EMITTER.read_text(encoding="utf-8")

    def test_no_forbidden_imports(self) -> None:
        """Scope discipline: the backend depends on no live corpora."""
        imported = re.findall(r"^import\s+(?:qualified\s+)?([A-Za-z0-9_.]+)",
                              self.src, re.MULTILINE)
        for forbidden in FORBIDDEN_IMPORTS:
            self.assertNotIn(forbidden, imported,
                             "MstgToWasmGc.hs imports %s" % forbidden)

    def test_lifted_bodies_with_lets_and_cases(self) -> None:
        """The straight-line gate is gone; the Note exists once."""
        self.assertNotIn(
            "synthetic function bodies must be let-free and case-free",
            self.src)
        self.assertEqual(
            self.src.count("-- Note [Lifted bodies with lets and cases in WasmGC]"), 1)
        self.assertIn("MLetNoEscape False binds body -> mapM_ checkRhs binds",
                      self.src)
        self.assertIn("MCase scrut _ _ alts -> checkStraightLine scrut",
                      self.src)

    def test_bottom_trap_present(self) -> None:
        """Bottom globals trap by exact GHC identity (5 names)."""
        self.assertEqual(self.src.count("-- Note [Bottom globals trap in WasmGC]"), 1)
        # 10 legacy references plus 4 Tier 2/3 diagnostic-bottom rows,
        # every one keyed on exact GHC identity (never on benchmark,
        # workload, or library symbols): the predicate Note mention,
        # the MApp gate, the collectRefFuncs row, and the
        # result-inference row. The rows below pin the extension shape
        # explicitly, so this count cannot drift silently.
        self.assertEqual(self.src.count("isWasmBottom"), 13 + 1)
        for name in ("divZeroError", "overflowError", "error",
                     "errorWithoutStackTrace", "exitFailure"):
            self.assertIn('"%s"' % name, self.src)
        self.assertIn("bottom callee takes no arguments", self.src)
        self.assertEqual(
            self.src.count(
                "-- Note [Diagnostic bottoms trap with arguments in WasmGC]"),
            1)
        self.assertIn(
            "isWasmBottom fun && (null args || isDiagnosticBottom fun)",
            self.src)
        self.assertIn("| isWasmBottom fun = Right []", self.src)
        self.assertIn("isDiagnosticBottom :: MstgIdent -> Bool", self.src)

    def test_noescape_lowering_present(self) -> None:
        """Non-recursive no-escape lets ride the ordinary let path."""
        self.assertEqual(self.src.count("-- Note [No-escape lets in WasmGC]"), 1)
        self.assertNotIn("MLetNoEscape _ _ _ -> refuse \"MLetNoEscape is unsupported\"",
                         self.src)
        self.assertIn("recursive no-escape lets are unsupported", self.src)

    def test_defaultless_case_present(self) -> None:
        """Exhaustive default-less cases trap instead of refusing."""
        self.assertEqual(
            self.src.count("-- Note [Exhaustive cases without a default in WasmGC]"), 1)
        self.assertNotIn("case needs a trailing default alternative", self.src)
        self.assertIn("Nothing -> Right ([I_Unreachable], [], [])", self.src)

    def test_no_workload_names_in_trigger_positions(self) -> None:
        """Generality (INV-QUAL-006): no benchmark id gates behavior."""
        triggers = []
        for lineno, line in enumerate(self.src.splitlines(), 1):
            stripped = line.strip()
            if stripped.startswith("--"):
                continue
            for bench in ("tail-sum", "tailSum", "primes", "word-bitops",
                          "carry-overflow", "bernoulli", "nqueens",
                          "wheel-sieve", "collatz"):
                if bench in line and "Note" not in line:
                    triggers.append((lineno, bench))
        self.assertEqual(triggers, [])


class EmitterPositiveSemantics(unittest.TestCase):
    """Valid inputs across the repaired paths, executed for real."""

    def compile_cell(self, tier: str, bench: str) -> tuple[Path, tempfile.TemporaryDirectory]:
        """Compile one canonical cell through the real pipeline."""
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("parity leg needs ghc on PATH")
        assert ghc is not None
        if not COMPILER.is_file():
            self.skipTest("canonical-multibackend-compile not built")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(), msg=f"missing source for {bench}")
        tmp = tempfile.TemporaryDirectory(prefix=f"wasmgc-emitter-{bench}-")
        work = Path(tmp.name)
        artifact = work / f"{bench}.wasm"
        proc = run_capture(
            [str(COMPILER), "--target", "wasmgc",
             "--source", str(source),
             "--harness-dir", str(HARNESS_DIR),
             "--out", str(artifact),
             "--workdir", str(work / "wbuild"),
             "--entry", "main"],
            COMPILE_TIMEOUT)
        stdout = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         msg=f"{bench} wasmgc emission failed: "
                         + (proc.stderr or b"").decode("utf-8", "replace")[:1500])
        self.assertIn("CANONICAL_COMPILE_OK", stdout)
        self.assertTrue(artifact.is_file())
        self.assertGreater(artifact.stat().st_size, 0)
        return artifact, tmp

    def validate_with_v8(self, artifact: Path) -> None:
        """Independent third-party verification: V8 validates the bytes."""
        node = which("node")
        if node is None:
            self.skipTest("V8 validation needs node on PATH")
        assert node is not None
        proc = run_capture(
            [node, "--input-type=module", "-e",
             "import('fs').then(async (fs) => { "
             "const bytes = fs.readFileSync(%r); "
             "new WebAssembly.Module(bytes); "
             "console.log('V8_VALID_BYTES=' + bytes.length); })" % str(artifact)],
            RUN_TIMEOUT)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         msg="V8 validation failed: "
                         + (proc.stderr or b"").decode("utf-8", "replace")[:800])
        self.assertIn("V8_VALID_BYTES=", out)

    def native_stdout(self, tier: str, bench: str, work: Path) -> bytes:
        """Native oracle leg: ghc -O2 build and run with suite argv."""
        import sys
        sys.path.insert(0, str(ROOT / "scripts"))
        import run_canonical_multibackend as cmb
        ghc = which("ghc")
        assert ghc is not None
        source = SUITE_DIR / tier / bench / "Main.hs"
        specs = {c["benchmark"]: c for c in cmb.load_cells(SUITE_DIR, [tier])}
        params = dict(specs[bench]["parameters"])
        native_exe = work / "native-exe"
        obj = work / "obj"
        obj.mkdir(exist_ok=True)
        proc = run_capture(
            [ghc, "-O2", str(source),
             "-i" + str(HARNESS_DIR), "-i" + str(source.parent),
             "-odir", str(obj), "-hidir", str(obj),
             "-o", str(native_exe)],
            COMPILE_TIMEOUT)
        self.assertEqual(proc.returncode, 0, msg="pinned ghc -O2 failed")
        argv = cmb.build_argv(params, 1, 1, 1) + [f"--metrics-out={work / 'n.txt'}"]
        run = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
        self.assertEqual(run.returncode, 0, msg="native execution failed")
        self.assertGreater(len(run.stdout or b""), 0)
        return run.stdout or b""

    def test_primes_compiles_through_real_pipeline(self) -> None:
        """``primes`` (bottom-trap cell) emits through the real backend."""
        artifact, tmp = self.compile_cell("tier2", "primes")
        try:
            self.validate_with_v8(artifact)
        finally:
            tmp.cleanup()

    def test_primes_native_oracle_runs(self) -> None:
        """``primes`` native leg runs and prints result + checksum lines."""
        with tempfile.TemporaryDirectory(prefix="wasmgc-emitter-native-") as tmp:
            out = self.native_stdout("tier2", "primes", Path(tmp))
            text = out.decode("utf-8", "replace")
            self.assertRegex(text, r"(?m)^-?\d+ -?\d+$")
            self.assertIn("checksum ", text)

    def test_primes_pairs_under_wasmtime_when_available(self) -> None:
        """Byte-identical stdout parity vs native under ``wasmtime``.

        Skips (per the repo's external-validator convention) when
        ``wasmtime`` is not installed; the V8 validation and native
        legs above still pin the artifact on such hosts.
        """
        import sys
        sys.path.insert(0, str(ROOT / "scripts"))
        import run_canonical_multibackend as cmb
        wasmtime = which("wasmtime")
        if wasmtime is None:
            self.skipTest("wasmtime not installed; parity leg skipped")
        assert wasmtime is not None
        ghc = which("ghc")
        if ghc is None or not COMPILER.is_file():
            self.skipTest("parity leg needs ghc and the built compiler")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="wasmgc-emitter-parity-") as tmp:
            work = Path(tmp)
            source = SUITE_DIR / "tier2" / "primes" / "Main.hs"
            specs = {c["benchmark"]: c
                     for c in cmb.load_cells(SUITE_DIR, ["tier2"])}
            params = dict(specs["primes"]["parameters"])
            native_exe = work / "native-exe"
            obj = work / "obj"
            obj.mkdir(exist_ok=True)
            proc = run_capture(
                [ghc, "-O2", str(source),
                 "-i" + str(HARNESS_DIR), "-i" + str(source.parent),
                 "-odir", str(obj), "-hidir", str(obj),
                 "-o", str(native_exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0)
            artifact = work / "primes.wasm"
            cmd = [str(COMPILER), "--target", "wasmgc",
                   "--source", str(source),
                   "--harness-dir", str(HARNESS_DIR),
                   "--out", str(artifact),
                   "--workdir", str(work / "wbuild"),
                   "--entry", "main"]
            proc = run_capture(cmd, COMPILE_TIMEOUT)
            self.assertIn("CANONICAL_COMPILE_OK",
                          (proc.stdout or b"").decode("utf-8", "replace"))
            for seed in (1, cmb.canary_seed(1)):
                # The WASI legs share EXACTLY the same argv (INV-TEST-004);
                # the metrics flag rides along on both sides.
                argv = cmb.build_argv(params, 1, 1, seed)
                native_argv = (argv
                               + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                target_argv = (argv
                               + [f"--metrics-out={work / f't-{seed}.txt'}"])
                native_proc = run_capture([str(native_exe)] + native_argv,
                                          RUN_TIMEOUT)
                self.assertEqual(native_proc.returncode, 0)
                target_proc = run_capture(
                    [wasmtime, "run", str(artifact), "--"] + target_argv,
                    RUN_TIMEOUT)
                self.assertEqual(
                    target_proc.returncode, 0,
                    msg="wasmtime execution failed: "
                    + (target_proc.stderr or b"").decode("utf-8", "replace")[:800])
                self.assertEqual(target_proc.stdout or b"",
                                 native_proc.stdout or b"",
                                 msg=f"stdout differs on seed {seed}")


class EmitterNegativeRefusals(unittest.TestCase):
    """Fail-closed gates that remain: corrupt and out-of-contract."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.src = EMITTER.read_text(encoding="utf-8")

    def test_multiresult_primops_still_refused(self) -> None:
        """Two-lane primops (``plusWord2#`` family) stay refused."""
        self.assertIn("multi-result primops", self.src)
        self.assertIn("unsupported primop", self.src)

    def test_recursive_noescape_still_refused(self) -> None:
        """Recursive no-escape groups never lower silently."""
        self.assertIn("recursive no-escape lets are unsupported", self.src)

    def test_unspliced_join_still_refused(self) -> None:
        """A join point that escapes nullary splicing fails closed."""
        self.assertIn(
            "join point escaped nullary splicing with a non-tail use",
            self.src)

    def test_bottom_calls_with_arguments_still_refused(self) -> None:
        """Bottom callees with operands never fabricate a value."""
        self.assertIn("bottom callee takes no arguments", self.src)

    def test_integer_layouts_still_refused(self) -> None:
        """Boxed ``Integer``/``Ptr`` layouts stay honest gaps."""
        self.assertIn("externref fields unsupported in constructor layouts", self.src)
        # The live Integer cell still gaps (proves no blanket accept).
        ghc = which("ghc")
        if ghc is None or not COMPILER.is_file():
            self.skipTest("gap leg needs ghc and the built compiler")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="wasmgc-emitter-gap-") as tmp:
            work = Path(tmp)
            source = SUITE_DIR / "tier2" / "carry-overflow" / "Main.hs"
            artifact = work / "carry.wasm"
            proc = run_capture(
                [str(COMPILER), "--target", "wasmgc",
                 "--source", str(source),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "wbuild"),
                 "--entry", "main"],
                COMPILE_TIMEOUT)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 3)
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertFalse(artifact.is_file())

    def test_corrupt_artifact_fails_closed(self) -> None:
        """A bit-flipped ``.wasm`` never validates (zero crashes)."""
        node = which("node")
        if node is None:
            self.skipTest("corrupt-artifact leg needs node on PATH")
        assert node is not None
        ghc = which("ghc")
        if ghc is None or not COMPILER.is_file():
            self.skipTest("corrupt-artifact leg needs ghc and the built compiler")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="wasmgc-emitter-corrupt-") as tmp:
            work = Path(tmp)
            source = SUITE_DIR / "tier2" / "primes" / "Main.hs"
            artifact = work / "primes.wasm"
            proc = run_capture(
                [str(COMPILER), "--target", "wasmgc",
                 "--source", str(source),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "wbuild"),
                 "--entry", "main"],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0)
            raw = bytearray(artifact.read_bytes())
            self.assertGreater(len(raw), 64)
            raw[8] ^= 0xFF
            bad = work / "bad.wasm"
            bad.write_bytes(bytes(raw))
            proc = run_capture(
                [node, "--input-type=module", "-e",
                 "import('fs').then(async (fs) => { "
                 "new WebAssembly.Module(fs.readFileSync(%r)); })" % str(bad)],
                RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
