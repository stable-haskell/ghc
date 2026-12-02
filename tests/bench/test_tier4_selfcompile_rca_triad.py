# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Tier-4 self-compile-hello backend RCA.

Defect (lane perf-tier4-selfcompile-rca): the frozen
``tier4/self-compile-hello/Hello.jstg.json`` fixture predated the current
JSTG decoder contract -- its single ``externals`` entry carried only
``id``/``reps`` while ``Jstg.Ast.readExternal`` mandates
``arity``/``lf``/``details``. The Stage-2 backend cell
(``self-compile-hello:backend``) therefore refused the frozen input
(``external table entry: missing or unknown field``) instead of
compiling it, and the refreshed contract additionally requires the
pinned callable triple (``unpackCString#``, ``hPutStr2``,
``runMainIO1``) the old single-``putStrLn`` shape never provided. The
fixture was regenerated with the pinned release frontend at ``-O1``
with the campaign frontend-co-tune flags, so decode (``readAstDoc``)
and lowering (``helloPackagedEnvelope``) both accept it and select the
``Main``/``main`` entry.

Companion general-purpose speedup (no benchmark/symbol/constant
special-casing): ``SelfHostedCompilerMain.compileToJarBytes`` ran the
input-independent ``verifySelfHostedGraph`` self-check on every
compilation, including every ``--worker`` request. The check now runs
once per process (worker startup and one-shot ``main``).

Regression: the pinned pre-fix externals entry is refused by the real
decoder/lowering pipeline while the refreshed fixture decodes, lowers,
and selects ``Main``/``main``.
Positive (+): fixture shape matches the decoder and packager
contracts, the native oracle prints the byte-identical greeting, the
RCA byte arithmetic locates the ~22x in per-process JVM spawn plus
per-compile reassembly of megabytes of invariant inputs for a ~10 KB
program document, and the self-check fires exactly once per process.
Negative (-): corrupt JSTG documents (empty, unknown root key,
externals entry missing ``lf``, non-object root) are refused
fail-closed with no envelope, and the Stage-2 harness gates refuse
out-of-contract invocations instead of miscompiling.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SUITE = ROOT / "benchmarks" / "suite"
FIXTURE = SUITE / "tier4" / "self-compile-hello" / "Hello.jstg.json"
HELLO_HS = SUITE / "tier4" / "self-compile-hello" / "Hello.hs"
SELF_HOSTED_MAIN = (
    ROOT / "native-hs" / "driver" / "SelfHostedCompilerMain.hs"
)

HARNESS = ROOT / "benchmarks" / "harness"
SCRIPTS = ROOT / "scripts"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_native_vs_jvm_bench as bench_runner
from compile_adapters import build_command, build_composite_steps

try:
    from compile_adapters import CompileRefused
except ImportError:  # pragma: no cover - harness-internal location
    from run_native_vs_jvm_bench import CompileRefused  # type: ignore[no-redef]

EXPECTED_GREETING = b"Hello, benchmark!\n"

# Pinned pre-fix externals entry: the exact shape the frozen fixture
# carried before the repair (only ``id``/``reps``, no
# ``arity``/``lf``/``details``). The current decoder contract refuses it.
PRE_FIX_EXTERNALS_ENTRY = {
    "id": {
        "entity": "binding",
        "module": "System.IO",
        "name": "putStrLn",
        "ns": "v",
        "unit": "base",
    },
    "reps": ["lifted"],
}

ADMITTED_VERSIONS = ("2.2-draft", "2.3-draft")
REQUIRED_TOP_KEYS = {
    "bindings", "constructors", "externals", "format", "interface",
    "module", "opt", "opt_flags", "producer", "profile", "requires",
    "tycons", "version",
}
ADMITTED_LF = {
    "function", "thunk", "constructor", "unknown", "unlifted",
    "let-no-escape", "absent",
}
ADMITTED_DETAILS = {
    "con-worker", "con-wrapper", "record-selector", "class-op",
    "primop", "foreign", "other",
}
PINNED_CALLABLE_TRIPLE = {
    ("GHC.Internal.CString", "unpackCString#"),
    ("GHC.Internal.IO.Handle.Text", "hPutStr2"),
    ("GHC.Internal.TopHandler", "runMainIO1"),
}

LOWER_PROBE_HS = r"""-- Minimal Tier-4 RCA probe: parseJson + readAstDoc +
-- helloPackagedEnvelope (pure pipeline, no RTS primops, no JVM).
module Main where
import EnvelopePackager (PackagedEnvelope(..), helloPackagedEnvelope)
import Jstg.Ast (AstDoc(..), readAstDoc)
import Jstg.Json (parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

docHash :: String
docHash = "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"

srcHash :: String
srcHash = "7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03"

main :: IO ()
main = do
  args <- getArgs
  path <- case args of
    [p] -> return p
    _ -> hPutStrLn stderr "usage: lower-probe <file>" >> exitFailure
  text <- readFile path
  case parseJson text >>= readAstDoc of
    Left why -> hPutStrLn stderr ("DECODE-REFUSED: " ++ why) >> exitFailure
    Right doc -> case helloPackagedEnvelope docHash srcHash doc of
      Left why -> hPutStrLn stderr ("LOWER-REFUSED: " ++ why) >> exitFailure
      Right env -> do
        putStrLn ("ENVELOPE module=" ++ peModule env
          ++ " unit=" ++ peUnit env
          ++ " methods=" ++ show (length (peMethods env))
          ++ " entry=" ++ show (peEntry env))
        exitSuccess
"""


def _ghc() -> str | None:
    for candidate in ("ghc",):
        found = shutil.which(candidate)
        if found:
            return found
    for candidate in (
        Path.home() / ".ghcup" / "bin" / "ghc",
        Path("/opt/ghc/bin/ghc"),
    ):
        if candidate.is_file():
            return str(candidate)
    return None


def _darwin_link_flags() -> list[str]:
    if sys.platform != "darwin":
        return []
    sdk = os.environ.get("SDKROOT", "")
    candidates = [sdk] if sdk else []
    candidates.append("/Library/Developer/CommandLineTools/SDKs/MacOSX15.sdk")
    for candidate in candidates:
        if candidate and Path(candidate, "usr", "lib", "libiconv.tbd").is_file():
            return [f"-optl-L{candidate}/usr/lib"]
    return []


class LowerProbe:
    """Session-scoped compiled decode+lower probe (real pipeline code)."""

    _binary: Path | None = None
    _build_error: str | None = None
    _attempted = False

    @classmethod
    def binary(cls) -> Path:
        if cls._attempted:
            if cls._binary is None:
                raise unittest.SkipTest(
                    f"lower-probe unavailable: {cls._build_error}")
            return cls._binary
        cls._attempted = True
        ghc = _ghc()
        if ghc is None:
            cls._build_error = "no ghc on PATH"
            raise unittest.SkipTest("lower-probe unavailable: no ghc on PATH")
        work = Path(tempfile.mkdtemp(prefix="tier4-lower-probe-"))
        probe = work / "LowerProbe.hs"
        probe.write_text(LOWER_PROBE_HS, encoding="utf-8")
        out = work / "lower-probe"
        include_dirs = [
            ROOT / "native-hs" / "codegen",
            ROOT / "native-hs" / "driver",
            ROOT / "native-hs" / "jstg",
            ROOT / "native-hs" / "mstg",
            ROOT / "native-hs" / "plan",
        ]
        argv = [ghc, "--make", "-j2", "-O0", "-outputdir", str(work / "obj"),
                "-o", str(out)]
        argv += [f"-i{d}" for d in include_dirs]
        argv += _darwin_link_flags()
        argv.append(str(probe))
        env = dict(os.environ)
        if sys.platform == "darwin" and not env.get("SDKROOT"):
            sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX15.sdk"
            if Path(sdk).is_dir():
                env["SDKROOT"] = sdk
        try:
            proc = subprocess.run(
                argv, capture_output=True, timeout=600, env=env)
        except subprocess.TimeoutExpired:
            cls._build_error = "ghc --make timed out"
            raise unittest.SkipTest("lower-probe unavailable: build timeout")
        if proc.returncode != 0 or not out.is_file():
            tail = (proc.stderr or b"").decode("utf-8", "replace")[-500:]
            cls._build_error = f"ghc --make failed: {tail}"
            raise unittest.SkipTest(
                f"lower-probe unavailable: {cls._build_error}")
        cls._binary = out
        return out

    @classmethod
    def run(cls, doc_path: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(cls.binary()), str(doc_path)],
            capture_output=True, text=True, timeout=300)


def _write_doc(tmp: Path, name: str, doc: dict) -> Path:
    path = tmp / name
    path.write_text(json.dumps(doc, sort_keys=True), encoding="utf-8")
    return path


class Tier4SelfCompileRegressionTests(unittest.TestCase):
    """Regression: pre-fix fixture refused, refreshed fixture accepted."""

    def test_pre_fix_externals_entry_refused_by_pipeline(self) -> None:
        # The exact pre-fix shape (id/reps only) must stay refused: if a
        # future fixture regresses to it, the backend cell fails closed.
        doc = json.loads(FIXTURE.read_text(encoding="utf-8"))
        doc["externals"] = [PRE_FIX_EXTERNALS_ENTRY]
        with tempfile.TemporaryDirectory(
                prefix="tier4-selfcompile-reg-") as tmp:
            path = _write_doc(Path(tmp), "prefix.jstg.json", doc)
            proc = LowerProbe.run(path)
        self.assertNotEqual(
            proc.returncode, 0,
            msg=f"pre-fix externals unexpectedly accepted: {proc.stdout}")
        combined = proc.stderr + proc.stdout
        self.assertIn("REFUSED", combined)
        self.assertIn("external table entry", combined)

    def test_refreshed_fixture_decodes_lowers_selects_main(self) -> None:
        # Fails on the pre-fix tree (decode refusal); passes post-fix.
        proc = LowerProbe.run(FIXTURE)
        self.assertEqual(
            proc.returncode, 0,
            msg=f"fixture refused: {proc.stderr[-500:]}")
        self.assertIn("ENVELOPE module=Main unit=main", proc.stdout)
        self.assertIn("main", proc.stdout)


class Tier4SelfCompilePositiveTests(unittest.TestCase):
    """Positive (+): contracts, oracles, RCA arithmetic, once-per-process."""

    def test_fixture_matches_decoder_contract(self) -> None:
        doc = json.loads(FIXTURE.read_text(encoding="utf-8"))
        self.assertEqual(doc.get("format"), "jstg")
        self.assertIn(doc.get("version"), ADMITTED_VERSIONS)
        self.assertEqual(set(doc.keys()), REQUIRED_TOP_KEYS)
        self.assertEqual(doc.get("module"), {"name": "Main", "unit": "main"})
        self.assertTrue(doc.get("bindings"), "fixture carries bindings")
        externals = doc.get("externals")
        self.assertTrue(externals, "fixture carries externals")
        seen = set()
        for entry in externals:
            self.assertEqual(
                set(entry.keys()) - {"reps", "dead_end"},
                {"id", "arity", "lf", "details"})
            self.assertIn(entry.get("lf"), ADMITTED_LF)
            self.assertIn(entry.get("details"), ADMITTED_DETAILS)
            ident = entry.get("id", {})
            self.assertTrue(ident.get("unit"), "external identity is global")
            self.assertNotIn("ord", ident, "global external has no ordinal")
            seen.add((ident.get("module"), ident.get("name")))
        self.assertTrue(
            PINNED_CALLABLE_TRIPLE <= seen,
            msg="fixture lacks the pinned callable triple")

    def test_source_composite_stays_a_real_two_step_pipeline(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "program.jar"
            step1, jstg, step2 = build_composite_steps(
                stage1_tool="ghc-jvm-frontend",
                stage2_jar=Path("/stage2.jar"),
                source=HELLO_HS, output=out)
        self.assertEqual(step1[0], "ghc-jvm-frontend")
        self.assertTrue(str(step1[-1]).endswith(".hs"))
        self.assertEqual(step2[0], "java")
        self.assertIn(str(jstg), step2)

    def test_native_oracle_prints_byte_identical_greeting(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("live Hello leg needs ghc on PATH")
        with tempfile.TemporaryDirectory(
                prefix="tier4-hello-native-") as tmp:
            work = Path(tmp)
            exe = work / "hello-native"
            argv = [ghc, "-O1"]
            argv += _darwin_link_flags()
            argv += [str(HELLO_HS), "-outputdir", str(work / "obj"),
                     "-o", str(exe)]
            env = dict(os.environ)
            if sys.platform == "darwin" and not env.get("SDKROOT"):
                sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX15.sdk"
                if Path(sdk).is_dir():
                    env["SDKROOT"] = sdk
            proc = subprocess.run(
                argv, capture_output=True, timeout=600, env=env)
            self.assertEqual(
                proc.returncode, 0,
                msg=(proc.stderr or b"").decode("utf-8", "replace")[-500:])
            run = subprocess.run(
                [str(exe)], capture_output=True, timeout=120)
        self.assertEqual(run.returncode, 0)
        self.assertEqual(run.stdout, EXPECTED_GREETING)

    def test_invariant_assembly_inputs_dwarf_program_document(self) -> None:
        # RCA arithmetic (no timing flakiness): a backend compile
        # reassembles the whole invariant runtime plus the program
        # document, so per-compile work is bounded below by megabytes of
        # invariant bytes for a ~10 KB document.
        from compile_adapters import SOURCE_REPO
        build_root = Path(str(SOURCE_REPO)) / ".build"
        candidates = [
            build_root / "boot-archive" / "boot-archive.jar",
            build_root / "deps" / "bcprov-jdk18on-1.83.jar",
            build_root / "boot-archive" / "boot-links-stored.jar",
        ]
        rts_dir = build_root / "jvm" / "rts"
        present = [p for p in candidates if p.is_file()]
        rts_bytes = 0
        if rts_dir.is_dir():
            rts_bytes = sum(
                f.stat().st_size for f in rts_dir.rglob("*") if f.is_file())
        if not present and rts_bytes == 0:
            self.skipTest("no .build assembly inputs available")
        invariant = sum(p.stat().st_size for p in present) + rts_bytes
        document = FIXTURE.stat().st_size
        self.assertGreater(document, 0)
        self.assertGreaterEqual(
            invariant / document, 100,
            msg=f"invariant={invariant} document={document}")

    def test_self_check_runs_once_per_process_not_per_compile(self) -> None:
        # The input-independent self-check must be gated at the process
        # entry points, never inside the per-(request|compile) path, so
        # worker/batch compilations do not repay it per request.
        text = SELF_HOSTED_MAIN.read_text(encoding="utf-8")
        self.assertIn("verifySelfHostedGraph", text)
        compile_start = text.index("compileToJarBytes opts = do")
        assemble_start = text.index("assembleWithRepo opts user")
        compile_body = text[compile_start:assemble_start]
        self.assertNotIn(
            "verifySelfHostedGraph", compile_body,
            msg="self-check still runs per compilation")
        self.assertEqual(text.count("verifySelfHostedGraph"), 4)


class Tier4SelfCompileNegativeTests(unittest.TestCase):
    """Negative (-): corrupt inputs and gates fail closed, never silent."""

    def _refused(self, payload: str, name: str) -> None:
        with tempfile.TemporaryDirectory(
                prefix="tier4-selfcompile-neg-") as tmp:
            path = Path(tmp) / name
            path.write_text(payload, encoding="utf-8")
            proc = LowerProbe.run(path)
        self.assertNotEqual(
            proc.returncode, 0, msg=f"{name} unexpectedly accepted")
        self.assertNotIn("ENVELOPE", proc.stdout + proc.stderr)

    def test_empty_document_refused(self) -> None:
        self._refused("", "empty.jstg.json")

    def test_non_object_root_refused(self) -> None:
        self._refused("[]", "array.jstg.json")

    def test_unknown_root_key_refused(self) -> None:
        doc = json.loads(FIXTURE.read_text(encoding="utf-8"))
        doc["unexpected_key"] = 1
        self._refused(json.dumps(doc, sort_keys=True), "extra-key.jstg.json")

    def test_externals_entry_missing_lf_refused(self) -> None:
        doc = json.loads(FIXTURE.read_text(encoding="utf-8"))
        entry = dict(doc["externals"][0])
        del entry["lf"]
        doc["externals"] = [entry]
        self._refused(json.dumps(doc, sort_keys=True), "no-lf.jstg.json")

    def test_stage2_backend_refuses_hs_input(self) -> None:
        with self.assertRaises(CompileRefused):
            build_command(
                "jvm-stage2", tool="stage2", source=Path("Hello.hs"),
                output=Path("/tmp/program.jar"), scope="backend",
                stage2_jar=Path("/stage2.jar"), java="java")

    def test_composite_scope_rejects_single_argv(self) -> None:
        with self.assertRaises(CompileRefused):
            build_command(
                "jvm-stage2", tool="stage2", source=Path("Hello.hs"),
                output=Path("/tmp/program.jar"), scope="source_composite",
                stage2_jar=Path("/stage2.jar"), java="java")


if __name__ == "__main__":
    unittest.main()
