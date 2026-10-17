#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Source-only conservative-JSTG SIMD ARITH qualification preparation.

UNRUN (RED-UNVERIFIED): every compiler/runtime outcome remains owed to Root's
leased window. One method first compiles/runs the protected independent native
SCALAR model (VecArithScalar + VecArithScalarMain) to obtain a fresh
independent oracle over the full 0..402963 grid (exactly 1680 valid "<n>
<dec|NaN>" lines). Only then does it capture fresh SIMD JSTG for the existing
vector program (VecArithScalar shared operands + VecArithVector) and invoke
the maintained JVM-leg driver (VecArithJvmDriver --haskell), which replays the
grid through the compiled Haskell entry and echoes the oracle byte-exact. This
is neither native-vector qualification nor an executable-JAR/main claim.
Frozen edge policy ARITH-FP-EDGE-001 applies: non-NaN lanes compare as exact
unsigned bit patterns; NaN lanes compare classification-only.

Oracle-scope honesty: the scalar-native control is required (fresh model runs
first; driver output must equal the fresh capture byte-exact). Native VECTOR
code is uncompilable on the oracle platform, a recorded platform limitation
not a waived gate, so no native-vector-vs-JVM differential is claimed. No skip
is allowed without an attributed reason: missing-selector setup SKIPS (NOT
ACCEPTANCE) occur only before any execution; there is no later skip once the
independent model has run.

Required selectors (absolute bound paths; missing setup SKIPS, NOT ACCEPTANCE):
  GHC_JVM_DEMO_CMD: accepted install/bin/jvm-unknown-java25-ghc
  GHC_JVM_FRONTEND_BIN: qualified conservative candidate frontend
  GHC_JVM_ARITH_NATIVE_GHC: matching pinned native GHC
  GHC_JVM_ARITH_CHECK_CLASSES: prebuilt directory holding VecArithJvmDriver
    and VecArithFormat classes (no build fallback)
Optional GHC_JVM_ARITH_NATIVE_LIBDIR supplies the pinned libiconv -L path
when the active pinned Nix environment does not already provide its linker flags.

Run, with pinned Nix tools active and the heavy lease held:
  python3 -B tests/e2e/test_jstg_only_simd_arith.py -v
No tool builds/downloads or fallback test-class compilation occur here.
No new fixtures and no new framework are introduced: VecArithScalar,
VecArithVector, VecArithJvmDriver, VecArithFormat, and the shape catalog are
reused read-only.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests/primops/fixtures/vecarith"
MODEL = ("VecArithScalar.hs", "VecArithScalarMain.hs")
SIMD = ("VecArithScalar.hs", "VecArithVector.hs")
DRIVER_SOURCES = ("VecArithJvmDriver.java", "VecArithFormat.java")
SHAPES = FIXTURES / "concrete-shapes.json"
GHC_REVISION = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
GRID_MAX = 402963
GRID_VALID = 1680
PROFILE = {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
           "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
           "word_bits": 64}
PRODUCER = "ghc-jvm-frontend 0.1 (conservative-jstg-only)"
CHECK = "VecArithJvmDriver"
CLASS_STEMS = ("VecArithJvmDriver", "VecArithFormat")


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def load_installed_driver(name, path):
    """Import as the installed CLI does, without checkout helper leakage."""
    previous_path = list(sys.path)
    missing = object()
    helper_names = ("build_root_guard", "procgroup", "agent_env")
    previous_helpers = {key: sys.modules.pop(key, missing) for key in helper_names}
    try:
        clean_path = []
        for entry in previous_path:
            directory = Path(entry or os.getcwd()).resolve()
            if directory == ROOT or ROOT in directory.parents:
                continue
            # Another checkout's scripts may also be on the caller's path.
            if (directory / "build_root_guard.py").is_file():
                continue
            clean_path.append(entry)
        sys.path[:] = [str(path.parent), *clean_path]
        driver = load_module(name, path)
        if driver._CHECKOUT_BUILD_ROOT is not None:
            raise AssertionError("installed driver acquired a checkout build root")
        if Path(driver.procgroup.__file__).resolve().parent != path.parent.resolve():
            raise AssertionError("installed driver imported a foreign procgroup helper")
        return driver
    finally:
        sys.path[:] = previous_path
        for key, original in previous_helpers.items():
            sys.modules.pop(key, None)
            if original is not missing:
                sys.modules[key] = original


demo = load_module("source_to_jar_demo_for_simd_arith",
                   ROOT / "tests/e2e/test_source_to_jar_demo.py")
import jvm_sandbox  # noqa: E402 -- demo adds the maintained scripts directory


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def walk(value):
    """Visit dict nodes in preorder without using Python's recursion stack."""
    pending = [value]
    while pending:
        node = pending.pop()
        if isinstance(node, dict):
            yield node
            pending.extend(reversed(list(node.values())))
        elif isinstance(node, list):
            pending.extend(reversed(node))


class JstgOnlySimdArith(unittest.TestCase):
    maxDiff = 4096

    def _required(self, variable, *, directory=False):
        raw = os.environ.get(variable)
        if not raw:
            self.skipTest(f"SKIP (NOT ACCEPTANCE): set {variable} to its bound input")
        path = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(path.is_dir() if directory else path.is_file(),
                        f"missing {variable}: {path}")
        return path

    def _step(self, logdir, name, argv, cwd, env, *, require=True, timeout=180):
        result = demo.run_child(self, logdir, name, [str(x) for x in argv], cwd, timeout, env)
        if require:
            self.assertEqual(result.returncode, 0,
                             f"{name}: rc={result.returncode}\nlog: {logdir}")
        return result

    def _run(self, logdir, name, argv, readable, jdk, owned_home, *, timeout):
        observed = {}

        def started(proc, work):
            observed["cwd"] = work
            shutil.copy2(work.parent / "profile.sb", logdir / f"{name}.sb")
            (logdir / f"{name}.process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\ncwd={work}\n")

        record = jvm_sandbox.launch(argv, readable=readable, jdk=jdk,
            timeout=timeout, cpu_seconds=60, env_extra={"HOME": str(owned_home)}, started=started)
        demo.write_run_log(logdir, name, argv=argv, cwd=observed["cwd"],
                           returncode=record.status, stdout=record.stdout, stderr=record.stderr)
        (logdir / f"{name}.status.json").write_text(json.dumps({
            "ended": record.ended, "fatal_error_report": record.fatal_error_report}) + "\n")
        self.assertIsNone(record.ended, f"{name}: {record.ended}\nlog: {logdir}")
        self.assertEqual(record.status, 0, f"{name}: rc={record.status}\nlog: {logdir}")
        self.assertEqual(record.stderr, b"", f"{name}: stderr\nlog: {logdir}")
        return record.stdout

    def _assert_protected_sources(self):
        expected = self._protected_hashes
        self.assertEqual({path: sha(Path(path)) for path in expected}, expected,
                         "protected fixture/model/catalog/driver source changed")

    def _assert_scalar_output(self, output):
        self.assertTrue(output.endswith(b"\n"), "missing final LF")
        self.assertNotIn(b"\r", output, "unexpected CR in scalar observations")
        rows = output.decode("ascii").splitlines()
        self.assertEqual(len(rows), GRID_VALID, "scalar model must emit one row per valid entry")
        seen = set()
        for row in rows:
            columns = row.split(" ")
            self.assertEqual(len(columns), 2, f"row shape: {row}")
            number, token = int(columns[0]), columns[1]
            self.assertTrue(0 <= number <= GRID_MAX, f"row range: {row}")
            seen.add(number)
            if token != "NaN":
                self.assertEqual(str(int(token)), token, f"noncanonical decimal: {row}")
                self.assertTrue(0 <= int(token) < (1 << 64), f"lane range: {row}")
        self.assertEqual(len({row.split(" ")[0] for row in rows}), GRID_VALID, "duplicate grid line")

    def test_native_scalar_then_jstg_only_SIMD_O1(self):
        # Resolve ALL required setup before any execution; there is no later
        # missing-selector skip after the independent model has actually run.
        native = self._required("GHC_JVM_ARITH_NATIVE_GHC")
        candidate = self._required("GHC_JVM_FRONTEND_BIN")
        classes = self._required("GHC_JVM_ARITH_CHECK_CLASSES", directory=True)
        if not os.environ.get("GHC_JVM_DEMO_CMD"):
            self.skipTest("SKIP (NOT ACCEPTANCE): set GHC_JVM_DEMO_CMD to its bound install")
        raw_cmd = demo.need_cmd(self)
        cmd = Path(shutil.which(raw_cmd) or raw_cmd).absolute()
        self.assertTrue(cmd.is_file(), f"installed command missing: {cmd}")
        home = cmd.parent.parent.resolve()
        driver_path = home / "libexec/ghc-jvm/ghc_jvm.py"
        driver = load_installed_driver("installed_driver_for_simd_arith", driver_path)
        tools, _ = driver.discover_executable_tools(home)
        # Reuse install path discovery, but require only this function-level
        # pipeline's inputs: bootlibs, licenses and packaged native assets are
        # unused here and their absence must not become an unrelated gate.
        for name in ("compiler_jar", "rts_jar", "bcprov_jar", "frontend", "frontend_tools",
                     "validator_home", "validator_pythonpath", "validator_schema", "jdk_home"):
            self.assertTrue(tools[name].exists(), f"missing installed {name}: {tools[name]}")
        self.assertTrue((tools["validator_home"] / "jstg2").is_dir(), "installed validator missing")
        jdk = Path(tools["jdk_home"].read_text().strip()).resolve()
        java = jdk / "bin/java"
        self.assertTrue(java.is_file(), f"recorded JDK missing: {java}")
        self.assertTrue(Path(jvm_sandbox.SANDBOX_EXEC).is_file(), "deny-default sandbox required")
        shapes = json.loads(SHAPES.read_bytes())
        self.assertEqual(shapes["pinned_ghc_revision"], GHC_REVISION)
        operations = shapes["operations"]
        self.assertEqual(len(operations), 114)
        self.assertEqual(len({op["name"] for op in operations}), 114)
        expected_ops = {op["name"] for op in operations}
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "simd-arith-")
        tmp = demo.fresh_work(self, "simd-arith-tmp-")
        owned_home = demo.fresh_work(self, "simd-arith-home-")
        self.addCleanup(shutil.copytree, work, logdir / "artifacts", dirs_exist_ok=True)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        dirs, error = driver.read_frontend_tools(tools["validator_home"])
        self.assertIsNone(error, error)
        frontend_env = {**env, "PATH": os.pathsep.join([*dirs, env.get("PATH", "")])}
        validator_env = dict(env)
        recorded = tools["validator_pythonpath"].read_text().strip()
        if recorded:
            validator_env["PYTHONPATH"] = recorded
        modeldir, simddir, checkdir = (work / name for name in ("model", "simd", "checks"))
        for directory in (modeldir, simddir, checkdir):
            directory.mkdir()
        protected = [*[FIXTURES / name for name in (*MODEL, "VecArithVector.hs",
            *DRIVER_SOURCES)], SHAPES]
        protected_hashes = {str(path): sha(path) for path in protected}
        # LIFO cleanup: verify/copy before fresh_work removes any owned directory.
        self._protected_hashes = protected_hashes
        self.addCleanup(self._assert_protected_sources)
        for name in MODEL:
            shutil.copy2(FIXTURES / name, modeldir / name)
            self.assertEqual(sha(modeldir / name), protected_hashes[str(FIXTURES / name)])
        # Snapshot ONLY the existing JVM-leg driver class families, so no stale
        # production class from an external build root can shadow the install.
        # The drivers live in the default package: snapshot the top-level stems.
        class_hashes = {}
        for stem in CLASS_STEMS:
            base = classes / (stem + ".class")
            self.assertTrue(base.is_file(), f"prebuilt driver missing: {base}; no build fallback")
            for path in classes.glob(stem + "*.class"):
                relative = path.relative_to(classes)
                target = checkdir / relative
                target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(path, target)
                class_hashes[str(path)] = sha(target)
        binding = {"install_home": str(home), "candidate": str(candidate),
            "native_ghc": str(native), "check_classes": str(classes),
            "library_used_for_program": False, "protected_sources": protected_hashes,
            "oracle": "fresh native scalar model over 0..402963 (1680 valid lines); "
            "no recorded output capture",
            "native_vector": "recorded platform limitation, not waived: native vector "
            "code is uncompilable on the oracle platform, so no native-vector-vs-JVM "
            "differential is claimed; frozen edge policy ARITH-FP-EDGE-001 applies "
            "(NaN lanes classification-only, all other lanes bit-exact)",
            "ghc_source_revision": GHC_REVISION, "checker_classes": class_hashes,
            "files": {str(p): sha(p) for p in [driver_path, native, candidate, java,
                tools["frontend"], tools["compiler_jar"], tools["rts_jar"], tools["bcprov_jar"],
                tools["validator_schema"], tools["validator_pythonpath"],
                tools["frontend_tools"], tools["jdk_home"]]}}
        (logdir / "bindings.json").write_text(json.dumps(binding, indent=2, sort_keys=True) + "\n")
        # FIRST execution: compile/run independent scalar sources only. The
        # optional link path changes dependency lookup, never oracle semantics.
        binary = modeldir / "model-native"
        extra_link = []
        libdir = os.environ.get("GHC_JVM_ARITH_NATIVE_LIBDIR")
        if libdir:
            self.assertTrue(Path(libdir).is_dir(), f"native libdir missing: {libdir}")
            extra_link = ["-L" + str(Path(libdir).resolve())]
        self._step(logdir, "native-model-compile", [native, "--make", "-O1",
            "-fforce-recomp", "-outputdir", modeldir / "ghc", "-o", binary,
            modeldir / MODEL[1], modeldir / MODEL[0], *extra_link],
            modeldir, frontend_env, timeout=180)
        fresh = self._run(logdir, "native-model-run", [str(binary)],
            jvm_sandbox.native_inputs(binary), None, owned_home, timeout=180)
        fresh_oracle = work / "fresh-model.out"
        fresh_oracle.write_bytes(fresh)
        self._assert_scalar_output(fresh)
        (logdir / "fresh-oracle.json").write_text(json.dumps({
            "sha256": sha(fresh_oracle), "grid_max": GRID_MAX, "lines": GRID_VALID,
            "source_sha256": {name: protected_hashes[str(FIXTURES / name)]
                              for name in MODEL}}, indent=2) + "\n")
        version = self._step(logdir, "native-version", [native, "--numeric-version"], work, env)
        ghc_version = version.stdout.decode().strip()
        self.assertEqual(ghc_version, "9.14", "matching pinned native GHC required")
        self._step(logdir, "java-version", [java, "-version"], work, env)
        first = (logdir / "java-version.stderr.bin").read_bytes().splitlines()[0].decode()
        self.assertRegex(first, r'version "25(?:[.\"]|$)')
        for name in SIMD:
            shutil.copy2(FIXTURES / name, simddir / name)
            self.assertEqual(sha(simddir / name), protected_hashes[str(FIXTURES / name)])
        jstg = work / "jstg"
        jstg.mkdir()
        self._step(logdir, "frontend", [candidate, "--jstg-only", "--jstg-out", jstg,
            "-O1", "-no-link", "-outputdir", work / "frontend-ghc", "-i" + str(simddir),
            *[simddir / name for name in SIMD]], work, frontend_env)
        docs = sorted(jstg.glob("*.jstg.json"))
        parsed = [json.loads(path.read_bytes()) for path in docs]
        self.assertEqual(sorted(d["module"]["name"] for d in parsed),
                         ["VecArithScalar", "VecArithVector"])
        for document in parsed:
            self.assertEqual(document["producer"]["frontend"], PRODUCER)
            self.assertEqual(document["producer"]["ghc"], ghc_version)
            self.assertEqual(document["opt"], "-O1")
            self.assertEqual(document["version"], "2.2-draft")
            self.assertEqual(document["profile"], PROFILE)
        seen = {}
        for document in parsed:
            for node in walk(document):
                if node.get("e") == "op" and node.get("op", {}).get("k") == "primop":
                    name = node["op"]["name"]
                    if name in expected_ops:
                        seen.setdefault(name, []).append(node)
        self.assertEqual(set(seen), expected_ops,
                         "fresh source export lost ARITH operations; no cached-doc fallback")
        self.assertEqual(len(seen), 114)
        (logdir / "fresh-documents.json").write_text(json.dumps({
            "documents": {path.name: sha(path) for path in docs},
            "arith_operations": sorted(seen),
            "owned_sources": {name: sha(simddir / name) for name in SIMD}},
            indent=2, sort_keys=True) + "\n")
        (logdir / "user-profiles.json").write_text(json.dumps([
            {k: d[k] for k in ("module", "producer", "profile", "opt")} for d in parsed], indent=2) + "\n")
        self._step(logdir, "validator-user", [sys.executable, "-B", "-m", "jstg2", *docs],
                   tools["validator_home"], validator_env)
        # Compile ONLY these two fresh module docs. This pure unboxed fixture
        # needs no boot-library closure; unused receipts are not a gate here.
        program = work / "program.jar"
        production_cp = [tools[k] for k in ("compiler_jar", "rts_jar", "bcprov_jar")]
        cp = os.pathsep.join(str(p) for p in production_cp)
        self._step(logdir, "compiler", [*driver.jvm_build_argv(str(java), cp),
            "ghcjvm.compiler.Main", "--jar", program, *docs], tools["validator_home"], env)
        with zipfile.ZipFile(program) as archive:
            for name in archive.namelist():
                if name.endswith(".link.json"):
                    target = logdir / "link-manifests" / name.replace("/", "__")
                    target.parent.mkdir(parents=True, exist_ok=True)
                    target.write_bytes(archive.read(name))
        check_cp = [checkdir, *production_cp]
        argv = [str(java), "-Xverify:all", "-Xmx512m", "-XX:ActiveProcessorCount=4",
                "-XX:-UsePerfData", "-XX:ErrorFile={work}/hs_err_pid%p.log",
                "--enable-native-access=ALL-UNNAMED", "-cp", os.pathsep.join(str(p) for p in check_cp),
                CHECK, "--haskell", str(program), str(fresh_oracle)]
        observed = self._run(logdir, "haskell-check", argv, [*check_cp, program, fresh_oracle],
                             jdk, owned_home, timeout=180)
        self.assertEqual(observed, fresh, f"SIMD/scalar-model differential\nlog: {logdir}")
        self._assert_scalar_output(observed)
        self._assert_protected_sources()


if __name__ == "__main__":
    unittest.main()
