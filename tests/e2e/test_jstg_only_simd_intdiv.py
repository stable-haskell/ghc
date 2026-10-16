#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Source-only conservative-JSTG SIMD dense integer quotient/remainder qualification preparation.

UNRUN: every compiler/runtime outcome remains owed to Root's leased window.
One method first compiles/runs the protected independent native SCALAR model
and checks its 1,680 data rows against the unchanged recorded oracle. Only then does
it capture fresh SIMD JSTG and invoke the maintained function-level checker.
This is neither native-vector qualification nor an executable-JAR/main claim.

Required selectors (absolute bound paths; missing setup SKIPS, NOT ACCEPTANCE):
  GHC_JVM_DEMO_CMD: accepted install/bin/jvm-unknown-java25-ghc
  GHC_JVM_FRONTEND_BIN: qualified conservative candidate frontend
  GHC_JVM_INTDIV_NATIVE_GHC: matching pinned native GHC
  GHC_JVM_INTDIV_CHECK_CLASSES: prebuilt jvm/compiler-test directory
Optional GHC_JVM_INTDIV_NATIVE_LIBDIR supplies the pinned libiconv -L path
when the active pinned Nix environment does not already provide its linker flags.

Run, with pinned Nix tools active and the heavy lease held:
  python3 -B tests/e2e/test_jstg_only_simd_intdiv.py -v
No tool builds/downloads or fallback test-class compilation occur here.

The existing checker compares every quotient/remainder lane and emits 96
row-set acknowledgements followed by exactly:
  vecintdiv-dense PASS rowsets=96 selectors=3360 rows=1680
Its complete 97-line stdout is derived only from the immutable TSV's row-set
order and checked exactly. It is not compared byte-for-byte with TSV output.
Signed MIN/-1 wrapping remains the existing target policy. Zero-divisor refusal
cases belong to the edge suite and are not claimed by this dense control.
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
FIXTURES = ROOT / "tests/primops/fixtures/vecintdiv"
MODEL = ("VecIntDivScalarModel.hs", "VecIntDivDriver.hs")
SIMD = ("VecIntDivDenseSelect.hs", "VecIntDivVector.hs")
ORACLE = FIXTURES / "VecIntDivDense.tsv"
ORACLE_SHA256 = "858ce0a2ccbdfbd54a8b11347aa49a28bfc5a1b8614b89690b3c6d9dac4d8700"
PRODUCER = "ghc-jvm-frontend 0.1 (conservative-jstg-only)"
CHECK = "ghcjvm.compiler.VecIntDivDenseHaskellCheck"
CLASS_STEMS = ("ghcjvm/compiler/VecIntDivDenseHaskellCheck",
               "ghcjvm/rts/VecIntDivSelectBridge")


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


demo = load_module("source_to_jar_demo_for_simd_intdiv",
                   ROOT / "tests/e2e/test_source_to_jar_demo.py")
import jvm_sandbox  # noqa: E402 -- demo adds the maintained scripts directory


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class JstgOnlySimdIntDiv(unittest.TestCase):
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

    def test_native_scalar_then_jstg_only_SIMD_O1(self):
        # Resolve ALL required setup before any execution; there is no later
        # missing-selector skip after the independent model has actually run.
        native = self._required("GHC_JVM_INTDIV_NATIVE_GHC")
        candidate = self._required("GHC_JVM_FRONTEND_BIN")
        classes = self._required("GHC_JVM_INTDIV_CHECK_CLASSES", directory=True)
        raw_cmd = demo.need_cmd(self)
        cmd = Path(shutil.which(raw_cmd) or raw_cmd).absolute()
        self.assertTrue(cmd.is_file(), f"installed command missing: {cmd}")
        home = cmd.parent.parent.resolve()
        driver_path = home / "libexec/ghc-jvm/ghc_jvm.py"
        driver = load_installed_driver("installed_driver_for_simd_intdiv", driver_path)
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
        self.assertTrue(ORACLE.is_file(),
                        f"protected dense TSV missing: {ORACLE}; bind the retained capture, do not regenerate it")
        self.assertEqual(sha(ORACLE), ORACLE_SHA256, "protected scalar oracle changed")
        expected = ORACLE.read_bytes()
        rows = expected.decode("ascii").splitlines()
        self.assertEqual(rows[0], "kind\twidth\tsigned\tlanes\tbase\tlane\tx\ty\tq\tr")
        self.assertEqual(len(rows), 1681)
        rowsets = {}
        for row in rows[1:]:
            columns = row.split("\t")
            self.assertEqual(len(columns), 10)
            kind, lanes, base, lane = columns[0], int(columns[3]), int(columns[4]), int(columns[5])
            self.assertIn(base, (0, 1, 2, 3))
            self.assertNotEqual(int(columns[7]), 0, "zero divisor in protected dense corpus")
            key = (kind, base)
            if key not in rowsets:
                rowsets[key] = (lanes, [])
            self.assertEqual(rowsets[key][0], lanes)
            rowsets[key][1].append(lane)
        self.assertEqual(len(rowsets), 96)
        acknowledgements = []
        for (kind, base), (lanes, seen) in rowsets.items():
            self.assertEqual(seen, list(range(lanes)))
            acknowledgements.append(f"ok {kind}/base {base}: {2 * lanes} selectors agree\n")
        self.assertEqual(sum(lanes * 2 for lanes, _ in rowsets.values()), 3360)
        checker_expected = ("".join(acknowledgements)
            + "vecintdiv-dense PASS rowsets=96 selectors=3360 rows=1680\n").encode("ascii")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "simd-intdiv-")
        tmp = demo.fresh_work(self, "simd-intdiv-tmp-")
        owned_home = demo.fresh_work(self, "simd-intdiv-home-")
        self.addCleanup(shutil.copytree, work, logdir / "artifacts", dirs_exist_ok=True)
        (work / "recorded-dense.tsv").write_bytes(expected)
        (work / "checker.expected.stdout").write_bytes(checker_expected)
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
        protected_hashes = {str(FIXTURES / name): sha(FIXTURES / name) for name in (*MODEL, *SIMD)}
        for name in MODEL:
            shutil.copy2(FIXTURES / name, modeldir / name)
        # Snapshot ONLY the two existing checker class families, so no stale
        # production class from an external build root can shadow the install.
        class_hashes = {}
        for stem in CLASS_STEMS:
            base = classes / (stem + ".class")
            self.assertTrue(base.is_file(), f"prebuilt checker/bridge missing: {base}; no build fallback")
            source = classes / stem
            for path in source.parent.glob(source.name + "*.class"):
                relative = path.relative_to(classes)
                target = checkdir / relative
                target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(path, target)
                class_hashes[str(path)] = sha(target)
        binding = {"install_home": str(home), "candidate": str(candidate),
            "native_ghc": str(native), "check_classes": str(classes),
            "library_used_for_program": False, "protected_sources": protected_hashes,
            "oracle_sha256": ORACLE_SHA256, "checker_classes": class_hashes,
            "files": {str(p): sha(p) for p in [driver_path, native, candidate, java,
                tools["frontend"], tools["compiler_jar"], tools["rts_jar"], tools["bcprov_jar"],
                ROOT / "jvm/compiler/test/ghcjvm/compiler/VecIntDivDenseHaskellCheck.java",
                ROOT / "jvm/compiler/test/ghcjvm/rts/VecIntDivSelectBridge.java"]}}
        (logdir / "bindings.json").write_text(json.dumps(binding, indent=2, sort_keys=True) + "\n")
        # FIRST execution: compile/run independent scalar sources only. The
        # optional link path changes dependency lookup, never oracle semantics.
        binary = modeldir / "model-native"
        extra_link = []
        libdir = os.environ.get("GHC_JVM_INTDIV_NATIVE_LIBDIR")
        if libdir:
            self.assertTrue(Path(libdir).is_dir(), f"native libdir missing: {libdir}")
            extra_link = ["-L" + str(Path(libdir).resolve())]
        self._step(logdir, "native-model-compile", [native, "--make", "-O1",
            "-fforce-recomp", "-outputdir", modeldir / "ghc", "-o", binary,
            modeldir / MODEL[1], *extra_link], modeldir, frontend_env)
        fresh = self._run(logdir, "native-model-run", [str(binary)],
            jvm_sandbox.native_inputs(binary), None, owned_home, timeout=60)
        fresh_oracle = work / "fresh-model.out"
        fresh_oracle.write_bytes(fresh)
        self.assertEqual(fresh, expected, f"fresh scalar model differs from protected oracle\nlog: {logdir}")
        self.assertEqual(sha(fresh_oracle), ORACLE_SHA256)
        version = self._step(logdir, "native-version", [native, "--numeric-version"], work, env)
        ghc_version = version.stdout.decode().strip()
        self._step(logdir, "java-version", [java, "-version"], work, env)
        first = (logdir / "java-version.stderr.bin").read_bytes().splitlines()[0].decode()
        self.assertRegex(first, r'version "25(?:[.\"]|$)')
        for name in SIMD:
            shutil.copy2(FIXTURES / name, simddir / name)
        jstg = work / "jstg"
        jstg.mkdir()
        self._step(logdir, "frontend", [candidate, "--jstg-only", "--jstg-out", jstg,
            "-O1", "-no-link", "-outputdir", work / "frontend-ghc", "-i" + str(simddir),
            *[simddir / name for name in SIMD]], work, frontend_env)
        docs = sorted(jstg.glob("*.jstg.json"))
        parsed = [json.loads(path.read_bytes()) for path in docs]
        self.assertEqual(sorted(d["module"]["name"] for d in parsed),
                         ["VecIntDivDenseSelect", "VecIntDivVector"])
        for document in parsed:
            self.assertEqual(document["producer"]["frontend"], PRODUCER)
            self.assertEqual(document["producer"]["ghc"], ghc_version)
            self.assertEqual(document["opt"], "-O1")
            self.assertEqual(document["version"], "2.2-draft")
            self.assertEqual(document["profile"]["jstg_abi"], "jstg-2.2-draft")
            self.assertEqual(document["profile"]["word_bits"], 64)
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
                             jdk, owned_home, timeout=120)
        # The maintained checker performs all 3,360 scalar-vs-vector lane
        # comparisons internally; its public stdout is acknowledgements.
        self.assertEqual(observed, checker_expected,
                         f"dense 1680-row/3360-selector checker output\nlog: {logdir}")
        self.assertEqual({path: sha(Path(path)) for path in protected_hashes}, protected_hashes)
        self.assertEqual(sha(ORACLE), ORACLE_SHA256)


if __name__ == "__main__":
    unittest.main()
