#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh scalar control for the separately marked conservative JSTG producer.

Composes existing installed CLI stages; no alternate compiler or entry shim.
Missing setup skips loudly and does not establish acceptance. Runtime evidence
is owed until an outer supervised run binds the install, candidate and oracle.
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


def load_module(name: str, path: Path):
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


demo = load_module("source_to_jar_demo_for_jstg_scalar",
                   ROOT / "tests/e2e/test_source_to_jar_demo.py")
import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

FIXTURE = ROOT / "tests/e2e/fixtures/jstg-only-scalar-consumer"
SOURCES = {
    "Main.hs": """-- SPDX-License-Identifier: Apache-2.0
module Main where

import ScalarSupport (greeting, plusOne)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  putStrLn greeting
  print (plusOne (length args))
  mapM_ putStrLn args
""",
    "ScalarSupport.hs": """-- SPDX-License-Identifier: Apache-2.0
module ScalarSupport (greeting, plusOne) where

{-# NOINLINE greeting #-}
greeting :: String
greeting = "jstg-only scalar"

{-# NOINLINE plusOne #-}
plusOne :: Int -> Int
plusOne n = n + 1
""",
}
PRODUCER = "ghc-jvm-frontend 0.1 (conservative-jstg-only)"
CASES = [([], b"jstg-only scalar\n1\n"),
         (["alpha", "beta"], b"jstg-only scalar\n3\nalpha\nbeta\n")]
ENTRY_PATH = "META-INF/ghcjvm/entry.json"


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def identifiers(value):
    """Read binding references without relying on GHC's numbered names."""
    if isinstance(value, dict):
        if value.get("entity") == "binding":
            yield value
        for child in value.values():
            yield from identifiers(child)
    elif isinstance(value, list):
        for child in value:
            yield from identifiers(child)


class JstgOnlyScalarConsumer(unittest.TestCase):
    maxDiff = 4096

    def _required(self, name: str) -> Path:
        raw = os.environ.get(name)
        if not raw:
            self.skipTest(f"SKIP (NOT ACCEPTANCE): set {name} to the bound tool")
        path = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(path.is_file(), f"missing {name}: {path}")
        return path

    def _setup(self):
        raw_cmd = demo.need_cmd(self)
        cmd = Path(shutil.which(raw_cmd) or raw_cmd).absolute()
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        home = cmd.parent.parent.resolve()
        driver_path = home / "libexec/ghc-jvm/ghc_jvm.py"
        self.assertTrue(driver_path.is_file(), f"missing installed driver: {driver_path}")
        driver = load_installed_driver("installed_driver_for_jstg_scalar", driver_path)
        tools, error = driver.discover_executable_tools(home)
        self.assertIsNone(error, error)
        boot, error = driver.load_bootlib_docs(tools["bootlib_index"])
        self.assertIsNone(error, error)
        candidate = self._required("GHC_JVM_FRONTEND_BIN")
        native = self._required("GHC_JVM_JSTG_SCALAR_NATIVE_GHC")
        jdk = Path(tools["jdk_home"].read_text(encoding="utf-8").strip()).resolve()
        java = jdk / "bin/java"
        self.assertTrue(java.is_file(), f"missing recorded Java: {java}")
        self.assertTrue(Path(jvm_sandbox.SANDBOX_EXEC).is_file(),
                        "deny-default sandbox-exec is required")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "jstg-scalar-")
        tmp = demo.fresh_work(self, "jstg-scalar-tmp-")
        owned_home = demo.fresh_work(self, "jstg-scalar-home-")
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        for name, expected in SOURCES.items():
            demo.install_fixture(self, FIXTURE / name, work / name, expected)
        # Cleanup is LIFO: preserve every intermediate, including failed stages,
        # before fresh_work removes the owned tree. Logs are outside that tree.
        self.addCleanup(shutil.copytree, work, logdir / "artifacts", dirs_exist_ok=True)
        bound = {"demo_command": str(cmd), "install_home": str(home),
                 "candidate_frontend": str(candidate), "native_ghc": str(native),
                 "jdk": str(jdk), "library_profile": json.loads(
                     tools["bootlib_index"].read_text(encoding="utf-8"))["profile"],
                 "files": {str(p): digest(p) for p in [driver_path, candidate, native, java,
                     tools["frontend"], tools["compiler_jar"], tools["rts_jar"],
                     tools["bcprov_jar"], tools["bootlib_index"], *[work / n for n in SOURCES]]}}
        (logdir / "bindings.json").write_text(json.dumps(bound, indent=2, sort_keys=True) + "\n")
        return driver, tools, boot, candidate, native, java, jdk, logdir, work, owned_home, env

    def _step(self, logdir, name, argv, cwd, env, *, require=True):
        result = demo.run_child(self, logdir, name, [str(x) for x in argv], cwd,
                                demo.COMPILE_TIMEOUT, env)
        if require:
            self.assertEqual(result.returncode, 0,
                             f"{name}: rc={result.returncode}\nlog: {logdir}")
        return result

    def _run(self, logdir, name, argv, readable, jdk, owned_home):
        observed = {}

        def started(proc, work):
            observed["cwd"] = work
            shutil.copy2(work.parent / "profile.sb", logdir / f"{name}.sb")
            (logdir / f"{name}.process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\ncwd={work}\n")

        record = jvm_sandbox.launch(
            argv, readable=readable, jdk=jdk, timeout=120, cpu_seconds=60,
            env_extra={"HOME": str(owned_home)}, started=started,
        )
        demo.write_run_log(logdir, name, argv=argv, cwd=observed["cwd"],
                           returncode=record.status, stdout=record.stdout, stderr=record.stderr)
        (logdir / f"{name}.status.json").write_text(json.dumps({
            "ended": record.ended, "fatal_error_report": record.fatal_error_report}) + "\n")
        self.assertIsNone(record.ended, f"{name}: {record.ended}\nlog: {logdir}")
        self.assertEqual(record.status, 0, f"{name}: rc={record.status}\nlog: {logdir}")
        self.assertEqual(record.stderr, b"", f"{name}: stderr\nlog: {logdir}")
        return record.stdout

    def _exercise(self, opt):
        (driver, tools, boot, candidate, native, java, jdk, logdir, work,
         owned_home, env) = self._setup()
        dirs, error = driver.read_frontend_tools(tools["validator_home"])
        self.assertIsNone(error, error)
        frontend_env = {**env, "PATH": os.pathsep.join([*dirs, env.get("PATH", "")])}
        validator_env = dict(env)
        recorded = tools["validator_pythonpath"].read_text(encoding="utf-8").strip()
        if recorded:
            validator_env["PYTHONPATH"] = recorded
        self._step(logdir, "java-version", [java, "-version"], work, env)
        version = (logdir / "java-version.stderr.bin").read_bytes().splitlines()[0]
        self.assertRegex(version.decode(), r'version "25(?:[.\"]|$)')
        native_version = self._step(logdir, "native-version", [native, "--numeric-version"], work, env)
        ghc_version = native_version.stdout.decode().strip()
        library_profile = json.loads(tools["bootlib_index"].read_bytes())["profile"]
        self.assertEqual(ghc_version, library_profile["ghc_version"],
                         "native GHC version differs from accepted library snapshot")
        # All GHC intermediates, source imports and scratch live in this fresh
        # owned tree. Candidate mode may still invoke the native assembler.
        jstg = work / "jstg"
        jstg.mkdir()
        self._step(logdir, "frontend", [candidate, "--jstg-only", "--jstg-out", jstg,
            opt, "-no-link", "-outputdir", work / "frontend-ghc", "-i" + str(work),
            work / "Main.hs"], work, frontend_env)
        docs = sorted(jstg.glob("*.jstg.json"))
        parsed = [json.loads(p.read_bytes()) for p in docs]
        self.assertEqual(sorted(d["module"]["name"] for d in parsed), ["Main", "ScalarSupport"])
        for document in parsed:
            self.assertEqual(document["producer"]["frontend"], PRODUCER)
            self.assertEqual(document["producer"]["ghc"], ghc_version)
            self.assertEqual(document["opt"], opt)
        (logdir / "user-profiles.json").write_text(json.dumps([
            {k: d[k] for k in ("module", "producer", "profile", "opt")} for d in parsed], indent=2) + "\n")
        # Validate fresh source docs unconditionally. Reuse a library receipt
        # only against its accepted snapshot producer, never the candidate.
        self._step(logdir, "validator-user", [sys.executable, "-B", "-m", "jstg2", *docs],
                   tools["validator_home"], validator_env)
        before = driver.docs_fingerprint([str(p) for p in boot])
        receipt = tools["bootlib_index"].parent / "validation-receipt.json"
        reuse = self._step(logdir, "receipt-reuse", [sys.executable, "-B",
            tools["validator_home"] / "demo_bootlib_index.py", "reuse", "--index",
            tools["bootlib_index"], "--receipt", receipt, "--frontend", tools["frontend"],
            "--validator-home", tools["validator_home"]], tools["validator_home"],
            validator_env, require=False)
        if reuse.returncode != 0:
            self._step(logdir, "validator-full", [sys.executable, "-B", "-m", "jstg2",
                *boot, *docs], tools["validator_home"], validator_env)
        self.assertIsNotNone(before, "library documents unreadable")
        self.assertEqual(driver.docs_fingerprint([str(p) for p in boot]), before,
                         "library documents changed during validation")
        program = work / "program.jar"
        jar = work / "Scalar.jar"
        cp = os.pathsep.join(str(tools[k]) for k in ("compiler_jar", "rts_jar", "bcprov_jar"))
        self._step(logdir, "compiler", [*driver.jvm_build_argv(str(java), cp),
            "ghcjvm.compiler.Main", "--require-entry", "--jar", program, *boot, *docs],
            tools["validator_home"], env)
        with zipfile.ZipFile(program) as archive:
            entry_bytes = archive.read(ENTRY_PATH)
            entry = json.loads(entry_bytes)
            (logdir / "compiler.entry.json").write_bytes(entry_bytes)
            for name in archive.namelist():
                if name.endswith(".link.json"):
                    dest = logdir / "link-manifests" / name.replace("/", "__")
                    dest.parent.mkdir(parents=True, exist_ok=True)
                    dest.write_bytes(archive.read(name))
        # This asserts the compiler's observation; no entry is supplied to it.
        self.assertEqual(entry, {"declaring_module": "Main", "entry": {
            "entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"},
            "io": True, "schema": 1})
        main_doc = next(d for d in parsed if d["module"]["name"] == "Main")
        roots = [b for item in main_doc["bindings"] if item["kind"] == "bind"
                 for b in item["binds"] if b["binder"]["id"] == entry["entry"]]
        self.assertEqual(len(roots), 1, "recorded entry must exist in fresh Main JSTG")
        # GHC can put the wrapper behind local aliases. Follow actual identities
        # from the recorded root; never assume a particular numbered binding.
        key = lambda ident: json.dumps(ident, sort_keys=True)
        bindings = {key(b["binder"]["id"]): b for d in parsed for item in d["bindings"]
                    if item["kind"] == "bind" for b in item["binds"]}
        pending, seen, wrapped = [entry["entry"]], set(), False
        while pending:
            ident = pending.pop()
            identity = key(ident)
            if identity in seen:
                continue
            seen.add(identity)
            if (ident.get("module") in ("GHC.Internal.TopHandler", "GHC.TopHandler")
                    and ident.get("name", "").startswith("runMainIO")):
                wrapped = True
            if identity in bindings:
                pending.extend(identifiers(bindings[identity]["rhs"]))
        self.assertTrue(wrapped, "fresh compiler-recorded entry must reach runMainIO")
        self._step(logdir, "assembly", [*driver.jvm_build_argv(str(java), cp,
            ["--enable-native-access=ALL-UNNAMED"]), "ghcjvm.compiler.AssembleExecutable",
            "--program", program, "--rts", tools["rts_classes"], "--dep", tools["bcprov_jar"],
            "--native", tools["nativedir"], "--licenses", tools["licenses"], "--out", jar],
            tools["validator_home"], env)
        with zipfile.ZipFile(jar) as archive:
            self.assertEqual(archive.read(ENTRY_PATH), entry_bytes)
            manifest = archive.read("META-INF/MANIFEST.MF")
            (logdir / "assembled.manifest").write_bytes(manifest)
            self.assertIn(b"Main-Class: ghcjvm.rts.JarMain", manifest)
        binary = work / "scalar-native"
        self._step(logdir, "native-compile", [native, "--make", "-fforce-recomp", opt,
            "-outputdir", work / "native-ghc", "-i" + str(work), work / "Main.hs", "-o", binary],
            work, frontend_env)
        native_inputs = jvm_sandbox.native_inputs(binary)
        for index, (args, expected) in enumerate(CASES):
            native_out = self._run(logdir, f"native-run-{index}", [str(binary), *args],
                                   native_inputs, None, owned_home)
            self.assertEqual(native_out, expected, f"native stdout\nlog: {logdir}")
            # The maintained demo leg 06 uses this same launch seam. JarMain's
            # genuine execv supplies its own signal grant and lease defaults;
            # the user path remains plain java -jar, with no runtime overrides.
            argv = [str(java), "-jar", str(jar), *args]
            actual = self._run(logdir, f"jvm-run-{index}", argv, [jar], jdk, owned_home)
            self.assertEqual(actual, expected, f"JVM stdout\nlog: {logdir}")
            self.assertEqual(actual, native_out, f"scalar differential\nlog: {logdir}")

    def test_O1(self):
        self._exercise("-O1")

    def test_O0(self):
        if os.environ.get("GHC_JVM_JSTG_SCALAR_O0") != "1":
            self.skipTest("SKIP (NOT ACCEPTANCE): set GHC_JVM_JSTG_SCALAR_O0=1 for -O0")
        self._exercise("-O0")


if __name__ == "__main__":
    unittest.main()
