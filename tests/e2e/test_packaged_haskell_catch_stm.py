#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Packaged catchSTM# acceptance using the unchanged R5 Haskell fixtures.

Execution evidence comes from the integrator's bounded qualification window;
source-only author checks do not establish runtime acceptance. Method order runs
pinned native -O0/-O1 against the protected four-row oracle before installed JVM -O1.
JVM -O0 requires GHC_JVM_CATCH_STM_O0=1 after -O1 qualification.

Required explicit selectors (missing setup SKIPS, NOT ACCEPTANCE):
  GHC_JVM_CATCH_STM_NATIVE_GHC: matching pinned GHC 9.14 executable
  GHC_JVM_CATCH_STM_INSTALL_HOME: accepted installed CLI prefix
Optional GHC_JVM_CATCH_STM_NATIVE_LIBDIR supplies a pinned libiconv -L path.

CatchStmNativeMain.hs is copied byte-for-byte as Main.hs beside CatchStmEntry.hs.
Its actual main prints success, handler-discards, handler-writes and retry-bypass.
No generated Haskell, custom compiler pipeline or function-level fallback is used.
The relocated JAR uses plain java -jar and the shipped Reexec default -Xmx1g;
the test adds no JVM options and does not change the project heap cap.
Runtime programs use owned deny-default sandboxes, CPU60/wall120, with exact
oracle bytes, empty stderr and status0. Compilers use bounded procgroup runs.
Scope: deterministic single-threaded nested success merge, child-write discard,
handler writes and retry bypass. No races, async STM or broad compatibility claim.

Artifacts/logs survive cleanup. The real CLI normally removes its consumed
intermediate JSTG and program.jar; that limitation is recorded explicitly.
Run with pinned Nix tools active and the shared heavy lease held:
  python3 -B tests/e2e/test_packaged_haskell_catch_stm.py -v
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
SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_catch_stm", ROOT / "tests/e2e/test_source_to_jar_demo.py")
assert SPEC is not None and SPEC.loader is not None
demo = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = demo
SPEC.loader.exec_module(demo)
import jvm_sandbox  # noqa: E402 -- demo adds the maintained scripts directory

FIXTURES = ROOT / "tests/primops/fixtures/catch-stm"
SOURCE_SHA256 = {
    "CatchStmEntry.hs": "4dd589cae208d8171b3433bf5f71e7c455c8adf7ccb2f3dfe697cd4f74881721",
    "CatchStmNativeMain.hs": "b3c8b0e4ad3de882b9e8b0f2f5c62926da30243a27cb9f0300d1bf18763ebfb5",
    "expected.txt": "49e48bd98257bb0404dc6fb0d1dd0b6901a943c8a8ff033a59829046665d887c",
}
ORACLE = FIXTURES / "expected.txt"
GHC_SOURCE_REVISION = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
ENTRY_PATH = "META-INF/ghcjvm/entry.json"


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class PackagedHaskellCatchStm(unittest.TestCase):
    maxDiff = 4096

    def _required(self, variable):
        raw = os.environ.get(variable)
        if not raw:
            self.skipTest(f"SKIP (NOT ACCEPTANCE): set {variable} to the bound tool/install")
        path = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(path.exists(), f"missing bound {variable}: {path}")
        return path

    def _work(self, suffix):
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, f"catch-stm-{suffix}-")
        tmp = demo.fresh_work(self, "catch-stm-tmp-")
        owned_home = demo.fresh_work(self, "catch-stm-home-")
        # Register retention last among fresh_work cleanups: LIFO copies the
        # evidence before owned directories are removed, including on failure.
        self.addCleanup(shutil.copytree, work, logdir / "artifacts", dirs_exist_ok=True)
        self._assert_protected_sources()
        self._expected = ORACLE.read_bytes()
        for name, target in (("CatchStmEntry.hs", "CatchStmEntry.hs"),
                             ("CatchStmNativeMain.hs", "Main.hs"),
                             ("expected.txt", "expected.txt")):
            shutil.copy2(FIXTURES / name, work / target)
            self.assertEqual(sha(work / target), SOURCE_SHA256[name])
        self.addCleanup(self._assert_protected_sources)
        return logdir, work, owned_home, demo.clean_env(tmpdir=tmp, homedir=owned_home)

    def _run(self, logdir, argv, readable, jdk, owned_home):
        observed = {}

        def started(proc, work):
            observed["cwd"] = work
            shutil.copy2(work.parent / "profile.sb", logdir / "run.sb")
            (logdir / "run.process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\ncwd={work}\n")

        record = jvm_sandbox.launch(
            argv, readable=readable, jdk=jdk, cpu_seconds=60, timeout=120,
            env_extra={"HOME": str(owned_home)}, started=started)
        demo.write_run_log(logdir, "run", argv=argv, cwd=observed["cwd"],
                           returncode=record.status, stdout=record.stdout, stderr=record.stderr)
        (logdir / "run.status.json").write_text(json.dumps({
            "ended": record.ended, "fatal_error_report": record.fatal_error_report,
            "sandbox_work_removed": not observed["cwd"].exists()}) + "\n")
        self.assertFalse(observed["cwd"].exists(), f"sandbox work remains\nlog: {logdir}")
        self.assertIsNone(record.ended, f"run ended: {record.ended}\nlog: {logdir}")
        self.assertIsNone(record.fatal_error_report, f"fatal JVM report\nlog: {logdir}")
        self.assertEqual(record.status, 0, f"run status={record.status}\nlog: {logdir}")
        self.assertEqual(record.stdout, self._expected, f"stdout={record.stdout!r}\nlog: {logdir}")
        self.assertEqual(record.stderr, b"", f"stderr={record.stderr!r}\nlog: {logdir}")

    def _metadata(self, jar, logdir):
        with zipfile.ZipFile(jar) as archive:
            raw = archive.read(ENTRY_PATH)
            entry = json.loads(raw)
            (logdir / "compiler.entry.json").write_bytes(raw)
            manifest = archive.read("META-INF/MANIFEST.MF")
            (logdir / "manifest.mf").write_bytes(manifest)
            self.assertIn(b"Main-Class: ghcjvm.rts.JarMain", manifest)
            manifests = []
            for name in archive.namelist():
                if name.endswith(".link.json"):
                    payload = archive.read(name)
                    manifests.append(json.loads(payload))
                    dest = logdir / "link-manifests" / name.replace("/", "__")
                    dest.parent.mkdir(parents=True, exist_ok=True)
                    dest.write_bytes(payload)
        self.assertEqual(entry, {"declaring_module": "Main", "entry": {
            "entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"},
            "io": True, "schema": 1})
        key = lambda ident: json.dumps(ident, sort_keys=True)
        bindings = {key(b["id"]): b for m in manifests for b in m["bindings"]}
        self.assertIn(key(entry["entry"]), bindings, "compiler-recorded root missing")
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
                pending.extend(bindings[identity]["refs"])
        self.assertTrue(wrapped, "compiler-recorded root must retain runMainIO")

    def _assert_protected_sources(self):
        self.assertEqual({name: sha(FIXTURES / name) for name in SOURCE_SHA256},
                         SOURCE_SHA256, "protected catchSTM source/oracle changed")

    def _native(self, opt):
        ghc = self._required("GHC_JVM_CATCH_STM_NATIVE_GHC")
        self.assertTrue(ghc.is_file(), f"native GHC missing: {ghc}")
        logdir, work, owned_home, env = self._work("native")
        binary = work / "catch-stm-native"
        extra_link = []
        libdir = os.environ.get("GHC_JVM_CATCH_STM_NATIVE_LIBDIR")
        if libdir:
            path = Path(libdir).resolve()
            self.assertTrue(path.is_dir(), f"native libdir missing: {path}")
            extra_link = ["-L" + str(path)]
        (logdir / "bindings.json").write_text(json.dumps({
            "native_ghc": str(ghc), "native_ghc_sha256": sha(ghc), "opt": opt,
            "ghc_source_revision": GHC_SOURCE_REVISION,
            "native_profile": "pinned GHC9.14 default non-threaded 64-bit",
            "protected_sources": SOURCE_SHA256, "extra_link": extra_link,
            "owned_sources": {name: sha(work / name) for name in ("Main.hs", "CatchStmEntry.hs")},
            "oracle_sha256": SOURCE_SHA256["expected.txt"]}, indent=2) + "\n")
        version = demo.run_child(self, logdir, "native-version", [str(ghc), "--numeric-version"],
                                 work, 60, env)
        self.assertEqual(version.returncode, 0, f"native version failed\nlog: {logdir}")
        self.assertEqual(version.stdout.strip(), b"9.14", "matching pinned GHC required")
        # Preserve the native default: no -threaded or RTS options. Retry has
        # a successful right arm; these four entries do not require parking.
        result = demo.run_child(self, logdir, "native-compile", [str(ghc), "--make", opt,
            "-fforce-recomp", "-outputdir", str(work / "ghc"), "Main.hs", "CatchStmEntry.hs",
            "-o", str(binary), *extra_link], work, 120, env)
        self.assertEqual(result.returncode, 0, f"native compile failed\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        demo.retain_build(logdir, "native-compile", binary, work / "Main.hs", work / "CatchStmEntry.hs")
        self._run(logdir, [str(binary)], jvm_sandbox.native_inputs(binary), None, owned_home)

    def _installed(self, opt):
        home = self._required("GHC_JVM_CATCH_STM_INSTALL_HOME")
        cmd = home / "bin/jvm-unknown-java25-ghc"
        lib = home / "libexec/ghc-jvm"
        driver = lib / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"installed command missing: {cmd}")
        self.assertEqual(sha(driver), sha(ROOT / "scripts/ghc_jvm.py"), "installed driver is stale")
        jdk = Path((lib / "jdk-home.txt").read_text().strip()).resolve()
        java = jdk / "bin/java"
        self.assertTrue(java.is_file(), f"recorded Java missing: {java}")
        logdir, work, owned_home, env = self._work("jvm")
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "CatchStm.jar"
        files = [cmd, driver, java, work / "Main.hs", work / "CatchStmEntry.hs", ORACLE,
            lib / "frontend/bin/ghc-jvm-frontend", lib / "jvm/ghc-jvm-compiler.jar",
            lib / "jvm/ghc-jvm-rts.jar", lib / "deps/bcprov-jdk18on-1.83.jar",
            lib / "frontend-tools-path.txt", lib / "validator-pythonpath.txt",
            lib / "schemas/jstg-v2.schema.json", lib / "jdk-home.txt",
            home / "share/ghc-jvm/bootlib.index.json"]
        for path in files:
            self.assertTrue(path.is_file(), f"bound installed input missing: {path}")
        (logdir / "bindings.json").write_text(json.dumps({
            "install_home": str(home), "jdk": str(jdk), "opt": opt,
            "ghc_source_revision": GHC_SOURCE_REVISION,
            "source_profile": "stable-ghc-9.14", "jstg_abi": "jstg-2.2-draft",
            "machine_model": "jvm64", "word_bits": 64,
            "route": "actual installed bin CLI -> assembled java -jar",
            "protected_sources": SOURCE_SHA256,
            "intermediates": "normal installed CLI removes consumed JSTG and program.jar",
            "files": {str(path): sha(path) for path in files}}, indent=2) + "\n")
        result = demo.run_child(self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
                                work, demo.COMPILE_TIMEOUT, env)
        residue = [*Path(env["TMPDIR"]).glob("jvm-unknown-java25-*"),
                   *work.glob(jar.name + ".staging-*")]
        (logdir / "compile.cleanup.json").write_text(json.dumps({
            "owned_intermediate_residue": [str(path) for path in residue],
            "intermediate_documents_retained": False,
            "reason": "normal real installed CLI removes private intermediate directory"},
            indent=2) + "\n")
        self.assertEqual(residue, [], f"installed CLI left owned intermediates\nlog: {logdir}")
        self.assertEqual(result.returncode, 0, f"installed compile failed\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"compiled jar missing\nlog: {logdir}")
        demo.retain_build(logdir, "compile", jar, work / "Main.hs", work / "CatchStmEntry.hs")
        self._metadata(jar, logdir)
        elsewhere = demo.fresh_work(self, "catch-stm-run-")
        copied = elsewhere / "CatchStm.jar"
        shutil.copy2(jar, copied)
        self.addCleanup(shutil.copytree, elsewhere, logdir / "relocated", dirs_exist_ok=True)
        version = demo.run_child(self, logdir, "java-version", [str(java), "-version"],
                                 work, 60, env)
        self.assertEqual(version.returncode, 0, f"Java version failed\nlog: {logdir}")
        self.assertRegex(version.stderr.decode().splitlines()[0], r'version "25(?:[.\"]|$)')
        self._run(logdir, [str(java), "-jar", str(copied)], [copied], jdk, owned_home)

    def test_01_native_O0(self):
        self._native("-O0")

    def test_02_native_O1(self):
        self._native("-O1")

    def test_03_installed_O1(self):
        self._installed("-O1")

    def test_04_installed_O0(self):
        if os.environ.get("GHC_JVM_CATCH_STM_O0") != "1":
            self.skipTest("SKIP (NOT ACCEPTANCE): set GHC_JVM_CATCH_STM_O0=1 after JVM O1 qualification")
        self._installed("-O0")


if __name__ == "__main__":
    unittest.main()
