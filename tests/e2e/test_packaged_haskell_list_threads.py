#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Source-only public-base listThreads live-cohort acceptance preparation.

Native O0/O1 captures already exist for the unchanged fixture. This maintained
consumer is UNRUN: fresh native and packaged JVM acceptance remain owed to the
bound supervised window. Missing selectors skip loudly, never acceptance.

Scope: three live MVar-gated children, exact cohort delta and membership. No
DONE-retention, dropped-holder, array-lifetime, multicaps or fairness claim.
The ready handshakes prove the children remain alive, not physical parking.

Selectors: GHC_JVM_LIST_THREADS_NATIVE_GHC (pinned native GHC),
GHC_JVM_LIST_THREADS_INSTALL_HOME (bound install), and optional
GHC_JVM_LIST_THREADS_O0=1 after JVM O1 qualification. Run native O0/O1 first,
then installed O1 and opt-in O0. Existing helpers enforce owned HOME/TMPDIR/cwd,
deny-default no-network runtime profiles, CPU60/wall120 and compiler process
group timeouts. Only the jar is copied to the JVM run location; invocation is
plain java -jar with the compiler-recorded entry/runMainIO path preserved.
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
    "source_to_jar_demo_for_list_threads", ROOT / "tests/e2e/test_source_to_jar_demo.py")
assert SPEC is not None and SPEC.loader is not None
demo = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = demo
SPEC.loader.exec_module(demo)
import jvm_sandbox  # noqa: E402 -- demo adds the maintained scripts directory

FIXDIR = ROOT / "tests/primops/fixtures/threadobserve"
FIXTURE = FIXDIR / "ListThreadsMulti.hs"
SOURCE = """-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: multi-fiber enumeration (main + 3 children).
--
-- Barrier discipline: every child signals readiness, then blocks on the
-- release gate (alive, never DONE) while main enumerates. No producer
-- wait: the observation requires no child completion, so finished-thread
-- latitude (pinned may-or-may-not) never arises for the observed cohort.
--
-- Only the cohort delta and membership are printed: the native baseline
-- includes RTS system threads with no JVM counterpart, so absolute
-- counts cannot agree across targets. A major GC before the baseline
-- snapshot settles any collectible finished thread, so the delta is
-- exact by construction rather than by luck. Order is unspecified, so
-- membership (not position) is observed.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (replicateM, replicateM_)
import GHC.Conc (listThreads)
import System.Mem (performGC)

nChildren :: Int
nChildren = 3

main :: IO ()
main = do
  ready <- newEmptyMVar
  gate <- newEmptyMVar
  done <- newEmptyMVar
  let child = do
        putMVar ready ()
        takeMVar gate
        putMVar done ()
  performGC
  base <- length <$> listThreads
  tids <- replicateM nChildren (forkIO child)
  replicateM_ nChildren (takeMVar ready)
  snap <- listThreads
  print (length snap - base)
  print (all (`elem` snap) tids)
  replicateM_ nChildren (putMVar gate ())
  replicateM_ nChildren (takeMVar done)
"""
EXPECTED = b"3\nTrue\n"  # Unchanged protected native O0/O1 capture.
EXPECTED_SHA256 = "39fc30a2bf97d114f9524640ab5eed623ab480eddddbc2178eda79bb7b7930da"
EXPECTED_FILES = {opt: FIXDIR / "expected" / f"ListThreadsMulti-{opt[1:]}.out"
                  for opt in ("-O0", "-O1")}
ENTRY_PATH = "META-INF/ghcjvm/entry.json"


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class PackagedHaskellListThreads(unittest.TestCase):
    maxDiff = 4096

    def _required(self, variable):
        raw = os.environ.get(variable)
        if not raw:
            self.skipTest(f"SKIP (NOT ACCEPTANCE): set {variable} to the bound tool/install")
        return Path(shutil.which(raw) or raw).resolve()

    def _work(self, suffix):
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, f"list-threads-{suffix}-")
        tmp = demo.fresh_work(self, "list-threads-tmp-")
        owned_home = demo.fresh_work(self, "list-threads-home-")
        demo.install_fixture(self, FIXTURE, work / "Main.hs", SOURCE)
        self.addCleanup(shutil.copytree, work, logdir / "artifacts", dirs_exist_ok=True)
        for opt, path in EXPECTED_FILES.items():
            self.assertTrue(path.is_file(), f"protected native capture missing: {path}")
            self.assertEqual(sha(path), EXPECTED_SHA256, f"protected native capture changed: {path}")
            self.assertEqual(path.read_bytes(), EXPECTED, f"native capture bytes differ: {path}")
            shutil.copy2(path, work / f"native-{opt[1:]}.expected.out")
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
            "ended": record.ended, "fatal_error_report": record.fatal_error_report}) + "\n")
        self.assertIsNone(record.ended, f"run ended: {record.ended}\nlog: {logdir}")
        self.assertEqual(record.status, 0, f"run status={record.status}\nlog: {logdir}")
        self.assertEqual(record.stdout, EXPECTED, f"stdout={record.stdout!r}\nlog: {logdir}")
        self.assertEqual(record.stderr, b"", f"stderr={record.stderr!r}\nlog: {logdir}")
        for path in EXPECTED_FILES.values():
            self.assertEqual(sha(path), EXPECTED_SHA256, f"protected capture changed during run: {path}")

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

    def _native(self, opt):
        ghc = self._required("GHC_JVM_LIST_THREADS_NATIVE_GHC")
        self.assertTrue(ghc.is_file(), f"native GHC missing: {ghc}")
        logdir, work, owned_home, env = self._work("native")
        binary = work / "list-threads-native"
        (logdir / "bindings.json").write_text(json.dumps({
            "native_ghc": str(ghc), "native_ghc_sha256": sha(ghc), "opt": opt,
            "source_sha256": sha(work / "Main.hs"),
            "protected_native_outputs": {str(p): sha(p) for p in EXPECTED_FILES.values()}}, indent=2) + "\n")
        # Match the protected capture: threaded native RTS with no -N override.
        result = demo.run_child(self, logdir, "native-compile", [str(ghc), opt, "-threaded",
            "-fforce-recomp", "-outputdir", str(work / "ghc"), "Main.hs", "-o", str(binary)],
            work, demo.COMPILE_TIMEOUT, env)
        self.assertEqual(result.returncode, 0, f"native compile failed\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        self._run(logdir, [str(binary)], jvm_sandbox.native_inputs(binary), None, owned_home)

    def _installed(self, opt):
        home = self._required("GHC_JVM_LIST_THREADS_INSTALL_HOME")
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
        jar = work / "ListThreads.jar"
        receipt = home / "share/ghc-jvm/validation-receipt.json"
        (logdir / "bindings.json").write_text(json.dumps({
            "install_home": str(home), "jdk": str(jdk), "opt": opt,
            "protected_native_outputs": {str(p): sha(p) for p in EXPECTED_FILES.values()},
            "library_validation_receipt": {"path": str(receipt),
                                           "sha256": sha(receipt) if receipt.is_file() else None},
            "files": {str(p): sha(p) for p in [driver, java, work / "Main.hs",
                lib / "jvm/ghc-jvm-compiler.jar", lib / "jvm/ghc-jvm-rts.jar",
                lib / "frontend/bin/ghc-jvm-frontend", lib / "deps/bcprov-jdk18on-1.83.jar",
                home / "share/ghc-jvm/bootlib.index.json"]}}, indent=2) + "\n")
        # Exercise the installed CLI directly. It owns JSTG validation/receipt
        # reuse and scratch cleanup; final JAR metadata is retained below.
        result = demo.run_child(self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
                                work, demo.COMPILE_TIMEOUT, env)
        self.assertEqual(result.returncode, 0, f"installed compile failed\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"compiled jar missing\nlog: {logdir}")
        self._metadata(jar, logdir)
        elsewhere = demo.fresh_work(self, "list-threads-run-")
        copied = elsewhere / "ListThreads.jar"
        shutil.copy2(jar, copied)
        self._run(logdir, [str(java), "-jar", str(copied)], [copied], jdk, owned_home)

    def test_01_native_O0(self):
        self._native("-O0")

    def test_02_native_O1(self):
        self._native("-O1")

    def test_03_installed_O1(self):
        self._installed("-O1")

    def test_04_installed_O0(self):
        if os.environ.get("GHC_JVM_LIST_THREADS_O0") != "1":
            self.skipTest("SKIP (NOT ACCEPTANCE): set GHC_JVM_LIST_THREADS_O0=1 after JVM O1 qualification")
        self._installed("-O0")


if __name__ == "__main__":
    unittest.main()
