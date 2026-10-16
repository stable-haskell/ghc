#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Source-only acceptance for the existing two-instruction BCO dialect.

All native/JVM executions are UNRUN. The predefined 10-byte contract comes
from the unchanged bco0 README/source, not a claimed prior native capture.
Fresh pinned-native O0/O1 runs must establish the independent differential
before installed JVM O1 and explicit opt-in O0 qualification.

Only PUSH_G 0; ENTER, newBCO#/mkApUpd0#, and the existing two NOINLINE value
consumers are in scope. General BCO interpretation remains held. The staged
pointer-sharing/probeEntry cases are not executed or claimed here.

Required selectors: GHC_JVM_BCO_NATIVE_GHC and GHC_JVM_BCO_INSTALL_HOME.
GHC_JVM_BCO_O0=1 enables the separately selected installed O0 leg.
Missing setup skips loudly and is NOT acceptance. With Root's heavy lease
and the pinned Nix environment active, run in this order:

  python3 -B tests/e2e/test_packaged_haskell_bco.py -f \
    PackagedHaskellBco.test_01_native_O0 PackagedHaskellBco.test_02_native_O1
  python3 -B tests/e2e/test_packaged_haskell_bco.py \
    PackagedHaskellBco.test_03_installed_O1
  GHC_JVM_BCO_O0=1 python3 -B tests/e2e/test_packaged_haskell_bco.py \
    PackagedHaskellBco.test_04_installed_O0

The real installed CLI owns validation, receipt reuse and scratch cleanup.
No driver import/interception, alternate compiler path or extra validation
gate is used. Final artifacts and metadata are retained, not intermediate
JSTG that the normal CLI deliberately cleans up.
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
    "source_to_jar_demo_for_bco", ROOT / "tests/e2e/test_source_to_jar_demo.py")
assert SPEC is not None and SPEC.loader is not None
demo = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = demo
SPEC.loader.exec_module(demo)
import jvm_sandbox  # noqa: E402 -- demo adds the maintained scripts directory

FIXDIR = ROOT / "tests/primops/fixtures/bco0"
# Destination Main.hs preserves the original module Main bytes. Its sibling
# Bco0Entry keeps its original name, so native/installed imports resolve alike.
SOURCES = {
    "Main.hs": ("Bco0Main.hs", "f5d788997415b95534692728e6e4cca0653a8a93379bc34e4e69dfd2f7d8bbe8"),
    "Bco0Entry.hs": ("Bco0Entry.hs", "f6a3ea1ab02c8dfd5fbf6efac607b3228248f7f89b4e3e4ca9fab3aaa52d4178"),
}
EXPECTED = b"0 42\n1 42\n"  # Predefined contract; fresh native evidence is owed.
ENTRY_PATH = "META-INF/ghcjvm/entry.json"


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class PackagedHaskellBco(unittest.TestCase):
    maxDiff = 4096

    def _required(self, variable):
        raw = os.environ.get(variable)
        if not raw:
            self.skipTest(f"SKIP (NOT ACCEPTANCE): set {variable} to the bound tool/install")
        return Path(shutil.which(raw) or raw).resolve()

    def _work(self, suffix):
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, f"bco-{suffix}-")
        tmp = demo.fresh_work(self, "bco-tmp-")
        owned_home = demo.fresh_work(self, "bco-home-")
        self.addCleanup(shutil.copytree, work, logdir / "artifacts", dirs_exist_ok=True)
        for destination, (original, expected_sha) in SOURCES.items():
            source = FIXDIR / original
            self.assertTrue(source.is_file(), f"protected source missing: {source}")
            self.assertEqual(sha(source), expected_sha, f"protected source changed: {source}")
            shutil.copy2(source, work / destination)
            self.assertEqual(sha(work / destination), expected_sha, "source-copy drift")
        (work / "expected.stdout").write_bytes(EXPECTED)
        (work / "expected.provenance.txt").write_text(
            "Predefined bco0 README/source contract, not a prior native capture.\n"
            "Exactly 0 42 LF 1 42 LF (10 bytes). General BCO remains held.\n")
        return logdir, work, owned_home, demo.clean_env(tmpdir=tmp, homedir=owned_home)

    def _source_bindings(self, work):
        return {str(FIXDIR / original): {"sha256": expected_sha,
                    "copied_to": destination, "copy_sha256": sha(work / destination)}
                for destination, (original, expected_sha) in SOURCES.items()}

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
        for original, expected_sha in SOURCES.values():
            self.assertEqual(sha(FIXDIR / original), expected_sha, "protected source changed during run")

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
        ghc = self._required("GHC_JVM_BCO_NATIVE_GHC")
        self.assertTrue(ghc.is_file(), f"native GHC missing: {ghc}")
        logdir, work, owned_home, env = self._work("native")
        binary = work / "bco-native"
        (logdir / "bindings.json").write_text(json.dumps({
            "native_ghc": str(ghc), "native_ghc_sha256": sha(ghc), "opt": opt,
            "sources": self._source_bindings(work),
            "expected_stdout_sha256": hashlib.sha256(EXPECTED).hexdigest(),
            "expected_provenance": "predefined README/source contract; no prior capture claimed"},
            indent=2) + "\n")
        result = demo.run_child(self, logdir, "native-compile", [str(ghc), "--make", opt,
            "-fforce-recomp", "-outputdir", str(work / "ghc"), "-i" + str(work),
            "Main.hs", "-o", str(binary)], work, demo.COMPILE_TIMEOUT, env)
        self.assertEqual(result.returncode, 0, f"native compile failed\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        self._run(logdir, [str(binary)], jvm_sandbox.native_inputs(binary), None, owned_home)

    def _installed(self, opt):
        home = self._required("GHC_JVM_BCO_INSTALL_HOME")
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
        jar = work / "Bco.jar"
        receipt = home / "share/ghc-jvm/validation-receipt.json"
        (logdir / "bindings.json").write_text(json.dumps({
            "install_home": str(home), "jdk": str(jdk), "opt": opt,
            "sources": self._source_bindings(work),
            "expected_stdout_sha256": hashlib.sha256(EXPECTED).hexdigest(),
            "expected_provenance": "predefined README/source contract; independent native run owed first",
            "library_validation_receipt": {"path": str(receipt),
                                           "sha256": sha(receipt) if receipt.is_file() else None},
            "files": {str(p): sha(p) for p in [driver, java,
                lib / "jvm/ghc-jvm-compiler.jar", lib / "jvm/ghc-jvm-rts.jar",
                lib / "frontend/bin/ghc-jvm-frontend", lib / "deps/bcprov-jdk18on-1.83.jar",
                home / "share/ghc-jvm/bootlib.index.json"]}}, indent=2) + "\n")
        # The installed command owns validation/receipt reuse and scratch cleanup.
        result = demo.run_child(self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
                                work, demo.COMPILE_TIMEOUT, env)
        self.assertEqual(result.returncode, 0, f"installed compile failed\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"compiled jar missing\nlog: {logdir}")
        self._metadata(jar, logdir)
        elsewhere = demo.fresh_work(self, "bco-run-")
        copied = elsewhere / "Bco.jar"
        shutil.copy2(jar, copied)
        self._run(logdir, [str(java), "-jar", str(copied)], [copied], jdk, owned_home)

    def test_01_native_O0(self):
        self._native("-O0")

    def test_02_native_O1(self):
        self._native("-O1")

    def test_03_installed_O1(self):
        self._installed("-O1")

    def test_04_installed_O0(self):
        if os.environ.get("GHC_JVM_BCO_O0") != "1":
            self.skipTest("SKIP (NOT ACCEPTANCE): set GHC_JVM_BCO_O0=1 after JVM O1 qualification")
        self._installed("-O0")


if __name__ == "__main__":
    unittest.main()
