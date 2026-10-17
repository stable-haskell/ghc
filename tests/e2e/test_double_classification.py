#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Double classifier boundary lattice, native and installed packaged JVM.

Pinned native -O0/-O1 evidence is retained separately (receipt f3a5b76c).
Installed JVM qualification remains pending until the leased real CLI/JAR legs run.
GHC_JVM_FP_NATIVE_EVIDENCE may select that exact sealed baseline for the diff
case; native-only cases always compile and execute the pinned native GHC.

The explicit -O1 differential and retained-default JVM legs add no extra JVM
options. The native leg compiles a pure-Haskell oracle program with the
pinned native GHC: the oracle builds the same Doubles from the same Word64
bit patterns via castWord64ToDouble and classifies them with the pinned
base classifiers (isNaN, isInfinite, isDenormalized, isNegativeZero from
the pinned GHC.Float, finite as neither-NaN-nor-infinite). There is NO
test-owned C shim and NO duplicate symbols: the oracle program has no
foreign imports at all. Legs assert the pinned lattice bytes below, and
the diff leg asserts JVM stdout is byte-identical to native stdout.

The ten classifier rows are wired in the compiler/RTS. A compatible installed
prefix is still required. The test binds its actual resources without requiring
a Python driver or equality to a checkout script. The runtime uses plain java
-jar under CPU60/wall120, with relocated JAR and compiler-recorded IO entry."""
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
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_doubleclass",
    ROOT / "tests/e2e/test_source_to_jar_demo.py",
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

DOUBLECLASS_FIXTURE = (
    ROOT / "tests" / "e2e" / "fixtures" / "double-classification"
    / "DoubleClassify.hs"
)
DOUBLECLASS_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Double classifier fixture: prints one line per boundary-lattice value.
-- Each line is 16 lowercase hex digits, a space, then 5 digits in fixed
-- order: NaN Infinite Denormalized NegativeZero Finite ('?' if a call
-- returns anything other than 0 or 1). Doubles are built from raw Word64
-- bit patterns via castWord64ToDouble. RED-UNVERIFIED: source-only slice;
-- the coordinator builds and runs the e2e legs; no run result is claimed.
module Main (main) where

import Data.Word (Word64)
import GHC.Float (castWord64ToDouble)
import Numeric (showHex)

foreign import ccall unsafe "isDoubleNaN" c_isDoubleNaN :: Double -> Int
foreign import ccall unsafe "isDoubleInfinite" c_isDoubleInfinite :: Double -> Int
foreign import ccall unsafe "isDoubleDenormalized" c_isDoubleDenormalized :: Double -> Int
foreign import ccall unsafe "isDoubleNegativeZero" c_isDoubleNegativeZero :: Double -> Int
foreign import ccall unsafe "isDoubleFinite" c_isDoubleFinite :: Double -> Int

lattice :: [Word64]
lattice =
  [ 0x0000000000000000 -- +0
  , 0x8000000000000000 -- -0
  , 0x0000000000000001 -- min subnormal
  , 0x000FFFFFFFFFFFFF -- max subnormal
  , 0x8000000000000001 -- min subnormal, negative
  , 0x800FFFFFFFFFFFFF -- max subnormal, negative
  , 0x0010000000000000 -- min normal
  , 0x8010000000000000 -- min normal, negative
  , 0x7FEFFFFFFFFFFFFF -- max finite
  , 0xFFEFFFFFFFFFFFFF -- max finite, negative
  , 0x7FF0000000000000 -- +inf
  , 0xFFF0000000000000 -- -inf
  , 0x7FF8000000000000 -- quiet NaN
  , 0xFFF8000000000000 -- quiet NaN, negative
  , 0x7FF0000000000001 -- signaling NaN (quiet bit clear)
  , 0xFFF0000000000001 -- signaling NaN, negative
  , 0x3FF0000000000000 -- 1.0
  , 0xBFF0000000000000 -- -1.0
  , 0x4004000000000000 -- 2.5
  , 0x3FE0000000000000 -- 0.5
  ]

hex16 :: Word64 -> String
hex16 w = let s = showHex w "" in replicate (16 - length s) '0' ++ s

digit :: Int -> Char
digit 0 = '0'
digit 1 = '1'
digit _ = '?'

row :: Word64 -> String
row w =
  let d = castWord64ToDouble w
  in hex16 w ++ " "
    ++ [ digit (c_isDoubleNaN d)
       , digit (c_isDoubleInfinite d)
       , digit (c_isDoubleDenormalized d)
       , digit (c_isDoubleNegativeZero d)
       , digit (c_isDoubleFinite d)
       ]

main :: IO ()
main = mapM_ (putStrLn . row) lattice
"""
# Pure-Haskell native oracle: same lattice and output format as the
# fixture, classified with the pinned base Double classifiers. No foreign
# imports, no C shim, no duplicate symbols.
ORACLE_SRC = """-- SPDX-License-Identifier: Apache-2.0
-- | Native oracle for the double-classification lattice: prints the same
-- 16-hex-digit + 5-digit lines as the fixture, using only pinned base
-- classifiers. RED-UNVERIFIED: source-only slice; the coordinator builds
-- and runs the e2e legs; no run result is claimed.
module Main (main) where

import Data.Word (Word64)
import GHC.Float (castWord64ToDouble, isDenormalized, isNegativeZero)
import Numeric (showHex)

lattice :: [Word64]
lattice =
  [ 0x0000000000000000
  , 0x8000000000000000
  , 0x0000000000000001
  , 0x000FFFFFFFFFFFFF
  , 0x8000000000000001
  , 0x800FFFFFFFFFFFFF
  , 0x0010000000000000
  , 0x8010000000000000
  , 0x7FEFFFFFFFFFFFFF
  , 0xFFEFFFFFFFFFFFFF
  , 0x7FF0000000000000
  , 0xFFF0000000000000
  , 0x7FF8000000000000
  , 0xFFF8000000000000
  , 0x7FF0000000000001
  , 0xFFF0000000000001
  , 0x3FF0000000000000
  , 0xBFF0000000000000
  , 0x4004000000000000
  , 0x3FE0000000000000
  ]

hex16 :: Word64 -> String
hex16 w = let s = showHex w "" in replicate (16 - length s) '0' ++ s

bit :: Bool -> Char
bit False = '0'
bit True = '1'

row :: Word64 -> String
row w =
  let d = castWord64ToDouble w
      finite = not (isNaN d) && not (isInfinite d)
  in hex16 w ++ " "
    ++ [ bit (isNaN d)
       , bit (isInfinite d)
       , bit (isDenormalized d)
       , bit (isNegativeZero d)
       , bit finite
       ]

main :: IO ()
main = mapM_ (putStrLn . row) lattice
"""
DOUBLECLASS_OUT = (
    b"0000000000000000 00001\n"
    b"8000000000000000 00011\n"
    b"0000000000000001 00101\n"
    b"000fffffffffffff 00101\n"
    b"8000000000000001 00101\n"
    b"800fffffffffffff 00101\n"
    b"0010000000000000 00001\n"
    b"8010000000000000 00001\n"
    b"7fefffffffffffff 00001\n"
    b"ffefffffffffffff 00001\n"
    b"7ff0000000000000 01000\n"
    b"fff0000000000000 01000\n"
    b"7ff8000000000000 10000\n"
    b"fff8000000000000 10000\n"
    b"7ff0000000000001 10000\n"
    b"fff0000000000001 10000\n"
    b"3ff0000000000000 00001\n"
    b"bff0000000000000 00001\n"
    b"4004000000000000 00001\n"
    b"3fe0000000000000 00001\n"
)
assert len(DOUBLECLASS_OUT) == 460


class PackagedHaskellDoubleClassification(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_DOUBLECLASS_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_DOUBLECLASS_INSTALL_HOME "
                "to an install refreshed with the current double-classify "
                "RTS/compiler"
            )
        home = Path(raw).resolve()
        cmd = home / "bin/jvm-unknown-java25-ghc"
        libexec = home / "libexec/ghc-jvm"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        jdk = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk) / "bin/java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java

    def _assert_bindings(self, bindings):
        self.assertEqual({path: hashlib.sha256(Path(path).read_bytes()).hexdigest()
                          for path in bindings}, bindings, "installed resources changed")

    def _bind_install(self, home, cmd, java, logdir, opt, source):
        lib = home / "libexec/ghc-jvm"
        paths = [cmd, Path(java), source, DOUBLECLASS_FIXTURE, lib / "frontend/bin/ghc-jvm-frontend",
                 lib / "jvm/ghc-jvm-compiler.jar", lib / "jvm/ghc-jvm-rts.jar",
                 lib / "deps/bcprov-jdk18on-1.83.jar", lib / "jdk-home.txt",
                 lib / "frontend-tools-path.txt", lib / "schemas/jstg-v2.schema.json",
                 home / "share/ghc-jvm/bootlib.index.json"]
        # Record optional route-specific inputs, without requiring Python.
        for name in ["ghc_jvm.py", "validator-pythonpath.txt"]:
            if (lib / name).is_file(): paths.append(lib / name)
        receipt = home / "share/ghc-jvm/validation-receipt.json"
        if receipt.is_file(): paths.append(receipt)
        for name in ["native", "licenses", "jvm/rts"]:
            paths.extend(p for p in (lib / name).rglob("*") if p.is_file())
        for path in paths:
            self.assertTrue(path.is_file(), f"bound installed input missing: {path}")
        bound = {str(path): hashlib.sha256(path.read_bytes()).hexdigest() for path in paths}
        (logdir / "installed.bindings.json").write_text(json.dumps({
            "install_home": str(home), "opt": opt, "files": bound,
            "source_profile": "stable-ghc-9.14", "jstg_abi": "jstg-2.2-draft",
            "machine_model": "jvm64", "word_bits": 64,
            "ghc_source_revision": "2c2ebfa8a18a017f023d3681efc98e6731281abd",
            "route": "real installed bin CLI -> relocated plain java -jar",
            "intermediates": "normal CLI may remove consumed JSTG/program.jar"}, indent=2) + "\n")
        return bound

    def _metadata(self, jar, logdir):
        with zipfile.ZipFile(jar) as archive:
            raw = archive.read("META-INF/ghcjvm/entry.json")
            entry = json.loads(raw)
            (logdir / "compiler.entry.json").write_bytes(raw)
            manifest = archive.read("META-INF/MANIFEST.MF")
            (logdir / "manifest.mf").write_bytes(manifest)
            self.assertIn(b"Main-Class: ghcjvm.rts.JarMain", manifest)
            manifests = []
            for name in archive.namelist():
                if name.endswith(".link.json"):
                    data = archive.read(name)
                    manifests.append(json.loads(data))
                    target = logdir / "link-manifests" / name.replace("/", "__")
                    target.parent.mkdir(parents=True, exist_ok=True)
                    target.write_bytes(data)
        self.assertEqual(entry, {"declaring_module": "Main", "entry": {
            "entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"},
            "io": True, "schema": 1})
        key = lambda ident: json.dumps(ident, sort_keys=True)
        bindings = {key(b["id"]): b for m in manifests for b in m["bindings"]}
        self.assertIn(key(entry["entry"]), bindings)
        pending, seen, wrapped = [entry["entry"]], set(), False
        while pending:
            ident = pending.pop(); identity = key(ident)
            if identity in seen: continue
            seen.add(identity)
            if (ident.get("module") in ("GHC.Internal.TopHandler", "GHC.TopHandler")
                    and ident.get("name", "").startswith("runMainIO")): wrapped = True
            if identity in bindings: pending.extend(bindings[identity]["refs"])
        self.assertTrue(wrapped, "recorded Main entry must retain runMainIO")

    def _native_O1_reference(self):
        raw = os.environ.get("GHC_JVM_FP_NATIVE_EVIDENCE")
        if not raw:
            return self._run_native("-O1")
        root = Path(raw).resolve()
        def sha(path): return hashlib.sha256(path.read_bytes()).hexdigest()
        self.assertEqual(sha(root / "outcome.json"), "f3a5b76cd2dfeb9828cbd0b90ab1ca5232d20075d30adce441f384c765e7f1b2")
        self.assertEqual(sha(root / "SHA256SUMS"), "46be2c466d68dc658aa872cbece175c5da2b662196f027425d5f08cf002a88d5")
        outcome = json.loads((root / "outcome.json").read_bytes())
        self.assertEqual((outcome["exit"], outcome["errors"], outcome["failures"],
                          outcome["tests"], outcome["skipped"], outcome["stable_inputs"],
                          outcome["owned_groups_gone"]), (0, 0, 0, 4, [], True, 4))
        for line in (root / "SHA256SUMS").read_text().splitlines():
            digest, name = line.split("  ", 1)
            path = (root / name).resolve()
            self.assertTrue(path.is_relative_to(root), "native manifest escapes receipt")
            self.assertEqual(sha(path), digest, name)
        self.assertEqual((root / "bindings-before.json").read_bytes(),
                         (root / "bindings-after.json").read_bytes())
        cases = list(root.glob("demo-e2e-*/PackagedHaskellDoubleClassification.test_native_O1"))
        self.assertEqual(len(cases), 1)
        case = cases[0]
        self.assertEqual((case / "native-compile.retained-Main.hs").read_text(), ORACLE_SRC)
        self.assertEqual((case / "native-run.stderr.bin").read_bytes(), b"")
        self.assertEqual((case / "native-run.stdout.bin").read_bytes(), DOUBLECLASS_OUT)
        logdir = demo.case_log(self)
        (logdir / "carried-native.json").write_text(json.dumps({
            "receipt": str(root), "outcome_sha256": sha(root / "outcome.json"),
            "manifest_sha256": sha(root / "SHA256SUMS"), "opt": "-O1",
            "native_executed_this_run": False,
            "stdout_sha256": sha(case / "native-run.stdout.bin")}, indent=2) + "\n")
        print("[fp] carried sealed native -O1 reference; no native execution", flush=True)
        return (case / "native-run.stdout.bin").read_bytes()

    def _native_ghc(self) -> Path:
        raw = os.environ.get("GHC_JVM_DOUBLECLASS_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_DOUBLECLASS_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        return ghc

    def _run_installed(self, opt: str | None = None) -> bytes:
        # No extra JVM options; opt=None retains the original shipped-default leg.
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "doubleclass-src-")
        tmp = demo.fresh_work(self, "doubleclass-tmp-")
        owned_home = demo.fresh_work(self, "doubleclass-home-")
        demo.install_fixture(self, DOUBLECLASS_FIXTURE, work / "Main.hs",
                             DOUBLECLASS_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        bound = self._bind_install(home, cmd, java, logdir, opt, work / "Main.hs")
        self.addCleanup(self._assert_bindings, bound)
        jar = work / "DoubleClassify.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), *([opt] if opt else []), "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"DoubleClassify.jar missing after rc 0\nlog: {logdir}")
        self._metadata(jar, logdir)
        elsewhere = demo.fresh_work(self, "doubleclass-run-")
        shutil.copy2(jar, elsewhere / "DoubleClassify.jar")
        copied = elsewhere / "DoubleClassify.jar"
        argv = [java, "-jar", str(copied)]
        observed = {}
        def started(proc, sandbox_work):
            observed["cwd"] = sandbox_work
            shutil.copy2(sandbox_work.parent / "profile.sb", logdir / "run.sb")
            (logdir / "run.process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\ncwd={sandbox_work}\n")
        jdk = Path(java).resolve().parent.parent
        run = jvm_sandbox.launch(argv, readable=[copied], jdk=jdk,
            cpu_seconds=60, timeout=120, env_extra={"HOME": str(owned_home)}, started=started)
        demo.write_run_log(logdir, "run", argv=argv, cwd=observed["cwd"],
            returncode=run.status, stdout=run.stdout, stderr=run.stderr)
        (logdir / "run.status.json").write_text(json.dumps({
            "ended": run.ended, "fatal_error_report": run.fatal_error_report,
            "sandbox_work_removed": not observed["cwd"].exists()}) + "\n")
        self.assertFalse(observed["cwd"].exists(), f"sandbox work remains\nlog: {logdir}")
        self.assertIsNone(run.ended, f"run ended={run.ended}\nlog: {logdir}")
        self.assertIsNone(run.fatal_error_report, f"fatal runtime report\nlog: {logdir}")
        self.assertEqual(run.status, 0, f"run rc={run.status}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        self.assertEqual(hashlib.sha256(copied.read_bytes()).digest(),
                         hashlib.sha256(jar.read_bytes()).digest())
        return run.stdout

    def _run_native(self, opt: str) -> bytes:
        ghc = self._native_ghc()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "doubleclass-native-src-")
        tmp = demo.fresh_work(self, "doubleclass-native-tmp-")
        owned_home = demo.fresh_work(self, "doubleclass-native-home-")
        (work / "Main.hs").write_text(ORACLE_SRC, encoding="utf-8")
        binary = work / "doubleclass-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "Main.hs", "-o", str(binary)], work,
            demo.COMPILE_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(cpl.returncode, 0, f"native compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        observed: dict[str, Path] = {}

        def retain_launch(proc, sandbox_work: Path) -> None:
            observed["cwd"] = sandbox_work
            shutil.copy2(sandbox_work.parent / "profile.sb", logdir / "native-run.sb")
            (logdir / "native-run.owned-process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\n"
                f"cwd={sandbox_work}\n", encoding="utf-8",
            )
            print(f"[doubleclass] native pid={proc.pid} pgid={os.getpgid(proc.pid)}",
                  flush=True)

        argv = [str(binary)]
        rec = jvm_sandbox.launch(
            argv, readable=jvm_sandbox.native_inputs(binary), jdk=None,
            timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
            env_extra={"HOME": str(owned_home)}, started=retain_launch,
        )
        demo.write_run_log(
            logdir, "native-run", argv=argv, cwd=observed["cwd"],
            returncode=rec.status, stdout=rec.stdout, stderr=rec.stderr,
        )
        (logdir / "native-run.status.txt").write_text(
            f"ended={rec.ended}\nfatal_error_report={rec.fatal_error_report!r}\n",
            encoding="utf-8",
        )
        self.assertIsNone(rec.ended, f"native run ended: {rec.ended}\nlog: {logdir}")
        self.assertEqual(rec.status, 0, f"native run status={rec.status}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")
        return rec.stdout

    def test_01_installed_O1(self) -> None:
        self.assertEqual(self._run_installed("-O1"), DOUBLECLASS_OUT)

    def test_01_installed_default(self) -> None:
        self.assertEqual(self._run_installed(), DOUBLECLASS_OUT)

    def test_native_O0(self) -> None:
        self.assertEqual(self._run_native("-O0"), DOUBLECLASS_OUT)

    def test_native_O1(self) -> None:
        self.assertEqual(self._run_native("-O1"), DOUBLECLASS_OUT)

    def test_jvm_matches_native(self) -> None:
        # Actual installed JVM versus fresh or explicitly sealed native -O1 bytes.
        jvm_out = self._run_installed("-O1")
        native_out = self._native_O1_reference()
        self.assertEqual(jvm_out, native_out, "JVM stdout differs from native stdout")


if __name__ == "__main__":
    unittest.main()
