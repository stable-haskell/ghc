#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Packaged narrow-ByteArray-CAS E2E: installed command -> `java -jar`.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.

Reuses the protected narrow-CAS primop corpus
(`tests/primops/fixtures/narrowbacas/`: 16 selectors x 2
observations = 32 printed lines over heap/pinned x 8/16-bit
`casInt8Array#`/`casInt16Array#` lanes) through the INSTALLED
source-to-JAR route with local imports. The owned fixture dir
`narrow-bytearray-cas/` holds BYTE-EXACT copies plus a README
recording each copy's protected source and sha; the protected
originals are never edited, moved, or re-derived.

Legs (all real execution when enabled; every leg SKIPS LOUDLY
without its env selector, and a skip is NOT acceptance):

  installed-O1  fresh owned copies outside checkout ->
      installed `jvm-unknown-java25-ghc -O1` compile of Main.hs
      (sibling NarrowByteArrayCasEntry.hs resolves in place) ->
      ONLY the jar copied elsewhere -> clean-env `java -jar`
      with the install's recorded JDK: exact 274B stdout, empty
      stderr, rc 0. Enabled by GHC_JVM_NARROW_CAS_INSTALL_HOME
      (an already prepared install; this test never installs or
      mutates it). THIS is the acceptance.
  installed-O0  same at -O0; separate explicit opt-in
      (GHC_JVM_NARROW_CAS_O0=1) after -O1 qualification.
  native-O0/O1  env-gated native differential
      (GHC_JVM_NARROW_CAS_NATIVE_GHC): the same sources
      compile with native GHC at -O0 and -O1 and the binary
      prints the identical 274B. The native run is the
      authority for the DERIVED-UNVERIFIED expected-bytes
      constant below (hand-simulated from the corpus source;
      see the fixture README for the full derivation table).

TWO adaptations vs the single-source packaged tests (this is a
multi-module corpus):

  1. NO single-source mirror constant. Instead EVERY owned copy
     is byte-asserted against its protected original before
     install; any drift fails the leg loudly.
  2. ALL copied local module sources (Main.hs AND
     NarrowByteArrayCasEntry.hs) are retained into the case log
     before the run, not just Main (the demo leg 03c retain
     pattern extended to every module).

Infrastructure mirrors tests/e2e/test_packaged_haskell_timer.py
and tests/e2e/test_packaged_haskell_lone_delay.py: the
maintained installed source-to-JAR suite's exact fixtures,
sanitized environments, owned child process groups, logging,
and sandbox (reused via the demo module, never copied).
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_narrow_cas", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

NARROW_CAS_DIR = demo.FIXTURES / "narrow-bytearray-cas"
NARROW_CAS_ENTRY_COPY = NARROW_CAS_DIR / "NarrowByteArrayCasEntry.hs"
NARROW_CAS_MAIN_COPY = NARROW_CAS_DIR / "NarrowByteArrayCasNativeMain.hs"

# Protected originals (READ-ONLY; byte-asserted against, never written).
NARROW_CAS_PROTECTED = ROOT / "tests" / "primops" / "fixtures" / "narrowbacas"
NARROW_CAS_ENTRY_PROTECTED = NARROW_CAS_PROTECTED / "NarrowByteArrayCasEntry.hs"
NARROW_CAS_MAIN_PROTECTED = NARROW_CAS_PROTECTED / "NarrowByteArrayCasNativeMain.hs"

# Exact expected stdout, DERIVED-UNVERIFIED (hand-simulated from the
# protected corpus source and documented CAS semantics; the
# leased-window native leg is the authority -- see the fixture
# README). 32 lines, 274 bytes total.
NARROW_CAS_OUT = (
    b"0 0 18\n"
    b"0 1 52\n"
    b"1 0 -128\n"
    b"1 1 -1\n"
    b"2 0 -1\n"
    b"2 1 -1\n"
    b"3 0 -86\n"
    b"3 1 85\n"
    b"4 0 18\n"
    b"4 1 52\n"
    b"5 0 -128\n"
    b"5 1 -1\n"
    b"6 0 -1\n"
    b"6 1 -1\n"
    b"7 0 -86\n"
    b"7 1 85\n"
    b"8 0 4660\n"
    b"8 1 22136\n"
    b"9 0 -32768\n"
    b"9 1 -1\n"
    b"10 0 -1\n"
    b"10 1 -1\n"
    b"11 0 -21846\n"
    b"11 1 21845\n"
    b"12 0 4660\n"
    b"12 1 22136\n"
    b"13 0 -32768\n"
    b"13 1 -1\n"
    b"14 0 -1\n"
    b"14 1 -1\n"
    b"15 0 -21846\n"
    b"15 1 21845\n"
)
assert len(NARROW_CAS_OUT) == 274


def install_corpus_module(
    test: unittest.TestCase, owned_copy: Path, protected: Path, dest: Path
) -> None:
    """Install one corpus module after byte-asserting the owned copy
    against its protected original (drift fails the leg loudly).

    This replaces the single-source mirror constant: a multi-module
    corpus asserts EVERY module against its protected original.
    """
    want = protected.read_bytes()
    got = owned_copy.read_bytes()
    if got != want:
        got_sha = hashlib.sha256(got).hexdigest()[:16]
        want_sha = hashlib.sha256(want).hexdigest()[:16]
        test.fail(
            f"owned copy drifted from protected original: {owned_copy} "
            f"(sha {got_sha}) != {protected} (sha {want_sha})"
        )
    dest.write_bytes(got)


def install_narrow_cas_sources(test: unittest.TestCase, work: Path) -> None:
    """Install the full corpus into a leg work dir: Main.hs (module
    Main, from the owned NativeMain copy) plus the sibling entry
    module under its own module name."""
    install_corpus_module(
        test, NARROW_CAS_MAIN_COPY, NARROW_CAS_MAIN_PROTECTED, work / "Main.hs"
    )
    install_corpus_module(
        test,
        NARROW_CAS_ENTRY_COPY,
        NARROW_CAS_ENTRY_PROTECTED,
        work / "NarrowByteArrayCasEntry.hs",
    )


class PackagedHaskellNarrowCas(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_NARROW_CAS_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_NARROW_CAS_INSTALL_HOME "
                "to an already prepared install"
            )
        home = Path(raw).resolve()
        cmd = home / "bin/jvm-unknown-java25-ghc"
        libexec = home / "libexec/ghc-jvm"
        driver = libexec / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        self.assertTrue(driver.is_file(), f"missing installed driver: {driver}")
        self.assertEqual(driver.resolve().parent, libexec.resolve())
        self.assertEqual(
            hashlib.sha256(driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts/ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale relative to this source tree",
        )
        jdk = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk) / "bin/java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java

    def _installed(self, opt: str) -> None:
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "narrow-cas-src-")
        tmp = demo.fresh_work(self, "narrow-cas-tmp-")
        owned_home = demo.fresh_work(self, "narrow-cas-home-")
        install_narrow_cas_sources(self, work)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "NarrowCas.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(
            logdir, "compile",
            work / "Main.hs", work / "NarrowByteArrayCasEntry.hs", jar,
        )
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"NarrowCas.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "narrow-cas-run-")
        shutil.copy2(jar, elsewhere / "NarrowCas.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "NarrowCas.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, NARROW_CAS_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 274)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_NARROW_CAS_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_NARROW_CAS_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_NARROW_CAS_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_NARROW_CAS_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "narrow-cas-native-src-")
        tmp = demo.fresh_work(self, "narrow-cas-native-tmp-")
        owned_home = demo.fresh_work(self, "narrow-cas-native-home-")
        install_narrow_cas_sources(self, work)
        binary = work / "narrow-cas-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "Main.hs", "-o", str(binary)], work,
            demo.COMPILE_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        demo.retain_build(
            logdir, "native-compile",
            work / "Main.hs", work / "NarrowByteArrayCasEntry.hs", binary,
        )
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
            print(f"[narrow-cas] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, NARROW_CAS_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(rec.stdout), 274)
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
