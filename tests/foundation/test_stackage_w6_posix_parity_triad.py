#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 POSIX parity triad for the expanded Stackage differential legs.

Covers the Wave-6 package test-suite probes for POSIX time/clock/stat/
env/directory and process-free FFI plus the C-compression/CBOR/SQLite
shim vectors (``time`` / ``directory`` / ``unix`` / ``zlib`` / ``cborg``
/ ``text`` / ``bytestring`` package surface):

- regression: the expanded 11-probe pinned corpus runs byte-identical
  on both legs (``pass`` with matching ``source_sha256``), the
  CRC-32/Adler-32 of ``b"123456789"`` equal the C ``zlib`` check values
  (``0xCBF43926`` / ``0x091E01DE``), and the independent CBOR encoder
  emits the RFC 8949 Appendix A goldens;
- positive (+): the real ``ghc`` oracle compiles and runs every expanded
  probe on both legs with identical bytes (``run-wave`` 11/11 ``pass``
  plus a clean ``check`` gate), the checksum/CBOR probe binaries print
  the pinned golden lines, the ``StackageFfiShimsCheck`` self-check
  passes on Temurin 25 (``SHIMSCHECK PASS``), and each JVM POSIX CLI
  probe agrees with the host ``os`` oracle (sorted listing, file size,
  stat flags, seeded getenv, clock ids, positive pid);
- negative (-): malformed inputs fail closed deterministically -- absent
  suite sources are harness errors with no report, missing C symbols
  bucket ``c-ffi-symbol``, timeouts bucket ``async-rts``, stdout
  divergences bucket ``output-diff`` with a captured reproducer, and
  malformed stat/readdir paths, unknown clocks, spawn attempts, and
  odd-length hex are refused by the JVM bridge (nonzero exit, one
  ``REFUSED`` line, zero crashes/hangs).

All fixtures are local temp dirs; real ``ghc`` / ``javac`` / ``java``
legs run only when those tools are on ``PATH`` (skipped otherwise,
never faked). No network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

GHC = shutil.which("ghc")
JAVAC = shutil.which("javac")
JAVA = shutil.which("java")
HAS_JVM = JAVAC is not None and JAVA is not None

SRC = ROOT / "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StackageFfiShimsCheck.java"

# C zlib check values for b"123456789" (zlib.h: crc32/adler32).
CRC32_123456789 = 0xCBF43926
ADLER32_123456789 = 0x091E01DE

# RFC 8949 Appendix A goldens covered by the w6-shim:cbor probe.
CBOR_GOLDENS = {
    "int0": "00",
    "int23": "17",
    "int24": "1818",
    "int1000": "1903e8",
    "int-1": "20",
    "int-25": "3818",
    "text-ietf": "6449455446",
    "array123": "83010203",
}

CHECKSUM_LINES = (
    "w6-checksum: crc32=cbf43926",
    "w6-checksum: adler32=091e01de",
    "w6-checksum: crc32-ok=True",
    "w6-checksum: adler32-ok=True",
)

NEW_SUITES = {
    ("W6PosixTime.hs", "w6-posix", "clock"),
    ("W6PosixStat.hs", "w6-posix", "stat"),
    ("W6Directory.hs", "w6-posix", "dir"),
    ("W6ProcessFree.hs", "w6-posix", "procid"),
    ("W6BytestringText.hs", "w6-bytes", "text"),
    ("W6Checksum.hs", "w6-shim", "checksums"),
    ("W6CborMini.hs", "w6-shim", "cbor"),
}


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT``, emits a fixed runner, exits 0."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % json.dumps(message))


PASS_BODY = ("echo 'w6-posix-triad-output line1'\n"
             "echo 'w6-posix-triad-output line2'\n")

DIFF_NATIVE_BODY = "echo 'expected-posix-bytes'\n"
DIFF_TARGET_BODY = "echo 'other-posix-bytes'\n"
SLEEP_BODY = "exec sleep 30\n"


def _cbor_head(major: int, arg: int) -> bytes:
    """Independent RFC 8949 deterministic head encoder (test oracle)."""
    assert 0 <= arg < 1 << 64
    if arg < 24:
        return bytes((major | arg,))
    if arg < 256:
        return bytes((major | 24, arg))
    if arg < 65536:
        return bytes((major | 25, arg >> 8, arg & 0xFF))
    if arg < 4294967296:
        return bytes((major | 26, (arg >> 24) & 0xFF, (arg >> 16) & 0xFF,
                      (arg >> 8) & 0xFF, arg & 0xFF))
    return bytes((major | 27,)) + arg.to_bytes(8, "big")


def _cbor_int(v: int) -> bytes:
    if v >= 0:
        return _cbor_head(0x00, v)
    return _cbor_head(0x20, -1 - v)


def _cbor_text(s: str) -> bytes:
    raw = s.encode("ascii")
    return _cbor_head(0x60, len(raw)) + raw


def _run_suite(lib, package="p", suite="s", source=None, native=None,
               target=None, seed="42", timeout=60, ctimeout=60,
               profile="pure", origin="probe"):
    work = Path(tempfile.mkdtemp(prefix="w6posix-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6posix-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin)
    return doc, code, work, rep


class _JvmBridge(unittest.TestCase):
    """Shared Temurin 25 build of StackageFfiShims + its check."""

    @classmethod
    def setUpClass(cls) -> None:
        if not HAS_JVM:
            raise unittest.SkipTest("needs javac and java on PATH")
        cls._tmp = tempfile.mkdtemp(prefix="w6posix-jvm-")
        cls.addClassCleanup(shutil.rmtree, cls._tmp, True)
        proc = subprocess.run(
            [JAVAC, "-d", cls._tmp, str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        if proc.returncode != 0:
            raise AssertionError("javac failed: " + proc.stderr[-2000:])
        cls.cp = cls._tmp

    def run_java(self, *args: str,
                 extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
        env = dict(os.environ)
        if extra_env:
            env.update(extra_env)
        return subprocess.run(
            [assert_java(), "-cp", self.cp,
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120, env=env)


def assert_java() -> str:
    assert JAVA is not None
    return JAVA


class CorpusShape(unittest.TestCase):
    """The expanded corpus covers every Wave-6 leg with a schema-clean row."""

    def test_eleven_suites_with_known_profiles(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            manifest = driver.emit_probes(Path(tmp))
            self.assertEqual(len(manifest["suites"]), 11)
            profiles = {entry["profile"] for entry in manifest["suites"]}
            self.assertEqual(profiles, {"pure", "c-ffi", "posix-unix"})
            self.assertEqual(driver.SUITE_TYPE, "exitcode-stdio-1.0")
            for entry in manifest["suites"]:
                for key in ("file", "package", "suite", "profile",
                            "suite_type", "origin", "sha256"):
                    self.assertIn(key, entry)
                self.assertEqual(entry["origin"], "probe")
                self.assertEqual(entry["suite_type"], "exitcode-stdio-1.0")

    def test_new_suites_present_by_name(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            manifest = driver.emit_probes(Path(tmp))
            names = {(e["file"], e["package"], e["suite"])
                     for e in manifest["suites"]}
            self.assertTrue(NEW_SUITES <= names, names - NEW_SUITES)

    def test_manifest_sha256_matches_emitted_bytes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp)
            manifest = driver.emit_probes(probe_dir)
            for entry in manifest["suites"]:
                raw = (probe_dir / entry["file"]).read_bytes()
                self.assertEqual(driver.sha256_text(
                    raw.decode("utf-8")), entry["sha256"])


class Regression(unittest.TestCase):
    """Regression: the expanded corpus passes; C/RFC vectors are pinned."""

    def test_expanded_corpus_is_byte_identical(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            for entry in manifest["suites"]:
                src = probe_dir / entry["file"]
                self.assertTrue(src.is_file(), entry["file"])
                doc, code, _work, _rep = _run_suite(
                    self, package=entry["package"], suite=entry["suite"],
                    source=src, native=native, target=target)
                self.assertEqual(code, 0, entry["file"])
                self.assertEqual(doc["classification"], "pass",
                                 entry["file"])
                self.assertEqual(doc["source_sha256"], entry["sha256"])
                self.assertEqual(doc["native_rc"], 0)
                self.assertEqual(doc["target_rc"], 0)

    def test_c_zlib_check_values_are_pinned(self) -> None:
        self.assertEqual(zlib.crc32(b"123456789"), CRC32_123456789)
        self.assertEqual(zlib.adler32(b"123456789"), ADLER32_123456789)

    def test_independent_cbor_matches_rfc8949_goldens(self) -> None:
        self.assertEqual(_cbor_int(0).hex(), CBOR_GOLDENS["int0"])
        self.assertEqual(_cbor_int(23).hex(), CBOR_GOLDENS["int23"])
        self.assertEqual(_cbor_int(24).hex(), CBOR_GOLDENS["int24"])
        self.assertEqual(_cbor_int(1000).hex(), CBOR_GOLDENS["int1000"])
        self.assertEqual(_cbor_int(-1).hex(), CBOR_GOLDENS["int-1"])
        self.assertEqual(_cbor_int(-25).hex(), CBOR_GOLDENS["int-25"])
        self.assertEqual(_cbor_text("IETF").hex(),
                         CBOR_GOLDENS["text-ietf"])
        body = (_cbor_head(0x80, 3) + _cbor_int(1) + _cbor_int(2)
                + _cbor_int(3))
        self.assertEqual(body.hex(), CBOR_GOLDENS["array123"])


class Positive(unittest.TestCase):
    """Positive (+): real oracle legs agree; the JVM bridge matches ``os``."""

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_real_ghc_wave_eleven_of_eleven_pass(self) -> None:
        """Real-corpus positive: the native oracle builds every expanded
        probe and both real legs agree byte-identically (11/11 pass,
        clean ``check`` gate)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 300)
            self.assertEqual(code, 0, wave)
            self.assertEqual(wave["counts"], {"pass": 11}, wave)
            self.assertEqual(driver.check_report_dir(rep), [])
            self.assertEqual(
                driver.main(["--native-ghc", GHC, "--target-ghc", GHC,
                             "check", "--report-dir", str(rep)]), 0)

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_real_ghc_shim_probes_print_pinned_goldens(self) -> None:
        """Real C/RFC positive: the compiled checksum/CBOR probe binaries
        print the pinned golden lines (no recompiles beyond the wave)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            self.assertEqual(len(manifest["suites"]), 11)
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 300)
            self.assertEqual(code, 0, wave)
            env = dict(os.environ)
            env[driver.W6_SEED_VAR] = "42"
            for name in ("QUICKCHECK_SEED", "TASTY_QUICKCHECK_SEED",
                         "HSPEC_SEED", "HUNIT_SEED", "GHC_RTS_SEED"):
                env[name] = "42"
            checksums = subprocess.run(
                [str(work / "w6-shim-checksums" / "native" / "checksums")],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(checksums.returncode, 0, checksums.stderr)
            for line in CHECKSUM_LINES:
                self.assertIn(line, checksums.stdout)
            cbor = subprocess.run(
                [str(work / "w6-shim-cbor" / "native" / "cbor")],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(cbor.returncode, 0, cbor.stderr)
            for key, golden in CBOR_GOLDENS.items():
                self.assertIn("w6-cbor-mini: %s=%s" % (key, golden),
                              cbor.stdout)

    @unittest.skipUnless(HAS_JVM, "needs javac and java on PATH")
    def test_jvm_selfcheck_passes_on_temurin(self) -> None:
        """Real JVM positive: the full self-check (zlib/CBOR/SQLite plus
        the new POSIX bridge) passes on Temurin 25."""
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "classes"
            out.mkdir()
            proc = subprocess.run(
                [JAVAC, "-d", str(out), str(SRC), str(CHECK)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            check = subprocess.run(
                [assert_java(), "-cp", str(out),
                 "ghcjvm.rts.StackageFfiShimsCheck"],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(check.returncode, 0, check.stderr[-2000:])
            self.assertIn("SHIMSCHECK PASS", check.stdout)
            for golden in ("ZLIB_LEVEL6_HEX", "CBOR_GOLDEN array123=83010203",
                           "SQLITE_ROWS_BEGIN", "SQLITE_ROWS_END"):
                self.assertIn(golden, check.stdout)


class PositiveJvm(_JvmBridge):
    """Positive (+) JVM differential: every CLI probe matches ``os``."""

    def test_stat_ls_size_match_host_os(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            victim = Path(tmp) / "w6victim.txt"
            victim.write_bytes(b"0123456789abcdef")
            sub = Path(tmp) / "w6sub"
            sub.mkdir()
            for name in ("b.txt", "a.txt", "c.txt"):
                (sub / name).write_bytes(b"x")
            hex_of = lambda p: Path(p).as_posix().encode("utf-8").hex()
            stat = self.run_java("--posix-stat-hex", hex_of(tmp))
            self.assertEqual(stat.returncode, 0, stat.stderr)
            self.assertIn("exists=true dir=true", stat.stdout)
            fstat = self.run_java("--posix-stat-hex", hex_of(victim))
            self.assertEqual(fstat.returncode, 0, fstat.stderr)
            self.assertIn("exists=true dir=false", fstat.stdout)
            size = self.run_java("--posix-size-hex", hex_of(victim))
            self.assertEqual(size.returncode, 0, size.stderr)
            self.assertEqual(size.stdout.strip(),
                             str(victim.stat().st_size))
            ls = self.run_java("--posix-ls-hex", hex_of(sub))
            self.assertEqual(ls.returncode, 0, ls.stderr)
            self.assertEqual(ls.stdout.strip().split(","),
                             sorted(os.listdir(sub)))

    def test_seeded_getenv_matches_host_lookup(self) -> None:
        probe = self.run_java(
            "--getenv-hex", "W6_SEED_VALUE".encode("utf-8").hex(),
            extra_env={"W6_SEED_VALUE": "42"})
        self.assertEqual(probe.returncode, 0, probe.stderr)
        self.assertEqual(probe.stdout.strip(), "42".encode().hex())
        unset = self.run_java(
            "--getenv-hex",
            "W6_DEFINITELY_UNSET_XYZ".encode("utf-8").hex())
        self.assertEqual(unset.returncode, 0, unset.stderr)
        self.assertEqual(unset.stdout.strip(), "UNSET")

    def test_clock_and_pid_are_deterministic_shapes(self) -> None:
        for clock in ("monotonic", "realtime"):
            proc = self.run_java("--clock-res", clock)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.strip(), "1")
        pid = self.run_java("--pid")
        self.assertEqual(pid.returncode, 0, pid.stderr)
        self.assertEqual(pid.stdout.strip(), "PID_POSITIVE")


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed
    deterministically -- refusals, never crashes or passes."""

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "p", "s", Path(tmp) / "NoSuch.hs", "ghc",
                    "jvm-unknown-java25-ghc", work, rep, "42", 60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])

    def test_missing_c_symbol_buckets_c_ffi_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(
                Path(tmp) / "target-ghc",
                _failing_stub("Linking: undefined symbol: strlen"))
            doc, code, _work, rep = _run_suite(
                self, package="w6-ffi", suite="strlen",
                source=probe_dir / "W6FfiStrlen.hs", native=native,
                target=target, profile="c-ffi")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "c-ffi-symbol")
            self.assertIsNone(doc["target_rc"])
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(SLEEP_BODY))
            doc, code, _work, _rep = _run_suite(
                self, package="w6-posix", suite="clock",
                source=probe_dir / "W6PosixTime.hs", native=native,
                target=target, timeout=1, profile="posix-unix")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "async-rts")
            self.assertTrue(doc["timed_out"])

    def test_stdout_divergence_buckets_output_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(DIFF_NATIVE_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(DIFF_TARGET_BODY))
            doc, code, _work, rep = _run_suite(
                self, package="w6-posix", suite="stat",
                source=probe_dir / "W6PosixStat.hs", native=native,
                target=target, profile="posix-unix")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_malformed_extra_source_refused(self) -> None:
        with self.assertRaises(ValueError):
            driver.parse_extra_source("no-colons-here")

    def test_missing_target_compiler_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            doc, code, _work, _rep = _run_suite(
                self, package="w6-posix", suite="dir",
                source=probe_dir / "W6Directory.hs", native=native,
                target="no-such-w6-compiler-xyz", profile="posix-unix")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "compile-frontend")
            self.assertIsNone(doc["target_rc"])


class NegativeJvm(_JvmBridge):
    """Negative (-) JVM refusal: malformed POSIX args fail closed."""

    def _refused(self, *args: str) -> str:
        proc = self.run_java(*args)
        self.assertNotEqual(proc.returncode, 0, args)
        self.assertIn("REFUSED", proc.stdout)
        return proc.stdout.strip()

    def test_malformed_stat_paths_refused(self) -> None:
        nul = "a\x00b".encode("utf-8").hex()
        self._refused("--posix-stat-hex", nul)
        self._refused("--posix-size-hex", "")
        overlong = ("x" * (posix_path_cap() + 1)).encode("utf-8").hex()
        self._refused("--posix-stat-hex", overlong)
        missing = "/definitely/missing/w6-no-such-file-xyz".encode().hex()
        self.assertIn("stat: not a regular file",
                      self._refused("--posix-size-hex", missing))

    def test_readdir_on_non_directory_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            victim = Path(tmp) / "w6victim.txt"
            victim.write_bytes(b"0123456789abcdef")
            self._refused("--posix-ls-hex",
                          victim.as_posix().encode("utf-8").hex())
            missing = Path(tmp) / "w6-no-such-dir"
            self._refused("--posix-ls-hex",
                          missing.as_posix().encode("utf-8").hex())

    def test_unknown_clock_and_spawn_refused(self) -> None:
        self.assertIn("clock: unknown clock",
                      self._refused("--clock-res", "bogus-clock"))
        self.assertIn("spawn refused",
                      self._refused("--refuse-spawn", "/bin/sh"))
        self.assertIn("process-free profile",
                      self._refused("--refuse-spawn"))

    def test_odd_length_hex_fails_closed(self) -> None:
        proc = self.run_java("--compress-hex", "abc", "6")
        self.assertNotEqual(proc.returncode, 0)


def posix_path_cap() -> int:
    """Mirror of StackageFfiShims.MAX_PATH_BYTES for the over-cap probe."""
    return 4096
