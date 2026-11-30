#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 live-corpus triad: live Wave-6 differential suite execution.

Runs ``scripts/run_stackage_w6_diff.py`` live: the pinned 11-probe
corpus plus an expanded multi-module POSIX/FFI differential corpus
(``W6MultiLib`` + ``W6MultiMain``, exercising ``getenv``/``strlen``/
directory parity across a module boundary) over real ``ghc`` legs on
both sides, and cross-checks the real cached Stackage Wave-6 tarballs
(``Diff``/``time``/``directory``/``unix``/``zlib``/``cborg`` shape:
``exitcode-stdio-1.0`` suites under ``hs-source-dirs``) without network.

- regression: the live 11/11 wave passes byte-identical on real
  ``ghc``; the HUnit ``Failures:`` count propagates into the report
  (``Cases: 5 Tried: 5 Errors: 0 Failures: 1`` -> ``(4, 1)``, never
  ``(5, 0)``); the multi-module corpus resolves its sibling import and
  passes live (pre-``-i`` this bucketed ``compile-frontend``);
- positive (+): valid boundary and real-corpus inputs agree -- the
  multi-module binary prints the pinned deterministic lines on both
  legs, cached upstream tarballs carry the expected
  ``exitcode-stdio-1.0`` multi-module shape, and the independent CBOR
  oracle pins the full 64-bit canonical range (including the
  high-bit-set 8-byte boundary the JVM shim still refuses);
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- absent sources are harness errors with no
  report, a missing sibling module still buckets ``compile-frontend``,
  missing C symbols bucket ``c-ffi-symbol``, timeouts bucket
  ``async-rts``, divergences bucket ``output-diff`` with a reproducer,
  and corrupt reports are refused by ``check``.

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); cached-tarball legs skip when the Hackage
cache is absent. All other fixtures are local temp dirs with stub
compilers. No network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

GHC = shutil.which("ghc")

HACKAGE_CACHE = (
    Path(os.path.expanduser("~"))
    / ".cache" / "cabal" / "packages" / "hackage.haskell.org"
)

# Real cached Wave-6-relevant upstream tarballs (Stackage 9.14 shape).
CACHED_UPSTREAM = (
    ("Diff", "1.0.2"),
    ("time", "1.14"),
    ("directory", "1.3.9.0"),
    ("unix", "2.8.8.0"),
    ("zlib", "0.7.1.1"),
    ("cborg", "0.2.10.0"),
)

# Expanded multi-module POSIX/FFI differential corpus (boot-library
# imports only: base/directory + libc ``strlen``). Both modules are
# staged into one temp dir; the driver compiles the Main with the
# corpus dir on the import path, so the sibling resolves live.
W6_MULTI_LIB = """\
module W6MultiLib (libTag, libFingerprint) where

import Data.Char (ord)
import Data.List (foldl')

libTag :: String
libTag = "w6-multi-lib"

libFingerprint :: String -> Int
libFingerprint = foldl' (\\acc ch -> (acc * 31 + ord ch) `mod` 1000003) 0
"""

W6_MULTI_MAIN = """\
{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

import Data.List (sort)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CSize (..))
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Environment (lookupEnv)
import W6MultiLib (libFingerprint, libTag)

foreign import ccall unsafe "strlen" c_strlen :: CString -> IO CSize

main :: IO ()
main = do
  seed <- lookupEnv "W6_SEED_VALUE"
  createDirectoryIfMissing True "w6multi-fixture"
  writeFile "w6multi-fixture/b.txt" "b"
  writeFile "w6multi-fixture/a.txt" "a"
  names <- listDirectory "w6multi-fixture"
  withCString "ghc-jvm-wave6" $ \\s -> do
    n <- c_strlen s
    putStrLn ("w6-multi: tag=" ++ libTag)
    putStrLn ("w6-multi: seed=" ++ show seed)
    putStrLn ("w6-multi: strlen=" ++ show (fromIntegral n :: Int))
    putStrLn ("w6-multi: dir=" ++ show (sort names))
    putStrLn ("w6-multi: fp=" ++ show (libFingerprint (libTag ++ show seed)))
"""

MULTI_MAIN_SHA_HINT = "W6MultiMain.hs"
MULTI_LIB_NAME = "W6MultiLib.hs"

HUNIT_FAIL_LINE = "Cases: 5  Tried: 5  Errors: 0  Failures: 1"


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT`` (ignores ``-i``), emits a runner."""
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


def _run(lib, package="p", suite="s", source=None, native=None,
         target=None, seed="42", timeout=60, ctimeout=60,
         profile="pure", origin="probe"):
    work = Path(tempfile.mkdtemp(prefix="w6live-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6live-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin)
    return doc, code, work, rep


def _stage_multi_corpus(tmp: Path) -> Path:
    """Stage the expanded multi-module corpus; return the Main path."""
    corpus = tmp / "corpus"
    corpus.mkdir(parents=True, exist_ok=True)
    (corpus / MULTI_LIB_NAME).write_text(W6_MULTI_LIB, encoding="utf-8")
    main = corpus / MULTI_MAIN_SHA_HINT
    main.write_text(W6_MULTI_MAIN, encoding="utf-8")
    return main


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
    assert v >= -(1 << 64)
    return _cbor_head(0x20, -1 - v)


class LiveRegression(unittest.TestCase):
    """Regression: live legs pass; past differentials stay repaired."""

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_live_wave_eleven_of_eleven_pass(self) -> None:
        """Live regression: the pinned corpus runs byte-identical on
        two real ``ghc`` legs (11/11 ``pass``, clean ``check`` gate)."""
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
            self.assertEqual(wave["counts"], {"pass": 11}, wave)
            self.assertEqual(driver.check_report_dir(rep), [])

    def test_hunit_failures_propagate_into_report(self) -> None:
        """Regression: an HUnit ``Failures: 1`` line reports
        ``(4, 1)`` in the live suite JSON, never ``(5, 0)``."""
        self.assertEqual(
            driver.parse_framework_summary(1, HUNIT_FAIL_LINE), (4, 1))
        self.assertEqual(
            driver.parse_framework_summary(
                1, "Cases: 5  Tried: 5  Errors: 1  Failures: 0"), (4, 1))
        self.assertEqual(
            driver.parse_framework_summary(
                1, "Cases: 5  Tried: 5  Errors: 1  Failures: 1"), (3, 2))
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            body = "echo '%s'\nexit 1\n" % HUNIT_FAIL_LINE
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(body))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(body))
            doc, _code, _work, _rep = _run(
                self, source=src, native=native, target=target)
            # Both legs agree byte-identically on the failing summary,
            # so the counts carry the failure exactly; the
            # classification is ``output-diff`` (never ``pass``) per
            # the pass-integrity rule in
            # ``run_stackage_w6_diff.run_suite``.
            self.assertEqual(doc["classification"], "output-diff")
            self.assertEqual(
                (doc["pass_count"], doc["fail_count"]), (4, 1))

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_live_multimodule_corpus_resolves_and_passes(self) -> None:
        """Regression: the expanded multi-module POSIX/FFI corpus
        compiles (sibling import resolves via the suite source dir)
        and both real legs agree byte-identically."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            main = _stage_multi_corpus(Path(tmp))
            doc, code, _work, rep = _run(
                self, package="w6-multi", suite="shaped", source=main,
                native=GHC, target=GHC, profile="posix-unix",
                origin="upstream")
            self.assertEqual(code, 0, doc)
            self.assertEqual(doc["classification"], "pass")
            self.assertEqual(doc["source_sha256"],
                             driver.sha256_file(main))
            self.assertEqual(driver.check_report_dir(rep), [])


class LivePositive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs agree."""

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_live_multimodule_binary_prints_pinned_lines(self) -> None:
        """Positive boundary: the multi-module binary prints the
        pinned deterministic POSIX/FFI lines on a real leg."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            main = _stage_multi_corpus(Path(tmp))
            out = Path(tmp) / "multi.bin"
            cc = driver.compile_leg(GHC, main, out, 300)
            self.assertTrue(cc["ok"], cc["stderr"])
            leg = driver.run_leg(
                out, "42", Path(tmp) / "run", 60,
                extra_env={"W6_SEED_VALUE": "42"})
            self.assertEqual(leg["rc"], 0, leg["stderr"])
            lines = leg["stdout"].splitlines()
            self.assertIn("w6-multi: tag=w6-multi-lib", lines)
            self.assertIn("w6-multi: seed=Just \"42\"", lines)
            self.assertIn("w6-multi: strlen=13", lines)
            self.assertIn("w6-multi: dir=[\"a.txt\",\"b.txt\"]", lines)
            self.assertIn("w6-multi: fp=", leg["stdout"])

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_live_multimodule_fp_matches_lib_model(self) -> None:
        """Positive model check: the printed fingerprint equals the
        ``W6MultiLib`` fold recomputed independently in Python."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            main = _stage_multi_corpus(Path(tmp))
            out = Path(tmp) / "multi.bin"
            cc = driver.compile_leg(GHC, main, out, 300)
            self.assertTrue(cc["ok"], cc["stderr"])
            leg = driver.run_leg(
                out, "42", Path(tmp) / "run", 60,
                extra_env={"W6_SEED_VALUE": "42"})
            self.assertEqual(leg["rc"], 0, leg["stderr"])
            acc = 0
            for ch in "w6-multi-libJust \"42\"":
                acc = (acc * 31 + ord(ch)) % 1000003
            self.assertIn("w6-multi: fp=%d" % acc, leg["stdout"])

    def test_cached_upstream_tarballs_carry_suite_shape(self) -> None:
        """Positive real-corpus: every cached Wave-6 tarball present
        opens with the expected top directory and ``.cabal`` file."""
        found = [name for name, _ver in CACHED_UPSTREAM
                 if (HACKAGE_CACHE / name).is_dir()]
        if not found:
            self.skipTest("no cached Hackage tarballs on PATH")
        for name in found:
            versions = sorted((HACKAGE_CACHE / name).iterdir())
            self.assertTrue(versions, name)
            tarball = versions[-1] / ("%s-%s.tar.gz"
                                      % (name, versions[-1].name))
            self.assertTrue(tarball.is_file(), str(tarball))
            with tarfile.open(tarball, "r:gz") as tf:
                members = tf.getnames()
            top = "%s-%s" % (name, versions[-1].name)
            self.assertIn("%s/%s.cabal" % (top, name), members)

    def test_cached_diff_suite_is_multimodule_exitcode_stdio(self) -> None:
        """Positive real-corpus boundary: the cached ``Diff`` suite is
        an ``exitcode-stdio-1.0`` multi-module suite (``hs-source-dirs``
        + ``main-is``), the exact shape the suite-dir import path
        serves live."""
        tarball = HACKAGE_CACHE / "Diff" / "1.0.2" / "Diff-1.0.2.tar.gz"
        if not tarball.is_file():
            self.skipTest("Diff-1.0.2 not in the local Hackage cache")
        with tarfile.open(tarball, "r:gz") as tf:
            member = tf.extractfile("Diff-1.0.2/Diff.cabal")
            assert member is not None
            cabal = member.read().decode("utf-8")
        self.assertIn("test-suite diff-tests", cabal)
        self.assertIn("type: exitcode-stdio-1.0", cabal)
        self.assertIn("hs-source-dirs", cabal)
        self.assertIn("main-is: Test.hs", cabal)

    def test_independent_cbor_oracle_covers_full_64bit_range(self) -> None:
        """Positive contract pin: the independent RFC 8949 oracle
        emits canonical shortest-form heads across the full 64-bit
        range, including the high-bit-set 8-byte boundary."""
        self.assertEqual(_cbor_int(0).hex(), "00")
        self.assertEqual(_cbor_int(23).hex(), "17")
        self.assertEqual(_cbor_int(24).hex(), "1818")
        self.assertEqual(_cbor_int(4294967295).hex(), "1affffffff")
        self.assertEqual(_cbor_int(4294967296).hex(), "1b0000000100000000")
        self.assertEqual(_cbor_int(2 ** 63 - 1).hex(), "1b7fffffffffffffff")
        self.assertEqual(_cbor_int(2 ** 63).hex(), "1b8000000000000000")
        self.assertEqual(_cbor_int(2 ** 64 - 1).hex(), "1bffffffffffffffff")
        self.assertEqual(_cbor_int(-1).hex(), "20")
        self.assertEqual(_cbor_int(-25).hex(), "3818")
        self.assertEqual(_cbor_int(-2 ** 63).hex(), "3b7fffffffffffffff")
        self.assertEqual(_cbor_int(-2 ** 64).hex(), "3bffffffffffffffff")


class LiveNegative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail
    closed deterministically -- refusals, never crashes or passes."""

    def test_live_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "p", "s", Path(tmp) / "NoSuch.hs", "ghc",
                    "jvm-unknown-java25-ghc", work, rep, "42", 60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_live_missing_sibling_still_fail_closed(self) -> None:
        """Negative adversarial: a suite importing a module that does
        not exist anywhere still buckets ``compile-frontend`` -- the
        suite-dir import path opens no hole for phantom modules."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            corpus = Path(tmp) / "corpus"
            corpus.mkdir()
            main = corpus / "W6GhostMain.hs"
            main.write_text(
                "module Main (main) where\n"
                "import W6NoSuchModuleXyz (ghost)\n"
                "main :: IO ()\n"
                "main = putStrLn ghost\n",
                encoding="utf-8")
            doc, code, _work, rep = _run(
                self, package="w6-multi", suite="ghost", source=main,
                native=GHC, target=GHC, profile="posix-unix",
                origin="upstream")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "compile-frontend")
            self.assertIsNone(doc["native_rc"])
            self.assertIsNone(doc["target_rc"])
            # Neither leg built, so no re-run line exists; the
            # fail-closed marker is the classification itself.
            self.assertEqual(doc["reproducer"], "")
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_live_missing_c_symbol_buckets_c_ffi_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-live-bytes'\n"))
            target = _write_stub(
                Path(tmp) / "target-ghc",
                _failing_stub("Linking: undefined symbol: strlen"))
            doc, code, _work, rep = _run(
                self, package="w6-ffi", suite="strlen",
                source=probe_dir / "W6FfiStrlen.hs", native=native,
                target=target, profile="c-ffi")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "c-ffi-symbol")
            self.assertIsNone(doc["target_rc"])
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_live_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'w6-live-bytes'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("exec sleep 30\n"))
            doc, code, _work, _rep = _run(
                self, source=src, native=native, target=target,
                timeout=1)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "async-rts")
            self.assertTrue(doc["timed_out"])

    def test_live_stdout_divergence_buckets_output_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub("echo 'live-expected'\n"))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub("echo 'live-other'\n"))
            doc, code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_live_corrupt_report_refused_by_check(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            (rep / "p-s.suite.json").write_text(
                json.dumps({"package": "p"}), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertEqual(len(problems), 1)
            self.assertTrue(problems[0].startswith("bad-suite:"))

    def test_live_malformed_extra_source_refused(self) -> None:
        with self.assertRaises(ValueError):
            driver.parse_extra_source("no-colons-here")


if __name__ == "__main__":
    unittest.main()

