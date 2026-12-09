#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase B3a (w255): in-process
``--daemon`` / ``--lsp`` service leg for the unified ``ghc``.

``native-hs/unified-ghc-services`` exposes ``GHC.Driver.UnifiedLsp``:
``Content-Length``-framed LSP 3.17 JSON-RPC (``initialize`` /
``shutdown`` / ``exit`` / hover / pull and push diagnostics) plus
daemon epoch binding with a base-only SHA-256 fingerprint validated
fail-closed on stale epochs (``INV-COMP-008``). Everything runs
in-process: no ``ghcd`` subprocess, zero Hadrian, zero scripting
runtime in the built library (``INV-COMP-006/007``).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live
in this module):

* regression: the pre-slice failure was the absence of the service
  leg (no ``UnifiedLsp.hs``, no framing/epoch symbols, nothing to
  compile); now the owned files exist, the module carries the full
  contract, and ``ghc`` compiles it cleanly under ``-Wall -Werror``
  plus the full strict flag set with zero warnings.
* positive (+): the ``.cabal`` file carries all 8 strict flags and a
  base-only dependency set; owned sources are Hadrian-free and carry
  no subprocess or scripting-runtime references; ``Note [..]``
  cross-references resolve; SHA-256 matches ``hashlib`` on classic,
  long, and multibyte vectors; ``Content-Length`` counts UTF-8 bytes;
  a full session (initialize, hover, pull diagnostics, push
  diagnostics, shutdown, exit) answers byte-valid frames; and probes
  run with ``PATH`` stripped of every scripting tool.
* negative (-): stale/empty/malformed presenting fingerprints fail
  closed with zero stdout bytes; ``exit`` before ``shutdown``,
  requests before ``initialize``, requests after ``shutdown``,
  unknown methods, malformed JSON, and malformed/truncated/over-large
  frames all fail closed with the specified codes and diagnostics.
"""

from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SVC_DIR = ROOT / "native-hs" / "unified-ghc-services"
CABAL_FILE = SVC_DIR / "unified-ghc-services.cabal"
HS_FILE = SVC_DIR / "src" / "GHC" / "Driver" / "UnifiedLsp.hs"

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

REQUIRED_EXPORTS = [
    "LspFrameError",
    "renderLspFrameError",
    "maxLspFrameBytes",
    "frameLspBody",
    "parseLspFrame",
    "utf8ByteLength",
    "JVal",
    "parseJson",
    "renderJson",
    "jsonEscape",
    "jMethod",
    "jIdRaw",
    "jPath",
    "LspService",
    "DiagItem",
    "newLspService",
    "diagnosticsFor",
    "hoverAt",
    "renderPublishDiagnostics",
    "handleLspBody",
    "isExitRequest",
    "runLspSession",
    "serveLspInProcess",
    "DaemonEpoch",
    "EpochError",
    "renderEpochError",
    "isHexFingerprint",
    "sha256Hex",
    "bindDaemonEpoch",
    "validateDaemonEpoch",
]

EPOCH_NAME = "phase-B3a"
EPOCH_MATERIAL = "unified-ghc compiler+rts+codegen phase-B3a"

DEMO_URI = "file:///demo.hs"
DEMO_FACT = "**demoFact** :: Int \u2014 Demo \u2713"

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 30

PROBE_SRC = """\
module Main (main) where

import GHC.Driver.UnifiedLsp
  ( DaemonEpoch (..)
  , newLspService
  , sha256Hex
  , frameLspBody
  , serveLspInProcess
  , diagnosticsFor
  , renderPublishDiagnostics
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)

sampleDocs :: [(String, String)]
sampleDocs =
  [ ( "file:///demo.hs"
    , "module Demo where\\n\\n" ++ replicate 210 'x'
        ++ "\\nline with\\ttab\\nuse demoFact here\\n"
    )
  ]

sampleFacts :: [(String, String)]
sampleFacts = [("demoFact", "**demoFact** :: Int \\8212 Demo \\10003")]

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["fp"] -> do
      material <- getContents
      putStrLn (sha256Hex material)
    ["frame"] -> do
      body <- getContents
      putStr (frameLspBody body)
    ["serve", epochName, expectedFp, actualFp] -> do
      input <- getContents
      let svc = newLspService sampleDocs sampleFacts
          epoch = DaemonEpoch epochName expectedFp
          (code, out, err) = serveLspInProcess epoch actualFp svc input
      putStr out
      hPutStr stderr err
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
    ["push", uri] ->
      case lookup uri sampleDocs of
        Nothing -> putStrLn (renderPublishDiagnostics uri [])
        Just text ->
          putStrLn (renderPublishDiagnostics uri (diagnosticsFor uri text))
    _ -> do
      hPutStr stderr "usage: probe (fp | frame | serve NAME EXPECTED ACTUAL | push URI)\\n"
      exitWith (ExitFailure 2)
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    home_ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if home_ghcup.exists():
        return str(home_ghcup)
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)


def read_frames(data: bytes) -> list[bytes]:
    bodies: list[bytes] = []
    rest = data
    while rest:
        head, sep, tail = rest.partition(b"\r\n\r\n")
        if not sep:
            raise AssertionError(f"unframed trailing bytes: {rest!r}")
        length: int | None = None
        for line in head.split(b"\r\n"):
            name, colon, value = line.partition(b":")
            if colon and name.strip().lower() == b"content-length":
                length = int(value.strip())
        if length is None:
            raise AssertionError(f"frame without Content-Length: {head!r}")
        body = tail[:length]
        if len(body) != length:
            raise AssertionError(
                f"truncated frame: want {length}, have {len(body)}"
            )
        bodies.append(body)
        rest = tail[length:]
    return bodies


def code_lines(text: str) -> list[str]:
    """Source lines minus full-line ``--`` comments (doc prose may name
    the tools the code refuses to use)."""
    return [
        line for line in text.splitlines()
        if not line.lstrip().startswith("--")
    ]


class ProbeBuild(unittest.TestCase):
    """Build the strict-flags probe once per run: this is the
    build-clean proof (``-Wall -Werror`` over the new module)."""

    probe_bin: Path | None = None
    build_stderr: str = ""
    build_returncode: int = -1
    tmpdir: tempfile.TemporaryDirectory | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w255-lsp-probe-")
        tmp = Path(cls.tmpdir.name)
        (tmp / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        proc = subprocess.run(
            [ghc, "-O1", *STRICT_FLAGS, "-isrc", str(tmp / "Probe.hs"),
             "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe"),
             "--make"],
            capture_output=True,
            timeout=COMPILE_TIMEOUT,
            cwd=str(SVC_DIR),
        )
        cls.build_returncode = proc.returncode
        cls.build_stderr = proc.stderr.decode("utf-8", "replace")
        if proc.returncode == 0:
            cls.probe_bin = tmp / "probe"

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()
            cls.tmpdir = None

    def run_probe(self, args: list[str], input_bytes: bytes | None = None,
                  env: dict | None = None) -> subprocess.CompletedProcess:
        assert self.probe_bin is not None, "probe did not build"
        run_env = dict(os.environ)
        if env is not None:
            run_env.update(env)
        return subprocess.run(
            [str(self.probe_bin), *args],
            input=input_bytes,
            capture_output=True,
            timeout=PROBE_TIMEOUT,
            env=run_env,
        )

    def serve(self, bodies: list[bytes], actual_fp: str | None = None,
              expected_fp: str | None = None,
              name: str = EPOCH_NAME,
              env: dict | None = None,
              raw_input: bytes | None = None) -> subprocess.CompletedProcess:
        if expected_fp is None:
            expected_fp = hashlib.sha256(
                EPOCH_MATERIAL.encode("utf-8")).hexdigest()
        if actual_fp is None:
            actual_fp = expected_fp
        payload = (raw_input if raw_input is not None
                   else b"".join(frame(b) for b in bodies))
        return self.run_probe(
            ["serve", name, expected_fp, actual_fp],
            input_bytes=payload,
            env=env,
        )

    @staticmethod
    def initialize_body(id_raw: str = "1") -> bytes:
        return ('{"jsonrpc":"2.0","id":%s,"method":"initialize"}'
                % id_raw).encode("utf-8")

    @staticmethod
    def shutdown_body(id_raw: str = "2") -> bytes:
        return ('{"jsonrpc":"2.0","id":%s,"method":"shutdown"}'
                % id_raw).encode("utf-8")

    @staticmethod
    def exit_body() -> bytes:
        return b'{"jsonrpc":"2.0","method":"exit"}'

    @staticmethod
    def hover_body(line: int, char: int, id_raw: str = "3",
                   uri: str = DEMO_URI) -> bytes:
        return (
            '{"jsonrpc":"2.0","id":%s,"method":"textDocument/hover",'
            '"params":{"textDocument":{"uri":"%s"},'
            '"position":{"line":%d,"character":%d}}}'
            % (id_raw, uri, line, char)
        ).encode("utf-8")

    @staticmethod
    def diag_body(id_raw: str = "4", uri: str = DEMO_URI) -> bytes:
        return (
            '{"jsonrpc":"2.0","id":%s,'
            '"method":"textDocument/diagnostic",'
            '"params":{"textDocument":{"uri":"%s"}}}'
            % (id_raw, uri)
        ).encode("utf-8")


class TestGoal0037W255Regression(ProbeBuild):
    """Regression: the pre-slice absence of the service leg is repaired."""

    def test_regression_owned_files_exist(self) -> None:
        self.assertTrue(CABAL_FILE.is_file(), f"missing {CABAL_FILE}")
        self.assertTrue(HS_FILE.is_file(), f"missing {HS_FILE}")

    def test_regression_module_header_names_contract(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.UnifiedLsp", text)
        self.assertIn("GHC.Driver.UnifiedLsp", CABAL_FILE.read_text(
            encoding="utf-8"))

    def test_regression_exports_present(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in REQUIRED_EXPORTS:
            self.assertIn(name, header, f"export missing: {name}")
            self.assertRegex(
                text, r"(?m)^(%s\b|data %s\b)" % (re.escape(name),
                                                  re.escape(name)),
                f"top-level definition missing: {name}",
            )

    def test_regression_strict_build_is_clean(self) -> None:
        self.assertEqual(
            self.build_returncode, 0,
            f"strict build failed:\n{self.build_stderr[-4000:]}",
        )
        self.assertEqual(self.build_stderr, "",
                         f"warnings under -Werror:\n{self.build_stderr[-2000:]}")
        self.assertIsNotNone(self.probe_bin)
        assert self.probe_bin is not None
        self.assertTrue(self.probe_bin.exists())

    def test_regression_epoch_binding_is_stable(self) -> None:
        material = EPOCH_MATERIAL.encode("utf-8")
        first = self.run_probe(["fp"], input_bytes=material)
        second = self.run_probe(["fp"], input_bytes=material)
        self.assertEqual(first.returncode, 0)
        self.assertEqual(first.stdout, second.stdout)
        self.assertEqual(
            first.stdout.decode("utf-8").strip(),
            hashlib.sha256(material).hexdigest(),
        )


class TestGoal0037W255Positive(ProbeBuild):
    """Positive (+): strict build, live dispatch, oracle digests."""

    def test_plus_cabal_carries_all_strict_flags(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text, f"strict flag missing: {flag}")

    def test_plus_cabal_is_base_only(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        depends = text.split("build-depends:")[1]
        self.assertIn("base", depends)
        for forbidden in ("process", "bytestring", "text", "cryptonite",
                          "cryptohash", "sha"):
            self.assertNotIn(
                forbidden, depends.lower(),
                f"non-base dependency: {forbidden}",
            )

    def test_plus_owned_sources_are_hadrian_free(self) -> None:
        for path in (CABAL_FILE, HS_FILE):
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                context = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn(
                    "hadrian-free", context.lower(),
                    f"{path}: non-Hadrian-free hadrian reference: "
                    f"{context!r}",
                )

    def test_plus_no_subprocess_or_scripting_runtime(self) -> None:
        code = "\n".join(code_lines(HS_FILE.read_text(encoding="utf-8")))
        for token in (r"System\.Process", r"createProcess", r"callProcess",
                      r"readProcess", r"readCreateProcess", r"runProcess",
                      r"rawSystem", r"\bsystem\b", r"\bshell\b"):
            self.assertIsNone(
                re.search(token, code),
                f"subprocess token in module code: {token}",
            )
        combined = (CABAL_FILE.read_text(encoding="utf-8") + "\n" + code)
        self.assertIsNone(
            re.search(r"python", combined, re.IGNORECASE),
            "scripting-runtime reference in owned sources",
        )

    def test_plus_note_cross_references_resolve(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        seen = set(re.findall(r"See Note \[(.+?)\]", text))
        defined = set(re.findall(r"(?<!See )Note \[(.+?)\]", text))
        self.assertTrue(seen, "no See Note references")
        for note in seen:
            self.assertIn(note, defined, f"See Note without Note: {note}")

    def test_plus_sha256_matches_hashlib_oracle(self) -> None:
        vectors = [
            "",
            "abc",
            "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq",
            "x" * 200,
            "a" * 1000,
            "h\u00e9llo w\u00f6rld \u2014 \u2713",
        ]
        for material in vectors:
            raw = material.encode("utf-8")
            proc = self.run_probe(["fp"], input_bytes=raw)
            self.assertEqual(proc.returncode, 0, material)
            self.assertEqual(
                proc.stdout.decode("utf-8").strip(),
                hashlib.sha256(raw).hexdigest(),
                f"digest mismatch: {material!r}",
            )

    def test_plus_frame_counts_utf8_bytes(self) -> None:
        bodies = [
            b"{}",
            "h\u00e9llo w\u00f6rld \u2014 \u2713".encode("utf-8"),
            b"x" * 5000,
        ]
        for body in bodies:
            proc = self.run_probe(["frame"], input_bytes=body)
            self.assertEqual(proc.returncode, 0)
            head, sep, tail = proc.stdout.partition(b"\r\n\r\n")
            self.assertTrue(sep, "no header/body separator")
            self.assertIn(
                ("Content-Length: %d" % len(body)).encode("ascii"), head)
            self.assertEqual(tail, body)

    def test_plus_full_session_answers_byte_valid_frames(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            self.hover_body(4, 5, "2"),
            self.diag_body("3"),
            self.shutdown_body("4"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"id":1', bodies[0])
        self.assertIn(b'"capabilities"', bodies[0])
        self.assertIn(b'"id":2', bodies[1])
        self.assertIn(DEMO_FACT.encode("utf-8"), bodies[1])
        self.assertIn(b'"id":3', bodies[2])
        self.assertIn(b'"kind":"full"', bodies[2])
        self.assertIn(b'"line":2', bodies[2])
        self.assertIn(b'"line":3', bodies[2])
        self.assertIn(b'"id":4', bodies[3])
        self.assertIn(b'"result":null', bodies[3])

    def test_plus_pull_diagnostics_carry_both_items(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            self.diag_body("7"),
            self.shutdown_body("8"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"line":2', bodies[1])
        self.assertIn(b'"character":200', bodies[1])
        self.assertIn(b"line exceeds 200 characters", bodies[1])
        self.assertIn(b'"line":3', bodies[1])
        self.assertIn(b'"character":9', bodies[1])
        self.assertIn(b"tab character", bodies[1])
        self.assertIn(b'"source":"unified-ghc"', bodies[1])

    def test_plus_push_notification_shape(self) -> None:
        proc = self.run_probe(["push", DEMO_URI])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        body = proc.stdout.decode("utf-8")
        self.assertIn("textDocument/publishDiagnostics", body)
        self.assertIn(DEMO_URI, body)
        self.assertIn("line exceeds 200 characters", body)
        self.assertIn("tab character", body)
        proc = self.run_probe(["push", "file:///missing.hs"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn('"diagnostics":[]', proc.stdout.decode("utf-8"))

    def test_plus_hover_unknown_symbol_is_null(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            self.hover_body(0, 1, "2"),
            self.shutdown_body("3"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"id":2', bodies[1])
        self.assertIn(b'"result":null', bodies[1])

    def test_plus_probes_run_without_scripting_tools_on_path(self) -> None:
        env = {"PATH": "/nonexistent-w255-dir"}
        proc = self.run_probe(["fp"], input_bytes=b"abc", env=env)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout.decode("utf-8").strip(),
                         hashlib.sha256(b"abc").hexdigest())
        proc = self.serve(
            [self.initialize_body("1"), self.shutdown_body("2"),
             self.exit_body()],
            env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_plus_built_probe_links_no_scripting_runtime(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        assert self.probe_bin is not None
        out = subprocess.run(
            ["strings", str(self.probe_bin)], capture_output=True,
            timeout=PROBE_TIMEOUT,
        ).stdout.lower()
        self.assertNotIn(b"python", out)


class TestGoal0037W255Negative(ProbeBuild):
    """Negative (-): stale epochs and corrupt input fail closed."""

    def assert_refused(self, bodies: list[bytes],
                       actual_fp: str | None = None,
                       expected_fp: str | None = None,
                       raw_input: bytes | None = None,
                       stderr_hint: bytes = b"") -> subprocess.CompletedProcess:
        if expected_fp is None:
            expected_fp = hashlib.sha256(
                EPOCH_MATERIAL.encode("utf-8")).hexdigest()
        presented = expected_fp if actual_fp is None else actual_fp
        if raw_input is None:
            raw_input = b"".join(frame(b) for b in bodies)
        proc = self.run_probe(
            ["serve", EPOCH_NAME, expected_fp, presented],
            input_bytes=raw_input,
        )
        self.assertNotEqual(proc.returncode, 0, "stale input unexpectedly ok")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if stderr_hint:
            self.assertIn(stderr_hint, proc.stderr)
        return proc

    def test_minus_stale_epoch_fails_closed(self) -> None:
        self.assert_refused(
            [self.initialize_body("1"), self.exit_body()],
            actual_fp="0" * 64,
            stderr_hint=b"stale daemon epoch",
        )

    def test_minus_empty_presenter_fails_closed(self) -> None:
        self.assert_refused(
            [self.initialize_body("1")],
            actual_fp="",
            stderr_hint=b"stale daemon epoch",
        )

    def test_minus_malformed_presenter_fails_closed(self) -> None:
        self.assert_refused(
            [self.initialize_body("1")],
            actual_fp="xyz-not-hex",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_uppercase_presenter_fails_closed(self) -> None:
        canonical = hashlib.sha256(
            EPOCH_MATERIAL.encode("utf-8")).hexdigest()
        self.assert_refused(
            [self.initialize_body("1")],
            actual_fp=canonical.upper(),
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_truncated_presenter_fails_closed(self) -> None:
        canonical = hashlib.sha256(
            EPOCH_MATERIAL.encode("utf-8")).hexdigest()
        self.assert_refused(
            [self.initialize_body("1")],
            actual_fp=canonical[:32],
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_exit_before_shutdown(self) -> None:
        proc = self.serve([self.exit_body()])
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"exit before shutdown", proc.stderr)

    def test_minus_malformed_frame_fails_closed(self) -> None:
        self.assert_refused(
            [], raw_input=b"Content-Length: xx\r\n\r\n",
            stderr_hint=b"malformed frame",
        )
        self.assert_refused(
            [], raw_input=b"hello\n",
            stderr_hint=b"malformed frame",
        )
        self.assert_refused(
            [], raw_input=b"Content-Length: 1\r\n\r\n",
            stderr_hint=b"malformed frame",
        )
        self.assert_refused(
            [], raw_input=b"Content-Length: 99\r\n\r\nshort",
            stderr_hint=b"malformed frame",
        )

    def test_minus_over_large_frame_refused_without_allocating(self) -> None:
        proc = self.serve(
            [], raw_input=b"Content-Length: 67108865\r\n\r\n",
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"body too large", proc.stderr)

    def test_minus_unknown_method_with_id(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            b'{"jsonrpc":"2.0","id":9,"method":"workspace/nope"}',
            self.shutdown_body("3"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"id":9', bodies[1])
        self.assertIn(b'"code":-32601', bodies[1])

    def test_minus_unknown_notification_stays_silent(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            b'{"jsonrpc":"2.0","method":"workspace/nope"}',
            self.shutdown_body("3"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 2)

    def test_minus_malformed_json_answers_parse_error(self) -> None:
        proc = self.serve([
            b"{{{",
            self.initialize_body("1"),
            self.shutdown_body("2"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32700', bodies[0])
        self.assertIn(b'"id":null', bodies[0])
        self.assertIn(b'"capabilities"', bodies[1])

    def test_minus_request_before_initialize(self) -> None:
        proc = self.serve([
            self.hover_body(4, 5, "1"),
            self.shutdown_body("2"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b'"code":-32002', bodies[0])

    def test_minus_request_after_shutdown(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            self.shutdown_body("2"),
            self.hover_body(4, 5, "3"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32600', bodies[2])

    def test_minus_methodless_request_with_id(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            b'{"jsonrpc":"2.0","id":5}',
            self.shutdown_body("2"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32600', bodies[1])

    def test_minus_hover_unknown_document_is_null(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            self.hover_body(0, 0, "2", uri="file:///missing.hs"),
            self.shutdown_body("3"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"result":null', bodies[1])

    def test_minus_diag_unknown_document_is_empty(self) -> None:
        proc = self.serve([
            self.initialize_body("1"),
            self.diag_body("2", uri="file:///missing.hs"),
            self.shutdown_body("3"),
            self.exit_body(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"items":[]', bodies[1])


if __name__ == "__main__":
    unittest.main()
