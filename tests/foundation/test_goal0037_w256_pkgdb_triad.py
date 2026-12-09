#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase C3 (w256): native ``.conf`` /
``.pkg-cas`` package-db resolver (``UnifiedPkgDb.hs``, ``INV-COMP-008``).

``native-hs/unified-ghc-pkgdb`` exposes ``GHC.Driver.UnifiedPkgDb``:
deterministic GHC installed-package ``.conf`` unit-id parsing,
``.pkg-cas`` CAS receipt parsing, ``-package`` / ``-package-id`` /
``-hide-all-packages`` visibility resolution, and a strict
compiler+RTS+CAS-schema epoch binding whose SHA-256 fingerprint is
validated fail-closed on epoch mismatch, dangling dependencies, or
cyclic unit dependencies. The library is Hadrian-free and links only
against ``base`` (``INV-COMP-006/007``).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live
in this module):

* regression: the pre-slice absence of the resolver leg (no
  ``UnifiedPkgDb.hs``, no parsing/visibility/epoch symbols, nothing
  to compile); now the owned files exist, the module carries the full
  contract, and ``ghc`` compiles it cleanly under ``-Wall -Werror``
  plus the full strict flag set with zero warnings.
* positive (+): the ``.cabal`` file carries all 8 strict flags and a
  base-only dependency set; owned sources are Hadrian-free and carry
  no subprocess or scripting-runtime references; ``Note [..]``
  cross-references resolve; SHA-256 matches ``hashlib`` on classic,
  long, and multibyte vectors; ``.conf`` / ``.pkg-cas`` samples parse
  to their unit ids; canonical rendering round-trips byte-identically;
  default, ``-hide-all-packages`` + ``-package``, and ``-package-id``
  visibility resolve deterministically; dependency order is
  topological and stable; epoch-bound resolution succeeds on the
  matching fingerprint; and probes run with ``PATH`` stripped of
  every scripting tool.
* negative (-): stale/empty/malformed presenting fingerprints, bad
  expected triples, cyclic/self-cyclic unit dependencies, dangling
  dependencies, duplicate unit ids, unknown packages/ids, bad flags,
  and malformed ``.conf`` / ``.pkg-cas`` inputs all fail closed with
  zero stdout bytes and a diagnostic on stderr.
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
PKG_DIR = ROOT / "native-hs" / "unified-ghc-pkgdb"
CABAL_FILE = PKG_DIR / "unified-ghc-pkgdb.cabal"
HS_FILE = PKG_DIR / "src" / "GHC" / "Driver" / "UnifiedPkgDb.hs"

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
    "PkgDbError",
    "renderPkgDbError",
    "PkgUnit",
    "parseConf",
    "renderConf",
    "CasReceipt",
    "parseCasReceipt",
    "renderCasReceipt",
    "PkgFlag",
    "parsePkgArgs",
    "resolveVisibility",
    "PkgEpoch",
    "mkPkgEpoch",
    "EpochError",
    "renderEpochError",
    "isHexFingerprint",
    "sha256Hex",
    "epochMaterial",
    "epochFingerprint",
    "validateEpoch",
    "topoSortUnits",
    "resolveAndValidate",
]

EPOCH_COMPILER_MATERIAL = "w256-pkgdb-compiler"
EPOCH_RTS_MATERIAL = "w256-pkgdb-rts"
EPOCH_SCHEMA = "pkg-cas/1"
COMPILER_FP = hashlib.sha256(EPOCH_COMPILER_MATERIAL.encode()).hexdigest()
RTS_FP = hashlib.sha256(EPOCH_RTS_MATERIAL.encode()).hexdigest()
EPOCH_MATERIAL = (
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\ncas-schema={EPOCH_SCHEMA}\n"
)
EPOCH_FP = hashlib.sha256(EPOCH_MATERIAL.encode()).hexdigest()

UID_GHC_PRIM = "ghc-prim-0.12.0.0-aaaa"
UID_INTEGER_GMP = "integer-gmp-1.1-bbbb"
UID_BASE = "base-4.20.0.0-cccc"
UID_CONTAINERS = "containers-0.7-dddd"

CONF_GHC_PRIM = (
    "name: ghc-prim\n"
    "version: 0.12.0.0\n"
    f"id: {UID_GHC_PRIM}\n"
    "depends:\n"
    "exposed: True\n"
    "exposed-modules: GHC.Prim\n"
)
CONF_INTEGER_GMP = (
    "name: integer-gmp\n"
    "version: 1.1\n"
    f"id: {UID_INTEGER_GMP}\n"
    f"depends: {UID_GHC_PRIM}\n"
    "exposed: True\n"
    "exposed-modules: GHC.Integer\n"
)
CONF_BASE = (
    "name: base\n"
    "version: 4.20.0.0\n"
    f"id: {UID_BASE}\n"
    f"depends: {UID_GHC_PRIM} {UID_INTEGER_GMP}\n"
    "exposed: True\n"
    "exposed-modules: Data.List Data.Maybe\n"
)
CONF_CONTAINERS = (
    "name: containers\n"
    "version: 0.7\n"
    f"id: {UID_CONTAINERS}\n"
    f"depends: {UID_BASE} {UID_GHC_PRIM}\n"
    "exposed: False\n"
    "exposed-modules: Data.Map\n"
)

SAMPLE_DB = [CONF_GHC_PRIM, CONF_INTEGER_GMP, CONF_BASE, CONF_CONTAINERS]

RECEIPT_BASE = (
    f"unit-id: {UID_BASE}\n"
    f"artifact-sha256: {EPOCH_FP}\n"
    "cas-schema: pkg-cas/1\n"
    f"compiler-fingerprint: {COMPILER_FP}\n"
    f"rts-fingerprint: {RTS_FP}\n"
)

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 30

PROBE_SRC = """\
module Main (main) where

import GHC.Driver.UnifiedPkgDb
  ( epochFingerprint
  , mkPkgEpoch
  , parseCasReceipt
  , parseConf
  , receiptUnitId
  , renderCasReceipt
  , renderConf
  , renderEpochError
  , renderPkgDbError
  , resolveAndValidate
  , sha256Hex
  , topoSortUnits
  , unitId
  , validateEpoch
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["fp"] -> do
      input <- getContents
      putStrLn (sha256Hex input)
    ["epoch", compiler, rts, schema, presenter] ->
      case mkPkgEpoch compiler rts schema of
        Left epochErr -> errExit 1 (renderEpochError epochErr)
        Right epoch -> case validateEpoch epoch presenter of
          Left epochErr -> errExit 1 (renderEpochError epochErr)
          Right () -> putStrLn (epochFingerprint epoch)
    ["parse-conf"] -> do
      input <- getContents
      case parseConf input of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right unit -> putStrLn (unitId unit)
    ["parse-receipt"] -> do
      input <- getContents
      case parseCasReceipt input of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right receipt -> putStrLn (receiptUnitId receipt)
    ["render-conf"] -> do
      input <- getContents
      case parseConf input of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right unit -> putStr (renderConf unit)
    ["render-receipt"] -> do
      input <- getContents
      case parseCasReceipt input of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right receipt -> putStr (renderCasReceipt receipt)
    ["topo"] -> do
      input <- getContents
      case mapM parseConf (splitUnits (lines input)) of
        Left dbErr -> errExit 1 (renderPkgDbError dbErr)
        Right units -> case topoSortUnits units of
          Left dbErr -> errExit 1 (renderPkgDbError dbErr)
          Right ordered -> mapM_ (putStrLn . unitId) ordered
    ["resolve", compiler, rts, schema] -> do
      input <- getContents
      case lines input of
        (presenter : argLine : rest) ->
          case mkPkgEpoch compiler rts schema of
            Left epochErr -> errExit 1 (renderEpochError epochErr)
            Right epoch ->
              case mapM parseConf (splitUnits rest) of
                Left dbErr -> errExit 1 (renderPkgDbError dbErr)
                Right units ->
                  case resolveAndValidate epoch presenter
                       (words argLine) units of
                    Left dbErr -> errExit 1 (renderPkgDbError dbErr)
                    Right visible -> mapM_ (putStrLn . unitId) visible
        _ -> errExit 1 "malformed resolve input"
    _ -> errExit 2 "usage: probe (fp|epoch|parse-conf|parse-receipt|render-conf|render-receipt|topo|resolve)"

splitUnits :: [String] -> [String]
splitUnits lns = map unlines (filter (any (not . null)) (go lns))
  where
    go :: [String] -> [[String]]
    go [] = []
    go xs =
      let (chunk, rest) = break (== "---") xs
      in chunk : case rest of
        [] -> []
        (_ : more) -> go more

errExit :: Int -> String -> IO a
errExit code msg = do
  hPutStr stderr (msg ++ "\\n")
  exitWith (ExitFailure code)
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


def db_text(confs: list[str]) -> str:
    return "\n---\n".join(c.rstrip("\n") for c in confs) + "\n"


def resolve_input(presenter: str, arg_line: str, confs: list[str]) -> bytes:
    return (f"{presenter}\n{arg_line}\n{db_text(confs)}").encode("utf-8")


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
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w256-pkgdb-probe-")
        tmp = Path(cls.tmpdir.name)
        (tmp / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        proc = subprocess.run(
            [ghc, "-O1", *STRICT_FLAGS, "-isrc", str(tmp / "Probe.hs"),
             "-outputdir", str(tmp / "obj"), "-o", str(tmp / "probe"),
             "--make"],
            capture_output=True,
            timeout=COMPILE_TIMEOUT,
            cwd=str(PKG_DIR),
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

    def resolve(self, arg_line: str, confs: list[str],
                presenter: str | None = None,
                compiler: str = COMPILER_FP,
                rts: str = RTS_FP,
                schema: str = EPOCH_SCHEMA) -> subprocess.CompletedProcess:
        if presenter is None:
            presenter = EPOCH_FP
        return self.run_probe(
            ["resolve", compiler, rts, schema],
            input_bytes=resolve_input(presenter, arg_line, confs),
        )


class TestGoal0037W256Regression(ProbeBuild):
    """Regression: the pre-slice absence of the resolver leg is repaired."""

    def test_regression_owned_files_exist(self) -> None:
        self.assertTrue(CABAL_FILE.is_file(), f"missing {CABAL_FILE}")
        self.assertTrue(HS_FILE.is_file(), f"missing {HS_FILE}")

    def test_regression_module_header_names_contract(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.UnifiedPkgDb", text)
        self.assertIn("GHC.Driver.UnifiedPkgDb", CABAL_FILE.read_text(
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
        proc = self.run_probe(
            ["epoch", COMPILER_FP, RTS_FP, EPOCH_SCHEMA, EPOCH_FP])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), EPOCH_FP)
        again = self.run_probe(
            ["epoch", COMPILER_FP, RTS_FP, EPOCH_SCHEMA, EPOCH_FP])
        self.assertEqual(again.stdout, proc.stdout)


class TestGoal0037W256Positive(ProbeBuild):
    """Positive (+): strict build, live parsing, resolution, oracle digests."""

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
            "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopnopq",
            "x" * 200,
            "a" * 1000,
            "héllo wörld — ✓",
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

    def test_plus_conf_samples_parse_to_unit_ids(self) -> None:
        for conf, uid in ((CONF_GHC_PRIM, UID_GHC_PRIM),
                          (CONF_INTEGER_GMP, UID_INTEGER_GMP),
                          (CONF_BASE, UID_BASE),
                          (CONF_CONTAINERS, UID_CONTAINERS)):
            proc = self.run_probe(
                ["parse-conf"], input_bytes=conf.encode("utf-8"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.decode("utf-8").strip(), uid)

    def test_plus_receipt_sample_parses_to_unit_id(self) -> None:
        proc = self.run_probe(
            ["parse-receipt"], input_bytes=RECEIPT_BASE.encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), UID_BASE)

    def test_plus_render_roundtrip_is_byte_identical(self) -> None:
        for conf in (*SAMPLE_DB, RECEIPT_BASE):
            mode = ("render-receipt" if conf.startswith("unit-id:")
                    else "render-conf")
            parse_mode = ("parse-receipt" if conf.startswith("unit-id:")
                          else "parse-conf")
            first = self.run_probe(
                [mode], input_bytes=conf.encode("utf-8"))
            self.assertEqual(first.returncode, 0, first.stderr)
            second = self.run_probe([mode], input_bytes=first.stdout)
            self.assertEqual(
                second.stdout, first.stdout,
                f"rendering not stable for {mode}",
            )
            reparsed = self.run_probe([parse_mode], input_bytes=first.stdout)
            self.assertEqual(reparsed.returncode, 0, reparsed.stderr)

    def test_plus_default_visibility_exposes_unhidden_units(self) -> None:
        proc = self.resolve("", SAMPLE_DB)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            [UID_BASE, UID_GHC_PRIM, UID_INTEGER_GMP],
        )

    def test_plus_hide_all_then_package_reexposes(self) -> None:
        proc = self.resolve("-hide-all-packages -package base", SAMPLE_DB)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").split(), [UID_BASE])

    def test_plus_package_id_exposes_hidden_unit(self) -> None:
        proc = self.resolve(
            f"-hide-all-packages -package-id {UID_CONTAINERS}", SAMPLE_DB)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(), [UID_CONTAINERS])

    def test_plus_package_id_of_visible_unit_is_stable(self) -> None:
        proc = self.resolve(f"-package-id {UID_BASE}", SAMPLE_DB)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(UID_BASE, proc.stdout.decode("utf-8").split())

    def test_plus_topo_order_puts_dependencies_first(self) -> None:
        proc = self.run_probe(
            ["topo"], input_bytes=db_text(SAMPLE_DB).encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        order = proc.stdout.decode("utf-8").split()
        self.assertEqual(
            order,
            [UID_GHC_PRIM, UID_INTEGER_GMP, UID_BASE, UID_CONTAINERS],
        )

    def test_plus_resolution_is_byte_deterministic(self) -> None:
        first = self.resolve("-hide-all-packages -package base", SAMPLE_DB)
        second = self.resolve("-hide-all-packages -package base", SAMPLE_DB)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(first.stdout, second.stdout)

    def test_plus_probes_run_without_scripting_tools_on_path(self) -> None:
        env = {"PATH": "/nonexistent-w256-dir"}
        proc = self.run_probe(["fp"], input_bytes=b"abc", env=env)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout.decode("utf-8").strip(),
                         hashlib.sha256(b"abc").hexdigest())
        proc = self.resolve("", SAMPLE_DB)
        direct = self.run_probe(
            ["resolve", COMPILER_FP, RTS_FP, EPOCH_SCHEMA],
            input_bytes=resolve_input(EPOCH_FP, "", SAMPLE_DB),
            env=env,
        )
        self.assertEqual(direct.returncode, 0, direct.stderr)
        self.assertEqual(direct.stdout, proc.stdout)

    def test_plus_built_probe_links_no_scripting_runtime(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        assert self.probe_bin is not None
        out = subprocess.run(
            ["strings", str(self.probe_bin)], capture_output=True,
            timeout=PROBE_TIMEOUT,
        ).stdout.lower()
        self.assertNotIn(b"python", out)


class TestGoal0037W256Negative(ProbeBuild):
    """Negative (-): stale epochs and corrupt input fail closed."""

    def assert_refused(self, arg_line: str, confs: list[str],
                       presenter: str | None = None,
                       stderr_hint: bytes = b"",
                       compiler: str = COMPILER_FP,
                       rts: str = RTS_FP,
                       schema: str = EPOCH_SCHEMA) -> subprocess.CompletedProcess:
        proc = self.resolve(arg_line, confs, presenter=presenter,
                            compiler=compiler, rts=rts, schema=schema)
        self.assertNotEqual(proc.returncode, 0, "stale input unexpectedly ok")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if stderr_hint:
            self.assertIn(stderr_hint, proc.stderr)
        return proc

    def test_minus_stale_epoch_fails_closed(self) -> None:
        self.assert_refused(
            "", SAMPLE_DB,
            presenter="0" * 64,
            stderr_hint=b"stale package-db epoch",
        )

    def test_minus_empty_presenter_fails_closed(self) -> None:
        self.assert_refused(
            "", SAMPLE_DB,
            presenter="",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_malformed_presenter_fails_closed(self) -> None:
        self.assert_refused(
            "", SAMPLE_DB,
            presenter="xyz-not-hex",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_uppercase_presenter_fails_closed(self) -> None:
        self.assert_refused(
            "", SAMPLE_DB,
            presenter=EPOCH_FP.upper(),
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_truncated_presenter_fails_closed(self) -> None:
        self.assert_refused(
            "", SAMPLE_DB,
            presenter=EPOCH_FP[:32],
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_bad_expected_triple_fails_closed(self) -> None:
        proc = self.run_probe(
            ["epoch", "not-a-digest", RTS_FP, EPOCH_SCHEMA, EPOCH_FP])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad expected epoch triple", proc.stderr)
        self.assert_refused(
            "", SAMPLE_DB,
            compiler="not-a-digest",
            stderr_hint=b"bad expected epoch triple",
        )

    def test_minus_self_cycle_fails_closed(self) -> None:
        conf = (
            "name: loop\nversion: 1.0\nid: loop-1.0-eeee\n"
            "depends: loop-1.0-eeee\nexposed: True\n"
        )
        self.assert_refused(
            "", [conf],
            stderr_hint=b"cyclic unit dependencies",
        )

    def test_minus_pair_cycle_fails_closed(self) -> None:
        conf_a = (
            "name: cyc-a\nversion: 1.0\nid: cyc-a-1.0-eeee\n"
            "depends: cyc-b-1.0-ffff\nexposed: True\n"
        )
        conf_b = (
            "name: cyc-b\nversion: 1.0\nid: cyc-b-1.0-ffff\n"
            "depends: cyc-a-1.0-eeee\nexposed: True\n"
        )
        proc = self.assert_refused(
            "", [conf_a, conf_b],
            stderr_hint=b"cyclic unit dependencies",
        )
        self.assertIn(b"cyc-a-1.0-eeee", proc.stderr)
        self.assertIn(b"cyc-b-1.0-ffff", proc.stderr)

    def test_minus_dangling_dependency_fails_closed(self) -> None:
        conf = (
            "name: orphan\nversion: 1.0\nid: orphan-1.0-eeee\n"
            "depends: missing-9.9-ffff\nexposed: True\n"
        )
        self.assert_refused(
            "", [conf],
            stderr_hint=b"dangling unit dependency",
        )

    def test_minus_duplicate_unit_id_fails_closed(self) -> None:
        self.assert_refused(
            "", [CONF_BASE, CONF_BASE],
            stderr_hint=b"duplicate unit id",
        )

    def test_minus_unknown_package_fails_closed(self) -> None:
        self.assert_refused(
            "-hide-all-packages -package nosuchpkg", SAMPLE_DB,
            stderr_hint=b"unknown package",
        )

    def test_minus_unknown_unit_id_fails_closed(self) -> None:
        self.assert_refused(
            "-hide-all-packages -package-id nosuch-1.0-eeee", SAMPLE_DB,
            stderr_hint=b"unknown unit id",
        )

    def test_minus_bad_flag_fails_closed(self) -> None:
        self.assert_refused(
            "-hide-all-packages -package", SAMPLE_DB,
            stderr_hint=b"bad package flag",
        )
        self.assert_refused(
            "--unknown-flag", SAMPLE_DB,
            stderr_hint=b"bad package flag",
        )

    def test_minus_conf_without_colon_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-conf"], input_bytes=b"name base\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed package-db entry", proc.stderr)

    def test_minus_conf_missing_id_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-conf"], input_bytes=b"name: base\nversion: 1.0\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed package-db entry", proc.stderr)

    def test_minus_conf_bad_exposed_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-conf"],
            input_bytes=(f"name: base\nversion: 1.0\nid: {UID_BASE}\n"
                         "exposed: yes\n").encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")

    def test_minus_conf_duplicate_key_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-conf"],
            input_bytes=(f"name: base\nname: base\nversion: 1.0\n"
                         f"id: {UID_BASE}\n").encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"duplicate conf key", proc.stderr)

    def test_minus_receipt_bad_digest_fails_closed(self) -> None:
        bad = RECEIPT_BASE.replace(
            f"artifact-sha256: {EPOCH_FP}", "artifact-sha256: xyz")
        proc = self.run_probe(
            ["parse-receipt"], input_bytes=bad.encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed package-db entry", proc.stderr)

    def test_minus_receipt_missing_key_fails_closed(self) -> None:
        lines = [line for line in RECEIPT_BASE.splitlines(keepends=True)
                 if not line.startswith("rts-fingerprint:")]
        proc = self.run_probe(
            ["parse-receipt"], input_bytes="".join(lines).encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")


if __name__ == "__main__":
    unittest.main()
