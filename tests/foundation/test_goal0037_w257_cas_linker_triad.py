#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase D3 (w257): in-process
``.pkg-cas`` artifact linker (``UnifiedCasLinker.hs``, ``INV-COMP-008``).

``native-hs/unified-ghc-cas`` exposes ``GHC.Driver.UnifiedCasLinker``:
deterministic ``.pkg-cas`` key derivation binding the compiler+RTS+
codegen+CAS-schema epoch fingerprint, atomic in-process CAS object
put/get, and closed-world link-order verification failing closed on
stale epochs, missing home units, or absent CAS objects.  The library
is Hadrian-free and links only against ``base`` (``INV-COMP-006/007``).

The suite never spawns a nested nix shell: ``ghc_binary`` resolves a
``ghc`` already on ``PATH`` (``PINNED_GHC``, ``~/.ghcup``, then
``PATH``) and skips when none is present, so tests running inside an
active Nix shell never re-enter nix evaluation.  The ``JAVA_HOME`` /
``javac`` guard inputs are inspected before any toolchain decision,
and every ``subprocess`` call site is audited for the nix launcher
(see ``test_plus_toolchain_guard_order``).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live
in this module):

* regression: the pre-slice absence of the linker leg (no
  ``UnifiedCasLinker.hs``, no epoch/key/store/link-order symbols,
  nothing to compile); now the owned files exist, the module carries
  the full contract, and ``ghc`` compiles it cleanly under
  ``-Wall -Werror`` plus the full strict flag set with zero warnings.
* positive (+): the ``.cabal`` file carries all 8 strict flags and a
  base-only dependency set; owned sources are Hadrian-free and carry
  no subprocess or scripting-runtime references; ``Note [..]``
  cross-references resolve in both directions; SHA-256 matches
  ``hashlib`` on classic, long, and multibyte vectors; CAS key
  derivation matches the ``hashlib`` oracle and rotates with the
  epoch; home-unit samples parse to their unit ids; canonical
  rendering round-trips byte-identically; dependency order is
  topological and stable; epoch-bound linking succeeds on the
  matching fingerprint; put/get round-trips and failed puts leave
  the store unchanged; and probes run with ``PATH`` stripped of
  every scripting tool.
* negative (-): stale/empty/malformed presenting fingerprints, bad
  expected quadruples, cyclic home-unit dependencies, missing home
  units, absent CAS objects, unknown keys, duplicate unit ids, bad
  unit ids, empty contents, malformed keys, and malformed home-unit
  inputs all fail closed with zero stdout bytes and a diagnostic on
  stderr.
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
PKG_DIR = ROOT / "native-hs" / "unified-ghc-cas"
CABAL_FILE = PKG_DIR / "unified-ghc-cas.cabal"
HS_FILE = PKG_DIR / "src" / "GHC" / "Driver" / "UnifiedCasLinker.hs"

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
    "CasError",
    "renderCasError",
    "CasObject",
    "CasStore",
    "emptyCasStore",
    "casSize",
    "casMember",
    "casPut",
    "casGet",
    "CasEpoch",
    "mkCasEpoch",
    "EpochError",
    "renderEpochError",
    "isHexFingerprint",
    "isToken",
    "sha256Hex",
    "epochMaterial",
    "epochFingerprint",
    "validateEpoch",
    "CasKey",
    "renderCasKey",
    "parseCasKey",
    "casKeyMaterial",
    "deriveCasKey",
    "HomeUnit",
    "parseHomeUnit",
    "renderHomeUnit",
    "orderHomeUnits",
    "verifyLinkOrder",
    "linkAndVerify",
]

EPOCH_COMPILER_MATERIAL = "w257-caslink-compiler"
EPOCH_RTS_MATERIAL = "w257-caslink-rts"
EPOCH_CODEGEN_MATERIAL = "w257-caslink-codegen"
EPOCH_SCHEMA = "pkg-cas/1"
COMPILER_FP = hashlib.sha256(EPOCH_COMPILER_MATERIAL.encode()).hexdigest()
RTS_FP = hashlib.sha256(EPOCH_RTS_MATERIAL.encode()).hexdigest()
CODEGEN_FP = hashlib.sha256(EPOCH_CODEGEN_MATERIAL.encode()).hexdigest()
EPOCH_MATERIAL = (
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\n"
    f"codegen={CODEGEN_FP}\ncas-schema={EPOCH_SCHEMA}\n"
)
EPOCH_FP = hashlib.sha256(EPOCH_MATERIAL.encode()).hexdigest()

UID_GHC_PRIM = "ghc-prim-0.12.0.0-aaaa"
UID_INTEGER_GMP = "integer-gmp-1.1-bbbb"
UID_BASE = "base-4.20.0.0-cccc"
UID_CONTAINERS = "containers-0.7-dddd"

CONTENT_GHC_PRIM = "object-bytes-ghc-prim\n"
CONTENT_INTEGER_GMP = "object-bytes-integer-gmp\n"
CONTENT_BASE = "object-bytes-base\n"
CONTENT_CONTAINERS = "object-bytes-containers\n"


def cas_key_hex(epoch_fp: str, uid: str, content: str) -> str:
    """Independent oracle for ``deriveCasKey`` (mirrors the documented
    ``cas-key/1`` material format, digested here by ``hashlib``)."""
    material = (
        f"cas-key/1\nepoch={epoch_fp}\nunit-id: {uid}\ncontent:\n{content}"
    )
    return hashlib.sha256(material.encode("utf-8")).hexdigest()


KEY_GHC_PRIM = cas_key_hex(EPOCH_FP, UID_GHC_PRIM, CONTENT_GHC_PRIM)
KEY_INTEGER_GMP = cas_key_hex(EPOCH_FP, UID_INTEGER_GMP, CONTENT_INTEGER_GMP)
KEY_BASE = cas_key_hex(EPOCH_FP, UID_BASE, CONTENT_BASE)
KEY_CONTAINERS = cas_key_hex(EPOCH_FP, UID_CONTAINERS, CONTENT_CONTAINERS)


def home_unit(uid: str, deps: list[str], art: str) -> str:
    deps_line = " ".join(deps)
    return f"home-unit: {uid}\ndepends: {deps_line}\nartifact: {art}\n"


UNIT_GHC_PRIM = home_unit(UID_GHC_PRIM, [], KEY_GHC_PRIM)
UNIT_INTEGER_GMP = home_unit(UID_INTEGER_GMP, [UID_GHC_PRIM], KEY_INTEGER_GMP)
UNIT_BASE = home_unit(
    UID_BASE, [UID_GHC_PRIM, UID_INTEGER_GMP], KEY_BASE)
UNIT_CONTAINERS = home_unit(
    UID_CONTAINERS, [UID_BASE, UID_GHC_PRIM], KEY_CONTAINERS)

SAMPLE_UNITS = [UNIT_GHC_PRIM, UNIT_INTEGER_GMP, UNIT_BASE, UNIT_CONTAINERS]
SAMPLE_OBJECTS = [
    (UID_GHC_PRIM, CONTENT_GHC_PRIM),
    (UID_INTEGER_GMP, CONTENT_INTEGER_GMP),
    (UID_BASE, CONTENT_BASE),
    (UID_CONTAINERS, CONTENT_CONTAINERS),
]

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 30

PROBE_SRC = """\
module Main (main) where

import GHC.Driver.UnifiedCasLinker
  ( CasEpoch
  , CasError
  , CasObject (..)
  , CasStore
  , casGet
  , casPut
  , casSize
  , deriveCasKey
  , emptyCasStore
  , epochFingerprint
  , homeId
  , isToken
  , linkAndVerify
  , mkCasEpoch
  , orderHomeUnits
  , parseCasKey
  , parseHomeUnit
  , renderCasError
  , renderCasKey
  , renderEpochError
  , renderHomeUnit
  , sha256Hex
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
    ["epoch", compiler, rts, codegen, schema, presenter] ->
      case mkEpoch compiler rts codegen schema of
        Left msg -> errExit 1 msg
        Right epoch -> case validateEpoch epoch presenter of
          Left epochErr -> errExit 1 (renderEpochError epochErr)
          Right () -> putStrLn (epochFingerprint epoch)
    ["key", compiler, rts, codegen, schema, uid] -> do
      content <- getContents
      case mkEpoch compiler rts codegen schema of
        Left msg -> errExit 1 msg
        Right epoch
          | not (isToken uid) -> errExit 1 ("bad home-unit id: " ++ uid)
          | otherwise ->
              putStrLn (renderCasKey (deriveCasKey epoch uid content))
    ["parse-unit"] -> do
      input <- getContents
      case parseHomeUnit input of
        Left casErr -> errExit 1 (renderCasError casErr)
        Right unit -> putStrLn (homeId unit)
    ["render-unit"] -> do
      input <- getContents
      case parseHomeUnit input of
        Left casErr -> errExit 1 (renderCasError casErr)
        Right unit -> putStr (renderHomeUnit unit)
    ["topo"] -> do
      input <- getContents
      case mapM parseHomeUnit (splitUnits (lines input)) of
        Left casErr -> errExit 1 (renderCasError casErr)
        Right units -> case orderHomeUnits units of
          Left casErr -> errExit 1 (renderCasError casErr)
          Right ordered -> mapM_ (putStrLn . homeId) ordered
    ["putget", compiler, rts, codegen, schema] -> do
      input <- getContents
      case mkEpoch compiler rts codegen schema of
        Left msg -> errExit 1 msg
        Right epoch -> case lines input of
          [] -> errExit 1 "putget needs a unit id line"
          (uid : rest) -> do
            let content = unlines rest
            case casPut emptyCasStore epoch (CasObject uid content) of
              Left casErr -> errExit 1 (renderCasError casErr)
              Right (store1, key1) ->
                case casPut store1 epoch (CasObject uid content) of
                  Left casErr -> errExit 1 (renderCasError casErr)
                  Right (store2, key2)
                    | renderCasKey key1 /= renderCasKey key2 ->
                        errExit 1 "re-put derived a different key"
                    | casSize store2 /= 1 ->
                        errExit 1 "re-put duplicated the object"
                    | otherwise -> case casGet store2 key1 of
                        Left casErr -> errExit 1 (renderCasError casErr)
                        Right back -> do
                          putStrLn (renderCasKey key1)
                          putStrLn (show (casSize store2))
                          putStr back
    ["putafterfail", compiler, rts, codegen, schema, uid] -> do
      content <- getContents
      case mkEpoch compiler rts codegen schema of
        Left msg -> errExit 1 msg
        Right epoch ->
          case casPut emptyCasStore epoch (CasObject uid "") of
            Right _ -> errExit 1 "empty put unexpectedly succeeded"
            Left _ ->
              case casPut emptyCasStore epoch (CasObject uid content) of
                Left casErr -> errExit 1 (renderCasError casErr)
                Right (store, key) -> case casGet store key of
                  Left casErr -> errExit 1 (renderCasError casErr)
                  Right back
                    | back /= content ->
                        errExit 1 "content mismatch after failed put"
                    | otherwise -> do
                        putStrLn (renderCasKey key)
                        putStr back
    ["getmissing", keyHex] -> case parseCasKey keyHex of
      Left casErr -> errExit 1 (renderCasError casErr)
      Right key -> case casGet emptyCasStore key of
        Left casErr -> errExit 1 (renderCasError casErr)
        Right _ -> errExit 1 "missing key unexpectedly present"
    ["link", compiler, rts, codegen, schema] -> do
      input <- getContents
      case lines input of
        [] -> errExit 1 "malformed link input"
        (presenter : rest) -> case mkEpoch compiler rts codegen schema of
          Left msg -> errExit 1 msg
          Right epoch -> case loadObjects epoch (splitUnits rest) of
            Left casErr -> errExit 1 (renderCasError casErr)
            Right (store, chunks) -> case mapM parseHomeUnit chunks of
              Left casErr -> errExit 1 (renderCasError casErr)
              Right units -> case linkAndVerify epoch presenter store units of
                Left casErr -> errExit 1 (renderCasError casErr)
                Right ordered -> mapM_ (putStrLn . homeId) ordered
    _ -> errExit 2 "usage: probe (fp|epoch|key|parse-unit|render-unit|topo|putget|putafterfail|getmissing|link)"

mkEpoch :: String -> String -> String -> String -> Either String CasEpoch
mkEpoch compiler rts codegen schema =
  case mkCasEpoch compiler rts codegen schema of
    Left epochErr -> Left (renderEpochError epochErr)
    Right epoch -> Right epoch

loadObjects :: CasEpoch -> [String] -> Either CasError (CasStore, [String])
loadObjects epoch chunks = go emptyCasStore [] chunks
  where
    go :: CasStore -> [String] -> [String] -> Either CasError (CasStore, [String])
    go store units [] = Right (store, reverse units)
    go store units (chunk : rest) = case objectChunk chunk of
      Just (uid, content) ->
        case casPut store epoch (CasObject uid content) of
          Left casErr -> Left casErr
          Right (storeNext, _) -> go storeNext units rest
      Nothing -> go store (chunk : units) rest

objectChunk :: String -> Maybe (String, String)
objectChunk chunk = case lines chunk of
  (first : rest) -> case words first of
    ("object" : uid : []) -> Just (uid, unlines rest)
    _ -> Nothing
  [] -> Nothing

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
    """Resolve a ``ghc`` already present on this machine.

    Consulted in order: ``PINNED_GHC``, ``~/.ghcup/bin/ghc``, then
    ``PATH``.  This resolver never shells out to a nested nix shell:
    when no ``ghc`` is visible the test skips instead of triggering a
    nested evaluation inside an active Nix shell.
    """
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


def link_input(presenter: str, objects: list[tuple[str, str]],
               units: list[str]) -> bytes:
    """Build probe ``link`` stdin: a presenter line, then ``---``
    separated chunks where ``object <uid>`` chunks preload the CAS
    and the remaining chunks are home-unit texts."""
    obj_chunks = [f"object {uid}\n{content}" for uid, content in objects]
    chunks = obj_chunks + units
    body = "\n---\n".join(chunk.rstrip("\n") for chunk in chunks)
    return (f"{presenter}\n{body}\n").encode("utf-8")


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
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w257-caslink-probe-")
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

    def epoch_args(self, compiler: str = COMPILER_FP, rts: str = RTS_FP,
                   codegen: str = CODEGEN_FP,
                   schema: str = EPOCH_SCHEMA) -> list[str]:
        return [compiler, rts, codegen, schema]

    def link(self, objects: list[tuple[str, str]], units: list[str],
             presenter: str | None = None,
             compiler: str = COMPILER_FP, rts: str = RTS_FP,
             codegen: str = CODEGEN_FP,
             schema: str = EPOCH_SCHEMA) -> subprocess.CompletedProcess:
        if presenter is None:
            presenter = EPOCH_FP
        return self.run_probe(
            ["link", compiler, rts, codegen, schema],
            input_bytes=link_input(presenter, objects, units),
        )


class TestGoal0037W257Regression(ProbeBuild):
    """Regression: the pre-slice absence of the linker leg is repaired."""

    def test_regression_owned_files_exist(self) -> None:
        self.assertTrue(CABAL_FILE.is_file(), f"missing {CABAL_FILE}")
        self.assertTrue(HS_FILE.is_file(), f"missing {HS_FILE}")

    def test_regression_module_header_names_contract(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.UnifiedCasLinker", text)
        self.assertIn("GHC.Driver.UnifiedCasLinker", CABAL_FILE.read_text(
            encoding="utf-8"))

    def test_regression_exports_present(self) -> None:
        text = HS_FILE.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in REQUIRED_EXPORTS:
            self.assertIn(name, header, f"export missing: {name}")
            self.assertRegex(
                text, r"(?m)^((?:data|newtype) %s\b|%s\b)" % (
                    re.escape(name), re.escape(name)),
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
            ["epoch", *self.epoch_args(), EPOCH_FP])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), EPOCH_FP)
        again = self.run_probe(
            ["epoch", *self.epoch_args(), EPOCH_FP])
        self.assertEqual(again.stdout, proc.stdout)

    def test_regression_key_derivation_matches_oracle(self) -> None:
        for uid, content, expected in (
                (UID_GHC_PRIM, CONTENT_GHC_PRIM, KEY_GHC_PRIM),
                (UID_INTEGER_GMP, CONTENT_INTEGER_GMP, KEY_INTEGER_GMP),
                (UID_BASE, CONTENT_BASE, KEY_BASE),
                (UID_CONTAINERS, CONTENT_CONTAINERS, KEY_CONTAINERS)):
            proc = self.run_probe(
                ["key", *self.epoch_args(), uid],
                input_bytes=content.encode("utf-8"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.decode("utf-8").strip(), expected)


class TestGoal0037W257Positive(ProbeBuild):
    """Positive (+): strict build, live key/store/link behavior, oracles."""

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
        self.assertTrue(defined, "no Note definitions")
        for note in seen:
            self.assertIn(note, defined, f"See Note without Note: {note}")
        for note in defined:
            self.assertIn(note, seen,
                          f"Note never referenced by a See Note: {note}")

    def test_plus_toolchain_guard_order(self) -> None:
        # The guard inputs a Nix decision would need are inspected
        # first; this module then makes no Nix decision at all: every
        # subprocess invocation below runs the resolved ghc, the built
        # probe, or strings -- never a nested nix shell -- so tests
        # running inside an active Nix shell cannot re-enter nix
        # evaluation.  The audit reads the argument list of each
        # subprocess call site in this file and refuses any that names
        # the nix launcher.
        _ = os.environ.get("JAVA_HOME")
        _ = shutil.which("javac")
        _ = os.environ.get("IN_NIX_SHELL")
        text = Path(__file__).read_text(encoding="utf-8")
        invocations = re.findall(r"subprocess\.run\(\s*\[([^\]]*)\]", text)
        self.assertTrue(invocations, "no subprocess call sites to audit")
        for invocation in invocations:
            self.assertNotIn("nix", invocation,
                             f"nix launcher in subprocess call: {invocation}")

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

    def test_plus_key_oracle_covers_multibyte_content(self) -> None:
        uid = "base-4.20.0.0-cccc"
        content = "héllo-bytes — ✓\n"
        expected = cas_key_hex(EPOCH_FP, uid, content)
        proc = self.run_probe(
            ["key", *self.epoch_args(), uid],
            input_bytes=content.encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), expected)

    def test_plus_key_derivation_is_deterministic(self) -> None:
        first = self.run_probe(
            ["key", *self.epoch_args(), UID_BASE],
            input_bytes=CONTENT_BASE.encode("utf-8"))
        second = self.run_probe(
            ["key", *self.epoch_args(), UID_BASE],
            input_bytes=CONTENT_BASE.encode("utf-8"))
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(first.stdout, second.stdout)

    def test_plus_epoch_rotation_changes_keys(self) -> None:
        rotated_codegen = hashlib.sha256(b"w257-other-codegen").hexdigest()
        self.assertNotEqual(rotated_codegen, CODEGEN_FP)
        proc = self.run_probe(
            ["key", COMPILER_FP, RTS_FP, rotated_codegen, EPOCH_SCHEMA,
             UID_BASE],
            input_bytes=CONTENT_BASE.encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotEqual(
            proc.stdout.decode("utf-8").strip(), KEY_BASE,
            "codegen rotation must miss stale keys",
        )

    def test_plus_unit_samples_parse_to_unit_ids(self) -> None:
        for unit, uid in ((UNIT_GHC_PRIM, UID_GHC_PRIM),
                          (UNIT_INTEGER_GMP, UID_INTEGER_GMP),
                          (UNIT_BASE, UID_BASE),
                          (UNIT_CONTAINERS, UID_CONTAINERS)):
            proc = self.run_probe(
                ["parse-unit"], input_bytes=unit.encode("utf-8"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.decode("utf-8").strip(), uid)

    def test_plus_render_roundtrip_is_byte_identical(self) -> None:
        for unit in SAMPLE_UNITS:
            first = self.run_probe(
                ["render-unit"], input_bytes=unit.encode("utf-8"))
            self.assertEqual(first.returncode, 0, first.stderr)
            second = self.run_probe(["render-unit"], input_bytes=first.stdout)
            self.assertEqual(
                second.stdout, first.stdout,
                "rendering not stable",
            )
            reparsed = self.run_probe(["parse-unit"], input_bytes=first.stdout)
            self.assertEqual(reparsed.returncode, 0, reparsed.stderr)

    def test_plus_topo_order_puts_dependencies_first(self) -> None:
        proc = self.run_probe(
            ["topo"],
            input_bytes="\n---\n".join(SAMPLE_UNITS).encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            [UID_GHC_PRIM, UID_INTEGER_GMP, UID_BASE, UID_CONTAINERS],
        )

    def test_plus_put_get_roundtrip_is_atomic_and_idempotent(self) -> None:
        proc = self.run_probe(
            ["putget", *self.epoch_args()],
            input_bytes=(UID_BASE + "\n" + CONTENT_BASE).encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout.decode("utf-8")
        key_line, size_line, rest = out.split("\n", 2)
        self.assertEqual(key_line, KEY_BASE)
        self.assertEqual(size_line, "1")
        self.assertEqual(rest, CONTENT_BASE)

    def test_plus_failed_put_leaves_store_unchanged(self) -> None:
        proc = self.run_probe(
            ["putafterfail", *self.epoch_args(), UID_BASE],
            input_bytes=CONTENT_BASE.encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout.decode("utf-8")
        key_line, rest = out.split("\n", 1)
        self.assertEqual(key_line, KEY_BASE)
        self.assertEqual(rest, CONTENT_BASE)

    def test_plus_link_succeeds_on_matching_epoch(self) -> None:
        proc = self.link(SAMPLE_OBJECTS, SAMPLE_UNITS)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(),
            [UID_GHC_PRIM, UID_INTEGER_GMP, UID_BASE, UID_CONTAINERS],
        )

    def test_plus_link_is_byte_deterministic(self) -> None:
        first = self.link(SAMPLE_OBJECTS, SAMPLE_UNITS)
        second = self.link(SAMPLE_OBJECTS, SAMPLE_UNITS)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(first.stdout, second.stdout)

    def test_plus_probes_run_without_scripting_tools_on_path(self) -> None:
        env = {"PATH": "/nonexistent-w257-dir"}
        proc = self.run_probe(["fp"], input_bytes=b"abc", env=env)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout.decode("utf-8").strip(),
                         hashlib.sha256(b"abc").hexdigest())
        direct = self.run_probe(
            ["link", *self.epoch_args()],
            input_bytes=link_input(EPOCH_FP, SAMPLE_OBJECTS, SAMPLE_UNITS),
            env=env,
        )
        self.assertEqual(direct.returncode, 0, direct.stderr)
        self.assertEqual(
            direct.stdout.decode("utf-8").split(),
            [UID_GHC_PRIM, UID_INTEGER_GMP, UID_BASE, UID_CONTAINERS],
        )

    def test_plus_built_probe_links_no_scripting_runtime(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        assert self.probe_bin is not None
        out = subprocess.run(
            ["strings", str(self.probe_bin)], capture_output=True,
            timeout=PROBE_TIMEOUT,
        ).stdout.lower()
        self.assertNotIn(b"python", out)


class TestGoal0037W257Negative(ProbeBuild):
    """Negative (-): stale epochs and corrupt input fail closed."""

    def assert_refused(self, objects: list[tuple[str, str]],
                       units: list[str],
                       presenter: str | None = None,
                       stderr_hint: bytes = b"",
                       compiler: str = COMPILER_FP,
                       rts: str = RTS_FP,
                       codegen: str = CODEGEN_FP,
                       schema: str = EPOCH_SCHEMA
                       ) -> subprocess.CompletedProcess:
        if presenter is None:
            presenter = EPOCH_FP
        proc = self.link(objects, units, presenter=presenter,
                         compiler=compiler, rts=rts, codegen=codegen,
                         schema=schema)
        self.assertNotEqual(proc.returncode, 0, "stale input unexpectedly ok")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if stderr_hint:
            self.assertIn(stderr_hint, proc.stderr)
        return proc

    def test_minus_stale_epoch_fails_closed(self) -> None:
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            presenter="0" * 64,
            stderr_hint=b"stale cas epoch",
        )

    def test_minus_empty_presenter_fails_closed(self) -> None:
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            presenter="",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_malformed_presenter_fails_closed(self) -> None:
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            presenter="xyz-not-hex",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_uppercase_presenter_fails_closed(self) -> None:
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            presenter=EPOCH_FP.upper(),
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_truncated_presenter_fails_closed(self) -> None:
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            presenter=EPOCH_FP[:32],
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_bad_expected_quadruple_fails_closed(self) -> None:
        proc = self.run_probe(
            ["epoch", "not-a-digest", RTS_FP, CODEGEN_FP, EPOCH_SCHEMA,
             EPOCH_FP])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad expected epoch", proc.stderr)
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            compiler="not-a-digest",
            stderr_hint=b"bad expected epoch",
        )
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            codegen="not-a-digest",
            stderr_hint=b"bad expected epoch",
        )
        self.assert_refused(
            SAMPLE_OBJECTS, SAMPLE_UNITS,
            schema="",
            stderr_hint=b"bad expected epoch",
        )

    def test_minus_self_cycle_fails_closed(self) -> None:
        art = cas_key_hex(EPOCH_FP, "loop-1.0-eeee", "x\n")
        unit = home_unit("loop-1.0-eeee", ["loop-1.0-eeee"], art)
        self.assert_refused(
            [("loop-1.0-eeee", "x\n")], [unit],
            stderr_hint=b"cyclic home-unit dependencies",
        )

    def test_minus_pair_cycle_fails_closed(self) -> None:
        art_a = cas_key_hex(EPOCH_FP, "cyc-a-1.0-eeee", "a\n")
        art_b = cas_key_hex(EPOCH_FP, "cyc-b-1.0-ffff", "b\n")
        unit_a = home_unit("cyc-a-1.0-eeee", ["cyc-b-1.0-ffff"], art_a)
        unit_b = home_unit("cyc-b-1.0-ffff", ["cyc-a-1.0-eeee"], art_b)
        proc = self.assert_refused(
            [("cyc-a-1.0-eeee", "a\n"), ("cyc-b-1.0-ffff", "b\n")],
            [unit_a, unit_b],
            stderr_hint=b"cyclic home-unit dependencies",
        )
        self.assertIn(b"cyc-a-1.0-eeee", proc.stderr)
        self.assertIn(b"cyc-b-1.0-ffff", proc.stderr)

    def test_minus_missing_home_unit_fails_closed(self) -> None:
        unit = home_unit(UID_BASE, ["missing-9.9-ffff"], KEY_BASE)
        self.assert_refused(
            SAMPLE_OBJECTS, [unit],
            stderr_hint=b"missing home unit",
        )

    def test_minus_missing_cas_object_fails_closed(self) -> None:
        ghost_key = "1" * 64
        unit = home_unit(UID_BASE, [], ghost_key)
        proc = self.assert_refused(
            [], [unit],
            stderr_hint=b"missing cas object",
        )
        self.assertIn(UID_BASE.encode("utf-8"), proc.stderr)

    def test_minus_duplicate_unit_id_fails_closed(self) -> None:
        self.assert_refused(
            SAMPLE_OBJECTS, [UNIT_BASE, UNIT_BASE],
            stderr_hint=b"duplicate home-unit id",
        )

    def test_minus_unknown_key_fails_closed(self) -> None:
        proc = self.run_probe(["getmissing", "2" * 64])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"unknown cas key", proc.stderr)

    def test_minus_malformed_key_fails_closed(self) -> None:
        proc = self.run_probe(["getmissing", "xyz"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad cas key", proc.stderr)

    def test_minus_key_with_bad_unit_id_fails_closed(self) -> None:
        proc = self.run_probe(
            ["key", *self.epoch_args(), "bad uid"],
            input_bytes=b"content\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad home-unit id", proc.stderr)

    def test_minus_put_empty_content_fails_closed(self) -> None:
        proc = self.run_probe(
            ["putget", *self.epoch_args()],
            input_bytes=UID_BASE.encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"empty cas content", proc.stderr)

    def test_minus_put_bad_unit_id_fails_closed(self) -> None:
        proc = self.run_probe(
            ["putget", *self.epoch_args()],
            input_bytes=b"bad uid\ncontent\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad home-unit id", proc.stderr)

    def test_minus_unit_without_colon_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-unit"], input_bytes=b"home-unit base\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed cas entry", proc.stderr)

    def test_minus_unit_missing_artifact_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-unit"],
            input_bytes=f"home-unit: {UID_BASE}\ndepends:\n".encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed cas entry", proc.stderr)

    def test_minus_unit_bad_artifact_digest_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-unit"],
            input_bytes=(f"home-unit: {UID_BASE}\ndepends:\n"
                         "artifact: xyz\n").encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed cas entry", proc.stderr)

    def test_minus_unit_duplicate_key_fails_closed(self) -> None:
        proc = self.run_probe(
            ["parse-unit"],
            input_bytes=(f"home-unit: {UID_BASE}\nhome-unit: {UID_BASE}\n"
                         f"depends:\nartifact: {KEY_BASE}\n").encode("utf-8"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"duplicate cas key", proc.stderr)


if __name__ == "__main__":
    unittest.main()

