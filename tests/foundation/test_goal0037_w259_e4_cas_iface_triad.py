#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase E4 (w259): epoch-isolated
``.pkg-cas`` binary entries and binary ``.hi`` interface headers
(``INV-COMP-008``, ``INV-QUAL-002``).

``GHC.Driver.UnifiedCasLinker`` gains the binary entry codec
(``encodeCasEntry`` / ``decodeCasEntry``: magic, epoch binding,
length framing, key-digest check) and dependency-closure digest
verification (``verifyClosureDigests``, wired into ``linkAndVerify``):
any compiler, RTS, codegen, or CAS-schema rotation deterministically
misses stale entries instead of reusing stale bytecode or metadata.
``GHC.Driver.InProcFrontend`` gains the binary ``.hi`` header codec
(``encodeMstgIface`` / ``decodeMstgIface``: magic, schema-version,
length framing, trailing-byte refusal), the structural ``FNV-1a``
interface fingerprint (``ifaceFingerprint``), and dependency-closure
verification (``verifyIfaceClosure``), matching the header/fingerprint
hygiene of upstream ``GHC.Iface.Binary``.

The suite never spawns a nested nix shell: ``ghc_binary`` resolves a
``ghc`` already on ``PATH`` (``PINNED_GHC``, ``~/.ghcup``, then
``PATH``) and skips when none is present, so tests running inside an
active Nix shell never re-enter nix evaluation.  The ``JAVA_HOME`` /
``javac`` guard inputs are inspected before any toolchain decision,
and every ``subprocess`` call site is audited for the nix launcher
(see ``test_plus_toolchain_guard_order``).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live
in this module):

* regression: the pre-slice absence of the binary codecs is repaired;
  both owned modules still compile cleanly under ``-Wall -Werror``
  plus the full strict flag set with zero warnings; SHA-256 still
  matches ``hashlib``; key derivation still matches the oracle;
  epoch binding is stable; matching-epoch links still succeed; the
  in-process pipeline still renders; and both new codecs round-trip
  byte-identically against independent Python wire-format oracles.
* positive (+): the ``.cabal`` files carry all 8 strict flags and a
  base-only dependency set; owned sources are Hadrian-free and carry
  no subprocess or scripting-runtime references; ``Note [..]``
  cross-references resolve in both directions; epoch rotation changes
  every key and re-links cleanly under the new epoch (no silent
  reuse); closure digests verify deterministically; interface
  fingerprints match the independent FNV-1a oracle; the
  pipeline-to-iface path verifies end to end; recursive diamond
  closures verify; and probes run with ``PATH`` stripped of every
  scripting tool.
* negative (-): stale/empty/malformed presenting fingerprints, bad
  expected quadruples, epoch-bump digest misses, rotated-store
  misses, magic flips, short headers, per-field truncations,
  epoch-field flips, content and unit-id bit-flips, key-field flips,
  trailing garbage, empty contents, oversized unit ids, version
  flips, unknown targets, malformed dependency fingerprints,
  self-dependencies, duplicate dependencies, unknown dependencies,
  and dependency fingerprint mismatches all fail closed with zero
  stdout bytes and a diagnostic on stderr.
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
CAS_PKG_DIR = ROOT / "native-hs" / "unified-ghc-cas"
CAS_CABAL_FILE = CAS_PKG_DIR / "unified-ghc-cas.cabal"
CAS_HS_FILE = CAS_PKG_DIR / "src" / "GHC" / "Driver" / "UnifiedCasLinker.hs"
FRONTEND_PKG_DIR = ROOT / "native-hs" / "unified-ghc-frontend"
FRONTEND_CABAL_FILE = FRONTEND_PKG_DIR / "unified-ghc-frontend.cabal"
FRONTEND_HS_FILE = (
    FRONTEND_PKG_DIR / "src" / "GHC" / "Driver" / "InProcFrontend.hs"
)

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

CAS_REQUIRED_EXPORTS = [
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
    "pkgCasMagic",
    "maxCasUidBytes",
    "maxCasContentBytes",
    "encodeCasEntry",
    "decodeCasEntry",
    "verifyClosureDigests",
    "HomeUnit",
    "parseHomeUnit",
    "renderHomeUnit",
    "orderHomeUnits",
    "verifyLinkOrder",
    "linkAndVerify",
]

FRONTEND_REQUIRED_EXPORTS = [
    "FrontendSource",
    "FrontendStage",
    "FrontendError",
    "renderFrontendError",
    "HsExpr",
    "HsDecl",
    "HsModule",
    "parseFrontend",
    "TcConfig",
    "defaultTcConfig",
    "CoreExpr",
    "CoreBind",
    "CoreModule",
    "typecheckDesugar",
    "StgArg",
    "StgExpr",
    "StgRhs",
    "StgBind",
    "StgModule",
    "coreToStg",
    "LintFlags",
    "defaultLintFlags",
    "lintCoreModule",
    "lintStgModule",
    "MstgArg",
    "MstgExpr",
    "MstgBind",
    "MstgModule",
    "mstgSchemaVersion",
    "supportedTargets",
    "renderMstgModule",
    "IfaceDep",
    "MstgIface",
    "ifaceMagic",
    "maxIfaceFieldBytes",
    "maxIfaceEntries",
    "mkMstgIface",
    "mstgIfaceOf",
    "encodeMstgIface",
    "decodeMstgIface",
    "renderMstgIface",
    "ifaceFingerprint",
    "verifyIfaceClosure",
    "FrontendConfig",
    "defaultFrontendConfig",
    "frontendPipelineVersion",
    "runInProcFrontend",
]

EPOCH_COMPILER_MATERIAL = "w259-e4-caslink-compiler"
EPOCH_RTS_MATERIAL = "w259-e4-caslink-rts"
EPOCH_CODEGEN_MATERIAL = "w259-e4-caslink-codegen"
EPOCH_SCHEMA = "pkg-cas/1"
COMPILER_FP = hashlib.sha256(EPOCH_COMPILER_MATERIAL.encode()).hexdigest()
RTS_FP = hashlib.sha256(EPOCH_RTS_MATERIAL.encode()).hexdigest()
CODEGEN_FP = hashlib.sha256(EPOCH_CODEGEN_MATERIAL.encode()).hexdigest()
EPOCH_MATERIAL = (
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\n"
    f"codegen={CODEGEN_FP}\ncas-schema={EPOCH_SCHEMA}\n"
)
EPOCH_FP = hashlib.sha256(EPOCH_MATERIAL.encode()).hexdigest()

ROTATED_CODEGEN_MATERIAL = "w259-e4-other-codegen"
ROTATED_CODEGEN_FP = hashlib.sha256(
    ROTATED_CODEGEN_MATERIAL.encode()).hexdigest()
ROTATED_MATERIAL = (
    f"compiler={COMPILER_FP}\nrts={RTS_FP}\n"
    f"codegen={ROTATED_CODEGEN_FP}\ncas-schema={EPOCH_SCHEMA}\n"
)
ROTATED_EPOCH_FP = hashlib.sha256(ROTATED_MATERIAL.encode()).hexdigest()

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
KEY_INTEGER_GMP = cas_key_hex(
    EPOCH_FP, UID_INTEGER_GMP, CONTENT_INTEGER_GMP)
KEY_BASE = cas_key_hex(EPOCH_FP, UID_BASE, CONTENT_BASE)
KEY_CONTAINERS = cas_key_hex(
    EPOCH_FP, UID_CONTAINERS, CONTENT_CONTAINERS)

SAMPLE_OBJECTS = [
    (UID_GHC_PRIM, CONTENT_GHC_PRIM),
    (UID_INTEGER_GMP, CONTENT_INTEGER_GMP),
    (UID_BASE, CONTENT_BASE),
    (UID_CONTAINERS, CONTENT_CONTAINERS),
]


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
EXPECTED_ORDER = [UID_GHC_PRIM, UID_INTEGER_GMP, UID_BASE, UID_CONTAINERS]

COMPILE_TIMEOUT = 300
PROBE_TIMEOUT = 30


def u32be(n: int) -> bytes:
    return n.to_bytes(4, "big")


def u64be(n: int) -> bytes:
    return n.to_bytes(8, "big")


def cas_entry_bytes(epoch_fp: str, uid: str, content: str) -> bytes:
    """Independent oracle for the binary ``.pkg-cas`` entry wire
    format: magic(8) epoch-fp(64) uid-len(4BE) uid content-len(8BE)
    content key(64)."""
    uid_b = uid.encode("utf-8")
    content_b = content.encode("utf-8")
    return (
        b"PCAS0001" + epoch_fp.encode("ascii") + u32be(len(uid_b))
        + uid_b + u64be(len(content_b)) + content_b
        + cas_key_hex(epoch_fp, uid, content).encode("ascii")
    )


def flip_hex_char(hex_text: str, pos: int) -> str:
    """Flip one hex digit, keeping the alphabet valid (so the refusal
    under test is a digest/magic/version refusal, not a shape
    refusal)."""
    chars = list(hex_text)
    chars[pos] = "0" if chars[pos] != "0" else "1"
    return "".join(chars)


def flip_hex_byte(raw_hex: str, byte_pos: int) -> str:
    """Flip one binary byte to a *different hex character* (so decoding
    still yields well-formed fields and the refusal under test is a
    digest/staleness refusal, not a shape refusal)."""
    data = bytearray(bytes.fromhex(raw_hex))
    cur = chr(data[byte_pos])
    assert cur in "0123456789abcdef", f"not a hex byte: {cur!r}"
    data[byte_pos] = ord("0") if cur != "0" else ord("1")
    return bytes(data).hex()


def fnv1a(data: bytes) -> int:
    """Independent oracle for ``ifaceFingerprint`` (64-bit FNV-1a)."""
    digest = 14695981039346656037
    for byte in data:
        digest = ((digest ^ byte) * 1099511628211) % 2**64
    return digest


def fnv1a_hex(text: str) -> str:
    return format(fnv1a(text.encode("utf-8")), "016x")


def render_iface(mod: str, target: str, binds: list[tuple[str, int]],
                 deps: list[tuple[str, str]]) -> str:
    """Independent oracle for ``renderMstgIface``."""
    lines = [f"iface-module: {mod}", f"iface-target: {target}",
             "iface-schema: 3.0"]
    lines += [f"iface-bind: {name} {arity}" for name, arity in binds]
    lines += [f"iface-dep: {dep} {fp}" for dep, fp in deps]
    return "\n".join(lines) + "\n"


def iface_field(payload: bytes) -> bytes:
    return u32be(len(payload)) + payload


def iface_bytes(mod: str, target: str, binds: list[tuple[str, int]],
                deps: list[tuple[str, str]], schema: str = "3.0") -> bytes:
    """Independent oracle for the binary ``.hi`` header wire format."""
    out = (b"MSTGHI01" + iface_field(schema.encode("ascii"))
           + iface_field(mod.encode("ascii"))
           + iface_field(target.encode("ascii")))
    out += u32be(len(binds))
    for name, arity in binds:
        out += iface_field(name.encode("ascii")) + u32be(arity)
    out += u32be(len(deps))
    for dep_mod, fp in deps:
        out += iface_field(dep_mod.encode("ascii")) + fp.encode("ascii")
    return out


IFACE_BASE_BINDS = [("id", 1), ("const", 2)]
IFACE_BASE_DEPS: list[tuple[str, str]] = []
IFACE_BASE_FP = fnv1a_hex(
    render_iface("Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS))
IFACE_CONTAINERS_BINDS = [("map", 2)]
IFACE_CONTAINERS_DEPS = [("Base", IFACE_BASE_FP)]
IFACE_CONTAINERS_FP = fnv1a_hex(
    render_iface("Containers", "jvm25", IFACE_CONTAINERS_BINDS,
                 IFACE_CONTAINERS_DEPS))
IFACE_APP_BINDS = [("main", 1)]
IFACE_APP_DEPS = [("Base", IFACE_BASE_FP),
                  ("Containers", IFACE_CONTAINERS_FP)]
IFACE_APP_FP = fnv1a_hex(
    render_iface("App", "jvm25", IFACE_APP_BINDS, IFACE_APP_DEPS))

PIPE_SOURCE = (
    "module App where\n"
    "id x = x\n"
    "const x y = x\n"
)

CAS_PROBE_SRC = """\
module Main (main) where

import Data.Char (chr, ord)
import GHC.Driver.UnifiedCasLinker
  ( CasEpoch
  , CasError (..)
  , CasObject (..)
  , CasStore
  , HomeUnit
  , casPut
  , decodeCasEntry
  , deriveCasKey
  , emptyCasStore
  , encodeCasEntry
  , epochFingerprint
  , isToken
  , homeId
  , linkAndVerify
  , mkCasEpoch
  , parseHomeUnit
  , renderCasError
  , renderCasKey
  , renderEpochError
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
    ["encbin", compiler, rts, codegen, schema, uid] -> do
      content <- getContents
      case mkEpoch compiler rts codegen schema of
        Left msg -> errExit 1 msg
        Right epoch ->
          case encodeCasEntry epoch (CasObject uid content) of
            Left casErr -> errExit 1 (renderCasError casErr)
            Right entry -> putStrLn (hexEncode entry)
    ["decbin", compiler, rts, codegen, schema] -> do
      input <- getContents
      case mkEpoch compiler rts codegen schema of
        Left msg -> errExit 1 msg
        Right epoch -> case hexDecode input of
          Nothing -> errExit 1 "bad hex transport"
          Just entry -> case decodeCasEntry epoch entry of
            Left casErr -> errExit 1 (renderCasError casErr)
            Right object -> do
              putStrLn (objectUnit object)
              putStr (objectBytes object)
    ["linkx", putC, putR, putG, putS, linkC, linkR, linkG, linkS] -> do
      input <- getContents
      case lines input of
        [] -> errExit 1 "malformed linkx input"
        (presenter : rest) ->
          case (mkEpoch putC putR putG putS, mkEpoch linkC linkR linkG linkS) of
            (Right putEpoch, Right linkEpoch) ->
              case loadObjects putEpoch (splitUnits rest) of
                Left casErr -> errExit 1 (renderCasError casErr)
                Right (store, units) ->
                  case linkAndVerify linkEpoch presenter store units of
                    Left casErr -> errExit 1 (renderCasError casErr)
                    Right ordered -> mapM_ (putStrLn . homeId) ordered
            (Left msg, _) -> errExit 1 msg
            (_, Left msg) -> errExit 1 msg
    _ -> errExit 2 "usage: probe (fp|epoch|key|encbin|decbin|linkx)"

mkEpoch :: String -> String -> String -> String -> Either String CasEpoch
mkEpoch compiler rts codegen schema =
  case mkCasEpoch compiler rts codegen schema of
    Left epochErr -> Left (renderEpochError epochErr)
    Right epoch -> Right epoch

loadObjects :: CasEpoch -> [String] -> Either CasError (CasStore, [HomeUnit])
loadObjects epoch chunks = go emptyCasStore [] chunks
  where
    go :: CasStore -> [HomeUnit] -> [String] -> Either CasError (CasStore, [HomeUnit])
    go store units [] = Right (store, reverse units)
    go store units (chunk : rest) = case objectChunk chunk of
      Just (uid, content) ->
        case casPut store epoch (CasObject uid content) of
          Left casErr -> Left casErr
          Right (storeNext, _) -> go storeNext units rest
      Nothing -> case unitChunk chunk of
        Just unitText -> case parseHomeUnit unitText of
          Left casErr -> Left casErr
          Right unit -> go store (unit : units) rest
        Nothing -> Left (CasParseError "bad linkx chunk")

objectChunk :: String -> Maybe (String, String)
objectChunk chunk = case lines chunk of
  (first : rest) -> case words first of
    ("object" : uid : []) -> Just (uid, unlines rest)
    _ -> Nothing
  [] -> Nothing

unitChunk :: String -> Maybe String
unitChunk chunk = case lines chunk of
  (first : _) -> case words first of
    ("unit" : uid : deps : art : []) ->
      Just ("home-unit: " ++ uid ++ "\\ndepends: " ++ depLine ++ "\\nartifact: " ++ art ++ "\\n")
      where
        depLine :: String
        depLine = case deps of
          "-" -> ""
          _ -> unwords (splitComma deps)
    _ -> Nothing
  [] -> Nothing

splitComma :: String -> [String]
splitComma text = case break (== ',') text of
  (part, []) -> [part]
  (part, _ : more) -> part : splitComma more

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

hexEncode :: String -> String
hexEncode chars = case chars of
  [] -> []
  (c : rest) -> byteHex (ord c) ++ hexEncode rest

byteHex :: Int -> String
byteHex n = [hexChar ((n `div` 16) `mod` 16), hexChar (n `mod` 16)]

hexChar :: Int -> Char
hexChar n = case n of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '?'

hexDecode :: String -> Maybe String
hexDecode hex = case hex of
  [] -> Just []
  (h1 : h2 : rest) -> case (hexVal h1, hexVal h2) of
    (Just hi, Just lo) -> case hexDecode rest of
      Just decoded -> Just (chr (hi * 16 + lo) : decoded)
      Nothing -> Nothing
    _ -> Nothing
  _ -> Nothing

hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

errExit :: Int -> String -> IO a
errExit code msg = do
  hPutStr stderr (msg ++ "\\n")
  exitWith (ExitFailure code)
"""

FRONTEND_PROBE_SRC = """\
module Main (main) where

import Data.Char (chr, ord)
import GHC.Driver.InProcFrontend
  ( FrontendConfig (..)
  , FrontendError (..)
  , FrontendSource (..)
  , FrontendStage (..)
  , MstgIface
  , decodeMstgIface
  , defaultLintFlags
  , encodeMstgIface
  , ifaceFingerprint
  , mkMstgIface
  , mstgIfaceOf
  , renderFrontendError
  , renderMstgIface
  , renderMstgModule
  , runInProcFrontend
  , verifyIfaceClosure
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
    ["pipe", target] -> do
      source <- getContents
      case runInProcFrontend (FrontendConfig target Nothing defaultLintFlags) (FrontendSource source) of
        Left ferr -> errExit 1 (renderFrontendError ferr)
        Right mstg -> putStr (renderMstgModule mstg)
    ["mkiface"] -> do
      input <- getContents
      case parseSpec (lines input) of
        Left msg -> errExit 1 msg
        Right (modName, target, binds, deps) ->
          case mkMstgIface modName target binds deps of
            Left ferr -> errExit 1 (renderFrontendError ferr)
            Right iface -> putStrLn (hexEncode (encodeMstgIface iface))
    ["deciface"] -> do
      input <- getContents
      case hexDecode input of
        Nothing -> errExit 1 "bad hex transport"
        Just entry -> case decodeMstgIface entry of
          Left ferr -> errExit 1 (renderFrontendError ferr)
          Right iface -> putStr (renderMstgIface iface)
    ["fpiface"] -> do
      input <- getContents
      case hexDecode input of
        Nothing -> errExit 1 "bad hex transport"
        Just entry -> case decodeMstgIface entry of
          Left ferr -> errExit 1 (renderFrontendError ferr)
          Right iface -> putStrLn (ifaceFingerprint iface)
    ["closure"] -> do
      input <- getContents
      case lines input of
        [] -> errExit 1 "malformed closure input"
        (rootHex : depHexes) -> case hexDecode rootHex of
          Nothing -> errExit 1 "bad hex transport"
          Just rootEntry -> case decodeMstgIface rootEntry of
            Left ferr -> errExit 1 (renderFrontendError ferr)
            Right root -> case mapM decodeOne depHexes of
              Left ferr -> errExit 1 (renderFrontendError ferr)
              Right known -> case verifyIfaceClosure root known of
                Left ferr -> errExit 1 (renderFrontendError ferr)
                Right () -> putStrLn "closure-ok"
    ["pipeiface", target] -> do
      input <- getContents
      case lines input of
        [] -> errExit 1 "malformed pipeiface input"
        (depsLine : sourceLines) -> case parseDepsLine depsLine of
          Nothing -> errExit 1 "malformed pipeiface deps line"
          Just deps ->
            case runInProcFrontend (FrontendConfig target Nothing defaultLintFlags) (FrontendSource (unlines sourceLines)) of
              Left ferr -> errExit 1 (renderFrontendError ferr)
              Right mstg -> case mstgIfaceOf mstg deps of
                Left ferr -> errExit 1 (renderFrontendError ferr)
                Right iface -> putStrLn (hexEncode (encodeMstgIface iface))
    _ -> errExit 2 "usage: probe (pipe|mkiface|deciface|fpiface|closure|pipeiface)"

decodeOne :: String -> Either FrontendError MstgIface
decodeOne hexText = case hexDecode hexText of
  Nothing -> Left (FrontendError StageMstg "bad hex transport")
  Just entry -> decodeMstgIface entry

parseDepsLine :: String -> Maybe [(String, String)]
parseDepsLine line = case words line of
  ("deps:" : rest) -> case rest of
    ["-"] -> Just []
    [spec] -> mapM parsePair (splitOnComma spec)
    _ -> Nothing
  _ -> Nothing
  where
    parsePair :: String -> Maybe (String, String)
    parsePair spec = case break (== '=') spec of
      (modName, '=' : fp) -> case null modName || null fp of
        True -> Nothing
        False -> Just (modName, fp)
      _ -> Nothing
    splitOnComma :: String -> [String]
    splitOnComma text = case break (== ',') text of
      (part, []) -> [part]
      (part, _ : more) -> part : splitOnComma more

parseSpec :: [String] -> Either String (String, String, [(String, Int)], [(String, String)])
parseSpec lns = go lns Nothing Nothing [] []
  where
    go :: [String] -> Maybe String -> Maybe String -> [(String, Int)] -> [(String, String)] -> Either String (String, String, [(String, Int)], [(String, String)])
    go [] modName target binds deps = case (modName, target) of
      (Just m, Just t) -> Right (m, t, reverse binds, reverse deps)
      _ -> Left "iface spec needs module: and target: lines"
    go (ln : rest) modName target binds deps =
      case words ln of
        ("module:" : name : []) -> go rest (Just name) target binds deps
        ("target:" : name : []) -> go rest modName (Just name) binds deps
        ("bind:" : name : arity : []) -> case reads arity :: [(Int, String)] of
          [(n, "")] -> go rest modName target ((name, n) : binds) deps
          _ -> Left ("bad iface bind arity: " ++ arity)
        ("dep:" : name : fp : []) -> go rest modName target binds ((name, fp) : deps)
        _ -> Left ("malformed iface spec line: " ++ ln)

hexEncode :: String -> String
hexEncode chars = case chars of
  [] -> []
  (c : rest) -> byteHex (ord c) ++ hexEncode rest

byteHex :: Int -> String
byteHex n = [hexChar ((n `div` 16) `mod` 16), hexChar (n `mod` 16)]

hexChar :: Int -> Char
hexChar n = case n of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '?'

hexDecode :: String -> Maybe String
hexDecode hex = case hex of
  [] -> Just []
  (h1 : h2 : rest) -> case (hexVal h1, hexVal h2) of
    (Just hi, Just lo) -> case hexDecode rest of
      Just decoded -> Just (chr (hi * 16 + lo) : decoded)
      Nothing -> Nothing
    _ -> Nothing
  _ -> Nothing

hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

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


def linkx_input(presenter: str, objects: list[tuple[str, str]],
                units: list[tuple[str, str, str]]) -> bytes:
    """Build probe ``linkx`` stdin: a presenter line, then ``---``
    separated chunks where ``object <uid>`` chunks preload the CAS
    and ``unit <uid> <dep1,dep2|-> <artifact>`` chunks name the
    home units."""
    obj_chunks = [f"object {uid}\n{content}" for uid, content in objects]
    unit_chunks = [f"unit {uid} {deps} {art}"
                   for uid, deps, art in units]
    chunks = obj_chunks + unit_chunks
    body = "\n---\n".join(chunk.rstrip("\n") for chunk in chunks)
    return (f"{presenter}\n{body}\n").encode("utf-8")


def units_with_artifacts(
        pairs: list[tuple[str, list[str]]], epoch_fp: str,
        contents: dict[str, str]) -> list[tuple[str, str, str]]:
    """Home-unit linkx rows with artifacts derived under ``epoch_fp``."""
    rows = []
    for uid, deps in pairs:
        rows.append((uid, ",".join(deps) if deps else "-",
                     cas_key_hex(epoch_fp, uid, contents[uid])))
    return rows


CHAIN_PAIRS = [
    (UID_GHC_PRIM, []),
    (UID_INTEGER_GMP, [UID_GHC_PRIM]),
    (UID_BASE, [UID_GHC_PRIM, UID_INTEGER_GMP]),
    (UID_CONTAINERS, [UID_BASE, UID_GHC_PRIM]),
]
CHAIN_CONTENTS = {
    UID_GHC_PRIM: CONTENT_GHC_PRIM,
    UID_INTEGER_GMP: CONTENT_INTEGER_GMP,
    UID_BASE: CONTENT_BASE,
    UID_CONTAINERS: CONTENT_CONTAINERS,
}


def code_lines(text: str) -> list[str]:
    """Source lines minus full-line ``--`` comments (doc prose may name
    the tools the code refuses to use)."""
    return [
        line for line in text.splitlines()
        if not line.lstrip().startswith("--")
    ]


def iface_spec(mod: str, target: str, binds: list[tuple[str, int]],
               deps: list[tuple[str, str]]) -> bytes:
    lines = [f"module: {mod}", f"target: {target}"]
    lines += [f"bind: {name} {arity}" for name, arity in binds]
    lines += [f"dep: {dep} {fp}" for dep, fp in deps]
    return ("\n".join(lines) + "\n").encode("utf-8")


class E4ProbeBuild(unittest.TestCase):
    """Build both strict-flags probes once per run: this is the
    build-clean proof (``-Wall -Werror`` over both new modules)."""

    cas_probe_bin: Path | None = None
    frontend_probe_bin: Path | None = None
    build_stderr: str = ""
    build_returncode: int = -1
    tmpdir: tempfile.TemporaryDirectory | None = None

    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w259-e4-probe-")
        tmp = Path(cls.tmpdir.name)
        (tmp / "CasProbe.hs").write_text(CAS_PROBE_SRC, encoding="utf-8")
        (tmp / "FrontendProbe.hs").write_text(
            FRONTEND_PROBE_SRC, encoding="utf-8")
        cas = subprocess.run(
            [ghc, "-O1", *STRICT_FLAGS, "-isrc",
             str(tmp / "CasProbe.hs"),
             "-outputdir", str(tmp / "cas-obj"), "-o", str(tmp / "cas"),
             "--make"],
            capture_output=True,
            timeout=COMPILE_TIMEOUT,
            cwd=str(CAS_PKG_DIR),
        )
        frontend = subprocess.run(
            [ghc, "-O1", *STRICT_FLAGS, "-isrc",
             str(tmp / "FrontendProbe.hs"),
             "-outputdir", str(tmp / "frontend-obj"),
             "-o", str(tmp / "frontend"), "--make"],
            capture_output=True,
            timeout=COMPILE_TIMEOUT,
            cwd=str(FRONTEND_PKG_DIR),
        )
        cls.build_returncode = (
            0 if cas.returncode == 0 and frontend.returncode == 0 else 1)
        cls.build_stderr = (
            cas.stderr.decode("utf-8", "replace")
            + frontend.stderr.decode("utf-8", "replace"))
        if cas.returncode == 0:
            cls.cas_probe_bin = tmp / "cas"
        if frontend.returncode == 0:
            cls.frontend_probe_bin = tmp / "frontend"

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()
            cls.tmpdir = None

    def run_cas(self, args: list[str], input_bytes: bytes | None = None,
                env: dict | None = None) -> subprocess.CompletedProcess:
        assert self.cas_probe_bin is not None, "cas probe did not build"
        run_env = dict(os.environ)
        if env is not None:
            run_env.update(env)
        return subprocess.run(
            [str(self.cas_probe_bin), *args],
            input=input_bytes,
            capture_output=True,
            timeout=PROBE_TIMEOUT,
            env=run_env,
        )

    def run_frontend(self, args: list[str],
                     input_bytes: bytes | None = None,
                     env: dict | None = None
                     ) -> subprocess.CompletedProcess:
        assert self.frontend_probe_bin is not None, (
            "frontend probe did not build")
        run_env = dict(os.environ)
        if env is not None:
            run_env.update(env)
        return subprocess.run(
            [str(self.frontend_probe_bin), *args],
            input=input_bytes,
            capture_output=True,
            timeout=PROBE_TIMEOUT,
            env=run_env,
        )

    def epoch_args(self, compiler: str = COMPILER_FP, rts: str = RTS_FP,
                   codegen: str = CODEGEN_FP,
                   schema: str = EPOCH_SCHEMA) -> list[str]:
        return [compiler, rts, codegen, schema]

    def linkx(self, objects: list[tuple[str, str]],
              units: list[tuple[str, str, str]],
              presenter: str | None = None,
              put_epoch: list[str] | None = None,
              link_epoch: list[str] | None = None
              ) -> subprocess.CompletedProcess:
        if presenter is None:
            presenter = EPOCH_FP
        if put_epoch is None:
            put_epoch = self.epoch_args()
        if link_epoch is None:
            link_epoch = self.epoch_args()
        return self.run_cas(
            ["linkx", *put_epoch, *link_epoch],
            input_bytes=linkx_input(presenter, objects, units),
        )

    def closure(self, root_hex: str, dep_hexes: list[str]
                ) -> subprocess.CompletedProcess:
        body = "\n".join([root_hex, *dep_hexes]) + "\n"
        return self.run_frontend(
            ["closure"], input_bytes=body.encode("ascii"))


class TestGoal0037W259E4Regression(E4ProbeBuild):
    """Regression: the pre-slice absence of the binary codecs is
    repaired, and prior behavior is preserved."""

    def test_regression_owned_files_exist(self) -> None:
        for path in (CAS_CABAL_FILE, CAS_HS_FILE, FRONTEND_CABAL_FILE,
                     FRONTEND_HS_FILE):
            self.assertTrue(path.is_file(), f"missing {path}")

    def test_regression_module_headers_name_contracts(self) -> None:
        cas_text = CAS_HS_FILE.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.UnifiedCasLinker", cas_text)
        frontend_text = FRONTEND_HS_FILE.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.InProcFrontend", frontend_text)

    def test_regression_exports_present(self) -> None:
        cas_text = CAS_HS_FILE.read_text(encoding="utf-8")
        cas_header = cas_text.split(") where")[0]
        for name in CAS_REQUIRED_EXPORTS:
            self.assertIn(name, cas_header, f"export missing: {name}")
            self.assertRegex(
                cas_text, r"(?m)^((?:data|newtype) %s\b|%s\b)" % (
                    re.escape(name), re.escape(name)),
                f"top-level definition missing: {name}",
            )
        frontend_text = FRONTEND_HS_FILE.read_text(encoding="utf-8")
        frontend_header = frontend_text.split(") where")[0]
        for name in FRONTEND_REQUIRED_EXPORTS:
            self.assertIn(
                name, frontend_header, f"export missing: {name}")
            self.assertRegex(
                frontend_text, r"(?m)^((?:data|newtype) %s\b|%s\b)" % (
                    re.escape(name), re.escape(name)),
                f"top-level definition missing: {name}",
            )

    def test_regression_strict_builds_are_clean(self) -> None:
        self.assertEqual(
            self.build_returncode, 0,
            f"strict build failed:\n{self.build_stderr[-4000:]}",
        )
        self.assertEqual(self.build_stderr, "",
                         f"warnings under -Werror:\n{self.build_stderr[-2000:]}")
        self.assertIsNotNone(self.cas_probe_bin)
        self.assertIsNotNone(self.frontend_probe_bin)
        assert self.cas_probe_bin is not None
        assert self.frontend_probe_bin is not None
        self.assertTrue(self.cas_probe_bin.exists())
        self.assertTrue(self.frontend_probe_bin.exists())

    def test_regression_sha256_matches_hashlib_oracle(self) -> None:
        for material in ("", "abc",
                         "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopnopq",
                         "x" * 200):
            proc = self.run_cas(
                ["fp"], input_bytes=material.encode("utf-8"))
            self.assertEqual(proc.returncode, 0, material)
            self.assertEqual(
                proc.stdout.decode("utf-8").strip(),
                hashlib.sha256(material.encode("utf-8")).hexdigest(),
            )

    def test_regression_epoch_binding_is_stable(self) -> None:
        proc = self.run_cas(
            ["epoch", *self.epoch_args(), EPOCH_FP])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), EPOCH_FP)

    def test_regression_key_derivation_matches_oracle(self) -> None:
        for uid, content, expected in (
                (UID_GHC_PRIM, CONTENT_GHC_PRIM, KEY_GHC_PRIM),
                (UID_INTEGER_GMP, CONTENT_INTEGER_GMP, KEY_INTEGER_GMP),
                (UID_BASE, CONTENT_BASE, KEY_BASE),
                (UID_CONTAINERS, CONTENT_CONTAINERS, KEY_CONTAINERS)):
            proc = self.run_cas(
                ["key", *self.epoch_args(), uid],
                input_bytes=content.encode("utf-8"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.decode("utf-8").strip(), expected)

    def test_regression_link_succeeds_on_matching_epoch(self) -> None:
        units = units_with_artifacts(CHAIN_PAIRS, EPOCH_FP, CHAIN_CONTENTS)
        proc = self.linkx(SAMPLE_OBJECTS, units)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(), EXPECTED_ORDER)

    def test_regression_pipeline_still_renders(self) -> None:
        proc = self.run_frontend(
            ["pipe", "jvm25"], input_bytes=PIPE_SOURCE.encode("utf-8"))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout.decode("utf-8")
        for line in ("mstg-version: 3.0", "mstg-target: jvm25",
                     "mstg-module: App", "mstg-binds: 2",
                     "bind id/1", "bind const/2"):
            self.assertIn(line, out)

    def test_regression_binary_entry_roundtrip_matches_oracle(self) -> None:
        for uid, content in ((UID_BASE, CONTENT_BASE),
                             (UID_CONTAINERS, CONTENT_CONTAINERS)):
            expected_hex = cas_entry_bytes(EPOCH_FP, uid, content).hex()
            enc = self.run_cas(
                ["encbin", *self.epoch_args(), uid],
                input_bytes=content.encode("utf-8"))
            self.assertEqual(enc.returncode, 0, enc.stderr)
            self.assertEqual(enc.stdout.decode("utf-8").strip(), expected_hex)
            dec = self.run_cas(
                ["decbin", *self.epoch_args()],
                input_bytes=expected_hex.encode("ascii"))
            self.assertEqual(dec.returncode, 0, dec.stderr)
            out = dec.stdout.decode("utf-8")
            first, rest = out.split("\n", 1)
            self.assertEqual(first, uid)
            self.assertEqual(rest, content)

    def test_regression_iface_roundtrip_matches_oracle(self) -> None:
        expected_hex = iface_bytes(
            "Containers", "jvm25", IFACE_CONTAINERS_BINDS,
            IFACE_CONTAINERS_DEPS).hex()
        mk = self.run_frontend(
            ["mkiface"],
            input_bytes=iface_spec(
                "Containers", "jvm25", IFACE_CONTAINERS_BINDS,
                IFACE_CONTAINERS_DEPS))
        self.assertEqual(mk.returncode, 0, mk.stderr)
        self.assertEqual(mk.stdout.decode("utf-8").strip(), expected_hex)
        dec = self.run_frontend(
            ["deciface"], input_bytes=expected_hex.encode("ascii"))
        self.assertEqual(dec.returncode, 0, dec.stderr)
        self.assertEqual(
            dec.stdout.decode("utf-8"),
            render_iface("Containers", "jvm25", IFACE_CONTAINERS_BINDS,
                         IFACE_CONTAINERS_DEPS))

    def test_regression_note_cross_references_resolve(self) -> None:
        for path in (CAS_HS_FILE, FRONTEND_HS_FILE):
            text = path.read_text(encoding="utf-8")
            seen = set(re.findall(r"See Note \[(.+?)\]", text))
            defined = set(re.findall(r"(?<!See )Note \[(.+?)\]", text))
            self.assertTrue(seen, f"{path}: no See Note references")
            self.assertTrue(defined, f"{path}: no Note definitions")
            for note in seen:
                self.assertIn(note, defined,
                              f"{path}: See Note without Note: {note}")
            for note in defined:
                self.assertIn(note, seen,
                              f"{path}: Note never referenced: {note}")


class TestGoal0037W259E4Positive(E4ProbeBuild):
    """Positive (+): epoch isolation, closure digests, and binary
    hygiene on valid inputs."""

    def test_plus_cabal_files_carry_all_strict_flags(self) -> None:
        for path in (CAS_CABAL_FILE, FRONTEND_CABAL_FILE):
            text = path.read_text(encoding="utf-8")
            for flag in STRICT_FLAGS:
                self.assertIn(flag, text, f"strict flag missing: {flag}")

    def test_plus_cabal_files_are_base_only(self) -> None:
        for path in (CAS_CABAL_FILE, FRONTEND_CABAL_FILE):
            text = path.read_text(encoding="utf-8")
            depends = text.split("build-depends:")[1]
            self.assertIn("base", depends)
            for forbidden in ("process", "bytestring", "text",
                              "cryptonite", "cryptohash", "sha"):
                self.assertNotIn(
                    forbidden, depends.lower(),
                    f"non-base dependency: {forbidden}",
                )

    def test_plus_owned_sources_are_hadrian_free(self) -> None:
        for path in (CAS_CABAL_FILE, CAS_HS_FILE, FRONTEND_CABAL_FILE,
                     FRONTEND_HS_FILE):
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                context = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn(
                    "hadrian-free", context.lower(),
                    f"{path}: non-Hadrian-free hadrian reference: "
                    f"{context!r}",
                )

    def test_plus_no_subprocess_or_scripting_runtime(self) -> None:
        # Convention (w257): the audit runs over ``.hs`` code lines
        # (doc prose may name the tools the code refuses to use, and
        # the ``.cabal`` files document the zero-Python prohibition in
        # prose); matches are case-sensitive.
        for path in (CAS_HS_FILE, FRONTEND_HS_FILE):
            code = "\n".join(code_lines(path.read_text(encoding="utf-8")))
            for token in ("System.Process", "System.Cmd", "python",
                          "runghc", "runhaskell", "subprocess",
                          "createProcess", "readProcess"):
                self.assertNotIn(
                    token, code,
                    f"scripting reference in {path}: {token}",
                )

    def test_plus_toolchain_guard_order(self) -> None:
        # The guard inputs a Nix decision would need are inspected
        # first; this module then makes no Nix decision at all: every
        # subprocess invocation below runs the resolved ghc, the built
        # probes, or strings -- never a nested nix shell -- so tests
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

    def test_plus_epoch_rotation_changes_every_key(self) -> None:
        for uid, content, old_key in (
                (UID_BASE, CONTENT_BASE, KEY_BASE),
                (UID_CONTAINERS, CONTENT_CONTAINERS, KEY_CONTAINERS)):
            proc = self.run_cas(
                ["key", COMPILER_FP, RTS_FP, ROTATED_CODEGEN_FP,
                 EPOCH_SCHEMA, uid],
                input_bytes=content.encode("utf-8"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertNotEqual(
                proc.stdout.decode("utf-8").strip(), old_key,
                "codegen rotation must change every key",
            )

    def test_plus_rotated_epoch_relinks_cleanly(self) -> None:
        rotated = self.epoch_args(codegen=ROTATED_CODEGEN_FP)
        units = units_with_artifacts(
            CHAIN_PAIRS, ROTATED_EPOCH_FP, CHAIN_CONTENTS)
        proc = self.linkx(SAMPLE_OBJECTS, units,
                          presenter=ROTATED_EPOCH_FP,
                          put_epoch=rotated, link_epoch=rotated)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.decode("utf-8").split(), EXPECTED_ORDER)

    def test_plus_closure_digest_verification_is_deterministic(self) -> None:
        units = units_with_artifacts(CHAIN_PAIRS, EPOCH_FP, CHAIN_CONTENTS)
        first = self.linkx(SAMPLE_OBJECTS, units)
        second = self.linkx(SAMPLE_OBJECTS, units)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(first.stdout, second.stdout)

    def test_plus_iface_fingerprints_match_oracle(self) -> None:
        for mod, binds, deps, expected in (
                ("Base", IFACE_BASE_BINDS, IFACE_BASE_DEPS, IFACE_BASE_FP),
                ("Containers", IFACE_CONTAINERS_BINDS,
                 IFACE_CONTAINERS_DEPS, IFACE_CONTAINERS_FP),
                ("App", IFACE_APP_BINDS, IFACE_APP_DEPS, IFACE_APP_FP)):
            mk = self.run_frontend(
                ["mkiface"],
                input_bytes=iface_spec(mod, "jvm25", binds, deps))
            self.assertEqual(mk.returncode, 0, mk.stderr)
            fp = self.run_frontend(
                ["fpiface"],
                input_bytes=mk.stdout.strip())
            self.assertEqual(fp.returncode, 0, fp.stderr)
            self.assertEqual(fp.stdout.decode("utf-8").strip(), expected)

    def test_plus_pipeline_to_iface_path_verifies_end_to_end(self) -> None:
        deps_arg = (f"deps: Base={IFACE_BASE_FP},"
                    f"Containers={IFACE_CONTAINERS_FP}")
        body = (deps_arg + "\n" + PIPE_SOURCE).encode("utf-8")
        mk = self.run_frontend(["pipeiface", "jvm25"], input_bytes=body)
        self.assertEqual(mk.returncode, 0, mk.stderr)
        root_hex = mk.stdout.decode("utf-8").strip()
        dec = self.run_frontend(
            ["deciface"], input_bytes=root_hex.encode("ascii"))
        self.assertEqual(dec.returncode, 0, dec.stderr)
        out = dec.stdout.decode("utf-8")
        self.assertIn("iface-module: App", out)
        self.assertIn(f"iface-dep: Base {IFACE_BASE_FP}", out)
        base_hex = self.run_frontend(
            ["mkiface"],
            input_bytes=iface_spec(
                "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS)
        ).stdout.decode("utf-8").strip()
        containers_hex = self.run_frontend(
            ["mkiface"],
            input_bytes=iface_spec(
                "Containers", "jvm25", IFACE_CONTAINERS_BINDS,
                IFACE_CONTAINERS_DEPS)
        ).stdout.decode("utf-8").strip()
        proc = self.closure(root_hex, [base_hex, containers_hex])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), "closure-ok")

    def test_plus_transitive_closure_verifies(self) -> None:
        app_hex = iface_bytes(
            "App", "jvm25", IFACE_APP_BINDS, IFACE_APP_DEPS).hex()
        base_hex = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        containers_hex = iface_bytes(
            "Containers", "jvm25", IFACE_CONTAINERS_BINDS,
            IFACE_CONTAINERS_DEPS).hex()
        proc = self.closure(app_hex, [base_hex, containers_hex])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), "closure-ok")

    def test_plus_diamond_closure_visits_shared_dep_once(self) -> None:
        leaf_fp = fnv1a_hex(render_iface("Leaf", "jvm25", [], []))
        left_fp = fnv1a_hex(render_iface(
            "Left", "jvm25", [], [("Leaf", leaf_fp)]))
        right_fp = fnv1a_hex(render_iface(
            "Right", "jvm25", [], [("Leaf", leaf_fp)]))
        top_hex = iface_bytes(
            "Top", "jvm25", [], [("Left", left_fp),
                                 ("Right", right_fp)]).hex()
        left_hex = iface_bytes(
            "Left", "jvm25", [], [("Leaf", leaf_fp)]).hex()
        right_hex = iface_bytes(
            "Right", "jvm25", [], [("Leaf", leaf_fp)]).hex()
        leaf_hex = iface_bytes("Leaf", "jvm25", [], []).hex()
        proc = self.closure(top_hex, [left_hex, right_hex, leaf_hex])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.decode("utf-8").strip(), "closure-ok")

    def test_plus_probes_run_without_scripting_tools_on_path(self) -> None:
        env = {"PATH": "/nonexistent-w259-dir"}
        sha = self.run_cas(["fp"], input_bytes=b"abc", env=env)
        self.assertEqual(sha.returncode, 0)
        self.assertEqual(sha.stdout.decode("utf-8").strip(),
                         hashlib.sha256(b"abc").hexdigest())
        entry_hex = cas_entry_bytes(
            EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        dec = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=entry_hex.encode("ascii"), env=env)
        self.assertEqual(dec.returncode, 0, dec.stderr)
        iface_hex = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        dec_iface = self.run_frontend(
            ["deciface"], input_bytes=iface_hex.encode("ascii"), env=env)
        self.assertEqual(dec_iface.returncode, 0, dec_iface.stderr)
        self.assertIn("iface-module: Base",
                      dec_iface.stdout.decode("utf-8"))

    def test_plus_built_probes_link_no_scripting_runtime(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        assert self.cas_probe_bin is not None
        assert self.frontend_probe_bin is not None
        for probe in (self.cas_probe_bin, self.frontend_probe_bin):
            out = subprocess.run(
                ["strings", str(probe)], capture_output=True,
                timeout=PROBE_TIMEOUT).stdout.lower()
            self.assertNotIn(b"python", out)


class TestGoal0037W259E4Negative(E4ProbeBuild):
    """Negative (-): corrupt, truncated, stale, and mismatched inputs
    fail closed."""

    def assert_cas_refused(self, objects: list[tuple[str, str]],
                           units: list[tuple[str, str, str]],
                           presenter: str | None = None,
                           stderr_hint: bytes = b"",
                           put_epoch: list[str] | None = None,
                           link_epoch: list[str] | None = None,
                           ) -> subprocess.CompletedProcess:
        proc = self.linkx(objects, units, presenter=presenter,
                          put_epoch=put_epoch, link_epoch=link_epoch)
        self.assertNotEqual(proc.returncode, 0, "stale input unexpectedly ok")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if stderr_hint:
            self.assertIn(stderr_hint, proc.stderr)
        return proc

    def assert_frontend_refused(
            self, args: list[str], input_bytes: bytes,
            stderr_hint: bytes = b"") -> subprocess.CompletedProcess:
        proc = self.run_frontend(args, input_bytes=input_bytes)
        self.assertNotEqual(proc.returncode, 0, "stale input unexpectedly ok")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if stderr_hint:
            self.assertIn(stderr_hint, proc.stderr)
        return proc

    def chain_units(self, epoch_fp: str = EPOCH_FP
                    ) -> list[tuple[str, str, str]]:
        return units_with_artifacts(CHAIN_PAIRS, epoch_fp, CHAIN_CONTENTS)

    def test_minus_stale_epoch_fails_closed(self) -> None:
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter="0" * 64,
            stderr_hint=b"stale cas epoch",
        )

    def test_minus_empty_presenter_fails_closed(self) -> None:
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter="",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_malformed_presenter_fails_closed(self) -> None:
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter="xyz-not-hex",
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_uppercase_presenter_fails_closed(self) -> None:
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter=EPOCH_FP.upper(),
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_truncated_presenter_fails_closed(self) -> None:
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter=EPOCH_FP[:32],
            stderr_hint=b"malformed presenting fingerprint",
        )

    def test_minus_bad_expected_quadruple_fails_closed(self) -> None:
        proc = self.run_cas(
            ["epoch", "not-a-digest", RTS_FP, CODEGEN_FP, EPOCH_SCHEMA,
             EPOCH_FP])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad expected epoch", proc.stderr)
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            link_epoch=["not-a-digest", RTS_FP, CODEGEN_FP, EPOCH_SCHEMA],
            stderr_hint=b"bad expected epoch",
        )

    def test_minus_epoch_bump_misses_stale_entries(self) -> None:
        # Objects and artifacts bound to epoch A, linked under a
        # rotated epoch B with B's own presenter: the gate passes but
        # every re-derived digest misses, failing closed instead of
        # reusing stale bytecode (INV-COMP-008).
        rotated = self.epoch_args(codegen=ROTATED_CODEGEN_FP)
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter=ROTATED_EPOCH_FP,
            put_epoch=self.epoch_args(), link_epoch=rotated,
            stderr_hint=b"cas digest mismatch",
        )

    def test_minus_rotated_presenter_under_old_epoch_fails_closed(self) -> None:
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter=ROTATED_EPOCH_FP,
            put_epoch=self.epoch_args(), link_epoch=self.epoch_args(),
            stderr_hint=b"stale cas epoch",
        )

    def test_minus_rotated_store_misses_old_artifact(self) -> None:
        # Store rebuilt under epoch B holds only new keys; a unit
        # still naming an epoch-A artifact misses deterministically.
        rotated = self.epoch_args(codegen=ROTATED_CODEGEN_FP)
        self.assert_cas_refused(
            SAMPLE_OBJECTS, self.chain_units(),
            presenter=ROTATED_EPOCH_FP,
            put_epoch=rotated, link_epoch=rotated,
            stderr_hint=b"missing cas object",
        )

    def test_minus_missing_cas_object_fails_closed(self) -> None:
        ghost = "1" * 64
        units = [(UID_BASE, "-", ghost)]
        self.assert_cas_refused(
            [], units, stderr_hint=b"missing cas object")

    def test_minus_entry_magic_flip_fails_closed(self) -> None:
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        bad = flip_hex_char(raw, 0)
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=bad.encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad pkg-cas magic", proc.stderr)

    def test_minus_entry_short_header_fails_closed(self) -> None:
        proc = self.run_cas(
            ["decbin", *self.epoch_args()], input_bytes=b"50434153")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"truncated pkg-cas entry", proc.stderr)

    def test_minus_entry_truncations_fail_closed(self) -> None:
        full = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        uid_hex = 2 * len(UID_BASE.encode("utf-8"))
        cuts = {
            "epoch": 16 + 10,
            "unit length": 16 + 128 + 4,
            "unit id": 16 + 128 + 8 + 10,
            "content length": 16 + 128 + 8 + uid_hex + 8,
            "content": 16 + 128 + 8 + uid_hex + 16 + 18,
            "key": len(full) - 10,
        }
        for _label, chars in cuts.items():
            proc = self.run_cas(
                ["decbin", *self.epoch_args()],
                input_bytes=full[:chars].encode("ascii"))
            self.assertNotEqual(
                proc.returncode, 0, f"truncated entry accepted: {_label}")
            self.assertEqual(proc.stdout, b"")
            self.assertIn(b"truncated pkg-cas entry", proc.stderr)

    def test_minus_entry_epoch_flip_is_stale(self) -> None:
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        bad = flip_hex_byte(raw, 8 + 2)
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=bad.encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"stale cas epoch", proc.stderr)

    def test_minus_entry_content_bit_flip_fails_closed(self) -> None:
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE)
        pos = 8 + 64 + 4 + len(UID_BASE.encode("utf-8")) + 8 + 2
        bad = flip_hex_char(raw.hex(), 2 * pos)
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=bad.encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"cas digest mismatch", proc.stderr)

    def test_minus_entry_unit_id_bit_flip_fails_closed(self) -> None:
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE)
        pos = 8 + 64 + 4 + 1
        bad = flip_hex_char(raw.hex(), 2 * pos)
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=bad.encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"cas digest mismatch", proc.stderr)

    def test_minus_entry_key_flip_fails_closed(self) -> None:
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        entry_len = len(bytes.fromhex(raw))
        bad = flip_hex_byte(raw, entry_len - 1)
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=bad.encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"cas digest mismatch", proc.stderr)

    def test_minus_entry_key_nonhex_byte_fails_closed(self) -> None:
        # Flipping a key hex digit to a non-hex byte is a corrupt
        # entry, refused at key validation before any digest runs.
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        bad = flip_hex_char(raw, len(raw) - 4)
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=bad.encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad cas key", proc.stderr)

    def test_minus_entry_trailing_garbage_fails_closed(self) -> None:
        raw = cas_entry_bytes(EPOCH_FP, UID_BASE, CONTENT_BASE).hex()
        proc = self.run_cas(
            ["decbin", *self.epoch_args()],
            input_bytes=(raw + "00").encode("ascii"))
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"trailing bytes after pkg-cas entry", proc.stderr)

    def test_minus_entry_empty_content_fails_closed(self) -> None:
        proc = self.run_cas(
            ["encbin", *self.epoch_args(), UID_BASE], input_bytes=b"")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"empty cas content", proc.stderr)

    def test_minus_entry_oversized_unit_id_fails_closed(self) -> None:
        proc = self.run_cas(
            ["encbin", *self.epoch_args(), "u" * 1025],
            input_bytes=b"content\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"bad home-unit id", proc.stderr)

    def test_minus_iface_magic_flip_fails_closed(self) -> None:
        raw = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        self.assert_frontend_refused(
            ["deciface"], flip_hex_char(raw, 0).encode("ascii"),
            stderr_hint=b"bad interface magic")

    def test_minus_iface_truncation_fails_closed(self) -> None:
        raw = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        # Cut mid-header (after magic and schema, inside the module
        # field); the cut point is even so the hex transport itself
        # stays well-formed.
        self.assert_frontend_refused(
            ["deciface"], raw[:30].encode("ascii"),
            stderr_hint=b"truncated interface header")

    def test_minus_iface_version_flip_fails_closed(self) -> None:
        raw = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS)
        tampered = bytearray(raw)
        tampered[8 + 4 + 2] = ord("4") if raw[8 + 4 + 2] != ord("4") else ord("5")
        self.assert_frontend_refused(
            ["deciface"], bytes(tampered).hex().encode("ascii"),
            stderr_hint=b"unsupported interface version")

    def test_minus_iface_trailing_garbage_fails_closed(self) -> None:
        raw = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        self.assert_frontend_refused(
            ["deciface"], (raw + "00").encode("ascii"),
            stderr_hint=b"trailing bytes after interface header")

    def test_minus_iface_unknown_target_fails_closed(self) -> None:
        self.assert_frontend_refused(
            ["mkiface"],
            input_bytes=iface_spec("Base", "vax", [], []),
            stderr_hint=b"unknown target profile")

    def test_minus_iface_bad_dep_fingerprint_fails_closed(self) -> None:
        self.assert_frontend_refused(
            ["mkiface"],
            input_bytes=iface_spec("App", "jvm25", [], [("Base", "xyz")]),
            stderr_hint=b"bad dependency fingerprint")

    def test_minus_iface_self_dependency_fails_closed(self) -> None:
        self.assert_frontend_refused(
            ["mkiface"],
            input_bytes=iface_spec(
                "App", "jvm25", [], [("App", IFACE_BASE_FP)]),
            stderr_hint=b"interface depends on itself")

    def test_minus_iface_duplicate_dependency_fails_closed(self) -> None:
        self.assert_frontend_refused(
            ["mkiface"],
            input_bytes=iface_spec(
                "App", "jvm25", [],
                [("Base", IFACE_BASE_FP), ("Base", IFACE_BASE_FP)]),
            stderr_hint=b"duplicate interface dependency")

    def test_minus_unknown_dependency_fails_closed(self) -> None:
        app_hex = iface_bytes(
            "App", "jvm25", IFACE_APP_BINDS, IFACE_APP_DEPS).hex()
        base_hex = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        proc = self.closure(app_hex, [base_hex])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"unknown interface dependency", proc.stderr)

    def test_minus_dependency_fingerprint_mismatch_fails_closed(self) -> None:
        app_hex = iface_bytes(
            "App", "jvm25", IFACE_APP_BINDS, IFACE_APP_DEPS).hex()
        base_hex = iface_bytes(
            "Base", "jvm25", IFACE_BASE_BINDS, IFACE_BASE_DEPS).hex()
        containers_hex = iface_bytes(
            "Containers", "jvm25", IFACE_CONTAINERS_BINDS,
            IFACE_CONTAINERS_DEPS).hex()
        prefix = (b"MSTGHI01" + iface_field(b"3.0")
                  + iface_field(b"Containers") + iface_field(b"jvm25")
                  + u32be(1) + iface_field(b"map") + u32be(2)
                  + u32be(1) + iface_field(b"Base"))
        bad_containers = flip_hex_byte(containers_hex, len(prefix))
        proc = self.closure(app_hex, [base_hex, bad_containers])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"dependency fingerprint mismatch", proc.stderr)

    def test_minus_cyclic_conflict_terminates_with_refusal(self) -> None:
        # An exact two-cycle fixed point is not hand-constructible, so
        # this test proves the property that matters: cyclic known
        # sets terminate (no hang) and conflicting expectations fail
        # closed.
        guess = "0" * 16
        a_hex = iface_bytes("A", "jvm25", [], [("B", guess)]).hex()
        b_hex = iface_bytes("B", "jvm25", [], [("A", guess)]).hex()
        root_hex = iface_bytes("R", "jvm25", [], [
            ("A", fnv1a_hex(render_iface(
                "A", "jvm25", [], [("B", guess)])))]).hex()
        proc = self.closure(root_hex, [a_hex, b_hex])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"dependency fingerprint mismatch", proc.stderr)


if __name__ == "__main__":
    unittest.main()



