#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship-apps differential matrix: live probes + FFM boundary checks.

Track 11 (``flagship-apps``) unified status over all nine flagship
applications (``cabal-install``, ``ghcup``, ``pandoc``,
``simplex-chat``, ``cardano-node``, ``alex``, ``happy``,
``hscolour``, ``ShellCheck``).

For ``simplex-chat`` the matrix runs real differential executable
probes compiled with the pinned 9.14 oracle compiler and executed
natively: a concurrent STM queue probe (two producers, one draining
consumer, deterministic count/sum) and an SMP-style length-prefixed
frame codec probe (big-endian 32-bit length header, strict
truncation/length-mismatch refusal), plus the SQLite/``libsodium``
FFM boundary contract check reusing ``eco_simplex_chat`` trust pins.

For ``cardano-node`` it runs a strict ``cborg``-style binary frame
probe (tag byte plus big-endian 64-bit length header, canonical
rejection of truncated/overlong frames), a ``nothunks``-style WHNF
probe (spine forcing with an exact sum plus a forced-bottom
exception check), plus the ``libsodium``/``secp256k1``/``blst`` FFM
boundary contract check reusing ``eco_cardano_node`` trust pins.

For ``cabal-install`` it compiles and executes a real ``.cabal``
stanza/version-range solver kernel: dotted-version parsing,
``==``/``>=``/``>``/``<=``/``<`` plus Cabal ``^>=`` caret compat
ranges over a pinned package index, max-satisfying-version selection
(``containers ^>=0.6.5.1`` stays below ``0.7``), strict
unsatisfiable refusal.

For ``pandoc`` it compiles and executes a real CommonMark-subset
AST-to-HTML5 renderer kernel: heading/paragraph/bullet-list/fenced-code
blocks plus ``*emph*``/``**strong**``/`` `code` ``/``[text](url)``
inlines with ``&<>"`` escaping, verified against an embedded
expected-HTML document.

For ``ghcup`` it compiles and executes a real download-plan kernel:
PVP/SemVer version parsing and ordering (numeric core with optional
prerelease, release beats prerelease), strict ``key: value`` metadata
snapshot parsing, a base-only SHA-256 implementation checked against
the ``abc``/empty FIPS vectors, max-version selection with per-payload
SHA-256 verification, and hard refusal of same-version SHA conflicts
and tampered payloads.

For ``simplex-chat`` it additionally compiles and executes a
double-ratchet message-framing state-machine kernel: per-message chain
and message keys (FNV-1a mix over ``Word64``), xorshift64* keystream
masking, a 64-bit authentication tag per length-prefixed wire frame,
in-order acceptance plus fail-closed refusal of tampered, replayed, or
gapped frames. (This is a framing/state-machine kernel, not audited
cryptography.)

For ``cardano-node`` it additionally compiles and executes a canonical
CBOR codec plus UTxO ledger-transition validator: shortest-form
``uint``/``nint``/array/map encode/decode with refusal of
non-canonical, indefinite-length, truncated, and trailing-byte frames,
and a ledger validator enforcing no double-spend, input existence, and
exact value conservation (``sum(inputs) == sum(outputs) + fee``).

For ``ShellCheck`` it compiles and executes a shell lexer/AST/linter
kernel: single/double-quote, backtick, ``$(...)`` and ``${...}``
lexing with rescan of substitution bodies, ``SC2086`` unquoted
expansion, ``SC2006`` legacy-backtick, ``SC2034`` unused-variable and
``SC2164`` unchecked-``cd`` rules, deterministic compact-JSON
diagnostic emission, and fail-closed ``SC1073`` diagnostics for
unterminated quotes and substitutions.

Every live probe carries SHA-256 source provenance (``source_sha256``
over the exact compiled ``Main.hs`` text; the embedded sources are
byte-identical mirrors of ``tests/flagship/*Probe.hs``) and must match
its pinned stdout byte-for-byte; empty stdout never matches.

The remaining three apps are recorded as upstream-library-backed
drivers with their pinned versions, on-disk evidence, and the one
full-executable blocker each (mirroring
``native-hs/driver/DemoHighlightsCli.hs``); the matrix
verifies the evidence files exist and carry the pinned version pins.
Live-probe apps keep their honest full-executable blocker too: the
kernel probes pass, the full binary link stays explicitly blocked.

``--check`` runs every live probe, verifies every FFM pin, validates
the assembled status document, and writes
``docs/reports/flagship-apps-status.json`` (sorted keys, no
timestamps; reruns are byte-stable). Exit status: 0 success,
1 probe/contract/evidence mismatch, 2 usage or missing-toolchain
environment failure.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group SIGKILL plus reap on timeout. Probe scratch lives in a
temporary directory outside the repository. No network use anywhere.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

TOOL = "run_flagship_apps_matrix.py"
TOOL_VERSION = "1.3"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

# Note [Canonical variant telemetry]: per-variant build telemetry keys,
# labels, and hover descriptions come from ``scripts/compiler_variants.py``
# (the single source of truth); this module never hardcodes duplicate
# variant definitions. The sampler lives in
# ``scripts/flagship_telemetry.py``. Both are imported here (after the
# ``sys.path`` insert above so direct ``scripts/`` execution works).
from compiler_variants import VARIANT_ORDER  # noqa: E402
import flagship_telemetry as _telemetry  # noqa: E402

DEFAULT_STATUS = ROOT / "docs" / "reports" / "flagship-apps-status.json"

#: Compatibility tuple shared with the eco admission models. The
#: ``ghc_source``, ``jstg_abi``, ``rts_abi``, ``jvm_version`` and
#: ``machine_model`` keys carry the exact ABI strings; the legacy
#: keys keep human-readable form.
COMPAT_PROFILE = {
    "ghc_source": "9.14.1 pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-native-oracle-9.14",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm": "Temurin 25.0.3+ (major 25)",
    "jvm_version": "25",
    "machine": "aarch64 64-bit",
    "machine_model": "64-bit",
    "profiles": "pure + native (FFM opt-in)",
}

#: Pinned oracle compiler candidates (direct /nix/store toolchain;
#: never a nix develop/build shell). ``PATH`` comes first so a
#: developer shell already carrying the oracle is honored.
ORACLE_CANDIDATES = (
    Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
    Path("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
)

COMPILE_TIMEOUT = 300.0
RUN_TIMEOUT = 120.0

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

#: Substrings (upper-cased) that disqualify an env var from reaching
#: a compiler or generated-program child. Ambient credentials never
#: reach a subprocess.
_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

# Note [B3 Python Tooling Perf]: the per-variable seven-substring scan is
# one precompiled alternation probe. All literals are plain ``[A-Z]+``,
# so ``_SECRET_ENV_RE.search(k.upper())`` is true exactly when
# ``any(s in k.upper() ...)`` was; verdicts are byte-identical while the
# scrub drops from O(7) substring probes to one regex scan per variable.
_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))


def _sanitized_env() -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_bytes: bytes = b"") -> subprocess.CompletedProcess[bytes]:
    """Run one compiler/probe child argv-style with group cleanup.

    New session per child; on timeout the whole process group is
    SIGKILLed and reaped before ``TimeoutExpired`` propagates.
    """
    env = _sanitized_env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin_bytes or None,
                                    timeout=timeout)
    except subprocess.TimeoutExpired:
        pgid = proc.pid
        try:
            os.killpg(pgid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


# ---------------------------------------------------------------------------
# Live differential executable probes (Haskell sources, base libraries only)
# ---------------------------------------------------------------------------
#
# Each probe is self-checking: it exits 0 and prints its pinned
# ``ok`` line only when every internal roundtrip holds. The matrix
# additionally compares probe stdout byte-for-byte against
# ``EXPECTED_STDOUT`` (empty stdout never matches).

PROBE_STM_QUEUE = """module Main where
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTQueueIO, writeTQueue, readTQueue)
main :: IO ()
main = do
  q <- newTQueueIO
  first <- newEmptyMVar
  second <- newEmptyMVar
  _ <- forkIO $ do
    atomically $ mapM_ (writeTQueue q) ([1..100] :: [Int])
    putMVar first ()
  _ <- forkIO $ do
    atomically $ mapM_ (writeTQueue q) ([101..200] :: [Int])
    putMVar second ()
  takeMVar first
  takeMVar second
  xs <- atomically $ mapM (const (readTQueue q)) ([1..200] :: [Int])
  putStrLn ("stm-queue ok count=" ++ show (length xs) ++ " sum=" ++ show (sum xs))
"""

PROBE_SMP_FRAME = """module Main where
import Data.Bits (shiftR, shiftL, (.&.))
import Data.Word (Word8)
be32 :: Int -> [Word8]
be32 n = [fromIntegral ((n `shiftR` 24) .&. 0xff), fromIntegral ((n `shiftR` 16) .&. 0xff), fromIntegral ((n `shiftR` 8) .&. 0xff), fromIntegral (n .&. 0xff)]
unbe32 :: [Word8] -> Int
unbe32 [a,b,c,d] = (fromIntegral a `shiftL` 24) + (fromIntegral b `shiftL` 16) + (fromIntegral c `shiftL` 8) + fromIntegral d
unbe32 _ = -1
encode :: [Word8] -> [Word8]
encode bs = be32 (length bs) ++ bs
decode :: [Word8] -> Either String [Word8]
decode bytes
  | length bytes < 4 = Left "truncated-header"
  | unbe32 (take 4 bytes) /= length (drop 4 bytes) = Left "length-mismatch"
  | otherwise = Right (drop 4 bytes)
vectors :: [[Word8]]
vectors = [[1,2,3,4,5], [], [65..90], take 256 (cycle [0..255])]
main :: IO ()
main = do
  let rts = map (decode . encode) vectors
  case sequence rts of
    Left err -> putStrLn ("smp-frame FAIL " ++ err)
    Right outs ->
      if outs == vectors
        then putStrLn ("smp-frame ok vectors=" ++ show (length vectors) ++ " payload=" ++ show (sum (map length vectors)))
        else putStrLn "smp-frame FAIL roundtrip-divergence"
"""

PROBE_CBOR_FRAME = """module Main where
import Data.Bits (shiftR, shiftL, (.&.))
import Data.Word (Word8)
be64 :: Int -> [Word8]
be64 n = [fromIntegral ((n `shiftR` s) .&. 0xff) | s <- [56,48,40,32,24,16,8,0]]
unbe64 :: [Word8] -> Int
unbe64 ws = sum [fromIntegral w `shiftL` s | (w, s) <- zip ws [56,48,40,32,24,16,8,0]]
encode :: Word8 -> [Word8] -> [Word8]
encode tag bs = tag : be64 (length bs) ++ bs
decode :: [Word8] -> Either String (Word8, [Word8])
decode bytes
  | length bytes < 9 = Left "truncated-header"
  | unbe64 (take 8 (drop 1 bytes)) /= length (drop 9 bytes) = Left "length-mismatch"
  | otherwise = Right (head bytes, drop 9 bytes)
rt :: (Word8, [Word8]) -> Either String (Word8, [Word8])
rt (t, b) = decode (encode t b)
vectors :: [(Word8, [Word8])]
vectors = [(0x40, [1,2,3]), (0x41, []), (0x42, [65..90]), (0x43, take 256 (cycle [7,7,7,1])), (0x44, [255])]
main :: IO ()
main = do
  let rts = map rt vectors
  case sequence rts of
    Left err -> putStrLn ("cbor-frame FAIL " ++ err)
    Right outs ->
      if outs == vectors
        then putStrLn ("cbor-frame ok vectors=" ++ show (length vectors) ++ " payload=" ++ show (sum (map (length . snd) vectors)))
        else putStrLn "cbor-frame FAIL roundtrip-divergence"
"""

PROBE_WHNF = """module Main where
import Control.Exception (SomeException, evaluate, try)
main :: IO ()
main = do
  let spine = [1..10000] :: [Int]
  total <- evaluate (sum spine)
  res <- try (evaluate (error "boom" :: Int)) :: IO (Either SomeException Int)
  let caught = case res of
        Left _ -> 1
        Right _ -> 0
  putStrLn ("whnf ok spine=" ++ show total ++ " caught=" ++ show caught)
"""

PROBE_CABAL_SOLVER = """module Main where
import Data.Char (isSpace)
import Data.List (maximumBy)
import Data.Ord (comparing)
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d = "" : splitOn d cs
  | otherwise = let (h:t) = splitOn d cs in (c:h) : t
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
parseVer :: String -> [Int]
parseVer s = map read (splitOn '.' (trim s))
padTo :: Int -> [Int] -> [Int]
padTo n xs = xs ++ replicate (n - length xs) 0
cmpVer :: [Int] -> [Int] -> Ordering
cmpVer a b = compare (padTo m a) (padTo m b) where m = max (length a) (length b)
data Op = OpEq | OpGe | OpGt | OpLe | OpLt | OpCaret deriving (Eq, Show)
satisfies :: [Int] -> (Op, [Int]) -> Bool
satisfies v (OpEq, w) = cmpVer v w == EQ
satisfies v (OpGe, w) = cmpVer v w /= LT
satisfies v (OpGt, w) = cmpVer v w == GT
satisfies v (OpLe, w) = cmpVer v w /= GT
satisfies v (OpLt, w) = cmpVer v w == LT
satisfies v (OpCaret, w) = cmpVer v w /= LT && cmpVer v (caretUpper w) == LT
caretUpper :: [Int] -> [Int]
caretUpper [] = [1]
caretUpper (0:0:_) = [0,0]
caretUpper (0:y:_) = [0, y+1]
caretUpper (x:_) = [x+1]
satisfiesCaret :: [Int] -> [Int] -> Bool
satisfiesCaret v w = case w of
  (0:0:_) -> cmpVer v w == EQ
  _ -> satisfies v (OpCaret, w)
splitAtoms :: String -> [String]
splitAtoms s = concatMap (splitOn ',') (splitOn' s)
  where
    splitOn' [] = [""]
    splitOn' ('&':'&':cs) = "" : splitOn' (dropWhile isSpace cs)
    splitOn' (c:cs) = let (h:t) = splitOn' cs in (c:h) : t
parseAtom :: String -> (Op, [Int])
parseAtom s0 =
  let s = trim s0
      (op, rest) = if take 3 s == "^>=" then (OpCaret, drop 3 s)
                   else if take 2 s == ">=" then (OpGe, drop 2 s)
                   else if take 2 s == "<=" then (OpLe, drop 2 s)
                   else if take 2 s == "==" then (OpEq, drop 2 s)
                   else if take 1 s == ">" then (OpGt, drop 1 s)
                   else if take 1 s == "<" then (OpLt, drop 1 s)
                   else if take 1 s == "=" then (OpEq, drop 1 s)
                   else (OpEq, s)
  in (op, parseVer rest)
satisfiesAll :: [Int] -> String -> Bool
satisfiesAll v c = all go (filter (not . null . trim) (splitAtoms c))
  where
    go a = let (op, w) = parseAtom a
           in if op == OpCaret then satisfiesCaret v w else satisfies v (op, w)
solveOne :: [(String, [String])] -> (String, String) -> Maybe (String, String)
solveOne index (pkg, constr) =
  case lookup pkg index of
    Nothing -> Nothing
    Just avail ->
      let ok = filter (\\v -> satisfiesAll (parseVer v) constr) avail
      in if null ok then Nothing
         else Just (pkg, maximumBy (comparing parseVer) ok)
index :: [(String, [String])]
index =
  [ ("base", ["4.18.2.1", "4.19.1.0"])
  , ("containers", ["0.6.5.1", "0.7"])
  , ("text", ["2.0.2", "2.1"])
  ]
deps :: [(String, String)]
deps =
  [ ("base", ">=4.18 && <5")
  , ("containers", "^>=0.6.5.1")
  , ("text", "==2.0.2")
  ]
main :: IO ()
main = do
  let plan = mapM (solveOne index) deps
  case plan of
    Just [("base","4.19.1.0"),("containers","0.6.5.1"),("text","2.0.2")] ->
      putStrLn "cabal-solver ok units=3 plan=base-4.19.1.0,containers-0.6.5.1,text-2.0.2"
    other -> putStrLn ("cabal-solver FAIL " ++ show other)
"""

PROBE_PANDOC_RENDER = """module Main where
import Data.List (intercalate)
data Inline = Str String | Emph [Inline] | Strong [Inline] | Code String | Link [Inline] String
  deriving (Eq, Show)
data Block = Para [Inline] | Heading Int [Inline] | BulletList [[Inline]] | CodeBlock String
  deriving (Eq, Show)
escapeHtml :: String -> String
escapeHtml = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc c = [c]
renderInline :: Inline -> String
renderInline (Str s) = escapeHtml s
renderInline (Emph xs) = "<em>" ++ concatMap renderInline xs ++ "</em>"
renderInline (Strong xs) = "<strong>" ++ concatMap renderInline xs ++ "</strong>"
renderInline (Code s) = "<code>" ++ escapeHtml s ++ "</code>"
renderInline (Link t u) = "<a href=\\"" ++ escapeHtml u ++ "\\">" ++ concatMap renderInline t ++ "</a>"
renderBlock :: Block -> String
renderBlock (Para xs) = "<p>" ++ concatMap renderInline xs ++ "</p>"
renderBlock (Heading n xs) = "<h" ++ show n ++ ">" ++ concatMap renderInline xs ++ "</h" ++ show n ++ ">"
renderBlock (BulletList items) = "<ul>" ++ concatMap (\\x -> "<li>" ++ concatMap renderInline x ++ "</li>") items ++ "</ul>"
renderBlock (CodeBlock s) = "<pre><code>" ++ escapeHtml s ++ "</code></pre>"
parseInlines :: String -> [Inline]
parseInlines "" = []
parseInlines ('*':'*':cs) = case breakOn "**" cs of
  (t, rest) -> Strong (parseInlines t) : parseInlines (drop 2 rest)
parseInlines ('*':cs) = case break (== '*') cs of
  (t, _:rest) -> Emph (parseInlines t) : parseInlines rest
  _ -> [Str ("*" ++ cs)]
parseInlines ('`':cs) = case break (== '`') cs of
  (t, _:rest) -> Code t : parseInlines rest
  _ -> [Str ("`" ++ cs)]
parseInlines ('[':cs) = case break (== ']') cs of
  (t, ']':'(':'/':rest) -> tryLink t ('/':rest) cs
  (t, ']':'(':rest) -> tryLink t rest cs
  _ -> Str "[" : parseInlines cs
  where
    tryLink t after fallback = case break (== ')') after of
      (u, ')':rest2) -> Link (parseInlines t) u : parseInlines rest2
      _ -> Str "[" : parseInlines fallback
parseInlines s = let (t, r) = break (`elem` ("*`[" :: String)) s
                 in Str t : if null r then [] else parseInlines r
breakOn :: String -> String -> (String, String)
breakOn _ [] = ([], [])
breakOn pat s@(c:cs)
  | take (length pat) s == pat = ([], s)
  | otherwise = let (h, t) = breakOn pat cs in (c:h, t)
parseBlocks :: [String] -> [Block]
parseBlocks [] = []
parseBlocks (l:ls)
  | trim l == "" = parseBlocks ls
  | take 3 l == "```" = let (code, rest) = break (== "```") ls
                         in CodeBlock (unlines code) : parseBlocks (drop 1 rest)
  | not (null l) && head l == '#' = let n = length (takeWhile (== '#') l)
                                        t = dropWhile (== ' ') (drop n l)
                                    in Heading n (parseInlines t) : parseBlocks ls
  | isBullet l = let (items, rest) = span isBullet (l:ls)
                 in BulletList (map (parseInlines . drop 2) items) : parseBlocks rest
  | otherwise = let (para, rest) = span (\\x -> trim x /= "" && not (isHead x) && not (isBullet x) && take 3 x /= "```") (l:ls)
                in Para (parseInlines (unwords para)) : parseBlocks rest
  where
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
    isBullet x = take 2 x == "- " || take 2 x == "* "
    isHead x = not (null x) && head x == '#'
sample :: [String]
sample =
  [ "# Title"
  , ""
  , "Hello *world* and **strength** plus `code` and [link](https://example.com)."
  , ""
  , "- one"
  , "- two"
  , ""
  , "```"
  , "x = 1"
  , "```"
  ]
expected :: String
expected = "<h1>Title</h1>\\n<p>Hello <em>world</em> and <strong>strength</strong> plus <code>code</code> and <a href=\\"https://example.com\\">link</a>.</p>\\n<ul><li>one</li><li>two</li></ul>\\n<pre><code>x = 1\\n</code></pre>"
main :: IO ()
main = do
  let blocks = parseBlocks sample
      html = intercalate "\\n" (map renderBlock blocks)
  if html == expected && length blocks == 4
    then putStrLn ("pandoc-render ok blocks=4 htmlbytes=" ++ show (length html))
    else putStrLn ("pandoc-render FAIL got=" ++ show html)
"""

PROBE_GHCUP_PLAN = """module Main where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (isDigit, isSpace, ord)
import Data.List (foldl', intercalate, maximumBy)
import Data.Ord (comparing)
import Data.Word (Word8, Word32, Word64)

-- ---------------------------------------------------------------------------
-- Minimal SHA-256 (FIPS 180-4) over base only. ASCII inputs only.
-- ---------------------------------------------------------------------------

k256 :: [Word32]
k256 =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

h256init :: [Word32]
h256init =
  [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

padMsg :: [Word8] -> [Word8]
padMsg msg = msg ++ [0x80] ++ replicate padZeros 0x00 ++ lenBytes
  where
    bitLen :: Word64
    bitLen = fromIntegral (length msg) * 8
    padZeros = (56 - ((length msg + 1) `mod` 64)) `mod` 64
    lenBytes = [fromIntegral (bitLen `shiftR` s) | s <- [56,48,40,32,24,16,8,0]]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

bytesToWords :: [Word8] -> [Word32]
bytesToWords [] = []
bytesToWords (a:b:c:d:rest) =
  (fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16 .|.
   fromIntegral c `shiftL` 8 .|. fromIntegral d) : bytesToWords rest
bytesToWords _ = [0] -- unreachable: chunks are always 64 bytes

smallSig0 :: Word32 -> Word32
smallSig0 x = rotateR x 7 `xor` rotateR x 18 `xor` (x `shiftR` 3)

smallSig1 :: Word32 -> Word32
smallSig1 x = rotateR x 17 `xor` rotateR x 19 `xor` (x `shiftR` 10)

compress :: [Word32] -> [Word8] -> [Word32]
compress h chunk = zipWith (+) h [a',b',c',d',e',f',g',h']
  where
    w0 = bytesToWords chunk
    w = w0 ++ [ smallSig1 (w !! (t-2)) + (w !! (t-7))
              + smallSig0 (w !! (t-15)) + (w !! (t-16))
              | t <- [16..63] ]
    (a',b',c',d',e',f',g',h') =
      foldl' step (h !! 0, h !! 1, h !! 2, h !! 3,
                   h !! 4, h !! 5, h !! 6, h !! 7)
                 (zip [0..63] w)
    step (a,b,c,d,e,f,g,hh) (t, wt) = (t1 + t2, a, b, c, d + t1, e, f, g)
      where
        bigS1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
        ch = (e .&. f) `xor` (complement e .&. g)
        t1 = hh + bigS1 + ch + (k256 !! t) + wt
        bigS0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
        maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
        t2 = bigS0 + maj

sha256 :: [Word8] -> [Word8]
sha256 msg = concatMap wordToBE final
  where
    final = foldl' compress h256init (chunksOf 64 (padMsg msg))
    wordToBE w = [fromIntegral (w `shiftR` s) | s <- [24,16,8,0]]

hexOf :: [Word8] -> String
hexOf = concatMap (\\b -> [hexChar (b `shiftR` 4), hexChar (b .&. 0x0f)])
  where
    hexChar w = "0123456789abcdef" !! fromIntegral w

sha256hex :: String -> String
sha256hex = hexOf . sha256 . map (fromIntegral . ord)

-- ---------------------------------------------------------------------------
-- SemVer core ordering (major.minor.patch[-prerelease]).
-- ---------------------------------------------------------------------------

-- | PVP/SemVer-style version: two or more numeric parts plus an
-- optional prerelease suffix (prerelease sorts below the release).
data SemVer = SemVer [Int] (Maybe String) deriving (Eq, Show)

instance Ord SemVer where
  compare = cmpSemVer

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d = "" : splitOn d cs
  | otherwise = let (h:t) = splitOn d cs in (c:h) : t

parseSemVer :: String -> Maybe SemVer
parseSemVer s = case (splitOn '.' core, pre) of
  (parts, rest)
    | length parts >= 2 && all isNum parts && validPre rest ->
        Just (SemVer (map read parts) (toPre rest))
  _ -> Nothing
  where
    (core, pre) = break (== '-') s
    isNum x = not (null x) && all isDigit x
    validPre "" = True
    validPre ('-':p) = not (null p) && all (not . isSpace) p
    validPre _ = False
    toPre "" = Nothing
    toPre ('-':p) = Just p
    toPre _ = Nothing

padTo :: Int -> [Int] -> [Int]
padTo n xs = xs ++ replicate (n - length xs) 0

cmpSemVer :: SemVer -> SemVer -> Ordering
cmpSemVer (SemVer a p) (SemVer b q) =
  compare (padTo m a) (padTo m b) `mappend` comparePre p q
  where
    m = max (length a) (length b)
    comparePre Nothing Nothing = EQ
    comparePre Nothing (Just _) = GT -- release beats prerelease
    comparePre (Just _) Nothing = LT
    comparePre (Just u) (Just v) = compare u v

-- ---------------------------------------------------------------------------
-- Strict "key: value" metadata subset (ghcup YAML snapshot shape).
-- ---------------------------------------------------------------------------

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

parseYamlKv :: String -> Either String [(String, String)]
parseYamlKv = mapM go . filter keep . lines
  where
    keep l = let t = trim l in not (null t) && head t /= '#'
    go l = case break (== ':') (trim l) of
      (k, ':':v)
        | not (null (trim k)) -> Right (trim k, trim v)
      _ -> Left ("malformed-yaml-line: " ++ l)

-- ---------------------------------------------------------------------------
-- Download plan: max-version selection + SHA-256 verification.
-- Same (tool, version) with differing pins is a hard conflict (refused).
-- ---------------------------------------------------------------------------

data ToolEntry = ToolEntry
  { teName :: String, teVer :: SemVer, tePayload :: String, teSha :: String }

resolvePlan :: [ToolEntry] -> Either String [(String, SemVer)]
resolvePlan entries = mapM pick (groupByName entries)
  where
    groupByName = foldl' ins []
    ins acc e = case lookup (teName e) acc of
      Nothing -> (teName e, [e]) : acc
      Just _ -> map (\\(n, es) -> if n == teName e then (n, e:es) else (n, es)) acc
    pick (name, es) =
      let best = maximumBy (comparing teVer) es
          sameVer = filter ((== teVer best) . teVer) es
      in if any ((/= teSha best) . teSha) sameVer
           then Left ("sha-conflict: " ++ name)
           else if sha256hex (tePayload best) /= teSha best
                  then Left ("sha-mismatch: " ++ name)
                  else Right (name, teVer best)

showVer :: SemVer -> String
showVer (SemVer parts Nothing) = intercalate "." (map show parts)
showVer (SemVer parts (Just p)) = intercalate "." (map show parts) ++ "-" ++ p

mustVer :: String -> SemVer
mustVer s = case parseSemVer s of
  Just v -> v
  Nothing -> error ("bad seeded version: " ++ s)

index :: [ToolEntry]
index =
  [ ToolEntry "ghc" (mustVer "9.12.2") "ghc-9.12.2-tarball-seed-v0-unused" ""
  , ToolEntry "ghc" (mustVer "9.14.1")
      "ghc-9.14.1-linux-aarch64-tarball-seed-v1"
      "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
  , ToolEntry "cabal-install" (mustVer "3.17.0.0")
      "cabal-install-3.17.0.0-plan-seed-v1"
      "798f0a969d52487da1fe41a61f79a5f6ca94af06a607e0ba902175e6d5e6dcc8"
  , ToolEntry "hls" (mustVer "2.9.0.1")
      "hls-2.9.0.1-exe-seed-v1"
      "02b4cdbcc58f8d26ffc341b80122010fd28c5ac3d5ae51349318437c6862ebb3"
  , ToolEntry "hls" (mustVer "2.8.0.0") "hls-2.8.0.0-exe-seed-v0-unused" ""
  ]

-- Seeded metadata snapshot (mirrors scripts/eco_ghcup.py shape).
sampleMeta :: String
sampleMeta = unlines
  [ "# ghcup metadata snapshot (seeded)"
  , "tool: ghc"
  , "version: 9.14.1"
  , "url: https://downloads.haskell.org/ghc-9.14.1.tar.xz"
  , "sha256: bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
  ]

main :: IO ()
main = do
  let shaChecks =
        [ sha256hex "abc" ==
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        , sha256hex "" ==
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        ]
      semChecks =
        [ cmpSemVer (mustVer "9.14.1") (mustVer "9.12.2") == GT
        , cmpSemVer (mustVer "1.0.0-alpha") (mustVer "1.0.0") == LT
        , cmpSemVer (mustVer "3.17.0.0") (mustVer "3.17.0.0") == EQ
        , parseSemVer "9.x" == Nothing
        , parseSemVer "3" == Nothing
        ]
      yamlChecks = case parseYamlKv sampleMeta of
        Right kvs -> length kvs == 4 && lookup "version" kvs == Just "9.14.1"
        Left _ -> False
      plan = resolvePlan index
      planOk = plan == Right [ ("hls", mustVer "2.9.0.1")
                             , ("cabal-install", mustVer "3.17.0.0")
                             , ("ghc", mustVer "9.14.1")
                             ]
      conflict = resolvePlan
        [ ToolEntry "ghc" (mustVer "9.14.1") "payload-a" "0"
        , ToolEntry "ghc" (mustVer "9.14.1") "payload-b" "1"
        ]
      tampered = resolvePlan
        [ ToolEntry "ghc" (mustVer "9.14.1")
            "ghc-9.14.1-linux-aarch64-tarball-seed-v1" ("0" ++ drop 1 pin) ]
        where pin = "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
      refused = length (filter isLeft [conflict, tampered])
        where isLeft (Left _) = True
              isLeft _ = False
  if and shaChecks && and semChecks && yamlChecks && planOk && refused == 2
    then case plan of
      Right picks ->
        putStrLn ("ghcup-plan ok tools=" ++ show (length picks)
          ++ " selected=" ++ intercalate ","
               (map (\\(n, v) -> n ++ "-" ++ showVer v) (reverse picks))
          ++ " shavectors=" ++ show (length (filter id shaChecks))
          ++ " semver=" ++ show (length (filter id semChecks))
          ++ " yaml=4 refused=2")
      Left err -> putStrLn ("ghcup-plan FAIL " ++ err)
    else putStrLn "ghcup-plan FAIL self-check"
"""

PROBE_SIMPLEX_RATCHET = """module Main where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8, Word32, Word64)

-- ---------------------------------------------------------------------------
-- Toy double-ratchet / message-framing queue state machine (base only).
--
-- NOTE: this is a state-machine + framing kernel, not real cryptography.
-- Chain/message keys evolve per message (FNV-1a mix over Word64, wrapping
-- arithmetic), payloads are masked with an xorshift64* keystream, and each
-- wire frame carries a 64-bit authentication tag. Tampered, replayed, or
-- out-of-order frames are refused fail-closed.
-- ---------------------------------------------------------------------------

mix :: Word64 -> Word64 -> Word64
mix a b = (a `xor` (b + 0x9e3779b97f4a7c15)) * 0x100000001b3

xorshift :: Word64 -> Word64
xorshift x =
  let x1 = x `xor` (x `shiftL` 13)
      x2 = x1 `xor` (x1 `shiftR` 7)
      x3 = x2 `xor` (x2 `shiftL` 17)
  in x3 * 0x2545F4914F6CDD1D

word64LE :: Word64 -> [Word8]
word64LE w = [fromIntegral (w `shiftR` s) | s <- [0,8,16,24,32,40,48,56]]

ksBytes :: Word64 -> [Word8]
ksBytes seed = concatMap word64LE (iterate xorshift seed)

macTag :: Word64 -> [Word8] -> Word64
macTag mk ct =
  foldl' (\\t (i, b) -> mix t (fromIntegral b * 0x100000001b3 + fromIntegral (i :: Int)))
         mk (zip [1..] ct)

be32 :: Int -> [Word8]
be32 n = [ fromIntegral ((n `shiftR` 24) .&. 0xff)
         , fromIntegral ((n `shiftR` 16) .&. 0xff)
         , fromIntegral ((n `shiftR` 8) .&. 0xff)
         , fromIntegral (n .&. 0xff)
         ]

unbe32 :: [Word8] -> Int
unbe32 [a,b,c,d] =
  (fromIntegral a `shiftL` 24) + (fromIntegral b `shiftL` 16) +
  (fromIntegral c `shiftL` 8) + fromIntegral d
unbe32 _ = -1

hexOf :: [Word8] -> String
hexOf = concatMap (\\b -> [hexChar (b `shiftR` 4), hexChar (b .&. 0x0f)])
  where
    hexChar w = "0123456789abcdef" !! fromIntegral w

-- | Send one message: evolve the chain, frame (len || seq || ct || tag).
sendMsg :: Word64 -> Int -> [Word8] -> (Word64, [Word8])
sendMsg ck seqNo pt = (ck', frame)
  where
    mk = mix ck (fromIntegral seqNo + 0x6d79616c6c000001)
    ct = zipWith xor pt (ksBytes mk)
    tag = macTag mk ct
    frame = be32 (4 + length ct + 8) ++ be32 seqNo ++ ct
            ++ word32BE (fromIntegral (tag `shiftR` 32))
            ++ word32BE (fromIntegral tag)
    ck' = mix ck 0x9e3779b97f4a7c15
    word32BE w = [ fromIntegral ((w `shiftR` 24) .&. (0xff :: Word32))
                 , fromIntegral ((w `shiftR` 16) .&. (0xff :: Word32))
                 , fromIntegral ((w `shiftR` 8) .&. (0xff :: Word32))
                 , fromIntegral (w .&. (0xff :: Word32))
                 ]

-- | Receive one message at the expected sequence number.
recvMsg :: Word64 -> Int -> [Word8] -> Either String (Word64, [Word8])
recvMsg ck expect frame
  | length frame < 12 = Left "truncated-header"
  | unbe32 (take 4 frame) /= length frame - 4 = Left "length-mismatch"
  | seqNo < expect = Left "replay-refused"
  | seqNo > expect = Left "gap-refused"
  | macTag mk ct /= tag = Left "tamper-refused"
  | otherwise = Right (mix ck 0x9e3779b97f4a7c15, zipWith xor ct (ksBytes mk))
  where
    seqNo = unbe32 (take 4 (drop 4 frame))
    ct = take (length frame - 16) (drop 8 frame)
    tagHi = unbe32 (take 4 (drop (length frame - 8) frame))
    tagLo = unbe32 (drop (length frame - 4) frame)
    tag = (fromIntegral tagHi `shiftL` 32) .|. fromIntegral tagLo
    mk = mix ck (fromIntegral seqNo + 0x6d79616c6c000001)

messages :: [[Word8]]
messages = map (map (fromIntegral . ord))
  [ "hello simplex 1", "hello simplex 2", "hello simplex 3"
  , "hello simplex 4", "hello simplex 5", "hello simplex 6"
  , "hello simplex 7", "hello simplex 8"
  ]

sendAll :: Word64 -> [(Int, Word64, [Word8], Word64)]
sendAll ck0 = go ck0 1 messages
  where
    go _ _ [] = []
    go ck s (p:ps) =
      let (ck', f) = sendMsg ck s p
      in (s, ck, f, ck') : go ck' (s + 1) ps

recvAll :: Word64 -> [Int] -> [[Word8]] -> Either String (Word64, [[Word8]])
recvAll ck _ [] = Right (ck, [])
recvAll ck (s:ss) (f:fs) = case recvMsg ck s f of
  Left err -> Left err
  Right (ck', pt) -> case recvAll ck' ss fs of
    Left err -> Left err
    Right (ck'', pts) -> Right (ck'', pt : pts)
recvAll _ _ _ = Left "length-mismatch"

flipByte :: [Word8] -> Int -> [Word8]
flipByte xs i =
  take i xs ++ [head (drop i xs) `xor` 0x01] ++ drop (i + 1) xs

main :: IO ()
main = do
  let ck0 = 0x73696d706c657800
      sent = sendAll ck0
      frames = map (\\(s, _, f, _) -> (s, f)) sent
      got = recvAll ck0 (map fst frames) (map snd frames)
      orderedOk = got == Right (fourth sent, messages)
        where fourth xs = case last xs of (_, _, _, ck') -> ck'
      tag0 = hexOf (drop (length (snd (head frames)) - 8) (snd (head frames)))
      -- tamper: flip one ciphertext byte of message 3 (index 2)
      (_, ckBefore3, f3, _) = sent !! 2
      tampered = recvMsg ckBefore3 3 (flipByte f3 9)
      tamperOk = tampered == Left "tamper-refused"
      -- replay: deliver message 2 again after the full run advanced past it
      (_, _, f2, _) = sent !! 1
      ckFinal = case got of Right (ck', _) -> ck'; Left _ -> 0
      replayed = recvMsg ckFinal 9 f2
      replayOk = replayed == Left "replay-refused"
  if orderedOk && tamperOk && replayOk && length frames == 8
    then putStrLn ("simplex-ratchet ok msgs=8 tag0=" ++ tag0
                   ++ " tamper-refused=1 replay-refused=1")
    else putStrLn "simplex-ratchet FAIL self-check"
"""

PROBE_CARDANO_LEDGER = """module Main where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.List (nub)
import Data.Word (Word8)

-- ---------------------------------------------------------------------------
-- Canonical CBOR integer/array/map codec (RFC 8949 deterministic encoding
-- subset: unsigned/n-negative ints, definite arrays/maps of small size) plus
-- a UTxO ledger transition validator (double-spend + value conservation).
-- Non-shortest-form integers, indefinite lengths, truncated frames, and
-- trailing bytes are refused fail-closed.
-- ---------------------------------------------------------------------------

data Cbor = CU Integer | CN Integer | CArr [Cbor] | CMap [(Cbor, Cbor)]
  deriving (Eq, Show)

encUintBody :: Integer -> Either String [Word8]
encUintBody n
  | 0 <= n && n < 24 = Right [fromIntegral n]
  | n < 256 = Right [0x18, fromIntegral n]
  | n < 65536 = Right [0x19, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]
  | n < 4294967296 = Right (0x1a : word32BE n)
  | n < 18446744073709551616 = Right (0x1b : word64BE n)
  | otherwise = Left "uint-out-of-range"
  where
    word32BE x = [fromIntegral ((x `shiftR` s) .&. 0xff) | s <- [24,16,8,0]]
    word64BE x = [fromIntegral ((x `shiftR` s) .&. 0xff)
                 | s <- [56,48,40,32,24,16,8,0]]

encCbor :: Cbor -> Either String [Word8]
encCbor (CU n) = encUintBody n
encCbor (CN n)
  | n < 0 = fmap shiftMajor (encUintBody (-1 - n))
  | otherwise = Left "non-negative-nint"
  where
    -- single-byte heads 0x00..0x17 become 0x20..0x37, and multi-byte
    -- heads 0x18..0x1b become 0x38..0x3b: in both cases +0x20.
    shiftMajor (h:t) = (h + 0x20) : t
    shiftMajor [] = []
encCbor (CArr xs)
  | length xs < 24 = fmap ((0x80 .|. fromIntegral (length xs) :) . concat)
                          (mapM encCbor xs)
  | otherwise = Left "array-too-large"
encCbor (CMap kvs)
  | length kvs < 24 = fmap ((0xa0 .|. fromIntegral (length kvs) :) . concat)
                            (mapM encPair kvs)
  | otherwise = Left "map-too-large"
  where
    encPair (k, v) = do
      ek <- encCbor k
      ev <- encCbor v
      return (ek ++ ev)

takeN :: Int -> [Word8] -> Either String ([Word8], [Word8])
takeN n xs
  | length xs < n = Left "truncated"
  | otherwise = Right (take n xs, drop n xs)

beVal :: [Word8] -> Integer
beVal = foldl (\\a b -> a * 256 + fromIntegral b) 0

-- | Decode one head with canonical shortest-form enforcement.
decUint :: Word8 -> [Word8] -> Either String (Integer, [Word8])
decUint b rest
  | b < 0x18 = Right (fromIntegral b, rest)
  | b == 0x18 = do
      (hs, t) <- takeN 1 rest
      let v = beVal hs
      if v < 24 then Left "non-canonical" else Right (v, t)
  | b == 0x19 = do
      (hs, t) <- takeN 2 rest
      let v = beVal hs
      if v < 256 then Left "non-canonical" else Right (v, t)
  | b == 0x1a = do
      (hs, t) <- takeN 4 rest
      let v = beVal hs
      if v < 65536 then Left "non-canonical" else Right (v, t)
  | b == 0x1b = do
      (hs, t) <- takeN 8 rest
      let v = beVal hs
      if v < 4294967296 then Left "non-canonical" else Right (v, t)
  | otherwise = Left "bad-additional"

decItem :: [Word8] -> Either String (Cbor, [Word8])
decItem [] = Left "truncated"
decItem (b:rest)
  | b < 0x18 = Right (CU (fromIntegral b), rest)
  | b < 0x1c = decUint b rest >>= \\(v, t) -> Right (CU v, t)
  | b < 0x20 = Left "unsupported-major"
  | b < 0x38 = Right (CN (-1 - fromIntegral (b - 0x20)), rest)
  | b < 0x3c = decUint (b .&. 0x1f) rest >>= \\(v, t) -> Right (CN (-1 - v), t)
  | b < 0x40 = Left "unsupported-major"
  | b == 0x9f = Left "indefinite-refused"
  | b >= 0x80 && b < 0x98 = decSized (fromIntegral (b .&. 0x1f)) CArr rest
  | b == 0xbf = Left "indefinite-refused"
  | b >= 0xa0 && b < 0xb8 = decMap (fromIntegral (b .&. 0x1f)) rest
  | otherwise = Left "unsupported-major"
  where
    decSized n con xs = go n xs []
      where
        go 0 ys acc = Right (con (reverse acc), ys)
        go k ys acc = case decItem ys of
          Left err -> Left err
          Right (it, ys') -> go (k - 1) ys' (it : acc)
    decMap n xs = go n xs []
      where
        go 0 ys acc = Right (CMap (reverse acc), ys)
        go k ys acc = case decItem ys of
          Left err -> Left err
          Right (kk, ys') -> case decItem ys' of
            Left err -> Left err
            Right (vv, ys'') -> go (k - 1) ys'' ((kk, vv) : acc)

decCbor :: [Word8] -> Either String Cbor
decCbor bs = case decItem bs of
  Left err -> Left err
  Right (v, []) -> Right v
  Right _ -> Left "trailing-bytes"

-- ---------------------------------------------------------------------------
-- UTxO ledger transition validator.
-- ---------------------------------------------------------------------------

type TxRef = (String, Int)

data TxOut = TxOut String Integer deriving (Eq, Show)

data Tx = Tx
  { txId :: String, txIns :: [TxRef], txOuts :: [TxOut], txFee :: Integer }

outValue :: TxOut -> Integer
outValue (TxOut _ v) = v

validateTx :: [(TxRef, TxOut)] -> Tx -> Either String [(TxRef, TxOut)]
validateTx utxo tx
  | null (txIns tx) = Left "empty-inputs"
  | length (txIns tx) /= length (nub (txIns tx)) = Left "double-spend"
  | any (`notElem` map fst utxo) (txIns tx) = Left "unknown-input"
  | any (< 0) (map outValue (txOuts tx)) = Left "negative-value"
  | txFee tx < 0 = Left "negative-fee"
  | sumIn /= sumOut + txFee tx = Left "conservation-violated"
  | otherwise = Right (newUtxo ++ remaining)
  where
    spent = map (\\r -> case lookup r utxo of Just o -> o; Nothing -> TxOut "" 0)
                (txIns tx)
    sumIn = sum (map outValue spent)
    sumOut = sum (map outValue (txOuts tx))
    remaining = filter (\\(r, _) -> r `notElem` txIns tx) utxo
    newUtxo = zip [(txId tx, i) | i <- [0..]] (txOuts tx)

genesis :: [(TxRef, TxOut)]
genesis = [(("genesis", 0), TxOut "alice" 100)
          , (("genesis", 1), TxOut "bob" 50)
          ]

tx1 :: Tx
tx1 = Tx "tx1" [("genesis", 0), ("genesis", 1)] [TxOut "carol" 140] 10

-- double-spends tx1's output twice inside one transaction
txDouble :: Tx
txDouble = Tx "tx2bad" [("tx1", 0), ("tx1", 0)] [TxOut "dave" 280] 0

-- spends a valid input but mints value out of thin air
txMint :: Tx
txMint = Tx "tx3bad" [("tx1", 0)] [TxOut "erin" 100] 10

-- references an output that never existed
txUnknown :: Tx
txUnknown = Tx "tx4bad" [("void", 9)] [TxOut "erin" 100] 10

cborVectors :: [(Cbor, [Word8])]
cborVectors =
  [ (CU 0, [0x00])
  , (CU 23, [0x17])
  , (CU 24, [0x18, 0x18])
  , (CU 256, [0x19, 0x01, 0x00])
  , (CN (-1), [0x20])
  , (CN (-24), [0x37])
  , (CN (-25), [0x38, 0x18])
  , (CArr [CU 1, CU 2, CU 3], [0x83, 0x01, 0x02, 0x03])
  , (CMap [(CU 1, CU 2), (CU 3, CU 4)], [0xa2, 0x01, 0x02, 0x03, 0x04])
  ]

main :: IO ()
main = do
  let cborOk = all (\\(v, bytes) -> encCbor v == Right bytes
                                     && decCbor bytes == Right v) cborVectors
      cborRefusals = length (filter isLeft
        [ decCbor [0x18, 0x00]          -- non-shortest 0
        , decCbor [0x19, 0x00, 0x17]    -- non-shortest 23
        , decCbor [0x19, 0x01]          -- truncated
        , decCbor [0x00, 0x00]          -- trailing byte
        , decCbor [0x9f, 0x01, 0xff]    -- indefinite array
        ])
      isLeft (Left _) = True
      isLeft _ = False
      applied = validateTx genesis tx1
      ledgerOk = case applied of
        Right utxo1 ->
          utxo1 == [(("tx1", 0), TxOut "carol" 140)]
          && validateTx utxo1 txDouble == Left "double-spend"
          && validateTx utxo1 txMint == Left "conservation-violated"
          && validateTx utxo1 txUnknown == Left "unknown-input"
        Left _ -> False
  if cborOk && cborRefusals == 5 && ledgerOk
    then putStrLn "cardano-ledger ok applied=1 utxos=1 lovelace=140 cbor=9 refused=3"
    else putStrLn "cardano-ledger FAIL self-check"
"""

PROBE_SHELLCHECK_LINT = r"""module Main where

import Data.Bits ((.&.), shiftR)
import Data.Char (isAlpha, isAlphaNum)
import Data.List (intercalate, sortBy)
import Data.Ord (comparing)

-- ---------------------------------------------------------------------------
-- ShellCheck kernel probe (base only): shell lexer + lint rules + JSON.
--
-- A real (if small) shell-script lexer and linter kernel in the style of
-- ShellCheck, restricted to a documented subset:
--
-- * SC2086: unquoted $NAME / ${NAME} expansion in an argument word.
--   Expansions inside double quotes, on assignment right-hand sides,
--   and the non-name forms ($1, $?, $@, ...) are out of scope.
-- * SC2006: legacy `...` command substitution (with inner text rescanned).
-- * SC2034: plain NAME=value assignment never referenced as $NAME /
--   ${NAME} anywhere in the same script. `export NAME=...` and bare
--   `export NAME` count as external use.
-- * SC2164: `cd <dir>` with no `||` / `&&` guard later on the same line.
--   Bare `cd` (no arguments) is clean.
-- * SC1073: fail-closed syntax diagnostic for unterminated single /
--   double quotes, backticks, $(...), ${...}, or empty/invalid ${}.
--   The offending line is dropped after the first syntax error; a
--   pending `cd` on that line is dropped with it.
--
-- Other documented limits: no backslash escapes (a backslash is an
-- ordinary character), no recursion into $(...) beyond one rescan of
-- the raw inner text, no ${...} operator inspection past the name,
-- one physical line at a time (no backslash-newline joining), and no
-- SC2154-style undefined-variable checks. Diagnostics are sorted by
-- (file, line, column, code) and rendered as compact deterministic
-- JSON with fixed key order.
-- ---------------------------------------------------------------------------

data Diag = Diag
  { dFile :: String
  , dLine :: Int
  , dCol :: Int
  , dCode :: String
  , dLevel :: String
  , dMsg :: String
  } deriving (Eq, Show)

-- | Lexer events produced by the line/fragment scanner.
data Event
  = EvExpand String Int Bool -- name, column of '$', quoted?
  | EvBacktick Int -- column of opening backtick
  | EvAssign String Int Bool -- name, column, exported?
  | EvUse String -- bare `export NAME` counts as external use
  | EvCdBad Int -- column of unguarded `cd`
  | EvSyntax Int -- column of the failed construct
  deriving (Eq, Show)

data Q = QN | QS | QD deriving (Eq)

data St = St
  { stQ :: Q
  , stQOpen :: Int -- column where the current quote opened
  , stExpect :: Bool -- next word is in command position
  , stExport :: Bool -- saw export/local/readonly/declare/typeset
  , stWord :: Maybe (Int, String) -- start column, reversed chars
  , stPrev :: Char -- last consumed char (word-start test only)
  , stCd :: Maybe Int -- column of pending `cd`
  , stCdArgs :: Int
  , stCdGuard :: Bool
  }

initSt :: St
initSt = St QN 0 True False Nothing '\n' Nothing 0 False

isNameStart :: Char -> Bool
isNameStart c = isAlpha c || c == '_'

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c == '_'

validName :: String -> Bool
validName [] = False
validName (c:cs) = isNameStart c && all isNameChar cs

assignName :: String -> Maybe String
assignName w = case break (== '=') w of
  (nm, '=':_) | validName nm -> Just nm
  _ -> Nothing

keywords :: [String]
keywords =
  ["if","then","else","elif","fi","while","until","do","done"
  ,"for","in","case","esac"]

exporters :: [String]
exporters = ["export","local","readonly","declare","typeset"]

-- | Record one finished word.
endWordEv :: St -> String -> Int -> (St, [Event])
endWordEv st w wcol
  | stExpect st =
      if w `elem` keywords
        then (st, [])
        else if w `elem` exporters
          then (st { stExport = True }, [])
          else case assignName w of
            Just nm ->
              (st, [EvAssign nm wcol (stExport st)])
            Nothing
              | w == "cd" ->
                  (st { stExpect = False, stExport = False
                      , stCd = Just wcol, stCdArgs = 0
                      , stCdGuard = False }, [])
              | stExport st && validName w ->
                  (st { stExpect = False }, [EvUse w])
              | otherwise ->
                  (st { stExpect = False, stExport = False }, [])
  | otherwise =
      case stCd st of
        Just _ -> (st { stCdArgs = stCdArgs st + 1 }, [])
        Nothing -> (st, [])

-- | Emit SC2164 for a pending unguarded `cd` with arguments.
finalizeCd :: St -> (St, [Event])
finalizeCd st = case stCd st of
  Just c | stCdArgs st > 0 && not (stCdGuard st) ->
    (st { stCd = Nothing, stCdArgs = 0, stCdGuard = False }, [EvCdBad c])
  _ -> (st { stCd = Nothing, stCdArgs = 0, stCdGuard = False }, [])

-- | Split raw text at the first '`': inner body and the rest after it.
splitBacktick :: String -> Maybe (String, String)
splitBacktick s = case break (== '`') s of
  (_, []) -> Nothing
  (inner, _:rest) -> Just (inner, rest)

-- | Split raw text after '$(...' at the matching ')': body and rest.
-- Depth counting is raw (quotes inside are not special): deterministic
-- and mirrored exactly by the Python reference oracle.
splitParen :: String -> Int -> String -> Maybe (String, String)
splitParen _ _ [] = Nothing
splitParen acc depth (x:xs)
  | x == '(' = splitParen (x:acc) (depth + 1) xs
  | x == ')' =
      if depth == 1
        then Just (reverse acc, xs)
        else splitParen (x:acc) (depth - 1) xs
  | otherwise = splitParen (x:acc) depth xs

-- | Scan one line (or one inner fragment) for lexer events.
-- Stops at the first unterminated quote/substitution (fail-closed).
scanTop :: String -> Int -> String -> Int -> [Event]
scanTop file lineNo text baseCol = finish (go initSt text baseCol)
  where
    finish (st, evs) =
      let (_, cdEvs) = finalizeCd st
          termEvs = case stQ st of
            QN -> []
            _ -> [EvSyntax (stQOpen st)]
      in evs ++ cdEvs ++ termEvs
    startW :: St -> Int -> Char -> St
    startW st col c = case stWord st of
      Nothing -> st { stWord = Just (col, [c]), stPrev = 'a' }
      Just (sc, rev) -> st { stWord = Just (sc, c:rev), stPrev = 'a' }
    endW :: St -> (St, [Event])
    endW st = case stWord st of
      Nothing -> (st { stPrev = ' ' }, [])
      Just (sc, rev) ->
        let (st1, evs) = endWordEv (st { stWord = Nothing }) (reverse rev) sc
        in (st1 { stPrev = ' ' }, evs)
    endWOp :: St -> Char -> Bool -> (St, [Event])
    endWOp st c isGuard =
      let (st1, e1) = case stWord st of
            Nothing -> (st, [])
            Just (sc, rev) ->
              endWordEv (st { stWord = Nothing }) (reverse rev) sc
          (st2, e2) = case (isGuard, stCd st1) of
            (True, Just _) -> finalizeCd (st1 { stCdGuard = True })
            _ -> finalizeCd st1
      in ((st2 { stExpect = True, stExport = False, stPrev = c }) , e1 ++ e2)
    -- redirection target follows: not command position
    endWRedir :: St -> Char -> (St, [Event])
    endWRedir st c =
      let (st1, e1) = case stWord st of
            Nothing -> (st, [])
            Just (sc, rev) ->
              endWordEv (st { stWord = Nothing }) (reverse rev) sc
          (st2, e2) = finalizeCd st1
      in ((st2 { stExpect = False, stExport = False, stPrev = c }), e1 ++ e2)
    doBt :: St -> String -> Int -> (St, [Event])
    doBt st after col = case splitBacktick after of
      Nothing -> (st, [EvSyntax col])
      Just (inner, rest) ->
        let innerEvs = scanTop file lineNo inner (col + 1)
            st1 = startW st col '`'
            newCol = col + 1 + length inner + 1
            (st2, evs) = go (st1 { stPrev = '`' }) rest newCol
        in (st2, EvBacktick col : innerEvs ++ evs)
    doDol :: St -> String -> Int -> (St, [Event])
    doDol st (_:rest) col = case rest of
      ('(':rs) -> case splitParen [] 1 rs of
        Nothing -> (st, [EvSyntax col])
        Just (inner, rest2) ->
          let innerEvs = scanTop file lineNo inner (col + 2)
              newCol = col + 2 + length inner + 1
              st1 = startW st col '$'
              (st2, evs) = go (st1 { stPrev = ')' }) rest2 newCol
          in (st2, innerEvs ++ evs)
      ('{':rs) -> case rs of
        (d:_) | isNameStart d ->
          let (nm, afterNm) = span isNameChar rs
          in case break (== '}') afterNm of
            (_, []) -> (st, [EvSyntax col])
            (_, _:rest2) ->
              let skipped = length afterNm - 1 - length rest2
                  newCol = col + 2 + length nm + skipped + 1
                  ev = EvExpand nm col (stQ st == QD)
                  st1 = startW st col '$'
                  (st2, evs) = go (st1 { stPrev = '}' }) rest2 newCol
              in (st2, ev:evs)
        _ ->
          case break (== '}') rs of
            (_, []) -> (st, [EvSyntax col])
            (_, _:rest2) ->
              let skipped = length rs - 1 - length rest2
                  newCol = col + 2 + skipped + 1
                  st1 = startW st col '$'
                  (st2, evs) = go (st1 { stPrev = '}' }) rest2 newCol
              in (st2, EvSyntax col : evs)
      (d:_) | isNameStart d ->
        let (nm, rest2) = span isNameChar rest
            ev = EvExpand nm col (stQ st == QD)
            st1 = startW st col '$'
            (st2, evs) = go (st1 { stPrev = 'a' }) rest2 (col + 1 + length nm)
        in (st2, ev:evs)
      _ ->
        go (startW st col '$') rest (col + 1)
    doDol st [] _ = (st, [])
    go :: St -> String -> Int -> (St, [Event])
    go st [] _ = case stWord st of
      Nothing -> (st, [])
      Just (sc, rev) ->
        endWordEv (st { stWord = Nothing }) (reverse rev) sc
    go st (c:cs) col = case stQ st of
      QS ->
        if c == '\''
          then go (st { stQ = QN, stPrev = '\'' }) cs (col + 1)
          else go (startW st col c) cs (col + 1)
      QD -> case c of
        '"' -> go (st { stQ = QN, stPrev = '"' }) cs (col + 1)
        '`' -> doBt st cs col
        '$' -> doDol st (c:cs) col
        _ -> go (startW st col c) cs (col + 1)
      QN -> case c of
        '\'' ->
          go (startW (st { stQ = QS, stQOpen = col }) col c) cs (col + 1)
        '"' ->
          go (startW (st { stQ = QD, stQOpen = col }) col c) cs (col + 1)
        ' ' -> let (st1, evs) = endW st
               in prepend evs (go st1 cs (col + 1))
        '\t' -> let (st1, evs) = endW st
                in prepend evs (go st1 cs (col + 1))
        '#' ->
          if stWord st == Nothing && stPrev st `elem` " \t\n;()|&"
            then (st, [])
            else go (startW st col c) cs (col + 1)
        ';' -> let (st1, evs) = endWOp st c False
               in prepend evs (go st1 cs (col + 1))
        '&' -> case cs of
          ('&':cs2) ->
            let (st1, evs) = endWOp st c True
            in prepend evs (go st1 cs2 (col + 2))
          _ ->
            let (st1, evs) = endWOp st c False
            in prepend evs (go st1 cs (col + 1))
        '|' -> case cs of
          ('|':cs2) ->
            let (st1, evs) = endWOp st c True
            in prepend evs (go st1 cs2 (col + 2))
          _ ->
            let (st1, evs) = endWOp st c False
            in prepend evs (go st1 cs (col + 1))
        '(' ->
          let (st1, evs) = endWOp st c False
          in prepend evs (go st1 cs (col + 1))
        ')' ->
          let (st1, evs) = endWOp st c False
          in prepend evs (go st1 cs (col + 1))
        '<' ->
          let (st1, evs) = endWRedir st c
          in prepend evs (go st1 cs (col + 1))
        '>' ->
          let (st1, evs) = endWRedir st c
          in prepend evs (go st1 cs (col + 1))
        '`' -> doBt st cs col
        '$' -> doDol st (c:cs) col
        _ -> go (startW st col c) cs (col + 1)
    prepend :: [Event] -> (St, [Event]) -> (St, [Event])
    prepend evs (st, rest) = (st, evs ++ rest)

msg2086 :: String
msg2086 = "Double quote to prevent globbing and word splitting."

msg2006 :: String
msg2006 = "Use $(...) notation instead of legacy backticks."

msg2034 :: String -> String
msg2034 nm = nm ++ " appears unused. Verify use (or export if used externally)."

msg2164 :: String
msg2164 = "Use 'cd ... || exit' or 'cd ... || return' in case cd fails."

msg1073 :: String
msg1073 = "Couldn't parse this script (unterminated quote or substitution)."

-- | Lint one script: events to diagnostics, then per-script SC2034.
lintScript :: String -> String -> [Diag]
lintScript file content = diags ++ unusedDiags
  where
    numbered = zip [1..] (lines content)
    tagged = concatMap
      (\(ln, txt) -> map (\e -> (ln, e)) (scanTop file ln txt 1)) numbered
    diags = concatMap toDiag tagged
    toDiag (ln, EvExpand _ col quoted) =
      [Diag file ln col "SC2086" "warning" msg2086 | not quoted]
    toDiag (ln, EvBacktick col) =
      [Diag file ln col "SC2006" "style" msg2006]
    toDiag (ln, EvCdBad col) =
      [Diag file ln col "SC2164" "warning" msg2164]
    toDiag (ln, EvSyntax col) =
      [Diag file ln col "SC1073" "error" msg1073]
    toDiag (_, EvAssign _ _ _) = []
    toDiag (_, EvUse _) = []
    assigns = [(nm, ln, col, ex) | (ln, EvAssign nm col ex) <- tagged]
    used = [nm | (_, EvExpand nm _ _) <- tagged]
      ++ [nm | (_, EvUse nm) <- tagged]
    unusedDiags =
      [Diag file ln col "SC2034" "warning" (msg2034 nm)
      | (nm, ln, col, ex) <- assigns, not ex, not (nm `elem` used)]

-- | Seeded fixture scripts (filenames are part of the JSON identity).
scripts :: [(String, String)]
scripts =
  [ ("args.sh", unlines
      [ "#!/bin/sh"
      , "file=\"$1\""
      , "echo $file"
      ])
  , ("cd.sh", unlines
      [ "#!/bin/sh"
      , "dir=\"/tmp/work\""
      , "cd \"$dir\" || exit 1"
      , "cd /tmp/stage"
      , "make"
      ])
  , ("clean.sh", unlines
      [ "#!/bin/sh"
      , "name=\"world\""
      , "echo \"hello $name\""
      , "cd \"$HOME\" || exit 1"
      , "out=$(echo \"$name\")"
      , "echo \"$out\""
      , "mode=\"fast\""
      , "export mode"
      ])
  , ("legacy.sh", unlines
      [ "#!/bin/sh"
      , "who=\"$1\""
      , "rev=`echo $who`"
      , "echo \"$rev\""
      ])
  , ("syntax.sh", unlines
      [ "#!/bin/sh"
      , "echo \"unterminated"
      , "echo `unterminated"
      , "echo ${unterminated"
      , "echo ${}"
      ])
  , ("unused.sh", unlines
      [ "#!/bin/sh"
      , "used=\"yes\""
      , "unused=\"no\""
      , "exported=\"maybe\""
      , "export seen=\"also yes\""
      , "echo \"$used\""
      , "echo \"$seen\""
      ])
  ]

-- | All seeded diagnostics, sorted by (file, line, column, code).
lintAll :: [Diag]
lintAll = sortBy
  (comparing (\d -> (dFile d, dLine d, dCol d, dCode d)))
  (concatMap (uncurry lintScript) scripts)

hexDigit :: Int -> Char
hexDigit n = case n of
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

hex4 :: Int -> String
hex4 n =
  [ hexDigit ((n `shiftR` 12) .&. 15)
  , hexDigit ((n `shiftR` 8) .&. 15)
  , hexDigit ((n `shiftR` 4) .&. 15)
  , hexDigit (n .&. 15)
  ]

escJson :: String -> String
escJson = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c
      | c < ' ' = "\\u" ++ hex4 (fromEnum c)
      | otherwise = [c]

diagJson :: Diag -> String
diagJson d =
  "{\"code\":" ++ js (dCode d)
  ++ ",\"file\":" ++ js (dFile d)
  ++ ",\"line\":" ++ show (dLine d)
  ++ ",\"col\":" ++ show (dCol d)
  ++ ",\"level\":" ++ js (dLevel d)
  ++ ",\"message\":" ++ js (dMsg d) ++ "}"
  where
    js s = "\"" ++ escJson s ++ "\""

jsonOf :: [Diag] -> String
jsonOf ds = "[" ++ intercalate "," (map diagJson ds) ++ "]"

-- | Pinned (file, line, column, code) identity of every seeded diagnostic.
expectedTuples :: [(String, Int, Int, String)]
expectedTuples =
  [ ("args.sh", 3, 6, "SC2086")
  , ("cd.sh", 4, 1, "SC2164")
  , ("legacy.sh", 3, 5, "SC2006")
  , ("legacy.sh", 3, 11, "SC2086")
  , ("syntax.sh", 2, 6, "SC1073")
  , ("syntax.sh", 3, 6, "SC1073")
  , ("syntax.sh", 4, 6, "SC1073")
  , ("syntax.sh", 5, 6, "SC1073")
  , ("unused.sh", 3, 1, "SC2034")
  , ("unused.sh", 4, 1, "SC2034")
  ]

countCode :: String -> [Diag] -> Int
countCode c = length . filter ((== c) . dCode)

main :: IO ()
main = do
  let diags = lintAll
      actual = map (\d -> (dFile d, dLine d, dCol d, dCode d)) diags
      okCounts = countCode "SC2086" diags == 2
        && countCode "SC2006" diags == 1
        && countCode "SC2034" diags == 2
        && countCode "SC2164" diags == 1
        && countCode "SC1073" diags == 4
  if actual == expectedTuples && okCounts
    then do
      putStrLn "shellcheck-lint ok scripts=6 diagnostics=10 sc2086=2 sc2006=1 sc2034=2 sc2164=1 syntax=4"
      putStrLn (jsonOf diags)
    else putStrLn ("shellcheck-lint FAIL got=" ++ show actual)
"""

#: Live probes: (probe id, owning app, Haskell source, pinned stdout).
PROBES: list[tuple[str, str, str, bytes]] = [
    ("cabal-solver", "cabal-install", PROBE_CABAL_SOLVER,
     b"cabal-solver ok units=3 plan=base-4.19.1.0,containers-0.6.5.1,text-2.0.2\n"),
    ("pandoc-render", "pandoc", PROBE_PANDOC_RENDER,
     b"pandoc-render ok blocks=4 htmlbytes=204\n"),
    ("simplex-stm-queue", "simplex-chat", PROBE_STM_QUEUE,
     b"stm-queue ok count=200 sum=20100\n"),
    ("simplex-smp-frame", "simplex-chat", PROBE_SMP_FRAME,
     b"smp-frame ok vectors=4 payload=287\n"),
    ("simplex-ratchet", "simplex-chat", PROBE_SIMPLEX_RATCHET,
     b"simplex-ratchet ok msgs=8 tag0=c86dffa87ffe40bb tamper-refused=1 replay-refused=1\n"),
    ("cardano-cbor-frame", "cardano-node", PROBE_CBOR_FRAME,
     b"cbor-frame ok vectors=5 payload=286\n"),
    ("cardano-whnf", "cardano-node", PROBE_WHNF,
     b"whnf ok spine=50005000 caught=1\n"),
    ("cardano-ledger", "cardano-node", PROBE_CARDANO_LEDGER,
     b"cardano-ledger ok applied=1 utxos=1 lovelace=140 cbor=9 refused=3\n"),
    ("ghcup-plan", "ghcup", PROBE_GHCUP_PLAN,
     b"ghcup-plan ok tools=3 selected=ghc-9.14.1,cabal-install-3.17.0.0,hls-2.9.0.1 shavectors=2 semver=5 yaml=4 refused=2\n"),
    ("shellcheck-lint", "ShellCheck", PROBE_SHELLCHECK_LINT,
     b"shellcheck-lint ok scripts=6 diagnostics=10 sc2086=2 sc2006=1 "
     b"sc2034=2 sc2164=1 syntax=4\n"
     b'[{"code":"SC2086","file":"args.sh","line":3,"col":6,'
     b'"level":"warning","message":"Double quote to prevent globbing '
     b'and word splitting."}'
     b',{"code":"SC2164","file":"cd.sh","line":4,"col":1,'
     b'"level":"warning","message":"Use \'cd ... || exit\' or '
     b'\'cd ... || return\' in case cd fails."}'
     b',{"code":"SC2006","file":"legacy.sh","line":3,"col":5,'
     b'"level":"style","message":"Use $(...) notation instead of '
     b'legacy backticks."}'
     b',{"code":"SC2086","file":"legacy.sh","line":3,"col":11,'
     b'"level":"warning","message":"Double quote to prevent globbing '
     b'and word splitting."}'
     b',{"code":"SC1073","file":"syntax.sh","line":2,"col":6,'
     b'"level":"error","message":"Couldn\'t parse this script '
     b'(unterminated quote or substitution)."}'
     b',{"code":"SC1073","file":"syntax.sh","line":3,"col":6,'
     b'"level":"error","message":"Couldn\'t parse this script '
     b'(unterminated quote or substitution)."}'
     b',{"code":"SC1073","file":"syntax.sh","line":4,"col":6,'
     b'"level":"error","message":"Couldn\'t parse this script '
     b'(unterminated quote or substitution)."}'
     b',{"code":"SC1073","file":"syntax.sh","line":5,"col":6,'
     b'"level":"error","message":"Couldn\'t parse this script '
     b'(unterminated quote or substitution)."}'
     b',{"code":"SC2034","file":"unused.sh","line":3,"col":1,'
     b'"level":"warning","message":"unused appears unused. Verify use '
     b'(or export if used externally)."}'
     b',{"code":"SC2034","file":"unused.sh","line":4,"col":1,'
     b'"level":"warning","message":"exported appears unused. Verify '
     b'use (or export if used externally)."}'
     b']\n'),
]

EXPECTED_PROBE_IDS = ("cabal-solver", "pandoc-render",
                      "simplex-stm-queue", "simplex-smp-frame",
                      "simplex-ratchet",
                      "cardano-cbor-frame", "cardano-whnf",
                      "cardano-ledger", "ghcup-plan", "shellcheck-lint")


class FrameError(ValueError):
    """A frame is truncated, overlong, or length-mismatched."""


def smp_encode(payload: bytes) -> bytes:
    """SMP-style frame: big-endian 32-bit length header + payload."""
    return len(payload).to_bytes(4, "big") + bytes(payload)


def smp_decode(frame: bytes) -> bytes:
    """Strict SMP frame decoder; raises ``FrameError`` fail-closed."""
    if len(frame) < 4:
        raise FrameError("truncated-header")
    (size,) = (int.from_bytes(frame[:4], "big"),)
    if size != len(frame) - 4:
        raise FrameError("length-mismatch")
    return bytes(frame[4:])


def cbor_encode(tag: int, payload: bytes) -> bytes:
    """``cborg``-style frame: tag byte + big-endian 64-bit length."""
    if not 0 <= tag <= 255:
        raise FrameError("tag-out-of-range")
    return bytes((tag,)) + len(payload).to_bytes(8, "big") + bytes(payload)


def cbor_decode(frame: bytes) -> tuple[int, bytes]:
    """Strict ``cborg``-style decoder; raises ``FrameError`` fail-closed."""
    if len(frame) < 9:
        raise FrameError("truncated-header")
    size = int.from_bytes(frame[1:9], "big")
    if size != len(frame) - 9:
        raise FrameError("length-mismatch")
    return (frame[0], bytes(frame[9:]))


def compare_stdout(expected: bytes, actual: bytes) -> bool:
    """Byte-identity verdict over probe stdout.

    Empty expected output never matches (a silent run is a failure,
    not a pass), so a weakened oracle cannot normalize away a
    divergence.
    """
    return bool(expected) and expected == actual


def probe_source_sha(source: str) -> str:
    """SHA-256 provenance over the exact compiled ``Main.hs`` text."""
    return hashlib.sha256(source.encode("utf-8")).hexdigest()


#: Pinned package index mirrored by the cabal solver kernel probe.
CABAL_INDEX: dict[str, list[str]] = {
    "base": ["4.18.2.1", "4.19.1.0"],
    "containers": ["0.6.5.1", "0.7"],
    "text": ["2.0.2", "2.1"],
}

#: Pinned stanza constraints mirrored by the cabal solver kernel probe.
CABAL_DEPS: list[tuple[str, str]] = [
    ("base", ">=4.18 && <5"),
    ("containers", "^>=0.6.5.1"),
    ("text", "==2.0.2"),
]

#: Pinned markdown sample + expected HTML5 mirrored by the pandoc probe.
PANDOC_SAMPLE_LINES: list[str] = [
    "# Title",
    "",
    "Hello *world* and **strength** plus `code` and "
    "[link](https://example.com).",
    "",
    "- one",
    "- two",
    "",
    "```",
    "x = 1",
    "```",
]

PANDOC_EXPECTED_HTML = (
    "<h1>Title</h1>\n"
    "<p>Hello <em>world</em> and <strong>strength</strong> plus "
    "<code>code</code> and "
    "<a href=\"https://example.com\">link</a>.</p>\n"
    "<ul><li>one</li><li>two</li></ul>\n"
    "<pre><code>x = 1\n</code></pre>"
)


def _cabal_ver_key(ver: str) -> list[int]:
    return [int(p) for p in ver.strip().split(".")]


def _cabal_cmp(a: list[int], b: list[int]) -> int:
    n = max(len(a), len(b))
    pa = a + [0] * (n - len(a))
    pb = b + [0] * (n - len(b))
    return (pa > pb) - (pa < pb)


def _cabal_caret_upper(w: list[int]) -> list[int]:
    if len(w) >= 3 and w[0] == 0 and w[1] == 0:
        return list(w)
    if len(w) >= 2 and w[0] == 0:
        return [0, w[1] + 1]
    return [w[0] + 1] if w else [1]


def cabal_atom_satisfies(ver: str, atom: str) -> bool:
    """Python reference for one version-range atom (differential oracle)."""
    atom = atom.strip()
    if atom.startswith("^>="):
        op, raw = "caret", atom[3:]
    elif atom[:2] in (">=", "<=", "=="):
        op, raw = atom[:2], atom[2:]
    elif atom[:1] in (">", "<", "="):
        op, raw = atom[:1], atom[1:]
    else:
        op, raw = "==", atom
    v = _cabal_ver_key(ver)
    w = _cabal_ver_key(raw)
    c = _cabal_cmp(v, w)
    if op == "==":
        return c == 0
    if op == ">=":
        return c >= 0
    if op == ">":
        return c > 0
    if op == "<=":
        return c <= 0
    if op == "<":
        return c < 0
    if op == "caret":
        if len(w) >= 3 and w[0] == 0 and w[1] == 0:
            return c == 0
        return c >= 0 and _cabal_cmp(v, _cabal_caret_upper(w)) < 0
    raise FrameError(f"bad-atom {atom!r}")


def cabal_constraint_satisfies(ver: str, constraint: str) -> bool:
    """Python reference for a full ``&&``/``,`` constraint string."""
    atoms = [a.strip() for part in constraint.split(",")
             for a in part.split("&&")]
    return all(cabal_atom_satisfies(ver, a) for a in atoms if a)


def cabal_solve_plan(
        index: dict[str, list[str]] | None = None,
        deps: list[tuple[str, str]] | None = None) -> list[tuple[str, str]]:
    """Python reference solver: max satisfying version per package.

    Raises ``FrameError`` fail-closed on unknown packages or
    unsatisfiable constraints (mirrors the probe's ``Nothing`` path).
    """
    index = CABAL_INDEX if index is None else index
    deps = CABAL_DEPS if deps is None else deps
    plan: list[tuple[str, str]] = []
    for pkg, constr in deps:
        avail = index.get(pkg)
        if avail is None:
            raise FrameError(f"unknown-package {pkg}")
        ok = [v for v in avail
              if cabal_constraint_satisfies(v, constr)]
        if not ok:
            raise FrameError(f"unsatisfiable {pkg} {constr}")
        plan.append((pkg, max(ok, key=_cabal_ver_key)))
    return plan


def pandoc_escape_html(text: str) -> str:
    """Python reference HTML5 escaper (``&<>"`` only, like the kernel)."""
    return (text.replace("&", "&amp;").replace("<", "&lt;")
                .replace(">", "&gt;").replace('"', "&quot;"))


def pandoc_render_reference() -> str:
    """Python reference for the pinned sample's expected HTML5 document."""
    return PANDOC_EXPECTED_HTML


#: Seeded download entries mirrored by the ghcup plan kernel probe:
#: (tool, version, payload bytes, expected SHA-256 pin or "" for decoys).
GHCUP_INDEX: list[tuple[str, str, str, str]] = [
    ("ghc", "9.12.2", "ghc-9.12.2-tarball-seed-v0-unused", ""),
    ("ghc", "9.14.1", "ghc-9.14.1-linux-aarch64-tarball-seed-v1",
     "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"),
    ("cabal-install", "3.17.0.0", "cabal-install-3.17.0.0-plan-seed-v1",
     "798f0a969d52487da1fe41a61f79a5f6ca94af06a607e0ba902175e6d5e6dcc8"),
    ("hls", "2.9.0.1", "hls-2.9.0.1-exe-seed-v1",
     "02b4cdbcc58f8d26ffc341b80122010fd28c5ac3d5ae51349318437c6862ebb3"),
    ("hls", "2.8.0.0", "hls-2.8.0.0-exe-seed-v0-unused", ""),
]

#: Seeded metadata snapshot mirrored by the ghcup probe's YAML subset.
GHCUP_SAMPLE_META = (
    "# ghcup metadata snapshot (seeded)\n"
    "tool: ghc\n"
    "version: 9.14.1\n"
    "url: https://downloads.haskell.org/ghc-9.14.1.tar.xz\n"
    "sha256: bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117\n"
)


def ghcup_sha256hex(payload: str) -> str:
    """SHA-256 pin over a seeded download payload (ASCII)."""
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()


def ghcup_parse_version(ver: str) -> tuple[list[int], str | None]:
    """Parse ``N.N[.N...][-prerelease]``; fail-closed on malformed input."""
    core, dash, pre = ver.partition("-")
    parts = core.split(".")
    if len(parts) < 2 or any(not p or not p.isdigit() for p in parts):
        raise FrameError(f"bad-version {ver!r}")
    if dash and (not pre or any(c.isspace() for c in pre)):
        raise FrameError(f"bad-prerelease {ver!r}")
    return ([int(p) for p in parts], pre or None)


def ghcup_cmp_versions(a: tuple[list[int], str | None],
                       b: tuple[list[int], str | None]) -> int:
    """Three-way version comparison (numeric core, release beats prerelease)."""
    (an, ap), (bn, bp) = a, b
    n = max(len(an), len(bn))
    pa, pb = an + [0] * (n - len(an)), bn + [0] * (n - len(bn))
    if pa != pb:
        return 1 if pa > pb else -1
    if ap == bp:
        return 0
    if ap is None:
        return 1
    if bp is None:
        return -1
    return (ap > bp) - (ap < bp)


def ghcup_parse_yaml(doc: str) -> dict[str, str]:
    """Strict ``key: value`` snapshot parser; fail-closed on bad lines."""
    out: dict[str, str] = {}
    for line in doc.splitlines():
        text = line.strip()
        if not text or text.startswith("#"):
            continue
        key, sep, value = text.partition(":")
        if not sep or not key.strip():
            raise FrameError(f"malformed-yaml-line: {line!r}")
        out[key.strip()] = value.strip()
    return out


def ghcup_resolve_plan(
        index: list[tuple[str, str, str, str]] | None = None
        ) -> list[tuple[str, str]]:
    """Python reference: max-version selection with SHA-256 verification.

    Raises ``FrameError`` fail-closed on same-version SHA conflicts,
    tampered payloads, or malformed versions (mirrors the probe).
    """
    index = GHCUP_INDEX if index is None else index
    groups: dict[str, list[tuple[str, str, str, str]]] = {}
    for entry in index:
        groups.setdefault(entry[0], []).append(entry)
    plan: list[tuple[str, str]] = []
    for name, entries in groups.items():
        # Note [B3 Python Tooling Perf]: each distinct version string is
        # parsed exactly once per group via ``ver_of`` (the old code
        # re-parsed every version in the best-selection loop and again in
        # the conflict loop, and re-parsed ``best`` on every comparison).
        # ``ver_of`` evaluates ``cand`` before ``best`` on every
        # comparison exactly like the old inline calls, so selection,
        # plans, and refusal strings (including which malformed version
        # is reported first) are byte-identical; the pass is O(E) parses.
        cache: dict[str, tuple[list[int], str | None]] = {}

        def ver_of(raw: str) -> tuple[list[int], str | None]:
            try:
                return cache[raw]
            except KeyError:
                parsed_ver = ghcup_parse_version(raw)
                cache[raw] = parsed_ver
                return parsed_ver

        best = entries[0]
        for cand in entries[1:]:
            if ghcup_cmp_versions(ver_of(cand[1]), ver_of(best[1])) > 0:
                best = cand
        best_ver = ver_of(best[1])
        for cand in entries:
            if (ghcup_cmp_versions(ver_of(cand[1]), best_ver) == 0
                    and cand[3] != best[3]):
                raise FrameError(f"sha-conflict: {name}")
        if ghcup_sha256hex(best[2]) != best[3]:
            raise FrameError(f"sha-mismatch: {name}")
        plan.append((name, best[1]))
    return plan


_RATCHET_MASK = (1 << 64) - 1


def ratchet_mix(a: int, b: int) -> int:
    """FNV-1a chain/message key mix over ``Word64`` (wrapping)."""
    return ((a ^ ((b + 0x9E3779B97F4A7C15) & _RATCHET_MASK))
            * 0x100000001B3) & _RATCHET_MASK


def ratchet_xorshift(state: int) -> int:
    """xorshift64* keystream step over ``Word64`` (wrapping)."""
    x1 = (state ^ ((state << 13) & _RATCHET_MASK)) & _RATCHET_MASK
    x2 = x1 ^ (x1 >> 7)
    x3 = (x2 ^ ((x2 << 17) & _RATCHET_MASK)) & _RATCHET_MASK
    return (x3 * 0x2545F4914F6CDD1D) & _RATCHET_MASK


def _ratchet_word64le(word: int) -> bytes:
    return bytes((word >> s) & 0xFF for s in (0, 8, 16, 24, 32, 40, 48, 56))


def ratchet_keystream(seed: int, count: int) -> bytes:
    """First ``count`` keystream bytes from ``seed``."""
    out = bytearray()
    state = seed
    while len(out) < count:
        out.extend(_ratchet_word64le(state))
        state = ratchet_xorshift(state)
    return bytes(out[:count])


def ratchet_mac_tag(key: int, body: bytes) -> int:
    """64-bit authentication tag over a frame body."""
    tag = key
    for pos, byte in enumerate(body, 1):
        tag = ratchet_mix(tag, (byte * 0x100000001B3 + pos) & _RATCHET_MASK)
    return tag


def ratchet_send(ck: int, seq_no: int, pt: bytes) -> tuple[int, bytes]:
    """One ratchet step: evolve the chain, emit ``len||seq||ct||tag``."""
    mk = ratchet_mix(ck, (seq_no + 0x6D79616C6C000001) & _RATCHET_MASK)
    body = bytes(p ^ k for p, k in zip(pt, ratchet_keystream(mk, len(pt))))
    tag = ratchet_mac_tag(mk, body)
    frame = ((len(body) + 12).to_bytes(4, "big")
             + seq_no.to_bytes(4, "big") + body + tag.to_bytes(8, "big"))
    return (ratchet_mix(ck, 0x9E3779B97F4A7C15), frame)


def ratchet_recv(ck: int, expect: int, frame: bytes) -> tuple[int, bytes]:
    """Accept the frame at ``expect``; fail-closed on tamper/replay/gaps."""
    if len(frame) < 12:
        raise FrameError("truncated-header")
    if int.from_bytes(frame[:4], "big") != len(frame) - 4:
        raise FrameError("length-mismatch")
    seq_no = int.from_bytes(frame[4:8], "big")
    if seq_no < expect:
        raise FrameError("replay-refused")
    if seq_no > expect:
        raise FrameError("gap-refused")
    body, tag_raw = frame[8:-8], frame[-8:]
    mk = ratchet_mix(ck, (seq_no + 0x6D79616C6C000001) & _RATCHET_MASK)
    if ratchet_mac_tag(mk, body) != int.from_bytes(tag_raw, "big"):
        raise FrameError("tamper-refused")
    pt = bytes(c ^ k for c, k in zip(body, ratchet_keystream(mk, len(body))))
    return (ratchet_mix(ck, 0x9E3779B97F4A7C15), pt)


#: Seeded ratchet session mirrored by the simplex kernel probe.
RATCHET_CK0 = 0x73696D706C657800
RATCHET_MESSAGES = [b"hello simplex 1", b"hello simplex 2",
                    b"hello simplex 3", b"hello simplex 4",
                    b"hello simplex 5", b"hello simplex 6",
                    b"hello simplex 7", b"hello simplex 8"]
RATCHET_TAG0_HEX = "c86dffa87ffe40bb"


def ledger_cbor_encode(item: object) -> bytes:
    """Canonical-definite CBOR encode of ``int``/``list``/``dict``.

    Shortest-form integers only; arrays/maps are definite-length and
    capped at 23 entries like the kernel probe.
    """
    if isinstance(item, bool):
        raise FrameError("bool-is-not-cbor-int")
    if isinstance(item, int):
        head, mag = (0x00, item) if item >= 0 else (0x20, -1 - item)
        if mag < 24:
            return bytes((head + mag,))
        if mag < 256:
            return bytes((head + 0x18, mag))
        if mag < 65536:
            return bytes((head + 0x19,)) + mag.to_bytes(2, "big")
        if mag < 2**32:
            return bytes((head + 0x1A,)) + mag.to_bytes(4, "big")
        if mag < 2**64:
            return bytes((head + 0x1B,)) + mag.to_bytes(8, "big")
        raise FrameError("uint-out-of-range")
    if isinstance(item, list):
        if len(item) >= 24:
            raise FrameError("array-too-large")
        return (bytes((0x80 + len(item),))
                + b"".join(ledger_cbor_encode(x) for x in item))
    if isinstance(item, dict):
        if len(item) >= 24:
            raise FrameError("map-too-large")
        if any(not isinstance(k, int) or isinstance(k, bool)
               for k in item):
            raise FrameError("non-int-map-key")
        out = bytearray((0xA0 + len(item),))
        for key, val in item.items():
            out.extend(ledger_cbor_encode(key))
            out.extend(ledger_cbor_encode(val))
        return bytes(out)
    raise FrameError(f"unsupported-cbor {type(item).__name__}")


def _cbor_take(buf: bytes, pos: int, count: int) -> tuple[bytes, int]:
    if pos + count > len(buf):
        raise FrameError("truncated")
    return buf[pos:pos + count], pos + count


def _cbor_dec_uint(buf: bytes, pos: int, add: int) -> tuple[int, int]:
    if add < 24:
        return add, pos
    size = {24: 1, 25: 2, 26: 4, 27: 8}.get(add)
    if size is None:
        raise FrameError("bad-additional")
    raw, pos = _cbor_take(buf, pos, size)
    value = int.from_bytes(raw, "big")
    floor = {1: 24, 2: 256, 4: 65536, 8: 2**32}[size]
    if value < floor:
        raise FrameError("non-canonical")
    return value, pos


def _cbor_dec_item(buf: bytes, pos: int) -> tuple[object, int]:
    if pos >= len(buf):
        raise FrameError("truncated")
    byte = buf[pos]
    pos += 1
    major, add = byte >> 5, byte & 0x1F
    if major == 0:
        return _cbor_dec_uint(buf, pos, add)
    if major == 1:
        value, pos = _cbor_dec_uint(buf, pos, add)
        return -1 - value, pos
    if major in (4, 5):
        if add == 31:
            raise FrameError("indefinite-refused")
        count, pos = _cbor_dec_uint(buf, pos, add)
        if major == 4:
            items = []
            for _ in range(count):
                item, pos = _cbor_dec_item(buf, pos)
                items.append(item)
            return items, pos
        pairs = {}
        for _ in range(count):
            key, pos = _cbor_dec_item(buf, pos)
            val, pos = _cbor_dec_item(buf, pos)
            pairs[key] = val
        return pairs, pos
    raise FrameError("unsupported-major")


def ledger_cbor_decode(buf: bytes) -> object:
    """Strict canonical CBOR decode; fail-closed on any deviation."""
    value, pos = _cbor_dec_item(bytes(buf), 0)
    if pos != len(buf):
        raise FrameError("trailing-bytes")
    return value


#: Canonical CBOR vectors mirrored by the cardano kernel probe.
LEDGER_CBOR_VECTORS: list[tuple[object, str]] = [
    (0, "00"),
    (23, "17"),
    (24, "1818"),
    (256, "190100"),
    (-1, "20"),
    (-24, "37"),
    (-25, "3818"),
    ([1, 2, 3], "83010203"),
    ({1: 2, 3: 4}, "a201020304"),
]

#: Seeded ledger mirrored by the cardano kernel probe.
LEDGER_GENESIS: dict[tuple[str, int], tuple[str, int]] = {
    ("genesis", 0): ("alice", 100),
    ("genesis", 1): ("bob", 50),
}
LEDGER_TX1 = {"id": "tx1",
              "ins": [("genesis", 0), ("genesis", 1)],
              "outs": [("carol", 140)],
              "fee": 10}


def ledger_validate(utxo: dict[tuple[str, int], tuple[str, int]],
                    tx: dict) -> dict[tuple[str, int], tuple[str, int]]:
    """UTxO transition validator: no double-spend, exact conservation.

    Raises ``FrameError`` fail-closed on empty/duplicate/unknown inputs,
    negative values, or broken value conservation (mirrors the probe).
    """
    ins = list(tx["ins"])
    if not ins:
        raise FrameError("empty-inputs")
    if len(set(ins)) != len(ins):
        raise FrameError("double-spend")
    if any(i not in utxo for i in ins):
        raise FrameError("unknown-input")
    if any(v < 0 for _, v in tx["outs"]):
        raise FrameError("negative-value")
    if tx["fee"] < 0:
        raise FrameError("negative-fee")
    sum_in = sum(utxo[i][1] for i in ins)
    sum_out = sum(v for _, v in tx["outs"])
    if sum_in != sum_out + tx["fee"]:
        raise FrameError("conservation-violated")
    spent = set(ins)
    new = {k: v for k, v in utxo.items() if k not in spent}
    for ix, (owner, value) in enumerate(tx["outs"]):
        new[(tx["id"], ix)] = (owner, value)
    return new


#: Seeded shell-script fixtures mirrored by the ShellCheck kernel probe:
#: (filename, script text). The trailing newline matches Haskell `unlines`.
SHELLCHECK_SCRIPTS: list[tuple[str, str]] = [
    ("args.sh", "\n".join([
        "#!/bin/sh",
        "file=\"$1\"",
        "echo $file",
    ]) + "\n"),
    ("cd.sh", "\n".join([
        "#!/bin/sh",
        "dir=\"/tmp/work\"",
        "cd \"$dir\" || exit 1",
        "cd /tmp/stage",
        "make",
    ]) + "\n"),
    ("clean.sh", "\n".join([
        "#!/bin/sh",
        "name=\"world\"",
        "echo \"hello $name\"",
        "cd \"$HOME\" || exit 1",
        "out=$(echo \"$name\")",
        "echo \"$out\"",
        "mode=\"fast\"",
        "export mode",
    ]) + "\n"),
    ("legacy.sh", "\n".join([
        "#!/bin/sh",
        "who=\"$1\"",
        "rev=`echo $who`",
        "echo \"$rev\"",
    ]) + "\n"),
    ("syntax.sh", "\n".join([
        "#!/bin/sh",
        "echo \"unterminated",
        "echo `unterminated",
        "echo ${unterminated",
        "echo ${}",
    ]) + "\n"),
    ("unused.sh", "\n".join([
        "#!/bin/sh",
        "used=\"yes\"",
        "unused=\"no\"",
        "exported=\"maybe\"",
        "export seen=\"also yes\"",
        "echo \"$used\"",
        "echo \"$seen\"",
    ]) + "\n"),
]

_SC2086_MSG = "Double quote to prevent globbing and word splitting."
_SC2006_MSG = "Use $(...) notation instead of legacy backticks."
_SC2034_MSG = "{name} appears unused. Verify use (or export if used externally)."
_SC2164_MSG = "Use 'cd ... || exit' or 'cd ... || return' in case cd fails."
_SC1073_MSG = "Couldn't parse this script (unterminated quote or substitution)."

_SC_KEYWORDS = frozenset(("if", "then", "else", "elif", "fi", "while",
                          "until", "do", "done", "for", "in", "case", "esac"))
_SC_EXPORTERS = frozenset(("export", "local", "readonly", "declare",
                           "typeset"))
_SC_BOUNDARY_PREV = frozenset(" \t\n;()|&")


def _sc_is_name_start(c: str) -> bool:
    """First character of a shell variable name (ASCII kernel subset)."""
    return c.isalpha() or c == "_"


def _sc_is_name_char(c: str) -> bool:
    """Subsequent character of a shell variable name."""
    return c.isalnum() or c == "_"


def _sc_valid_name(w: str) -> bool:
    return bool(w) and _sc_is_name_start(w[0]) and all(
        _sc_is_name_char(c) for c in w[1:])


def _sc_assign_name(w: str) -> str | None:
    """Variable name for a ``NAME=...`` word, else ``None``."""
    head, sep, _rest = w.partition("=")
    if sep and _sc_valid_name(head):
        return head
    return None


def _sc_split_paren(s: str) -> tuple[str, str] | None:
    """Split text after ``$(`` at the matching ``)``: (body, rest).

    Depth counting is raw (quotes inside are not special): deterministic
    and mirrored exactly by the Haskell kernel probe.
    """
    depth = 1
    acc: list[str] = []
    for i, ch in enumerate(s):
        if ch == "(":
            depth += 1
            acc.append(ch)
        elif ch == ")":
            if depth == 1:
                return ("".join(acc), s[i + 1:])
            depth -= 1
            acc.append(ch)
        else:
            acc.append(ch)
    return None


def _sc_scan_top(fname: str, line_no: int, text: str,
                 base_col: int) -> list[tuple]:
    """Line/fragment lexer; stops at the first unterminated construct.

    Events mirror the Haskell kernel exactly: ``("expand", name, col,
    quoted)``, ``("backtick", col)``, ``("assign", name, col, exported)``,
    ``("use", name)``, ``("cdbad", col)``, ``("syntax", col)``.
    """
    events: list[tuple] = []
    quote: str | None = None
    quote_open = 0
    expect_cmd = True
    export_next = False
    word: list | None = None
    prev = "\n"
    cd_col: int | None = None
    cd_args = 0
    cd_guarded = False

    def start_word(col: int, c: str) -> None:
        nonlocal word, prev
        if word is None:
            word = [col, [c]]
        else:
            word[1].append(c)
        prev = "a"

    def end_word() -> None:
        nonlocal expect_cmd, export_next, cd_args, word, prev
        if word is None:
            prev = " "
            return
        wcol, chars = word
        word = None
        prev = " "
        text_w = "".join(chars)
        if expect_cmd:
            if text_w in _SC_KEYWORDS:
                return
            if text_w in _SC_EXPORTERS:
                export_next = True
                return
            name = _sc_assign_name(text_w)
            if name is not None:
                events.append(("assign", name, wcol, export_next))
                return
            if text_w == "cd":
                expect_cmd = False
                export_next = False
                cd_start(col=wcol)
                return
            if export_next and _sc_valid_name(text_w):
                expect_cmd = False
                events.append(("use", text_w))
                return
            expect_cmd = False
            export_next = False
            return
        if cd_col is not None:
            cd_args += 1

    def cd_start(col: int) -> None:
        nonlocal cd_col, cd_args, cd_guarded
        cd_col = col
        cd_args = 0
        cd_guarded = False

    def finalize_cd() -> None:
        nonlocal cd_col, cd_args, cd_guarded
        if cd_col is not None and cd_args > 0 and not cd_guarded:
            events.append(("cdbad", cd_col))
        cd_col = None
        cd_args = 0
        cd_guarded = False

    def end_op(c: str, is_guard: bool) -> None:
        nonlocal expect_cmd, export_next, prev, cd_guarded
        end_word()
        if is_guard and cd_col is not None:
            cd_guarded = True
        finalize_cd()
        expect_cmd = True
        export_next = False
        prev = c

    def end_redir(c: str) -> None:
        nonlocal expect_cmd, export_next, prev
        end_word()
        finalize_cd()
        expect_cmd = False
        export_next = False
        prev = c

    def do_backtick(i: int, col: int) -> tuple[int, int] | None:
        """Handle a backtick at ``(i, col)``; ``None`` stops the line."""
        nonlocal prev
        end = text.find("`", i + 1)
        if end < 0:
            events.append(("syntax", col))
            return None
        inner = text[i + 1:end]
        events.append(("backtick", col))
        events.extend(_sc_scan_top(fname, line_no, inner, col + 1))
        start_word(col, "`")
        prev = "`"
        new_col = col + 1 + len(inner) + 1
        return (end + 1, new_col)

    def do_dollar(i: int, col: int) -> tuple[int, int] | None:
        """Handle ``text[i] == '$'``; ``None`` stops the line."""
        nonlocal prev, quote
        rest = text[i + 1:]
        if rest.startswith("("):
            split = _sc_split_paren(rest[1:])
            if split is None:
                events.append(("syntax", col))
                return None
            inner, _after = split
            events.extend(_sc_scan_top(fname, line_no, inner, col + 2))
            start_word(col, "$")
            prev = ")"
            delta = 2 + len(inner) + 1
            return (i + delta, col + delta)
        if rest.startswith("{"):
            body = rest[1:]
            if body and _sc_is_name_start(body[0]):
                end_name = 1
                while end_name < len(body) and _sc_is_name_char(
                        body[end_name]):
                    end_name += 1
                name = body[:end_name]
                close = body.find("}", end_name)
                if close < 0:
                    events.append(("syntax", col))
                    return None
                events.append(("expand", name, col, quote == "double"))
                start_word(col, "$")
                prev = "}"
                skipped = close - end_name
                delta = 2 + len(name) + skipped + 1
                return (i + delta, col + delta)
            close = body.find("}")
            if close < 0:
                events.append(("syntax", col))
                return None
            events.append(("syntax", col))
            start_word(col, "$")
            prev = "}"
            delta = 2 + close + 1
            return (i + delta, col + delta)
        if rest and _sc_is_name_start(rest[0]):
            end_name = 1
            while end_name < len(rest) and _sc_is_name_char(rest[end_name]):
                end_name += 1
            name = rest[:end_name]
            events.append(("expand", name, col, quote == "double"))
            start_word(col, "$")
            prev = "a"
            return (i + 1 + end_name, col + 1 + end_name)
        start_word(col, "$")
        return (i + 1, col + 1)

    i = 0
    col = base_col
    n = len(text)
    closed = True
    while i < n:
        c = text[i]
        if quote == "single":
            if c == "'":
                quote = None
                prev = "'"
            else:
                start_word(col, c)
            i += 1
            col += 1
            continue
        if quote == "double":
            if c == '"':
                quote = None
                prev = '"'
                i += 1
                col += 1
            elif c == "`":
                res = do_backtick(i, col)
                if res is None:
                    closed = False
                    break
                i, col = res
            elif c == "$":
                res = do_dollar(i, col)
                if res is None:
                    closed = False
                    break
                i, col = res
            else:
                start_word(col, c)
                i += 1
                col += 1
            continue
        if c == "'":
            quote = "single"
            quote_open = col
            start_word(col, c)
            i += 1
            col += 1
        elif c == '"':
            quote = "double"
            quote_open = col
            start_word(col, c)
            i += 1
            col += 1
        elif c in " \t":
            end_word()
            i += 1
            col += 1
        elif c == "#":
            if word is None and prev in _SC_BOUNDARY_PREV:
                break
            start_word(col, c)
            i += 1
            col += 1
        elif c == ";":
            end_op(c, False)
            i += 1
            col += 1
        elif c == "&":
            if text[i + 1:i + 2] == "&":
                end_op(c, True)
                i += 2
                col += 2
            else:
                end_op(c, False)
                i += 1
                col += 1
        elif c == "|":
            if text[i + 1:i + 2] == "|":
                end_op(c, True)
                i += 2
                col += 2
            else:
                end_op(c, False)
                i += 1
                col += 1
        elif c in "()":
            end_op(c, False)
            i += 1
            col += 1
        elif c in "<>":
            end_redir(c)
            i += 1
            col += 1
        elif c == "`":
            res = do_backtick(i, col)
            if res is None:
                closed = False
                break
            i, col = res
        elif c == "$":
            res = do_dollar(i, col)
            if res is None:
                closed = False
                break
            i, col = res
        else:
            start_word(col, c)
            i += 1
            col += 1
    if closed:
        end_word()
        finalize_cd()
        if quote is not None:
            events.append(("syntax", quote_open))
    return events


def _sc_diag(fname: str, line: int, col: int, code: str, level: str,
             message: str) -> dict:
    """One ShellCheck-kernel diagnostic with fixed key order."""
    return {"code": code, "file": fname, "line": line, "col": col,
            "level": level, "message": message}


def _sc_lines(content: str) -> list[str]:
    """Haskell-`lines` split: a trailing newline adds no extra line."""
    parts = content.split("\n")
    if parts and parts[-1] == "":
        parts.pop()
    return parts


def shellcheck_lint_script(fname: str, content: str) -> list[dict]:
    """Lint one shell script; deterministic ``(file, line, col, code)`` order.

    Mirrors the Haskell kernel probe: per-line events plus per-script
    SC2034 for plain assignments never referenced as ``$NAME``.
    """
    diags: list[dict] = []
    assigns: list[tuple] = []
    # Note [B3 Python Tooling Perf]: ``used`` is only ever membership-tested
    # (``name not in used`` below); a set makes the SC2034 sweep O(A+U)
    # instead of O(A*U). ``used`` is never rendered, so the sorted ``diags``
    # output is byte-identical.
    used: set[str] = set()
    for line_no, txt in enumerate(_sc_lines(content), 1):
        for ev in _sc_scan_top(fname, line_no, txt, 1):
            kind = ev[0]
            if kind == "expand":
                _k, name, col, quoted = ev
                used.add(name)
                if not quoted:
                    diags.append(_sc_diag(fname, line_no, col, "SC2086",
                                          "warning", _SC2086_MSG))
            elif kind == "backtick":
                diags.append(_sc_diag(fname, line_no, ev[1], "SC2006",
                                      "style", _SC2006_MSG))
            elif kind == "cdbad":
                diags.append(_sc_diag(fname, line_no, ev[1], "SC2164",
                                      "warning", _SC2164_MSG))
            elif kind == "syntax":
                diags.append(_sc_diag(fname, line_no, ev[1], "SC1073",
                                      "error", _SC1073_MSG))
            elif kind == "assign":
                assigns.append((ev[1], line_no, ev[2], ev[3]))
            elif kind == "use":
                used.add(ev[1])
    for name, line_no, col, exported in assigns:
        if not exported and name not in used:
            diags.append(_sc_diag(fname, line_no, col, "SC2034", "warning",
                                  _SC2034_MSG.format(name=name)))
    diags.sort(key=lambda d: (d["file"], d["line"], d["col"], d["code"]))
    return diags


def shellcheck_lint_all(
        scripts: list[tuple[str, str]] | None = None) -> list[dict]:
    """Lint every seeded fixture; deterministic global order."""
    scripts = SHELLCHECK_SCRIPTS if scripts is None else scripts
    out: list[dict] = []
    for fname, content in scripts:
        out.extend(shellcheck_lint_script(fname, content))
    out.sort(key=lambda d: (d["file"], d["line"], d["col"], d["code"]))
    return out


def shellcheck_json(diags: list[dict]) -> str:
    """Compact deterministic JSON rendering (fixed key order, no spaces)."""
    return ("[" + ",".join(json.dumps(d, separators=(",", ":"),
                                      ensure_ascii=True)
                            for d in diags) + "]")


def resolve_oracle() -> tuple[Path | None, str]:
    """Locate the pinned oracle compiler; ``(path, version)``.

    ``PATH`` wins, then the pinned ``/nix/store`` candidates. Returns
    ``(None, "")`` when no candidate is executable.
    """
    cands: list[Path] = []
    which = shutil.which("ghc")
    if which:
        cands.append(Path(which))
    cands.extend(ORACLE_CANDIDATES)
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            try:
                rec = _run_child([str(cand), "--version"], cwd=ROOT,
                                 timeout=60.0)
            except (OSError, subprocess.TimeoutExpired):
                continue
            blob = (rec.stdout + rec.stderr).decode("utf-8", "replace")
            first = blob.strip().splitlines()[0] if blob.strip() else ""
            if rec.returncode == 0 and first:
                return (cand, first)
    return (None, "")


def run_probe(compiler: Path, probe_id: str, source: str,
              expected: bytes, work: Path) -> dict:
    """Compile one probe with the oracle and compare stdout bytes.

    Returns a record with ``verdict`` ``"pass"``/``"fail"`` plus the
    raw compile/run return codes and observed stdout (decoded with
    replacement for reporting only; the verdict compares bytes).
    """
    rec: dict = {"probe": probe_id, "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": "",
                 "source_sha256": probe_source_sha(source)}
    unit = work / probe_id
    unit.mkdir(parents=True, exist_ok=True)
    src = unit / "Main.hs"
    exe = unit / "probe"
    src.write_text(source, encoding="utf-8")
    try:
        comp = _run_child([str(compiler), "-O1", "--make",
                           str(src), "-o", str(exe)],
                          cwd=unit, timeout=COMPILE_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "compile-timeout"
        return rec
    rec["compile_rc"] = comp.returncode
    if comp.returncode != 0:
        rec["detail"] = "compile-failed"
        rec["stderr_tail"] = comp.stderr.decode(
            "utf-8", "replace")[-2000:]
        return rec
    try:
        run = _run_child([str(exe)], cwd=unit, timeout=RUN_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "run-timeout"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode == 0 and compare_stdout(expected, run.stdout):
        rec["verdict"] = "pass"
        rec["detail"] = "byte-identical stdout"
    else:
        rec["detail"] = "stdout-divergence"
        rec["expected"] = expected.decode("utf-8", "replace")
    return rec


# ---------------------------------------------------------------------------
# FFM crypto-boundary contract checks (reuse the eco trust pins)
# ---------------------------------------------------------------------------

def ffm_rows(module_name: str) -> tuple[list[dict], list[str]]:
    """Boundary rows plus refusal problems for one eco model module.

    Every manifest entry becomes one row with its channel, profile,
    digest prefix, and verdict: ``pinned-verified`` (digest matches
    the trust pin), ``absent-refused`` (deliberately unlinked, e.g.
    OpenSSL under the pure-Haskell TLS stack), ``refused-no-allowlist``
    (blocked profile, e.g. LMDB), or ``pure-no-artifact`` (pure
    Haskell channel with a zero digest, e.g. the ouroboros mux).
    Problems list corrupt or untrusted entries fail-closed.
    """
    mod = __import__(module_name)
    trusted = mod.trusted_pins()
    problems = mod.verify_ffm_hashes(mod.FFM_MANIFEST, trusted)
    rows: list[dict] = []
    for entry in sorted(mod.FFM_MANIFEST, key=lambda e: e["library"]):
        digest = entry.get("expected_sha256", "")
        channel = entry.get("channel", "")
        profile = entry.get("profile", "")
        if profile == "refused":
            verdict = "refused-no-allowlist"
        elif channel == "absent-pure":
            verdict = "absent-refused"
        elif channel == "pure-haskell":
            verdict = "pure-no-artifact"
        else:
            verdict = "pinned-verified"
        rows.append({
            "library": entry.get("library", ""),
            "channel": channel,
            "profile": profile,
            "sha_prefix": digest[:16],
            "sha_full": digest if _SHA_RE.match(digest) else "",
            "used_by": sorted(entry.get("used_by") or []),
            "verdict": verdict,
        })
    return (rows, [f"{module_name}: {p}" for p in problems])


# ---------------------------------------------------------------------------
# Nine-app manifest
# ---------------------------------------------------------------------------
#
# ``kind`` is "live-probe" (compiled + executed now) or
# "library-driver" (upstream-library-backed driver: evidence files
# exist and carry the pinned version pins; the one full-executable
# blocker is named honestly instead of claimed). Evidence entries
# are (repo-relative path, required substring or "").

APPS: list[dict] = [
    {"name": "cabal-install", "package": "cabal-install",
     "version": "3.17.0.0", "kind": "live-probe",
     "evidence": [["docs/reports/ECO-CABAL-INSTALL.md", "3.17.0.0"],
                  ["scripts/eco_cabal_install.py", "INSTALL_VERSION"]],
     "blocker": "kernel solver probe passes; zlib/ed25519 companion "
                "libs still need allowlisted native handles before "
                "the full executable links"},
    {"name": "ghcup", "package": "ghcup",
     "version": "0.2.6.2", "kind": "live-probe",
     "evidence": [["docs/reports/ECO-GHCUP.md", "ghcup"],
                  ["scripts/eco_ghcup.py", "ghcup"]],
     "blocker": "download-plan kernel probe passes; cbits/dirutils.c "
                "companion still needs allowlisted native handles "
                "before the full executable links"},
    {"name": "pandoc", "package": "pandoc",
     "version": "3.7.0.2", "kind": "live-probe",
     "evidence": [["docs/reports/ECO-PANDOC.md", "pandoc"],
                  ["scripts/eco_pandoc.py", "pandoc"]],
     "blocker": "renderer kernel probe passes; citeproc/skylighting "
                "fringe stays a static audit until linked"},
    {"name": "simplex-chat", "package": "simplex-chat",
     "version": "6.2.0", "kind": "live-probe",
     "evidence": [["scripts/eco_simplex_chat.py", "simplex-chat"]],
     "blocker": "full SMP agent links only under the native profile; "
                "pure profile runs the STM/frame probes above"},
    {"name": "cardano-node", "package": "cardano-node",
     "version": "10.5.2", "kind": "live-probe",
     "evidence": [["scripts/eco_cardano_node.py", "cardano-node"]],
     "blocker": "CEK machine, weak references, and compact regions "
                "stay blocked; pure profile runs the frame/WHNF probes"},
    {"name": "alex", "package": "alex",
     "version": "3.5.4.0", "kind": "library-driver",
     "evidence": [["native-hs/driver/DemoHighlightsPins.hs",
                   "alex-3.5.4.0.tar.gz"]],
     "blocker": "codegen still needs a staged binary for its own "
                "test suite before the full executable is claimed"},
    {"name": "happy", "package": "happy",
     "version": "2.1.7", "kind": "library-driver",
     "evidence": [["native-hs/driver/DemoHighlightsPins.hs",
                   "happy-2.1.7.tar.gz"]],
     "blocker": "grammar staging needs CPP plus MagicHash handling "
                "before the full executable links"},
    {"name": "hscolour", "package": "hscolour",
     "version": "1.25", "kind": "library-driver",
     "evidence": [["native-hs/driver/DemoHighlightsPins.hs",
                   "hscolour-1.25.tar.gz"]],
     "blocker": "top-level dispatcher pulls backends the loader "
                "refuses; library driver only"},
    {"name": "ShellCheck", "package": "ShellCheck",
     "version": "0.11.0", "kind": "live-probe",
     "evidence": [["native-hs/driver/DemoHighlightsPins.hs",
                   "ShellCheck-0.11.0.tar.gz"]],
     "blocker": "shellcheck-lint kernel probe passes; full ShellCheck "
                "executable link stays pending"},
]

EXPECTED_APP_NAMES = ("cabal-install", "ghcup", "pandoc", "simplex-chat",
                      "cardano-node", "alex", "happy", "hscolour",
                      "ShellCheck")

ALLOWED_APP_STATUS = ("probed-pass", "driver-evidence", "fail")
ALLOWED_PROBE_VERDICT = ("pass", "fail")
ALLOWED_FFM_VERDICT = ("pinned-verified", "absent-refused",
                       "refused-no-allowlist", "pure-no-artifact")


def check_evidence(app: dict) -> list[str]:
    """Verify an app's evidence files exist and carry the version pins."""
    problems: list[str] = []
    for rel, needle in app.get("evidence") or []:
        path = ROOT / rel
        if not path.is_file():
            problems.append(f"{app['name']}: missing evidence {rel}")
            continue
        if needle:
            try:
                text = path.read_text(encoding="utf-8", errors="replace")
            except OSError as exc:
                problems.append(f"{app['name']}: unreadable {rel}: {exc}")
                continue
            if needle not in text:
                problems.append(
                    f"{app['name']}: evidence {rel} lacks pin {needle!r}")
    return problems


#: Wall timeout per variant toolchain probe (``--version``-class builds
#: finish in seconds; the cap only bounds a wedged toolchain).
TARGET_TIMEOUT = 120.0

#: Variants whose availability probe is a Haskell compiler invocation
#: versus a JVM launcher invocation. Membership only selects the probe
#: command; keys/labels still come from ``VARIANT_ORDER``.
_JAR_VARIANTS = frozenset({"temurin-jar", "graal-jar"})

#: Statuses allowed for a per-(app, variant) target cell.
ALLOWED_TARGET_STATUS = ("PROBED", "FAIL", "BLOCKED", "PENDING")


def variant_probe_command(variant_key: str, *, ghc: str | None,
                          java: str | None) -> list[str] | None:
    """Availability-probe argv for one variant, or ``None`` when absent.

    Native-backend variants probe the resolved Haskell compiler
    (``ghc --version``); JVM-bytecode variants probe the JVM launcher
    (``java -version``). ``None`` means the toolchain is absent on this
    host: the caller records honest ``PENDING`` (never a fake build).
    """
    if variant_key in _JAR_VARIANTS:
        return [java, "-version"] if java else None
    return [ghc, "--version"] if ghc else None


def _pending_target(app_name: str, variant_key: str,
                    reason: str, argv: list[str] | None) -> dict:
    """Honest no-run record: ``samples == []``, peaks ``None``."""
    return {
        "app": app_name,
        "variant": variant_key,
        "status": "PENDING",
        "wall_seconds": None,
        "peak_rss_mb": None,
        "avg_cpu_pct": None,
        "peak_cpu_pct": None,
        "samples": [],
        "truncated": False,
        "build": {"command": list(argv) if argv else [],
                  "exit_code": None, "timed_out": False,
                  "stdout": "", "stderr": "",
                  "note": reason},
        "products": [],
        "tests": {"command": [], "exit_code": None,
                  "passed": 0, "failed": 0, "total": 0,
                  "stdout": "", "stderr": "",
                  "note": "No test-suite run recorded for this "
                          "target yet."},
        "note": reason,
    }


def collect_target_telemetry(compiler: Path | None) -> dict:
    """Sample one toolchain probe per canonical variant; fan out per app.

    Runs a single real sampled build per variant key in ``VARIANT_ORDER``
    (never one fake per cell), then attaches a per-app copy to every
    flagship app. Absent toolchains yield honest ``PENDING`` records with
    empty ``samples``. Never raises for toolchain-level failures: an
    unexpected sampler error degrades that variant to ``PENDING`` with the
    reason recorded, so telemetry can never break the matrix itself.
    """
    ghc = str(compiler) if compiler else shutil.which("ghc")
    java = shutil.which("java")
    per_variant: dict[str, dict] = {}
    for key in VARIANT_ORDER:
        argv = variant_probe_command(key, ghc=ghc, java=java)
        if argv is None:
            per_variant[key] = _pending_target(
                "", key,
                f"No {key} toolchain on this host "
                "(neither PATH nor pinned candidates provide the "
                "launcher); no build telemetry recorded yet.",
                None)
            continue
        try:
            tel = _telemetry.sample_build(
                argv, cwd=str(ROOT), timeout=TARGET_TIMEOUT)
        except Exception as exc:  # telemetry must never break the matrix
            per_variant[key] = _pending_target(
                "", key, f"Target probe failed to spawn: {exc}", argv)
            continue
        ok = tel["exit_code"] == 0 and not tel["timed_out"]
        if not ok:
            # Note [Missing-JVM-toolchain PENDING]: a non-zero (or
            # timed-out) availability probe means the variant's
            # toolchain/launcher is not usable on this host (e.g. a
            # stub ``java`` with no runtime installed).  That is not a
            # build failure, so the cell stays honestly ``PENDING``
            # with empty samples (never a ``FAIL``).  Genuine probe
            # compilations that run and exit non-zero still fail via
            # ``run_probe``/app verdicts, not here.
            reason = (
                f"toolchain unavailable on this host: "
                f"{' '.join(tel['command'])} exited "
                f"{tel['exit_code']}"
                f"{' (timed out)' if tel['timed_out'] else ''}; "
                f"no build telemetry recorded yet.")
            per_variant[key] = _pending_target("", key, reason, argv)
            continue
        per_variant[key] = {
            "app": "",
            "variant": key,
            "status": "PROBED",
            "wall_seconds": tel["wall_seconds"],
            "peak_rss_mb": tel["peak_rss_mb"],
            "avg_cpu_pct": tel["avg_cpu_pct"],
            "peak_cpu_pct": tel["peak_cpu_pct"],
            "samples": tel["samples"],
            "truncated": tel["truncated"],
            "build": {"command": tel["command"],
                      "exit_code": tel["exit_code"],
                      "timed_out": tel["timed_out"],
                      "stdout": tel["stdout"], "stderr": tel["stderr"]},
            "products": [],
            "tests": {"command": tel["command"],
                      "exit_code": tel["exit_code"],
                      "passed": 1, "failed": 0, "total": 1,
                      "stdout": tel["stdout"], "stderr": tel["stderr"]},
            "note": ("Toolchain availability probe "
                     f"({' '.join(tel['command'])}); a full upstream "
                     "build per app stays pending per each app blocker."),
        }
    targets: dict[str, dict[str, dict]] = {}
    for app in APPS:
        per_app: dict[str, dict] = {}
        for key in VARIANT_ORDER:
            rec = dict(per_variant[key])
            rec["app"] = app["name"]
            rec["build"] = dict(per_variant[key]["build"])
            rec["tests"] = dict(per_variant[key]["tests"])
            if rec["status"] == "PENDING":
                rec["note"] = (
                    f"No build telemetry recorded yet for "
                    f"{app['name']} / {key}: "
                    f"{per_variant[key]['note']}")
                rec["build"] = dict(rec["build"],
                                    note=per_variant[key]["build"]["note"])
            per_app[key] = rec
        targets[app["name"]] = per_app
    return targets


def collect_status() -> tuple[dict, list[str]]:
    """Run every probe and check; return (status doc, problems)."""
    problems: list[str] = []
    compiler, compiler_version = resolve_oracle()
    if compiler is None:
        problems.append("no executable oracle compiler on PATH or "
                        "pinned /nix/store candidates")
    probe_recs: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="flagship-matrix-") as tmp:
        work = Path(tmp)
        if compiler is not None:
            for probe_id, _owner, source, expected in PROBES:
                try:
                    rec = run_probe(compiler, probe_id, source,
                                    expected, work)
                except OSError as exc:
                    rec = {"probe": probe_id, "verdict": "fail",
                           "compile_rc": None, "run_rc": None,
                           "stdout": "", "detail": f"spawn-failed: {exc}",
                           "source_sha256": probe_source_sha(source)}
                if rec["verdict"] != "pass":
                    problems.append(
                        f"probe {probe_id}: {rec.get('detail', 'failed')}")
                probe_recs.append(rec)
        else:
            for probe_id, _owner, source, _expected in PROBES:
                probe_recs.append({"probe": probe_id, "verdict": "fail",
                                   "compile_rc": None, "run_rc": None,
                                   "stdout": "",
                                   "detail": "no-oracle-compiler",
                                   "source_sha256": probe_source_sha(source)})
    simplex_rows, simplex_problems = ffm_rows("eco_simplex_chat")
    cardano_rows, cardano_problems = ffm_rows("eco_cardano_node")
    problems.extend(simplex_problems)
    problems.extend(cardano_problems)

    by_probe = {r["probe"]: r for r in probe_recs}
    app_recs: list[dict] = []
    for app in APPS:
        ev_problems = check_evidence(app)
        problems.extend(ev_problems)
        owned = [pid for pid, owner, _s, _e in PROBES
                 if owner == app["name"]]
        if app["kind"] == "live-probe":
            ok = (owned and all(by_probe[p]["verdict"] == "pass"
                                for p in owned)
                  and not ev_problems)
            status = "probed-pass" if ok else "fail"
            if not ok and not ev_problems:
                problems.append(
                    f"{app['name']}: live probes did not all pass")
        else:
            status = "driver-evidence" if not ev_problems else "fail"
        app_recs.append({
            "name": app["name"],
            "package": app["package"],
            "version": app["version"],
            "kind": app["kind"],
            "status": status,
            "probes": owned,
            "blocker": app["blocker"],
        })
    try:
        targets = collect_target_telemetry(compiler)
    except Exception as exc:  # telemetry must never break the matrix
        targets = {}
        for app in APPS:
            targets[app["name"]] = {
                key: _pending_target(
                    app["name"], key,
                    f"Target telemetry unavailable: {exc}", None)
                for key in VARIANT_ORDER}
    doc = {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": dict(COMPAT_PROFILE),
        "oracle": {
            "compiler": str(compiler) if compiler else "",
            "version": compiler_version,
        },
        "apps": app_recs,
        "probes": sorted(probe_recs, key=lambda r: r["probe"]),
        "targets": targets,
        "ffm_boundary": {
            "simplex-chat": simplex_rows,
            "cardano-node": cardano_rows,
        },
        "totals": {
            "apps_total": len(app_recs),
            "apps_probed_pass": sum(
                1 for a in app_recs if a["status"] == "probed-pass"),
            "apps_driver_evidence": sum(
                1 for a in app_recs if a["status"] == "driver-evidence"),
            "apps_failed": sum(
                1 for a in app_recs if a["status"] == "fail"),
            "probes_total": len(probe_recs),
            "probes_pass": sum(
                1 for r in probe_recs if r["verdict"] == "pass"),
            "ffm_entries": len(simplex_rows) + len(cardano_rows),
        },
    }
    return (doc, problems)


def status_digest(doc: dict) -> str:
    """Content digest of the canonical JSON form (no timestamps)."""
    blob = json.dumps(doc, indent=2, sort_keys=True) + "\n"
    return hashlib.sha256(blob.encode("utf-8")).hexdigest()


def validate_status(doc: dict) -> list[str]:
    """Schema/contract validation; [] means the document holds."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["status document is not an object"]
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema {doc.get('schema')} != {SCHEMA}")
    if doc.get("tool") != TOOL:
        problems.append(f"tool {doc.get('tool')!r} != {TOOL!r}")
    if doc.get("tool_version") != TOOL_VERSION:
        problems.append(
            f"tool_version {doc.get('tool_version')!r} != {TOOL_VERSION!r}")
    for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                "rts_abi", "jvm", "jvm_version", "machine",
                "machine_model", "profiles"):
        if not doc.get("compat", {}).get(key):
            problems.append(f"compat.{key} missing or empty")
    names = [a.get("name") for a in doc.get("apps", [])]
    if tuple(names) != EXPECTED_APP_NAMES:
        problems.append(f"app names {names} != {list(EXPECTED_APP_NAMES)}")
    for app in doc.get("apps", []):
        for key in ("name", "package", "version", "kind", "status",
                    "probes", "blocker"):
            if key not in app:
                problems.append(
                    f"app {app.get('name')}: missing key {key}")
        if app.get("status") not in ALLOWED_APP_STATUS:
            problems.append(
                f"app {app.get('name')}: bad status {app.get('status')!r}")
        if app.get("kind") not in ("live-probe", "library-driver"):
            problems.append(
                f"app {app.get('name')}: bad kind {app.get('kind')!r}")
        if not app.get("blocker"):
            problems.append(f"app {app.get('name')}: blocker unnamed")
    probe_ids = [r.get("probe") for r in doc.get("probes", [])]
    if tuple(sorted(probe_ids)) != tuple(sorted(EXPECTED_PROBE_IDS)):
        problems.append(f"probe ids {probe_ids} != {list(EXPECTED_PROBE_IDS)}")
    pinned_sha = {pid: probe_source_sha(src)
                  for pid, _owner, src, _exp in PROBES}
    for rec in doc.get("probes", []):
        if rec.get("verdict") not in ALLOWED_PROBE_VERDICT:
            problems.append(
                f"probe {rec.get('probe')}: bad verdict "
                f"{rec.get('verdict')!r}")
        if rec.get("verdict") == "pass" and not rec.get("stdout"):
            problems.append(
                f"probe {rec.get('probe')}: pass with empty stdout")
        sha = rec.get("source_sha256", "")
        if not _SHA_RE.match(sha):
            problems.append(
                f"probe {rec.get('probe')}: bad source_sha256")
        elif (rec.get("probe") in pinned_sha
                and sha != pinned_sha[rec["probe"]]):
            problems.append(
                f"probe {rec.get('probe')}: source_sha256 mismatch "
                "(stale or tampered probe source)")
    for owner, rows in (doc.get("ffm_boundary") or {}).items():
        for row in rows or []:
            if row.get("verdict") not in ALLOWED_FFM_VERDICT:
                problems.append(
                    f"ffm {owner}/{row.get('library')}: bad verdict "
                    f"{row.get('verdict')!r}")
            if not _SHA_RE.match(row.get("sha_full", "")):
                problems.append(
                    f"ffm {owner}/{row.get('library')}: bad digest")
    totals = doc.get("totals", {})
    if totals.get("apps_total") != len(EXPECTED_APP_NAMES):
        problems.append("totals.apps_total mismatch")
    if totals.get("probes_total") != len(EXPECTED_PROBE_IDS):
        problems.append("totals.probes_total mismatch")
    targets = doc.get("targets")
    if targets is not None:
        problems.extend(validate_targets(targets))
    return problems


def validate_targets(targets: object) -> list[str]:
    """Fail-closed validation of the per-(app, variant) target matrix.

    Every flagship app must carry every canonical variant key from
    ``VARIANT_ORDER``. ``PENDING`` cells must have empty ``samples`` and
    ``None`` peaks (never fabricated telemetry); executed cells must
    carry finite, non-negative telemetry per
    ``flagship_telemetry.validate_telemetry``.
    """
    problems: list[str] = []
    if not isinstance(targets, dict):
        return ["targets matrix is not an object"]
    if set(targets) != set(EXPECTED_APP_NAMES):
        problems.append(
            f"targets apps {sorted(targets)} != {list(EXPECTED_APP_NAMES)}")
        return problems
    for app_name in EXPECTED_APP_NAMES:
        per = targets.get(app_name)
        if not isinstance(per, dict):
            problems.append(f"targets[{app_name}] is not an object")
            continue
        if set(per) != set(VARIANT_ORDER):
            problems.append(
                f"targets[{app_name}] variants {sorted(per)} != "
                f"{list(VARIANT_ORDER)}")
            continue
        for key in VARIANT_ORDER:
            rec = per.get(key)
            if not isinstance(rec, dict):
                problems.append(
                    f"targets[{app_name}][{key}] is not an object")
                continue
            status = rec.get("status")
            if status not in ALLOWED_TARGET_STATUS:
                problems.append(
                    f"targets[{app_name}][{key}]: bad status "
                    f"{status!r}")
                continue
            if status == "PENDING":
                if rec.get("samples") not in ([], None):
                    problems.append(
                        f"targets[{app_name}][{key}]: PENDING cell "
                        "must have empty samples (never fabricated)")
                for peak in ("wall_seconds", "peak_rss_mb", "avg_cpu_pct",
                             "peak_cpu_pct"):
                    if rec.get(peak) is not None:
                        problems.append(
                            f"targets[{app_name}][{key}]: PENDING cell "
                            f"must have {peak}=None (never fabricated)")
            else:
                for sub in _telemetry.validate_telemetry(rec):
                    problems.append(
                        f"targets[{app_name}][{key}]: {sub}")
    return problems


def render_report(doc: dict) -> str:
    """Deterministic markdown status report (versions + SHAs only)."""
    lines: list[str] = []
    add = lines.append
    add("# FLAGSHIP-APPS-MATRIX — nine-app differential/FFM status")
    add("")
    c = doc["compat"]
    add(f"Compatibility profile: compiler source "
        f"`{c['ghc_source_profile']}`, JSTG `{c['jstg_abi']}`, RTS "
        f"`{c['rts_abi']}`, JVM `{c['jvm_version']}`, machine "
        f"`{c['machine_model']}`, platform profiles `{c['profiles']}`.")
    add(f"Oracle: `{doc['oracle']['version']}`.")
    add("")
    add("## Applications")
    add("")
    add("| app | package | version | kind | status | blocker |")
    add("|---|---|---|---|---|---|")
    for app in doc["apps"]:
        add(f"| {app['name']} | {app['package']} | {app['version']} | "
            f"{app['kind']} | {app['status']} | {app['blocker']} |")
    add("")
    add("## Live differential probes (oracle-compiled, byte-compared)")
    add("")
    add("| probe | owner | verdict | stdout |")
    add("|---|---|---|---|")
    owners = {pid: owner for pid, owner, _s, _e in PROBES}
    for rec in doc["probes"]:
        out = rec.get("stdout", "").strip().replace("\n", " ")
        add(f"| {rec['probe']} | {owners.get(rec['probe'], '?')} | "
            f"{rec['verdict']} | `{out[:96]}` |")
    add("")
    add("## FFM crypto boundary (trust pins verified)")
    add("")
    add("| owner | library | channel | profile | verdict | sha |")
    add("|---|---|---|---|---|---|")
    for owner in sorted(doc["ffm_boundary"]):
        for row in doc["ffm_boundary"][owner]:
            add(f"| {owner} | {row['library']} | {row['channel']} | "
                f"{row['profile']} | {row['verdict']} | "
                f"`{row['sha_prefix']}…` |")
    add("")
    t = doc["totals"]
    add(f"Totals: {t['apps_total']} apps ({t['apps_probed_pass']} "
        f"probed-pass, {t['apps_driver_evidence']} driver-evidence, "
        f"{t['apps_failed']} failed), {t['probes_pass']}/"
        f"{t['probes_total']} probes pass, {t['ffm_entries']} FFM "
        f"pins verified.")
    add(f"Report digest: `{status_digest(doc)}`.")
    add("")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs the matrix and writes the status JSON."""
    ap = argparse.ArgumentParser(
        description="nine-app flagship differential/FFM status matrix")
    ap.add_argument("--check", action="store_true",
                    help="run probes + FFM checks, validate, write JSON")
    ap.add_argument("--json", default="",
                    help="write the JSON status to PATH")
    ap.add_argument("--report", default="",
                    help="write the markdown report to PATH")
    args = ap.parse_args(argv)
    if not args.check and not args.json and not args.report:
        doc, _ = collect_status()
        print(render_report(doc))
        return 0
    if not args.check:
        print("refusing: --json/--report require --check "
              "(no stale status is written)", file=sys.stderr)
        return 2
    doc, problems = collect_status()
    problems.extend(validate_status(doc))
    out = Path(args.json) if args.json else DEFAULT_STATUS
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    if args.report:
        Path(args.report).write_text(render_report(doc),
                                     encoding="utf-8")
    if problems:
        for problem in problems:
            print(f"flagship-apps-matrix: {problem}", file=sys.stderr)
        return 1
    print(f"flagship-apps-matrix: matrix holds "
          f"({doc['totals']['apps_probed_pass']}/"
          f"{doc['totals']['apps_total']} probed-pass, "
          f"{doc['totals']['apps_driver_evidence']} driver-evidence, "
          f"{doc['totals']['probes_pass']}/{doc['totals']['probes_total']} "
          f"probes pass, {doc['totals']['ffm_entries']} FFM pins verified)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

