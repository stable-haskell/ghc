#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 248 triad: strict totality over prune drivers + stage2 shims.

Owned ``native-hs/driver/`` files only:

* ``MetadataPruneCompact.hs``
* ``MetadataPruneCompactCheck.hs``
* ``MetadataPruneEnvelope.hs``
* ``MetadataPruneMain.hs``
* ``MetadataPruneMemDiagCheck.hs``
* ``MetadataPruneTransport.hs``
* ``MetadataPruneTransportCheck.hs``
* ``stage2-shims/Data/IntMap/Strict.hs``
* ``stage2-shims/Data/IntSet.hs``
* ``stage2-shims/Data/Map/Strict.hs``
* ``stage2-shims/Data/Set.hs``

Defect (fixed in this slice):

* bare ``Text.foldl'`` folds in owned driver code
  (``MetadataPruneCompact`` number/size/force/slice walks,
  ``MetadataPruneEnvelope`` number accumulation,
  ``MetadataPruneMain`` timed-text forcing,
  ``MetadataPruneTransport`` force/size walks,
  ``MetadataPruneCompactCheck`` legacy-value mapping) and bare qualified
  ``Data.List.foldl'`` folds in all four stage2 shims (``fromList`` everywhere
  plus ``IntSet.union``);
* partial Prelude calls (``undefined`` timing-boundary probes in
  ``MetadataPruneTransportCheck``);
* ``SomeException``/``SomeAsyncException`` top-level capture in
  ``MetadataPruneMain`` (narrowed to ``IOException``; async exceptions are
  never caught by ``try @IOException`` so no rethrow branch is needed);
* silent ``_``/``_ ->`` catch-alls on extensible IR sum types
  (``CompactValue`` non-object arms, ``JVal``/``EnvelopeValue`` expected-
  object arms, ``JVal`` skeleton/field helpers).

Fix (owned files only, exact runtime behavior preserved):

* every ``foldl'`` is now total explicit strict tail recursion (``accumulate``
  over ``Text.uncons`` digits/characters and ``go`` over lists with
  bang-forced accumulators and complete ``[]``/``(:)`` patterns); all four
  ``import qualified Data.List as List`` shim imports are gone.
  ``Map.foldlWithKey'`` and ``Data.List`` (``isInfixOf``/``isPrefixOf``) are
  qualified/total spellings and are unchanged. All ``Note [...]`` blocks and
  ``See Note [...]`` references are preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial/``!!``/
  ``undefined``/``SomeException`` tokens (comments and string literals
  stripped first), no ``Data.List (foldl')`` import or ``Data.List.foldl'``
  use, removed IR catch-alls absent and explicit constructor patterns
  present, every ``catch`` narrowed to ``IOException``, ``Note [...]``
  blocks preserved, strict ``-Wall -Werror`` compilation of all 11 owned
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (one shared ``-outputdir`` per
  GHC), and zero leaked ``.hi``/``.o`` under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (canonical round-trips, number edges through the new ``accumulate``
  recursion, reachability + filtering + projected index, envelope number
  edges, transport cap/count boundaries) plus a second probe driving the
  four shims under ``-hide-package containers`` (so the shim sources are
  the only possible providers), and Python mirrors agree on valid inputs;
* negative (-): mirrors and the compiled probes refusing invalid inputs,
  detector fixtures, total-spelling acceptances, ``.ghcup``/``/nix/store``
  probe guards failing closed under ``PermissionError``, and the
  darwin/GHC-9.14.1 fail-closed rule.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
SHIMS = DRIVER / "stage2-shims"

OWNED_DRIVER = [
    "MetadataPruneCompact.hs",
    "MetadataPruneCompactCheck.hs",
    "MetadataPruneEnvelope.hs",
    "MetadataPruneMain.hs",
    "MetadataPruneMemDiagCheck.hs",
    "MetadataPruneTransport.hs",
    "MetadataPruneTransportCheck.hs",
]

OWNED_SHIMS = [
    "Data/IntMap/Strict.hs",
    "Data/IntSet.hs",
    "Data/Map/Strict.hs",
    "Data/Set.hs",
]

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/IORef lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|maximum|minimum|foldr1)\b"
    r"|(?<![\w'])read\b"
)
CATCH_RE = re.compile(r"(?<![\w'])catch\b")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _driver_code(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


def _shim_code(name: str) -> str:
    return (SHIMS / name).read_text(encoding="utf-8")


def _all_owned_codes() -> list[tuple[str, str]]:
    return [(n, _driver_code(n)) for n in OWNED_DRIVER] + [
        ("stage2-shims/" + n, _shim_code(n)) for n in OWNED_SHIMS
    ]


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if "import qualified Data.List (foldl')" not in line
        and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _undefined_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if re.search(r"(?<![\w'])undefined\b", line)
    ]


def _someexception_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "SomeException" in line]


def _unnarrowed_catch_hits(raw: str) -> list[str]:
    """``catch`` sites that are not narrowed to ``IOException``.

    Import lines only bring the name into scope. Every real site must
    mention ``IOException`` or the pinned ``IOException``-typed handler.
    """
    code = strip_noise(raw)
    hits = []
    for line in code.splitlines():
        stripped = line.strip()
        if not CATCH_RE.search(stripped):
            continue
        if stripped.startswith("import "):
            continue
        if "IOException" in stripped or "ignoreMemDiagFailure" in stripped:
            continue
        hits.append(stripped)
    return hits


def _safe_isfile(path: Path) -> bool:
    """``Path.is_file`` that fails closed under ``OSError`` (EACCES, ...)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """``Path.is_dir`` that fails closed under ``OSError`` (EACCES, ...)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghcup_candidates(version: str) -> list[Path]:
    home = Path.home()
    return [
        home / ".ghcup" / "bin" / f"ghc-{version}",
        home / ".ghcup" / "bin" / "ghc",
    ]


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    store_base = Path("/nix/store")
    if _safe_isdir(store_base):
        for cand in sorted(store_base.glob("*ghc-9.8.4/bin/ghc")):
            if _safe_isfile(cand):
                return str(cand)
    which = shutil.which("ghc-9.8.4") or shutil.which("ghc")
    if which:
        return which
    for cand in _ghcup_candidates("9.8.4"):
        if _safe_isfile(cand):
            return str(cand)
    return None


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if _safe_isfile(Path(pinned)):
        return pinned
    store_base = Path("/nix/store")
    if _safe_isdir(store_base):
        for cand in sorted(store_base.glob("*ghc-jvm-native-oracle-*/bin/ghc")):
            if _safe_isfile(cand):
                return str(cand)
        for cand in sorted(store_base.glob("*ghc-9.14*/bin/ghc")):
            if _safe_isfile(cand):
                return str(cand)
    which = shutil.which("ghc-9.14.1") or shutil.which("ghc-9.14")
    if which:
        return which
    for cand in _ghcup_candidates("9.14.1"):
        if _safe_isfile(cand):
            return str(cand)
    return None


def _require_ghc914(case: unittest.TestCase) -> str:
    """GHC 9.14.1 leg: run when found, skip on non-darwin, fail on darwin."""
    ghc = find_ghc914()
    if ghc is None:
        if sys.platform == "darwin":
            case.fail("GHC 9.14.1 is required on darwin but was not found")
        case.skipTest("GHC 9.14.1 unavailable")
        raise AssertionError("unreachable")
    return ghc


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def _build_env() -> dict[str, str]:
    env = dict(os.environ)
    env["PATH"] = str(Path.home() / ".ghcup" / "bin") + os.pathsep + env.get("PATH", "")
    return env


def _pgmc_flags() -> list[str]:
    # Inside `nix develop` the ghcup GHCs need the nix clang as assembler
    # driver; outside it the system gcc is correct and must be kept.
    if os.environ.get("IN_NIX_SHELL") and shutil.which("clang"):
        return ["-pgmc", "clang"]
    return []


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES, *_pgmc_flags(),
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        target,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
        env=_build_env(),
    )


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_accumulate(digits: str) -> int:
    """Mirror of the ``accumulate`` digit recursion (parseNumber sites)."""
    def go(total: int, rest: str) -> int:
        if not rest:
            return total
        return go(total * 10 + (ord(rest[0]) - ord("0")), rest[1:])
    return go(0, digits)


def mirror_parse_number(text: str) -> int | None:
    """Mirror of the strict number-grammar refusal semantics (total)."""
    cut = 0
    while cut < len(text) and text[cut] in "0123456789":
        cut += 1
    digits, rest = text[:cut], text[cut:]
    if not digits:
        return None
    if len(digits) > 1 and digits.startswith("0"):
        return None
    if rest[:1] in (".", "e", "E"):
        return None
    if len(digits) > 10:
        return None
    value = mirror_accumulate(digits)
    if value >= 2 ** 31:
        return None
    return value


def mirror_sorted_fromlist(rows: list) -> list:
    """Mirror of the shim ``fromList``/``toList`` round-trip (sorted)."""
    def go(acc: list, rest: list) -> list:
        if not rest:
            return sorted(acc)
        return go(acc + [rest[0]], rest[1:])
    return go([], list(rows))


def mirror_union(xs: list[int], ys: list[int]) -> list[int]:
    """Mirror of the shim ``IntSet.union`` (sorted, duplicate-free)."""
    return sorted(set(xs) | set(ys))


def mirror_delete_find_min(xs: list[int]) -> tuple[int, list[int]]:
    """Mirror of the shim ``IntSet.deleteFindMin`` on a non-empty set."""
    ordered = sorted(set(xs))
    return ordered[0], ordered[1:]


# ---------------------------------------------------------------------------
# Embedded Haskell probes: real execution of owned code, including every
# replaced recursion site (``accumulate`` / ``go`` in drivers and shims).
# ---------------------------------------------------------------------------

SEM_PROBE_SRC = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (parseCanonical, renderCanonical)
import MetadataPruneCompact
  ( CompactValue (..)
  , analyzeCompactLinks, analyzeProjectedLinks
  , compactCanonicalSize, compactReachableKeys, filterCompactLinks
  , parseCompactDocument, projectCompactDocument
  , renderCompactCanonical, validateCDocument
  )
import MetadataPruneEnvelope
  ( EnvelopeValue (..), decodeEnvelopeString, parseEnvelopeCanonical )
import MetadataPrunePlan (PruneCounts (..))
import MetadataPruneTransport
  ( decodedDocumentCap, decodedDocumentTotalCap, linkDocumentCap
  , renderU64Count, transportFileCap
  , validateDecodedDocumentSizes, validateLinkDocumentCount
  , validateTransportFileSize
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

cIdentity :: CompactValue
cIdentity = CObj
  [ ("entity", CStr "binding"), ("module", CStr ":Main")
  , ("name", CStr "main"), ("ns", CStr "v"), ("unit", CStr "main")
  ]

cEntry :: CompactValue
cEntry = CObj
  [ ("declaring_module", CStr "M"), ("entry", cIdentity)
  , ("io", CBool True), ("schema", CNum "1")
  ]

cStaticIdent :: CompactValue
cStaticIdent = CObj
  [ ("entity", CStr "binding"), ("module", CStr "M")
  , ("name", CStr "s"), ("ns", CStr "v"), ("unit", CStr "u")
  ]

-- The entry-root addr binding references the static binding, so the reach
-- walk resolves the static-definition table plus the static-edges traversal.
cLinkFull :: CompactValue
cLinkFull = CObj
  [ ("module", CStr "M"), ("format", CStr "ghc-jvm-link")
  , ("version", CNum "2"), ("rts_abi", CStr "r")
  , ("bindings", CArr
      [ CObj [("id", cIdentity), ("refs", CArr [cStaticIdent]), ("kind", CStr "addr")]
      , CObj [("id", cStaticIdent), ("refs", CArr []), ("kind", CStr "static")]
      ])
  , ("constructors", CArr [])
  , ("static_defs", CArr
      [ CObj [("id", cStaticIdent), ("args", CArr [])]
      , CStr "opaque"
      ])
  ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  -- Number edges through the new `accumulate` recursion: max admitted,
  -- out-of-range / leading-zero / empty / long / fraction refused.
  r1 <- check "num-max" (parseCompactDocument "t" "2147483647" == Right (CNum "2147483647"))
  r2 <- check "num-refusals" (all isLeft
    [ parseCompactDocument "t" "2147483648"
    , parseCompactDocument "t" "01"
    , parseCompactDocument "t" ""
    , parseCompactDocument "t" "9999999999"
    , parseCompactDocument "t" "1.0"
    ])
  let doc = "{\"a\":1,\"b\":[true,5]}" :: Text.Text
  r3 <- check "roundtrip" (case parseCompactDocument "t" doc of
    Right value ->
      renderCompactCanonical value == Encoding.encodeUtf8 doc
        && compactCanonicalSize value == Right (toInteger (Text.length doc))
    Left _ -> False)
  r4 <- check "envelope-num" (and
    [ parseEnvelopeCanonical "2147483647" == Right (EnvelopeNumber 2147483647)
    , isLeft (parseEnvelopeCanonical "2147483648")
    , isLeft (parseEnvelopeCanonical "01")
    ])
  r5 <- check "envelope-str" (and
    [ parseEnvelopeCanonical "{\"a\":1}" == Right (EnvelopeObject [("a", EnvelopeNumber 1)])
    , decodeEnvelopeString "a\\\"b\\\\\\u0000" == Right "a\"b\\\x00"
    , isLeft (parseEnvelopeCanonical "{\"b\":0,\"a\":1}")
    ])
  r6 <- check "reach" (case analyzeCompactLinks cEntry [cLinkFull] of
    Right reach -> length (compactReachableKeys reach) == 2
    Left _ -> False)
  r7 <- check "filter" (case analyzeCompactLinks cEntry [cLinkFull] of
    Right reach -> case filterCompactLinks (compactReachableKeys reach) [cLinkFull] of
      Right ([_], counts) -> counts == PruneCounts 1 2 2 2 2
      _ -> False
    Left _ -> False)
  r8 <- check "projected" (case projectCompactDocument "t"
    (Encoding.decodeUtf8 (renderCompactCanonical cLinkFull)) of
    Right projected -> case analyzeProjectedLinks cEntry [projected] of
      Right reach -> length (compactReachableKeys reach) == 2
      Left _ -> False
    Left _ -> False)
  r9 <- check "validate" (and
    [ validateCDocument "t" "{\"a\":1}" == Right ()
    , validateCDocument "t" "{\"a\":1} trailing"
        == Left "t: V1.1: trailing input at offset 7"
    , isLeft (parseCompactDocument "t" "{\"b\":0,\"a\":1}")
    ])
  r10 <- check "transport-bounds" (and
    [ validateTransportFileSize transportFileCap == Right ()
    , isLeft (validateTransportFileSize (transportFileCap + 1))
    , validateDecodedDocumentSizes [decodedDocumentCap, decodedDocumentCap] == Right ()
    , isLeft (validateDecodedDocumentSizes [decodedDocumentCap + 1])
    , isLeft (validateDecodedDocumentSizes [decodedDocumentCap, decodedDocumentCap, 1])
    , isLeft (validateDecodedDocumentSizes [decodedDocumentTotalCap + 1])
    , validateLinkDocumentCount linkDocumentCap == Right ()
    , isLeft (validateLinkDocumentCount (linkDocumentCap + 1))
    , renderU64Count 18446744073709551615 == Right "18446744073709551615"
    , isLeft (renderU64Count 18446744073709551616)
    , isLeft (renderU64Count (-1))
    ])
  r11 <- check "lm-agree"
    ((renderCanonical <$> parseCanonical "{\"a\":1}") == Right "{\"a\":1}")
  _ <- check "bytestring-linked" (BS.length (BS.pack [1, 2, 3]) == 3)
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""

SHIM_PROBE_SRC = r"""module Main (main) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  let ordered = Map.fromList [(3, 'c'), (1, 'a'), (2, 'b')] :: Map.Map Int Char
  r1 <- check "map-sorted" (Map.toList ordered == [(1, 'a'), (2, 'b'), (3, 'c')])
  r2 <- check "map-lookup" (and
    [ Map.lookup 2 ordered == Just 'b'
    , Map.lookup 9 ordered == Nothing
    , Map.member 1 ordered
    , not (Map.member 0 ordered)
    , Map.size ordered == 3
    , Map.findWithDefault 'q' 9 ordered == 'q'
    , not (Map.null ordered)
    , Map.null (Map.empty :: Map.Map Int Char)
    , Map.keys ordered == [1, 2, 3]
    , Map.elems ordered == "abc"
    ])
  let overwritten = Map.insert 2 'z' ordered
  r3 <- check "map-insert" (and
    [ Map.size overwritten == 3
    , Map.lookup 2 overwritten == Just 'z'
    , Map.toList (Map.map succ (Map.fromList [(1, 10)] :: Map.Map Int Int)) == [(1, 11)]
    , Map.toList (Map.singleton (7 :: Int) 'g') == [(7, 'g')]
    ])
  let aset = Set.fromList [3, 1, 2, 2] :: Set.Set Int
  r4 <- check "set-sorted" (and
    [ Set.toAscList aset == [1, 2, 3]
    , Set.toList aset == [1, 2, 3]
    , Set.size aset == 3
    , Set.member 2 aset
    , not (Set.member 9 aset)
    , not (Set.null aset)
    , Set.null (Set.empty :: Set.Set Int)
    , Set.toAscList (Set.insert 9 aset) == [1, 2, 3, 9]
    , Set.toAscList (Set.singleton (5 :: Int)) == [5]
    ])
  let imap = IntMap.fromList [(2, 'b'), (1, 'a')] :: IntMap.IntMap Char
  r5 <- check "intmap" (and
    [ IntMap.toList imap == [(1, 'a'), (2, 'b')]
    , IntMap.lookup 1 imap == Just 'a'
    , IntMap.lookup 7 imap == Nothing
    , IntMap.toList (IntMap.fromDistinctAscList [(1, 'x'), (2, 'y')]) == [(1, 'x'), (2, 'y')]
    ])
  let iset = IntSet.fromList [3, 1, 1, 2] :: IntSet.IntSet
  r6 <- check "intset" (and
    [ IntSet.toList iset == [1, 2, 3]
    , IntSet.toList (IntSet.union (IntSet.fromList [1, 2]) (IntSet.fromList [2, 3])) == [1, 2, 3]
    , IntSet.member 3 iset
    , not (IntSet.member 8 iset)
    , IntSet.size iset == 3
    , not (IntSet.null iset)
    , IntSet.null IntSet.empty
    , case IntSet.deleteFindMin (IntSet.fromList [2, 1, 3]) of
        (k, rest) -> k == 1 && IntSet.toList rest == [2, 3]
    ])
  if and [r1, r2, r3, r4, r5, r6]
    then pure ()
    else do
      hPutStrLn stderr "shim probe failed"
      exitFailure
"""


def build_and_run_sem_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W248SemProbe.hs"
    probe.write_text(SEM_PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj-sem")
    exe = str(Path(workdir) / "w248semprobe")
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES, *_pgmc_flags(),
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
        env=_build_env(),
    )
    if build.returncode != 0:
        return build
    return subprocess.run(
        [exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
        env=_build_env(),
    )


def build_and_run_shim_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W248ShimProbe.hs"
    probe.write_text(SHIM_PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj-shim")
    exe = str(Path(workdir) / "w248shimprobe")
    # `-hide-package containers` proves the shim sources are the only
    # possible providers of Data.Map.Strict / Data.Set /
    # Data.IntMap.Strict / Data.IntSet in this build.
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, "-hide-package", "containers",
         *_pgmc_flags(),
         "-i" + str(SHIMS),
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
        env=_build_env(),
    )
    if build.returncode != 0:
        return build
    return subprocess.run(
        [exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
        env=_build_env(),
    )


SEM_LEGS = [
    "num-max",
    "num-refusals",
    "roundtrip",
    "envelope-num",
    "envelope-str",
    "reach",
    "filter",
    "projected",
    "validate",
    "transport-bounds",
    "lm-agree",
    "bytestring-linked",
]

SHIM_LEGS = [
    "map-sorted",
    "map-lookup",
    "map-insert",
    "set-sorted",
    "intmap",
    "intset",
]


def _check_probe_legs(case: unittest.TestCase, proc: subprocess.CompletedProcess[str],
                      legs: list[str], what: str) -> None:
    case.assertEqual(
        proc.returncode, 0,
        f"{what} probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
        f"STDERR:\n{proc.stderr[-2000:]}",
    )
    for leg in legs:
        case.assertIn(f"PROBE-PASS {leg}", proc.stdout, f"missing probe leg: {leg}")


# Lines that must be gone from owned code (replaced by explicit patterns).
REMOVED_LINES = [
    "oneCompactLink _ _ _ = Left",
    "compactRowKey _ = Nothing",
    "exactObject what _ _ = Left",
    "exactEnvelopeObject what _ _ = Left",
    "slimLinkForIndex other = other",
    "slimBindingRow other = other",
    "slimConstructorRow other = other",
    "slimStaticRow other = other",
    "slimStaticArg other = other",
    "replaceField _ _ value = value",
    "dropField _ value = value",
    "objectFields _ = []",
    "canonicalDecimal _ = False",
    "forceTransportOuter (Right undefined)",
    "forceTransportParsed (Right undefined)",
    "import qualified Data.List as List",
    "List.foldl'",
    "Text.foldl'",
    "SomeException",
]

# Explicit total patterns that must be present instead.
REQUIRED_PATTERNS = [
    ("MetadataPruneCompact.hs", "oneCompactLink _ _ CNull = Left"),
    ("MetadataPruneCompact.hs", "oneCompactLink _ _ (CArr _) = Left"),
    ("MetadataPruneCompact.hs", "compactRowKey CNull = Nothing"),
    ("MetadataPruneCompact.hs", "compactRowKey (CArr _) = Nothing"),
    ("MetadataPruneCompact.hs", "Right (CNull, _, _) -> Left"),
    ("MetadataPruneCompact.hs", "accumulate !total rest = case Text.uncons rest of"),
    ("MetadataPruneCompact.hs", "go !acc rest = case Text.uncons rest of"),
    ("MetadataPruneCompact.hs", "staticArgCompact _ work CNull = Right work"),
    ("MetadataPruneCompact.hs", "referenceCompact key _ CNull = Left"),
    ("MetadataPruneEnvelope.hs", "accumulate !total rest = case Text.uncons rest of"),
    ("MetadataPruneMain.hs", ":: IO (Either IOException (Either String ()))"),
    ("MetadataPruneMain.hs", "forceTimedText input = go input"),
    ("MetadataPruneTransport.hs", "exactObject what (JArr _) _ = Left"),
    ("MetadataPruneTransport.hs", "exactEnvelopeObject what (EnvelopeArray _) _ = Left"),
    ("MetadataPruneTransport.hs", "slimLinkForIndex (JArr values) = JArr values"),
    ("MetadataPruneTransport.hs", "forceCompactText input = go input"),
    ("MetadataPruneTransport.hs", "utf8SizeText input = go (Right 0) input"),
    ("MetadataPruneTransportCheck.hs", "objectFields (JArr _) = []"),
    ("MetadataPruneTransportCheck.hs", "canonicalDecimal (JObj _) = False"),
    ("MetadataPruneTransportCheck.hs", "replaceField _ _ (JArr values) = JArr values"),
    ("MetadataPruneTransportCheck.hs", "dropField _ (JArr values) = JArr values"),
    ("MetadataPruneTransportCheck.hs", "forceTransportOuter (Left \"probe\")"),
    ("MetadataPruneCompactCheck.hs", "accumulate !total rest = case Text.uncons rest of"),
    ("stage2-shims/Data/IntMap/Strict.hs", "go !acc ((k, v) : rest) = go (insert k v acc) rest"),
    ("stage2-shims/Data/IntSet.hs", "go !acc (x : rest) = go (insert x acc) rest"),
    ("stage2-shims/Data/Map/Strict.hs", "go !acc ((k, v) : rest) = go (insert k v acc) rest"),
    ("stage2-shims/Data/Set.hs", "go !acc (x : rest) = go (insert x acc) rest"),
]


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "GHC 9.8.4 is required but was not found")
        assert ghc is not None
        self.assertTrue(
            ghc_version(ghc).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc)}",
        )

    def test_ghc914_version_when_present(self) -> None:
        ghc = _require_ghc914(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc)}",
        )

    def _compile_all_owned(self, ghc: str, tag: str) -> None:
        targets = [f"native-hs/driver/{n}" for n in OWNED_DRIVER] + [
            f"native-hs/driver/stage2-shims/{n}" for n in OWNED_SHIMS
        ]
        with tempfile.TemporaryDirectory(prefix=f"w248-strict-{tag}-") as out:
            for target in targets:
                proc = run_ghc_strict(ghc, out, target)
                self.assertEqual(
                    proc.returncode, 0,
                    f"strict compile of {target} failed on GHC {tag}:\n"
                    f"{proc.stderr[-4000:]}",
                )

    def test_all_owned_compile_wall_werror_ghc984(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "GHC 9.8.4 is required but was not found")
        assert ghc is not None
        self._compile_all_owned(ghc, "9.8.4")

    def test_all_owned_compile_wall_werror_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        self._compile_all_owned(ghc, "9.14")

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(_bare_foldl_hits(raw), [], f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(_lazy_foldl_hits(raw), [], f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(_bang_hits(raw), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(
                _partial_hits(raw), [], f"partial Prelude call in {name}")

    def test_zero_undefined(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(_undefined_hits(raw), [], f"undefined in {name}")

    def test_zero_someexception(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(
                _someexception_hits(raw), [], f"SomeException in {name}")

    def test_catch_sites_narrowed_to_ioexception(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertEqual(
                _unnarrowed_catch_hits(raw), [],
                f"unnarrowed catch in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name, raw in _all_owned_codes():
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_removed_catchalls_absent(self) -> None:
        for name, raw in _all_owned_codes():
            for line in REMOVED_LINES:
                self.assertNotIn(line, raw, f"removed line survives in {name}: {line}")

    def test_explicit_total_patterns_present(self) -> None:
        by_name = dict(_all_owned_codes())
        for name, needle in REQUIRED_PATTERNS:
            self.assertIn(
                needle, by_name[name], f"missing total pattern in {name}: {needle}")

    def test_recursion_sites_total(self) -> None:
        compact = _driver_code("MetadataPruneCompact.hs")
        for needle in (
            "accumulate !total rest = case Text.uncons rest of",
            "go !acc rest = case Text.uncons rest of",
            "go !total !count [] = Right (total, count)",
            "addAll !defs [] = defs",
            "insertAll !acc [] = acc",
            "insertAll !acc (row : rest) = insertAll (insertRow acc row) rest",
            "insertAll !acc (key : rest) = insertAll (Set.insert key acc) rest",
        ):
            self.assertTrue(needle in compact, f"missing recursion site: {needle}")
        transport = _driver_code("MetadataPruneTransport.hs")
        for needle in (
            "go !acc rest = case Text.uncons rest of",
            "go !total !count [] = Right (total, count)",
            "forceLinkText input = go input",
            "forceCompactText input = go input",
        ):
            self.assertTrue(needle in transport, f"missing recursion site: {needle}")
        envelope = _driver_code("MetadataPruneEnvelope.hs")
        self.assertIn(
            "accumulate !total rest = case Text.uncons rest of", envelope)
        main = _driver_code("MetadataPruneMain.hs")
        self.assertIn("forceTimedText input = go input", main)

    def test_notes_preserved(self) -> None:
        envelope = _driver_code("MetadataPruneEnvelope.hs")
        self.assertIn("Note [B3 Prune Diag Perf]", envelope)
        main = _driver_code("MetadataPruneMain.hs")
        self.assertIn("Note [B3 Prune Diag Perf]", main)
        compact = _driver_code("MetadataPruneCompact.hs")
        self.assertIn("See Note [B20 Partial Function Elimination]", compact)


class PositiveTests(unittest.TestCase):
    def test_sem_probe_executes_owned_semantics_ghc984(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "GHC 9.8.4 is required but was not found")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w248-semprobe-") as work:
            proc = build_and_run_sem_probe(ghc, work)
            _check_probe_legs(self, proc, SEM_LEGS, "semantics")

    def test_sem_probe_executes_owned_semantics_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        with tempfile.TemporaryDirectory(prefix="w248-semprobe914-") as work:
            proc = build_and_run_sem_probe(ghc, work)
            _check_probe_legs(self, proc, SEM_LEGS, "semantics-9.14")

    def test_shim_probe_executes_shims_ghc984(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "GHC 9.8.4 is required but was not found")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w248-shimprobe-") as work:
            proc = build_and_run_shim_probe(ghc, work)
            _check_probe_legs(self, proc, SHIM_LEGS, "shim")

    def test_shim_probe_executes_shims_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        with tempfile.TemporaryDirectory(prefix="w248-shimprobe914-") as work:
            proc = build_and_run_shim_probe(ghc, work)
            _check_probe_legs(self, proc, SHIM_LEGS, "shim-9.14")

    def test_mirror_accumulate_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_accumulate(""), 0)
        self.assertEqual(mirror_accumulate("0"), 0)
        self.assertEqual(mirror_accumulate("7"), 7)
        self.assertEqual(mirror_accumulate("2147483647"), 2147483647)

    def test_mirror_parse_number_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_parse_number("0"), 0)
        self.assertEqual(mirror_parse_number("5"), 5)
        self.assertEqual(mirror_parse_number("2147483647"), 2147483647)

    def test_mirror_shim_fromlist_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_sorted_fromlist([]), [])
        self.assertEqual(mirror_sorted_fromlist([3, 1, 2, 2]), [1, 2, 2, 3])
        self.assertEqual(mirror_union([1, 2], [2, 3]), [1, 2, 3])
        self.assertEqual(mirror_delete_find_min([2, 1, 3]), (1, [2, 3]))


class NegativeTests(unittest.TestCase):
    def test_mirror_parse_number_refuses_invalid(self) -> None:
        for bad in ("", "01", "1.5", "1e3", "1E3", "12345678901",
                    "2147483648", "9999999999"):
            self.assertIsNone(mirror_parse_number(bad), bad)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "m = maximum xs",
            "g = foldr1 f xs",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_refuses_someexception_fixture(self) -> None:
        self.assertTrue(
            _someexception_hits("outcome <- try action :: IO (Either SomeException a)"))
        self.assertEqual(
            _someexception_hits("outcome <- try action :: IO (Either IOException a)"),
            [])

    def test_detector_refuses_unnarrowed_catch_fixture(self) -> None:
        self.assertTrue(
            _unnarrowed_catch_hits("cleanup `catch` \\(_ -> pure ())"))
        self.assertEqual(
            _unnarrowed_catch_hits(
                "removeFile p `catch` \\(_ :: IOException) -> pure ()"), [])
        self.assertEqual(
            _unnarrowed_catch_hits("action `catch` ignoreMemDiagFailure"), [])
        self.assertEqual(
            _unnarrowed_catch_hits("import Control.Exception (catch)"), [])

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "w = lastMay xs",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
            "x = Map.foldlWithKey' f z m",
            "t = Text.foldr f z text",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("-- x = foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits('x = "last-wins"'), [])
        self.assertEqual(_partial_hits('x = "slice head"'), [])
        self.assertEqual(_partial_hits('t = "read"'), [])
        self.assertEqual(_partial_hits('w = "cannot read export: "'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(
            _bare_foldl_hits("-- Total: explicit strict recursion (no bare 'foldl'')."), [])
        self.assertEqual(
            _partial_hits("-- Total: explicit strict tail recursion (no bare 'foldl'')."), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


def _probe_idiom_before_fix(cands: list[Path]) -> str | None:
    """Exact pre-fix resolver shape: unguarded ``is_file()`` probe.

    Kept unguarded on purpose as the failing-first fixture: under an
    ``EACCES`` stat denial it raises ``PermissionError`` instead of failing
    closed. It takes candidates as parameters and names no toolchain home
    path itself.
    """
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


class GhcupPermTests(unittest.TestCase):
    # -- regression: failing-first shape, then fixed resolvers ----------

    def test_regression_old_probe_idiom_raises_perm_denied(self) -> None:
        """The pre-fix ``if cand.is_file():`` idiom raises under EACCES."""
        denied = PermissionError(13, "Permission denied", "/root/.ghcup/bin/ghc-9.8.4")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            with self.assertRaises(PermissionError):
                _probe_idiom_before_fix([Path("/root/.ghcup/bin/ghc-9.8.4")])

    def test_regression_find_ghc984_fails_closed_under_perm_denied(self) -> None:
        """The fixed 9.8.4 resolver survives the same EACCES denial."""
        denied = PermissionError(13, "Permission denied", "/root/.ghcup/bin/ghc-9.8.4")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            got = find_ghc984()
        self.assertTrue(got is None or isinstance(got, str))

    def test_regression_find_ghc914_fails_closed_under_perm_denied(self) -> None:
        """The fixed 9.14.1 resolver survives the same EACCES denial."""
        denied = PermissionError(13, "Permission denied", "/root/.ghcup/bin/ghc-9.14.1")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            got = find_ghc914()
        self.assertTrue(got is None or isinstance(got, str))

    def test_regression_unreadable_dir_fails_closed(self) -> None:
        """A real ``chmod 0o000`` dir raises EACCES; resolvers still return."""
        if os.name != "posix":
            raise unittest.SkipTest("POSIX permission bits required")
        if hasattr(os, "geteuid") and os.geteuid() == 0:
            raise unittest.SkipTest("root bypasses permission bits")
        locked = Path(tempfile.mkdtemp(prefix="w248-ghcup-perm-"))
        try:
            locked.chmod(0o000)
            with self.assertRaises(PermissionError):
                (locked / "bin" / "ghc-9.8.4").is_file()
            with mock.patch.dict(os.environ, {"HOME": str(locked)}):
                got984 = find_ghc984()
                got914 = find_ghc914()
            self.assertTrue(got984 is None or isinstance(got984, str))
            self.assertTrue(got914 is None or isinstance(got914, str))
        finally:
            locked.chmod(0o700)
            shutil.rmtree(locked, ignore_errors=True)

    # -- positive: guard helpers pass valid probes through ---------------

    def test_positive_guards_pass_live_probes(self) -> None:
        home = Path(tempfile.mkdtemp(prefix="w248-ghcup-home-"))
        self.addCleanup(shutil.rmtree, home, True)
        target = home / "bin" / "ghc-9.8.4"
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        self.assertTrue(_safe_isfile(target))
        self.assertTrue(_safe_isdir(target.parent))
        self.assertFalse(_safe_isfile(target.parent / "missing"))
        self.assertFalse(_safe_isdir(target.parent / "missing"))

    def test_positive_finds_ghcup_layout_binary(self) -> None:
        """A present ``$HOME/.ghcup/bin/ghc-9.8.4`` file is still selected."""
        home = Path(tempfile.mkdtemp(prefix="w248-ghcup-fakehome-"))
        self.addCleanup(shutil.rmtree, home, True)
        target = home / ".ghcup" / "bin" / "ghc-9.8.4"
        target.parent.mkdir(parents=True)
        target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        # Neutralize the /nix/store and PATH legs so this test pins the
        # ghcup leg deterministically on any host layout.
        with mock.patch("pathlib.Path.home", return_value=home):
            with mock.patch.dict(os.environ, {"PATH": ""}):
                with mock.patch(__name__ + "._safe_isdir", return_value=False):
                    with mock.patch("shutil.which", return_value=None):
                        self.assertEqual(find_ghc984(), str(target))

    # -- negative: total denial fails closed, guards swallow OSError ----

    def test_negative_guards_swallow_perm_denied(self) -> None:
        """``_safe_isfile``/``_safe_isdir`` return False under EACCES."""
        denied = PermissionError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_isfile(Path("/root/.ghcup/bin/ghc-9.8.4")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_isdir(Path("/nix/store")))

    def test_negative_total_stat_denial_fails_closed(self) -> None:
        """Every probe raising still yields a fallback or None, never raises."""
        denied = PermissionError(13, "Permission denied")
        with (
            mock.patch.object(Path, "is_file", side_effect=denied),
            mock.patch.object(Path, "is_dir", side_effect=denied),
        ):
            self.assertTrue(find_ghc984() is None or isinstance(find_ghc984(), str))
            self.assertTrue(find_ghc914() is None or isinstance(find_ghc914(), str))


if __name__ == "__main__":
    unittest.main()


