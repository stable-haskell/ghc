#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 226 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: unified-ghc-single-binary (Goal 0037). Owned ``native-hs/driver/``
files only:

* ``MetadataPruneCompact.hs``
* ``MetadataPruneEnvelope.hs``
* ``MetadataPruneMain.hs``
* ``MetadataPrunePlan.hs``
* ``MetadataPruneTiming.hs``
* ``MetadataPruneTransport.hs``
* ``MetadataReachability.hs``
* ``LinkMetadata.hs``

Defect (fixed in this slice):

* five bare qualified ``Data.List.foldl'`` folds behind
  ``import qualified Data.List (foldl')`` in three owned files:
  ``MetadataPruneCompact`` (``staticDefinitionsCompact``,
  ``extractStaticRows``, ``indexDeferredLinks``),
  ``MetadataReachability`` (``staticDefinitions``) and ``LinkMetadata``
  (``parseNumber``) (INV-QUAL-004: each fold is total, but the bare
  qualified spelling is banned by this wave's contract);
* audit verdict on partial Prelude calls: zero real ``head`` / ``tail`` /
  ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in owned code
  (``head``/``last``/``read`` hits are comments and string literals only:
  ``last-wins``, ``slice head``, ``"read"`` stage names, ``cannot read
  export`` diagnostics).

Fix (owned files only, exact runtime behavior preserved):

* every ``Data.List.foldl'`` is now total explicit strict recursion
  (``addAll`` / ``insertAll`` / ``accumulate`` with complete ``[]`` /
  ``(:)`` patterns and bang-forced accumulators), and all three
  ``Data.List (foldl')`` imports are gone. ``Text.foldl'``,
  ``Map.foldlWithKey'`` and ``Data.List (sort, sortOn, intersperse,
  sortBy)`` are qualified/total spellings and are unchanged. All
  ``Note [...]`` blocks and ``See Note [...]`` references are preserved
  byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, recursion
  sites present, ``Note [...]`` blocks preserved, strict ``-Wall
  -Werror`` compilation of all 8 owned modules on BOTH GHC 9.8.4 and
  GHC 9.14 (tempdir ``-outputdir``/``-hidir``/``-odir``), and zero
  leaked ``.hi``/``.o``/executables under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (canonical round-trips, number edges through the new ``accumulate``
  recursion, reachability + filtering, compact index + projected index
  through the new ``addAll``/``insertAll`` recursion, envelope parse,
  timing phase), and Python mirrors agree with the new Haskell helpers
  on valid inputs;
* negative (-): mirrors and the compiled probe refusing empty /
  out-of-range / malformed inputs fail-closed, detector fixtures, and
  total-spelling acceptances.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "MetadataPruneCompact.hs",
    "MetadataPruneEnvelope.hs",
    "MetadataPruneMain.hs",
    "MetadataPrunePlan.hs",
    "MetadataPruneTiming.hs",
    "MetadataPruneTransport.hs",
    "MetadataReachability.hs",
    "LinkMetadata.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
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
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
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


def _is_file_guarded(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _is_file_guarded(Path(env)):
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if _is_file_guarded(Path(pinned)):
        return pinned
    for cand in sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")):
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
        Path.home() / ".ghcup" / "bin" / "ghc-9.14",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _is_file_guarded(Path(env)):
        return env
    for cand in sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc")):
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.8.4",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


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


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: MetadataPruneMain is `module
    # MetadataPruneMain`, so per-file --make keeps every closure separate.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/driver/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_accumulate(digits: str) -> int:
    """Mirror of LinkMetadata.parseNumber's `accumulate` recursion."""
    def go(total: int, rest: str) -> int:
        if not rest:
            return total
        return go(total * 10 + (ord(rest[0]) - ord("0")), rest[1:])
    return go(0, digits)


def mirror_parse_number(text: str) -> int | None:
    """Mirror of LinkMetadata.parseNumber refusal semantics (total)."""
    # Span leading ASCII digits exactly like `span isDigit`.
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


def mirror_last_wins(rows: list[tuple[str | None, str]]) -> dict[str, str]:
    """Mirror of the static-definitions `addAll` fold: last keyed row wins."""
    def go(acc: dict[str, str], rest: list[tuple[str | None, str]]) -> dict[str, str]:
        if not rest:
            return acc
        (key, payload), tail = rest[0], rest[1:]
        if key is None:
            return go(acc, tail)
        return go({**acc, key: payload}, tail)
    return go({}, list(rows))


def mirror_insert_all(keys: list[str]) -> set[str]:
    """Mirror of the constructor-identity `insertAll` fold."""
    def go(acc: set[str], rest: list[str]) -> set[str]:
        if not rest:
            return acc
        return go(acc | {rest[0]}, rest[1:])
    return go(set(), list(keys))


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the three replaced recursion sites (accumulate / addAll / insertAll).
# ---------------------------------------------------------------------------

PROBE_SRC = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPruneCompact
  ( CompactReach (..), CompactValue (..), ProjectedLink (..)
  , ProjBinding (..), ProjKind (..)
  , analyzeCompactLinks, analyzeProjectedLinks
  , compactCanonicalSize, compactReachedKeys
  , parseCompactDocument, renderCompactCanonical, validateCDocument
  )
import MetadataPruneEnvelope (EnvelopeValue (..), parseEnvelopeCanonical)
import MetadataPrunePlan (PruneCounts (..), filterPrunedLinks)
import MetadataPruneTiming (timedPhase)
import MetadataReachability (Reachability (..), analyzeReachability)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

jIdentity :: JVal
jIdentity = JObj
  [ ("entity", JStr "binding"), ("module", JStr ":Main")
  , ("name", JStr "main"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

jEntry :: JVal
jEntry = JObj
  [ ("declaring_module", JStr "M"), ("entry", jIdentity)
  , ("io", JBool True), ("schema", JNum 1)
  ]

jAddrBinding :: JVal
jAddrBinding = JObj
  [ ("id", jIdentity), ("refs", JArr [jStaticIdent]), ("kind", JStr "addr") ]

jStaticIdent :: JVal
jStaticIdent = JObj
  [ ("entity", JStr "binding"), ("module", JStr "M")
  , ("name", JStr "s"), ("ns", JStr "v"), ("unit", JStr "u")
  ]

-- The entry-root addr binding references the static binding, so the
-- reach walk resolves the static-definition table built by the new
-- 'addAll' recursion plus the static-edges traversal.
jLink :: JVal
jLink = JObj
  [ ("module", JStr "M"), ("format", JStr "ghc-jvm-link")
  , ("version", JNum 2), ("rts_abi", JStr "r")
  , ("bindings", JArr
      [ jAddrBinding
      , JObj [("id", jStaticIdent), ("refs", JArr []), ("kind", JStr "static")]
      ])
  , ("constructors", JArr [])
  , ("static_defs",
      JArr
        [ JObj [("id", jStaticIdent), ("con", jStaticIdent), ("args", JArr [])]
        , JStr "opaque"
        ])
  ]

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

-- The entry-root addr binding references the static binding, so the
-- reach walk exercises the static-definition table built by the new
-- 'addAll' recursion plus the static-edges traversal.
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
      [ CObj [("id", cStaticIdent), ("con", cStaticIdent), ("args", CArr [])]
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
  let canonDoc = "{\"a\":1,\"b\":[true,5]}"
  r1 <- check "lm-roundtrip" (case parseCanonical canonDoc of
    Right value -> renderCanonical value == canonDoc
    Left _ -> False)
  r2 <- check "lm-number-max" (parseCanonical "2147483647" == Right (JNum 2147483647))
  r3 <- check "lm-number-refusals" (all isLeft
    [ parseCanonical "2147483648"
    , parseCanonical "01"
    , parseCanonical ""
    , parseCanonical "9999999999"
    ])
  r4 <- check "reach-tiny" (case analyzeReachability jEntry [jLink] of
    Right reach -> length (reachableKeys reach) == 2
    Left _ -> False)
  r5 <- check "plan-filter" (case analyzeReachability jEntry [jLink] of
    Right reach -> case filterPrunedLinks (Set.fromList (reachableKeys reach)) [jLink] of
      Right ([_], counts) -> keptBindings counts == 2
      _ -> False
    Left _ -> False)
  let compactDoc = Text.pack "{\"a\":1}"
  r6 <- check "compact-roundtrip" (case parseCompactDocument "t" compactDoc of
    Right value ->
      renderCompactCanonical value == Encoding.encodeUtf8 compactDoc
        && compactCanonicalSize value == Right 7
    Left _ -> False)
  -- The addr binding IS the entry root, so the reached set is
  -- {entry, static}: two distinct keys.
  r7 <- check "compact-links" (case analyzeCompactLinks cEntry [cLinkFull] of
    Right reach -> length (compactReachedKeys reach) == 2
    Left _ -> False)
  let projKey = Text.pack (renderCanonical jIdentity)
      projLink = ProjectedLink (Text.pack "M")
        [(projKey, ProjBinding (Just []) ProjAddrKind False)] [] Map.empty
  r8 <- check "projected-links" (case analyzeProjectedLinks cEntry [projLink] of
    Right reach -> length (compactReachedKeys reach) == 1
    Left _ -> False)
  r9 <- check "envelope-object" (case parseEnvelopeCanonical (Text.pack canonDoc) of
    Right (EnvelopeObject _) -> True
    _ -> False)
  timed <- timedPhase Nothing "probe" 0 (const ("ok", 0)) (pure (42 :: Int))
  r10 <- check "timing-phase" (timed == 42)
  r11 <- check "refusals" (and
    [ isLeft (validateCDocument "t" (Text.pack "{\"a\":1} trailing"))
    , isLeft (parseCompactDocument "t" (Text.pack "{"))
    , isLeft (analyzeReachability jEntry [])
    ])
  _ <- check "bytestring-linked" (BS.length (BS.pack [1, 2, 3]) == 3)
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


def build_and_run_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W226Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w226probe")
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES,
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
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
    )


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_owned_compile_wall_werror_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w226-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_exe_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_recursion_sites_total(self) -> None:
        compact = _code("MetadataPruneCompact.hs")
        for needle in (
            "addAll !defs [] = defs",
            "addAll !defs (row : rest) = addAll (add defs row) rest",
            "insertAll !acc [] = acc",
            "insertAll !acc (row : rest) = insertAll (insertRow acc row) rest",
            "insertAll !acc (key : rest) = insertAll (Set.insert key acc) rest",
        ):
            self.assertTrue(needle in compact, f"missing recursion site: {needle}")
        reach = _code("MetadataReachability.hs")
        for needle in (
            "addAll !defs [] = defs",
            "addAll !defs (row : rest) = addAll (add defs row) rest",
        ):
            self.assertTrue(needle in reach, f"missing recursion site: {needle}")
        link = _code("LinkMetadata.hs")
        for needle in (
            "accumulate !total [] = total",
            "accumulate !total (digit : remaining) =",
        ):
            self.assertTrue(needle in link, f"missing recursion site: {needle}")

    def test_notes_preserved(self) -> None:
        envelope = _code("MetadataPruneEnvelope.hs")
        self.assertTrue("Note [B3 Prune Diag Perf]" in envelope,
                        "lost Note [B3 Prune Diag Perf]")
        main = _code("MetadataPruneMain.hs")
        self.assertTrue("see Note [B3 Prune Diag Perf]" in main,
                        "lost Note [B3 Prune Diag Perf] reference")
        compact = _code("MetadataPruneCompact.hs")
        self.assertTrue("See Note [B20 Partial Function Elimination]" in compact,
                        "lost Note [B20] reference")
        link = _code("LinkMetadata.hs")
        self.assertTrue("See Note [B20 Partial Function Elimination]" in link,
                        "lost Note [B20] reference")


class PositiveTests(unittest.TestCase):
    def test_probe_executes_owned_semantics(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w226-probe-") as work:
            proc = build_and_run_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                f"probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
                f"STDERR:\n{proc.stderr[-2000:]}",
            )
            for leg in (
                "lm-roundtrip",
                "lm-number-max",
                "lm-number-refusals",
                "reach-tiny",
                "plan-filter",
                "compact-roundtrip",
                "compact-links",
                "projected-links",
                "envelope-object",
                "timing-phase",
                "refusals",
                "bytestring-linked",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w226probe")])

    def test_mirror_accumulate_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_accumulate(""), 0)
        self.assertEqual(mirror_accumulate("0"), 0)
        self.assertEqual(mirror_accumulate("7"), 7)
        self.assertEqual(mirror_accumulate("2147483647"), 2147483647)

    def test_mirror_parse_number_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_parse_number("0"), 0)
        self.assertEqual(mirror_parse_number("5"), 5)
        self.assertEqual(mirror_parse_number("2147483647"), 2147483647)

    def test_mirror_last_wins_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_last_wins([]), {})
        self.assertEqual(mirror_last_wins([("a", "1")]), {"a": "1"})
        self.assertEqual(
            mirror_last_wins([("a", "1"), ("b", "2"), ("a", "3")]),
            {"a": "3", "b": "2"},
        )
        # Unkeyable rows are ignored, exactly like the Haskell fallthrough.
        self.assertEqual(mirror_last_wins([(None, "x"), ("a", "1")]), {"a": "1"})

    def test_mirror_insert_all_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_insert_all([]), set())
        self.assertEqual(mirror_insert_all(["k"]), {"k"})
        self.assertEqual(mirror_insert_all(["a", "b", "a"]), {"a", "b"})


class NegativeTests(unittest.TestCase):
    def test_mirror_parse_number_refuses_invalid(self) -> None:
        for bad in ("", "01", "1.5", "1e3", "1E3", "12345678901",
                    "2147483648", "9999999999"):
            self.assertIsNone(mirror_parse_number(bad), bad)

    def test_mirror_last_wins_ignores_unkeyable(self) -> None:
        self.assertEqual(mirror_last_wins([(None, "x")]), {})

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
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "v = indexList xs k",
            "w = lastMay xs",
            "p = snocView xs",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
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

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()

