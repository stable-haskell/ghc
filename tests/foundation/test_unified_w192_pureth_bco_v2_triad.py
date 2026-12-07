#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for w192-07 PureTH BCO v2.

Hardens ``native-hs/mstg/PureThBcoV2Eval.hs`` (corrupt-BCO-payload
refusal via ``validateBco`` wired into ``runModule``, fuel-exhaustion
mapping, entry-point naming), ``native-hs/mstg/PureThImpurityGate.hs``
(FFI/escape-family refusal: ``ccall``/``stdcall``, ``performGC``,
``mkWeak``/``StablePtr``, unboxed ``MVar#``/``TVar#``/``fork#``/
``throw#``/``catch#``, ``evaluate``), and
``native-hs/mstg/PureThCasCache.hs`` (epoch-scoped lookup/insert and
stale-key matching so retired-epoch entries deterministically miss),
folding w188-11 (depth bounds, impurity refusals, epoch keying).

CPU-light by design, following
``test_unified_w188_pureth_bco_triad.py``: every check is a static
source property over the three modules (stdlib only, no subprocesses),
plus one strict ``-Wall -Werror`` ``-fno-code`` GHC build leg, so the
suite runs in well under a minute.

* regression: the exact failing-first gaps closed by this slice --
  no ``CorruptBco`` refusal existed (a malformed BCO artifact flowed
  into the interpreter), FFI spellings (``ccall``, ``stdcall``,
  ``performGC``, ``mkWeak``, ``StablePtr``, ``evaluate``, unboxed
  concurrency primops) passed the static gate, the dynamic trace
  classifier had no FFI branch, and stale-epoch entries had no
  scoped lookup/insert/match API.
* positive (+): pure splices, the pure primop/service profile, the
  epoch key shape, deterministic cache keys, and committed
  render/key shapes keep working unchanged.
* negative (-): corrupt payloads, exhausted fuel, every banned FFI
  spelling, empty epoch components, and epoch drift all fail closed
  with a named error or a deterministic miss.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

EVAL_SRC = MSTG / "PureThBcoV2Eval.hs"
GATE_SRC = MSTG / "PureThImpurityGate.hs"
CACHE_SRC = MSTG / "PureThCasCache.hs"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PURE_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "bytestring",
]

# Link-leg options: the strict leg below uses ``-fno-code`` (no link
# step), but any future linked Haskell check that pulls OpenSSL-backed
# hashing on Linux must pass ``-optl-lcrypto`` or fail to link.
LINK_OPTS = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []

# (category, symbol) pairs whose raw-text refusal is owned by the
# whitespace-normalising foreign-spelling pass rather than by a plain
# single-blank substring entry.
FOREIGN_SPELLING_SYMBOLS = {"foreign import", "foreign export"}


def read_module(name: str) -> str:
    return (MSTG / f"{name}.hs").read_text()


def ghc_binary() -> str | None:
    """Repo convention: prefer ``PINNED_GHC`` (9.14), else PATH ``ghc``."""
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def ghc_version(ghc: str) -> tuple[int, ...]:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            capture_output=True, text=True, timeout=60,
        )
        return tuple(int(p) for p in proc.stdout.strip().split(".")[:2])
    except (OSError, ValueError):
        return (0,)


def strip_strings_and_comments(text: str) -> str:
    """Remove line comments and string literals for code-position scans."""
    out = []
    for line in text.splitlines():
        code = line.split("--")[0]
        code = re.sub(r'"(?:\\.|[^"\\])*"', '""', code)
        out.append(code)
    return "\n".join(out)


def table_entries(source: str, table: str) -> list[tuple[str, str, str]]:
    """Parse one-per-line ``(Cat, "sym", "remedy")`` entries of a table."""
    lines = source.splitlines()
    start = next(i for i, l in enumerate(lines) if l.startswith(table + " ="))
    entries = []
    for line in lines[start + 1:]:
        if line.startswith("  ]"):
            break
        m = re.match(r'\s*[\[, ]*\(\s*(Cat\w+)\s*,\s*"((?:[^"\\]|\\.)*)"', line)
        if m:
            entries.append((m.group(1), m.group(2), line.strip()))
    return entries


# FFI/escape spellings this slice adds to both the static name table
# and the raw-text table (``#``-suffixed primops are covered in raw text
# by their unsuffixed superstring, which the mirror test accepts).
NEW_V2_SYMBOLS = [
    "ccall",
    "stdcall",
    "performGC",
    "mkWeak",
    "mkWeak#",
    "StablePtr",
    "MutVar#",
    "MVar#",
    "TVar#",
    "fork#",
    "throw#",
    "catch#",
    "evaluate",
]


class W192Regression(unittest.TestCase):
    """Failing-first reproducers for the defects this slice repairs."""

    @classmethod
    def setUpClass(cls):
        cls.eval = EVAL_SRC.read_text()
        cls.gate = GATE_SRC.read_text()
        cls.cache = CACHE_SRC.read_text()
        cls.names = {
            sym for _, sym, _ in table_entries(cls.gate, "bannedNames")
        }
        cls.raw = {sym for _, sym, _ in table_entries(
            cls.gate, "bannedSubstrings")}

    def test_corrupt_bco_refused(self):
        """A malformed BCO artifact is refused before interpretation:
        named ``CorruptBco`` constructor, ``validateBco`` validator,
        and wiring in ``runModule``. Pre-hardening, the compiled
        artifact flowed straight into ``runFunction`` with no payload
        validation."""
        for pin in ("CorruptBco String",
                    "validateBco :: BcoV2Module -> Either SpliceError ()",
                    "BCOv2 payload rejected: ",
                    "spliceEntryName",
                    "case validateBco bco of"):
            self.assertIn(pin, self.eval, pin)

    def test_ffi_escapes_refused_by_name(self):
        """FFI and escape-family spellings are refused by the static
        name scan. Pre-hardening, ``ccall``/``stdcall`` foreign calling
        conventions, ``performGC``, weak-pointer forgery (``mkWeak``,
        ``StablePtr``), unboxed concurrency primops, and ``evaluate``
        passed the gate."""
        for sym in NEW_V2_SYMBOLS:
            self.assertIn(sym, self.names, sym)

    def test_ffi_escapes_refused_in_raw(self):
        """Raw quote bodies refuse the same FFI spellings (``#``
        primops covered by their unsuffixed superstring)."""
        for sym in NEW_V2_SYMBOLS:
            covered = sym in self.raw or any(
                sym == r or r in sym for r in self.raw)
            self.assertTrue(covered, sym)

    def test_mirror_discipline_holds_for_v2_symbols(self):
        """Every statically refused symbol (old and new) is also refused
        inside raw quote bodies, where name resolution cannot see."""
        uncovered = {
            sym
            for sym in self.names
            if sym not in self.raw
            and sym not in FOREIGN_SPELLING_SYMBOLS
            and not any(sym == r or r in sym for r in self.raw)
        }
        self.assertEqual(set(), uncovered)

    def test_dynamic_trace_names_ffi_category(self):
        """The eval-trace classifier names the FFI family precisely
        (``CatForeignImport``) instead of falling through to the
        generic refusal."""
        for sym in ("ccall", "stdcall"):
            self.assertIn('"%s"' % sym, self.gate, sym)
        self.assertIn("CatForeignImport", self.gate)
        self.assertIn('"ccall" `isInfixOf` s || "stdcall" `isInfixOf` s = CatForeignImport',
                      self.gate)
        self.assertIn('"mkWeak" `isInfixOf` s || "StablePtr" `isInfixOf` s = CatForeignPtr',
                      self.gate)

    def test_epoch_scoped_api_wired(self):
        """Stale-epoch entries are unreachable by construction:
        epoch-scoped lookup/insert plus a key-matching predicate.
        Pre-hardening, only raw ``epochSpliceKey`` existed with no
        scoped cache API, so callers could mix epochs by hand."""
        for pin in ("cacheLookupEpoch :: Epoch -> Exp -> ReifyEnv -> SpliceCache -> Maybe CasEntry",
                    "cacheInsertEpoch :: Epoch -> Exp -> ReifyEnv -> CasEntry -> SpliceCache -> SpliceCache",
                    "matchesEpoch :: Epoch -> Exp -> ReifyEnv -> CasKey -> Bool",
                    "epochSpliceKey epoch e env == k"):
            self.assertIn(pin, self.cache, pin)

    def test_w188_fold_preserved(self):
        """The folded w188-11 hardening is still present: depth bound,
        impurity core, and epoch keying."""
        for pin in ("ecMaxDepth = 256",
                    "SpliceTooDeep Int Int",
                    "expDepth :: Exp -> Int",
                    "checkBounds :: EvalConfig -> Exp -> Either SpliceError ()",
                    "unsafeDupableInterleaveIO",
                    "RealWorld",
                    "mkEpoch :: String -> String -> String -> Either EpochError Epoch",
                    "epochSpliceKey :: Epoch -> Exp -> ReifyEnv -> CasKey"):
            hay = self.eval + self.gate + self.cache
            self.assertIn(pin, hay, pin)

    def test_foldl_spelling_dual_version_clean(self):
        """Task constraint: any ``foldl'`` in owned code must use the
        qualified spelling (bare ``foldl'`` is Prelude-only on base
        >= 4.20 and breaks GHC 9.8.4 ``-Werror`` builds). Only the
        sanctioned ``import qualified Data.List (foldl')`` and
        ``Data.List.foldl'`` uses are allowed."""
        bad: list[str] = []
        owned = (("PureThBcoV2Eval", self.eval),
                 ("PureThImpurityGate", self.gate),
                 ("PureThCasCache", self.cache))
        for name, src in owned:
            code = strip_strings_and_comments(src)
            for i, line in enumerate(code.splitlines(), 1):
                if re.search(
                    r"^\s*import\s+qualified\s+Data\.List\s+\(foldl'\)",
                    line,
                ):
                    continue
                for m in re.finditer(r"foldl'", line):
                    at = m.start()
                    if at >= len("Data.List.") and line[
                        at - len("Data.List."):at
                    ] == "Data.List.":
                        continue
                    bad.append("%s.hs:%d: %s" % (name, i, line.strip()))
        self.assertEqual([], bad)

    def test_strict_build_clean(self):
        """The three hardened modules compile strict ``-Wall -Werror``
        clean. Uses ``PINNED_GHC`` (9.14) when set, else PATH ``ghc``;
        GHC < 9.10 is skipped: the pre-existing
        ``native-hs/codegen/BcoV2Interp.hs`` bare-``foldl'`` use (base
        >= 4.20 Prelude only) cannot compile there, and that file is
        outside this slice's owned paths."""
        ghc = ghc_binary()
        if ghc is None:
            self.skipTest("no GHC available (run inside nix develop)")
        if ghc_version(ghc) < (9, 10):
            self.skipTest(
                "GHC predates the base-4.20 Prelude foldl'; "
                "BcoV2Interp.hs needs the pinned 9.14 toolchain")
        proc = subprocess.run(
            [ghc, "--make", "-fno-code", *STRICT_FLAGS, *PURE_PKGS,
             *LINK_OPTS,
             "-inative-hs/mstg", "-inative-hs/codegen", "-inative-hs/jstg",
             str(EVAL_SRC), str(GATE_SRC), str(CACHE_SRC)],
            cwd=ROOT, capture_output=True, text=True, timeout=900,
        )
        self.assertEqual(proc.returncode, 0,
                         "strict build failed:\n%s\n%s"
                         % (proc.stdout, proc.stderr))


class W192Positive(unittest.TestCase):
    """Valid pure behaviour keeps working after hardening."""

    @classmethod
    def setUpClass(cls):
        cls.eval = EVAL_SRC.read_text()
        cls.gate = GATE_SRC.read_text()
        cls.cache = CACHE_SRC.read_text()

    def test_default_config_stable(self):
        """Fuel default is untouched; the depth bound is additive; the
        splice entry keeps its corpus name."""
        self.assertIn("ecFuel = 100000", self.eval)
        self.assertIn("ecMaxDepth = 256", self.eval)
        self.assertIn('ecTarget = "jvm-unknown-java25-ghc"', self.eval)
        self.assertIn('spliceEntryName = "spliceMain"', self.eval)

    def test_epoch_key_shape_unchanged(self):
        """Epoch-scoped keys keep the committed two-64-hex shape, so
        ``renderKey`` and epoch-agnostic tooling keep working; the
        scoped API reuses the same ``epochSpliceKey`` construction."""
        for pin in ("ckExprHash = hexOf (epochFingerprint epoch",
                    "ckEnvHash = hexOf (epochFingerprint epoch",
                    'renderKey k = ckExprHash k ++ ":" ++ ckEnvHash k'):
            self.assertIn(pin, self.cache, pin)
        self.assertIn("spliceKey :: Exp -> ReifyEnv -> CasKey", self.cache)
        self.assertIn("epochSpliceKey epoch e env", self.cache)

    def test_pure_profile_disjoint_from_banned(self):
        """Pure primops/services never overlap the extended tables."""
        names = {s for _, s, _ in table_entries(self.gate, "bannedNames")}
        raw = {s for _, s, _ in table_entries(self.gate, "bannedSubstrings")}
        primops = re.search(r"purePrimops =\n((?:  .*\n)+)", self.gate)
        self.assertIsNotNone(primops)
        assert primops is not None
        for prim in re.findall(r'"([^"]+)"', primops.group(1)):
            self.assertNotIn(prim, names, prim)
            self.assertNotIn(prim, raw, prim)
        self.assertIn('pureServices = ["maskInt"]', self.gate)

    def test_gate_categories_stable(self):
        """No new diagnostic category: the FFI additions reuse the
        committed ``CatForeignImport``/``CatForeignPtr``/``CatRunIO``
        contract."""
        raw = table_entries(self.gate, "bannedSubstrings")
        cats = {cat for cat, _, _ in raw}
        expected = {
            "CatRunIO", "CatFileIO", "CatDirIO", "CatEnvIO", "CatClockIO",
            "CatNetworkIO", "CatProcessIO", "CatForeignImport",
            "CatForeignPtr", "CatStorable",
            "CatWordSizeProbe", "CatEndiannessProbe", "CatSystemInfo",
            "CatIservRpc", "CatUnsafePerform",
        }
        self.assertEqual(expected, cats)

    def test_clean_fixtures_stay_clean(self):
        """Committed clean raw bodies gain no hits under the extended
        raw table (no over-broad refusal)."""
        raw = [s for _, s, _ in table_entries(self.gate, "bannedSubstrings")]
        clean_bodies = [
            "1 + 2", "f x", "6 * 7", "6 * 7 + 1", "2 + 3", "10 - 4",
            "7 *# 6", "negate 5 + 48", "10 quot 3",
            "f :: Int; f x = x", "Int -> Bool",
            "select 1", "a+b", "https://x", "{x}", "x", "SELECT 1",
        ]
        for body in clean_bodies:
            hits = [s for s in raw if s in body]
            self.assertEqual([], hits, body)

    def test_no_partial_prelude_in_new_code(self):
        """INV-QUAL-004: the new code adds no partial ``head``/
        ``tail``/``fromJust``/``read``, ``!!``, or ``error``."""
        allow = re.compile(r"\b(tails|tailAfter)\b")
        for name, src in (("PureThBcoV2Eval", self.eval),
                          ("PureThImpurityGate", self.gate),
                          ("PureThCasCache", self.cache)):
            code = strip_strings_and_comments(src)
            for i, line in enumerate(code.splitlines(), 1):
                if allow.search(line):
                    continue
                for pat in (r"\bhead\b", r"\btail\b", r"\bread\b",
                            r"\bfromJust\b", r"\berror\b"):
                    self.assertIsNone(
                        re.search(pat, line), f"{name}.hs:{i}: {line.strip()}")
                self.assertNotIn("!!", line, f"{name}.hs:{i}")


class W192Negative(unittest.TestCase):
    """Adversarial inputs fail closed."""

    @classmethod
    def setUpClass(cls):
        cls.eval = EVAL_SRC.read_text()
        cls.gate = GATE_SRC.read_text()
        cls.cache = CACHE_SRC.read_text()
        cls.names = table_entries(cls.gate, "bannedNames")
        cls.raw = table_entries(cls.gate, "bannedSubstrings")

    def test_corrupt_payloads_refused_before_interp(self):
        """Empty function tables and structurally invalid modules are
        refused with ``CorruptBco`` before the interpreter sees them;
        fuel exhaustion still maps deterministically."""
        for pin in ("null (modFuns bco)",
                    "empty function table",
                    "case validateModule bco of",
                    "Left OutOfFuel -> Left (FuelExhausted (ecFuel cfg))"):
            self.assertIn(pin, self.eval, pin)

    def test_known_ffi_escapes_refused_by_name(self):
        names = {s for _, s, _ in self.names}
        for sym in NEW_V2_SYMBOLS:
            self.assertIn(sym, names, sym)
        for sym in ("unsafePerformIO", "unsafeDupablePerformIO",
                    "unsafeInterleaveIO", "unsafeDupableInterleaveIO",
                    "runIO", "iserv", "dlopen", "sizeOf", "peek", "Ptr"):
            self.assertIn(sym, names, sym)

    def test_known_ffi_escapes_refused_in_raw(self):
        raw = {s for _, s, _ in self.raw}
        for sym in ("ccall", "stdcall", "performGC", "mkWeak",
                    "StablePtr", "MutVar#", "MVar#", "TVar#",
                    "fork#", "throw#", "catch#", "evaluate"):
            self.assertIn(sym, raw, sym)

    def test_empty_epoch_components_refused(self):
        """No entry can be keyed under a weakly specified epoch
        (folded w188-11 contract)."""
        for pin in ("null compiler = Left EmptyCompilerFingerprint",
                    "null rts = Left EmptyRtsFingerprint",
                    "null codegen = Left EmptyCodegenFingerprint"):
            self.assertIn(pin, self.cache, pin)

    def test_stale_epoch_keys_miss_by_construction(self):
        """Scoped lookup recomputes the epoch key (so a retired epoch
        deterministically misses), scoped insert keys under the live
        epoch, and the predicate compares against the live key."""
        for pin in ("cacheLookupEpoch epoch e env",
                    "cacheInsertEpoch epoch e env",
                    "epochSpliceKey epoch e env",
                    "frame part = show (length part) ++ \":\" ++ part"):
            self.assertIn(pin, self.cache, pin)


if __name__ == "__main__":
    unittest.main()
