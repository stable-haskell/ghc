# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PureTH purity-gate and splice-cache hardening.

Scope: ``native-hs/mstg/PureTh*.hs`` (``PureThAst``,
``PureThImpurityGate``, ``PureThReify``, ``PureThDerive``,
``PureThBcoV2Eval``, ``PureThCasCache``, ``PureThCrossTarget``,
``PureThCheck``, ``PureThPipelineCheck``, ``PureThLiveProbe``,
``PureThMain``, ``PureThParser``).

CPU-light by design: every check is a static source property over the
twelve modules (stdlib only, no builds, no subprocesses), so the suite
runs in well under 10s. The properties pin the three hardening slices:

* Fail-closed refusal of impure ``IO``/FFI/filesystem/env/clock escapes
  inside ``PureTH`` evaluation -- including inside raw quote bodies,
  where structural name resolution cannot see, and across arbitrary
  whitespace in ``foreign import``/``foreign export`` spellings.
* Deterministic canonical cache keys: the ``(spliceExpr_H_sem,
  reifiedEnv_H_sem)`` content address never depends on unstable unique
  numbering or unordered traversal.
* Totality (INV-QUAL-004): no partial Prelude calls (``head`` /
  ``tail`` / ``fromJust`` / ``!!`` / ``read``) and no partial ``error``
  in live code paths of these modules.

Regression (failing-first on the pre-hardening tree, green after):

* ``test_raw_table_mirrors_name_table``
* ``test_quote_body_dupable_variants_refused``
* ``test_foreign_import_across_blanks_refused``
* ``test_slice_traverses_nested_decs_and_patterns``
* ``test_no_partial_indexing``
* ``test_no_partial_error``
* ``test_every_category_covered_in_raw`` (the old raw table had no
  ``CatDirIO`` entry at all: its directory probe was filed under
  ``CatFileIO``)

Positive (+): pure splices, blessed quasi-quoters, sandboxed
``qAddDependentFile`` paths, the pure primop/service profile, and the
deterministic cache-key properties keep working.

Negative (-): adversarial ``IO``/FFI/clock/env/network/process escapes,
unknown quasi-quoters, unknown dynamic services, and foreign
declarations fail closed with a named category.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

MODULES = [
    "PureThAst",
    "PureThImpurityGate",
    "PureThReify",
    "PureThDerive",
    "PureThBcoV2Eval",
    "PureThCasCache",
    "PureThCrossTarget",
    "PureThCheck",
    "PureThPipelineCheck",
    "PureThLiveProbe",
    "PureThMain",
    "PureThParser",
]

# (category, symbol) pairs whose raw-text refusal is owned by the
# whitespace-normalising foreign-spelling pass rather than by a plain
# single-blank substring entry.
FOREIGN_SPELLING_SYMBOLS = {"foreign import", "foreign export"}

# Raw-table symbols that intentionally cover several name-table entries
# via substring (e.g. "System.Info" fires for "System.Info.os").
RAW_COVER_SUBSTRINGS = {"System.Info"}


def read_module(name: str) -> str:
    return (MSTG / f"{name}.hs").read_text()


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


class PurityGateRegression(unittest.TestCase):
    """Failing-first reproducers for the defects this slice repairs."""

    @classmethod
    def setUpClass(cls):
        cls.gate = read_module("PureThImpurityGate")
        cls.cache = read_module("PureThCasCache")
        cls.names = {
            sym for _, sym, _ in table_entries(cls.gate, "bannedNames")
        }
        cls.raw = {sym for _, sym, _ in table_entries(cls.gate, "bannedSubstrings")}

    def test_raw_table_mirrors_name_table(self):
        """Every statically refused symbol is also refused inside raw
        quote bodies (where name resolution cannot see)."""
        uncovered = {
            sym
            for sym in self.names
            if sym not in self.raw
            and sym not in FOREIGN_SPELLING_SYMBOLS
            and not any(r in sym for r in RAW_COVER_SUBSTRINGS)
            and not any(sym == r or r in sym for r in self.raw)
        }
        self.assertEqual(set(), uncovered)

    def test_quote_body_dupable_variants_refused(self):
        """``unsafeDupablePerformIO`` / ``unsafeInterleaveIO`` inside a
        ``[| ... |]`` body must refuse: neither contains the plain
        ``unsafePerformIO`` substring, so the raw table needs them."""
        for sym in ("unsafeDupablePerformIO", "unsafeInterleaveIO"):
            self.assertIn(sym, self.raw)
            # Neither is covered by the plain "unsafePerformIO" entry:
            # the match must be on the full variant spelling.
            self.assertNotIn(sym, "unsafePerformIO")

    def test_foreign_import_across_blanks_refused(self):
        """``foreign  import`` / multi-line ``foreign import`` spellings
        in raw text fail closed via whitespace normalisation."""
        self.assertIn("scanForeignSpelling", self.gate)
        self.assertIn("normalizeBlanks = unwords . words", self.gate)
        for sym in ("foreign import", "foreign export"):
            self.assertIn(sym, self.gate)

    def test_slice_traverses_nested_decs_and_patterns(self):
        """Cache slicing must see names hidden in ``let`` bindings,
        clause/match locals, and patterns (``SigP``/``ViewP``/
        ``TypeP``/``ConP``); otherwise a semantic change keeps a stale
        key and a stale splice value is reused."""
        self.assertIn("LetE ds b -> concatMap decFreeNames ds", self.cache)
        self.assertIn("LetS ds -> concatMap decFreeNames ds", self.cache)
        self.assertIn(
            "Clause ps b ds) =\n  concatMap patFreeNames ps ++ bodyNames b"
            " ++ concatMap decFreeNames ds",
            self.cache,
        )
        self.assertIn(
            "Match p b ds) =\n  patFreeNames p ++ bodyNames b"
            " ++ concatMap decFreeNames ds",
            self.cache,
        )
        for arm in (
            "SigP q t -> patFreeNames q ++ typeNames t",
            "ViewP x q -> expNames x ++ patFreeNames q",
            "TypeP t -> typeNames t",
            "ConP n ps -> n : concatMap patFreeNames ps",
        ):
            self.assertIn(arm, self.cache)

    def test_no_partial_indexing(self):
        """No ``!!`` in live code of the twelve modules."""
        for mod in MODULES:
            code = strip_strings_and_comments(read_module(mod))
            hits = [l for l in code.splitlines() if "!!" in l]
            self.assertEqual([], hits, mod)

    def test_no_partial_error(self):
        """No partial ``error`` calls in live code of the twelve modules."""
        for mod in MODULES:
            code = strip_strings_and_comments(read_module(mod))
            hits = [
                l.strip()
                for l in code.splitlines()
                if re.search(r"\berror\b", l)
            ]
            self.assertEqual([], hits, mod)


class PurityGatePositive(unittest.TestCase):
    """Valid pure behaviour keeps working after hardening."""

    def test_blessed_quoters_agree(self):
        gate = read_module("PureThImpurityGate")
        derive = read_module("PureThDerive")
        for quoter in ("sql", "regex", "uri", "fmt"):
            self.assertIn(f'"{quoter}"', gate)
            self.assertIn(f'"{quoter}"', derive)

    def test_sandboxed_dep_path_stays_hermetic(self):
        """In-sandbox ``qAddDependentFile`` registration stays allowed;
        the validator itself is unchanged by this slice."""
        gate = read_module("PureThImpurityGate")
        self.assertIn("isSandboxedDepPath :: String -> Bool", gate)
        self.assertIn("stripSandboxedDeps :: String -> String", gate)
        self.assertIn('not (any (== "..") (splitDepPath p))', gate)
        check = read_module("PureThCheck")
        self.assertIn("sandboxed", check)

    def test_pure_profile_disjoint_from_banned(self):
        """Pure primops/services never overlap the banned tables."""
        gate = read_module("PureThImpurityGate")
        names = {s for _, s, _ in table_entries(gate, "bannedNames")}
        raw = {s for _, s, _ in table_entries(gate, "bannedSubstrings")}
        primops = re.search(r"purePrimops =\n((?:  .*\n)+)", gate)
        self.assertIsNotNone(primops)
        for prim in re.findall(r'"([^"]+)"', primops.group(1)):
            self.assertNotIn(prim, names)
            self.assertNotIn(prim, raw)
        self.assertIn('pureServices = ["maskInt"]', gate)

    def test_cache_key_deterministic(self):
        """Cache keys sort the environment, hash canonically, and use no
        global state; ``newName`` is a pure function of its seed."""
        cache = read_module("PureThCasCache")
        self.assertIn("sortOn fst", cache)
        self.assertIn("hashToHex (hashRaw", cache)
        reify = read_module("PureThReify")
        self.assertIn("newName occurrenceSeed base counter =", reify)
        for mod, src in (
            ("PureThReify", reify),
            ("PureThCasCache", cache),
            ("PureThAst", read_module("PureThAst")),
        ):
            code = strip_strings_and_comments(src)
            self.assertNotIn("IORef", code, mod)
            self.assertNotIn("unsafe", code, mod)

    def test_clean_fixtures_have_no_banned_substring(self):
        """Pinned clean raw bodies stay gate-clean under the extended
        raw table (no over-broad refusal)."""
        gate = read_module("PureThImpurityGate")
        raw = [s for _, s, _ in table_entries(gate, "bannedSubstrings")]
        clean_bodies = [
            "1 + 2", "f x", "6 * 7", "6 * 7 + 1", "2 + 3", "10 - 4",
            "7 *# 6", "negate 5 + 48", "10 quot 3",
            "f :: Int; f x = x", "Int -> Bool",
            "select 1", "a+b", "https://x", "{x}", "x",
        ]
        for body in clean_bodies:
            hits = [s for s in raw if s in body]
            self.assertEqual([], hits, body)

    def test_no_partial_prelude_in_scope(self):
        """INV-QUAL-004: no partial ``head``/``tail``/``fromJust``/
        ``read`` in code positions (locals like ``tails``/``tailAfter``
        and string literals excluded)."""
        allow = re.compile(
            r"\b(tails|headTypeNames|tailAfter|readFile|already|header|Header)\b"
        )
        pats = [r"\bhead\b", r"\btail\b", r"\bread\b", r"\bfromJust\b"]
        for mod in MODULES:
            code = strip_strings_and_comments(read_module(mod))
            for i, line in enumerate(code.splitlines(), 1):
                if allow.search(line):
                    continue
                for pat in pats:
                    self.assertIsNone(
                        re.search(pat, line), f"{mod}.hs:{i}: {line.strip()}"
                    )


class PurityGateNegative(unittest.TestCase):
    """Adversarial escapes fail closed with a named category."""

    @classmethod
    def setUpClass(cls):
        cls.gate = read_module("PureThImpurityGate")
        cls.names = table_entries(cls.gate, "bannedNames")
        cls.raw = table_entries(cls.gate, "bannedSubstrings")

    def test_every_category_covered_in_raw(self):
        cats = {cat for cat, _, _ in self.raw}
        expected = {
            "CatRunIO", "CatFileIO", "CatDirIO", "CatEnvIO", "CatClockIO",
            "CatNetworkIO", "CatProcessIO", "CatForeignPtr", "CatStorable",
            "CatWordSizeProbe", "CatEndiannessProbe", "CatSystemInfo",
            "CatIservRpc", "CatUnsafePerform",
        }
        self.assertTrue(expected <= cats, expected - cats)
        self.assertIn("CatForeignImport", self.gate)  # via scanForeignSpelling

    def test_unknown_dynamic_service_refused(self):
        """The eval-trace classifier defaults to ``CatRunIO`` refusal."""
        self.assertIn("otherwise = CatRunIO", self.gate)
        for marker in (
            "MutVar", "ByteArray", "MVar", "TVar", "STM",
            "fork", "catch", "mask", "throw",
        ):
            self.assertIn(f'"{marker}"', self.gate)

    def test_unknown_quasi_quoter_refused(self):
        self.assertIn("| otherwise =", self.gate)
        derive = read_module("PureThDerive")
        self.assertIn("Left (\"unknown quasi-quoter: \"", derive)

    def test_foreign_declarations_always_refused(self):
        self.assertIn("ImportF _ _ _ n _ ->", self.gate)
        self.assertIn("ExportF _ _ n _ ->", self.gate)

    def test_known_escapes_refused_by_name(self):
        names = {s for _, s, _ in self.names}
        for sym in (
            "runIO", "qRunIO", "runQ", "unsafePerformIO",
            "unsafeDupablePerformIO", "unsafeInterleaveIO",
            "getEnv", "setEnv", "getCurrentTime", "getCPUTime",
            "readProcess", "callProcess", "socket", "connect",
            "readFile", "writeFile", "getCurrentDirectory",
            "sizeOf", "peek", "poke", "bitSize", "wordSizeAsInt",
            "getSystemEndianness", "targetByteOrder", "iserv",
            "dlopen", "dlsym", "Foreign.ForeignPtr", "Ptr", "Addr#",
        ):
            self.assertIn(sym, names, sym)


if __name__ == "__main__":
    unittest.main()
