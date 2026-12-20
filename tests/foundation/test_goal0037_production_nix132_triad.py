#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned Nix fixture hashes, signatures and canonical encoding for Pixel C companions."""
from __future__ import annotations
import copy, hashlib, json, os, re, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HEX64, IDENT = re.compile(r"^[0-9a-f]{64}$"), re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")
_SIX = r"(?:int(?:8|16|32|64)|uint(?:8|16|32))"
SIG = re.compile(r"^((?:void|(?:int(?:8|16|32|64)|u?intptr)(?:,(?:int(?:8|16|32|64)|u?intptr)){0,7})->void|" + _SIX + r"(?:," + _SIX + r"){0,9}->" + _SIX + r"|uint8\*->uint8|void\*\*->uint8|void->int64)$")
# Fixture data (provisioned inputs, mirrored in the derivation allowlist).
EXPECT_SOURCES = {"T23034_c.c": "cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953", "T23034.h": "c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c"}
EXPECT_SYMBOLS = {"t_printf": "int64,int32,int16,int8->void"}
EXPECT2_SOURCES = {"T22012_c.c": "728c7c70faf90bb594b116d7a072354259d5b66df678dac880080a197768d637"}
EXPECT2_SYMBOLS = {"test": "void->void"}
EXPECT2_DIR = "testsuite/tests/rts"
def _prim(src, digest, sym, tok):
    return ({src: digest}, {sym: ",".join([tok] * 10) + "->" + tok})
# (stem, source, sha256, symbol, token) in upstream all.T order.
PRIMFFI = [
    ("PrimFFIInt8_c", "PrimFFIInt8_c.c", "fc5ea7d92f4dcfe47571df10f8aa02c9d9df9a278b2918850b0dd9966f38a3b8", "add_all_int8", "int8"),
    ("PrimFFIWord8_c", "PrimFFIWord8_c.c", "4fd8b636b922bc20f1a52eb8aa55fb48554d70b3820ef17749e2fc3645f29cc2", "add_all_word8", "uint8"),
    ("PrimFFIInt16_c", "PrimFFIInt16_c.c", "a394b5b3d954dbc59bd009e6044cd7971496ea3847b18141abe585a9dfde84de", "add_all_int16", "int16"),
    ("PrimFFIWord16_c", "PrimFFIWord16_c.c", "80233017c3b6f4245570af6f08edb1f44ec2a198e20ff5c9cc0720ee1671a37c", "add_all_word16", "uint16"),
    ("PrimFFIInt32_c", "PrimFFIInt32_c.c", "d93edff152d2a10ae711ab1c65d3fd98e92fbc8321a7c149aacdd63d78220b6e", "add_all_int32", "int32"),
    ("PrimFFIWord32_c", "PrimFFIWord32_c.c", "faa935fe9c660f06c5dda2fe3a72f6d101b4be7194e2f352a76207516d5a5671", "add_all_word32", "uint32"),
]
PRIM_DIR = "testsuite/tests/ffi/should_run"
# Independently hashed from the pinned GHC 9.14.1 source tree.
NULLARY = [
    ("T7040_c", "testsuite/tests/rts", {
        "T7040_c.c": "8430570cea7731ef7d801a1da89b3a24115ea30177bb33df7481582bfeb85e15",
        "T7040_c.h": "997e78e34ff9e3ee7e6ce3ba75fed2582318ae03262ffc0b3565b25e3c137171",
    }, {"printx": "void->void"}),
    ("t25150_c", "testsuite/tests/driver/t25150/dir", {
        "a.c": "16ad2a0bcd308d509166310acd7daa4e1963b5a972f61e0e1c1366e008c8ad17",
    }, {"hello": "void->void"}),
]
# w78: exact pinned input for codeGen:T18527, declared last in
# nix/pixel-c-companions.nix rawLibraries (11th library).
T18527_SOURCES = {"T18527FFI.c": "daf90726c9e1e99594767a030c09dc00298b7ea521218cebc79f8e5c147c928f"}
T18527_SYMBOLS = {"func": "int64,uint32,int64,int64->int64"}
T18527_DIR = "testsuite/tests/codeGen/should_run"
# w116: exact pinned input for ffi:T16650a, declared last in
# nix/pixel-c-companions.nix rawLibraries (12th library), sole carrier
# of the exact pinned pointer signature.
T16650A_SOURCES = {"T16650a_c.c": "705659c70f069503442f44ec21db7563f71f5e7af7aaa3e4b604c334812807ce"}
T16650A_SYMBOLS = {"head_bytearray": "uint8*->uint8"}
T16650A_DIR = "testsuite/tests/ffi/should_run"
# Sibling: exact pinned input for ffi:UnliftedNewtypesByteArrayOffset,
# declared last in nix/pixel-c-companions.nix rawLibraries (13th
# library), second carrier of uint8*->uint8 with the same symbol.
UNLIFTED_SOURCES = {"UnliftedNewtypesByteArrayOffset_c.c": "2266b811a3538988246150692d032e7b5686f51b1c6510b753c3e6929d2d2724"}
UNLIFTED_SYMBOLS = {"head_bytearray": "uint8*->uint8"}
UNLIFTED_DIR = "testsuite/tests/ffi/should_run"
# T16650b/c/d: exact pinned inputs for ffi:T16650b/c/d, declared last
# (14th/15th/16th libraries), sole carriers of void**->uint8 with the
# same symbol.  c/d pinned sources are byte-identical (same hash).
IDENTITY = [
    ("T16650b_c", {"T16650b_c.c": "860fa5e6c3dd9fbce79dc1642066bd914d82ac1731a40ab0ce0050afee004991"}),
    ("T16650c_c", {"T16650c_c.c": "46f9f28e4550c5cfe90e6601ac1a0ae13a2ca85753c0eb51af876fb7047b4506"}),
    ("T16650d_c", {"T16650d_c.c": "46f9f28e4550c5cfe90e6601ac1a0ae13a2ca85753c0eb51af876fb7047b4506"}),
]
IDENTITY_SYMBOLS = {"is_doubleton_homogenous": "void**->uint8"}
IDENTITY_DIR = "testsuite/tests/ffi/should_run"
T1288_SOURCES = {"T1288_c.c": "d410f79d67f6b5fd8825427891e92f532a754c5588641873d9a95cd179083dc4"}
T1288_SYMBOLS = {"test": "int32->void"}
T1288_DIR = "testsuite/tests/ffi/should_run"
T11983_DIR = "testsuite/tests/ffi/should_compile"
T11983_SOURCES = {
    "T11983.c": "6a05e9953d910a7db4c8ff9c099dd0554d2b8b3bf8947d135ae72e7fb88ee0c7",
    "T11983.h": "330c69788bc25ec25c2cf032f79d8ab43e50d2f4f68df1e85d42692796f34d0a",
}
T11983_SYMBOLS = {"intptr_example": "intptr->void", "uintptr_example": "uintptr->void"}
FFI018_DIR = "testsuite/tests/ffi/should_run"
FFI018_SOURCES = {
    "ffi018_c.c": "b7d9a1043b29ee67caef65db44a3f04f97221104c76db18271670d6103f33289",
    "ffi018.h": "71f6c2e96c600a5f6708ef4bf778ab8b5c92529d3ef807aa38d81811c7250177",
}
FFI018_SYMBOLS = {"f": "void->int64"}
SUFFIX = "-ghc-jvm-pixel-c-companions"


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()

def canonical(data: object) -> bytes:
    return json.dumps(data, sort_keys=True, separators=(",", ":")).encode()

def validate(data: object, base: Path | None) -> dict:
    """Strict shared-contract validator; raises ValueError on any drift."""
    if not isinstance(data, dict) or set(data) != {"version", "libraries"}:
        raise ValueError("top-level keys")
    if data["version"] != 1 or not isinstance(data["libraries"], list) or not data["libraries"]:
        raise ValueError("version/libraries")
    if base is not None:
        # Real provisioned manifest (synthetic cases pass base=None):
        # every image digest must be distinct, as parse_index/Haskell/
        # Java refuse a duplicated image sha256.
        image_shas = [lib.get("sha256") if isinstance(lib, dict) else None
                      for lib in data["libraries"]]
        if len(image_shas) != len(set(map(repr, image_shas))):
            raise ValueError("duplicate image sha256")
    pins = [(EXPECT_SOURCES, EXPECT_SYMBOLS), (EXPECT2_SOURCES, EXPECT2_SYMBOLS)] + [_prim(s, d, y, t) for _, s, d, y, t in PRIMFFI]
    pins.extend((sources, symbols) for _, _, sources, symbols in NULLARY)
    pins.append((T18527_SOURCES, T18527_SYMBOLS))
    pins.append((T16650A_SOURCES, T16650A_SYMBOLS))
    pins.append((UNLIFTED_SOURCES, UNLIFTED_SYMBOLS))
    pins.extend((sources, IDENTITY_SYMBOLS) for _, sources in IDENTITY)
    pins.append((T1288_SOURCES, T1288_SYMBOLS))
    pins.append((T11983_SOURCES, T11983_SYMBOLS))
    pins.append((FFI018_SOURCES, FFI018_SYMBOLS))
    for lib, (sources, symbols) in zip(data["libraries"], pins[:len(data["libraries"])], strict=True):
        if lib.get("sources") != sources or lib.get("symbols") != symbols:
            raise ValueError("changed pinned inputs")
        if set(lib) != {"sources", "image", "sha256", "symbols"}:
            raise ValueError("library keys")
        if not lib["sources"] or not lib["symbols"]:
            raise ValueError("empty sources/symbols")
        if sum(n.endswith(".c") for n in lib["sources"]) != 1:
            raise ValueError("exactly one .c source")
        for name, digest in lib["sources"].items():
            if not re.fullmatch(r"[A-Za-z0-9_.-]+", name) or not HEX64.match(str(digest)):
                raise ValueError("source name/hash")
        if not re.fullmatch(r"[A-Za-z0-9_.-]+\.(dylib|so)", lib["image"]):
            raise ValueError("image basename")
        if not HEX64.match(str(lib["sha256"])):
            raise ValueError("image sha256")
        for sym, sig in lib["symbols"].items():
            if not IDENT.match(sym) or not SIG.match(str(sig)):
                raise ValueError("symbol signature")
        if base is not None and sha256(base / lib["image"]) != lib["sha256"]:
            raise ValueError("stale image hash")
    return data

def find_manifest() -> Path | None:
    env = os.environ.get("GHC_JVM_TEST_C_INDEX")
    if env:
        return Path(env)
    cands = sorted(Path("/nix/store").glob(f"*{SUFFIX}/manifest.json")) if Path("/nix/store").is_dir() else []
    # A Nix store may also contain the legacy two- and eight-image
    # outputs. Store hash order does not identify the current derivation.
    # Select by image presence only, leaving all manifest checks below.
    for path in reversed(cands):
        if all(any((path.parent / (stem + suffix)).is_file() for suffix in (".so", ".dylib"))
               for stem, _, _, _ in NULLARY):
            return path
    return cands[-1] if cands else None

class WiringTest(unittest.TestCase):
    def test_regression_derivation_and_flake_wiring(self):
        nix = (ROOT / "nix/pixel-c-companions.nix").read_text()
        flake = (ROOT / "flake.nix").read_text()
        for needle in ("stdenv.cc", "sha256sum -c", "_Static_assert",
                       "Werror=incompatible-pointer-types", "postFixup",
                       'name = "ghc-jvm-pixel-c-companions"',
                       *EXPECT_SOURCES.values(), '"t_printf" = "int64,int32,int16,int8->void"'):
            self.assertIn(needle, nix)
        for forbidden in ("fetchurl", "fetchgit", "curl ", "wget "):
            self.assertNotIn(forbidden, nix)
        for bad in ("lib.assertMsg", "dontUnpackPhase", '{"version":1,"libraries":[', '"sources":%s,"image":', "lib.generators.toJSON"):
            self.assertNotIn(bad, nix)
        for needle in ("builtins.toJSON", "dontUnpack = true", "-dynamiclib", "isDarwin", "concatStringsSep"):
            self.assertIn(needle, nix)
        for needle in ("#include <stdint.h>", "stdintTypes", "resultOf", "uint8_t", PRIM_DIR):
            self.assertIn(needle, nix)
        last = nix.index('"T22012_c.c"')
        self.assertLess(nix.index('"T23034_c.c"'), last)
        for stem, src, digest, sym, tok in PRIMFFI:
            sig = ",".join([tok] * 10) + "->" + tok
            for needle in (stem, '"' + src + '"', digest, '"' + sym + '" = "' + sig + '"'):
                self.assertIn(needle, nix)
            at = nix.index('"' + src + '"')
            self.assertGreater(at, last, src)
            last = at
        self.assertLess(nix.index("installPhase ="), nix.index("postFixup = ''")); self.assertLess(nix.index("postFixup = ''"), nix.index("installCheckPhase ="))
        synth = {"version": 1, "libraries": [{"sources": EXPECT_SOURCES, "image": "T23034_c.dylib", "sha256": "0" * 64, "symbols": EXPECT_SYMBOLS}]}
        self.assertEqual(canonical(synth), b'{"libraries":[{"image":"T23034_c.dylib","sha256":"' + b"0" * 64 + b'","sources":{"T23034.h":"c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c","T23034_c.c":"cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953"},"symbols":{"t_printf":"int64,int32,int16,int8->void"}}],"version":1}')
        synth2 = {"version": 1, "libraries": [synth["libraries"][0], {"sources": EXPECT2_SOURCES, "image": "T22012_c.dylib", "sha256": "1" * 64, "symbols": EXPECT2_SYMBOLS}]}
        self.assertEqual(canonical(synth2), b'{"libraries":[{"image":"T23034_c.dylib","sha256":"' + b"0" * 64 + b'","sources":{"T23034.h":"c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c","T23034_c.c":"cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953"},"symbols":{"t_printf":"int64,int32,int16,int8->void"}},{"image":"T22012_c.dylib","sha256":"' + b"1" * 64 + b'","sources":{"T22012_c.c":"728c7c70faf90bb594b116d7a072354259d5b66df678dac880080a197768d637"},"symbols":{"test":"void->void"}}],"version":1}')
        validate(synth2, None)
        synth8 = {"version": 1, "libraries": synth2["libraries"] + [
            {"sources": {s: d}, "image": stem + ".dylib", "sha256": "2" * 64,
             "symbols": {y: ",".join([t] * 10) + "->" + t}} for stem, s, d, y, t in PRIMFFI]}
        validate(synth8, None)
        self.assertEqual(len(synth8["libraries"]), 8)
        # Regression (+): the full 11-library manifest (original eight,
        # the two NULLARY w314 entries, and T18527FFI_c last) validates.
        synth11 = {"version": 1, "libraries": synth8["libraries"] + [
            {"sources": sources, "image": stem + ".dylib", "sha256": "3" * 64,
             "symbols": symbols} for stem, _, sources, symbols in NULLARY] + [
            {"sources": T18527_SOURCES, "image": "T18527FFI_c.dylib", "sha256": "4" * 64,
             "symbols": T18527_SYMBOLS}]}
        validate(synth11, None)
        self.assertEqual(len(synth11["libraries"]), 11)
        for needle in ('imageStem = "T18527FFI_c"', '"T18527FFI.c"',
                       T18527_SOURCES["T18527FFI.c"], '"func" = "int64,uint32,int64,int64->int64"'):
            self.assertIn(needle, nix)
        self.assertLess(nix.index('imageStem = "t25150_c"'), nix.index('imageStem = "T18527FFI_c"'))
        # Regression (+): the full 12-library manifest (synth11 plus
        # T16650a_c, then sole uint8*->uint8 carrier) validates.
        self.assertLess(nix.index('imageStem = "T18527FFI_c"'), nix.index('imageStem = "T16650a_c"'))
        synth12 = {"version": 1, "libraries": synth11["libraries"] + [
            {"sources": T16650A_SOURCES, "image": "T16650a_c.dylib", "sha256": "5" * 64,
             "symbols": T16650A_SYMBOLS}]}
        validate(synth12, None)
        self.assertEqual(len(synth12["libraries"]), 12)
        for needle in ('imageStem = "T16650a_c"', '"T16650a_c.c"',
                       T16650A_SOURCES["T16650a_c.c"], '"head_bytearray" = "uint8*->uint8"'):
            self.assertIn(needle, nix)
        # Negative (-): a tampered 12th library refuses fail-closed,
        # including every other pointer spelling.
        for bad_sig in ("uint8->uint8", "void**->uint8", "uint8*->void",
                        "uint8*,uint8->uint8", "addr->uint8"):
            bad12 = copy.deepcopy(synth12)
            bad12["libraries"][11]["symbols"]["head_bytearray"] = bad_sig
            with self.assertRaises(ValueError):
                validate(bad12, None)
        bad12 = copy.deepcopy(synth12)
        bad12["libraries"][11]["sources"]["T16650a_c.c"] = "0" * 64
        with self.assertRaises(ValueError):
            validate(bad12, None)
        # Regression (+): the full 13-library manifest (synth12 plus
        # UnliftedNewtypesByteArrayOffset_c last, second
        # uint8*->uint8 carrier, same symbol, distinct hash) validates.
        self.assertLess(nix.index('imageStem = "T16650a_c"'),
                        nix.index('imageStem = "UnliftedNewtypesByteArrayOffset_c"'))
        synth13 = {"version": 1, "libraries": synth12["libraries"] + [
            {"sources": UNLIFTED_SOURCES, "image": "UnliftedNewtypesByteArrayOffset_c.dylib", "sha256": "6" * 64,
             "symbols": UNLIFTED_SYMBOLS}]}
        validate(synth13, None)
        self.assertEqual(len(synth13["libraries"]), 13)
        for needle in ('imageStem = "UnliftedNewtypesByteArrayOffset_c"',
                       '"UnliftedNewtypesByteArrayOffset_c.c"',
                       UNLIFTED_SOURCES["UnliftedNewtypesByteArrayOffset_c.c"], '"head_bytearray" = "uint8*->uint8"'):
            self.assertIn(needle, nix)
        self.assertEqual(nix.count('"head_bytearray" = "uint8*->uint8"'), 2)
        # Negative (-): a tampered/cross-paired 13th library refuses:
        # bad spellings, the T16650a hash under this name, and an
        # unrelated symbol all change the pinned pair.
        for bad_sig in ("uint8->uint8", "void**->uint8", "uint8*->void",
                        "uint8*,uint8->uint8", "addr->uint8"):
            bad13 = copy.deepcopy(synth13)
            bad13["libraries"][12]["symbols"]["head_bytearray"] = bad_sig
            with self.assertRaises(ValueError):
                validate(bad13, None)
        bad13 = copy.deepcopy(synth13)
        bad13["libraries"][12]["sources"]["UnliftedNewtypesByteArrayOffset_c.c"] = T16650A_SOURCES["T16650a_c.c"]
        with self.assertRaises(ValueError):
            validate(bad13, None)
        bad13 = copy.deepcopy(synth13)
        bad13["libraries"][12]["symbols"] = {"other_head": "uint8*->uint8"}
        with self.assertRaises(ValueError):
            validate(bad13, None)
        # Regression (+): the full 16-library manifest (synth13 plus
        # T16650b/c/d last, void**->uint8 carriers, same symbol,
        # c/d identical hash) validates.
        self.assertLess(nix.index('imageStem = "UnliftedNewtypesByteArrayOffset_c"'),
                        nix.index('imageStem = "T16650b_c"'))
        synth16 = {"version": 1, "libraries": synth13["libraries"] + [
            {"sources": sources, "image": stem + ".dylib", "sha256": "7" * 64,
             "symbols": IDENTITY_SYMBOLS} for stem, sources in IDENTITY]}
        validate(synth16, None)
        self.assertEqual(len(synth16["libraries"]), 16)
        for stem, sources in IDENTITY:
            for needle in ('imageStem = "%s"' % stem, *sources.values(),
                           '"is_doubleton_homogenous" = "void**->uint8"'):
                self.assertIn(needle, nix)
        self.assertEqual(nix.count('"is_doubleton_homogenous" = "void**->uint8"'), 3)
        # Negative (-): tampered 14th/15th/16th libraries refuse:
        # bad spellings, b hash under c name, unrelated symbol.
        for bad_sig in ("uint8->uint8", "void*->uint8", "void***->uint8",
                        "void**->void", "uint8**->uint8", "addr->uint8"):
            for index in (13, 14, 15):
                bad16 = copy.deepcopy(synth16)
                bad16["libraries"][index]["symbols"]["is_doubleton_homogenous"] = bad_sig
                with self.assertRaises(ValueError):
                    validate(bad16, None)
        bad16 = copy.deepcopy(synth16)
        bad16["libraries"][14]["sources"]["T16650c_c.c"] = list(IDENTITY[0][1].values())[0]
        with self.assertRaises(ValueError):
            validate(bad16, None)
        bad16 = copy.deepcopy(synth16)
        bad16["libraries"][15]["symbols"] = {"other_identity": "void**->uint8"}
        with self.assertRaises(ValueError):
            validate(bad16, None)
        # Negative (-): a tampered 11th library refuses fail-closed.
        bad11 = copy.deepcopy(synth11)
        bad11["libraries"][10]["symbols"]["func"] = "int64->int64"
        with self.assertRaises(ValueError):
            validate(bad11, None)
        bad11 = copy.deepcopy(synth11)
        bad11["libraries"][10]["sources"]["T18527FFI.c"] = "0" * 64
        with self.assertRaises(ValueError):
            validate(bad11, None)
        # Regression (+): the full 19-library manifest (synth16 plus
        # T1288_c, T11983_c, then ffi018_c last, sole void->int64
        # carrier) validates.
        self.assertLess(nix.index('imageStem = "T11983_c"'),
                        nix.index('imageStem = "ffi018_c"'))
        synth19 = {"version": 1, "libraries": synth16["libraries"] + [
            {"sources": T1288_SOURCES, "image": "T1288_c.dylib", "sha256": "8" * 64,
             "symbols": T1288_SYMBOLS},
            {"sources": T11983_SOURCES, "image": "T11983_c.dylib", "sha256": "9" * 64,
             "symbols": T11983_SYMBOLS},
            {"sources": FFI018_SOURCES, "image": "ffi018_c.dylib", "sha256": "a" * 64,
             "symbols": FFI018_SYMBOLS}]}
        validate(synth19, None)
        self.assertEqual(len(synth19["libraries"]), 19)
        for needle in ('imageStem = "ffi018_c"', '"ffi018_c.c"', '"ffi018.h"',
                       FFI018_SOURCES["ffi018_c.c"], FFI018_SOURCES["ffi018.h"],
                       '"f" = "void->int64"', "withHsFFI = true",
                       "HsFFI.h", "sizeof(HsInt64) == 8"):
            self.assertIn(needle, nix)
        self.assertEqual(nix.count('"f" = "void->int64"'), 1)
        self.assertIn("${../include/HsFFI.h}", nix)
        self.assertIn("typedef int64_t HsInt64;", (ROOT / "include/HsFFI.h").read_text())
        # Negative (-): a tampered 19th library refuses fail-closed.
        for bad_sig in ("void->uint64", "void->int32", "int64->int64",
                        "->int64", "void,void->int64", "void->void"):
            bad19 = copy.deepcopy(synth19)
            bad19["libraries"][18]["symbols"]["f"] = bad_sig
            with self.assertRaises(ValueError):
                validate(bad19, None)
        for name in FFI018_SOURCES:
            bad19 = copy.deepcopy(synth19)
            bad19["libraries"][18]["sources"][name] = "0" * 64
            with self.assertRaises(ValueError):
                validate(bad19, None)
        bad19 = copy.deepcopy(synth19)
        bad19["libraries"][18]["symbols"] = {"other_f": "void->int64"}
        with self.assertRaises(ValueError):
            validate(bad19, None)
        self.assertIn("pixel-c-companions = pkgs.callPackage", flake)
        self.assertEqual(flake.count("GHC_JVM_TEST_C_INDEX"), 1)
        self.assertIn('GHC_JVM_TEST_C_INDEX = "${pixelCCompanions}/manifest.json"', flake)
        self.assertNotIn("t_printf", flake)  # fixture names stay in data/tests
        # The export lives in the pixel-runner shell only, before `default`.
        self.assertLess(flake.index("GHC_JVM_TEST_C_INDEX"), flake.index("default = pkgs.mkShell"))


class ManifestTest(unittest.TestCase):
    def setUp(self):
        self.manifest = find_manifest()
        if self.manifest is None or not self.manifest.is_file():
            self.skipTest("nix132: build pixel-c-companions first (or use pixel-runner shell)")

    def test_positive_manifest_at_actual_nix_path(self):
        self.assertRegex(self.manifest.parent.name, r"^[0-9a-z]{32}-ghc-jvm-pixel-c-companions$")
        data = validate(json.loads(self.manifest.read_text()), self.manifest.parent)
        self.assertEqual(len(data["libraries"]), 19)
        # Regression (+): all 19 real image digests are distinct (a
        # Linux soname collapse of the pointer pair / identity trio
        # would fail here and at runtime duplicate-sha256 refusal).
        self.assertEqual(len({lib["sha256"] for lib in data["libraries"]}), 19)
        expected = [("T23034_c", EXPECT_SOURCES, EXPECT_SYMBOLS), ("T22012_c", EXPECT2_SOURCES, EXPECT2_SYMBOLS)] + [
            (stem, {s: d}, {y: ",".join([t] * 10) + "->" + t}) for stem, s, d, y, t in PRIMFFI]
        expected.extend((stem, sources, symbols) for stem, _, sources, symbols in NULLARY)
        expected.append(("T18527FFI_c", T18527_SOURCES, T18527_SYMBOLS))
        expected.append(("T16650a_c", T16650A_SOURCES, T16650A_SYMBOLS))
        expected.append(("UnliftedNewtypesByteArrayOffset_c", UNLIFTED_SOURCES, UNLIFTED_SYMBOLS))
        expected.extend((stem, sources, IDENTITY_SYMBOLS) for stem, sources in IDENTITY)
        expected.append(("T1288_c", T1288_SOURCES, T1288_SYMBOLS))
        expected.append(("T11983_c", T11983_SOURCES, T11983_SYMBOLS))
        expected.append(("ffi018_c", FFI018_SOURCES, FFI018_SYMBOLS))
        for lib, (stem, sources, symbols) in zip(data["libraries"], expected, strict=True):
            self.assertEqual(lib["sources"], sources)
            self.assertEqual(lib["symbols"], symbols)
            self.assertIn(lib["image"], (stem + ".dylib", stem + ".so"))
            self.assertEqual(lib["sha256"], sha256(self.manifest.parent / lib["image"]))
        raw = self.manifest.read_bytes(); self.assertEqual(raw, canonical(data)); self.assertFalse(raw.endswith(b"\n"))
        if (src_root := os.environ.get("GHC_JVM_SRC")):
            for name, digest in EXPECT_SOURCES.items(): self.assertEqual(sha256(Path(src_root) / "testsuite/tests/codeGen/should_run" / name), digest, name)
            for name, digest in EXPECT2_SOURCES.items(): self.assertEqual(sha256(Path(src_root) / EXPECT2_DIR / name), digest, name)
            for _, name, digest, _, _ in PRIMFFI: self.assertEqual(sha256(Path(src_root) / PRIM_DIR / name), digest, name)

            for _, directory, sources, _ in NULLARY:
                for name, digest in sources.items():
                    self.assertEqual(sha256(Path(src_root) / directory / name), digest, name)
            for name, digest in T18527_SOURCES.items(): self.assertEqual(sha256(Path(src_root) / T18527_DIR / name), digest, name)
            for name, digest in T16650A_SOURCES.items(): self.assertEqual(sha256(Path(src_root) / T16650A_DIR / name), digest, name)
            for name, digest in UNLIFTED_SOURCES.items(): self.assertEqual(sha256(Path(src_root) / UNLIFTED_DIR / name), digest, name)
            for _, sources in IDENTITY:
                for name, digest in sources.items(): self.assertEqual(sha256(Path(src_root) / IDENTITY_DIR / name), digest, name)

            for name, digest in T11983_SOURCES.items():
                self.assertEqual(sha256(Path(src_root) / T11983_DIR / name), digest, name)
            for name, digest in T1288_SOURCES.items():
                self.assertEqual(sha256(Path(src_root) / T1288_DIR / name), digest, name)
            for name, digest in FFI018_SOURCES.items():
                self.assertEqual(sha256(Path(src_root) / FFI018_DIR / name), digest, name)

    def test_negative_tampered_manifests_refused(self):
        good = json.loads(self.manifest.read_text())
        lib = good["libraries"][0]
        cases = []
        def mutated(fn):
            data = copy.deepcopy(good); fn(data["libraries"][0]); cases.append(data)
        mutated(lambda l: l["sources"].update({"T23034_c.c": "0" * 64}))          # stale source
        mutated(lambda l: l.update(sha256="A" * 64))                              # uppercase hex
        mutated(lambda l: l.update(image="../evil.dylib"))                        # escaping image
        mutated(lambda l: l.update(extra=1))                                      # extra key
        mutated(lambda l: l["symbols"].update(t_printf="uint64,int32,int16,int8->void"))
        mutated(lambda l: l["symbols"].update(t_printf=",".join(["int8"] * 9) + "->void"))
        mutated(lambda l: l["sources"].pop(next(iter(l["sources"]))))             # dropped source
        def mutated2(fn):
            data = copy.deepcopy(good); fn(data["libraries"][1]); cases.append(data)
        mutated2(lambda l: l["sources"].update({"T22012_c.c": "0" * 64}))          # stale T22012 source
        mutated2(lambda l: l["sources"].update({"T22012.h": "0" * 64}))
        for sig in ("->void", "void,int32->void", "int32,void->void", "void,void->void", "void->int64", "VOID->void"):
            mutated2(lambda l: l["symbols"].update(test=sig))
        def mutated3(fn):
            data = copy.deepcopy(good); fn(data["libraries"][2]); cases.append(data)
        mutated3(lambda l: l["sources"].update({"PrimFFIInt8_c.c": "0" * 64}))
        mutated3(lambda l: l["symbols"].update(add_all_int8=",".join(["int8"] * 11) + "->int8"))
        mutated3(lambda l: l["symbols"].update(add_all_int8="uint8->void"))
        mutated3(lambda l: l["symbols"].update(add_all_int8=",".join(["int8"] * 10) + "->uint64"))
        mutated3(lambda l: l["symbols"].update(add_all_int8=",".join(["int8"] * 10) + " ->int8"))
        for index, (_, _, sources, symbols) in enumerate(NULLARY, start=8):
            for filename in sources:
                data = copy.deepcopy(good)
                data["libraries"][index]["sources"][filename] = "0" * 64
                cases.append(data)
            for symbol in symbols:
                data = copy.deepcopy(good)
                data["libraries"][index]["symbols"][symbol] = "int8->void"
                cases.append(data)
        for filename in T18527_SOURCES:
            data = copy.deepcopy(good)
            data["libraries"][10]["sources"][filename] = "0" * 64
            cases.append(data)
        for sig in ("int64->int64", "int64,uint32,int64,int64->uint64",
                    "int64, uint32,int64,int64->int64"):
            data = copy.deepcopy(good)
            data["libraries"][10]["symbols"]["func"] = sig
            cases.append(data)
        for filename in T16650A_SOURCES:
            data = copy.deepcopy(good)
            data["libraries"][11]["sources"][filename] = "0" * 64
            cases.append(data)
        for sig in ("uint8->uint8", "void**->uint8", "uint8*->void",
                    "uint8*,uint8->uint8", "addr->uint8"):
            data = copy.deepcopy(good)
            data["libraries"][11]["symbols"]["head_bytearray"] = sig
            cases.append(data)
        for filename in UNLIFTED_SOURCES:
            data = copy.deepcopy(good)
            data["libraries"][12]["sources"][filename] = "0" * 64
            cases.append(data)
            data = copy.deepcopy(good)  # cross-paired: T16650a hash under this name
            data["libraries"][12]["sources"][filename] = T16650A_SOURCES["T16650a_c.c"]
            cases.append(data)
        for sig in ("uint8->uint8", "void**->uint8", "uint8*->void",
                    "uint8*,uint8->uint8", "addr->uint8"):
            data = copy.deepcopy(good)
            data["libraries"][12]["symbols"]["head_bytearray"] = sig
            cases.append(data)
        data = copy.deepcopy(good)  # duplicate image sha256 across the pair
        data["libraries"][12]["sha256"] = data["libraries"][11]["sha256"]
        cases.append(data)
        # The same C symbol occurs in T22012 with a different arity.
        for field, value in (("sources", {"T1288_c.c": "0" * 64}),
                             ("symbols", {"test": "void->void"})):
            data = copy.deepcopy(good)
            data["libraries"][16][field] = value
            cases.append(data)
        for index, (_, sources) in enumerate(IDENTITY, start=13):
            for filename in sources:
                data = copy.deepcopy(good)
                data["libraries"][index]["sources"][filename] = "0" * 64
                cases.append(data)
            for sig in ("uint8->uint8", "void*->uint8", "void***->uint8",
                        "void**->void", "uint8**->uint8", "addr->uint8"):
                data = copy.deepcopy(good)
                data["libraries"][index]["symbols"]["is_doubleton_homogenous"] = sig
                cases.append(data)
        data = copy.deepcopy(good)  # duplicate image sha256 across identity c/d
        data["libraries"][15]["sha256"] = data["libraries"][14]["sha256"]
        cases.append(data)
        for filename in FFI018_SOURCES:
            data = copy.deepcopy(good)
            data["libraries"][18]["sources"][filename] = "0" * 64
            cases.append(data)
        for sig in ("void->uint64", "void->int32", "int64->int64",
                    "->int64", "void,void->int64", "void->void"):
            data = copy.deepcopy(good)
            data["libraries"][18]["symbols"]["f"] = sig
            cases.append(data)
        data = copy.deepcopy(good)  # duplicate image sha256 across T11983/ffi018
        data["libraries"][18]["sha256"] = data["libraries"][17]["sha256"]
        cases.append(data)
        with tempfile.TemporaryDirectory(prefix="nix132-") as td:
            base = Path(td)
            validate(good, self.manifest.parent)
            for data in cases:
                with self.subTest(data=data), self.assertRaises(ValueError):
                    validate(data, self.manifest.parent)
            (base / lib["image"]).write_bytes(b"stale-image-bytes")
            with self.assertRaisesRegex(ValueError, "stale image hash"):
                validate(good, base)
            bad_version = copy.deepcopy(good); bad_version["version"] = 2
            with self.assertRaises(ValueError):
                validate(bad_version, base)
            for raw in (canonical(good) + b"\n", json.dumps(good).encode(), b'{"version":1,"libraries":[]}'):
                self.assertNotEqual(raw, canonical(good))  # Json.parse refuses: trailing/spaced/unsorted bytes


if __name__ == "__main__":
    unittest.main()
