#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 cprimffi-nix triad: six pinned PrimFFI C companions in Nix.

Regression: before this slice the derivation provisioned only T23034
and T22012, and the old void-only grammar refused every PrimFFI shape
(10 same-width parameters, a non-void result, uint8/16/32 lanes), so
no manifest could ever declare add_all_int/word{8,16,32}.
Positive (+): the derivation allowlists exactly the six upstream
ffi/should_run companions after the legacy pair, in all.T order, with
their pinned sha256 hashes, and the authenticated stdint.h probe binds
each staged definition to its exact value-returning pointer type.
Negative (-): 11 parameters, uint64/int64 lanes, a uint parameter with
a void result, spaced/ept arrows, a void result in the new grammar
and tampered pinned hashes all refuse.  No Nix/compiler execution
here; the coordinator builds the manifest derivation.
"""
from __future__ import annotations
import copy, hashlib, json, re, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HEX64, IDENT = re.compile(r"^[0-9a-f]{64}$"), re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")
OLD_SIG = re.compile(r"^(void|int(?:8|16|32|64)(?:,int(?:8|16|32|64)){0,7})->void$")
SIX = r"(?:int(?:8|16|32)|uint(?:8|16|32))"
NEW_SIG = re.compile(rf"^{SIX}(?:,{SIX}){{0,9}}->{SIX}$")
# Fixture data (provisioned inputs, mirrored in the derivation allowlist).
LEGACY = [({"T23034_c.c": "cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953",
            "T23034.h": "c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c"},
           {"t_printf": "int64,int32,int16,int8->void"}),
          ({"T22012_c.c": "728c7c70faf90bb594b116d7a072354259d5b66df678dac880080a197768d637"},
           {"test": "void->void"})]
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


def sig_of(token: str) -> str:
    return ",".join([token] * 10) + "->" + token


def canonical(data: object) -> bytes:
    return json.dumps(data, sort_keys=True, separators=(",", ":")).encode()


def validate(data: object) -> dict:
    """Strict shared-contract validator for the extended grammar."""
    if not isinstance(data, dict) or set(data) != {"version", "libraries"}:
        raise ValueError("top-level keys")
    if data["version"] != 1 or not isinstance(data["libraries"], list) or not data["libraries"]:
        raise ValueError("version/libraries")
    pins = LEGACY + [({src: digest}, {sym: sig_of(tok)})
                     for _, src, digest, sym, tok in PRIMFFI]
    if len(pins) < len(data["libraries"]):
        raise ValueError("too many libraries")
    for lib, (sources, symbols) in zip(data["libraries"], pins[:len(data["libraries"])]):
        if lib.get("sources") != sources or lib.get("symbols") != symbols:
            raise ValueError("changed pinned inputs")
        if set(lib) != {"sources", "image", "sha256", "symbols"}:
            raise ValueError("library keys")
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
            if not IDENT.match(sym) or not (OLD_SIG.match(str(sig)) or NEW_SIG.match(str(sig))):
                raise ValueError("symbol signature")
    return data


def rows():
    out = [{"sources": s, "image": i, "sha256": "0" * 64, "symbols": y}
           for (s, y), i in zip(LEGACY, ("T23034_c.dylib", "T22012_c.dylib"))]
    out += [{"sources": {src: digest}, "image": stem + ".dylib", "sha256": "0" * 64,
             "symbols": {sym: sig_of(tok)}} for stem, src, digest, sym, tok in PRIMFFI]
    return out


class RegressionTest(unittest.TestCase):
    def test_regression_old_grammar_and_derivation_refused_primffi(self):
        # Failed before this slice: every PrimFFI signature fell outside
        # the sole void-result grammar, and no manifest could declare
        # any add_all_* companion.
        for _, _, _, sym, tok in PRIMFFI:
            self.assertIsNone(OLD_SIG.match(sig_of(tok)), sym)
        nix = (ROOT / "nix/pixel-c-companions.nix").read_text()
        self.assertIn('"add_all_int8" = "' + sig_of("int8") + '"', nix)


class PositiveTest(unittest.TestCase):
    def test_derivation_pins_order_and_stdint_probe(self):
        nix = (ROOT / "nix/pixel-c-companions.nix").read_text()
        for needle in ("#include <stdint.h>", "uint8", "uint16", "uint32",
                       "int8_t", "uint8_t", "resultOf", PRIM_DIR):
            self.assertIn(needle, nix)
        last = nix.index('"T22012_c.c"')
        self.assertLess(nix.index('"T23034_c.c"'), last)
        for stem, src, digest, sym, tok in PRIMFFI:
            for needle in (stem, '"' + src + '"', digest, f'"{sym}" = "{sig_of(tok)}"'):
                self.assertIn(needle, nix)
            at = nix.index('"' + src + '"')
            self.assertGreater(at, last, src)
            last = at
        self.assertEqual(nix.count("-std=c11"), 2)

    def test_canonical_eight_library_manifest_validates(self):
        data = {"version": 1, "libraries": rows()}
        validate(data)
        raw = canonical(data)
        self.assertEqual(json.loads(raw), data)
        self.assertFalse(raw.endswith(b"\n"))
        self.assertEqual(len(data["libraries"]), 8)


class NegativeTest(unittest.TestCase):
    def test_bad_value_signatures_refused(self):
        for bad in (",".join(["int8"] * 11) + "->int8",
                    ",".join(["uint8"] * 10) + "->void",
                    ",".join(["uint64"] * 10) + "->uint64",
                    ",".join(["int8"] * 10) + "->int64",
                    ",".join(["int8"] * 10) + " ->int8",
                    ",".join(["int8"] * 10) + "-> int8",
                    "int8, int8->int8", "->int8", "int8->", ",".join(["int16"] * 10) + "->VOID"):
            with self.subTest(sig=bad):
                self.assertIsNone(NEW_SIG.match(bad))
                self.assertIsNone(OLD_SIG.match(bad))

    def test_tampered_manifests_refused(self):
        good = {"version": 1, "libraries": rows()}
        cases = []
        def mutated(fn):
            data = copy.deepcopy(good); fn(data["libraries"][2]); cases.append(data)
        mutated(lambda l: l["sources"].update({"PrimFFIInt8_c.c": "0" * 64}))
        mutated(lambda l: l["symbols"].update(add_all_int8=",".join(["int8"] * 11) + "->int8"))
        mutated(lambda l: l["symbols"].update(add_all_int8="uint8->void"))
        mutated(lambda l: l["symbols"].update(add_all_int8=sig_of("int8").replace("->int8", "->uint64")))
        mutated(lambda l: l.update(image="../evil.dylib"))
        def mutated_last(fn):
            data = copy.deepcopy(good); fn(data["libraries"][7]); cases.append(data)
        mutated_last(lambda l: l["sources"].update({"PrimFFIWord32_c.c": "F" * 64}))
        with tempfile.TemporaryDirectory(prefix="cprimffi-") as td:
            Path(td, "x").write_bytes(b"x")
            for data in cases:
                with self.subTest(data=data), self.assertRaises(ValueError):
                    validate(data)
            self.assertNotEqual(canonical(good) + b"\n", canonical(good))


if __name__ == "__main__":
    unittest.main()
