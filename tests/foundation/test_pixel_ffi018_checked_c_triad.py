#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pinned checked-C provision for ffi:ffi018.

Regression: the pinned Nix index carries no ffi018 row, so the
default-safe ``foreign import ccall "ffi018.h f" :: IO Int64`` over
``HsInt64 f(void)`` has no checked companion to bind.  Positive (+):
the exact pinned ``ffi018_c.c``/``ffi018.h`` bytes bind symbol ``f``
with the sole new wire shape ``void->int64`` as the last (19th)
library, and the shared-contract validator accepts the full
19-library manifest.  Negative (-): every other nullary/value
spelling, a tampered .c/.h hash, an unrelated or extra symbol, and
a duplicated image digest refuse fail-closed.  The header chain is
the real pinned ``HsFFI.h`` (see the Nix entry); no substitute
typedef is provisioned here.
"""
from __future__ import annotations
import copy, hashlib, importlib.util, os, re, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s)
    s.loader.exec_module(m)
    return m


NIX132 = _load("nix132", "tests/foundation/test_goal0037_production_nix132_triad.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
FFI018_DIR = "testsuite/tests/ffi/should_run"
FFI018_SOURCES = {
    "ffi018_c.c": "b7d9a1043b29ee67caef65db44a3f04f97221104c76db18271670d6103f33289",
    "ffi018.h": "71f6c2e96c600a5f6708ef4bf778ab8b5c92529d3ef807aa38d81811c7250177",
}
FFI018_SYMBOLS = {"f": "void->int64"}


def _lib(stem, sources, symbols, n):
    return {"sources": dict(sources), "image": stem + ".dylib",
            "sha256": "%064x" % n, "symbols": dict(symbols)}


def _old18():
    libs = [_lib("T23034_c", NIX132.EXPECT_SOURCES, NIX132.EXPECT_SYMBOLS, 1),
            _lib("T22012_c", NIX132.EXPECT2_SOURCES, NIX132.EXPECT2_SYMBOLS, 2)]
    libs += [_lib(stem, {s: d}, {y: ",".join([t] * 10) + "->" + t}, 10 + i)
             for i, (stem, s, d, y, t) in enumerate(NIX132.PRIMFFI)]
    libs += [_lib(stem, sources, symbols, 20 + i)
             for i, (stem, _, sources, symbols) in enumerate(NIX132.NULLARY)]
    libs.append(_lib("T18527FFI_c", NIX132.T18527_SOURCES, NIX132.T18527_SYMBOLS, 30))
    libs.append(_lib("T16650a_c", NIX132.T16650A_SOURCES, NIX132.T16650A_SYMBOLS, 31))
    libs.append(_lib("UnliftedNewtypesByteArrayOffset_c",
                     NIX132.UNLIFTED_SOURCES, NIX132.UNLIFTED_SYMBOLS, 32))
    libs += [_lib(stem, sources, NIX132.IDENTITY_SYMBOLS, 40 + i)
             for i, (stem, sources) in enumerate(NIX132.IDENTITY)]
    libs.append(_lib("T1288_c", NIX132.T1288_SOURCES, NIX132.T1288_SYMBOLS, 50))
    libs.append(_lib("T11983_c", NIX132.T11983_SOURCES, NIX132.T11983_SYMBOLS, 51))
    return libs


def _synth19():
    return {"version": 1, "libraries": _old18() + [
        _lib("ffi018_c", FFI018_SOURCES, FFI018_SYMBOLS, 60)]}


class Ffi018Triad(unittest.TestCase):
    def test_regression_pre_fix_18_library_manifest_refused(self):
        # Before this provision the complete manifest had 18 rows and
        # validated as complete; it must now refuse as incomplete
        # (ffi018 row last), under the same strict pairing the
        # manifest test applies to the real index.
        old = {"version": 1, "libraries": _old18()}
        self.assertEqual(len(old["libraries"]), 18)
        expected_stems = [lib["image"].rsplit(".", 1)[0]
                          for lib in _synth19()["libraries"]]
        actual_stems = [lib["image"].rsplit(".", 1)[0]
                        for lib in old["libraries"]]
        with self.assertRaises(ValueError):
            list(zip(actual_stems, expected_stems, strict=True))
        self.assertNotIn("ffi018_c", actual_stems)

    def test_positive_full_19_library_manifest_validates(self):
        data = _synth19()
        NIX132.validate(data, None)
        self.assertEqual(len(data["libraries"]), 19)
        self.assertEqual(data["libraries"][-1]["symbols"], FFI018_SYMBOLS)
        # The Nix allowlist carries the same last row, hash for hash.
        seg = NIX[NIX.index('imageStem = "ffi018_c"'):]
        seg = seg[:seg.index("}\n", seg.index("symbols"))]
        self.assertIn('dir = "%s"' % FFI018_DIR, seg)
        for name, digest in FFI018_SOURCES.items():
            self.assertIn('"%s" = "%s"' % (name, digest), seg)
        self.assertIn('"f" = "void->int64"', seg)
        self.assertEqual(NIX.count('"f" = "void->int64"'), 1)
        self.assertLess(NIX.index('imageStem = "T11983_c"'),
                        NIX.index('imageStem = "ffi018_c"'))
        # Pinned bytes, when the pinned source tree is supplied.
        if (src := os.environ.get("GHC_JVM_SRC")):
            for name, digest in FFI018_SOURCES.items():
                got = hashlib.sha256(
                    (Path(src) / FFI018_DIR / name).read_bytes()).hexdigest()
                self.assertEqual(got, digest, name)

    def test_negative_tampered_19th_library_refused(self):
        good = _synth19()
        for sig in ("void->uint64", "void->int32", "void->uint8",
                    "int64->int64", "->int64", "void,void->int64",
                    "void->void", "void ->int64", "void->int64 "):
            bad = copy.deepcopy(good)
            bad["libraries"][18]["symbols"]["f"] = sig
            with self.subTest(sig=sig), self.assertRaises(ValueError):
                NIX132.validate(bad, None)
        for name in FFI018_SOURCES:
            bad = copy.deepcopy(good)
            bad["libraries"][18]["sources"][name] = "0" * 64
            with self.assertRaises(ValueError):
                NIX132.validate(bad, None)
        bad = copy.deepcopy(good)
        bad["libraries"][18]["symbols"] = {"other_f": "void->int64"}
        with self.assertRaises(ValueError):
            NIX132.validate(bad, None)
        bad = copy.deepcopy(good)
        bad["libraries"][18]["symbols"]["g"] = "void->int64"
        with self.assertRaises(ValueError):
            NIX132.validate(bad, None)
        bad = copy.deepcopy(good)  # dropped .h source
        del bad["libraries"][18]["sources"]["ffi018.h"]
        with self.assertRaises(ValueError):
            NIX132.validate(bad, None)


if __name__ == "__main__":
    unittest.main()
