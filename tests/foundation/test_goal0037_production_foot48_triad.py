#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production jar footprint accounting (foot48 triad).

Regression: a real ``exe:ghc`` program.jar lays Haskell classes out as
``hs/main/*.class`` (application), ``hs/<unit>/*.class`` (boot), each
paired with a ``.link.json`` sibling, yet the footprint reported zero
application classes and tens of MB of "ZIP overhead" (the link
metadata), because only legacy ``app/``/``ghcjvm/app/`` class prefixes
were recognised as application.
Positive (+): the real layout above, nested module paths, and every
legacy category keep their established classification.
Negative (-): a class directly under ``hs/`` (no unit), an empty unit,
a ``.link.json`` lookalike suffix, a class backup suffix, and a bare
unit directory are not promoted; a missing jar refuses.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "benchmarks/harness"))
import compile_adapters as ca  # noqa: E402

# Entry name -> payload size, mirroring the real program.jar layout
# (STORED, so compressed == expanded for every entry).
ENTRIES = {
    "hs/main/Main.class": 11,
    "hs/main/BenchmarkHarness.class": 22,
    "hs/main/Main.link.json": 7,
    "hs/ghc-internal/GHC/Internal/Base.class": 100,
    "hs/ghc-internal/GHC/Internal/Base.link.json": 50,
    "hs/ghc-internal/GHC/Internal/Types.link.json": 1000,
    "ghcjvm/rts/JarMain.class": 13,
    "org/bouncycastle/crypto/Digest.class": 29,
    "META-INF/MANIFEST.MF": 5,
    "META-INF/ghcjvm/entry.json": 17,
    "NATIVE/native/darwin64/libposixsignal.dylib": 19,
}


class JarFootprintFoot48Test(unittest.TestCase):
    def _write_jar(self, directory: Path) -> Path:
        jar = directory / "program.jar"
        with zipfile.ZipFile(jar, "w", zipfile.ZIP_STORED) as zf:
            for name, size in ENTRIES.items():
                zf.writestr(name, b"x" * size)
        return jar

    def test_regression_real_program_jar_layout(self):
        with tempfile.TemporaryDirectory(prefix="g37-foot48-") as td:
            fp = ca.artifact_footprint(self._write_jar(Path(td)))
        self.assertEqual(fp.categories_compressed["application classes"], 33)
        self.assertEqual(fp.categories_expanded["application classes"], 33)
        self.assertEqual(fp.categories_compressed["boot/library classes"], 100)
        # Both .link.json siblings (1057) plus legacy entry.json (17).
        self.assertEqual(fp.categories_compressed["link metadata"], 1074)
        self.assertEqual(fp.categories_compressed["ZIP overhead"], 0)
        self.assertEqual(fp.categories_expanded["ZIP overhead"], 0)
        self.assertEqual(fp.generated_class_count, 2)
        self.assertEqual(fp.entry_count, len(ENTRIES))
        self.assertEqual(fp.total_compressed, sum(ENTRIES.values()))
        self.assertEqual(fp.total_expanded, sum(ENTRIES.values()))
        for category, size in (
            ("JVM RTS", 13),
            ("third-party dependencies", 29),
            ("licenses and manifests", 5),
            ("native libraries", 19),
        ):
            self.assertEqual(fp.categories_compressed[category], size, category)

    def test_positive_classification_and_legacy_preserved(self):
        cases = {
            "hs/main/Main.class": "application classes",
            "hs/main/pkg/sub/Mod.class": "application classes",
            "hs/ghc-internal/GHC/Internal/Base.class": "boot/library classes",
            "hs/base/GHC/Types.class": "boot/library classes",
            "hs/main/Main.link.json": "link metadata",
            "hs/ghc-internal/GHC/Internal/Types.link.json": "link metadata",
            "anywhere/Else.link.json": "link metadata",
            # Legacy rules, unchanged.
            "META-INF/ghcjvm/entry.json": "link metadata",
            "META-INF/ghcjvm/native.json": "link metadata",
            "ghcjvm/rts/JarMain.class": "JVM RTS",
            "ghcjvm/runtime/Thunk.class": "JVM RTS",
            "ghcjvm/boot/Boot.class": "boot/library classes",
            "ghcjvm/library/Lib.class": "boot/library classes",
            "ghcjvm/app/Main.class": "application classes",
            "app/Main.class": "application classes",
            "org/bouncycastle/crypto/Digest.class": "third-party dependencies",
            "NATIVE/native/darwin64/libposixsignal.dylib": "native libraries",
            "lib/libfoo.so": "native libraries",
            "META-INF/MANIFEST.MF": "licenses and manifests",
            "META-INF/ghcjvm/licenses/ghcjvm/LICENSE": "link metadata",
        }
        for name, expected in cases.items():
            self.assertEqual(ca.classify_jar_entry(name), expected, name)

    def test_negative_lookalikes_not_promoted(self):
        cases = {
            # No <unit> segment, or an empty one: legacy third-party.
            "hs/Foo.class": "third-party dependencies",
            "hs//Foo.class": "third-party dependencies",
            # Suffix lookalikes stay in the legacy fallback bucket.
            "hs/main/Main.link.json.bak": "ZIP overhead",
            "hs/main/Main.class.bak": "ZIP overhead",
            "hs/ghc-internal/Base.linkjson": "ZIP overhead",
            # A bare unit path is a directory entry, not a class.
            "hs/main/": "ZIP overhead",
            "hs/ghc-internal/": "ZIP overhead",
            "data.bin": "ZIP overhead",
        }
        for name, expected in cases.items():
            self.assertEqual(ca.classify_jar_entry(name), expected, name)
        with tempfile.TemporaryDirectory(prefix="g37-foot48-") as td:
            with self.assertRaises(FileNotFoundError):
                ca.artifact_footprint(Path(td) / "missing.jar")


if __name__ == "__main__":
    unittest.main()
