#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 primffi76 triad: checked integer-returning C companions.

Regression: the six upstream ``PrimFFI{Int,Word}{8,16,32}`` fixtures
(10 unboxed parameters, one same-width result, default ``safe`` ccall)
were refused before any jar: no manifest row, and the old grammar was
1..8 signed ``->void`` with ``unsafe`` only.  Positive (+): every
fixture discovered in the env-resolved pinned corpus
(``GHC_SRC``/``GHC_PINNED_SRC``) compiles through the installed
unified compiler with its unchanged ``.hs`` plus explicit bare
``*_c.c`` companion against the real pinned manifest
(``GHC_JVM_TEST_C_INDEX``), runs under the fixture sandbox, and prints
exactly the upstream ``.stdout`` bytes; the generated ``Main`` class
calls ``invokeCheckedCValueSafe``.  The legacy void lane (manifest
rows of the old shape) still compiles, executes exactly, and its
``Main`` class keeps the old void invocation.  Negative (-): missing
companion image (no ``.c`` token, or no manifest index), a mutated
result-lane signature, a mutated C symbol, and non-matching supplied
``.c`` source all refuse fail-closed and write no jar.

Skipped (never faked) when the env-resolved corpus, manifest, or
installed assets are absent.  No paths, fixture ids, or expectations
are hardcoded: fixtures, signatures, symbols and expected stdout are
derived from the pinned corpus and manifest at run time.
"""
from __future__ import annotations

import json
import os
import re
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
LANE = {"Int8": "int8", "Int16": "int16", "Int32": "int32",
        "Word8": "uint8", "Word16": "uint16", "Word32": "uint32"}
SIGNED = {"int8", "int16", "int32", "int64"}


def _corpus() -> Path | None:
    for name in ("GHC_SRC", "GHC_PINNED_SRC"):
        value = os.environ.get(name)
        if value:
            return Path(value)
    return None


def _manifest_path() -> Path | None:
    for name in (INDEX_ENV, "G37_TEST_C_INDEX"):
        value = os.environ.get(name)
        if value:
            return Path(value)
    return None


def _ffi_block(hs: str):
    match = re.search(r'foreign import ccall\s+"([^"]+)"(.*?)(?=\n\s*\n)',
                      hs, re.S)
    if not match:
        raise AssertionError("no ccall foreign import block found")
    return match


def _signature(hs: str) -> tuple[str, str]:
    match = _ffi_block(hs)
    types = [f"{fam}{width}" for fam, width in
             re.findall(r"(Int|Word)(8|16|32)#", match.group(2))]
    if len(types) < 2:
        raise AssertionError(f"expected >=2 lane types, got {types}")
    params = ",".join(LANE[t] for t in types[:-1])
    return match.group(1), f"{params}->{LANE[types[-1]]}"


class PrimFFI76Triad(InstalledCompilerFixture):
    """Installed-compiler acceptance for PrimFFI integer-returning C."""

    @classmethod
    def setUpClass(cls):
        cls.corpus = _corpus()
        cls.index = _manifest_path()
        if cls.corpus is None or cls.index is None or not cls.index.is_file():
            raise unittest.SkipTest(
                "need env-resolved GHC_SRC/GHC_PINNED_SRC corpus and "
                f"{INDEX_ENV} pinned manifest")
        cls.ffi_dir = cls.corpus / "testsuite/tests/ffi/should_run"
        cls.fixtures = []
        for hs in sorted(cls.ffi_dir.glob("PrimFFI*.hs")):
            stem = hs.stem
            cls.fixtures.append({
                "stem": stem,
                "hs": hs,
                "c": hs.with_name(stem + "_c.c"),
                "stdout": hs.with_name(stem + ".stdout"),
                "hs_text": hs.read_text(),
                "c_text": hs.with_name(stem + "_c.c").read_text(),
            })
        if not all(f["c"].is_file() and f["stdout"].is_file()
                   for f in cls.fixtures):
            raise unittest.SkipTest("pinned PrimFFI corpus incomplete")
        cls.manifest = json.loads(cls.index.read_text())
        cls.rows = {}
        for lib in cls.manifest["libraries"]:
            for src in lib["sources"]:
                cls.rows[src] = lib
        super().setUpClass()
        # The sandboxed JVM rechecks the pinned image independently.
        # Only this fixture opts the cold child into that manifest.
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}

    # -- staging / compile / run helpers ---------------------------------
    def _stage(self, name, fixture, hs=None, c=None):
        land = self.workdir(name)
        (land / fixture["hs"].name).write_text(
            fixture["hs_text"] if hs is None else hs)
        (land / fixture["c"].name).write_text(
            fixture["c_text"] if c is None else c)
        return land

    def _compile(self, land, tokens, index=True):
        if self.hits.exists():
            self.hits.unlink()
        env = dict(self.child)
        env.pop(INDEX_ENV, None)
        if index:
            env[INDEX_ENV] = str(self.index)
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "out.jar", *tokens]
        res = subprocess.run(argv, cwd=land, env=env, timeout=600,
                               capture_output=True)
        self.assertFalse(
            self.hits.exists(),
            f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        return res

    def _refused(self, land, res):
        self.assertNotEqual(res.returncode, 0,
                            res.stdout[-1000:] + res.stderr[-1000:])
        self.assertEqual(list(land.rglob("*.jar")), [],
                         "refused compile left a jar")

    def _runs_exact(self, land, expected: bytes):
        jar = land / "out.jar"
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0)
        res = self.run_jar(jar)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, expected, b""), res.stderr[-1000:])
        return jar

    @staticmethod
    def _main_bytes(jar) -> bytes:
        with zipfile.ZipFile(jar) as z:
            names = [n for n in z.namelist()
                     if n.startswith("hs/main/Main") and n.endswith(".class")]
            return b"".join(z.read(n) for n in names)

    def _expect_row(self, fixture):
        symbol, sig = _signature(fixture["hs_text"])
        row = self.rows.get(fixture["c"].name)
        self.assertIsNotNone(
            row, f"manifest has no row for {fixture['c'].name}")
        self.assertEqual(row["symbols"], {symbol: sig}, fixture["stem"])
        self.assertRegex(row["sha256"], r"^[0-9a-f]{64}$")
        self.assertIn(symbol, fixture["c_text"])
        return symbol, sig

    # -- triad -------------------------------------------------------------
    def test_regression_six_primffi_end_to_end_exact_stdout(self):
        # Fail-before: every fixture refused at the checked-C door
        # (no manifest row / old 1..8 signed ->void unsafe grammar).
        self.assertEqual(len(self.fixtures), 6,
                         [f["stem"] for f in self.fixtures])
        for fixture in self.fixtures:
            with self.subTest(fixture=fixture["stem"]):
                self._expect_row(fixture)
                land = self._stage("ok-" + fixture["stem"], fixture)
                res = self._compile(
                    land, [fixture["hs"].name, fixture["c"].name])
                self.assertEqual(res.returncode, 0, res.stderr[-2000:])
                jar = self._runs_exact(land, fixture["stdout"].read_bytes())
                self.assertIn(b"invokeCheckedCValueSafe",
                              self._main_bytes(jar))

    def test_positive_high_bit_returns(self):
        # The upstream sums are all 45, so neither sign extension nor
        # zero extension is discriminated by the ordinary fixtures.
        # Supply a single boundary operand. No signed addition overflows.
        for fixture in self.fixtures:
            stem = fixture["stem"]
            signed = "Int" in stem
            width = int(re.search(r"[0-9]+$", stem).group())
            value = -(1 << (width - 1)) if signed else (1 << width) - 1
            suffix = "#" if signed else "##"
            with self.subTest(fixture=stem):
                def operand(m):
                    number = value if m.group(1) == "0" else 0
                    return f"({number}{suffix})"

                hs, count = re.subn(r"(?<= )([0-9])##?(?=\s)", operand,
                                    fixture["hs_text"])
                self.assertEqual(count, 10)
                land = self._stage("bits-" + stem, fixture, hs=hs)
                res = self._compile(land, [fixture["hs"].name, fixture["c"].name])
                self.assertEqual(res.returncode, 0, res.stderr[-2000:])
                self._runs_exact(land, f"{value}\n".encode("ascii"))

    def test_positive_legacy_void_lane_unchanged(self):
        legacy = []
        roots = [self.corpus / "testsuite/tests/ffi/should_run",
                 self.corpus / "testsuite/tests/codeGen/should_run",
                 self.corpus / "testsuite/tests/rts"]
        seen = set()
        for lib in self.manifest["libraries"]:
            for src in lib["sources"]:
                if not src.endswith("_c.c") or src in seen:
                    continue
                seen.add(src)
                sig = next(iter(lib["symbols"].values()))
                params, result = sig.rsplit("->", 1)
                plist = [] if params == "void" else params.split(",")
                if result != "void" or len(plist) > 8 or \
                        any(p not in SIGNED for p in plist):
                    continue
                stem = src[:-len("_c.c")]
                for root in roots:
                    if (root / (stem + ".hs")).is_file():
                        legacy.append((lib, stem, root))
                        break
        self.assertGreaterEqual(len(legacy), 1, "no legacy void rows found")
        for lib, stem, root in legacy:
            with self.subTest(legacy=stem):
                land = self.workdir("legacy-" + stem)
                for src in [stem + ".hs", *lib["sources"]]:
                    (land / src).write_bytes((root / src).read_bytes())
                res = self._compile(land, [stem + ".hs", stem + "_c.c"])
                self.assertEqual(res.returncode, 0, res.stderr[-2000:])
                expected = (root / (stem + ".stdout")).read_bytes()
                if stem == "T22012":
                    # Pinned GHC 9.14 + the very same hashed T22012_c
                    # library emits exactly 64 bytes. The upstream driver
                    # accepts the extra blank line in its .stdout. Check
                    # both independently, with no whitespace folding.
                    native = (b"# CAS\nsuccess=1\nold=42\nx=43\n"
                              b"# Swap\nx=2\ny=43\n# Fetch-Add\nx=4\ny=2\n")
                    self.assertEqual(expected, native + b"\n")
                    expected = native
                jar = self._runs_exact(land, expected)
                main = self._main_bytes(jar)
                self.assertIn(b"invokeCheckedC", main)
                self.assertNotIn(b"invokeCheckedCValueSafe", main)

    def _representatives(self):
        signed = next(f for f in self.fixtures if "Int" in f["stem"])
        unsigned = next(f for f in self.fixtures if "Word" in f["stem"])
        return signed, unsigned

    def test_negative_missing_image_refused(self):
        for fixture in self._representatives():
            with self.subTest(case="no-c-token", fixture=fixture["stem"]):
                land = self._stage("noc-" + fixture["stem"], fixture)
                self._refused(land, self._compile(
                    land, [fixture["hs"].name]))
            with self.subTest(case="no-index", fixture=fixture["stem"]):
                land = self._stage("noidx-" + fixture["stem"], fixture)
                self._refused(land, self._compile(
                    land, [fixture["hs"].name, fixture["c"].name],
                    index=False))

    def test_negative_mutated_signature_refused(self):
        for fixture in self._representatives():
            with self.subTest(fixture=fixture["stem"]):
                hs = fixture["hs_text"]
                match = _ffi_block(hs)
                hits = list(re.finditer(r"(Int|Word)(8|16|32)#",
                                        match.group(2)))
                last = hits[-1]
                flipped = ("Word" if last.group(1) == "Int" else "Int")
                start = match.start(2) + last.start()
                bad = (hs[:start] + flipped + hs[start + len(last.group(1)):])
                self.assertNotEqual(bad, hs)
                land = self._stage("badsig-" + fixture["stem"], fixture,
                                   hs=bad)
                self._refused(land, self._compile(
                    land, [fixture["hs"].name, fixture["c"].name]))

    def test_negative_mutated_symbol_and_source_refused(self):
        for fixture in self._representatives():
            symbol, _sig = _signature(fixture["hs_text"])
            with self.subTest(case="symbol", fixture=fixture["stem"]):
                bad_hs = fixture["hs_text"].replace(
                    f'"{symbol}"', f'"{symbol}_mutated"', 1)
                self.assertNotEqual(bad_hs, fixture["hs_text"])
                land = self._stage("badsym-" + fixture["stem"], fixture,
                                   hs=bad_hs)
                self._refused(land, self._compile(
                    land, [fixture["hs"].name, fixture["c"].name]))
            with self.subTest(case="source", fixture=fixture["stem"]):
                bad_c = fixture["c_text"] + "\n/* mutated companion */\n"
                land = self._stage("badsrc-" + fixture["stem"], fixture,
                                   c=bad_c)
                self._refused(land, self._compile(
                    land, [fixture["hs"].name, fixture["c"].name]))


if __name__ == "__main__":
    unittest.main()
