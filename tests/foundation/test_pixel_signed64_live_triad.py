#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: signed 64-bit checked-C ABI, live and structural.

Regression: ``codeGen:T18527`` (``delta102`` junit: "checked-C supplied
.c is not a manifest-declared companion: 'T18527FFI.c'") died before any
jar.  The pinned manifest now declares ``T18527FFI_c`` with symbol
``func`` and signature ``int64,uint32,int64,int64->int64``; the upstream
fixture compiles, runs to the exact raw bytes its pinned C prints, and
its ``Main`` class carries the value-door descriptor
``(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)I``
for ``MallocOps.invokeCheckedCValueSafe`` with the exact signature and
manifest sha256 strings and a cleared result bank (the RHS chain in
``lowerCheckedCValueTransfer``: ``clearResultBank``, frame install, then
the ``[J`` long-array call), never the void door's descriptor.

Coverage limit, stated plainly: the pinned ``T18527FFI.c`` returns ``0``
unconditionally, so no authorized pinned image can behaviorally
discriminate the int64 *result* lane's sign or width, and this triad
does not claim that proof.  What it proves behaviorally is the int64
*parameter* lane of the same checked-C ABI, through the other exact
pinned nonzero carrier in the same manifest: ``T23034`` (``t_printf``,
``int64,int32,int16,int8->void``), whose C prints its signed-long first
argument.  The upstream ``T23034.hs`` staged exactly unchanged for
``-1``, and staged copies with only the first argument substituted for
every other case, pass ``2^32+1`` (32-bit truncation would
print ``1``), ``-(2^32-1)`` (truncation or zero-extension from 32 bits
would print a positive value), and both signed 64-bit bounds; each must
print the exact full-width signed value.  The int64 result conversion
itself (identity on ``Long``) remains RTS-side behavior, covered by the
RTS checked-C checks, not by anything here.

Exact-bytes note (``T18527``): the pinned ``.stdout`` golden is
``b"ffi call\\nffi call\\n\\n"`` (19 bytes, three newlines) and is
asserted exactly and separately; it is never modified or trimmed.
The pinned C prints ``"ffi call"`` plus ``"\\n"`` per call and the
Haskell calls it twice (never with ``a == 1``), so the exact raw
output is ``b"ffi call\\nffi call\\n"`` (two newlines), as observed
raw on the JVM.  Both byte strings are asserted exactly below.

Negative (-): a missing companion token, a mutated companion source,
and a mutated Haskell symbol all refuse fail-closed with no jar, for
both fixtures.  Skipped (never faked) when the env-resolved pinned
corpus, manifest, or installed assets are absent.
"""
from __future__ import annotations

import hashlib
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
VALUE_DESC = (b"(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;"
              b"Ljava/lang/String;[J)I")
VOID_DESC = b"(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;[J)V"
T18527_SIG = "int64,uint32,int64,int64->int64"
T23034_SIG = "int64,int32,int16,int8->void"
# Exact pinned .stdout golden bytes (never modified or trimmed) and
# exact raw bytes the pinned C prints; independently verified against
# both the pinned-nix and upstream-raw corpus trees.
T18527_GOLDEN = b"ffi call\nffi call\n\n"
T18527_RAW = b"ffi call\nffi call\n"
T23034_GOLDEN = b"-1 -2 -3 -4\n"
# (Haskell expression, exact signed value the C %ld must print): the
# upstream -1 first (identity substitution, staged exactly unchanged),
# then the discriminating widths/bounds (each staged changed).
T23034_CASES = [
    ("-1", -1),
    ("4294967297", 2**32 + 1),
    ("-4294967295", -(2**32 - 1)),
    ("(-9223372036854775807 - 1)", -(2**63)),
    ("9223372036854775807", 2**63 - 1),
]


def _corpus() -> Path | None:
    for name in ("GHC_SRC", "GHC_PINNED_SRC"):
        if os.environ.get(name):
            return Path(os.environ[name])
    return None


def _manifest_path() -> Path | None:
    for name in (INDEX_ENV, "G37_TEST_C_INDEX"):
        if os.environ.get(name):
            return Path(os.environ[name])
    return None


class Signed64LiveTriad(InstalledCompilerFixture):
    """Installed-compiler proof of the signed int64 checked-C lanes."""

    @classmethod
    def setUpClass(cls):
        cls.corpus = _corpus()
        cls.index = _manifest_path()
        if cls.corpus is None or cls.index is None or not cls.index.is_file():
            raise unittest.SkipTest(
                "need env-resolved GHC_SRC/GHC_PINNED_SRC corpus and "
                f"{INDEX_ENV} pinned manifest")
        root = cls.corpus / "testsuite/tests/codeGen/should_run"
        cls.fix = {}
        for stem, extra in (("T18527", ["T18527FFI.c"]),
                            ("T23034", ["T23034_c.c", "T23034.h"])):
            files = [stem + ".hs", *extra]
            if not all((root / f).is_file() for f in files) \
                    or not (root / (stem + ".stdout")).is_file():
                raise unittest.SkipTest(f"pinned {stem} corpus incomplete")
            cls.fix[stem] = {
                "dir": root,
                "hs": stem + ".hs",
                "hs_text": (root / (stem + ".hs")).read_text(),
                "c": extra[0],
                "stdout": (root / (stem + ".stdout")).read_bytes(),
            }
        cls.manifest = json.loads(cls.index.read_text())
        cls.rows = {}
        for lib in cls.manifest["libraries"]:
            for src in lib["sources"]:
                cls.rows[src] = lib
        for src, sig in (("T18527FFI.c", T18527_SIG), ("T23034_c.c", T23034_SIG)):
            row = cls.rows.get(src)
            if row is None or sig not in row["symbols"].values():
                raise unittest.SkipTest(f"manifest has no {src} row: {sig}")
        super().setUpClass()
        # The sandboxed JVM rechecks the pinned image independently.
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}

    # -- staging / compile / run helpers (mirrors the primffi76 triad) --
    def _stage(self, name, stem, hs=None, c=None):
        fix = self.fix[stem]
        land = self.workdir(name)
        (land / fix["hs"]).write_text(fix["hs_text"] if hs is None else hs)
        (land / fix["c"]).write_bytes(
            (fix["dir"] / fix["c"]).read_bytes() if c is None else c)
        for extra in ("T23034.h",):
            if stem == "T23034":
                (land / extra).write_bytes((fix["dir"] / extra).read_bytes())
        return land

    def _compile(self, land, tokens):
        if self.hits.exists():
            self.hits.unlink()
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "out.jar", *tokens]
        res = subprocess.run(argv, cwd=land, env=self.child, timeout=600,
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

    # -- triad -----------------------------------------------------------
    def test_regression_t18527_declared_exact_and_structural(self):
        # The manifest row is exactly the pinned corpus source/signature.
        fix = self.fix["T18527"]
        row = self.rows["T18527FFI.c"]
        self.assertEqual(row["symbols"], {"func": T18527_SIG})
        self.assertEqual(
            row["sources"],
            {"T18527FFI.c": hashlib.sha256(
                (fix["dir"] / "T18527FFI.c").read_bytes()).hexdigest()})
        self.assertRegex(row["sha256"], r"^[0-9a-f]{64}$")
        # Golden asserted exactly (3 newlines); raw asserted exactly
        # below (2 newlines, what the pinned C prints).  Neither is
        # trimmed and the golden is not modified.
        self.assertEqual(fix["stdout"], T18527_GOLDEN)
        self.assertEqual(fix["stdout"], T18527_RAW + b"\n")
        # Fail-before: refused as not manifest-declared (delta102).
        land = self._stage("ok-T18527", "T18527")
        res = self._compile(land, [fix["hs"], fix["c"]])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        jar = self._runs_exact(land, T18527_RAW)
        main = self._main_bytes(jar)
        for needle in (b"ghcjvm/rts/MallocOps", b"invokeCheckedCValueSafe",
                       VALUE_DESC, b"clearResultBank", b"func",
                       T18527_SIG.encode(), row["sha256"].encode()):
            self.assertIn(needle, main)
        self.assertNotIn(VOID_DESC, main)

    def test_positive_t23034_int64_param_sign_and_width(self):
        fix = self.fix["T23034"]
        self.assertEqual(self.rows["T23034_c.c"]["symbols"],
                         {"t_printf": T23034_SIG})
        self.assertIn("main = t_printf (-1) (-2) (-3) (-4)", fix["hs_text"])
        self.assertEqual(fix["stdout"], T23034_GOLDEN)
        for expr, value in T23034_CASES:
            with self.subTest(expr=expr):
                hs = fix["hs_text"].replace(
                    "t_printf (-1)", f"t_printf ({expr})", 1)
                if expr == "-1":
                    # Identity substitution: staged Haskell is exactly
                    # the unchanged upstream text, expected output is
                    # exactly the pinned golden.  This row only.
                    self.assertEqual(hs, fix["hs_text"])
                    expected = fix["stdout"]
                else:
                    self.assertNotEqual(hs, fix["hs_text"])
                    expected = f"{value} -2 -3 -4\n".encode("ascii")
                land = self._stage(f"pos-{value}", "T23034", hs=hs)
                res = self._compile(land, [fix["hs"], fix["c"]])
                self.assertEqual(res.returncode, 0, res.stderr[-2000:])
                self._runs_exact(land, expected)

    def test_negative_missing_mutated_and_forged_refused(self):
        for stem in ("T18527", "T23034"):
            fix = self.fix[stem]
            with self.subTest(case="no-c-token", fixture=stem):
                land = self._stage(f"neg-noc-{stem}", stem)
                self._refused(land, self._compile(land, [fix["hs"]]))
            with self.subTest(case="mutated-source", fixture=stem):
                bad = (fix["dir"] / fix["c"]).read_bytes() + b"\n/* mutated */\n"
                land = self._stage(f"neg-src-{stem}", stem, c=bad)
                self._refused(land, self._compile(
                    land, [fix["hs"], fix["c"]]))
        fix = self.fix["T18527"]
        with self.subTest(case="mutated-symbol", fixture="T18527"):
            hs, count = re.subn(r'"func"', '"func_mutated"',
                                fix["hs_text"], count=1)
            self.assertEqual(count, 1)
            land = self._stage("neg-sym-T18527", "T18527", hs=hs)
            self._refused(land, self._compile(land, [fix["hs"], fix["c"]]))


if __name__ == "__main__":
    unittest.main()
