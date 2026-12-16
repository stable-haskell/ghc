#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 namedroot108 triad: -this-unit-id on a real single-unit
production executable link.

Regression: upstream T23613 (``compile_and_run`` with the exact
``-this-unit-id=foo`` spelling, ``module Main`` in ``T23613.hs``)
and the multipleHomeUnits_single3 ``unitC`` shape must link, not
refuse at the link gate.  Positive (+): the installed compiler
links and runs a named-unit jar on the direct door and on
``--make``, with entry.json unit == manifest unit == selected
unit == captured unit; the no-flag default stays unit ``main``.
Negative (-): duplicate/malformed ``-this-unit-id`` refuses at
compile time with no jar; a jar whose entry.json unit is
substituted cross-unit, or whose manifest carries a duplicate
``:Main.main`` root binding, refuses at JVM launch with no
program output.  No mocks: every leg compiles and, where it
should run, executes the real installed compiler and JVM.
"""
from __future__ import annotations
import json, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ENTRY = "META-INF/ghcjvm/entry.json"

def rewrite_jar(src: Path, dst: Path, replacements: dict) -> None:
    with zipfile.ZipFile(src) as zin, zipfile.ZipFile(dst, "w") as zout:
        for item in zin.infolist():
            data = replacements.get(item.filename, zin.read(item.filename))
            zout.writestr(item, data)

class NamedRoot108(InstalledCompilerFixture):
    def prod(self, *extra):
        return ["--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), *extra]

    def assert_named_jar(self, jar: Path, unit: str, module: str = "Main"):
        with zipfile.ZipFile(jar) as z:
            names, entry = z.namelist(), json.loads(z.read(ENTRY))
            self.assertIn(f"hs/{unit}/{module}.class", names)
            manifest = json.loads(z.read(f"hs/{unit}/{module}.link.json"))
        self.assertEqual(entry["declaring_module"], module)
        ident = entry["entry"]
        self.assertEqual((ident["unit"], ident["module"], ident["name"], ident["ns"]),
                         (unit, ":Main", "main", "v"))
        self.assertNotIn("ord", ident)
        self.assertEqual(manifest["unit"], unit)
        roots = [b for b in manifest["bindings"]
                 if b["id"].get("module") == ":Main"]
        self.assertEqual(len(roots), 1)
        self.assertEqual(roots[0]["id"]["unit"], unit)
        res = self.run_jar(jar)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, b"Hello JVM!", b""))

    def test_regression_t23613_exact_spelling(self):
        land = self.workdir("t23613")
        (land / "T23613.hs").write_text(
            'module Main where\nmain :: IO ()\nmain = return ()\n')
        self.compile(self.ghc,
                     self.prod("-this-unit-id=foo", "T23613.hs", "-o", "T23613.jar"),
                     "T23613.jar", land)
        with zipfile.ZipFile(land / "T23613.jar") as z:
            entry = json.loads(z.read(ENTRY))
        self.assertEqual(entry["entry"]["unit"], "foo")
        res = self.run_jar(land / "T23613.jar")
        self.assertEqual((res.returncode, res.stdout), (0, b""))

    def test_positive_direct_and_make_explicit_unit(self):
        direct = self.workdir("direct108")
        self.compile(self.ghc,
                     self.prod("-this-unit-id", "foo", "Hello.hs", "-o", "Direct.jar"),
                     "Direct.jar", direct)
        self.assert_named_jar(direct / "Direct.jar", "foo")
        make = self.workdir("make108")
        self.compile(self.ghc,
                     self.prod("--make", "-this-unit-id=c", "Hello.hs", "-o", "Make.jar"),
                     "Make.jar", make)
        self.assert_named_jar(make / "Make.jar", "c")

    def test_positive_named_unit_with_explicit_entry_module(self):
        land = self.workdir("other108")
        (land / "Other.hs").write_text(
            'module Other where\nstart :: IO ()\nstart = putStr "Hello JVM!"\n')
        self.compile(self.ghc,
                     self.prod("-this-unit-id=app-1", "-main-is", "Other.start",
                               "Other.hs", "-o", "Other.jar"),
                     "Other.jar", land)
        self.assert_named_jar(land / "Other.jar", "app-1", "Other")

    def test_positive_default_unit_is_main(self):
        land = self.workdir("default108")
        self.compile(self.ghc, self.prod("Hello.hs", "-o", "Default.jar"),
                     "Default.jar", land)
        self.assert_named_jar(land / "Default.jar", "main")

    def test_negative_duplicate_and_malformed_unit_refuse(self):
        land = self.workdir("negcompile108")
        self.compile(self.ghc,
                     self.prod("-this-unit-id", "foo", "-this-unit-id=bar",
                               "Hello.hs", "-o", "Dup.jar"),
                     "Dup.jar", land, ok=False)
        self.compile(self.ghc,
                     self.prod("-this-unit-id=", "Hello.hs", "-o", "Empty.jar"),
                     "Empty.jar", land, ok=False)

    def test_negative_corrupted_entry_unit_substitution_refuses(self):
        land = self.workdir("negentry108")
        self.compile(self.ghc,
                     self.prod("-this-unit-id", "foo", "Hello.hs", "-o", "Good.jar"),
                     "Good.jar", land)
        with zipfile.ZipFile(land / "Good.jar") as z:
            entry = json.loads(z.read(ENTRY))
        for tag, bad_unit in (("main", "main"), ("bar", "bar")):
            with self.subTest(bad_unit=bad_unit):
                tampered = dict(entry, entry=dict(entry["entry"], unit=bad_unit))
                bad = land / f"Bad{tag}.jar"
                rewrite_jar(land / "Good.jar", bad,
                            {ENTRY: json.dumps(tampered, separators=(",", ":")).encode()})
                res = self.run_jar(bad)
                self.assertNotEqual(res.returncode, 0, res.stdout)
                self.assertNotIn(b"Hello JVM!", res.stdout)

    def test_negative_duplicate_root_binding_refuses(self):
        land = self.workdir("negroot108")
        self.compile(self.ghc,
                     self.prod("-this-unit-id", "foo", "Hello.hs", "-o", "Good.jar"),
                     "Good.jar", land)
        path = "hs/foo/Main.link.json"
        with zipfile.ZipFile(land / "Good.jar") as z:
            manifest = json.loads(z.read(path))
            raw = z.read(path)
        root = [b for b in manifest["bindings"] if b["id"].get("module") == ":Main"][0]
        manifest["bindings"] = [*manifest["bindings"], root]
        bad = land / "DupRoot.jar"
        rewrite_jar(land / "Good.jar", bad,
                    {path: json.dumps(manifest, separators=(",", ":"),
                                      sort_keys=True).encode()})
        self.assertNotEqual(len(raw), 0)
        res = self.run_jar(bad)
        self.assertNotEqual(res.returncode, 0, res.stdout)
        self.assertNotIn(b"Hello JVM!", res.stdout)

if __name__ == "__main__":
    unittest.main()
