#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (exportcode260): checked local export lowering triad.

Regression: pre-fix, the same-module ``foreign export ccall fin`` /
``foreign import ccall "fin" finptr`` pair (ffi016) lowered the import
as an ordinary native ``ccall safe`` static call, which the production
kernel refuses (no C ``fin`` exists on this target).

Positive (+): the exact reserved node over ``[stable binder, env
Addr, arg Addr, State#]`` with physical result ``[]`` lowers to the
suspended ``MallocOps.requestLocalExport`` transfer; the checked
``$fstable`` wrapper prints the real pointees (``66 55``, or a
variant's own values). Negative (-): a non-``IO ()`` export, an
unsafe export, and an import-only ``finptr`` refuse with no jar.

Serialized (-/+): captured ffi016 MSTG replayed via ``--from-mstg -
--to-target=jvm`` prints ``66 55`` (including exact legacy
``base``/``GHC.Prim`` ``void#``); forged bare ``$fstableZC`` names,
a wrapper with known ``[int]`` result reps, a forged-unit ``void#``,
a site tycon, and ``[void]`` site reps refuse, empty stdout.
"""
from __future__ import annotations
import glob, os, re, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
VOID = '(ident "ghc-internal" "GHC.Internal.Prim" "v" "void#" - -)'
INT_TYCON = '(ident "ghc-internal" "GHC.Internal.Types" "t" "Int" - -)'

def ffi016_source() -> str:
    roots = [Path(os.environ["GHC_SRC"])] if os.environ.get("GHC_SRC") else []
    roots += [Path(p) for p in sorted(glob.glob("/nix/store/*ghc-9.14.1-raw-src"))]
    for root in roots:
        src = root / "testsuite/tests/ffi/should_run/ffi016.hs"
        if src.is_file():
            return src.read_text()
    raise unittest.SkipTest("installed ffi016.hs not found (set GHC_SRC)")

def mut_int_result(text: str, stable: str) -> str:
    """Rewrite the $fstable wrapper closure's trailing type-reps to [int]."""
    m = re.search(r'\(binder\s*\(ident\s+"main"\s+"Main"\s+"v"\s+"' + re.escape(stable) + r'"', text)
    assert m, "stable binder anchor"
    start = max(x.start() for x in re.finditer(r"\(bind\s", text[:m.start()]))
    depth = 0
    for tok in re.finditer(r'\(|\)|"(?:\\.|[^"])*"', text[start:]):
        depth += (tok.group() == "(") - (tok.group() == ")")
        if depth == 0 and tok.group() == ")":
            end = start + tok.end()
            break
    block = text[start:end]
    hits = list(re.finditer(r'\(reps "lifted"\)\s+[-tf](?=\s*\))', block))
    assert hits, "wrapper type-reps anchor"
    h = hits[-1]
    block = block[:h.start()] + '(reps "int")' + block[h.start() + len('(reps "lifted")'):]
    return text[:start] + block + text[end:]
class ExportCode260TriadTest(InstalledCompilerFixture):
    def app(self, name, src, ok=True):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        res = self.compile(self.ghc, args, "app.jar", land, ok=ok)
        if not ok:
            return res.stdout + res.stderr
        with zipfile.ZipFile(land / "app.jar") as z:
            self.assertIn("hs/main/Main.class", z.namelist())
            cls = z.read("hs/main/Main.class")
            self.assertIn(b"requestLocalExport", cls)
            self.assertNotIn(b"invokeForeign", cls)
        result = self.run_jar(land / "app.jar")
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        return result.stdout
    def test_regression_exact_installed_ffi016(self):
        self.assertEqual(self.app("ffi016", ffi016_source()), b"66 55\n")
    def test_positive_variant_real_pointees(self):
        src = (ffi016_source().replace("(55 :: Int)", "(41 :: Int)")
               .replace("(66 :: Int)", "(17 :: Int)"))
        self.assertEqual(self.app("ffi016v", src), b"17 41\n")
    def test_negative_export_shape_mismatch_refused(self):
        src = ffi016_source().replace(
            "foreign export ccall fin :: Ptr Int -> Ptr Int -> IO ()",
            "foreign export ccall fin :: Ptr Int -> Ptr Int -> IO Int")
        self.assertTrue(self.app("badexport", src, ok=False))
    def test_negative_unsafe_and_import_only_refused(self):
        unsafe = ffi016_source().replace(
            "foreign export ccall fin", "foreign export ccall unsafe fin")
        self.assertTrue(self.app("unsafeexport", unsafe, ok=False))
        import_only = ffi016_source().replace(
            "foreign export ccall fin :: Ptr Int -> Ptr Int -> IO ()\n", "")
        self.assertTrue(self.app("importonly", import_only, ok=False))
    def emit_text(self):
        land = self.workdir("serbase")
        (land / "Main.hs").write_text(ffi016_source())
        res = subprocess.run([str(self.ghc), "--emit-mstg", "--entry", "main", "Main.hs"],
                             cwd=land, env=self.child, capture_output=True, timeout=300)
        self.assertEqual(res.returncode, 0, res.stderr[-1500:])
        text = res.stdout.decode()
        self.assertTrue(text.startswith("(mstg"), text[:100])
        self.assertIn('(foreign-static "ghcjvm-local-ccall"', text)
        return text
    def pipe(self, name, text):
        res = subprocess.run([str(self.ghc), "--from-mstg", "-", "--entry", "main",
                              "--rts-abi=production", "--boot-jar",
                              str(self.libexec / "boot.jar"), "--to-target=jvm"],
                             input=text.encode(), cwd=self.workdir(name),
                             env=self.child, capture_output=True, timeout=300)
        self.assertFalse(self.hits.exists())
        return res
    def pipe_ok(self, name, text):
        res = self.pipe(name, text)
        self.assertEqual(res.returncode, 0, res.stderr[-1500:])
        self.assertTrue(res.stdout.startswith(b"PK\x03\x04"))
        jar = self.cwd / (name + ".jar")
        jar.write_bytes(res.stdout)
        out = self.run_jar(jar)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return out.stdout
    def test_serialized_replay_and_adversarial_refusals(self):
        text = self.emit_text()
        stable = re.search(r'"(\$fstableZC[^"]+)"', text).group(1)
        self.assertEqual(self.pipe_ok("serok", text), b"66 55\n")
        legacy = text.replace(VOID, '(ident "base" "GHC.Prim" "v" "void#" - -)')
        self.assertNotEqual(legacy, text)
        self.assertEqual(self.pipe_ok("serlegacy", legacy), b"66 55\n")
        site = text.index('(foreign-static "ghcjvm-local-ccall"')
        def after_site(pat, repl):
            out, n = re.subn(pat, repl, text[site:], count=1)
            assert n, pat
            return text[:site] + out
        cases = {
            "bare-stable-prefix": text.replace(stable, "$fstableZC"),
            "known-int-result": mut_int_result(text, stable),
            "forged-unit-void": text.replace(
                VOID, '(ident "forged" "GHC.Internal.Prim" "v" "void#" - -)'),
            "site-tycon": after_site(r"(\(reps\)\s+)-", r"\1" + INT_TYCON),
            "site-void-reps": after_site(r"\(reps\)", '(reps "void")'),
        }
        for name, bad in cases.items():
            with self.subTest(case=name):
                self.assertNotEqual(bad, text)
                res = self.pipe("ser" + name, bad)
                self.assertNotEqual(res.returncode, 0, res.stderr[-1500:])
                self.assertEqual(res.stdout, b"")

if __name__ == "__main__":
    unittest.main()
