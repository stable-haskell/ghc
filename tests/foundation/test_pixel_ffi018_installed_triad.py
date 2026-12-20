#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: installed ``ffi018`` checked-C ``void->int64`` door.

Regression: ``ffi:ffi018`` (``compile_and_run ['ffi018_c.c']``,
``-O1``) died with ``checked-C supplied .c is not a manifest-declared
companion: 'ffi018_c.c'`` (delta3124) and, with a companion, on every
validator refusing the sole nullary value shape: the pinned module's
single default-safe ``foreign import ccall "ffi018.h f" :: IO Int64``
over ``HsInt64 f(void)``.  Positive (+): the exact pinned ``ffi018.hs``
compiled ``-O1`` by the installed compiler with the linked pinned
``ffi018_c.c``/``ffi018.h`` under the exact inherited
``GHC_JVM_TEST_C_INDEX`` manifest binds ``f: void->int64`` through
``invokeCheckedCValueSafe`` and runs to the pinned ``True``; the
``T11983`` void-lane control (``intptr->void``/``uintptr->void``,
bivariant beside the new shape) still binds both symbols and runs.
Negative (-): tampered/missing staged bytes, malformed Haskell or
manifest signatures (no uint64/int32 nullary lane), an unknown symbol,
and a missing index all refuse fail-closed writing no jar.  Runs go
through the fixture's sandboxed ``run_jar`` (``--enable-native-access``,
trusted native library from the checked manifest); corpus and index
are env-resolved only, never hardcoded paths.
"""
from __future__ import annotations
import copy, hashlib, json, os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
SIG = "void->int64"
# Exact pinned bytes (ghc-src 9.14.1 testsuite/ffi/should_run).
PINNED_SOURCES = {
    "ffi018_c.c": "b7d9a1043b29ee67caef65db44a3f04f97221104c76db18271670d6103f33289",
    "ffi018.h": "71f6c2e96c600a5f6708ef4bf778ab8b5c92529d3ef807aa38d81811c7250177",
}
VALUE_DESC = (b"(Lghcjvm/rts/Fiber;Ljava/lang/String;Ljava/lang/String;"
              b"Ljava/lang/String;[J)I")
MAIN_T11983_HS = (
    '{-# LANGUAGE ForeignFunctionInterface #-}\n'
    'module Main where\nimport Foreign.Ptr\nimport T11983 (intPtrExample, wordPtrExample)\n'
    'main :: IO ()\nmain = intPtrExample 0 >> wordPtrExample 0 >> putStrLn "ok"\n')
def sha(b): return hashlib.sha256(b).hexdigest()
def _corpus_dir(*parts):
    for name in ("GHC_SRC", "GHC_PINNED_SRC", "GHC_JVM_SRC"):
        if not os.environ.get(name):
            continue
        root = Path(os.environ[name])
        for cand in (root / "testsuite/tests/ffi" / parts[0],
                     root / "tests/ffi" / parts[0],
                     root / parts[0]):
            if cand.is_dir():
                return cand
    return None
def _manifest_row(manifest, source):
    for lib in manifest["libraries"]:
        if source in lib["sources"]:
            return lib
    return None
class Ffi018InstalledTriad(InstalledCompilerFixture):
    """Installed unified compiler: real pinned ffi018 at -O1."""
    @classmethod
    def setUpClass(cls):
        cls.index = Path(os.environ[INDEX_ENV]) if os.environ.get(INDEX_ENV) else None
        if cls.index is None or not cls.index.is_file():
            raise unittest.SkipTest(
                f"exact inherited {INDEX_ENV} manifest not provisioned")
        run_dir = _corpus_dir("should_run")
        if run_dir is None:
            raise unittest.SkipTest("env-resolved pinned ffi corpus absent")
        cls.run_dir = run_dir
        cls.files = {}
        for name in ("ffi018.hs", "ffi018_c.c", "ffi018.h", "ffi018.stdout"):
            path = run_dir / name
            if not path.is_file():
                raise unittest.SkipTest(f"pinned corpus incomplete: {name}")
            cls.files[name] = path.read_bytes()
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row = _manifest_row(cls.manifest, "ffi018_c.c")
        if cls.row is None:
            raise unittest.SkipTest("inherited manifest has no ffi018_c row")
        super().setUpClass()
        # Exact inherited index for every compile below (never globbed).
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}
    # -- staging / compile / run helpers --
    def _stage(self, name, hs=None, c=None, h="pinned", header=True):
        land = self.workdir(name)
        (land / "ffi018.hs").write_text(
            self.files["ffi018.hs"].decode() if hs is None else hs,
            encoding="utf-8")
        (land / "ffi018_c.c").write_bytes(
            self.files["ffi018_c.c"] if c is None else c)
        if header:
            (land / "ffi018.h").write_bytes(
                self.files["ffi018.h"] if h == "pinned" else h)
        return land
    def _compile(self, land, tokens, env=None):
        if self.hits.exists():
            self.hits.unlink()
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "out.jar", *tokens]
        res = subprocess.run(argv, cwd=land, env=env or self.child,
                             timeout=600, capture_output=True)
        self.assertFalse(
            self.hits.exists(),
            f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        return res
    def _refused(self, land, res):
        self.assertNotEqual(res.returncode, 0,
                            res.stdout[-1000:] + res.stderr[-1000:])
        self.assertEqual(list(land.rglob("*.jar")), [],
                         "refused compile left a jar")
    def _runs(self, land, expected):
        jar = land / "out.jar"
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0)
        res = self.run_jar(jar)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, expected, b""), res.stderr[-1000:])
        return jar
    @staticmethod
    def _main_bytes(jar):
        with zipfile.ZipFile(jar) as z:
            names = [n for n in z.namelist()
                     if n.startswith("hs/main/Main") and n.endswith(".class")]
            return b"".join(z.read(n) for n in names)
    # -- triad --
    def test_regression_installed_ffi018_o1_binds_and_runs_true(self):
        self.assertEqual(self.row["symbols"], {"f": SIG})
        self.assertEqual(self.row["sources"], PINNED_SOURCES)
        for name, digest in PINNED_SOURCES.items():
            self.assertEqual(sha(self.files[name]), digest, name)
        self.assertRegex(self.row["sha256"], r"^[0-9a-f]{64}$")
        self.assertEqual(self.files["ffi018.stdout"], b"True\n")
        land = self._stage("ffi018-o1-ok")
        res = self._compile(land, ["-O1", "ffi018.hs", "ffi018_c.c"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        jar = self._runs(land, b"True\n")
        main = self._main_bytes(jar)
        for needle in (b"ghcjvm/rts/MallocOps", b"invokeCheckedCValueSafe",
                       VALUE_DESC, b"clearResultBank", b"f",
                       SIG.encode(), self.row["sha256"].encode()):
            self.assertIn(needle, main)
    def test_positive_t11983_void_lane_control_binds_and_runs(self):
        # Bivariant control: the intptr/uintptr void lane beside
        # void->int64 is unchanged (both symbols, linked and run).
        tdir = _corpus_dir("should_compile")
        row = _manifest_row(self.manifest, "T11983.c")
        if tdir is None or row is None or row["symbols"] != {
                "intptr_example": "intptr->void",
                "uintptr_example": "uintptr->void"}:
            raise unittest.SkipTest("T11983 control corpus/row absent")
        land = self.workdir("ffi018-t11983-control")
        for name in ("T11983.hs", "T11983.c", "T11983.h"):
            path = tdir / name
            if not path.is_file():
                raise unittest.SkipTest(f"T11983 corpus incomplete: {name}")
            (land / name).write_bytes(path.read_bytes())
        (land / "Main.hs").write_text(MAIN_T11983_HS, encoding="utf-8")
        res = self._compile(land, ["-O1", "Main.hs", "T11983.c"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self._runs(land, b"ok\n")
    def test_negative_tampered_staging_refuses_without_jar(self):
        land = self._stage("ffi018-neg-c",
                           c=self.files["ffi018_c.c"].replace(b"DEF0", b"DEF1"))
        self._refused(land, self._compile(land, ["-O1", "ffi018.hs", "ffi018_c.c"]))
        land = self._stage(
            "ffi018-neg-h",
            h=self.files["ffi018.h"].replace(b"HsInt64", b"HsInt32"))
        self._refused(land, self._compile(land, ["-O1", "ffi018.hs", "ffi018_c.c"]))
        land = self._stage("ffi018-neg-noh", header=False)
        self._refused(land, self._compile(land, ["-O1", "ffi018.hs", "ffi018_c.c"]))
    def test_negative_malformed_signatures_refuse_without_jar(self):
        pinned_hs = self.files["ffi018.hs"].decode()
        for tag, bad_type in (("word64", "IO Word64"), ("int32", "IO Int32")):
            hs, n = pinned_hs.replace("IO Int64", bad_type), pinned_hs.count("IO Int64")
            self.assertEqual(n, 1)
            land = self._stage(f"ffi018-neg-sig-{tag}", hs=hs)
            self._refused(land, self._compile(
                land, ["-O1", "ffi018.hs", "ffi018_c.c"]))
        hs, n = pinned_hs.replace('"ffi018.h f"', '"ffi018.h g"'), pinned_hs.count('"ffi018.h f"')
        self.assertEqual(n, 1)
        land = self._stage("ffi018-neg-sym", hs=hs)
        self._refused(land, self._compile(land, ["-O1", "ffi018.hs", "ffi018_c.c"]))
        # Tampered manifest: sole admitted nullary shape widened.
        bad = copy.deepcopy(self.manifest)
        bad_row = _manifest_row(bad, "ffi018_c.c")
        bad_row["symbols"]["f"] = "void->uint64"
        tampered = self.cwd / "ffi018-tampered-index.json"
        tampered.write_text(json.dumps(bad, sort_keys=True), encoding="utf-8")
        land = self._stage("ffi018-neg-manifest")
        env = {**self.child, INDEX_ENV: str(tampered)}
        self._refused(land, self._compile(
            land, ["-O1", "ffi018.hs", "ffi018_c.c"], env=env))
        # Missing index: no trusted manifest, no jar.
        land = self._stage("ffi018-neg-noidx")
        env = dict(self.child); env.pop(INDEX_ENV, None)
        self._refused(land, self._compile(
            land, ["-O1", "ffi018.hs", "ffi018_c.c"], env=env))
if __name__ == "__main__":
    unittest.main()
