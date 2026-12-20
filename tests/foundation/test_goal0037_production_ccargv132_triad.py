#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Checked-C lane (ccargv132): validated .c handed to exe:ghc, never a binding env.
Regression (-): lane stripped ``.c`` and emitted GHC_JVM_CHECKED_C_BINDING as authority. Now adapter keeps exact name+SHA-256 validation vs pinned index, appends checked bare basename once after production_argv, sets only GHC_JVM_TEST_C_INDEX to exact validated path; compiler revalidates. Positive (+): synthetic/live T23034 + exact argv/env at main launch seam (final run mocked, validation mocked only there). Hostile/tamper keep refusing.
"""
from __future__ import annotations
import hashlib, io, json, os, tempfile, unittest
from contextlib import chdir, redirect_stderr, ExitStack; from pathlib import Path; from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; __import__("sys").path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
UPSTREAM = Path(os.environ.get("GHC_JVM_TEST_C_UPSTREAM", "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/testsuite/tests/codeGen/should_run"))
REAL_INDEX = os.environ.get(cc.INDEX_ENV, ""); FAKE_INDEX = "/nix/store/" + "a" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json"
def sha(data: bytes) -> str: return hashlib.sha256(data).hexdigest()
def stage(td: Path, files: dict, link: bool = False) -> Path:
    real = td / "real"; real.mkdir(exist_ok=True)
    for name, data in files.items():
        src = real / name; src.write_bytes(data); (td / name).symlink_to(src) if link else (td / name).write_bytes(data)
    return td
def index_bytes(files: dict, image_sha: str, symbols: dict, name: str = "libfx.dylib") -> bytes:
    return json.dumps({"version": 1, "libraries": [{"sources": {k: sha(v) for k, v in files.items()}, "image": name, "sha256": image_sha, "symbols": symbols}]}, sort_keys=True, separators=(",", ":")).encode()
FX = {"Fx_c.c": b"void fx(void){}\n", "Fx.h": b"void fx(void);\n"}
class CcUnitTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="cc132-"); self.addCleanup(tmp.cleanup); self.td = Path(tmp.name)
        prev = os.getcwd(); os.chdir(self.td); self.addCleanup(os.chdir, prev)
    def libs(self, files=FX, symbols=None): return cc.parse_index(index_bytes(files, sha(b"img"), symbols or {"fx": "int8->void"}))
    def test_positive_synthetic_fixture_via_staged_symlinks(self):
        stage(self.td, FX, link=True); got = cc.binding_for_libraries(self.libs(), "Fx_c.c")
        self.assertEqual(got, f"{sha(b'img')}:fx:int8->void"); self.assertEqual(cc.validate_binding(got), (sha(b"img"), "fx", "int8->void"))
        sig8 = ",".join(["int8", "int16", "int32", "int64"] * 2) + "->void"; self.assertEqual(cc.validate_signature(sig8), sig8)
    def test_positive_unrelated_staged_files_never_read(self):
        stage(self.td, FX); os.mkfifo(self.td / "Extra.h"); (self.td / "Dir.h").mkdir(); (self.td / "Extra_c.c").write_bytes(b"unrelated\n")
        self.assertEqual(cc.binding_for_libraries(self.libs(), "Fx_c.c"), f"{sha(b'img')}:fx:int8->void")
    def test_negative_tampered_declared_source(self):
        stage(self.td, FX); (self.td / "Fx.h").write_bytes(b"tampered\n")
        with self.assertRaises(cc.CheckedCError): cc.binding_for_libraries(self.libs(), "Fx_c.c")
    def test_regression_absolute_and_arbitrary_cargs_refuse(self):
        stage(self.td, FX); (self.td / "Other_c.c").write_bytes(FX["Fx_c.c"]); libs = self.libs()
        for bad in (str(self.td / "Fx_c.c"), "../Fx_c.c", "sub/Fx_c.c", "./Fx_c.c", "Fx_c.c/", "Fx.h", "Other_c.c", ".c", "Fx_c.C"):
            with self.subTest(c=bad), self.assertRaises(cc.CheckedCError): cc.binding_for_libraries(libs, bad)
        for bad in (str(self.td / "Fx_c.c"), "../Fx_c.c", "sub/Fx_c.c"):
            with self.subTest(a=bad), self.assertRaises(adapter.AdapterError): adapter.compile_arguments(["--make", "-O2", "-o", "Fx", "Fx.hs", bad], checked_c_environ={})
    def test_negative_staged_read_protections(self):
        libs = self.libs()
        def fresh():
            for n in FX:
                p = self.td / n; p.rmdir() if p.is_dir() and not p.is_symlink() else p.unlink() if os.path.lexists(p) else None
            stage(self.td, FX)
        def replace_header(make):
            fresh(); (self.td / "Fx.h").unlink(); make()
            with self.assertRaises(cc.CheckedCError): cc.binding_for_libraries(libs, "Fx_c.c")
        with self.subTest(kind="fifo"): replace_header(lambda: os.mkfifo(self.td / "Fx.h"))
        with self.subTest(kind="dir"): replace_header(lambda: (self.td / "Fx.h").mkdir())
        with self.subTest(kind="dangling"): replace_header(lambda: (self.td / "Fx.h").symlink_to(self.td / "nope.h"))
        def oversize():
            fresh()
            with open(self.td / "Fx.h", "r+b") as fh: fh.truncate(cc.MAX_SOURCE_BYTES + 1)
            with self.assertRaises(cc.CheckedCError): cc.binding_for_libraries(libs, "Fx_c.c")
        with self.subTest(kind="oversize"): oversize()
        with self.subTest(kind="missing"):
            fresh(); (self.td / "Fx.h").unlink()
            with self.assertRaises(cc.CheckedCError): cc.binding_for_libraries(libs, "Fx_c.c")
        def escape():
            fresh(); (self.td / "Fx.h").unlink()
            with tempfile.TemporaryDirectory(prefix="cc132-out-") as out:
                secret = Path(out) / "Fx.h"; secret.write_bytes(FX["Fx.h"]); (self.td / "Fx.h").symlink_to(secret)
                with self.assertRaises(cc.CheckedCError): cc.binding_for_libraries(libs, "Fx_c.c")
        with self.subTest(kind="symlink-escape-matching-content"): escape()
    def test_negative_signature_and_binding_grammar(self):
        for bad in ("", "->void", "int32->int32", "float->void", "int32, int32->void", "int32->void ", ",".join(["int8"] * 9) + "->void", "uint32->void", "int32->void:x"):
            with self.subTest(sig=bad), self.assertRaises(cc.CheckedCError): cc.validate_signature(bad)
        for bad in ("A" * 64 + ":fx:int8->void", "0" * 63 + ":fx:int8->void", sha(b"i") + ":9fx:int8->void", sha(b"i") + ":fx:int8 ->void", sha(b"i") + ":fx", "", sha(b"i") + ":fx:int8->void:z"):
            with self.subTest(bind=bad), self.assertRaises(cc.CheckedCError): cc.validate_binding(bad)
    def test_negative_index_schema_canonical_and_pinned_path(self):
        good = {"Fx_c.c": b"c", "Fx.h": b"h"}; spaced = json.dumps({"version": 1, "libraries": [{"sources": {k: sha(v) for k, v in good.items()}, "image": "libfx.dylib", "sha256": sha(b"i"), "symbols": {"fx": "int8->void"}}]}).encode()
        cases = [b'{"version":1,"version":1,"libraries":[]}', index_bytes(good, sha(b"i"), {"a": "int8->void", "b": "int8->void"}), index_bytes({"Fx_c.c": b"c", "Fy_c.c": b"c"}, sha(b"i"), {"fx": "int8->void"}), index_bytes({"Fx.h": b"h"}, sha(b"i"), {"fx": "int8->void"}), json.dumps({"version": 2, "libraries": []}, sort_keys=True, separators=(",", ":")).encode(), index_bytes(good, sha(b"i"), {"fx": "int8->void"}, name="sub/lib.dylib"), index_bytes({"../Fx_c.c": b"c"}, sha(b"i"), {"fx": "int8->void"}), index_bytes(good, sha(b"i"), {"fx": "int8->void"}) + b"\n", spaced]
        for raw in cases:
            with self.subTest(raw=raw[:40]), self.assertRaises(cc.CheckedCError): cc.parse_index(raw)
        with self.assertRaises(cc.CheckedCError): cc.load_index(str(self.td / "manifest.json"))
        with self.assertRaises(cc.CheckedCError): cc.binding_for("Fx_c.c", {})  # missing index refuses
    def test_regression_legacy_refuses_c_companion(self):
        recipe = ["--make", "-O2", "-o", "Fx", "Fx.hs", "Fx_c.c"]
        with self.assertRaises(adapter.AdapterError) as ctx: adapter.compile_arguments(recipe)
        self.assertIn("unsupported C companion source", str(ctx.exception))
        with self.assertRaises(adapter.AdapterError): adapter.compile_arguments(recipe, checked_c_environ={}, checked_c_out={})
    def test_negative_ambient_binding_and_index_stripped_from_compile_env(self):
        target = adapter.InstalledTarget(Path("/x/bin/ghc"), Path("/x"), Path("/j"), "9.14", "0" * 64, "0" * 64, "25")
        clean = adapter.compiler_environment({cc.BINDING_ENV: "ambient", cc.INDEX_ENV: "/nix/store/x", "PATH": "/usr/bin"}, target)
        self.assertNotIn(cc.BINDING_ENV, clean); self.assertNotIn(cc.INDEX_ENV, clean)
    def test_regression_compile_arguments_records_source_and_index_not_binding(self):
        env = {cc.INDEX_ENV: FAKE_INDEX, cc.BINDING_ENV: "ambient"}; out = {}
        with mock.patch.object(cc, "bindings_for", return_value=[f"{sha(b'img')}:fx:int8->void"]) as bf:
            got = adapter.compile_arguments(["--make", "-O2", "-o", "Fx", "Fx.hs", "Fx_c.c"], checked_c_environ=env, checked_c_out=out)
        self.assertEqual(got, ["-O2", "-o", "Fx", "Fx.hs"]); self.assertEqual(out, {"c_source": "Fx_c.c", "index": FAKE_INDEX}); self.assertNotIn("binding", out); bf.assert_called_once_with("Fx_c.c", env)
        with mock.patch.object(cc, "bindings_for", return_value=["not-a-binding"]), self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make", "-O2", "-o", "Fx", "Fx.hs", "Fx_c.c"], checked_c_environ=env, checked_c_out={})
    def seam(self, args, mock_validation=True):
        boot = self.td / "boot.jar"; boot.write_bytes(b"\xca\xfe\xba\xbeboot"); profile = self.td / "p.sb"; profile.write_bytes(b"(version 1)\n")
        exe = self.td / "exe-ghc"; target = adapter.InstalledTarget(exe, self.td, self.td, "9.14", "0" * 64, "0" * 64, "25", production_boot_jar=boot, ghc_libdir=self.td)
        env = {adapter.PROFILE_ENV: str(profile), cc.INDEX_ENV: FAKE_INDEX, cc.BINDING_ENV: "ambient", "PATH": "/usr/bin"}
        seen = {}
        def record_launch(argv, env, *, backpack_elaborate_stem):
            self.assertIsNone(backpack_elaborate_stem)
            seen.update(argv=list(argv), env=dict(env))
            return 0
        bf = mock.Mock(return_value=[f"{sha(b'img')}:fx:int8->void"])
        patches = [mock.patch.object(adapter, "load_target", return_value=target),
                   mock.patch.object(adapter, "run_compiler_and_forward", side_effect=record_launch)]
        if mock_validation: patches.append(mock.patch.object(cc, "bindings_for", bf))
        err = io.StringIO()
        with ExitStack() as stack:
            [stack.enter_context(p) for p in patches]; stack.enter_context(redirect_stderr(err)); code = adapter.main(args, env)
        return code, err.getvalue(), seen, bf, boot, profile, exe
    def test_positive_launch_seam_appends_c_once_at_end_and_sets_only_index(self):
        stage(self.td, FX)  # staged content present; validation mocked at seam
        code, err, seen, bf, boot, profile, exe = self.seam(["--make", "-O2", "-o", "Fx", "Fx.hs", "Fx_c.c"])
        self.assertEqual((code, err), (0, "")); bf.assert_called_once()
        expected = [adapter.SANDBOX, "-f", str(profile), str(exe), *argv_mod.production_argv(["-O2", "-o", "Fx", "Fx.hs"], boot), "Fx_c.c"]
        self.assertEqual(seen["argv"], expected); self.assertEqual(seen["argv"].count("Fx_c.c"), 1); self.assertEqual(seen["argv"][-1], "Fx_c.c")
        self.assertEqual(seen["env"].get(cc.INDEX_ENV), FAKE_INDEX); self.assertNotIn(cc.BINDING_ENV, seen["env"])
    def test_negative_launch_seam_ordinary_and_hostile_never_set_index_or_binding(self):
        code, err, seen, bf, boot, profile, exe = self.seam(["--make", "-O2", "-o", "Fx", "Fx.hs"])
        self.assertEqual((code, err), (0, "")); bf.assert_not_called()
        self.assertEqual(seen["env"].get(cc.INDEX_ENV), None); self.assertNotIn(cc.BINDING_ENV, seen["env"]); self.assertNotIn("Fx_c.c", seen["argv"])
        for bad in ("/abs/Fx_c.c", "../Fx_c.c", "./Fx_c.c", "sub/Fx_c.c"):
            with self.subTest(hostile=bad):
                c2, _e2, s2, _b, *_ = self.seam(["--make", "-O2", "-o", "Fx", "Fx.hs", bad], mock_validation=False)
                self.assertNotEqual(c2, 0); self.assertEqual(s2, {})
@unittest.skipUnless(REAL_INDEX and Path(REAL_INDEX).is_file() and (UPSTREAM / "T23034_c.c").is_file() and (UPSTREAM / "T23034.h").is_file(), "requires pinned index and T23034 fixture")
class CcLiveIndexTest(unittest.TestCase):
    def staged_dir(self, td: Path, tamper: bool = False) -> Path:
        for name in ("T23034_c.c", "T23034.h", "T23034.hs"):
            data = (UPSTREAM / name).read_bytes(); (td / name).write_bytes(data + b"//tamper\n" if tamper and name.endswith(".c") else data)
        return td
    def run_adapter(self, args, cwd: Path):
        out = {}; env = {cc.INDEX_ENV: REAL_INDEX}; prev = os.getcwd(); os.chdir(cwd)
        try: return adapter.compile_arguments(args, checked_c_environ=env, checked_c_out=out), out
        finally: os.chdir(prev)
    def test_positive_t23034_recipe_strips_c_and_records_source_and_index(self):
        with tempfile.TemporaryDirectory(prefix="cc132-live-") as td:
            self.staged_dir(Path(td)); recipe = ["--make", "-O2", "-o", "T23034", "T23034.hs", "T23034_c.c"]; got, out = self.run_adapter(recipe, Path(td))
            self.assertEqual(got, ["-O2", "-o", "T23034", "T23034.hs"]); self.assertEqual(out, {"c_source": "T23034_c.c", "index": REAL_INDEX}); self.assertNotIn("binding", out)
            entry = [r for r in cc.load_index(REAL_INDEX) if "T23034_c.c" in r["sources"]][0]
            with chdir(td): binding = cc.binding_for_libraries([entry], "T23034_c.c")
            self.assertEqual(cc.validate_binding(binding), (entry["sha256"], *next(iter(entry["symbols"].items()))))
    def test_negative_live_profiles_and_tamper_refuse(self):
        cases = [["-c", "-o", "T23034", "T23034.hs", "T23034_c.c"], ["--make", "T23034.hs", "T23034_c.c"], ["--make", "-o", "T23034", "T23034.hs", "T23034_c.c", "T23034_c.c"], ["--make", "-o", "T23034", "T23034.hs", "T23034_c.c", "-optl-L/tmp"], ["--make", "-fno-code", "-o", "T23034", "T23034.hs", "T23034_c.c"], ["T23034.hs", "T23034_c.c"], ["--make", "-o", "T23034", "T23034.hs", "/abs/T23034_c.c"]]
        with tempfile.TemporaryDirectory(prefix="cc132-neg-") as td:
            self.staged_dir(Path(td))
            for args in cases:
                with self.subTest(args=args), self.assertRaises(adapter.AdapterError): self.run_adapter(args, Path(td))
            self.staged_dir(Path(td), tamper=True)
            with self.assertRaises(adapter.AdapterError): self.run_adapter(["--make", "-o", "T23034", "T23034.hs", "T23034_c.c"], Path(td))
if __name__ == "__main__": unittest.main()
