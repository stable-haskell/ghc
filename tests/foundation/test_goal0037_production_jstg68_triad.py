#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise integrated JSTG capture, direct flags, production reentry and faults.
The standalone producer, external GHC, Java and Python are blocked on PATH.
JSTG export may use the ordinary GHC native assembler. The Java runtime
probe runs in a separate sandbox.
"""
from __future__ import annotations
import copy, json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar_mod  # noqa: E402
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
HS = """{-# LANGUAGE MagicHash #-}
module Jstg68 where
import GHC.Exts (Int(I#), Int#)
{-# NOINLINE bump #-}
bump :: Int -> Int
bump x = x + 1
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry x = case bump (I# x) of I# y -> y
"""
BAD = HS.replace("module Jstg68", "module Bad68").replace("x + 1", "x + True")
MAX, MIN = (1 << 63) - 1, -(1 << 63)
def wrap(n): return ((n - MIN) % (1 << 64)) + MIN
def binder_names(doc):
    names, stack = set(), [doc.get("bindings", [])]
    while stack:
        x = stack.pop()
        if isinstance(x, dict):
            i = x.get("id")
            if isinstance(i, dict) and i.get("entity") == "binding" and i.get("module") == "Jstg68": names.add(i.get("name"))
            stack.extend(x.values())
        elif isinstance(x, list): stack.extend(x)
    return names
class ProductionJstg68TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        if not LIBDIR.is_dir(): raise unittest.SkipTest(f"missing GHC_JVM_GHC_LIBDIR artifact: {LIBDIR}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-jstg68-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "Jstg68.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "Bad68.hs").write_text(BAD, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "runghc", "ghc-jvm-frontend", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = {k: v for k, v in os.environ.items() if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR", "BOOT_ARCHIVE_JAR")}
        cls.env.update(PATH=f"{cls.shims}:{os.environ['PATH']}", GHC_JVM_EXE_GHC=str(EXE), GHC_JVM_GHC_LIBDIR=str(LIBDIR), HOME=str(cls.cwd), TMPDIR=str(cls.cwd))
        cls.env.pop("GHCRTS", None)
        self = cls(); cls.doc_a = self.jstg_out("outA"); cls.doc_a_data = self.check_identity(cls.doc_a)
        self.reenter(cls.doc_a, "reentry.jar")
        with zipfile.ZipFile(cls.cwd / "reentry.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/Jstg68.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in jar.namelist()), jar.namelist())
        # The simplified -O1 program can inline the Int dictionary.
        # Exercise the external boot binding with a separate -O0 capture.
        unopt = self.jstg_out("unoptimized", opt="-O0")
        self.reenter(unopt, "unoptimized.jar")
        with zipfile.ZipFile(cls.cwd / "unoptimized.jar") as jar:
            manifest = json.loads(jar.read("hs/main/Jstg68.link.json"))
        self.assertTrue(any(i["id"]["module"] == "GHC.Internal.Num" and i["id"]["unit"] == "ghc-internal" and i["id"]["name"].startswith("$fNumInt") for i in manifest["imports"] + manifest["statics"]), manifest)
        self.assertIn("LOADER-OK hs/main/Jstg68", self.java("LoaderProbe", "reentry.jar", "hs/main/Jstg68"))
    def compile_command(self, argv, ok=True):
        if sys.platform == "darwin":
            profile = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                       f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))')
            argv = ["/usr/bin/sandbox-exec", "-p", profile, *argv]
        res = subprocess.run(argv, cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), f"external legacy tool invoked by {argv[:2]}")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000]); return res
    def docs_in(self, outdir):
        d = self.cwd / outdir; return sorted(d.glob("*.jstg.json")) if d.is_dir() else []
    def jstg_out(self, outdir, libdir_flag=False, src="Jstg68.hs", ok=True, opt="-O1"):
        out = self.cwd / outdir; out.mkdir(parents=True, exist_ok=True)
        argv = [str(EXE)] + (["--ghc-libdir", str(LIBDIR)] if libdir_flag else [])
        argv += ["--jstg-out", str(out), opt, "-no-link", "-this-unit-id", "main", src]
        self.compile_command(argv, ok=ok); docs = self.docs_in(outdir)
        if ok: self.assertEqual([d.name for d in docs], ["Jstg68.jstg.json"])
        else: self.assertEqual(docs, [], "refused --jstg-out compile wrote a document")
        return docs[0] if docs else out / "Jstg68.jstg.json"
    def reenter(self, doc, out, ok=True):
        target = self.cwd / out
        if target.exists(): target.unlink()
        local = self.cwd / doc.name
        if Path(doc).resolve() != local.resolve(): shutil.copyfile(doc, local)
        res = self.compile_command([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "--boot-jar", "boot.jar", "-o", out, local.name], ok=ok)
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused reentry wrote a jar")
        return res
    def check_identity(self, path):
        doc = json.loads(Path(path).read_text(encoding="utf-8"))
        self.assertEqual(jar_mod.exe_doc_version_refusals([Path(path)]), [])
        self.assertEqual(doc["format"], "jstg"); self.assertIn(doc["version"], jar_mod.EXE_ACCEPTED_JSTG_VERSIONS)
        self.assertEqual(doc["module"], {"name": "Jstg68", "unit": "main"})
        prof = doc["profile"]; self.assertEqual(prof["jstg_abi"], f"jstg-{doc['version']}")
        self.assertEqual((prof["source_profile"], prof["machine_model"], prof["word_bits"]), ("stable-ghc-9.14", "jvm64", 64))
        iface = doc["interface"]; self.assertEqual(len(iface["hash"]), 32); int(iface["hash"], 16)
        self.assertEqual(iface["imports"], [])  # All imports are external to the home unit.
        self.assertTrue({"entry", "bump"} <= binder_names(doc), binder_names(doc)); return doc
    def raw_java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        elif sys.platform == "linux":
            cmd = ["systemd-run", "--user", "--quiet", "--pipe", "--wait", "--collect",
                   "-p", "PrivateNetwork=yes", "-p", "ProtectSystem=strict", "-p", "ProtectHome=yes",
                   "-p", "NoNewPrivileges=yes", "-p", "PrivateTmp=yes", "-p", "RuntimeMaxSec=110",
                   "-p", "MemoryMax=768M", "-p", "TasksMax=48", "-p", "LimitCPU=90",
                   "-p", f"BindPaths={self.cwd}", "-p", f"WorkingDirectory={self.cwd}", "--", *cmd]
        else: self.fail("No sandbox configured for this platform")
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, *args):
        res = self.raw_java(*args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def run_entry(self, x): return self.java("ghcjvm.rts.Main", "--boot-jar", "boot.jar", "reentry.jar", "Jstg68.entry", str(x)).strip()
    def test_regression_direct_exe_jstg_out_identity(self):
        self.assertEqual(self.doc_a_data["module"], {"name": "Jstg68", "unit": "main"}); self.check_identity(self.doc_a)
    def test_positive_ghc_libdir_shape_same_identity(self):
        doc_b = self.jstg_out("outB", libdir_flag=True)
        data_b = self.check_identity(doc_b)
        self.assertEqual(data_b["interface"]["hash"], self.doc_a_data["interface"]["hash"]); self.assertEqual(data_b["module"], self.doc_a_data["module"])
    def test_positive_reentry_semantics_extremes(self):
        for x in (41, 0, -1, 1, (1 << 32) - 1, 1 << 32, MAX, MIN, MIN + 1, -41): self.assertEqual(self.run_entry(x), str(wrap(x + 1)), f"x={x}")
    def test_negative_malformed_flags_refuse_no_doc(self):
        self.compile_command([str(EXE), "-O1", "-no-link", "-this-unit-id", "main", "Jstg68.hs", "--jstg-out"], ok=False)
        self.compile_command([str(EXE), "--jstg-out", str(self.cwd / "outBogus"), "-O1", "-no-link", "-this-unit-id", "main", "--definitely-not-a-ghc-flag", "Jstg68.hs"], ok=False)
        self.assertEqual(self.docs_in("outBogus"), [])
    def test_negative_malformed_input_and_corrupt_reentry(self):
        self.jstg_out("outBad", src="Bad68.hs", ok=False); self.jstg_out("outGone", src="Missing68.hs", ok=False)
        trunc = self.cwd / "Trunc68.jstg.json"; trunc.write_bytes(self.doc_a.read_bytes()[:64]); self.reenter(trunc, "trunc.jar", ok=False)
        mutated = copy.deepcopy(self.doc_a_data); mutated["version"] = "2.0-draft"
        relabel = self.cwd / "Jstg68.jstg.json"; relabel.write_text(json.dumps(mutated), encoding="utf-8")
        self.assertEqual(jar_mod.exe_doc_version_refusals([relabel]), ["Jstg68.jstg.json:2.0-draft"]); self.reenter(relabel, "relabel.jar", ok=False)
if __name__ == "__main__":
    unittest.main()
