#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 topcollision47: duplicate top-level identities in filepath.

Regression: in System.OsPath and System.OsPath.Posix the exported
wrappers for pathSeparator/searchPathSeparator/extSeparator and the
private W8# definitions they forward to carried the same identity.
Positive (+): public identity unchanged (no ``ord``), only the private
constructor definition carries an ordinal, the forwarding reference
resolves uniquely to it, and the genuine doc is accepted by the exe.
Negative (-): the defaced pre-fix shape (ordinal stripped) is refused
by the real unified exe as a duplicate. Live capture only; no overlays.
"""
from __future__ import annotations
import json, os, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
PINNED_DIR = ("/nix/store/68i012dd53n7gl9i90fcwvx9hhj7pd3c-"
              "ghc-hackage-offline-tarballs")
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402
UNIT = "filepath-1.5.4.0"
MODULES = ("System.OsPath", "System.OsPath.Posix")
SEPS = {"pathSeparator": "47", "searchPathSeparator": "58", "extSeparator": "46"}

def top_binders(doc):
    return [b for item in doc["bindings"]
            for b in (item["binds"] if "binds" in item else [item])]

def canon(ident):
    return json.dumps(ident, sort_keys=True)

def pair(doc, name):
    hits = [b for b in top_binders(doc)
            if b["binder"]["id"].get("name") == name
            and b["binder"]["id"].get("module") == doc["module"]["name"]]
    return ([b for b in hits if b["binder"].get("exported") is True],
            [b for b in hits if b["binder"].get("exported") is False])
class TopCollision47Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.exe = Path(os.environ.get("GHC_JVM_EXE_GHC",
                                      ROOT / ".build/goal0037/stage1/ghc"))
        cls.frontend = Path(os.environ.get(
            "GHC_JVM_TEST_FRONTEND", ROOT / ".build/frontend/bin/ghc-jvm-frontend"))
        for label, path in (("exe", cls.exe), ("frontend", cls.frontend),
                            ("tarball", Path(PINNED_DIR) / f"{UNIT}.tar.gz"),
                            ("ghc source", closure.PINNED_SOURCE)):
            if not path.exists():
                raise unittest.SkipTest(f"missing prerequisite {label}: {path}")
        cls._tmp = tempfile.TemporaryDirectory(prefix="g37-topcollision47-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.work = Path(cls._tmp.name).resolve()
        build = cls.work / UNIT
        link = build / "frontend" / "bin" / "ghc-jvm-frontend"
        link.parent.mkdir(parents=True)
        link.symlink_to(cls.frontend)
        saved = closure.CLOSURE_SPECS
        closure.CLOSURE_SPECS = [s for s in saved if s[1] == UNIT]
        try:
            with mock.patch.dict(os.environ, {
                    "TMPDIR": str(cls.work), "HOME": str(cls.work),
                    "HACKAGE_TARBALL_DIR": PINNED_DIR}):
                os.environ.pop("GHCRTS", None)
                dst = closure.ensure_testsuite_closure(
                    build=build, backend_driver="exe-ghc", exe_ghc=cls.exe)
        finally:
            closure.CLOSURE_SPECS = saved
        cls.docs = {}
        for mod in MODULES:
            path = dst / f"{UNIT}_{mod}.jstg.json"
            if not path.is_file():
                raise AssertionError(f"capture produced no document: {path}")
            cls.docs[mod] = json.loads(path.read_text(encoding="utf-8"))
    def run_exe(self, doc_path, tag):
        outdir = self.work / f"obj-{tag}"
        outdir.mkdir(exist_ok=True)
        env = dict(os.environ, TMPDIR=str(self.work), HOME=str(self.work))
        env.pop("GHCRTS", None)
        # Freeze complete modules independently of their link dependencies.
        # Exercise the production linker itself for malformed definitions.
        args = (["--target=jvm", "--rts-abi=production", "--boot-archive",
                 "-o", str(outdir / "bad.jar")] if tag == "bad" else
                ["--emit-bmstg", "-", "--entry", "isPathSeparator"])
        return subprocess.run([str(self.exe), *args, str(doc_path)],
            cwd=self.work, env=env, timeout=120, capture_output=True)
    def test_regression_public_private_forwarding(self):
        for mod, doc in self.docs.items():
            for name, byte in SEPS.items():
                with self.subTest(module=mod, name=name):
                    pub, priv = pair(doc, name)
                    self.assertEqual((len(pub), len(priv)), (1, 1))
                    pub_id = pub[0]["binder"]["id"]
                    self.assertEqual(pub_id, {
                        "entity": "binding", "unit": UNIT, "module": mod,
                        "name": name, "ns": "v"})
                    priv_id = priv[0]["binder"]["id"]
                    self.assertIsInstance(priv_id.get("ord"), int)
                    self.assertEqual(
                        {k: v for k, v in priv_id.items() if k != "ord"}, pub_id)
                    rhs = priv[0]["rhs"]
                    self.assertEqual((rhs["kind"], rhs["con"]["name"]), ("con", "W8#"))
                    self.assertEqual(rhs["args"][0]["lit"]["value"], byte)
                    body = pub[0]["rhs"]["body"]
                    self.assertEqual((body["e"], body["fun"]), ("app", priv_id))
                    ids = [canon(b["binder"]["id"]) for b in top_binders(doc)]
                    self.assertEqual(ids.count(canon(priv_id)), 1)
                    self.assertEqual(ids.count(canon(pub_id)), 1)
    def test_positive_general_exports_unique_and_ordless(self):
        for mod, doc in self.docs.items():
            with self.subTest(module=mod):
                tops = top_binders(doc)
                ids = [canon(b["binder"]["id"]) for b in tops]
                self.assertEqual(len(ids), len(set(ids)))
                exported = [b["binder"]["id"] for b in tops
                            if b["binder"].get("exported") is True]
                self.assertGreaterEqual(len(exported), 5)
                # isExportedId also marks local GHC workers that escape
                # through unfoldings. Check the public API by occurrence.
                for name in (*SEPS, "pathSeparators", "isPathSeparator"):
                    self.assertEqual([i for i in exported if i["name"] == name],
                                     [{"entity": "binding", "module": mod,
                                       "unit": UNIT, "name": name, "ns": "v"}])
                names = {i["name"] for i in exported}
                self.assertIn("pathSeparators", names)
                self.assertTrue(set(SEPS) <= names)
    def test_positive_genuine_doc_accepted_by_unified_exe(self):
        for mod in MODULES:
            with self.subTest(module=mod):
                src = self.work / f"{UNIT}_{mod}.jstg.json"
                src.write_text(json.dumps(self.docs[mod]), encoding="utf-8")
                res = self.run_exe(src, f"ok-{mod}")
                self.assertEqual(res.returncode, 0,
                                 (res.stderr + res.stdout)[:2000])
                self.assertTrue(res.stdout)
    def test_negative_defaced_duplicate_refused_by_unified_exe(self):
        doc = json.loads(json.dumps(self.docs["System.OsPath"]))
        pub, priv = pair(doc, "pathSeparator")
        del priv[0]["binder"]["id"]["ord"]
        pub[0]["rhs"]["body"]["fun"] = dict(priv[0]["binder"]["id"])
        ids = [canon(b["binder"]["id"]) for b in top_binders(doc)
               if b["binder"]["id"].get("name") == "pathSeparator"]
        self.assertLess(len(set(ids)), len(ids))
        bad = self.work / "defaced.jstg.json"
        bad.write_text(json.dumps(doc), encoding="utf-8")
        res = self.run_exe(bad, "bad")
        self.assertNotEqual(res.returncode, 0)
        self.assertFalse((self.work / "obj-bad/bad.jar").exists())
        out = (res.stdout + res.stderr).decode("utf-8", "replace").lower()
        self.assertIn("duplicate", out)

if __name__ == "__main__":
    unittest.main()
