#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for the ghc-jvm-link wire bump v2 -> v3 (link239 / wire122).

Regression: a fully valid v2 manifest (checked forwarding included) was the
accepted wire version; it must now refuse deterministically even with no
forwarding evidence, because decode gates on version before any binding.
Positive (+): a true v3 manifest round-trips byte-exactly, checked
forwarding yields forwarding evidence, plain v3 yields none, and the
reachability index accepts the same v3 envelope. RTS ABI is unchanged.
Negative (-): v4/string/missing versions, truncated or non-canonical JSON,
bad RTS ABI, and a forwarded row carrying result_reps all refuse closed.
The probe is built standalone from the real LinkMetadata +
MetadataReachability modules; no build beyond that.
"""
from __future__ import annotations
import json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE_HS = """module Main (main) where
import LinkMetadata (decodeManifest, encodeManifest, forwardingEvidence,
                     linkVersion, parseCanonical)
import MetadataReachability (analyzeReachability)
import System.Environment (getArgs)
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("manifest" : file : _) -> do
      content <- readFile file
      putStrLn ("VERSION=" ++ show linkVersion)
      case decodeManifest content of
        Left e -> putStrLn ("DECODE=LEFT " ++ e)
        Right m -> do
          putStrLn "DECODE=RIGHT"
          putStrLn ("ROUNDTRIP=" ++ if encodeManifest m == content then "OK" else "BAD")
          case forwardingEvidence m of
            Left e -> putStrLn ("FWD=LEFT " ++ e)
            Right Nothing -> putStrLn "FWD=NOTHING"
            Right (Just _) -> putStrLn "FWD=JUST"
    ("reach" : entryFile : linkFile : _) -> do
      entryText <- readFile entryFile
      linkText <- readFile linkFile
      case (parseCanonical entryText, parseCanonical linkText) of
        (Left e, _) -> putStrLn ("REACH=LEFT " ++ e)
        (_, Left e) -> putStrLn ("REACH=LEFT " ++ e)
        (Right entry, Right link) -> case analyzeReachability entry [link] of
          Left e -> putStrLn ("REACH=LEFT " ++ e)
          Right _ -> putStrLn "REACH=RIGHT"
    _ -> putStrLn "LEFT usage"
"""
ABI = "ghc-jvm-rts-0.4-draft"

def ident(module, name, entity="binding"):
    return dict(entity=entity, unit="main", module=module, name=name, ns="v")

def manifest(version=3, bindings=(), abi=ABI, module="Lib"):
    doc = dict(format="ghc-jvm-link", version=version, rts_abi=abi,
               unit="main", module=module, **{"class": "hs/main/" + module},
               bindings=list(bindings), imports=[], statics=[],
               constructors=[], static_defs=[])
    return json.dumps(doc, sort_keys=True, separators=(",", ":"))

FWD = dict(id=ident("Lib", "f"), kind="function", refs=[], label=0, arity=3,
           arg_reps=["lifted", "int"], forwarded=True)
PLAIN = dict(id=ident("Lib", "g"), kind="function", refs=[], label=1,
             arity=1, arg_reps=["int"], result_reps=["lifted"])
MAIN_ID = ident(":Main", "main")

class Wire122TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-wire122-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat",
               "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
               "-Wmissing-export-lists", "-Wno-name-shadowing", "-cpp",
               "-package", "containers", f"-i{ROOT}/native-hs/driver",
               "Probe.hs", "-o", "probe"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=600, capture_output=True)
        if res.returncode != 0:
            raise AssertionError(f"standalone probe build refused:\n{res.stderr.decode('utf-8', 'replace')}")
        cls.probe = str(cls.work / "probe")
    def run_probe(self, *args):
        res = subprocess.run([self.probe, *args], cwd=self.work, timeout=60, capture_output=True, text=True)
        self.assertEqual(res.returncode, 0, f"probe must fail closed, not crash:\n{res.stderr}")
        return res.stdout
    def manifest_probe(self, text):
        doc = self.work / "case.link.json"; doc.write_text(text, encoding="utf-8")
        return self.run_probe("manifest", str(doc))
    def reach_probe(self, version):
        entry = dict(declaring_module="Main", entry=MAIN_ID, io=True, schema=1)
        rows = [dict(id=MAIN_ID, kind="function", refs=[])]
        for name, doc in [("entry.json", entry)]:
            (self.work / name).write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")), encoding="utf-8")
        (self.work / "reach.link.json").write_text(manifest(version, rows, module="Main"), encoding="utf-8")
        return self.run_probe("reach", str(self.work / "entry.json"), str(self.work / "reach.link.json"))
    def test_regression_stale_v2_refused_with_and_without_forwarding(self):
        for rows in ([FWD], [PLAIN], []):
            with self.subTest(rows=rows):
                out = self.manifest_probe(manifest(2, rows))
                self.assertIn("DECODE=LEFT link manifest: not a version 3 link manifest", out)
    def test_regression_production_sources_pin_link_version(self):
        def src(p): return (ROOT / p).read_text(encoding="utf-8")
        self.assertIn("linkVersion = 3", src("native-hs/driver/LinkMetadata.hs"))
        for path, good in [("native-hs/driver/MetadataReachability.hs", "JNum linkVersion"),
                           ("native-hs/driver/MetadataPruneCompact.hs", "show linkVersion"),
                           ("native-hs/driver/SelfHostedCompilerMain.hs", "LM.linkVersion"),
                           ("native-hs/codegen/EnvelopePackager.hs", "LM.linkVersion")]:
            self.assertIn(good, src(path), path)
        for path in ["native-hs/driver/LinkMetadata.hs", "native-hs/driver/MetadataReachability.hs",
                     "native-hs/driver/MetadataPruneCompact.hs", "native-hs/driver/SelfHostedCompilerMain.hs"]:
            text = src(path)
            for banned in ('JNum 2)', 'CNum "2"', "version 2", "linkVersion = 2"):
                self.assertNotIn(banned, text, f"{path}: {banned}")
    def test_positive_v3_roundtrip_checked_forwarding_and_plain(self):
        out = self.manifest_probe(manifest(3, [FWD, PLAIN]))
        self.assertIn("VERSION=3", out); self.assertIn("DECODE=RIGHT", out)
        self.assertIn("ROUNDTRIP=OK", out); self.assertIn("FWD=JUST", out)
        out = self.manifest_probe(manifest(3, [PLAIN]))
        self.assertIn("ROUNDTRIP=OK", out); self.assertIn("FWD=NOTHING", out)
        self.assertIn("REACH=RIGHT", self.reach_probe(3))
    def test_negative_malformed_versions_and_documents_refused(self):
        bad_docs = [manifest(4, [FWD]), manifest("3", [FWD]),
                    manifest(3, [FWD])[:40], manifest(3, [FWD], abi="ghc-jvm-rts-0.0"),
                    manifest(3, [dict(FWD, result_reps=["int"])]),
                    manifest(3, [FWD]).replace(',"', ', "', 1)]
        no_version = json.loads(manifest(3, [FWD])); del no_version["version"]
        bad_docs.append(json.dumps(no_version, sort_keys=True, separators=(",", ":")))
        for doc in bad_docs:
            with self.subTest(doc=doc[:60]):
                out = self.manifest_probe(doc)
                self.assertTrue("DECODE=RIGHT" not in out, out)
                self.assertNotIn("ROUNDTRIP=OK", out)
        self.assertIn("REACH=LEFT Main: expected ghc-jvm-link version 3", self.reach_probe(2))

if __name__ == "__main__": unittest.main()
