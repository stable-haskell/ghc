#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 cross285 triad: optional renderer root, Python/Haskell parity.

Regression: GHC.Internal.Exception.Type.displayExceptionWithInfo (unnumbered,
declaring module == id module, no ord) is an optional root like
flushStdHandles: unreachable from :Main.main, yet it and its worker must
survive pruning while a dead leaf is dropped. Positive: with no renderer
present, pruning is unchanged (absent is not an error). Negative: two
distinct unnumbered renderer candidates refuse as ambiguous, and a
renderer naming a missing binding refuses (fail closed). The identical
export bytes feed the real Python prune_executable_metadata reference
(via a JAR) and the real Haskell planMetadataTransport; on success the
Haskell plan bytes must equal, byte for byte, the canonical plan built
from the Python-pruned manifests. Both implementations land separately.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, shutil, subprocess, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXC, LIB, REN = "GHC.Internal.Exception.Type", "Lib", "displayExceptionWithInfo"
ENTRY = "META-INF/ghcjvm/entry.json"
SHA = "a" * 64
PROBE = """module Main (main) where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import System.Environment (getArgs)
import MetadataPruneTransport (planMetadataTransport)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> fail "usage: probe EXPORT"
    (path : _) -> do
      raw <- BS.readFile path
      case planMetadataTransport raw of
        Left e -> BS.putStr (C.pack ("REFUSED " ++ e ++ "\\n"))
        Right bs -> BS.putStr bs
"""
def _load():
    spec = importlib.util.spec_from_file_location("cross285_oracle", ROOT / "scripts/prune_executable_metadata.py")
    mod = importlib.util.module_from_spec(spec); spec.loader.exec_module(mod); return mod
oracle = _load()
def ident(m, n, u="main"): return {"entity": "binding", "module": m, "name": n, "ns": "v", "unit": u}
def bnd(m, n, refs, u="main"):
    return {"id": ident(m, n, u), "kind": "function",
            "refs": [ident(r[0], r[1], r[2] if len(r) > 2 else "main") for r in refs]}
def man(m, rows):
    return {"bindings": rows, "constructors": [], "format": "ghc-jvm-link", "module": m,
            "rts_abi": "ghc-jvm-rts-0.4-draft", "version": 3}
ENTRY_DOC = {"declaring_module": ":Main", "entry": ident(":Main", "main"), "io": True, "schema": 1}
def scene(kind):
    main = bnd(":Main", "main", [(LIB, "worker")] if kind == "absent" else [])
    lib = [("Lib.link.json", man(LIB, [bnd(LIB, "worker", []), bnd(LIB, "dead", [])]))]
    if kind == "absent": return [("Main.link.json", man(":Main", [main]))] + lib
    if kind == "ambig":
        rows = [bnd(EXC, REN, [(LIB, "worker")], "base"), bnd(EXC, REN, [(LIB, "worker")], "base2")]
    elif kind == "missing":
        rows = [bnd(EXC, REN, [(LIB, "missing")], "base")]
    else:
        rows = [bnd(EXC, REN, [(LIB, "worker")], "base")]
    return [("Main.link.json", man(":Main", [main])), ("Exc.link.json", man(EXC, rows))] + lib
class Cross285TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-cross285-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); (work / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing", f"-i{ROOT}/native-hs/driver",
               "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "text", "Probe.hs", "-o", "probe"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True)
        if res.returncode != 0: raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        cls.probe = work / "probe"; cls.res = {k: cls._run(work, k) for k in ("present", "absent", "ambig", "missing")}
    @classmethod
    def _run(cls, work, kind):
        links = scene(kind)
        entry_doc = ENTRY_DOC
        if kind.startswith("unit-"):
            unit = "p1-0" if kind != "unit-malformed" else "-p1"
            entry_doc = dict(ENTRY_DOC, entry=ident(":Main", "main", unit))
            owner = links[0][1]
            owner["unit"] = "different" if kind == "unit-mismatch" else unit
            root = owner["bindings"][0]
            root["id"] = dict(entry_doc["entry"])
            if kind == "unit-duplicate":
                owner["bindings"].append(dict(root))
            if kind == "unit-missing":
                del owner["unit"]
        texts = {p: oracle._canonical(d) for p, d in links}
        export = {"entry": oracle._canonical(entry_doc), "format": "ghc-jvm-metadata-prune-export",
                  "links": [{"metadata": texts[p], "path": p} for p, _ in links],
                  "program_sha256": SHA, "version": 1}
        exp = work / f"{kind}.export.json"; exp.write_text(oracle._canonical(export), encoding="utf-8")
        hs = subprocess.run([str(cls.probe), str(exp)], cwd=work, timeout=60, capture_output=True)
        assert hs.returncode == 0, f"haskell probe crashed ({kind}):\n{hs.stderr.decode('utf-8', 'replace')}"
        hs_val = ("refused", hs.stdout.decode("utf-8", "replace")) if hs.stdout.startswith(b"REFUSED ") else ("ok", hs.stdout)
        src, dst = work / f"{kind}.jar", work / f"{kind}.pruned.jar"
        with zipfile.ZipFile(src, "w") as z:
            z.writestr(ENTRY, oracle._canonical(entry_doc).encode())
            for p, _ in links: z.writestr(p, texts[p].encode())
        try:
            counts = oracle.prune_program_jar(src, dst, validated_sha256=hashlib.sha256(src.read_bytes()).hexdigest())
        except oracle.PruneError as exc:
            return (hs_val, ("refused", str(exc)))
        with zipfile.ZipFile(dst) as z: kept = {p: z.read(p) for p, _ in links}
        return (hs_val, ("ok", kept, counts))
    def _parity(self, kind):
        (hs_kind, hs_val), py = self.res[kind]
        self.assertEqual(hs_kind, "ok", hs_val if hs_kind == "refused" else "")
        self.assertEqual(py[0], "ok", py[1] if py[0] == "refused" else "")
        _, kept, counts = py
        names = {p: [b["id"]["name"] for b in json.loads(v)["bindings"]] for p, v in kept.items()}
        plan = {"counts": {k: str(counts[k]) for k in
                           ("modules", "original_bindings", "kept_bindings", "original_static_defs", "kept_static_defs")},
                "format": "ghc-jvm-metadata-prune-plan",
                "links": [{"metadata": kept[p].decode(), "path": p} for p, _ in scene(kind)],
                "program_sha256": SHA, "version": 1}
        self.assertEqual(hs_val, oracle._canonical(plan).encode(), f"Haskell/Python plan bytes differ ({kind})")
        return names, counts
    def test_named_home_unit_plan_and_refusals(self):
        # Exercise the projected transport on exactly the links given
        # to the independent ZIP reference, including renderer roots.
        kind = "unit-valid"
        self.res = dict(self.res)
        self.res[kind] = self._run(self.probe.parent, kind)
        names, counts = self._parity(kind)
        self.assertEqual({n for values in names.values() for n in values},
                         {"main", REN, "worker"})
        self.assertEqual((counts["original_bindings"], counts["kept_bindings"]), (4, 3))
        for case in ("unit-mismatch", "unit-duplicate", "unit-missing", "unit-malformed"):
            with self.subTest(case=case):
                for result in self._run(self.probe.parent, case):
                    self.assertEqual(result[0], "refused", result)
    def test_regression_renderer_and_worker_stay_dead_pruned(self):
        names, counts = self._parity("present")
        self.assertEqual({n for v in names.values() for n in v}, {"main", REN, "worker"})
        self.assertEqual((counts["original_bindings"], counts["kept_bindings"]), (4, 3))
    def test_positive_absent_renderer_unchanged(self):
        names, counts = self._parity("absent")
        self.assertEqual({n for v in names.values() for n in v}, {"main", "worker"})
        self.assertEqual((counts["original_bindings"], counts["kept_bindings"]), (3, 2))
    def test_negative_ambiguous_renderer_refused_both(self):
        for side, val in self.res["ambig"]:
            self.assertEqual(side, "refused")
            self.assertIn("ambiguous", val); self.assertIn(REN, val)
    def test_negative_missing_dependency_refused_both(self):
        for side, val in self.res["missing"]:
            self.assertEqual(side, "refused"); self.assertIn("missing", val)
if __name__ == "__main__": unittest.main()
