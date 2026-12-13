#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 pyepoch239: ghc-jvm-link v2 -> v3 triad (INV-COMP-008).

Regression: genuine v2 manifests (current real boot.jar shape) must refuse
on every Python parse door. Positive (+): v3 passes the real parses --
shared validation, production boot jar, merge, prune, fresh cache hit.
Negative (-): v2/v4/non-int/wrong-ABI refuse, and a warm v2 closure
archive misses despite matching bound digest+SHA and fast-path headers.
Entry schema 1, the RTS ABI string, and ``{}`` placeholders stay intact.
"""
from __future__ import annotations
import hashlib, json, os, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as closurejar  # noqa: E402
import production_boot_closure as comp  # noqa: E402
import prune_executable_metadata as prune  # noqa: E402
GOOD = b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + b"\x00" * 24
ABI = "ghc-jvm-rts-0.4-draft"
BASE = ("base", "GHC.Internal.Base")
PANIC = ("ghc-internal", "GHC.Internal.Prim.Panic")
ROOT_ID = {"entity": "binding", "module": ":Main", "name": "main",
           "ns": "v", "unit": "main"}

def canon(doc):
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()

def owner(unit, module):
    return f"hs/{unit}/" + module.replace(".", "/")

def manifest(unit, module, version=3, abi=ABI, bindings=()):
    return {"format": "ghc-jvm-link", "version": version, "rts_abi": abi,
            "unit": unit, "module": module, "class": owner(unit, module),
            "bindings": list(bindings), "imports": [], "statics": [],
            "constructors": [], "static_defs": []}

def entries(unit, module, **kw):
    stem = owner(unit, module)
    return {stem + ".class": GOOD,
            stem + ".link.json": canon(manifest(unit, module, **kw))}

def write_pair(path, unit, module, **kw):
    with zipfile.ZipFile(path, "w") as zf:
        for name, data in sorted(entries(unit, module, **kw).items()):
            zf.writestr(name, data)
    return path

def write_program(path, version):
    main = manifest("main", ":Main", version=version,
                    bindings=[{"id": ROOT_ID, "kind": "call", "refs": []}])
    entry = {"declaring_module": ":Main", "entry": ROOT_ID, "io": True,
             "schema": 1}
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr("META-INF/ghcjvm/entry.json", canon(entry))
        zf.writestr("hs/main/:Main.class", GOOD)
        zf.writestr("hs/main/:Main.link.json", canon(main))
    return path

class PyEpoch239Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pyepoch239-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        saved = os.environ.pop("GHC_JVM_RTS_CLASSES", None)
        if saved is not None:
            self.addCleanup(os.environ.__setitem__, "GHC_JVM_RTS_CLASSES", saved)

    def test_regression_v2_refused_by_every_real_parse(self):
        with self.assertRaises(ValueError):
            comp.validate_link_manifests(entries(*BASE, version=2), "t")
        v2_panic = write_pair(self.dir / "v2boot.jar", *PANIC, version=2)
        with self.assertRaises(ValueError):
            closurejar.production_boot_modules(v2_panic)
        out = self.dir / "merged.jar"
        out.write_bytes(b"keep-me")
        v3_base = write_pair(self.dir / "v3boot.jar", *BASE)
        with self.assertRaises(ValueError):
            comp.combine_boot_closure(v3_base, v2_panic, out)
        self.assertEqual(out.read_bytes(), b"keep-me")
        prog = write_program(self.dir / "v2prog.jar", version=2)
        dst = self.dir / "v2pruned.jar"
        with self.assertRaises(prune.PruneError):
            prune.prune_program_jar(prog, dst, validated_sha256=hashlib.sha256(
                prog.read_bytes()).hexdigest())
        self.assertFalse(dst.exists())

    def test_positive_v3_passes_every_real_parse(self):
        self.assertEqual(comp._LINK_VERSION, 3)
        self.assertEqual(comp.LINK_EPOCH, "ghc-jvm-link-3")
        self.assertEqual(closurejar.CLOSURE_LINK_EPOCH, "ghc-jvm-link-3")
        both = {**entries(*BASE), **entries(*PANIC)}
        self.assertEqual(comp.validate_link_manifests(both, "t"),
                         {BASE[1], PANIC[1]})
        stem = owner(*BASE)  # headerless {} placeholder compat intact
        self.assertEqual(comp.validate_link_manifests(
            {stem + ".link.json": b"{}"}, "t"), {BASE[1]})
        panic = write_pair(self.dir / "v3boot.jar", *PANIC)
        self.assertEqual(closurejar.production_boot_modules(panic), {PANIC[1]})
        base = write_pair(self.dir / "v3base.jar", *BASE)
        merged = self.dir / "merged.jar"
        comp.combine_boot_closure(base, panic, merged)
        with zipfile.ZipFile(merged) as zf:
            self.assertEqual(len(zf.namelist()), 4)
        prog = write_program(self.dir / "v3prog.jar", version=3)
        kept = prune.prune_program_jar(prog, self.dir / "v3pruned.jar",
            validated_sha256=hashlib.sha256(prog.read_bytes()).hexdigest())
        self.assertEqual(kept["kept_bindings"], 1)

    def test_negative_warm_v2_reuse_misses_and_epoch_binds(self):
        exe = self.dir / "ghc"
        exe.write_bytes(b"exe")
        doc = self.dir / "base_Data.Map.jstg.json"
        doc.write_text("{}", encoding="utf-8")
        fp = closurejar._exe_fingerprint(exe, [], [doc])
        fresh = write_pair(self.dir / "fresh.jar", "base", "Data.Map")
        audit = self.dir / "absent-audit.json"
        self.assertTrue(closurejar.production_cache_hit(
            f"{fp} {closurejar._sha_file(fresh)}\n", fp, fresh, {"Data.Map"}, audit))
        warm = write_pair(self.dir / "warm-v2.jar", "base", "Data.Map", version=2)
        # CAFEBABE fast path passes; the production gate must not reuse warm v2.
        self.assertTrue(closurejar.verify_loader("java", (), warm))
        self.assertFalse(closurejar.production_emitted_set_matches(warm, {"Data.Map"}))
        self.assertFalse(closurejar.production_cache_hit(
            f"{fp} {closurejar._sha_file(warm)}\n", fp, warm, {"Data.Map"}, audit))
        self.assertFalse(closurejar.production_cache_hit(
            f"{'0' * 64} {closurejar._sha_file(warm)}\n", fp, warm, {"Data.Map"}, audit))
        orig = closurejar.CLOSURE_LINK_EPOCH
        closurejar.CLOSURE_LINK_EPOCH = "ghc-jvm-link-2"
        try:
            self.assertNotEqual(fp, closurejar._exe_fingerprint(exe, [], [doc]))
        finally:
            closurejar.CLOSURE_LINK_EPOCH = orig
        for label, kw in {"v4": {"version": 4}, "str": {"version": "3"},
                          "bool": {"version": True}, "float": {"version": 3.0},
                          "abi": {"abi": "ghc-jvm-rts-0.3"}}.items():
            with self.subTest(label=label):
                with self.assertRaises(ValueError):
                    comp.validate_link_manifests(entries(*BASE, **kw), "t")

if __name__ == "__main__":
    unittest.main()
