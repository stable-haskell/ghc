#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 pyepoch239: ghc-jvm-link v3 + forwarded evidence triad.
Regression: v2/malformed-forwarded/missing-evidence reused warm; strict
class gate rejected modified-UTF-8 (``C0 80``) pools yet admitted truncated
classes. Positive (+): genuine v3, complete MUTF-8 forwarded pair pass.
Negative (-): v2/v4/non-int/wrong-ABI, malformed shapes, missing/wrong/
duplicate/stray evidence, ``{}`` and incomplete classes refuse strict.
Entry schema 1, RTS ABI, and pure-helper ``{}`` contract stay intact.
"""
from __future__ import annotations
import hashlib, json, os, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as closurejar  # noqa: E402
import production_boot_closure as comp  # noqa: E402
import prune_executable_metadata as prune  # noqa: E402
GOOD = b"\xca\xfe\xba\xbe\x00\x00\x00\x41\x00\x03\x01\x00\x01X\x07\x00\x01\x00\x21\x00\x02\x00\x00" + b"\x00" * 8  # complete minimal class: pool Utf8+Class, no attrs
ABI = "ghc-jvm-rts-0.4-draft"
BASE = ("base", "GHC.Internal.Base"); PANIC = ("ghc-internal", "GHC.Internal.Prim.Panic")
ROOT_ID = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
def canon(doc): return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()
def owner(unit, module): return f"hs/{unit}/" + module.replace(".", "/")
def manifest(unit, module, version=3, abi=ABI, bindings=()):
    return {"format": "ghc-jvm-link", "version": version, "rts_abi": abi, "unit": unit, "module": module,
            "class": owner(unit, module), "bindings": list(bindings), "imports": [], "statics": [], "constructors": [], "static_defs": []}
def entries(unit, module, **kw):
    stem = owner(unit, module); return {stem + ".class": GOOD, stem + ".link.json": canon(manifest(unit, module, **kw))}
def write_pair(path, unit, module, **kw):
    with zipfile.ZipFile(path, "w") as zf:
        for name, data in sorted(entries(unit, module, **kw).items()): zf.writestr(name, data)
    return path
def write_program(path, version):
    main = manifest("main", ":Main", version=version, bindings=[{"id": ROOT_ID, "kind": "call", "refs": []}])
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr("META-INF/ghcjvm/entry.json", canon({"declaring_module": ":Main", "entry": ROOT_ID, "io": True, "schema": 1}))
        zf.writestr("hs/main/:Main.class", GOOD); zf.writestr("hs/main/:Main.link.json", canon(main))
    return path
def fwd(**over):
    row = {"id": {"entity": "binding", "unit": BASE[0], "module": BASE[1], "name": "f", "ns": "v"}, "kind": "function",
           "forwarded": True, "label": 3, "arity": 2, "arg_reps": ["lifted", "int"], "refs": []}
    row.update(over); return row
def fwd_class(payloads):
    name = b"GhcForwarders"; cp = b"\x01" + len(name).to_bytes(2, "big") + name + b"\x07\x00\x01"
    attrs = b"".join(b"\x00\x02" + len(p).to_bytes(4, "big") + p for p in payloads)
    return b"\xca\xfe\xba\xbe\x00\x00\x00\x41\x00\x03" + cp + b"\x00\x21\x00\x02\x00\x00\x00\x00\x00\x00\x00\x00" + len(payloads).to_bytes(2, "big") + attrs
def mutf_class(payload):
    nul = b"a\xc0\x80b"; name = b"GhcForwarders"
    cp = b"\x01" + len(nul).to_bytes(2, "big") + nul + b"\x07\x00\x01" + b"\x01" + len(name).to_bytes(2, "big") + name
    return b"\xca\xfe\xba\xbe\x00\x00\x00\x41\x00\x04" + cp + b"\x00\x21\x00\x02\x00\x00\x00\x00\x00\x00\x00\x00\x00\x01" + b"\x00\x03" + len(payload).to_bytes(4, "big") + payload
def fwd_jar(path, bindings, payloads="good"):
    body = canon(manifest(*BASE, bindings=bindings))
    if payloads == "good": payloads = [hashlib.sha256(body).digest()]
    elif isinstance(payloads, bytes): payloads = [payloads]
    stem = owner(*BASE)
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr(stem + ".class", GOOD if payloads is None else fwd_class(payloads))
        zf.writestr(stem + ".link.json", body)
    return path
class PyEpoch239Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pyepoch239-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name); saved = os.environ.pop("GHC_JVM_RTS_CLASSES", None)
        if saved is not None: self.addCleanup(os.environ.__setitem__, "GHC_JVM_RTS_CLASSES", saved)
    def _warm(self):
        exe = self.dir / "ghc"; exe.write_bytes(b"exe"); doc = self.dir / "base_Data.Map.jstg.json"; doc.write_text("{}", encoding="utf-8")
        return closurejar._exe_fingerprint(exe, [], [doc]), self.dir / "absent-audit.json", exe, doc
    def _hit(self, fp, audit, jar, mods):
        return closurejar.production_cache_hit(f"{fp} {closurejar._sha_file(jar)}\n", fp, jar, mods, audit)
    def test_regression_v2_refused_by_every_real_parse(self):
        with self.assertRaises(ValueError): comp.validate_link_manifests(entries(*BASE, version=2), "t")
        v2_panic = write_pair(self.dir / "v2boot.jar", *PANIC, version=2)
        with self.assertRaises(ValueError): closurejar.production_boot_modules(v2_panic)
        out = self.dir / "merged.jar"; out.write_bytes(b"keep-me"); v3_base = write_pair(self.dir / "v3boot.jar", *BASE)
        with self.assertRaises(ValueError): comp.combine_boot_closure(v3_base, v2_panic, out)
        self.assertEqual(out.read_bytes(), b"keep-me")
        prog = write_program(self.dir / "v2prog.jar", version=2); dst = self.dir / "v2pruned.jar"
        with self.assertRaises(prune.PruneError): prune.prune_program_jar(prog, dst, validated_sha256=hashlib.sha256(prog.read_bytes()).hexdigest())
        self.assertFalse(dst.exists())
    def test_positive_v3_passes_every_real_parse(self):
        self.assertEqual(comp._LINK_VERSION, 3); self.assertEqual(comp.LINK_EPOCH, "ghc-jvm-link-3"); self.assertEqual(closurejar.CLOSURE_LINK_EPOCH, "ghc-jvm-link-3")
        both = {**entries(*BASE), **entries(*PANIC)}; self.assertEqual(comp.validate_link_manifests(both, "t"), {BASE[1], PANIC[1]})
        stem = owner(*BASE); self.assertEqual(comp.validate_link_manifests({stem + ".link.json": b"{}"}, "t"), {BASE[1]})  # {} compat intact
        panic = write_pair(self.dir / "v3boot.jar", *PANIC); self.assertEqual(closurejar.production_boot_modules(panic), {PANIC[1]})
        base = write_pair(self.dir / "v3base.jar", *BASE); merged = self.dir / "merged.jar"
        comp.combine_boot_closure(base, panic, merged)
        with zipfile.ZipFile(merged) as zf: self.assertEqual(len(zf.namelist()), 4)
        prog = write_program(self.dir / "v3prog.jar", version=3); kept = prune.prune_program_jar(prog, self.dir / "v3pruned.jar", validated_sha256=hashlib.sha256(prog.read_bytes()).hexdigest())
        self.assertEqual(kept["kept_bindings"], 1)
    def test_negative_warm_v2_reuse_misses_and_epoch_binds(self):
        fp, audit, exe, doc = self._warm(); fresh = write_pair(self.dir / "fresh.jar", "base", "Data.Map"); self.assertTrue(self._hit(fp, audit, fresh, {"Data.Map"}))
        warm = write_pair(self.dir / "warm-v2.jar", "base", "Data.Map", version=2); self.assertTrue(closurejar.verify_loader("java", (), warm))  # CAFEBABE fast path passes only
        self.assertFalse(closurejar.production_emitted_set_matches(warm, {"Data.Map"})); self.assertFalse(self._hit(fp, audit, warm, {"Data.Map"}))
        self.assertFalse(closurejar.production_cache_hit(f"{'0' * 64} {closurejar._sha_file(warm)}\n", fp, warm, {"Data.Map"}, audit))
        orig = closurejar.CLOSURE_LINK_EPOCH; closurejar.CLOSURE_LINK_EPOCH = "ghc-jvm-link-2"
        try: self.assertNotEqual(fp, closurejar._exe_fingerprint(exe, [], [doc]))
        finally: closurejar.CLOSURE_LINK_EPOCH = orig
        for label, kw in {"v4": {"version": 4}, "str": {"version": "3"}, "bool": {"version": True}, "float": {"version": 3.0}, "abi": {"abi": "ghc-jvm-rts-0.3"}}.items():
            with self.subTest(label=label), self.assertRaises(ValueError): comp.validate_link_manifests(entries(*BASE, **kw), "t")
    def test_regression_malformed_forwarded_refused(self):
        # Failing-first: only identity was checked, so each shape validated warm.
        bads = [{"forwarded": False}, {"forwarded": 1}, {"forwarded": "true"}, {"kind": "caf"}, {"kind": "call"}, {"label": True}, {"label": -1}, {"label": 1.5}, {"label": "3"}, {"arity": 0}, {"arity": True}, {"arity": 1}, {"arg_reps": ["bogus"]}, {"arg_reps": [1]}, {"arg_reps": "lifted"}, {"result_reps": []}, {"result_reps": None}, {"dead_end": True}, {"bytes": "00"}, {"refusal": "x"}]
        for over in bads:
            with self.subTest(over=over), self.assertRaises(ValueError): comp.validate_link_manifests(entries(*BASE, bindings=[fwd(**over)]), "t")
        for drop in ("kind", "label", "arity", "arg_reps"):
            row = fwd(); del row[drop]
            with self.subTest(drop=drop), self.assertRaises(ValueError): comp.validate_link_manifests(entries(*BASE, bindings=[row]), "t")
        doc = manifest(*BASE, bindings=[fwd()]); doc["imports"] = [{"id": ROOT_ID, "forwarded": True}]; stem = owner(*BASE)
        with self.assertRaises(ValueError): comp.validate_link_manifests({stem + ".class": GOOD, stem + ".link.json": canon(doc)}, "t")  # imports never carry forwarded
    def test_forwarded_pairing_preflight_and_warm_hit(self):
        fp, audit, _exe, _doc = self._warm(); good = fwd_jar(self.dir / "fwd.jar", [fwd()])
        self.assertEqual(comp.validate_installed_link_archive(good), {BASE[1]}); self.assertTrue(self._hit(fp, audit, good, {BASE[1]}))
        self.assertEqual(comp.validate_link_manifests(entries(*BASE, bindings=[fwd()]), "t"), {BASE[1]})  # pure-helper shape-only contract
        digest = hashlib.sha256(canon(manifest(*BASE, bindings=[fwd()]))).digest(); cases = {"missing": ([fwd()], None), "wrong": ([fwd()], b"\x00" * 32),
                 "duplicate": ([fwd()], [digest, digest]), "stray": ([], "good"),
                 "malformed": ([fwd(forwarded=False)], "good")}
        for label, (bindings, payloads) in cases.items():
            jar = fwd_jar(self.dir / f"fwd-{label}.jar", bindings, payloads)
            with self.subTest(label=label), self.assertRaises(ValueError): comp.validate_installed_link_archive(jar)
            self.assertFalse(closurejar.production_emitted_set_matches(jar, {BASE[1]})); self.assertFalse(self._hit(fp, audit, jar, {BASE[1]}))
        ph = self.dir / "placeholder.jar"; stem = owner(*BASE)
        with zipfile.ZipFile(ph, "w") as zf:
            zf.writestr(stem + ".class", GOOD); zf.writestr(stem + ".link.json", b"{}")
        with self.assertRaises(ValueError): comp.validate_installed_link_archive(ph)
        self.assertFalse(self._hit(fp, audit, ph, {BASE[1]}))  # no placeholder cache hit
    def test_mutf8_valid_and_incomplete_class_refused_strict(self):
        # Regression: strict UTF-8 rejected C0 80 valid pairs yet admitted truncated classes.
        # (+) complete MUTF-8 pair passes strict+hit; (-) incomplete/missing classes refuse strict, non-strict intact.
        fp, audit, _e, _d = self._warm(); stem = owner(*BASE); body = canon(manifest(*BASE, bindings=[fwd()])); good = self.dir / "mutf.jar"
        with zipfile.ZipFile(good, "w") as zf:
            zf.writestr(stem + ".class", mutf_class(hashlib.sha256(body).digest())); zf.writestr(stem + ".link.json", body)
        self.assertEqual(comp.validate_installed_link_archive(good), {BASE[1]}); self.assertTrue(self._hit(fp, audit, good, {BASE[1]}))
        plain = canon(manifest(*BASE)); bads = {"header-only": b"\xca\xfe\xba\xbe\x00\x00\x00\x41", "truncated": GOOD[:-1], "trailing": GOOD + b"\x00", "bad-mutf8": GOOD.replace(b"X", b"\xff"), "not-a-class": b"class-bytes", "len-lies": mutf_class(b"\x00" * 32).replace(b"\x01\x00\x04a\xc0\x80b", b"\x01\x00\x03a\xc0\x80b")}
        for label, klass in bads.items():
            with self.subTest(label=label):
                jar = self.dir / f"bad-{label}.jar"
                with zipfile.ZipFile(jar, "w") as zf:
                    zf.writestr(stem + ".class", klass); zf.writestr(stem + ".link.json", plain)
                with self.assertRaises(ValueError): comp.validate_installed_link_archive(jar)
                self.assertFalse(closurejar.production_emitted_set_matches(jar, {BASE[1]})); self.assertFalse(self._hit(fp, audit, jar, {BASE[1]}))
        lone = {stem + ".link.json": plain}
        self.assertEqual(comp.validate_link_manifests(lone, "t"), {BASE[1]})  # pure helper: no class inspection
        with self.assertRaises(ValueError): comp.validate_link_manifests(lone, "t", require_current_schema=True)  # strict: missing paired class

if __name__ == "__main__":
    unittest.main()
