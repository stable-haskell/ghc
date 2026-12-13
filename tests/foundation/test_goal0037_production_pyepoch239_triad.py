#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 pyepoch239: ghc-jvm-link v3 + forwarded evidence triad.
Regression: v2/malformed-forwarded/missing-evidence reused warm; strict
class gate rejected MUTF-8 pools yet admitted truncated/empty-CP classes.
Positive (+): genuine v3, complete actual-bytecode MUTF-8 forwarded pair.
Negative (-): v2/v4/ABI, malformed shapes, missing/wrong evidence, ``{}``,
empty/hole/bad-this/bad-super/bad-attr classes refuse strict (no JDK here).
"""
from __future__ import annotations
import hashlib, json, os, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as closurejar  # noqa: E402
import production_boot_closure as comp  # noqa: E402
import prune_executable_metadata as prune  # noqa: E402
def _u2(n): return n.to_bytes(2, "big")
def actual_class(owner, payloads=(), this_i=2, super_i=4, attr_name=10, method_name=5, long_hole=False):  # HotSpot-loadable: this=owner, super=Object, <init>()V->super
    o = owner.encode()
    cp = [b"\x01" + _u2(len(o)) + o, b"\x07\x00\x01", b"\x01\x00\x10java/lang/Object", b"\x07\x00\x03", b"\x01\x00\x06<init>", b"\x01\x00\x03()V", b"\x0c\x00\x05\x00\x06", b"\x0a\x00\x04\x00\x07", b"\x01\x00\x04Code", b"\x01\x00\x0dGhcForwarders", b"\x01\x00\x04a\xc0\x80b"]
    if long_hole: cp.append(b"\x05" + b"\x00" * 8)  # entry 12, hole 13
    code = b"\x00\x01\x00\x01\x00\x05\x2a\xb7\x00\x08\xb1\x00\x00\x00\x00"
    method = b"\x00\x01" + _u2(method_name) + _u2(6) + b"\x00\x01" + _u2(9) + len(code).to_bytes(4, "big") + code
    attrs = b"".join(_u2(attr_name) + len(p).to_bytes(4, "big") + p for p in payloads)
    return b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + _u2(len(cp) + (2 if long_hole else 1)) + b"".join(cp) + b"\x00\x21" + _u2(this_i) + _u2(super_i) + b"\x00\x00\x00\x00\x00\x01" + method + _u2(len(payloads)) + attrs
ABI = "ghc-jvm-rts-0.4-draft"
BASE = ("base", "GHC.Internal.Base"); PANIC = ("ghc-internal", "GHC.Internal.Prim.Panic")
ROOT_ID = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
def canon(doc): return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()
def owner(unit, module): return f"hs/{unit}/" + module.replace(".", "/")
def manifest(unit, module, version=3, abi=ABI, bindings=()): return {"format": "ghc-jvm-link", "version": version, "rts_abi": abi, "unit": unit, "module": module, "class": owner(unit, module), "bindings": list(bindings), "imports": [], "statics": [], "constructors": [], "static_defs": []}
def entries(unit, module, **kw): stem = owner(unit, module); return {stem + ".class": actual_class(stem), stem + ".link.json": canon(manifest(unit, module, **kw))}
def write_pair(path, unit, module, **kw):
    with zipfile.ZipFile(path, "w") as zf:
        for name, data in sorted(entries(unit, module, **kw).items()): zf.writestr(name, data)
    return path
def write_program(path, version):
    main = manifest("main", ":Main", version=version, bindings=[{"id": ROOT_ID, "kind": "call", "refs": []}])
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr("META-INF/ghcjvm/entry.json", canon({"declaring_module": ":Main", "entry": ROOT_ID, "io": True, "schema": 1}))
        zf.writestr("hs/main/:Main.class", actual_class("hs/main/:Main")); zf.writestr("hs/main/:Main.link.json", canon(main))
    return path
def fwd(**over):
    row = {"id": {"entity": "binding", "unit": BASE[0], "module": BASE[1], "name": "f", "ns": "v"}, "kind": "function",
           "forwarded": True, "label": 3, "arity": 2, "arg_reps": ["lifted", "int"], "refs": []}
    row.update(over); return row
def fwd_class(payloads): return actual_class(owner(*BASE), payloads)
def mutf_class(payload): return actual_class(owner(*BASE), [payload])
def fwd_jar(path, bindings, payloads="good"):
    body = canon(manifest(*BASE, bindings=bindings))
    if payloads == "good": payloads = [hashlib.sha256(body).digest()]
    elif isinstance(payloads, bytes): payloads = [payloads]
    stem = owner(*BASE)
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr(stem + ".class", actual_class(stem) if payloads is None else fwd_class(payloads))
        zf.writestr(stem + ".link.json", body)
    return path
class PyEpoch239Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pyepoch239-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name); saved = os.environ.pop("GHC_JVM_RTS_CLASSES", None); self.addCleanup(os.environ.__setitem__, "GHC_JVM_RTS_CLASSES", saved) if saved is not None else None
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
        with self.assertRaises(ValueError): comp.validate_link_manifests({stem + ".class": actual_class(stem), stem + ".link.json": canon(doc)}, "t")  # imports never carry forwarded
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
            zf.writestr(stem + ".class", actual_class(stem)); zf.writestr(stem + ".link.json", b"{}")
        with self.assertRaises(ValueError): comp.validate_installed_link_archive(ph)
        self.assertFalse(self._hit(fp, audit, ph, {BASE[1]}))  # no placeholder cache hit
    def test_mutf8_and_class_structure_refused_strict(self):
        # Regression: strict UTF-8 rejected C0 80 pairs yet admitted truncated/empty-CP classes (this/super unchecked).
        # (+) complete actual-bytecode MUTF-8 pair passes strict+hit; (-) fabricated classes refuse strict, non-strict intact.
        fp, audit, _e, _d = self._warm(); stem = owner(*BASE); body = canon(manifest(*BASE, bindings=[fwd()])); mutfjar = self.dir / "mutf.jar"
        with zipfile.ZipFile(mutfjar, "w") as zf:
            zf.writestr(stem + ".class", mutf_class(hashlib.sha256(body).digest())); zf.writestr(stem + ".link.json", body)
        self.assertEqual(comp.validate_installed_link_archive(mutfjar), {BASE[1]}); self.assertTrue(self._hit(fp, audit, mutfjar, {BASE[1]}))
        plain = canon(manifest(*BASE)); self.assertEqual(comp.validate_link_manifests({stem + ".class": actual_class(stem), stem + ".link.json": plain}, "t", require_current_schema=True), {BASE[1]})
        empty_cp = bytes.fromhex("cafebabe000000450001") + bytes(14); self.assertIsNone(comp._class_ghc_forwarders(empty_cp, stem))
        bads = {"header-only": b"\xca\xfe\xba\xbe\x00\x00\x00\x41", "truncated": actual_class(stem)[:-1], "trailing": actual_class(stem) + b"\x00", "bad-mutf8": actual_class(stem).replace(b"\x01\x00\x04a\xc0\x80b", b"\x01\x00\x04a\xffb\x00"), "not-a-class": b"class-bytes",
                "len-lies": mutf_class(b"\x00" * 32).replace(b"\x01\x00\x04a\xc0\x80b", b"\x01\x00\x03a\xc0\x80b"), "empty-cp": empty_cp, "count0": bytes.fromhex("cafebabe000000450000") + bytes(14), "this0": actual_class(stem, this_i=0), "this-utf8": actual_class(stem, this_i=1),
                "wrong-owner": actual_class(owner(*PANIC)), "super0": actual_class(stem, super_i=0), "super-self": actual_class(stem, super_i=2), "super-utf8": actual_class(stem, super_i=3),
                "hole": actual_class(stem, this_i=13, long_hole=True), "trunc-tag": actual_class(stem)[:12], "bad-attr": actual_class(stem, [b"\x00" * 32], attr_name=2), "bad-method": actual_class(stem, method_name=2)}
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
