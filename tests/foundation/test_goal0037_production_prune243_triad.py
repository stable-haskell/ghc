#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 prune243 triad. Regression: a retained forwarded class carries
GhcForwarders = SHA-256(whole manifest); pruning any row -- even unreachable,
class retained -- stale-dates it. Positive (+): retained pairs byte-identical,
closure keeps their dependencies. Negative (-): malformed forwarded markers
refuse fail-closed, reached or not. Fixture: direct deterministic pair -- a
minimal loadable JVMS class built byte-wise (constructor included, as javac
emits) whose real GhcForwarders class attribute is SHA-256(exact manifest
bytes), the Java125 proof pattern; no installed jar is probed or skipped."""
from __future__ import annotations
import hashlib, json, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import prune_executable_metadata as prune  # noqa: E402
MAIN = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
def bid(m, n, u="u"): return {"entity": "binding", "module": m, "name": n, "ns": "v", "unit": u}
FWD, PLAIN, HELPER, DEAD, BAD = bid("ModFwd", "fwd"), bid("ModFwd", "plain"), bid("ModHelp", "helper"), bid("ModDead", "dead"), bid("ModBad", "bad")
def canon(d): return json.dumps(d, sort_keys=True, separators=(",", ":")).encode()
def smanifest(module, bindings, unit="u", static_defs=()):
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": "ghc-jvm-rts-0.4-draft", "unit": unit, "module": module,
            "class": f"hs/{unit}/{module}", "bindings": bindings, "imports": [], "statics": [], "constructors": [], "static_defs": list(static_defs)}
def u2(n): return n.to_bytes(2, "big")
def class_bytes(internal, payload):
    utf8 = lambda s: b"\x01" + u2(len(s.encode())) + s.encode()  # noqa: E731
    cp = utf8(internal) + b"\x07" + u2(1) + utf8("java/lang/Object") + b"\x07" + u2(3) + utf8("<init>") \
        + utf8("()V") + utf8("Code") + utf8("GhcForwarders") + b"\x0a" + u2(4) + u2(10) + b"\x0c" + u2(5) + u2(6)
    code = b"\x2a\xb7" + u2(9) + b"\xb1"  # aload_0; invokespecial Object.<init>; return
    code_attr = u2(7) + (17).to_bytes(4, "big") + u2(1) + u2(1) + (5).to_bytes(4, "big") + code + u2(0) + u2(0)
    method = u2(1) + u2(5) + u2(6) + u2(1) + code_attr
    attr = b"" if payload is None else u2(8) + len(payload).to_bytes(4, "big") + payload
    return b"\xca\xfe\xba\xbe" + u2(0) + u2(52) + u2(11) + cp + u2(0x21) + u2(2) + u2(4) + u2(0) + u2(0) \
        + u2(1) + method + u2(0 if payload is None else 1) + attr
_SIZES = {3: 4, 4: 4, 7: 2, 8: 2, 9: 4, 10: 4, 11: 4, 12: 4, 15: 3, 16: 2, 17: 4, 18: 4, 19: 2, 20: 2}
def payloads(data):
    try:
        if len(data) < 10 or data[:4] != b"\xca\xfe\xba\xbe": return None
        p = [8]
        def u(n):
            v = int.from_bytes(data[p[0]:p[0] + n], "big"); p[0] += n; return v
        u2l, u4 = lambda: u(2), lambda: u(4)  # noqa: E731
        def attrs(collect, utf8):
            out = []
            for _ in range(u2l()):
                idx, n = u2l(), u4(); body = data[p[0]:p[0] + n]; p[0] += n
                if collect and utf8.get(idx) == b"GhcForwarders": out.append(body)
            return out
        count, utf8, i = u2l(), {}, 1
        if count == 0: return None
        while i < count:
            t = data[p[0]]; p[0] += 1
            if t == 1:
                n = u2l(); utf8[i] = data[p[0]:p[0] + n]; p[0] += n
            elif t in (5, 6): p[0] += 8; i += 1
            elif t in _SIZES: p[0] += _SIZES[t]
            else: return None
            i += 1
        p[0] += 6
        interfaces = u2l()
        p[0] += 2 * interfaces
        for _ in range(2):
            for _ in range(u2l()): p[0] += 6; attrs(False, utf8)
        return attrs(True, utf8)
    except (IndexError, ValueError): return None
def pair_entries(doc, forwarded):
    raw = canon(doc); payload = hashlib.sha256(raw).digest() if forwarded else None
    klass = class_bytes(doc["class"], payload)
    assert payloads(klass) == ([] if payload is None else [payload])
    return {doc["class"] + ".class": klass, doc["class"] + ".link.json": raw}
def build_entries(main_refs, bad_over=None):
    entries = {"META-INF/ghcjvm/entry.json": canon({"declaring_module": ":Main", "entry": MAIN, "io": True, "schema": 1})}
    fwd_row = {"id": FWD, "kind": "function", "refs": [HELPER], "forwarded": True, "label": 0, "arity": 1, "arg_reps": ["lifted"]}
    docs = [smanifest(":Main", [{"id": MAIN, "kind": "function", "refs": main_refs}], unit="main"),
            smanifest("ModFwd", [fwd_row, {"id": PLAIN, "kind": "function", "refs": []}], static_defs=[{"id": PLAIN, "args": []}]),
            smanifest("ModHelp", [{"id": HELPER, "kind": "function", "refs": []}]),
            smanifest("ModDead", [{"id": DEAD, "kind": "function", "refs": []}])]
    for doc in docs: entries.update(pair_entries(doc, doc["module"] == "ModFwd"))
    if bad_over is not None:
        bad_row = {"id": BAD, "kind": "function", "refs": [], "forwarded": True, "label": 0, "arity": 1, "arg_reps": ["lifted"], **bad_over}
        entries.update(pair_entries(smanifest("ModBad", [bad_row]), True))
    return entries
def write_jar(path, entries):
    with zipfile.ZipFile(path, "w") as zf:
        for n, r in entries.items(): zf.writestr(n, r)
    return path
def jar_map(path):
    with zipfile.ZipFile(path) as zf: return {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}
def docs_of(m): return {n: json.loads(r) for n, r in m.items() if n.endswith(".link.json")}
class Prune243Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="prune243-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
    def prune(self, src, dst): return prune.prune_program_jar(src, dst, validated_sha256=hashlib.sha256(src.read_bytes()).hexdigest())
    def build(self, name, main_refs, bad_over=None):
        return write_jar(self.dir / name, build_entries(main_refs, bad_over))
    def assert_pair_preserved(self, src, dst):
        smap, dmap = jar_map(src), jar_map(dst)
        for name in ("hs/u/ModFwd.link.json", "hs/u/ModFwd.class"):
            self.assertEqual(dmap[name], smap[name], name)
        self.assertEqual(payloads(dmap["hs/u/ModFwd.class"]), [hashlib.sha256(dmap["hs/u/ModFwd.link.json"]).digest()])
        fwd_doc = docs_of(dmap)["hs/u/ModFwd.link.json"]
        self.assertEqual([r["id"] for r in fwd_doc["bindings"]], [FWD, PLAIN])
        self.assertEqual(fwd_doc["static_defs"], [{"args": [], "id": PLAIN}])
        docs = docs_of(dmap)
        self.assertEqual([r["id"] for r in docs["hs/u/ModHelp.link.json"]["bindings"]], [HELPER])
        self.assertEqual(docs["hs/u/ModDead.link.json"]["bindings"], [])
    def test_regression_unreachable_forwarded_pair_preserved_whole(self):
        src = self.build("prog.jar", []); dst = self.dir / "pruned.jar"
        result = self.prune(src, dst); self.assert_pair_preserved(src, dst)
        self.assertLess(result["kept_bindings"], result["original_bindings"])
    def test_positive_reached_forwarded_pair_preserved_whole(self):
        src = self.build("reach.jar", [FWD]); dst = self.dir / "reach-pruned.jar"
        self.prune(src, dst); self.assert_pair_preserved(src, dst)
    def test_negative_malformed_forwarded_refuses_no_output(self):
        for label, over in {"false": {"forwarded": False}, "bad-rep": {"arg_reps": ["bogus"]}, "zero-arity": {"arity": 0}}.items():
            for reached in (False, True):
                with self.subTest(label=label, reached=reached):
                    src = self.build(f"bad-{label}-{reached}.jar", [BAD] if reached else [], over)
                    dst = self.dir / f"bad-{label}-{reached}-pruned.jar"
                    with self.assertRaises(prune.PruneError): self.prune(src, dst)
                    self.assertFalse(dst.exists())
if __name__ == "__main__": unittest.main()
