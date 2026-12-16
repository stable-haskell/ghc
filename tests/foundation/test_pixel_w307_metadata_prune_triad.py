#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 307 metadata-prune triad: Python canonical-JSON fail-closed parity
with the Haskell LinkMetadata/MetadataPruneCompact parsers (depth cap 128,
no lone surrogates). Regression: a lone-surrogate escape crashed with
UnicodeEncodeError, depth-100k nesting crashed with RecursionError, and
depth-200 nesting was accepted although both Haskell parsers and the RTS
Json cap refuse beyond 128. Positive (+): ordinary pruning plus a
static->static->addr chain keeps every needed binding, and a manifest at
exactly depth 128 still parses. Negative (-): surrogate, depth-129 and
depth-100k manifests refuse with PruneError and write no output."""
from __future__ import annotations
import hashlib, json, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import prune_executable_metadata as prune  # noqa: E402

def bid(m, n, u="main"):
    return {"entity": "binding", "module": m, "name": n, "ns": "v", "unit": u}
def cid(m, n, u="main"):
    return {"entity": "constructor", "module": m, "name": n, "ns": "d", "unit": u}
MAIN, PAIR = bid(":Main", "main"), cid("Lib", "Pair")
def canon(o):
    return json.dumps(o, sort_keys=True, separators=(",", ":")).encode()
def man(module, bindings, constructors=(), static_defs=(), extra=None):
    doc = {"format": "ghc-jvm-link", "version": 3, "rts_abi": "ghc-jvm-rts-0.4-draft",
           "unit": "main", "module": module, "class": f"hs/main/{module}",
           "bindings": bindings, "imports": [], "statics": [],
           "constructors": list(constructors), "static_defs": list(static_defs)}
    doc.update(extra or {})
    return doc
def nest(n):
    v = 0
    for _ in range(n):
        v = [v]
    return v
def entries(lib_extra=None, lib_raw=None, dead_raw=None):
    addr = {"id": bid("Other", "addrB"), "kind": "addr", "bytes": "00"}
    lib = man("Lib", [{"id": bid("Lib", "stat"), "kind": "static", "refs": []},
                      {"id": bid("Lib", "top"), "kind": "static", "refs": []}],
              constructors=[{"id": PAIR, "tag": 0, "field_reps": ["lifted"]}],
              static_defs=[{"id": bid("Lib", "stat"), "con": PAIR,
                            "args": [{"kind": "static", "static": bid("Lib", "top")}]},
                           {"id": bid("Lib", "top"), "con": PAIR,
                            "args": [{"kind": "addr", "static": bid("Other", "addrB")}]}],
              extra=lib_extra)
    docs = {":Main": man(":Main", [{"id": MAIN, "kind": "function", "refs": [bid("Lib", "stat")]}]),
            "Lib": lib,
            "Other": man("Other", [addr, {"id": bid("Other", "dead"), "kind": "function", "refs": []}])}
    out = {"META-INF/ghcjvm/entry.json": canon(
        {"declaring_module": ":Main", "entry": MAIN, "io": True, "schema": 1})}
    for mod, doc in docs.items():
        raw = lib_raw if (mod == "Lib" and lib_raw is not None) else canon(doc)
        if mod == "Other" and dead_raw is not None:
            raw = dead_raw
        out[f"hs/main/{mod}.link.json"] = raw
    return out
def write_jar(path, ents):
    with zipfile.ZipFile(path, "w") as zf:
        for n, r in ents.items():
            zf.writestr(n, r)
    return path
def jar_docs(path):
    with zipfile.ZipFile(path) as zf:
        return {n: json.loads(zf.read(n)) for n in zf.namelist() if n.endswith(".link.json")}

class W307MetadataPruneTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="w307-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
    def prune(self, src, dst):
        return prune.prune_program_jar(src, dst, validated_sha256=hashlib.sha256(src.read_bytes()).hexdigest())
    def build(self, name, **kw):
        return write_jar(self.dir / name, entries(**kw))
    def test_regression_surrogate_and_deep_nesting_refuse_pruneerror(self):
        huge_raw = (b'{"x":' + b"[" * 100000 + b"]" * 100000 + b"}")
        surrogate_other = canon(man("Other", [])).replace(b'"Other"', b'"O\\ud800ther"')
        for label, kw in {"surrogate": {"dead_raw": surrogate_other},
                          "depth129": {"lib_extra": {"x": nest(128)}},
                          "depth100k": {"lib_raw": huge_raw}}.items():
            with self.subTest(label=label):
                src = self.build(f"{label}.jar", **kw); dst = self.dir / f"{label}-out.jar"
                with self.assertRaises(prune.PruneError):
                    self.prune(src, dst)
                self.assertFalse(dst.exists())
    def test_positive_static_addr_chain_kept_dead_dropped(self):
        src = self.build("ok.jar", lib_extra={"x": nest(127)})  # depth exactly 128
        dst = self.dir / "ok-out.jar"
        result = self.prune(src, dst)
        docs = jar_docs(dst)
        other = [b["id"]["name"] for b in docs["hs/main/Other.link.json"]["bindings"]]
        self.assertEqual(other, ["addrB"])
        self.assertEqual(result["kept_bindings"], 4)
    def test_positive_parse_depth_boundary_direct(self):
        ok = prune._parse_canonical(canon(nest(128)), "t")
        self.assertEqual(ok, nest(128))
        with self.assertRaises(prune.PruneError):
            prune._parse_canonical(canon(nest(129)), "t")
        with self.assertRaises(prune.PruneError):
            prune._parse_canonical(b'"\\ud800"', "t")
if __name__ == "__main__":
    unittest.main()
