#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 prune243 triad. Regression: a retained forwarded class carries GhcForwarders
= SHA-256(whole manifest); pruning any row -- even unreachable, class retained -- stale-dates
it. Positive (+): retained pairs byte-identical, closure keeps their dependencies. Negative
(-): malformed forwarded markers refuse fail-closed, reached or not. Evidence: REAL installed
pair, payload parsed byte-wise (modified-UTF8 safe) vs exact manifest SHA-256."""
from __future__ import annotations
import glob, hashlib, json, os, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts")); import prune_executable_metadata as prune  # noqa: E402
MAIN = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
VALID_FWD = {"forwarded": True, "label": 0, "arity": 1, "arg_reps": ["lifted"]}
def canon(d): return json.dumps(d, sort_keys=True, separators=(",", ":")).encode()
def key(i): return json.dumps(i, sort_keys=True, separators=(",", ":"))
def bid(m, n): return {"entity": "binding", "module": m, "name": n, "ns": "v", "unit": "u"}
def smanifest(module, bindings):
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": "ghc-jvm-rts-0.4-draft", "unit": "u", "module": module,
            "class": f"hs/u/{module}", "bindings": bindings, "imports": [], "statics": [], "constructors": [], "static_defs": []}
_SIZES = {3: 4, 4: 4, 7: 2, 8: 2, 9: 4, 10: 4, 11: 4, 12: 4, 15: 3, 16: 2, 17: 4, 18: 4, 19: 2, 20: 2}
def payloads(data):
    try:
        if len(data) < 10 or data[:4] != b"\xca\xfe\xba\xbe": return None
        p = [8]
        def u(n):
            v = int.from_bytes(data[p[0]:p[0] + n], "big"); p[0] += n; return v
        u2, u4 = lambda: u(2), lambda: u(4)
        def attrs(collect, utf8):
            out = []
            for _ in range(u2()):
                idx, n = u2(), u4(); body = data[p[0]:p[0] + n]; p[0] += n
                if collect and utf8.get(idx) == b"GhcForwarders": out.append(body)
            return out
        count, utf8, i = u2(), {}, 1
        if count == 0: return None
        while i < count:
            t = data[p[0]]; p[0] += 1
            if t == 1:
                n = u2(); utf8[i] = data[p[0]:p[0] + n]; p[0] += n
            elif t in (5, 6): p[0] += 8; i += 1
            elif t in _SIZES: p[0] += _SIZES[t]
            else: return None
            i += 1
        p[0] += 6; p[0] += 2 * u2()
        for _ in range(2):
            for _ in range(u2()): p[0] += 6; attrs(False, utf8)
        return attrs(True, utf8)
    except (IndexError, ValueError): return None
def harvested_pairs():
    cands = [Path(os.environ[e]) for e in ("GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_INSTALLED_BOOT_JAR") if os.environ.get(e)]
    cands += [Path(p) for p in sorted(glob.glob("/private/tmp/g37-source*/prefix/libexec/ghc-jvm/boot.jar"))]
    out, seen = [], set()
    for jar in cands:
        if str(jar) in seen or not jar.is_file(): continue
        seen.add(str(jar))
        with zipfile.ZipFile(jar) as zf:
            names = set(zf.namelist())
            for name in sorted(n for n in names if n.endswith(".link.json")):
                owner = name[:-len(".link.json")]
                if owner + ".class" not in names: continue
                raw = zf.read(name)
                try: doc = json.loads(raw)
                except ValueError: continue
                rows = doc.get("bindings") if isinstance(doc, dict) else None
                if not isinstance(rows, list) or not any(isinstance(b, dict) and "forwarded" in b for b in rows): continue
                klass = zf.read(owner + ".class")
                if payloads(klass) == [hashlib.sha256(raw).digest()]:
                    out.append((len(klass), jar, name, doc["module"], owner + ".class", raw, klass))
    return sorted(out, key=lambda q: q[0])
def ref_ids(doc):
    refs = {key(r) for row in doc.get("bindings", []) for r in row.get("refs", []) or []
            if isinstance(r, dict) and r.get("entity") == "binding"}
    refs |= {key(a["static"]) for d in doc.get("static_defs", []) or [] for a in d.get("args", []) or []
             if isinstance(a, dict) and isinstance(a.get("static"), dict) and a["static"].get("entity") == "binding"}
    return refs
def jar_map(path):
    with zipfile.ZipFile(path) as zf: return {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}
def docs_of(m): return {n: json.loads(r) for n, r in m.items() if n.endswith(".link.json")}
def write_jar(path, entries):
    with zipfile.ZipFile(path, "w") as zf:
        for n, r in entries.items(): zf.writestr(n, r)
    return path
class Prune243Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.pairs = harvested_pairs(); cls.real_class = cls.pairs[0][6] if cls.pairs else b""
        if not cls.pairs: raise unittest.SkipTest("no installed boot jar with a verified forwarded pair")
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="prune243-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
    def prune(self, src, dst): return prune.prune_program_jar(src, dst, validated_sha256=hashlib.sha256(src.read_bytes()).hexdigest())
    def build_real(self, path, main_refs):
        main_doc = smanifest(":Main", [{"id": MAIN, "kind": "call", "refs": main_refs}]); main_doc["unit"] = "main"
        entries = {"META-INF/ghcjvm/entry.json": canon({"declaring_module": ":Main", "entry": MAIN, "io": True, "schema": 1}), "hs/main/:Main.class": self.real_class, "hs/main/:Main.link.json": canon(main_doc)}
        entries.update(jar_map(self.pairs[0][1])); return write_jar(path, entries)
    def superset_reached(self, src):
        docs = docs_of(jar_map(src))
        by_id = {key(r["id"]): r for d in docs.values() if isinstance(d, dict)
                 for r in d.get("bindings", []) or [] if isinstance(r, dict) and isinstance(r.get("id"), dict)}
        stat = {key(x["id"]): x for d in docs.values() if isinstance(d, dict)
                for x in d.get("static_defs", []) or [] if isinstance(x, dict) and isinstance(x.get("id"), dict)}
        flush = [k for k, r in by_id.items() if r["id"].get("module") == "GHC.Internal.TopHandler"
                 and r["id"].get("name") == "flushStdHandles" and "ord" not in r["id"]]
        seen, work = set(), [key(MAIN)] + flush
        while work:
            k = work.pop()
            if k in seen or k not in by_id: continue
            seen.add(k); row = by_id[k]
            work += [key(r) for r in row.get("refs", []) or [] if isinstance(r, dict) and r.get("entity") == "binding"]
            work += [key(a["static"]) for a in stat.get(k, {}).get("args", []) or []
                     if isinstance(a, dict) and isinstance(a.get("static"), dict) and a["static"].get("entity") == "binding"]
        return seen
    def assert_pair_preserved(self, dst, pair):
        _l, _j, mname, _m, cname, raw, klass = pair; dmap = jar_map(dst)
        self.assertEqual(dmap[mname], raw); self.assertEqual(dmap[cname], klass)
        self.assertEqual(payloads(dmap[cname]), [hashlib.sha256(dmap[mname]).digest()])
        present = {key(r["id"]) for d in docs_of(dmap).values() if isinstance(d, dict) for r in d.get("bindings", []) or [] if isinstance(r, dict) and isinstance(r.get("id"), dict)}
        self.assertTrue(ref_ids(json.loads(raw)) <= present)
    def pick_unreachable(self, src):
        reached = self.superset_reached(src)
        for pair in self.pairs:
            if pair[1] == self.pairs[0][1] and not {key(r["id"]) for r in json.loads(pair[5])["bindings"]} & reached: return pair
        self.skipTest("no installed forwarded pair is entry-unreachable")
    def test_regression_unreachable_forwarded_pair_preserved_whole(self):
        src = self.build_real(self.dir / "prog.jar", []); pair = self.pick_unreachable(src)
        dst = self.dir / "pruned.jar"; result = self.prune(src, dst); self.assert_pair_preserved(dst, pair)
        self.assertLess(result["kept_bindings"], result["original_bindings"])
        smap, dmap = docs_of(jar_map(src)), docs_of(jar_map(dst))
        self.assertTrue(any(n != pair[2] and isinstance(d, dict) and isinstance(smap.get(n), dict) and len(d.get("bindings", [])) < len(smap[n].get("bindings", [])) for n, d in dmap.items()))
    def test_positive_reached_forwarded_pair_preserved_whole(self):
        fwd = next(r for r in json.loads(self.pairs[0][5])["bindings"] if "forwarded" in r)
        src = self.build_real(self.dir / "reach.jar", [fwd["id"]]); dst = self.dir / "reach-pruned.jar"
        self.prune(src, dst); self.assert_pair_preserved(dst, self.pairs[0])
    def build_synthetic(self, path, over, main_refs):
        dead = bid("ModDead", "dead"); row = {"id": dead, "kind": "function", "refs": [], **VALID_FWD}; row.update(over)
        main_doc = smanifest(":Main", [{"id": MAIN, "kind": "call", "refs": main_refs}]); main_doc["unit"] = "main"
        entries = {"META-INF/ghcjvm/entry.json": canon({"declaring_module": ":Main", "entry": MAIN, "io": True, "schema": 1})}
        for module, doc in {":Main": main_doc, "ModDead": smanifest("ModDead", [row])}.items():
            entries[f"hs/{doc['unit']}/{module}.class"] = self.real_class
            entries[f"hs/{doc['unit']}/{module}.link.json"] = canon(doc)
        return write_jar(path, entries)
    def test_negative_malformed_forwarded_refuses_no_output(self):
        dead = bid("ModDead", "dead")
        for label, over in {"false": {"forwarded": False}, "bad-rep": {"arg_reps": ["bogus"]}, "zero-arity": {"arity": 0}}.items():
            for reached in (False, True):
                with self.subTest(label=label, reached=reached):
                    src = self.build_synthetic(self.dir / f"bad-{label}-{reached}.jar", over, [dead] if reached else [])
                    dst = self.dir / f"bad-{label}-{reached}-pruned.jar"
                    with self.assertRaises(prune.PruneError): self.prune(src, dst)
                    self.assertFalse(dst.exists())
if __name__ == "__main__": unittest.main()
