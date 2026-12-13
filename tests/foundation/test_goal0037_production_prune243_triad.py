#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 prune243: forwarded-class manifest binding triad.

Regression: a reached forwarded module's class carries GhcForwarders =
SHA-256(whole manifest).  Pruning any row (binding or static_def) from
that manifest stale-dates the digest and the Linker refuses the result.
Positive (+): the verified pair is preserved byte-identically, closure
through the existing traversal keeps dependencies of retained rows, and
unforwarded/unreached modules still prune.  Negative (-): malformed
forwarded markers on a reached module refuse fail-closed, no output.
"""
from __future__ import annotations
import hashlib, json, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import prune_executable_metadata as prune  # noqa: E402
GOOD = b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + b"\x00" * 24

def bid(module, name):
    return {"entity": "binding", "module": module, "name": name,
            "ns": "v", "unit": "u"}

MAIN = {"entity": "binding", "module": ":Main", "name": "main",
        "ns": "v", "unit": "main"}
FWD, EXTRA, SEX = bid("ModF", "fwd"), bid("ModF", "extra"), bid("ModF", "sex")
DEP, OTHER = bid("ModD", "dep"), bid("ModD", "other")
DEAD, DEADFWD = bid("ModDead", "dead"), bid("ModDead", "deadfwd")
VALID_FWD = {"forwarded": True, "label": 0, "arity": 1, "arg_reps": ["lifted"]}

def canon(doc):
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()

def manifest(module, bindings=(), static_defs=()):
    return {"format": "ghc-jvm-link", "version": 3,
            "rts_abi": "ghc-jvm-rts-0.4-draft", "unit": "u",
            "module": module, "class": f"hs/u/{module}",
            "bindings": list(bindings), "imports": [], "statics": [],
            "constructors": [], "static_defs": list(static_defs)}

def fwd_row(overrides=None):
    row = {"id": FWD, "kind": "function", "refs": [], **VALID_FWD}
    row.update(overrides or {})
    return row

def build(path, fwd_overrides=None):
    docs = {
        ":Main": manifest(":Main", [{"id": MAIN, "kind": "call",
                                     "refs": [FWD]}]),
        "ModF": manifest("ModF", [
            fwd_row(fwd_overrides),
            {"id": EXTRA, "kind": "call", "refs": [DEP]},
            {"id": SEX, "kind": "static", "refs": []}],
            [{"id": SEX, "args": [{"static": DEP}]}]),
        "ModD": manifest("ModD", [
            {"id": DEP, "kind": "call", "refs": []},
            {"id": OTHER, "kind": "call", "refs": []}]),
        "ModDead": manifest("ModDead", [
            {"id": DEAD, "kind": "call", "refs": []},
            {"id": DEADFWD, "kind": "function", "refs": [], **VALID_FWD}]),
    }
    entry = {"declaring_module": ":Main", "entry": MAIN, "io": True,
             "schema": 1}
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr("META-INF/ghcjvm/entry.json", canon(entry))
        for module, doc in docs.items():
            zf.writestr(f"hs/u/{module}.class", GOOD)
            zf.writestr(f"hs/u/{module}.link.json", canon(doc))
    return path

def read_entry(jar, name):
    with zipfile.ZipFile(jar) as zf:
        return zf.read(name)

def manifest_of(jar, module):
    return json.loads(read_entry(jar, f"hs/u/{module}.link.json"))

class Prune243Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="prune243-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)

    def prune(self, src, dst):
        return prune.prune_program_jar(
            src, dst, validated_sha256=hashlib.sha256(
                src.read_bytes()).hexdigest())

    def test_regression_reached_forwarded_pair_preserved_whole(self):
        src = build(self.dir / "prog.jar")
        dst = self.dir / "pruned.jar"
        result = self.prune(src, dst)
        # Verified pair byte-identical: class payload and whole manifest.
        self.assertEqual(read_entry(dst, "hs/u/ModF.class"), GOOD)
        self.assertEqual(read_entry(dst, "hs/u/ModF.link.json"),
                         read_entry(src, "hs/u/ModF.link.json"))
        kept = manifest_of(dst, "ModF")
        self.assertEqual([b["id"] for b in kept["bindings"]],
                         [FWD, EXTRA, SEX])
        self.assertEqual(len(kept["static_defs"]), 1)
        # Dependencies of retained rows survive via the closure traversal;
        # unrelated rows still prune (pruning is not turned off).
        self.assertEqual([b["id"] for b in manifest_of(dst, "ModD")
                          ["bindings"]], [DEP])
        self.assertEqual(manifest_of(dst, "ModDead")["bindings"], [])
        self.assertEqual(result["original_bindings"], 8)
        self.assertEqual(result["kept_bindings"], 5)
        self.assertEqual(result["kept_static_defs"], 1)

    def test_positive_valid_forwarded_shape_variants_preserve(self):
        for label, over in {"empty-reps": {"arg_reps": [], "label": 7},
                            "int-rep": {"arg_reps": ["int64"]}}.items():
            with self.subTest(label=label):
                src = build(self.dir / f"{label}.jar", over)
                dst = self.dir / f"{label}-pruned.jar"
                self.prune(src, dst)
                self.assertEqual(
                    read_entry(dst, "hs/u/ModF.link.json"),
                    read_entry(src, "hs/u/ModF.link.json"))

    def test_negative_malformed_forwarded_refuses_no_output(self):
        bad = {"false": {"forwarded": False},
               "string": {"forwarded": "true"},
               "bool-label": {"label": True},
               "neg-label": {"label": -1},
               "zero-arity": {"arity": 0},
               "bool-arity": {"arity": True},
               "short-arity": {"arity": 1, "arg_reps": ["lifted", "int"]},
               "bad-rep": {"arg_reps": ["bogus"]},
               "nonstr-rep": {"arg_reps": [1]},
               "reps-not-list": {"arg_reps": "lifted"},
               "result-reps": {"result_reps": ["lifted"]},
               "dead-end": {"dead_end": True},
               "bytes": {"bytes": []},
               "not-function": {"kind": "call"}}
        for label, over in bad.items():
            with self.subTest(label=label):
                src = build(self.dir / f"bad-{label}.jar", over)
                dst = self.dir / f"bad-{label}-pruned.jar"
                with self.assertRaises(prune.PruneError):
                    self.prune(src, dst)
                self.assertFalse(dst.exists())

if __name__ == "__main__":
    unittest.main()
