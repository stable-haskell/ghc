# SPDX-License-Identifier: Apache-2.0
"""W308 triad: boot ledger/manifest/consumer/index/bootstrap fail-closed fixes."""
from __future__ import annotations
import hashlib
import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _load(name, rel):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod

wt = _load("w308_wt", "scripts/worktree_bootstrap.py")
rf = _load("w308_rf", "scripts/refresh_boot_archive.py")
cr = _load("w308_cr", "scripts/emit_boot_consumer_record.py")
mf = _load("w308_mf", "scripts/emit_boot_archive_manifest.py")
demo = _load("w308_demo", "scripts/demo_bootlib_index.py")
led = _load("w308_led", "scripts/ghc_testsuite_ledger.py")

def _record(epoch_marker, dup=False):
    doc = {"path": "docs/X.jstg.json", "sha256": "d" * 64}
    profile = {"ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft"}
    if epoch_marker is not None:
        profile["ghc_jvm_link_schema"] = epoch_marker
    docs = [doc, dict(doc)] if dup else [doc]
    return json.dumps({"schema": 1,
        "producer": {"frontend_sha256": "a" * 64, "index_sha256": "b" * 64},
        "consumer": {"frontend_sha256": "c" * 64}, "profile": profile,
        "docs": docs,
        "validation": {"tool": "jstg2", "result": "accepted",
                       "docs_validated": len(docs)}}).encode()

def _event():
    return {"test": "t", "suite": "s", "way": "normal", "profile": "p",
        "effective_flags": ["-O0"], "profile_content_sha256": "x",
        "ghc_source_rev": "r", "artifact_bindings": {}, "outcome": "PASS",
        "evidence": [{"path": "/tmp/r.json", "sha256": "d" * 64}],
        "implementation_commit": "c", "executed_at": "e", "attempt_id": "a",
        "execution_id": "x", "execution_identity_basis": "b"}

class W308Triad(unittest.TestCase):
    def test_copy_file_symlink_target_untouched(self):  # regression +
        with tempfile.TemporaryDirectory() as td:
            td = Path(td); src = td / "src"; src.write_text("SRC")
            victim = td / "victim"; victim.write_text("VICTIM")
            dest = td / "dest"; dest.symlink_to(victim)
            with self.assertRaises(SystemExit):
                wt.copy_file(src, dest)
            self.assertEqual(victim.read_text(), "VICTIM")
            plain = td / "plain"
            wt.copy_file(src, plain)
            self.assertEqual(plain.read_text(), "SRC")

    def test_nested_nonexistent_dest_bootstraps(self):  # regression +
        with tempfile.TemporaryDirectory() as td:
            td = Path(td); donor = td / "donor"; donor.mkdir()
            for kind, rel in wt.GATE_INPUTS:
                p = donor / rel
                if kind == "file":
                    p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(b"x")
                else:
                    p.mkdir(parents=True, exist_ok=True); (p / "m").write_text("x")
            dest = td / "deep" / "deeper" / "dest"
            self.assertEqual(wt.main(["--donor", str(donor), "--dest", str(dest)]), 0)
            self.assertTrue((dest / wt.GATE_INPUTS[0][1]).is_file())

    def test_refresh_resolve_refuses_symlink_escape(self):  # regression + -
        with tempfile.TemporaryDirectory() as td:
            td = Path(td); boot = td / "boot"; boot.mkdir()
            inside = boot / "docs"; inside.mkdir(); (inside / "ok.json").write_text("{}")
            self.assertEqual(rf._resolve_index_doc(boot, "docs/ok.json"), inside / "ok.json")
            outside = td / "outside"; outside.mkdir(); (outside / "evil.json").write_text("{}")
            (boot / "link").symlink_to(outside, target_is_directory=True)
            with self.assertRaises(SystemExit):
                rf._resolve_index_doc(boot, "link/evil.json")

    def test_consumer_epoch_and_duplicate_docs_refused(self):  # regression + -
        self.assertIsNone(cr.grammar_problem(_record(None)))
        self.assertIsNone(cr.grammar_problem(_record("3")))
        self.assertIn("ghc_jvm_link_schema", cr.grammar_problem(_record("2")))
        self.assertIn("duplicate", cr.grammar_problem(_record(None, dup=True)))

    def test_manifest_duplicate_doc_path_refused(self):  # regression + -
        with tempfile.TemporaryDirectory() as td:
            idx = Path(td) / "idx.json"
            good = {"docs": [{"path": "docs/A.jstg.json", "sha256": "a" * 64}]}
            idx.write_text(json.dumps(good))
            self.assertEqual(len(mf.read_doc_rows(str(idx))), 1)
            bad = {"docs": [{"path": "docs/A.jstg.json", "sha256": "a" * 64},
                            {"path": "docs/A.jstg.json", "sha256": "b" * 64}]}
            idx.write_text(json.dumps(bad))
            with self.assertRaises(SystemExit):
                mf.read_doc_rows(str(idx))

    def test_demo_validate_absolute_and_build_duplicate_refused(self):  # - +
        with tempfile.TemporaryDirectory() as td:
            td = Path(td); raw = b"{}"; (td / "docs").mkdir()
            (td / "docs" / "X.jstg.json").write_bytes(raw)
            digest = hashlib.sha256(raw).hexdigest()
            profile = {k: "v" for k in demo.PROFILE_KEYS}
            idx = td / "bootlib.index.json"
            idx.write_text(json.dumps({"schema": 1, "profile": profile,
                "docs": [{"path": "docs/X.jstg.json", "sha256": digest}]}))
            class Args: index = str(idx)
            self.assertEqual(demo.validate(Args()), 0)
            idx.write_text(json.dumps({"schema": 1, "profile": profile,
                "docs": [{"path": str(td / "docs" / "X.jstg.json"), "sha256": digest}]}))
            self.assertEqual(demo.validate(Args()), 1)
            lst = td / "list"; doc = td / "Y.jstg.json"; doc.write_text("{}")
            lst.write_text(f"{doc}\n{doc}\n"); front = td / "front"; front.write_text("f")
            class B: pass
            b = B(); b.docs_list = str(lst); b.snapshot_dir = str(td / "snap")
            b.frontend = str(front); b.ghc_version = "9.14"; b.ghc_src = "."
            b.jstg_abi = "jstg-2.2-draft"; b.out = None; b.jstg2_home = None
            self.assertEqual(demo.build(b), 2)
            self.assertFalse((td / "snap" / "bootlib.index.json").exists())

    def test_ledger_malformed_rows_fail_closed(self):  # regression + -
        self.assertEqual(led.validate(_event())["outcome"], "PASS")
        bad = _event(); bad["evidence"] = [{"path": "", "sha256": ""}]
        with self.assertRaises(ValueError):
            led.validate(bad)
        bad2 = _event(); bad2["effective_flags"] = [{"x": 1}]
        with self.assertRaises(ValueError):
            led.validate(bad2)
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "l.json"; p.write_text(json.dumps({"schema": 2, "events": [42]}))
            with self.assertRaises(ValueError):
                led.read(p)

if __name__ == "__main__":
    unittest.main()
