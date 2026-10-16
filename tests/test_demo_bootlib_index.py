# SPDX-License-Identifier: Apache-2.0
"""Roundtrips for scripts/demo_bootlib_index.py. Pure python, no JVM.

Synthetic JSTG library documents are rendered in canonical form with the
repo's own jstg2.canonical renderer and accepted by the real `python -m
jstg2` validator during `build`; no leg is owed.
"""

import copy
import hashlib
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve()
REPO_ROOT = HERE.parent.parent
sys.path.insert(0, str(REPO_ROOT / "scripts"))
sys.path.insert(0, str(REPO_ROOT))

import demo_bootlib_index  # noqa: E402
from jstg2 import canonical  # noqa: E402

SCRIPT = REPO_ROOT / "scripts" / "demo_bootlib_index.py"
GHC_VERSION = "9.14"
GHC_SRC = "/nix/store/fake-ghc-src"
JSTG_ABI = "jstg-2.2-draft"


def lib_doc(module="Lib", unit="base"):
    """A minimal JSTG document the real validator accepts."""
    return {
        "bindings": [],
        "constructors": [],
        "externals": [],
        "format": "jstg",
        "interface": {"hash": "0" * 32, "imports": []},
        "module": {"name": module, "unit": unit},
        "opt": "-O1",
        "opt_flags": [],
        "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": GHC_VERSION},
        "profile": {
            "jstg_abi": JSTG_ABI,
            "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14",
            "word_bits": 64,
        },
        "requires": [],
        "tycons": [],
        "version": "2.2-draft",
    }


def root_main_doc():
    """A main-program document carrying the :Main.main entry binder."""
    doc = lib_doc(module="CustomMain", unit="main")
    doc["bindings"] = [
        {
            "binds": [
                {
                    "binder": {
                        "exported": True,
                        "id": {
                            "entity": "binding",
                            "module": ":Main",
                            "name": "main",
                            "ns": "v",
                            "unit": "main",
                        },
                        "reps": ["lifted"],
                    },
                    "rhs": {
                        "args": [],
                        "body": {
                            "e": "lit",
                            "lit": {"l": "number", "type": "int", "value": "0"},
                        },
                        "ccs": "dont-care",
                        "free": [],
                        "kind": "closure",
                        "update": "reentrant",
                    },
                }
            ],
            "kind": "bind",
            "rec": False,
        }
    ]
    return doc


class BootlibIndexTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="bootlib-index-"))
        self.src = self.tmp / "src"
        self.src.mkdir()
        self.snapshot = self.tmp / "snapshot"
        self.frontend = self.tmp / "frontend-tool"
        self.frontend.write_bytes(b"fake-frontend-binary")

    def tearDown(self):
        shutil.rmtree(self.tmp, ignore_errors=True)

    def write_src(self, name, doc):
        path = self.src / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(canonical.render(doc))
        return path

    def write_docs_list(self, paths):
        lst = self.tmp / "docs.txt"
        lst.write_text("".join(f"{p}\n" for p in paths), encoding="utf-8")
        return lst

    def build(self, docs_list, snapshot=None, out="default", **over):
        snap = snapshot or self.snapshot
        args = [
            "build",
            "--docs-list", str(docs_list),
            "--snapshot-dir", str(snap),
            "--ghc-version", over.get("ghc_version", GHC_VERSION),
            "--ghc-src", over.get("ghc_src", GHC_SRC),
            "--frontend", str(over.get("frontend", self.frontend)),
            "--jstg-abi", over.get("jstg_abi", JSTG_ABI),
        ]
        if out == "default":
            index = snap / "bootlib.index.json"
        elif out is not None:
            args += ["--out", str(out)]
            index = Path(out)
        else:
            index = snap / "bootlib.index.json"
        if over.get("jstg2_home") is not None:
            args += ["--jstg2-home", str(over["jstg2_home"])]
        return demo_bootlib_index.main(args), index

    def validate(self, index):
        return demo_bootlib_index.main(["validate", "--index", str(index)])

    def test_cli_shape(self):
        # Exact install contract: flags, index keys, copy layout.
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        self.assertTrue((self.snapshot / "docs" / "a.jstg.json").is_file())
        recorded = json.loads(index.read_text(encoding="utf-8"))
        self.assertEqual(set(recorded), {"schema", "profile", "docs"})
        self.assertEqual(recorded["schema"], 1)
        self.assertEqual(
            set(recorded["profile"]),
            {"ghc_version", "ghc_src", "frontend", "frontend_sha256", "jstg_abi"},
        )
        self.assertEqual(recorded["profile"]["ghc_version"], GHC_VERSION)
        self.assertEqual(recorded["profile"]["jstg_abi"], JSTG_ABI)
        self.assertEqual(
            recorded["profile"]["frontend_sha256"],
            hashlib.sha256(self.frontend.read_bytes()).hexdigest(),
        )
        self.assertEqual(
            [(d["path"], d["sha256"]) for d in recorded["docs"]],
            [
                (
                    "docs/a.jstg.json",
                    hashlib.sha256(
                        (self.snapshot / "docs" / "a.jstg.json").read_bytes()
                    ).hexdigest(),
                )
            ],
        )
        self.assertEqual(
            set(recorded["docs"][0]), {"path", "sha256"}
        )
        # --jstg2-home is accepted and used as the validator cwd.
        rc, _ = self.build(
            self.write_docs_list([a]),
            snapshot=self.tmp / "snap2",
            jstg2_home=REPO_ROOT,
        )
        self.assertEqual(rc, 0)

    def test_build_validate_roundtrip(self):
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        b = self.write_src("b.jstg.json", lib_doc("LibB", "base"))
        rc, index = self.build(self.write_docs_list([a, b]))
        self.assertEqual(rc, 0)
        self.assertEqual(self.validate(index), 0)

    def test_explicit_out_honored(self):
        a = self.write_src("a.jstg.json", lib_doc())
        elsewhere = self.tmp / "elsewhere" / "custom.index.json"
        rc, index = self.build(self.write_docs_list([a]), out=elsewhere)
        self.assertEqual(rc, 0)
        self.assertEqual(index, elsewhere)
        self.assertTrue(elsewhere.is_file())
        self.assertEqual(self.validate(index), 0)

    def test_tampered_doc_invalid(self):
        a = self.write_src("a.jstg.json", lib_doc())
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        self.assertEqual(self.validate(index), 0)
        installed = self.snapshot / "docs" / "a.jstg.json"
        with installed.open("r+b") as handle:
            handle.seek(-2, 2)
            handle.write(b"7f")
        self.assertEqual(self.validate(index), 1)

    def test_main_module_refused(self):
        a = self.write_src("main.jstg.json", lib_doc("Main", "main"))
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 2)
        self.assertFalse(index.exists())

    def test_root_main_binder_refused(self):
        a = self.write_src("prog.jstg.json", root_main_doc())
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 2)
        self.assertFalse(index.exists())

    def test_empty_list_refused(self):
        rc, index = self.build(self.write_docs_list([]))
        self.assertEqual(rc, 2)
        self.assertFalse(index.exists())

    def test_missing_doc(self):
        ghost = self.src / "ghost.jstg.json"
        rc, index = self.build(self.write_docs_list([ghost]))
        self.assertEqual(rc, 2)
        a = self.write_src("a.jstg.json", lib_doc())
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        (self.snapshot / "docs" / "a.jstg.json").unlink()
        self.assertEqual(self.validate(index), 1)

    def test_relocatability(self):
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        moved = self.tmp / "prefix"
        shutil.copytree(self.snapshot, moved)
        self.assertEqual(self.validate(moved / "bootlib.index.json"), 0)

    def test_validator_failure_refused(self):
        # Valid value but non-canonical bytes: only the real validator
        # catches this (V1.1); a sha256-only check would not run at all.
        pretty = self.src / "pretty.jstg.json"
        pretty.write_text(
            json.dumps(lib_doc(), indent=1, sort_keys=True), encoding="utf-8"
        )
        rc, index = self.build(self.write_docs_list([pretty]))
        self.assertEqual(rc, 2)
        self.assertFalse(index.exists())
        # Structurally invalid JSTG is refused as well.
        broken = copy.deepcopy(lib_doc())
        del broken["version"]
        bad = self.src / "bad.jstg.json"
        bad.write_bytes(canonical.render(broken))
        rc, _ = self.build(self.write_docs_list([bad]))
        self.assertEqual(rc, 2)

    def test_profile_pin_mismatch_refused(self):
        # Compatibility binding: every doc must match the pinned ABI
        # and GHC version, not just pass the validator.
        a = self.write_src("a.jstg.json", lib_doc())
        rc, index = self.build(
            self.write_docs_list([a]), jstg_abi="jstg-2.0-draft"
        )
        self.assertEqual(rc, 2)
        self.assertFalse(index.exists())
        rc, index = self.build(self.write_docs_list([a]), ghc_version="9.12")
        self.assertEqual(rc, 2)
        self.assertFalse(index.exists())
        # A refused build leaves no installed copies behind either.
        self.assertFalse((self.snapshot / "docs" / "a.jstg.json").exists())
        # A doc whose own header disagrees is refused too.
        other = lib_doc()
        other["producer"]["ghc"] = "9.12"
        b = self.write_src("b.jstg.json", other)
        rc, _ = self.build(self.write_docs_list([b]))
        self.assertEqual(rc, 2)

    def test_validate_without_traceback(self):
        # Corrupt indexes report INVALID with rc 1, never a traceback.
        for name, body in [
            ("missing.json", None),
            ("notjson.index.json", b"{nope"),
            ("badshape.index.json", b"[]"),
            ("noschema.index.json", json.dumps({"docs": []}).encode()),
            ("empty.index.json", json.dumps(
                {"schema": 1, "profile": {k: "x" for k in (
                    "ghc_version", "ghc_src", "frontend",
                    "frontend_sha256", "jstg_abi")}, "docs": []}).encode()),
        ]:
            path = self.tmp / name
            if body is not None:
                path.write_bytes(body)
            proc = subprocess.run(
                [sys.executable, str(SCRIPT), "validate", "--index", str(path)],
                cwd=REPO_ROOT,
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                text=True,
            )
            self.assertEqual(proc.returncode, 1, (name, proc.stdout))
            self.assertNotIn("Traceback", proc.stdout, name)


if __name__ == "__main__":
    unittest.main(verbosity=2)
