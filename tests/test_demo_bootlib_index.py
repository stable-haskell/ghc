# SPDX-License-Identifier: Apache-2.0
"""Roundtrips for scripts/demo_bootlib_index.py. Pure python, no JVM.

Synthetic JSTG library documents are rendered in canonical form with the
repo's own jstg2.canonical renderer and accepted by the real `python -m
jstg2` validator during `build`; no leg is owed. Receipt and reuse
legs use tiny synthetic doc sets plus installation-shaped validator
copies; most craft evidence with the tool's own pure-python helpers
for speed, and none fake store membership.
"""

import contextlib
import copy
import hashlib
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from importlib import metadata as stdlib_metadata
from pathlib import Path
from unittest import mock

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


class _BootlibCase(unittest.TestCase):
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

    def reuse(self, index, receipt, validator_home=None, frontend="default"):
        args = [
            "reuse",
            "--index", str(index),
            "--receipt", str(receipt),
        ]
        if frontend == "default":
            frontend = self.frontend
        if frontend is not None:
            args += ["--frontend", str(frontend)]
        if validator_home is not None:
            args += ["--validator-home", str(validator_home)]
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            rc = demo_bootlib_index.main(args)
        return rc, buf.getvalue().strip()

    def validator_home_copy(self, dest=None):
        home = dest or (self.tmp / "vhome")
        (home / "jstg2").mkdir(parents=True, exist_ok=True)
        (home / "schemas").mkdir(parents=True, exist_ok=True)
        for module in demo_bootlib_index.VALIDATOR_MODULES:
            shutil.copyfile(REPO_ROOT / "jstg2" / module, home / "jstg2" / module)
        shutil.copyfile(
            REPO_ROOT / "schemas" / "jstg-v2.schema.json",
            home / "schemas" / "jstg-v2.schema.json",
        )
        return home

    def stub_snapshot(self, docs, dest=None):
        """Index + docs bytes as build would lay them out (no validator)."""
        snap = dest or self.snapshot
        docs_dir = snap / "docs"
        docs_dir.mkdir(parents=True, exist_ok=True)
        rows = []
        for name, doc in docs.items():
            path = docs_dir / name
            path.write_bytes(canonical.render(doc))
            rows.append(
                {
                    "path": f"docs/{name}",
                    "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                }
            )
        profile = {
            "ghc_version": GHC_VERSION,
            "ghc_src": GHC_SRC,
            "frontend": str(self.frontend),
            "frontend_sha256": hashlib.sha256(
                self.frontend.read_bytes()
            ).hexdigest(),
            "jstg_abi": JSTG_ABI,
        }
        index = {"schema": 1, "profile": profile, "docs": rows}
        index_path = snap / "bootlib.index.json"
        index_path.write_text(
            json.dumps(index, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
        return snap, index_path, profile, rows

    def craft_receipt(self, index_path, profile, rows, home):
        """Mint a receipt via the tool's own collector (no gate stubbed)."""
        receipt, reason = demo_bootlib_index._collect_build_receipt(
            index_path=index_path,
            profile=profile,
            rows=rows,
            validator_home=home,
        )
        self.assertEqual(reason, "")
        self.assertIsNotNone(receipt)
        return receipt

    def write_receipt(self, receipt, path=None):
        dest = path or (self.tmp / "receipt.json")
        dest.write_text(
            json.dumps(receipt, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
        return dest


class BootlibIndexTest(_BootlibCase):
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


class ReceiptReuseTest(_BootlibCase):
    def test_receipt_written_on_success_with_exact_bindings(self):
        # End to end with the REAL validator on one doc, nothing stubbed:
        # the workspace validator is content-hashed (never store-gated)
        # while the pinned interpreter + closure are really under /nix.
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        receipt_path = self.snapshot / "validation-receipt.json"
        self.assertTrue(receipt_path.is_file())
        self.assertEqual(list(self.snapshot.glob("*.tmp")), [])
        receipt = json.loads(receipt_path.read_text(encoding="utf-8"))
        recorded = json.loads(index.read_text(encoding="utf-8"))
        self.assertEqual(receipt["schema"], 1)
        for key in demo_bootlib_index.RECEIPT_KEYS:
            self.assertIn(key, receipt)
        self.assertEqual(
            receipt["index_sha256"],
            hashlib.sha256(index.read_bytes()).hexdigest(),
        )
        self.assertEqual(receipt["docs"], recorded["docs"])
        self.assertEqual(len(receipt["docs"]), 1)
        self.assertEqual(receipt["profile"], recorded["profile"])
        self.assertEqual(
            receipt["frontend"],
            {
                "path": recorded["profile"]["frontend"],
                "sha256": recorded["profile"]["frontend_sha256"],
            },
        )
        expected_files = {
            f"jstg2/{module}": hashlib.sha256(
                (REPO_ROOT / "jstg2" / module).read_bytes()
            ).hexdigest()
            for module in demo_bootlib_index.VALIDATOR_MODULES
        }
        expected_files["schemas/jstg-v2.schema.json"] = hashlib.sha256(
            (REPO_ROOT / "schemas" / "jstg-v2.schema.json").read_bytes()
        ).hexdigest()
        self.assertEqual(set(receipt["validator"]), {"files"})
        self.assertEqual(receipt["validator"]["files"], expected_files)
        for rel in receipt["validator"]["files"]:
            self.assertFalse(Path(rel).is_absolute(), rel)
        self.assertEqual(
            receipt["interpreter"]["executable"],
            os.path.realpath(os.path.abspath(sys.executable)),
        )
        self.assertEqual(receipt["interpreter"]["version"], sys.version)
        binding = receipt["jsonschema"]
        self.assertEqual(
            set(binding), {"version", "module", "closure", "uninstalled"}
        )
        self.assertEqual(binding["version"], stdlib_metadata.version("jsonschema"))
        import jsonschema

        self.assertEqual(
            binding["module"],
            os.path.realpath(os.path.abspath(jsonschema.__file__)),
        )
        canon = demo_bootlib_index._canonical_dist_name
        closure_names = {canon(dep["name"]) for dep in binding["closure"]}
        # Direct unconditional deps plus the transitive ';'-gated dep:
        # referencing requires typing-extensions with a marker, and
        # the closure follows ALL requires entries including ';' ones.
        for want in (
            "attrs",
            "jsonschema-specifications",
            "referencing",
            "rpds-py",
            "typing-extensions",
        ):
            self.assertIn(canon(want), closure_names, want)
        # Closure entries are sorted by canonical name and fully bound.
        keys = [
            (canon(dep["name"]), dep["name"], dep["version"], dep["origin"])
            for dep in binding["closure"]
        ]
        self.assertEqual(keys, sorted(keys))
        for dep in binding["closure"]:
            self.assertEqual(set(dep), {"name", "version", "origin"})
            self.assertEqual(
                dep["version"], stdlib_metadata.version(dep["name"])
            )
            self.assertTrue(Path(dep["origin"]).is_file())
            self.assertTrue(dep["origin"].startswith("/nix/store/"))
        # Required-but-uninstalled names are recorded canonically and
        # sorted, so a presence flip mismatches. The format extras are
        # not installed in this closure.
        self.assertEqual(
            binding["uninstalled"], sorted(binding["uninstalled"])
        )
        for absent in ("fqdn", "idna", "uri-template"):
            self.assertIn(canon(absent), binding["uninstalled"], absent)
        self.assertNotIn("jsonschema", binding["uninstalled"])
        for installed in closure_names:
            self.assertNotIn(installed, binding["uninstalled"])
        # The minted receipt reuses fresh, via the default validator home.
        rc, line = self.reuse(index, receipt_path)
        self.assertEqual(rc, 0)
        self.assertEqual(line, "receipt: FRESH (1 docs)")

    def test_tampered_doc_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))
        installed = self.snapshot / "docs" / "a.jstg.json"
        with installed.open("r+b") as handle:
            handle.seek(-2, 2)
            handle.write(b"7f")
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (docs:", line)

    def test_reordered_docs_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {
                "a.jstg.json": lib_doc("LibA", "base"),
                "b.jstg.json": lib_doc("LibB", "base"),
            }
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        receipt["docs"] = list(reversed(receipt["docs"]))
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (docs:", line)

    def test_changed_profile_pin_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        receipt["profile"]["ghc_version"] = "9.12"
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (profile:", line)

    def test_changed_validator_byte_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        rc, _ = self.reuse(index, receipt, home)
        self.assertEqual(rc, 0)
        target = home / "jstg2" / "validate.py"
        data = bytearray(target.read_bytes())
        data[0] ^= 0x01
        target.write_bytes(bytes(data))
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (validator:", line)

    def test_validator_key_set_exact_fresh(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))

    def test_validator_empty_key_set_stale_despite_mutation(self):
        # The recorded subset alone must never decide: an emptied key
        # set plus a mutated validator still refuses.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        live = self.craft_receipt(index, profile, rows, home)
        receipt = self.write_receipt(live)
        rc, _ = self.reuse(index, receipt, home)
        self.assertEqual(rc, 0)
        live["validator"]["files"] = {}
        receipt = self.write_receipt(live)
        target = home / "jstg2" / "validate.py"
        data = bytearray(target.read_bytes())
        data[0] ^= 0x01
        target.write_bytes(bytes(data))
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (validator:", line)

    def test_validator_missing_key_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        live = self.craft_receipt(index, profile, rows, home)
        live["validator"]["files"].pop("schemas/jstg-v2.schema.json")
        receipt = self.write_receipt(live)
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (validator:", line)

    def test_validator_extra_key_stale(self):
        # Extra keys (including path escapes) never validate.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        live = self.craft_receipt(index, profile, rows, home)
        live["validator"]["files"]["../escape.py"] = "0" * 64
        receipt = self.write_receipt(live)
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (validator:", line)

    def test_changed_interpreter_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        receipt["interpreter"]["version"] += "-tampered"
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (interpreter:", line)

    def test_changed_jsonschema_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        receipt["jsonschema"]["version"] = "0.0.0"
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (jsonschema:", line)

    def test_installation_shaped_validator_home_relocatable(self):
        # An installation-shaped validator tree (copies under tmp, no
        # store membership anywhere near it) mints a receipt by content
        # hash; moving the tree keeps reuse FRESH, flipping one byte
        # makes it STALE. Nothing stubbed.
        home = self.validator_home_copy()
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        rc, index = self.build(self.write_docs_list([a]), jstg2_home=home)
        self.assertEqual(rc, 0)
        receipt_path = self.snapshot / "validation-receipt.json"
        self.assertTrue(receipt_path.is_file())
        self.assertEqual(self.validate(index), 0)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))
        moved = self.tmp / "relocated-home"
        shutil.move(str(home), str(moved))
        rc, line = self.reuse(index, receipt_path, moved)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))
        target = moved / "jstg2" / "header.py"
        data = bytearray(target.read_bytes())
        data[0] ^= 0x01
        target.write_bytes(bytes(data))
        rc, line = self.reuse(index, receipt_path, moved)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (validator:", line)

    def test_non_store_closure_origin_refused(self):
        # The closure rule is real: with the REAL pinned interpreter,
        # a crafted non-store dist origin refuses the receipt (naming
        # it) while the index itself is still built and valid.
        outside = self.tmp / "outside-store" / "rpds" / "__init__.py"
        outside.parent.mkdir(parents=True, exist_ok=True)
        outside.write_text("# crafted non-store origin\n", encoding="utf-8")
        real_origin = demo_bootlib_index._dist_module_origin

        def crafted_origin(dist, name):
            if name == "rpds-py":
                return os.path.realpath(os.path.abspath(outside))
            return real_origin(dist, name)

        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        with mock.patch.object(
            demo_bootlib_index, "_dist_module_origin", crafted_origin
        ):
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        self.assertIn("receipt refused", err.getvalue())
        self.assertIn("not under /nix/store", err.getvalue())
        self.assertIn(str(outside.parent), err.getvalue())
        self.assertFalse((self.snapshot / "validation-receipt.json").exists())
        self.assertEqual(self.validate(index), 0)

    def test_refused_rebuild_preserves_receipt_and_index(self):
        # A failed rebuild preserves the previous successful receipt
        # (and index) byte-identical, and leaves no tmp files behind.
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        receipt_path = self.snapshot / "validation-receipt.json"
        self.assertTrue(receipt_path.is_file())
        before_receipt = receipt_path.read_bytes()
        before_index = index.read_bytes()
        outside = self.tmp / "outside-store" / "attrs" / "__init__.py"
        outside.parent.mkdir(parents=True, exist_ok=True)
        outside.write_text("# crafted non-store origin\n", encoding="utf-8")
        real_origin = demo_bootlib_index._dist_module_origin

        def crafted_origin(dist, name):
            if name == "attrs":
                return os.path.realpath(os.path.abspath(outside))
            return real_origin(dist, name)

        installed = self.snapshot / "docs" / "a.jstg.json"
        with mock.patch.object(
            demo_bootlib_index, "_dist_module_origin", crafted_origin
        ):
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc, index2 = self.build(
                    self.write_docs_list([installed])
                )
        self.assertEqual(rc, 0)
        self.assertEqual(index2, index)
        self.assertIn("receipt refused", err.getvalue())
        self.assertEqual(receipt_path.read_bytes(), before_receipt)
        self.assertEqual(index.read_bytes(), before_index)
        self.assertEqual(list(self.snapshot.glob("*.tmp")), [])
        self.assertEqual(self.validate(index), 0)

    def test_unknown_schema_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        receipt["schema"] = 99
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (receipt:", line)

    def test_missing_key_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        del receipt["jsonschema"]
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (receipt: missing key: jsonschema)", line)

    def test_missing_doc_file_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        (self.snapshot / "docs" / "a.jstg.json").unlink()
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (docs:", line)

    def test_index_sha_drift_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        with index.open("ab") as handle:
            handle.write(b"\n")
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (index:", line)

    def test_build_mutation_refused(self):
        # Unit leg: the ordered-compare helper itself.
        equal = demo_bootlib_index._fingerprints_equal
        self.assertTrue(equal([], []))
        self.assertTrue(equal(["a", "b"], ["a", "b"]))
        self.assertFalse(equal(["a"], ["b"]))
        self.assertFalse(equal(["a", "b"], ["a"]))
        self.assertFalse(equal(["a"], ["a", "b"]))
        # E2E leg (orchestrated trigger, genuine on-disk mutation): a
        # wrapper around the real validator swaps the installed bytes
        # for a different valid doc AFTER validation passes, so the
        # load fingerprint and the final re-hash genuinely disagree.
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        other = canonical.render(lib_doc("LibB", "base"))
        real_validator = demo_bootlib_index._run_jstg_validator

        def mutating_validator(doc, jstg2_home):
            ok, report = real_validator(doc, jstg2_home)
            if ok:
                Path(doc).write_bytes(other)
            return ok, report

        with mock.patch.object(
            demo_bootlib_index, "_run_jstg_validator", mutating_validator
        ):
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 2)
        self.assertIn("mutated during validation", err.getvalue())
        self.assertFalse(index.exists())
        self.assertFalse((self.snapshot / "validation-receipt.json").exists())
        self.assertEqual(list((self.snapshot / "docs").iterdir()), [])

    def test_frontend_bytes_mismatch_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        rc, line = self.reuse(index, receipt, home)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))
        other = self.tmp / "other-frontend"
        other.write_bytes(b"different-frontend-bytes")
        rc, line = self.reuse(index, receipt, home, frontend=other)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (frontend:", line)

    def test_frontend_relocated_same_bytes_fresh(self):
        # Installs relocate: the path may differ, the bytes must match.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        relocated = self.tmp / "relocated" / "frontend-tool"
        relocated.parent.mkdir(parents=True, exist_ok=True)
        relocated.write_bytes(self.frontend.read_bytes())
        self.assertNotEqual(
            os.path.realpath(relocated), os.path.realpath(self.frontend)
        )
        rc, line = self.reuse(index, receipt, home, frontend=relocated)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))

    def test_frontend_missing_file_stale(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        ghost = self.tmp / "no-such-frontend"
        self.assertFalse(ghost.exists())
        rc, line = self.reuse(index, receipt, home, frontend=ghost)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (frontend:", line)

    def test_frontend_receipt_path_never_read(self):
        # The receipt's recorded path is a historical checkout path
        # post-install: delete it, reuse with a same-bytes copy
        # elsewhere, and the verdict must stay FRESH.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        live = self.craft_receipt(index, profile, rows, home)
        recorded = live["frontend"]["path"]
        receipt = self.write_receipt(live)
        copy = self.tmp / "copy-frontend"
        copy.write_bytes(self.frontend.read_bytes())
        self.frontend.unlink()
        self.assertFalse(Path(recorded).exists())
        rc, line = self.reuse(index, receipt, home, frontend=copy)
        self.assertEqual((rc, line), (0, "receipt: FRESH (1 docs)"))

    def test_frontend_arg_required(self):
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        with self.assertRaises(SystemExit) as raised:
            demo_bootlib_index.main(
                ["reuse", "--index", str(index), "--receipt", str(receipt)]
            )
        self.assertNotEqual(raised.exception.code, 0)

    def test_closure_transitive_version_flip_stale(self):
        # Craft receipt/candidates only; never reinstall distributions.
        # typing-extensions is reachable only transitively (jsonschema
        # -> referencing -> typing-extensions), so flipping its bound
        # version proves the full closure (not direct-only) is bound.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        rc, _ = self.reuse(index, receipt, home)
        self.assertEqual(rc, 0)
        real, reason = demo_bootlib_index._gather_jsonschema_binding()
        self.assertEqual(reason, "")
        self.assertIsNotNone(real)
        canon = demo_bootlib_index._canonical_dist_name
        hits = [
            i
            for i, dep in enumerate(real["closure"])
            if canon(dep["name"]) == "typing-extensions"
        ]
        self.assertTrue(hits, "typing-extensions not in closure")
        mutated = copy.deepcopy(real)
        mutated["closure"][hits[0]]["version"] = "0.0.0-test"
        with mock.patch.object(
            demo_bootlib_index,
            "_gather_jsonschema_binding",
            return_value=(mutated, ""),
        ):
            rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (jsonschema:", line)

    def test_closure_semicolon_origin_flip_stale(self):
        # referencing requires typing-extensions with a ';' marker;
        # the closure follows ALL requires entries including ';' ones,
        # so flipping its bound origin must go stale.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        real, reason = demo_bootlib_index._gather_jsonschema_binding()
        self.assertEqual(reason, "")
        canon = demo_bootlib_index._canonical_dist_name
        hits = [
            i
            for i, dep in enumerate(real["closure"])
            if canon(dep["name"]) == "typing-extensions"
        ]
        self.assertTrue(hits, "typing-extensions not in closure")
        mutated = copy.deepcopy(real)
        mutated["closure"][hits[0]]["origin"] += "-tampered"
        with mock.patch.object(
            demo_bootlib_index,
            "_gather_jsonschema_binding",
            return_value=(mutated, ""),
        ):
            rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (jsonschema:", line)

    def test_closure_absent_then_present_stale(self):
        # fqdn is required (format extra) but uninstalled; simulating
        # its installation (leaving `uninstalled`, entering `closure`)
        # must go stale. Crafted candidates only, no reinstalls.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.write_receipt(self.craft_receipt(index, profile, rows, home))
        real, reason = demo_bootlib_index._gather_jsonschema_binding()
        self.assertEqual(reason, "")
        self.assertIn("fqdn", real["uninstalled"])
        mutated = copy.deepcopy(real)
        mutated["uninstalled"] = [
            name for name in mutated["uninstalled"] if name != "fqdn"
        ]
        mutated["closure"] = sorted(
            mutated["closure"]
            + [
                {
                    "name": "fqdn",
                    "version": "1.0-test",
                    "origin": "/nix/store/fake-fqdn/__init__.py",
                }
            ],
            key=lambda item: (
                demo_bootlib_index._canonical_dist_name(item["name"]),
                item["name"],
                item["version"],
                item["origin"],
            ),
        )
        with mock.patch.object(
            demo_bootlib_index,
            "_gather_jsonschema_binding",
            return_value=(mutated, ""),
        ):
            rc, line = self.reuse(index, receipt, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (jsonschema:", line)

    def test_closure_cap_fail_closed(self):
        # Past the visit cap the binding is unknowable, never truncated.
        real, reason = demo_bootlib_index._gather_jsonschema_binding()
        self.assertEqual(reason, "")
        self.assertIsNotNone(real)
        self.assertGreater(len(real["closure"]) + len(real["uninstalled"]), 2)
        with mock.patch.object(demo_bootlib_index, "_CLOSURE_CAP", 2):
            capped, cap_reason = demo_bootlib_index._gather_jsonschema_binding()
        self.assertIsNone(capped)
        self.assertIn("cap", cap_reason)

    def test_old_shape_receipt_stale(self):
        # Old-shape bindings (requires, no closure/uninstalled) fail
        # closed as stale, never crash.
        home = self.validator_home_copy()
        _, index, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc()}
        )
        receipt = self.craft_receipt(index, profile, rows, home)
        binding = receipt["jsonschema"]
        receipt["jsonschema"] = {
            "version": binding["version"],
            "module": binding["module"],
            "requires": binding["closure"],
        }
        receipt_path = self.write_receipt(receipt)
        rc, line = self.reuse(index, receipt_path, home)
        self.assertEqual(rc, 1)
        self.assertIn("STALE (", line)
        self.assertNotIn("Traceback", line)

    def test_identity_bundles_equal_unit(self):
        # Deterministic unit coverage of the before/after compare path.
        # Proves the comparator detects every delta class on crafted
        # bundles; it does NOT prove build captures at the right times
        # (timing is by code inspection) nor that the filesystem cannot
        # change undetectably between the two captures.
        home = self.validator_home_copy()
        before, reason = demo_bootlib_index._capture_identity_bundle(home)
        self.assertEqual(reason, "")
        self.assertIsNotNone(before)
        equal, detail = demo_bootlib_index._identity_bundles_equal(
            copy.deepcopy(before), copy.deepcopy(before)
        )
        self.assertTrue(equal)
        self.assertEqual(detail, "")
        first_rel = sorted(before["validator_files"])[0]
        mutated = copy.deepcopy(before)
        mutated["validator_files"][first_rel] = "0" * 64
        equal, detail = demo_bootlib_index._identity_bundles_equal(
            before, mutated
        )
        self.assertFalse(equal)
        self.assertIn("validator files", detail)
        mutated = copy.deepcopy(before)
        mutated["interpreter"]["version"] += "-tampered"
        equal, detail = demo_bootlib_index._identity_bundles_equal(
            before, mutated
        )
        self.assertFalse(equal)
        self.assertIn("interpreter", detail)
        mutated = copy.deepcopy(before)
        mutated["jsonschema"]["version"] = "0.0.0-test"
        equal, detail = demo_bootlib_index._identity_bundles_equal(
            before, mutated
        )
        self.assertFalse(equal)
        self.assertIn("jsonschema closure", detail)
        mutated = copy.deepcopy(before)
        mutated["jsonschema"]["closure"][0]["version"] += "-tampered"
        equal, detail = demo_bootlib_index._identity_bundles_equal(
            before, mutated
        )
        self.assertFalse(equal)
        self.assertIn("jsonschema closure", detail)
        mutated = copy.deepcopy(before)
        mutated["jsonschema"]["uninstalled"].append("zzz-fake-absent")
        equal, detail = demo_bootlib_index._identity_bundles_equal(
            before, mutated
        )
        self.assertFalse(equal)
        self.assertIn("jsonschema closure", detail)

    def test_build_identity_delta_refused(self):
        # Build wires the comparator: distinct before/after bundles
        # (mocked captures, real validator) refuse with rc 2 and leave
        # no index and no receipt behind.
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        real, reason = demo_bootlib_index._capture_identity_bundle(REPO_ROOT)
        self.assertEqual(reason, "")
        mutated = copy.deepcopy(real)
        first_rel = sorted(mutated["validator_files"])[0]
        mutated["validator_files"][first_rel] = "0" * 64
        with mock.patch.object(
            demo_bootlib_index,
            "_capture_identity_bundle",
            side_effect=[(copy.deepcopy(real), ""), (mutated, "")],
        ):
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 2)
        self.assertIn("mutated during validation", err.getvalue())
        self.assertFalse(index.exists())
        self.assertFalse((self.snapshot / "validation-receipt.json").exists())
        docs_dir = self.snapshot / "docs"
        if docs_dir.exists():
            self.assertEqual(list(docs_dir.iterdir()), [])

    def test_build_receipt_records_verified_identity(self):
        # The receipt records the mutually-equal verified values, not a
        # third capture: both mocked captures return a store-valid
        # bundle with a faked version, and the minted receipt must carry
        # the faked version.
        a = self.write_src("a.jstg.json", lib_doc("LibA", "base"))
        real, reason = demo_bootlib_index._capture_identity_bundle(REPO_ROOT)
        self.assertEqual(reason, "")
        fake = copy.deepcopy(real)
        fake["jsonschema"]["version"] = "9.9.9-test-verified"
        with mock.patch.object(
            demo_bootlib_index,
            "_capture_identity_bundle",
            return_value=(copy.deepcopy(fake), ""),
        ):
            rc, index = self.build(self.write_docs_list([a]))
        self.assertEqual(rc, 0)
        receipt_path = self.snapshot / "validation-receipt.json"
        self.assertTrue(receipt_path.is_file())
        receipt = json.loads(receipt_path.read_text(encoding="utf-8"))
        self.assertEqual(
            receipt["jsonschema"]["version"], "9.9.9-test-verified"
        )
        self.assertEqual(
            receipt["jsonschema"]["closure"], fake["jsonschema"]["closure"]
        )
        self.assertEqual(
            receipt["validator"]["files"], fake["validator_files"]
        )
        self.assertEqual(
            receipt["interpreter"], fake["interpreter"]
        )

    def test_no_migrate_subcommand(self):
        # Root review verdict: exact bindings or full validation, no
        # migration path. `migrate` must not parse as a subcommand.
        with self.assertRaises(SystemExit) as raised:
            demo_bootlib_index.main(["migrate"])
        self.assertNotEqual(raised.exception.code, 0)


if __name__ == "__main__":
    unittest.main(verbosity=2)
