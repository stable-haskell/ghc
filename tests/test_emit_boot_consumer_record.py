# SPDX-License-Identifier: Apache-2.0
"""Focused tests for boot consumer record receipt reuse (no 207-doc rerun).

The emitter's ``--reuse-receipt`` path must mint only on a FRESH verdict
from the exact ``demo_bootlib_index`` reuse verifier, keep live new
consumer identity plus actual old producer provenance, and refuse
fail-closed (exit 2, nothing published) on absent/stale/tampered
inputs. All fixtures use one or two synthetic library docs rendered
with the repo's own canonical renderer; the reuse legs patch the
per-document ``python -m jstg2`` runner to raise when called, proving
no full revalidation runs. One small full-validation leg uses the real
validator on a single doc to prove the existing mode remains.

Receipt legs require the pinned interpreter plus dependency closure
the receipt binds (same as ``demo_bootlib_index reuse`` itself):
run under the recorded pinned Python with the recorded validator
paths, e.g. ``PYTHONPATH=$(cat .build/demo-bootlib/validator-pythonpath.txt)
<pinned-python> -B tests/test_emit_boot_consumer_record.py``.
Under any other interpreter the reuse legs correctly refuse STALE
(interpreter/jsonschema mismatch) instead of passing.
"""

import contextlib
import hashlib
import io
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

HERE = Path(__file__).resolve()
REPO_ROOT = HERE.parent.parent
sys.path.insert(0, str(REPO_ROOT / "scripts"))
sys.path.insert(0, str(REPO_ROOT))

import demo_bootlib_index  # noqa: E402
import emit_boot_consumer_record as emitter  # noqa: E402
from jstg2 import canonical  # noqa: E402

GHC_VERSION = "9.14"
GHC_SRC = "/nix/store/fake-ghc-src"
JSTG_ABI = "jstg-2.2-draft"


def lib_doc(module="Lib", unit="base"):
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


class ReuseCase(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="boot-consumer-reuse-"))
        self.snapshot = self.tmp / "snapshot"
        self.producer = self.tmp / "producer-frontend"
        self.producer.write_bytes(b"fake-old-producer-binary")
        self.consumer = self.tmp / "consumer-frontend"
        self.consumer.write_bytes(b"fake-new-consumer-binary")
        self.out = self.tmp / "out" / "bootlib.consumer.json"
        self.receipt_path = self.tmp / "validation-receipt.json"

    def tearDown(self):
        shutil.rmtree(self.tmp, ignore_errors=True)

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

    def stub_snapshot(self, docs):
        snap = self.snapshot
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
            "frontend": str(self.producer),
            "frontend_sha256": hashlib.sha256(
                self.producer.read_bytes()
            ).hexdigest(),
            "jstg_abi": JSTG_ABI,
        }
        index = {"schema": 1, "profile": profile, "docs": rows}
        index_path = snap / "bootlib.index.json"
        index_path.write_text(
            json.dumps(index, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
        return index_path, profile, rows

    def craft_receipt(self, index_path, profile, rows, home):
        bundle, reason = demo_bootlib_index._capture_identity_bundle(home)
        self.assertIsNotNone(bundle, f"identity unknowable: {reason}")
        assert bundle is not None
        receipt = {
            "schema": 1,
            "index_sha256": hashlib.sha256(index_path.read_bytes()).hexdigest(),
            "profile": dict(profile),
            "frontend": {
                "path": profile["frontend"],
                "sha256": profile["frontend_sha256"],
            },
            "docs": [dict(row) for row in rows],
            "validator": {"files": dict(bundle["validator_files"])},
            "interpreter": dict(bundle["interpreter"]),
            "jsonschema": bundle["jsonschema"],
        }
        self.receipt_path.write_text(
            json.dumps(receipt, indent=1, sort_keys=True) + "\n", encoding="utf-8"
        )
        return self.receipt_path

    def shas(self, index_path):
        return {
            "index": hashlib.sha256(index_path.read_bytes()).hexdigest(),
            "producer": hashlib.sha256(self.producer.read_bytes()).hexdigest(),
            "consumer": hashlib.sha256(self.consumer.read_bytes()).hexdigest(),
        }

    def mint_reuse(self, index_path, home, extra=None):
        sums = self.shas(index_path)
        argv = [
            "--snapshot-dir", str(self.snapshot),
            "--producer-frontend", str(self.producer),
            "--producer-frontend-sha", sums["producer"],
            "--consumer-frontend", str(self.consumer),
            "--consumer-frontend-sha", sums["consumer"],
            "--producer-index-sha", sums["index"],
            "--ghc-version", GHC_VERSION,
            "--jstg-abi", JSTG_ABI,
            "--out", str(self.out),
            "--reuse-receipt", str(self.receipt_path),
            "--validator-home", str(home),
        ]
        if extra:
            argv.extend(extra)
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = emitter.main(argv)
        return rc, err.getvalue()

    def test_valid_reuse_mints_without_validator_rerun(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {
                "a.jstg.json": lib_doc("LibA", "base"),
                "b.jstg.json": lib_doc("LibB", "base"),
            }
        )
        self.craft_receipt(index_path, profile, rows, home)
        with mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 0)
        self.assertTrue(self.out.is_file())
        record = json.loads(self.out.read_text(encoding="utf-8"))
        sums = self.shas(index_path)
        # Old producer provenance retained; live new consumer identity bound.
        self.assertEqual(record["producer"]["frontend_sha256"], sums["producer"])
        self.assertEqual(record["producer"]["index_sha256"], sums["index"])
        self.assertEqual(record["consumer"]["frontend_sha256"], sums["consumer"])
        self.assertEqual(record["profile"], {"ghc_version": GHC_VERSION, "jstg_abi": JSTG_ABI})
        self.assertEqual(
            [(r["path"], r["sha256"]) for r in record["docs"]],
            [(r["path"], r["sha256"]) for r in rows],
        )
        # Truthful acceptance: same accepted claim plus explicit reuse binding.
        self.assertEqual(record["validation"]["tool"], "jstg2")
        self.assertEqual(record["validation"]["result"], "accepted")
        self.assertEqual(record["validation"]["docs_validated"], 2)
        self.assertEqual(record["validation"]["reuse"], "validation-receipt")
        self.assertEqual(
            record["validation"]["receipt_sha256"],
            hashlib.sha256(self.receipt_path.read_bytes()).hexdigest(),
        )
        # The minted record passes the strict grammar, validate, and audit.
        self.assertIsNone(emitter.grammar_problem(self.out.read_bytes()))
        self.assertEqual(emitter.main(["--validate", str(self.out)]), 0)
        self.assertEqual(
            emitter.main([
                "--audit", "--snapshot-dir", str(self.snapshot),
                "--record", str(self.out),
                "--producer-frontend", str(self.producer),
                "--consumer-frontend", str(self.consumer),
            ]),
            0,
        )

    def test_mutated_doc_refuses_with_no_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        target = self.snapshot / "docs" / "a.jstg.json"
        with target.open("r+b") as handle:
            handle.seek(-2, 2)
            handle.write(b"7f")
        rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertFalse(self.out.exists())

    def test_mutated_index_refuses_with_no_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        index_path.write_bytes(index_path.read_bytes() + b" ")
        rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertFalse(self.out.exists())

    def test_mutated_producer_refuses_with_no_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        self.producer.write_bytes(b"tampered-producer-binary")
        rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertFalse(self.out.exists())

    def test_mutated_validator_refuses_with_no_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        target = home / "jstg2" / "validate.py"
        data = bytearray(target.read_bytes())
        data[0] ^= 0x01
        target.write_bytes(bytes(data))
        with mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertFalse(self.out.exists())

    def test_wrong_consumer_refuses_with_no_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        # Attested consumer SHA does not match the live consumer binary.
        sums = self.shas(index_path)
        wrong = "0" * 64
        assert wrong != sums["consumer"]
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = emitter.main([
                "--snapshot-dir", str(self.snapshot),
                "--producer-frontend", str(self.producer),
                "--producer-frontend-sha", sums["producer"],
                "--consumer-frontend", str(self.consumer),
                "--consumer-frontend-sha", wrong,
                "--producer-index-sha", sums["index"],
                "--ghc-version", GHC_VERSION,
                "--jstg-abi", JSTG_ABI,
                "--out", str(self.out),
                "--reuse-receipt", str(self.receipt_path),
                "--validator-home", str(home),
            ])
        self.assertEqual(rc, 2)
        self.assertFalse(self.out.exists())

    def test_absent_receipt_refuses_with_no_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        self.receipt_path.unlink()
        rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertFalse(self.out.exists())

    def test_refusal_preserves_existing_record(self):
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        with mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            self.assertEqual(self.mint_reuse(index_path, home)[0], 0)
        before = self.out.read_bytes()
        # Tamper a doc so the next reuse refuses; the published record stays.
        target = self.snapshot / "docs" / "a.jstg.json"
        with target.open("r+b") as handle:
            handle.seek(-2, 2)
            handle.write(b"7f")
        rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertEqual(self.out.read_bytes(), before)

    def test_full_validation_mode_remains(self):
        # One doc through the real validator proves the existing mint path
        # still works; reuse tests above prove the new path never calls it.
        home = self.validator_home_copy()
        index_path, _, _ = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        sums = self.shas(index_path)
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = emitter.main([
                "--snapshot-dir", str(self.snapshot),
                "--producer-frontend", str(self.producer),
                "--producer-frontend-sha", sums["producer"],
                "--consumer-frontend", str(self.consumer),
                "--consumer-frontend-sha", sums["consumer"],
                "--producer-index-sha", sums["index"],
                "--ghc-version", GHC_VERSION,
                "--jstg-abi", JSTG_ABI,
                "--out", str(self.out),
            ])
        self.assertEqual(rc, 0)
        record = json.loads(self.out.read_text(encoding="utf-8"))
        self.assertEqual(record["validation"]["tool"], "jstg2")
        self.assertEqual(record["validation"]["result"], "accepted")
        self.assertEqual(record["validation"]["docs_validated"], 1)
        self.assertNotIn("reuse", record["validation"])


if __name__ == "__main__":
    unittest.main()
