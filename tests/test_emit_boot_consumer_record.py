# SPDX-License-Identifier: Apache-2.0
"""Focused tests for boot consumer record receipt reuse (no 207-doc rerun).

The emitter's ``--reuse-receipt`` path mints a jstg2/accepted claim
ONLY for the qualified historical receipt bytes (index a0b6d397,
producer 830f1a5c, 207 docs, receipt SHA-256 8cfaa4c3...) verified
FRESH, without rerunning jstg2; synthetic receipts and newly
fabricated FRESH receipts for the same corpus refuse even when FRESH
relative to themselves, because FRESH alone never proves the
historical validation ran (Goal 0029 records that acceptance with no
original minting runlog). The reuse leg keeps live new consumer
identity plus actual old producer provenance, binds a single capped
immutable receipt snapshot through byte-seam verification, parse and
output hash (one RECORD_CAP+1 bounded read; no receipt path or
temporary copy is ever handed to the verifier), publishes atomically
(owned temp cleaned, prior record preserved), and refuses
fail-closed (exit 2, nothing published) on
absent/stale/tampered/non-historical/unqualified/oversized inputs. Synthetic
fixtures use one or two library docs rendered with the repo's own
canonical renderer; the reuse legs patch the per-document
``python -m jstg2`` runner to raise when called, proving no full
revalidation runs. One small full-validation leg uses the real
validator on a single doc to prove the existing mode remains. One
qualified leg uses the live historical 207-doc snapshot plus receipt
(hash and pin checks only, no jstg2 rerun) to prove trusted reuse
mints.

Receipt legs require the pinned interpreter plus dependency closure
the receipt binds (same as ``demo_bootlib_index reuse`` itself):
run under the recorded pinned Python with the recorded validator
paths, e.g. ``PYTHONPATH=$(cat .build/demo-bootlib/validator-pythonpath.txt)
<pinned-python> -B tests/test_emit_boot_consumer_record.py``.
Under any other interpreter the reuse legs correctly refuse STALE
(interpreter/jsonschema mismatch) instead of passing; the qualified
leg skips there instead of failing.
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

    def test_synthetic_reuse_refuses_without_trusted_closure(self):
        # A synthetic receipt is FRESH relative to its own stub, but it
        # never resulted from a real validation: reuse must refuse
        # rather than mint a jstg2/accepted claim from arbitrary JSON.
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
            rc, err = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 2)
        self.assertIn("qualified", err)
        self.assertFalse(self.out.exists())

    def test_qualified_reuse_mints_without_validator_rerun(self):
        # Trusted path: the live historical 207-doc snapshot plus its
        # real receipt mints without rerunning jstg2 (hash and pin
        # checks only). Skips off-pin instead of failing.
        snapshot = REPO_ROOT / ".build" / "demo-bootlib"
        index_path = snapshot / "bootlib.index.json"
        receipt_src = snapshot / "validation-receipt.json"
        if not index_path.is_file() or not receipt_src.is_file():
            self.skipTest("historical snapshot unavailable")
        producer_default = (
            "/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0028-standalone-adopt"
            "/.build/frontend/bin/ghc-jvm-frontend"
        )
        import os as _os

        producer = Path(
            _os.environ.get("BOOT_PRODUCER_FRONTEND", producer_default)
        )
        consumer = REPO_ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        if not producer.is_file() or not consumer.is_file():
            self.skipTest("producer/consumer frontends unavailable")
        fresh, _ = demo_bootlib_index._reuse_check(
            str(index_path), str(receipt_src), None, str(producer)
        )
        if not fresh:
            self.skipTest("qualified receipt not FRESH here (needs pinned interpreter)")
        live_index = hashlib.sha256(index_path.read_bytes()).hexdigest()
        live_producer = hashlib.sha256(producer.read_bytes()).hexdigest()
        self.assertEqual(live_index, emitter.QUALIFIED_PRODUCER_INDEX_SHA256)
        self.assertEqual(
            live_producer, emitter.QUALIFIED_PRODUCER_FRONTEND_SHA256
        )
        live_consumer = hashlib.sha256(consumer.read_bytes()).hexdigest()
        self.assertNotEqual(live_consumer, live_producer)
        receipt_sha = hashlib.sha256(receipt_src.read_bytes()).hexdigest()
        err = io.StringIO()
        with mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            with contextlib.redirect_stderr(err):
                rc = emitter.main([
                    "--snapshot-dir", str(snapshot),
                    "--producer-frontend", str(producer),
                    "--producer-frontend-sha", live_producer,
                    "--consumer-frontend", str(consumer),
                    "--consumer-frontend-sha", live_consumer,
                    "--producer-index-sha", live_index,
                    "--ghc-version", GHC_VERSION,
                    "--jstg-abi", JSTG_ABI,
                    "--out", str(self.out),
                    "--reuse-receipt", str(receipt_src),
                ])
        self.assertEqual(rc, 0)
        self.assertTrue(self.out.is_file())
        record = json.loads(self.out.read_text(encoding="utf-8"))
        # Truthful old producer provenance; live new consumer identity.
        self.assertEqual(
            record["producer"]["frontend_sha256"],
            emitter.QUALIFIED_PRODUCER_FRONTEND_SHA256,
        )
        self.assertEqual(
            record["producer"]["index_sha256"],
            emitter.QUALIFIED_PRODUCER_INDEX_SHA256,
        )
        self.assertEqual(record["consumer"]["frontend_sha256"], live_consumer)
        self.assertEqual(
            record["profile"], {"ghc_version": GHC_VERSION, "jstg_abi": JSTG_ABI}
        )
        live_rows = json.loads(index_path.read_text(encoding="utf-8"))["docs"]
        self.assertEqual(len(record["docs"]), emitter.QUALIFIED_DOC_COUNT)
        self.assertEqual(
            [(r["path"], r["sha256"]) for r in record["docs"]],
            [(r["path"], r["sha256"]) for r in live_rows],
        )
        # Truthful acceptance for the qualified receipt plus reuse binding.
        self.assertEqual(record["validation"]["tool"], "jstg2")
        self.assertEqual(record["validation"]["result"], "accepted")
        self.assertEqual(
            record["validation"]["docs_validated"], emitter.QUALIFIED_DOC_COUNT
        )
        self.assertEqual(record["validation"]["reuse"], "validation-receipt")
        self.assertEqual(record["validation"]["receipt_sha256"], receipt_sha)
        self.assertEqual(
            record["validation"]["receipt_sha256"],
            emitter.QUALIFIED_RECEIPT_SHA256,
        )
        # The minted record passes the strict grammar, validate, and audit.
        self.assertIsNone(emitter.grammar_problem(self.out.read_bytes()))
        self.assertEqual(emitter.main(["--validate", str(self.out)]), 0)
        self.assertEqual(
            emitter.main([
                "--audit", "--snapshot-dir", str(snapshot),
                "--record", str(self.out),
                "--producer-frontend", str(producer),
                "--consumer-frontend", str(consumer),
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
        # Synthetic reuse is unqualified, so seed a prior record by hand;
        # the refused reuse must leave it byte-identical.
        self.out.parent.mkdir(parents=True, exist_ok=True)
        before = b'{"prior": "record"}\n'
        self.out.write_bytes(before)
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

    def test_replacement_during_verification_uses_snapshot(self):
        # A replacement of the receipt file between the snapshot read
        # and verification must not change the output: byte-seam
        # verification, parse and output hash all bind the single
        # capped snapshot (no receipt path or temporary copy is ever
        # handed to the verifier, so there is nothing to substitute).
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        receipt_bytes0 = self.receipt_path.read_bytes()
        sha0 = hashlib.sha256(receipt_bytes0).hexdigest()
        sums = self.shas(index_path)
        seen: dict = {}
        real_check = demo_bootlib_index._reuse_check_bytes

        def capturing_check(index_arg, receipt_bytes, home_arg, front_arg):
            seen["receipt_bytes"] = bytes(receipt_bytes)
            # Same-user substitution of the live receipt file after
            # the snapshot read: must not affect verdict or output.
            attacker = json.loads(receipt_bytes0.decode("utf-8"))
            attacker["docs"] = []
            self.receipt_path.write_bytes(
                (json.dumps(attacker, indent=1, sort_keys=True) + "\n").encode()
            )
            return real_check(index_arg, receipt_bytes, home_arg, front_arg)

        with mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_INDEX_SHA256", sums["index"]
        ), mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_FRONTEND_SHA256", sums["producer"]
        ), mock.patch.object(
            emitter, "QUALIFIED_DOC_COUNT", len(rows)
        ), mock.patch.object(
            emitter, "QUALIFIED_RECEIPT_SHA256", sha0
        ), mock.patch.object(
            demo_bootlib_index, "_reuse_check_bytes",
            side_effect=capturing_check,
        ), mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 0)
        # The verifier consumed exactly the pinned snapshot bytes.
        self.assertEqual(seen.get("receipt_bytes"), receipt_bytes0)
        # The output cites the snapshot bytes, not the replaced file.
        record = json.loads(self.out.read_text(encoding="utf-8"))
        self.assertEqual(record["validation"]["receipt_sha256"], sha0)
        self.assertNotEqual(
            hashlib.sha256(self.receipt_path.read_bytes()).hexdigest(), sha0
        )

    def test_oversized_receipt_refuses_without_full_read(self):
        # A receipt larger than RECORD_CAP is refused from a bounded
        # prefix read alone: the emitter must never hold the whole
        # file in memory. The receipt here exceeds the cap, so even a
        # fully-FRESH binding underneath must refuse with the prior
        # record preserved.
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        sums = self.shas(index_path)
        sha0 = hashlib.sha256(self.receipt_path.read_bytes()).hexdigest()
        self.receipt_path.write_bytes(
            self.receipt_path.read_bytes() + b" " * (emitter.RECORD_CAP + 1024)
        )
        self.assertGreater(
            self.receipt_path.stat().st_size, emitter.RECORD_CAP
        )
        self.out.parent.mkdir(parents=True, exist_ok=True)
        before = b'{"prior": "record"}\n'
        self.out.write_bytes(before)
        real_read_bytes = Path.read_bytes
        receipt_path = self.receipt_path

        def guarded_read_bytes(target):
            if target == receipt_path:
                raise AssertionError(
                    "oversized receipt must use the bounded read"
                )
            return real_read_bytes(target)

        with mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_INDEX_SHA256", sums["index"]
        ), mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_FRONTEND_SHA256", sums["producer"]
        ), mock.patch.object(
            emitter, "QUALIFIED_DOC_COUNT", len(rows)
        ), mock.patch.object(
            emitter, "QUALIFIED_RECEIPT_SHA256", sha0
        ), mock.patch.object(
            Path, "read_bytes", autospec=True,
            side_effect=lambda target: guarded_read_bytes(target),
        ), mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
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
                    "--reuse-receipt", str(self.receipt_path),
                    "--validator-home", str(home),
                ])
        self.assertEqual(rc, 2)
        self.assertIn("exceeds", err.getvalue())
        self.assertEqual(self.out.read_bytes(), before)

    def test_verifier_copy_substitution_uses_pinned_bytes(self):
        # Even if a same-user process substitutes every receipt file
        # after the snapshot read, the FRESH verdict still applies to
        # exactly the pinned snapshot bytes cited by the record: the
        # verifier never receives a receipt path (the path-based
        # check must never run), so a substituted copy cannot change
        # the verdict.
        home = self.validator_home_copy()
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        receipt_bytes0 = self.receipt_path.read_bytes()
        sha0 = hashlib.sha256(receipt_bytes0).hexdigest()
        sums = self.shas(index_path)
        seen: dict = {}
        real_check = demo_bootlib_index._reuse_check_bytes

        def capturing_check(index_arg, receipt_bytes, home_arg, front_arg):
            seen["receipt_bytes"] = bytes(receipt_bytes)
            # Substitute the live receipt with attacker bytes that
            # are STALE on their own (schema-only, no bindings): the
            # verdict must still follow the pinned bytes, not this
            # file, and the record must cite the pinned bytes.
            self.receipt_path.write_bytes(b'{"schema": 1}\n')
            return real_check(index_arg, receipt_bytes, home_arg, front_arg)

        with mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_INDEX_SHA256", sums["index"]
        ), mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_FRONTEND_SHA256", sums["producer"]
        ), mock.patch.object(
            emitter, "QUALIFIED_DOC_COUNT", len(rows)
        ), mock.patch.object(
            emitter, "QUALIFIED_RECEIPT_SHA256", sha0
        ), mock.patch.object(
            demo_bootlib_index, "_reuse_check_bytes",
            side_effect=capturing_check,
        ), mock.patch.object(
            demo_bootlib_index, "_reuse_check",
            side_effect=AssertionError(
                "reuse must not use the path-based verifier"
            ),
        ), mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            rc, _ = self.mint_reuse(index_path, home)
        self.assertEqual(rc, 0)
        # The byte seam saw the pinned snapshot, not the substituted file.
        self.assertEqual(seen.get("receipt_bytes"), receipt_bytes0)
        record = json.loads(self.out.read_text(encoding="utf-8"))
        self.assertEqual(record["validation"]["receipt_sha256"], sha0)

    def test_forged_fresh_receipt_for_qualified_closure_refuses(self):
        # Same qualified index/producer/count paired with different
        # otherwise-FRESH receipt bytes must refuse: the byte pin binds
        # reuse to the historical acceptance, never to a newly
        # fabricated FRESH receipt for the same corpus.
        home = self.validator_home_copy()
        home2 = self.validator_home_copy(dest=self.tmp / "vhome2")
        index_path, profile, rows = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        self.craft_receipt(index_path, profile, rows, home)
        receipt_bytes0 = self.receipt_path.read_bytes()
        sha0 = hashlib.sha256(receipt_bytes0).hexdigest()
        forged_dict = json.loads(receipt_bytes0.decode("utf-8"))
        forged_bytes = (
            json.dumps(forged_dict, indent=2, sort_keys=True) + "\n"
        ).encode("utf-8")
        self.assertNotEqual(forged_bytes, receipt_bytes0)
        forged_path = self.tmp / "forged-receipt.json"
        forged_path.write_bytes(forged_bytes)
        forged_sha = hashlib.sha256(forged_bytes).hexdigest()
        self.assertNotEqual(forged_sha, sha0)
        # Both receipts are FRESH against their validator homes, so a
        # closure-only pin (index/producer/count) would wrongly accept
        # the forgery; only the historical byte pin refuses it.
        fresh0, _ = demo_bootlib_index._reuse_check(
            str(index_path), str(self.receipt_path),
            str(home), str(self.producer),
        )
        fresh_forged, _ = demo_bootlib_index._reuse_check(
            str(index_path), str(forged_path),
            str(home2), str(self.producer),
        )
        self.assertTrue(fresh0, "pinned receipt must be FRESH here")
        self.assertTrue(forged_sha and fresh_forged, "forgery must be FRESH here")
        sums = self.shas(index_path)
        self.out.parent.mkdir(parents=True, exist_ok=True)
        before = b'{"prior": "record"}\n'
        self.out.write_bytes(before)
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
            "--reuse-receipt", str(forged_path),
            "--validator-home", str(home2),
        ]
        err = io.StringIO()
        with mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_INDEX_SHA256", sums["index"]
        ), mock.patch.object(
            emitter, "QUALIFIED_PRODUCER_FRONTEND_SHA256", sums["producer"]
        ), mock.patch.object(
            emitter, "QUALIFIED_DOC_COUNT", len(rows)
        ), mock.patch.object(
            emitter, "QUALIFIED_RECEIPT_SHA256", sha0
        ), mock.patch.object(
            emitter, "run_jstg_validator",
            side_effect=AssertionError("reuse must not rerun the validator"),
        ):
            with contextlib.redirect_stderr(err):
                rc = emitter.main(argv)
        self.assertEqual(rc, 2)
        self.assertIn("historical", err.getvalue())
        self.assertEqual(self.out.read_bytes(), before)

    def test_replace_failure_cleans_owned_temp_preserves_record(self):
        # Injected os.replace failure: the owned temp is removed, the
        # pre-existing record and sibling files are preserved.
        home = self.validator_home_copy()
        index_path, _, _ = self.stub_snapshot(
            {"a.jstg.json": lib_doc("LibA", "base")}
        )
        sums = self.shas(index_path)
        self.out.parent.mkdir(parents=True, exist_ok=True)
        before = b'{"prior": "record"}\n'
        self.out.write_bytes(before)
        sibling = self.out.parent / "sibling.keep"
        sibling.write_bytes(b"sibling\n")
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
        ]
        err = io.StringIO()
        with mock.patch(
            "os.replace", side_effect=OSError("injected replace failure")
        ):
            with contextlib.redirect_stderr(err):
                rc = emitter.main(argv)
        self.assertEqual(rc, 2)
        self.assertIn("cannot write", err.getvalue())
        self.assertEqual(self.out.read_bytes(), before)
        self.assertEqual(sibling.read_bytes(), b"sibling\n")
        self.assertEqual(list(self.out.parent.glob(".boot-consumer-*.tmp")), [])


if __name__ == "__main__":
    unittest.main()
