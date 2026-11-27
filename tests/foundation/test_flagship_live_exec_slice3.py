# SPDX-License-Identifier: Apache-2.0
"""Flagship live-exec slice 3 tests: ``+`` / ``-`` / regression triad.

Slice 3 wires the remaining three flagship workloads into
``run_flagship_apps_matrix.py`` as live differential kernel probes,
following the slice 2 (``6362cbd7d``) pattern:

* ``ghcup-plan`` (owner ``ghcup``): PVP/SemVer ordering, strict
  ``key: value`` metadata parsing, base-only SHA-256 download-plan
  verification, and same-version SHA-conflict refusal.
* ``simplex-ratchet`` (owner ``simplex-chat``): double-ratchet
  message-framing state machine with per-frame authentication tags;
  tampered, replayed, and gapped frames are refused fail-closed.
* ``cardano-ledger`` (owner ``cardano-node``): canonical CBOR
  integer/array/map codec plus a UTxO transition validator enforcing
  no double-spend and exact value conservation.

``+`` legs verify the live matrix: ``--check`` exits 0, all nine
probes pass byte-identical with SHA-256 source provenance pinned to
the standalone ``tests/flagship/*Probe.hs`` files, and the Python
reference oracles agree differentially (plan selection, ``tag0``,
CBOR vectors, ledger transition).

``-`` legs verify fail-closed behavior: malformed versions/YAML,
SHA conflicts and tampered payloads, truncated/overlong/tampered/
replayed/gapped ratchet frames, non-canonical/truncated/trailing/
indefinite CBOR, and double-spend/conservation/unknown-input ledger
transitions are all refused deterministically.

Regression legs pin the CLI/schema contract for tool 1.3 (document
keys, probe/app identities and owners, deterministic report bytes)
and record the JVM-backend differential status honestly: the
``jvm-unknown-java25-ghc`` leg runs only when that toolchain is
installed, otherwise the skip names the native-oracle-only evidence.
"""
from __future__ import annotations

import copy
import hashlib
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_apps_matrix as M


#: Module-level cache: one live matrix run per test-session process.
_DOC_CACHE: dict | None = None


def _fresh_status() -> dict:
    global _DOC_CACHE
    if _DOC_CACHE is None:
        doc, problems = M.collect_status()
        if problems:
            raise AssertionError(f"live matrix problems: {problems}")
        if M.validate_status(doc):
            raise AssertionError(
                f"live status invalid: {M.validate_status(doc)}")
        _DOC_CACHE = doc
    return copy.deepcopy(_DOC_CACHE)


def _rec_by_probe(doc: dict) -> dict[str, dict]:
    return {r["probe"]: r for r in doc["probes"]}


class TestSlice3LivePositive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.doc = _fresh_status()

    def test_check_exit_zero_and_writes_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "status.json"
            self.assertEqual(M.main(["--check", "--json", str(target)]), 0)
            doc = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(M.validate_status(doc), [])

    def test_ten_probes_pass_byte_identical(self) -> None:
        self.assertEqual(self.doc["totals"]["probes_total"], 10)
        self.assertEqual(self.doc["totals"]["probes_pass"], 10)
        for probe in ("ghcup-plan", "simplex-ratchet", "cardano-ledger"):
            rec = _rec_by_probe(self.doc)[probe]
            self.assertEqual(rec["verdict"], "pass", probe)
            self.assertEqual(rec["compile_rc"], 0, probe)
            self.assertEqual(rec["run_rc"], 0, probe)
            self.assertTrue(rec["stdout"], probe)

    def test_slice3_stdout_pinned_seeded_canaries(self) -> None:
        pinned = {pid: exp for pid, _o, _s, exp in M.PROBES}
        self.assertEqual(
            pinned["ghcup-plan"],
            b"ghcup-plan ok tools=3 "
            b"selected=ghc-9.14.1,cabal-install-3.17.0.0,hls-2.9.0.1 "
            b"shavectors=2 semver=5 yaml=4 refused=2\n")
        self.assertEqual(
            pinned["simplex-ratchet"],
            b"simplex-ratchet ok msgs=8 tag0=c86dffa87ffe40bb "
            b"tamper-refused=1 replay-refused=1\n")
        self.assertEqual(
            pinned["cardano-ledger"],
            b"cardano-ledger ok applied=1 utxos=1 lovelace=140 "
            b"cbor=9 refused=3\n")

    def test_ghcup_promoted_to_live_probe(self) -> None:
        by_name = {a["name"]: a for a in self.doc["apps"]}
        ghcup = by_name["ghcup"]
        self.assertEqual(ghcup["kind"], "live-probe")
        self.assertEqual(ghcup["status"], "probed-pass")
        self.assertEqual(ghcup["probes"], ["ghcup-plan"])
        self.assertTrue(ghcup["blocker"])
        self.assertEqual(self.doc["totals"]["apps_probed_pass"], 6)
        self.assertEqual(self.doc["totals"]["apps_driver_evidence"], 3)
        self.assertEqual(self.doc["totals"]["apps_failed"], 0)

    def test_simplex_cardano_own_all_new_probes(self) -> None:
        by_name = {a["name"]: a for a in self.doc["apps"]}
        self.assertEqual(by_name["simplex-chat"]["probes"],
                         ["simplex-stm-queue", "simplex-smp-frame",
                          "simplex-ratchet"])
        self.assertEqual(by_name["cardano-node"]["probes"],
                         ["cardano-cbor-frame", "cardano-whnf",
                          "cardano-ledger"])

    def test_probe_source_provenance_mirrors_standalone_files(self) -> None:
        mirror = {"ghcup-plan": "GhcupPlanProbe.hs",
                  "simplex-ratchet": "SimplexRatchetProbe.hs",
                  "cardano-ledger": "CardanoLedgerProbe.hs"}
        const = {"ghcup-plan": M.PROBE_GHCUP_PLAN,
                 "simplex-ratchet": M.PROBE_SIMPLEX_RATCHET,
                 "cardano-ledger": M.PROBE_CARDANO_LEDGER}
        for probe, fname in mirror.items():
            body = (ROOT / "tests" / "flagship" / fname).read_text(
                encoding="utf-8")
            self.assertEqual(const[probe], body, probe)
            digest = hashlib.sha256(body.encode("utf-8")).hexdigest()
            rec = _rec_by_probe(self.doc)[probe]
            self.assertRegex(rec.get("source_sha256", ""), r"^[0-9a-f]{64}$")
            self.assertEqual(rec["source_sha256"], digest, probe)

    def test_ghcup_python_reference_differential_parity(self) -> None:
        plan = M.ghcup_resolve_plan()
        self.assertEqual(dict(plan), {"ghc": "9.14.1",
                                     "cabal-install": "3.17.0.0",
                                     "hls": "2.9.0.1"})
        rendered = ",".join(f"{p}-{v}" for p, v in
                            [("ghc", "9.14.1"),
                             ("cabal-install", "3.17.0.0"),
                             ("hls", "2.9.0.1")])
        by_probe = _rec_by_probe(self.doc)
        self.assertIn(rendered, by_probe["ghcup-plan"]["stdout"])
        meta = M.ghcup_parse_yaml(M.GHCUP_SAMPLE_META)
        self.assertEqual(meta["tool"], "ghc")
        self.assertEqual(meta["version"], "9.14.1")
        for _name, _ver, payload, pin in M.GHCUP_INDEX:
            if pin:
                self.assertEqual(M.ghcup_sha256hex(payload), pin, _name)

    def test_ratchet_python_reference_differential_parity(self) -> None:
        ck, frames = M.RATCHET_CK0, []
        for seq_no, msg in enumerate(M.RATCHET_MESSAGES, 1):
            ck, frame = M.ratchet_send(ck, seq_no, msg)
            frames.append(frame)
        ck, pts = M.RATCHET_CK0, []
        for seq_no, frame in enumerate(frames, 1):
            ck, pt = M.ratchet_recv(ck, seq_no, frame)
            pts.append(pt)
        self.assertEqual(pts, M.RATCHET_MESSAGES)
        mk = M.ratchet_mix(M.RATCHET_CK0,
                           (1 + 0x6D79616C6C000001) & ((1 << 64) - 1))
        body0 = bytes(p ^ k for p, k in zip(
            M.RATCHET_MESSAGES[0], M.ratchet_keystream(mk, 15)))
        tag0 = format(M.ratchet_mac_tag(mk, body0), "016x")
        self.assertEqual(tag0, M.RATCHET_TAG0_HEX)
        by_probe = _rec_by_probe(self.doc)
        self.assertIn(f"tag0={tag0}", by_probe["simplex-ratchet"]["stdout"])

    def test_cbor_ledger_python_reference_differential_parity(self) -> None:
        for value, hexbytes in M.LEDGER_CBOR_VECTORS:
            self.assertEqual(M.ledger_cbor_encode(value).hex(), hexbytes, value)
            self.assertEqual(M.ledger_cbor_decode(bytes.fromhex(hexbytes)), value)
        utxo = M.ledger_validate(dict(M.LEDGER_GENESIS), dict(M.LEDGER_TX1))
        self.assertEqual(utxo, {("tx1", 0): ("carol", 140)})
        by_probe = _rec_by_probe(self.doc)
        self.assertIn("lovelace=140", by_probe["cardano-ledger"]["stdout"])

    def test_jvm_backend_parity_when_available(self) -> None:
        jvm = shutil.which("jvm-unknown-java25-ghc")
        if jvm is None:
            self.skipTest("jvm-unknown-java25-ghc not installed; "
                          "native-oracle parity only (see oracle record)")
        pinned = {pid: exp for pid, _o, _s, exp in M.PROBES}
        with tempfile.TemporaryDirectory() as tmp:
            rec = M.run_probe(Path(jvm), "cardano-ledger",
                              M.PROBE_CARDANO_LEDGER,
                              pinned["cardano-ledger"], Path(tmp))
            self.assertTrue(
                M.compare_stdout(pinned["cardano-ledger"],
                                 rec["stdout"].encode("utf-8")), rec)


class TestSlice3Negative(unittest.TestCase):
    def test_ghcup_malformed_version_refused(self) -> None:
        for bad in ("9.x", "3", "1.0-", "1.0-a b", "", "ghc-9.14.1"):
            with self.assertRaises(M.FrameError, msg=bad):
                M.ghcup_parse_version(bad)

    def test_ghcup_prerelease_orders_below_release(self) -> None:
        rel = M.ghcup_parse_version("9.14.1")
        pre = M.ghcup_parse_version("9.14.1-rc1")
        self.assertEqual(M.ghcup_cmp_versions(pre, rel), -1)
        self.assertEqual(M.ghcup_cmp_versions(rel, pre), 1)
        self.assertEqual(M.ghcup_cmp_versions(rel, rel), 0)
        self.assertEqual(M.ghcup_cmp_versions(
            M.ghcup_parse_version("9.12.2"), rel), -1)

    def test_ghcup_malformed_yaml_refused(self) -> None:
        with self.assertRaises(M.FrameError):
            M.ghcup_parse_yaml("tool ghc\n")
        with self.assertRaises(M.FrameError):
            M.ghcup_parse_yaml(": novalue\n")

    def test_ghcup_sha_conflict_refused(self) -> None:
        index = [("ghc", "9.14.1", "payload-a", "0" * 64),
                 ("ghc", "9.14.1", "payload-b", "1" * 64)]
        with self.assertRaises(M.FrameError) as ctx:
            M.ghcup_resolve_plan(index)
        self.assertIn("sha-conflict", str(ctx.exception))

    def test_ghcup_tampered_payload_refused(self) -> None:
        good_pin = M.GHCUP_INDEX[1][3]
        index = [("ghc", "9.14.1",
                  "ghc-9.14.1-linux-aarch64-tarball-seed-v1",
                  "f" + good_pin[1:])]
        with self.assertRaises(M.FrameError) as ctx:
            M.ghcup_resolve_plan(index)
        self.assertIn("sha-mismatch", str(ctx.exception))

    def test_ratchet_truncated_frame_refused(self) -> None:
        _ck, frame = M.ratchet_send(M.RATCHET_CK0, 1, b"hello")
        with self.assertRaises(M.FrameError) as ctx:
            M.ratchet_recv(M.RATCHET_CK0, 1, frame[:3])
        self.assertIn("truncated-header", str(ctx.exception))

    def test_ratchet_length_mismatch_refused(self) -> None:
        _ck, frame = M.ratchet_send(M.RATCHET_CK0, 1, b"hello")
        with self.assertRaises(M.FrameError) as ctx:
            M.ratchet_recv(M.RATCHET_CK0, 1, frame + b"trailing")
        self.assertIn("length-mismatch", str(ctx.exception))
        with self.assertRaises(M.FrameError):
            M.ratchet_recv(M.RATCHET_CK0, 1, frame[:-1])

    def test_ratchet_tampered_frame_refused(self) -> None:
        cks, frames = [M.RATCHET_CK0], []
        for seq_no, msg in enumerate([b"one", b"two", b"hello simplex 3"], 1):
            ck, frame = M.ratchet_send(cks[-1], seq_no, msg)
            cks.append(ck)
            frames.append(frame)
        # sanity: the untampered frame verifies against the same chain state
        _ck, pt = M.ratchet_recv(cks[2], 3, frames[2])
        self.assertEqual(pt, b"hello simplex 3")
        tampered = bytearray(frames[2])
        tampered[9] ^= 0x01
        with self.assertRaises(M.FrameError) as ctx:
            M.ratchet_recv(cks[2], 3, bytes(tampered))
        self.assertIn("tamper-refused", str(ctx.exception))

    def test_ratchet_replay_refused(self) -> None:
        ck0, frame = M.ratchet_send(M.RATCHET_CK0, 1, b"hello simplex 1")
        ck1, _pt = M.ratchet_recv(M.RATCHET_CK0, 1, frame)
        self.assertEqual(_pt, b"hello simplex 1")
        with self.assertRaises(M.FrameError) as ctx:
            M.ratchet_recv(ck1, 2, frame)
        self.assertIn("replay-refused", str(ctx.exception))

    def test_ratchet_gap_refused(self) -> None:
        _ck, f1 = M.ratchet_send(M.RATCHET_CK0, 1, b"one")
        ck, f2 = M.ratchet_send(_ck, 2, b"two")
        _ck, _f3 = M.ratchet_send(ck, 3, b"three")
        with self.assertRaises(M.FrameError) as ctx:
            M.ratchet_recv(M.RATCHET_CK0, 1, _f3)
        self.assertIn("gap-refused", str(ctx.exception))

    def test_cbor_non_canonical_refused(self) -> None:
        for raw in ("1800", "190017", "1a0000270f", "3b0000000000000000"):
            with self.assertRaises(M.FrameError, msg=raw) as ctx:
                M.ledger_cbor_decode(bytes.fromhex(raw))
            self.assertIn("non-canonical", str(ctx.exception))

    def test_cbor_truncated_refused(self) -> None:
        for raw in ("18", "1901", "830102", ""):
            with self.assertRaises(M.FrameError, msg=raw):
                M.ledger_cbor_decode(bytes.fromhex(raw))

    def test_cbor_trailing_indefinite_unsupported_refused(self) -> None:
        with self.assertRaises(M.FrameError) as ctx:
            M.ledger_cbor_decode(bytes.fromhex("0000"))
        self.assertIn("trailing-bytes", str(ctx.exception))
        with self.assertRaises(M.FrameError) as ctx:
            M.ledger_cbor_decode(bytes.fromhex("9f0183ffff"))
        self.assertIn("indefinite-refused", str(ctx.exception))
        with self.assertRaises(M.FrameError):
            M.ledger_cbor_decode(bytes.fromhex("40"))
        with self.assertRaises(M.FrameError):
            M.ledger_cbor_encode(2**64)
        with self.assertRaises(M.FrameError):
            M.ledger_cbor_encode(True)

    def test_ledger_double_spend_refused(self) -> None:
        utxo = M.ledger_validate(dict(M.LEDGER_GENESIS), dict(M.LEDGER_TX1))
        double = {"id": "tx2bad", "ins": [("tx1", 0), ("tx1", 0)],
                  "outs": [("dave", 280)], "fee": 0}
        with self.assertRaises(M.FrameError) as ctx:
            M.ledger_validate(utxo, double)
        self.assertIn("double-spend", str(ctx.exception))

    def test_ledger_conservation_violated_refused(self) -> None:
        utxo = M.ledger_validate(dict(M.LEDGER_GENESIS), dict(M.LEDGER_TX1))
        mint = {"id": "tx3bad", "ins": [("tx1", 0)],
                "outs": [("erin", 100)], "fee": 10}
        with self.assertRaises(M.FrameError) as ctx:
            M.ledger_validate(utxo, mint)
        self.assertIn("conservation-violated", str(ctx.exception))

    def test_ledger_unknown_empty_negative_refused(self) -> None:
        utxo = M.ledger_validate(dict(M.LEDGER_GENESIS), dict(M.LEDGER_TX1))
        with self.assertRaises(M.FrameError) as ctx:
            M.ledger_validate(utxo, {"id": "t", "ins": [("void", 9)],
                                     "outs": [("erin", 100)], "fee": 10})
        self.assertIn("unknown-input", str(ctx.exception))
        with self.assertRaises(M.FrameError):
            M.ledger_validate(utxo, {"id": "t", "ins": [],
                                     "outs": [("erin", 1)], "fee": 0})
        with self.assertRaises(M.FrameError):
            M.ledger_validate(utxo, {"id": "t", "ins": [("tx1", 0)],
                                     "outs": [("erin", -5)], "fee": 145})
        with self.assertRaises(M.FrameError):
            M.ledger_validate(utxo, {"id": "t", "ins": [("tx1", 0)],
                                     "outs": [("erin", 140)], "fee": -1})

    def test_tampered_source_sha_refused_by_validator(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        for rec in tampered["probes"]:
            if rec["probe"] == "ghcup-plan":
                rec["source_sha256"] = "0" * 64
        problems = M.validate_status(tampered)
        self.assertTrue(any("source_sha256 mismatch" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_mutated_stdout_rejected(self) -> None:
        self.assertFalse(M.compare_stdout(
            b"cardano-ledger ok applied=1 utxos=1 lovelace=140 cbor=9 "
            b"refused=3\n",
            b"cardano-ledger ok applied=1 utxos=1 lovelace=141 cbor=9 "
            b"refused=3\n"))
        self.assertFalse(M.compare_stdout(
            b"ghcup-plan ok tools=3 selected=ghc-9.14.1,"
            b"cabal-install-3.17.0.0,hls-2.9.0.1 "
            b"shavectors=2 semver=5 yaml=4 refused=2\n", b""))


class TestSlice3Regression(unittest.TestCase):
    def test_schema_keys_and_tool_version(self) -> None:
        doc = _fresh_status()
        for key in ("schema", "tool", "tool_version", "compat", "oracle",
                    "apps", "probes", "ffm_boundary", "totals"):
            self.assertIn(key, doc)
        self.assertEqual(doc["schema"], 1)
        self.assertEqual(doc["tool"], "run_flagship_apps_matrix.py")
        self.assertEqual(doc["tool_version"], "1.3")

    def test_slice3_probe_identities_and_owners_pinned(self) -> None:
        self.assertEqual(tuple(pid for pid, _o, _s, _e in M.PROBES),
                         M.EXPECTED_PROBE_IDS)
        self.assertEqual(M.EXPECTED_PROBE_IDS,
                         ("cabal-solver", "pandoc-render",
                          "simplex-stm-queue", "simplex-smp-frame",
                          "simplex-ratchet",
                          "cardano-cbor-frame", "cardano-whnf",
                          "cardano-ledger", "ghcup-plan", "shellcheck-lint"))
        owners = {pid: owner for pid, owner, _s, _e in M.PROBES}
        self.assertEqual(owners["ghcup-plan"], "ghcup")
        self.assertEqual(owners["simplex-ratchet"], "simplex-chat")
        self.assertEqual(owners["cardano-ledger"], "cardano-node")

    def test_stale_tool_version_refused(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        tampered["tool_version"] = "1.1"
        problems = M.validate_status(tampered)
        self.assertTrue(any("tool_version" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_nine_app_identities_stable(self) -> None:
        self.assertEqual(tuple(a["name"] for a in M.APPS),
                         M.EXPECTED_APP_NAMES)
        self.assertEqual(M.EXPECTED_APP_NAMES,
                         ("cabal-install", "ghcup", "pandoc", "simplex-chat",
                          "cardano-node", "alex", "happy", "hscolour",
                          "ShellCheck"))

    def test_report_deterministic(self) -> None:
        doc = _fresh_status()
        first = M.render_report(doc)
        second = M.render_report(_fresh_status())
        digest = M.status_digest(doc)
        self.assertIn(digest, first)
        self.assertRegex(digest, r"^[0-9a-f]{64}$")
        self.assertIn("Totals:", first)
        lines1 = [ln for ln in first.splitlines() if "digest" not in ln]
        lines2 = [ln for ln in second.splitlines() if "digest" not in ln]
        self.assertEqual(lines1, lines2)


if __name__ == "__main__":
    unittest.main()
