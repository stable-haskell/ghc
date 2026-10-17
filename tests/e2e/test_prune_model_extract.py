#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Extractor tests: synthetic-zip MODEL shape, determinism, golden bytes.

Static legs (run anywhere, stdlib only, no GHC/java execution) build a
synthetic program JAR with stdlib ``zipfile`` and drive the committed
``scripts/derive_prune_model.py`` extractor as a subprocess:

- payload rows carry the exact size/CRC/compression observed live via
  ``zipfile`` (and no content claims: fixed key set only);
- bindings/static_defs metadata records (roots/refs/statics, compact
  ``m<N>`` labels) match the fixture's manifest graph;
- two extractor runs are byte-identical (determinism);
- one MODEL is byte-identical to the embedded golden (source/dest paths
  normalized to fixed tokens; the golden carries no timestamps);
- absent opt-in JAR input LOUD-SKIPS (exit 0, SKIP notice);
- a corrupt JAR is loudly refused (exit 1).

Decide-binary legs run ONLY in one integration leased batch, gated on
``PRUNE_MODEL_EXTRACT_LEASED=1`` plus ``PRUNE_DECIDE_BIN`` pointing at a
prebuilt ``PruneCoreCheck`` binary (no GHC/java execution here either:
the binary arrives prebuilt); otherwise they LOUD-SKIP naming the
explicit BLOCKED-ON-SHARED piece. A skip is NOT acceptance.

Written with stdlib ``unittest`` so ``make e2e`` (unittest discovery)
picks it up with no extra test dependency.
"""
from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EXTRACTOR = ROOT / "scripts" / "derive_prune_model.py"

LEASE_VAR = "PRUNE_MODEL_EXTRACT_LEASED"
DECIDE_BIN_VAR = "PRUNE_DECIDE_BIN"
DECIDE_TIMEOUT = 300

MAIN_ID = {"entity": "binding", "module": ":Main", "name": "main",
           "ns": "v", "unit": "main"}
HELPER_ID = {"entity": "binding", "module": "Main", "name": "helper",
             "ns": "v", "unit": "main"}
CACHE_ID = {"entity": "binding", "module": "Main", "name": "cache",
            "ns": "v", "unit": "main"}

PAYLOAD_CLASS = b"\xca\xfe\xba\xbe\x00\x00\x00\x19FAKE-CLASS-BYTES-MAIN"
PAYLOAD_RES = b"hello resource\n"

ENTRY_DOC = {"declaring_module": "Main", "entry": MAIN_ID,
             "io": True, "schema": 1}
LINK_DOC = {
    "bindings": [
        {"id": MAIN_ID, "kind": "fun", "refs": [HELPER_ID]},
        {"id": HELPER_ID, "kind": "fun", "refs": []},
    ],
    "constructors": [],
    "format": "ghc-jvm-link",
    "module": "Main",
    "rts_abi": "test-abi",
    "static_defs": [{"args": [], "id": CACHE_ID}],
    "version": 2,
}

# Frozen from a verified extractor run: payload size/CRC rows below were
# cross-checked against live ``zipfile`` observations before freezing.
GOLDEN = """{
  "aliases": [],
  "dest": "DEST",
  "entries": [
    {
      "compressed": true,
      "crc": 2670276323,
      "crcOk": true,
      "kind": "payload",
      "name": "META-INF/ghcjvm/entry.json",
      "size": 131
    },
    {
      "compressed": false,
      "crc": 1219235462,
      "crcOk": true,
      "kind": "payload",
      "name": "Main.link.json",
      "size": 499
    },
    {
      "compressed": true,
      "crc": 3122159750,
      "crcOk": true,
      "kind": "payload",
      "name": "Main.class",
      "size": 29
    },
    {
      "compressed": false,
      "crc": 1204584029,
      "crcOk": true,
      "kind": "payload",
      "name": "data/resource.txt",
      "size": 15
    },
    {
      "compressed": false,
      "crc": 0,
      "crcOk": true,
      "kind": "binding",
      "name": "m1",
      "size": 0
    },
    {
      "compressed": false,
      "crc": 0,
      "crcOk": true,
      "kind": "binding",
      "name": "m2",
      "size": 0
    },
    {
      "compressed": false,
      "crc": 0,
      "crcOk": true,
      "kind": "static",
      "name": "m3",
      "size": 0
    }
  ],
  "refs": [
    [
      "m1",
      [
        "m2"
      ]
    ],
    [
      "m2",
      []
    ]
  ],
  "roots": [
    "m1"
  ],
  "source": "SOURCE",
  "statics": [
    [
      "m3",
      []
    ]
  ],
  "unkeyable_static_defs": 0
}
"""


def canon(doc: object) -> bytes:
    """Canonical JSON subset matching the oracle's renderer for this shape."""
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


def build_synthetic_jar(path: Path) -> None:
    with zipfile.ZipFile(path, "w") as archive:
        archive.writestr("META-INF/ghcjvm/entry.json", canon(ENTRY_DOC),
                         compress_type=zipfile.ZIP_DEFLATED)
        archive.writestr("Main.link.json", canon(LINK_DOC),
                         compress_type=zipfile.ZIP_STORED)
        archive.writestr("Main.class", PAYLOAD_CLASS,
                         compress_type=zipfile.ZIP_DEFLATED)
        archive.writestr("data/resource.txt", PAYLOAD_RES,
                         compress_type=zipfile.ZIP_STORED)


def run_extractor(*args: str, env: dict[str, str] | None = None) -> "subprocess.CompletedProcess[str]":
    merged = dict(os.environ)
    if env is not None:
        merged.update(env)
    return subprocess.run(
        [sys.executable, str(EXTRACTOR), *args],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, env=merged,
    )


def decide_lease() -> Path:
    """Prebuilt decide binary, or LOUD-SKIP naming the BLOCKED-ON-SHARED piece."""
    if os.environ.get(LEASE_VAR) != "1":
        raise unittest.SkipTest(
            f"LOUD SKIP: {LEASE_VAR}!=1; decide-binary parity legs run only "
            "in the integrator leased batch (BLOCKED-ON-SHARED: prebuilt "
            "PruneCoreCheck binary via PRUNE_DECIDE_BIN)"
        )
    raw = os.environ.get(DECIDE_BIN_VAR)
    if not raw or not Path(raw).is_file():
        raise unittest.SkipTest(
            f"LOUD SKIP: {DECIDE_BIN_VAR} names no prebuilt PruneCoreCheck "
            "binary (BLOCKED-ON-SHARED: integrator-owned binary build; "
            "no GHC execution in this lane)"
        )
    return Path(raw)


class PruneModelExtractTest(unittest.TestCase):
    """Static legs: synthetic-zip shape, determinism, golden, skip/refuse."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="prune-model-extract-"))
        cls.jar = (cls.work / "synth.jar").resolve()
        cls.dest = cls.work / "synth.pruned.jar"
        cls.model_path = cls.work / "MODEL.json"
        build_synthetic_jar(cls.jar)
        proc = run_extractor("--program", str(cls.jar),
                             "--out", str(cls.model_path),
                             "--dest", str(cls.dest))
        if proc.returncode != 0:
            raise AssertionError(
                f"extractor failed on synthetic jar: rc={proc.returncode}\n"
                f"{proc.stdout}\n{proc.stderr}")
        cls.model = json.loads(cls.model_path.read_text())
        cls.model_bytes = cls.model_path.read_bytes()

    def test_payload_rows_match_live_zip_observation(self) -> None:
        observed = {}
        with zipfile.ZipFile(self.jar) as archive:
            for info in archive.infolist():
                if not info.is_dir():
                    observed[info.filename] = info
        payload_rows = [e for e in self.model["entries"]
                        if e["kind"] == "payload"]
        self.assertEqual({e["name"] for e in payload_rows}, set(observed),
                         "payload rows must name every ZIP payload, nothing else")
        for row in payload_rows:
            # No class-byte claims: metadata keys only, never content.
            self.assertEqual(set(row),
                             {"name", "kind", "size", "crc", "compressed", "crcOk"})
            info = observed[row["name"]]
            self.assertEqual(row["size"], info.file_size, row["name"])
            self.assertEqual(row["crc"], info.CRC, row["name"])
            self.assertEqual(row["compressed"],
                             info.compress_type != zipfile.ZIP_STORED,
                             row["name"])
            self.assertTrue(row["crcOk"], row["name"])
        print(f"payload HARD ok: {len(payload_rows)} rows match live ZIP metadata")

    def test_metadata_records_match_fixture_graph(self) -> None:
        self.assertEqual(self.model["roots"], ["m1"])
        self.assertEqual(self.model["refs"], [["m1", ["m2"]], ["m2", []]])
        self.assertEqual(self.model["statics"], [["m3", []]])
        by_kind = {}
        for entry in self.model["entries"]:
            by_kind.setdefault(entry["kind"], []).append(entry["name"])
        self.assertEqual(sorted(by_kind["binding"]), ["m1", "m2"])
        self.assertEqual(by_kind["static"], ["m3"])
        self.assertEqual(self.model["aliases"], [])
        self.assertEqual(self.model["unkeyable_static_defs"], 0)
        print("metadata HARD ok: roots/refs/statics match fixture graph")

    def test_determinism_double_run(self) -> None:
        again = self.work / "MODEL-again.json"
        proc = run_extractor("--program", str(self.jar),
                             "--out", str(again),
                             "--dest", str(self.dest))
        self.assertEqual(proc.returncode, 0, f"rerun failed:\n{proc.stdout}\n{proc.stderr}")
        self.assertEqual(again.read_bytes(), self.model_bytes,
                         "extractor output differs across runs")
        print(f"determinism HARD ok: {len(self.model_bytes)} identical bytes")

    def test_golden_model_bytes(self) -> None:
        text = self.model_bytes.decode("utf-8")
        normalized = text.replace(str(self.jar), "SOURCE").replace(
            str(self.dest), "DEST")
        self.assertEqual(normalized, GOLDEN, "MODEL bytes drifted from golden")
        print(f"golden HARD ok: {len(self.model_bytes)} bytes match")

    def test_absent_opt_in_jar_loud_skip(self) -> None:
        env = dict(os.environ)
        env.pop("PRUNE_REAL_JAR", None)
        missing = self.work / "does-not-exist.jar"
        proc = run_extractor("--program", str(missing),
                             "--out", str(self.work / "skip.json"), env=env)
        self.assertEqual(proc.returncode, 0, "opt-in skip must exit 0")
        self.assertIn("SKIP", proc.stdout, "skip must be loud on stdout")
        proc2 = run_extractor("--out", str(self.work / "skip2.json"), env=env)
        self.assertEqual(proc2.returncode, 0, "env-absent skip must exit 0")
        self.assertIn("SKIP", proc2.stdout, "env-absent skip must be loud")
        print("opt-in SKIP ok: absent JAR loud-skips with exit 0")

    def test_corrupt_jar_loud_refusal(self) -> None:
        corrupt = self.work / "corrupt.jar"
        corrupt.write_bytes(b"not a zip at all")
        proc = run_extractor("--program", str(corrupt),
                             "--out", str(self.work / "corrupt.json"))
        self.assertNotEqual(proc.returncode, 0, "corrupt JAR must fail")
        self.assertIn("refused", proc.stderr.lower(),
                      "corrupt JAR refusal must be loud")
        print("corrupt-jar HARD ok: refused loudly")


class PruneModelDecideParityTest(unittest.TestCase):
    """Leased legs: extracted MODEL through the prebuilt decide binary."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = decide_lease()
        cls.work = Path(tempfile.mkdtemp(prefix="prune-model-parity-"))
        cls.jar = (cls.work / "synth.jar").resolve()
        cls.model_path = cls.work / "MODEL.json"
        build_synthetic_jar(cls.jar)
        proc = run_extractor("--program", str(cls.jar),
                             "--out", str(cls.model_path),
                             "--dest", str(cls.work / "synth.pruned.jar"))
        if proc.returncode != 0:
            raise AssertionError(f"extractor failed: rc={proc.returncode}\n{proc.stdout}\n{proc.stderr}")

    def _decide(self, model: Path) -> "subprocess.CompletedProcess[str]":
        return subprocess.run(
            [str(self.binary), "--decide", str(model)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=DECIDE_TIMEOUT,
        )

    def test_decide_accepts_extracted_model(self) -> None:
        proc = self._decide(self.model_path)
        self.assertEqual(proc.returncode, 0,
                         f"decide refused extracted model:\n{proc.stdout}\n{proc.stderr}")
        verdict = json.loads(proc.stdout)
        self.assertEqual(verdict.get("status"), "decided")
        decisions = {d["name"]: d for d in verdict["decisions"]}
        self.assertEqual(decisions["m1"]["reason"], "root-member")
        self.assertTrue(decisions["m1"]["keep"])
        self.assertEqual(decisions["m2"]["reason"], "transitively-reachable")
        self.assertTrue(decisions["m2"]["keep"])
        self.assertEqual(decisions["m3"]["reason"], "unreachable-from-roots")
        self.assertFalse(decisions["m3"]["keep"])
        for name in ("META-INF/ghcjvm/entry.json", "Main.link.json",
                     "Main.class", "data/resource.txt"):
            self.assertTrue(decisions[name]["keep"], f"payload dropped: {name}")
            self.assertEqual(decisions[name]["reason"], "payload-byte-identical")
        print(f"decide PARITY ok: {len(decisions)} verdicts, metadata-only holds")

    def test_decide_bad_crc_copy_refuses(self) -> None:
        bad_path = self.work / "MODEL-badcrc.json"
        bad_model = json.loads(self.model_path.read_text())
        bad_model["entries"][2]["crcOk"] = False
        bad_name = bad_model["entries"][2]["name"]
        bad_path.write_text(json.dumps(bad_model))
        proc = self._decide(bad_path)
        self.assertEqual(proc.returncode, 1,
                         f"bad-CRC model not refused: rc={proc.returncode}\n{proc.stdout}")
        verdict = json.loads(proc.stdout)
        self.assertEqual(verdict.get("status"), "refused")
        self.assertIn(bad_name, verdict.get("refusal", ""))
        print(f"bad-CRC PARITY ok: refused, names {bad_name}")


if __name__ == "__main__":
    unittest.main()
