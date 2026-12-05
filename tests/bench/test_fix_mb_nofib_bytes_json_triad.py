# SPDX-License-Identifier: Apache-2.0
"""P0 triad for the job-1338 ``bytes is not JSON serializable`` crash.

``scripts/run_multibackend_nofib.py`` built its receipt ``campaign``
dict from raw ``subprocess`` fork outputs. When a cell closed
``blocked`` after fork 0 had already stored ``record["_native_stdout"]``
/ ``record["_target_stdout"]`` as ``bytes``, the early ``_blocked``
return skipped the ``pop`` and ``json.dumps(campaign)`` raised
``TypeError: Object of type bytes is not JSON serializable`` at the
receipt write.

Triad (INV-QUAL-007):

* Regression: a campaign payload carrying raw fork-stdout ``bytes``
  (the job-1338 shape) fails plain ``json.dumps`` with ``TypeError``
  and serializes cleanly through the driver's ``_jsonable`` +
  ``default=_json_default`` path.
* Positive (+): valid UTF-8 ``bytes`` / ``bytearray`` / ``memoryview``
  (tails, errors, notes, nested records, ``Path`` values) normalize
  to their exact decoded strings and round-trip through JSON.
* Negative (-): malformed / invalid-UTF-8 bytes (truncated
  multi-byte sequences, lone surrogates-era ``0xff``/``0xfe``,
  ``bytes`` dict keys) decode with ``errors="replace"`` -- clean
  ``str`` output, never a crash.
"""

from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS_DIR = ROOT / "scripts"
if str(SCRIPTS_DIR) not in sys.path:
    sys.path.insert(0, str(SCRIPTS_DIR))

import run_multibackend_nofib as mb_nofib  # noqa: E402


def _job1338_campaign() -> dict:
    """Blocked-cell campaign in the exact job-1338 crashing shape."""
    return {
        "schema": mb_nofib.RECEIPT_SCHEMA,
        "campaign": mb_nofib.CAMPAIGN,
        "backend": "clr-net10",
        "results": [
            {
                "benchmark": "spectral/probe",
                "category": "spectral",
                "backend": "clr-net10",
                "native_runs": [{"fork": 0, "error": "launch-failed"}],
                "target_runs": [{"fork": 0, "error": "launch-failed"}],
                "_native_stdout": b"native out\n",
                "_target_stdout": b"target out\n",
                "stdout_tail": b"tail bytes\n",
                "stderr_tail": b"err bytes\n",
                "error": b"raw error bytes",
                "note": b"raw note bytes",
            }
        ],
    }


class RegressionBytesJsonTests(unittest.TestCase):
    def test_raw_bytes_campaign_crashes_plain_dumps(self) -> None:
        campaign = _job1338_campaign()
        with self.assertRaises(TypeError):
            json.dumps(campaign, indent=2)

    def test_normalized_campaign_serializes(self) -> None:
        campaign = _job1338_campaign()
        normalized = mb_nofib._jsonable(campaign)
        text = json.dumps(
            normalized, indent=2, default=mb_nofib._json_default)
        payload = json.loads(text)
        record = payload["results"][0]
        self.assertEqual(record["_native_stdout"], "native out\n")
        self.assertEqual(record["_target_stdout"], "target out\n")
        self.assertEqual(record["stdout_tail"], "tail bytes\n")
        self.assertEqual(record["stderr_tail"], "err bytes\n")

    def test_default_guard_catches_residual_bytes(self) -> None:
        text = json.dumps({"x": b"late bytes"},
                          default=mb_nofib._json_default)
        self.assertEqual(json.loads(text), {"x": "late bytes"})


class PositiveBytesNormalizationTests(unittest.TestCase):
    def test_valid_utf8_bytes_decode_exactly(self) -> None:
        self.assertEqual(mb_nofib._jsonable(b"hello\n"), "hello\n")
        self.assertEqual(mb_nofib._jsonable("plain"), "plain")
        self.assertEqual(mb_nofib._jsonable(42), 42)
        self.assertIsNone(mb_nofib._jsonable(None))

    def test_bytearray_memoryview_and_path(self) -> None:
        self.assertEqual(
            mb_nofib._jsonable(bytearray(b"abc")), "abc")
        self.assertEqual(
            mb_nofib._jsonable(memoryview(b"xyz")), "xyz")
        self.assertEqual(
            mb_nofib._jsonable(Path("a/b.json")), "a/b.json")

    def test_nested_campaign_envelope_round_trips(self) -> None:
        campaign = {
            "results": [
                {"stdout_tail": b"ok",
                 "seeded_canary": {"note": b"canary passed"},
                 "native_runs": [{"fork": 0, "wall_ms": 1.5}]},
            ],
            "provenance": {"same_argv": True},
        }
        text = json.dumps(mb_nofib._jsonable(campaign),
                          default=mb_nofib._json_default)
        payload = json.loads(text)
        self.assertEqual(payload["results"][0]["stdout_tail"], "ok")
        self.assertEqual(
            payload["results"][0]["seeded_canary"]["note"],
            "canary passed")


class NegativeMalformedBytesTests(unittest.TestCase):
    def test_invalid_utf8_never_crashes(self) -> None:
        for bad in (b"\xff\xfe binary \x00 noise",
                    b"truncated \xe2\x82",
                    b"\x80\x81\x82",
                    bytes(range(256))):
            with self.subTest(bad=bad):
                value = mb_nofib._jsonable(bad)
                self.assertIsInstance(value, str)
                json.dumps({"v": value},
                           default=mb_nofib._json_default)

    def test_malformed_bytes_in_record_fields(self) -> None:
        record = {"benchmark": "imaginary/x",
                  "error": b"\xff boom",
                  "note": b"ok \xe2\x82 end",
                  "stdout_tail": bytes(range(256))}
        normalized = mb_nofib._jsonable(record)
        text = json.dumps(normalized,
                          default=mb_nofib._json_default)
        payload = json.loads(text)
        self.assertIsInstance(payload["error"], str)
        self.assertIn("\ufffd", payload["error"])
        self.assertIsInstance(payload["stdout_tail"], str)

    def test_bytes_dict_keys_decode(self) -> None:
        normalized = mb_nofib._jsonable({b"key": b"value"})
        self.assertEqual(normalized, {"key": "value"})
        json.dumps(normalized, default=mb_nofib._json_default)


if __name__ == "__main__":
    unittest.main()
