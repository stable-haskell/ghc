# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic persisted-sample codec checks; no process observation or IO."""

from __future__ import annotations

import copy
import json
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
from process_sample_codec import (  # noqa: E402
    SampleCodecError, decode_sample, encode_sample, new_state,
)


def process(pid=7, start="birth-A", command="abc"):
    # Command deliberately is not last: replacement must preserve its position.
    return {"pid": pid, "command": command, "ppid": 1, "pgid": 7,
            "rss_bytes": 1024, "start": start, "extra": {"opaque": [1, False, None]}}


def sample(*processes):
    return {"monotonic": 1.25, "owned_rss_bytes": 1024, "processes": list(processes),
            "observer_extra": ["unchanged", {"x": 3}]}


class ProcessSampleCodecTests(unittest.TestCase):
    def test_exact_full_then_reference_encoding(self):
        original = sample(process())
        encoded, state = encode_sample(original, new_state())
        self.assertEqual(encoded, {**original, "_process_sample_codec": 1})
        encoded_again, _ = encode_sample(original, state)
        expected_process = process()
        expected_process = {("_command_ref" if key == "command" else key):
                            ("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                             if key == "command" else value)
                            for key, value in expected_process.items()}
        self.assertEqual(encoded_again, {**sample(expected_process), "_process_sample_codec": 1})
        self.assertEqual(list(encoded_again["processes"][0]),
                         ["pid", "_command_ref", "ppid", "pgid", "rss_bytes", "start", "extra"])

    def test_roundtrip_preserves_all_fields_values_and_order(self):
        original = sample(process(), process(9, "other", "worker"))
        original["monotonic"] = 2.0000000001
        original["processes"][1]["rss_bytes"] = 987654321
        before = copy.deepcopy(original)
        enc_state, dec_state = new_state(), new_state()
        for _ in range(3):
            encoded, enc_state = encode_sample(original, enc_state)
            wire = json.loads(json.dumps(encoded, ensure_ascii=True))
            decoded, dec_state = decode_sample(wire, dec_state)
            self.assertEqual(decoded, original)
            self.assertEqual(list(decoded), list(original))
            for actual, expected in zip(decoded["processes"], original["processes"]):
                self.assertEqual(list(actual), list(expected))
        self.assertEqual(original, before)
        self.assertEqual(enc_state, dec_state)

    def test_exec_change_is_full_and_old_reference_refuses(self):
        first = sample(process(command="first"))
        old_encoded, state = encode_sample(first, {})
        old_reference, _ = encode_sample(first, state)
        changed = sample(process(command="second"))
        encoded, state = encode_sample(changed, state)
        self.assertEqual(encoded["processes"][0]["command"], "second")
        _, decoder = decode_sample(old_encoded, {})
        _, decoder = decode_sample(encoded, decoder)
        with self.assertRaisesRegex(SampleCodecError, "does not match"):
            decode_sample(old_reference, decoder)
        reference, _ = encode_sample(changed, state)
        self.assertEqual(decode_sample(reference, decoder)[0], changed)

    def test_pid_reuse_and_equal_commands_on_different_identities_are_full(self):
        _, state = encode_sample(sample(process()), {})
        for p in [process(7, "birth-B"), process(8, "birth-A")]:
            encoded, _ = encode_sample(sample(p), state)
            self.assertEqual(encoded["processes"][0], p)
        reference, _ = encode_sample(sample(process()), state)
        reference["processes"][0]["start"] = "birth-B"
        with self.assertRaisesRegex(SampleCodecError, "dangling"):
            decode_sample(reference, state)

    def test_empty_unicode_controls_and_surrogate_commands(self):
        for command in ["", "ghc λ 雪 😀", "a\n\t\0\\\"b", "escaped-\ud800"]:
            with self.subTest(command=ascii(command)):
                row = sample(process(command=command))
                first, state = encode_sample(row, {})
                second, _ = encode_sample(row, state)
                _, decoder = decode_sample(first, {})
                self.assertEqual(decode_sample(second, decoder)[0], row)

    def test_legacy_rows_remain_full_and_seed_dictionary(self):
        row = sample(process())
        row["processes"][0]["_command_ref"] = "legacy opaque metadata"
        decoded, state = decode_sample(row, {})
        self.assertEqual(decoded, row)
        self.assertEqual(list(decoded["processes"][0]), list(row["processes"][0]))
        with self.assertRaisesRegex(SampleCodecError, "reserved command"):
            encode_sample(row, state)
        plain = sample(process())
        _, state = decode_sample(plain, {})
        encoded, _ = encode_sample(plain, state)
        self.assertEqual(decode_sample(encoded, state)[0], plain)

    def test_inputs_and_state_unchanged_on_success_or_late_refusal(self):
        state = {(7, "birth-A"): "abc"}
        row = sample(process(), process(8, "B", 42))
        original_state, original_row = copy.deepcopy(state), copy.deepcopy(row)
        for operation in [encode_sample, decode_sample]:
            with self.assertRaises(SampleCodecError):
                operation(row, state)
            self.assertEqual(state, original_state)
            self.assertEqual(row, original_row)
        encoded, new = encode_sample(sample(process()), state)
        self.assertIsNot(new, state)
        self.assertIsNot(encoded["processes"][0], row["processes"][0])

    def test_unknown_or_invalid_version_refuses(self):
        for version in [0, 2, True, "1", None]:
            with self.subTest(version=version):
                row = sample(process())
                row["_process_sample_codec"] = version
                with self.assertRaisesRegex(SampleCodecError, "unknown"):
                    decode_sample(row, {})
                with self.assertRaisesRegex(SampleCodecError, "reserved sample"):
                    encode_sample(row, {})

    def test_dangling_wrong_identity_hash_and_ambiguous_reference_refuse(self):
        _, state = encode_sample(sample(process()), {})
        reference, _ = encode_sample(sample(process()), state)
        with self.assertRaisesRegex(SampleCodecError, "dangling"):
            decode_sample(reference, {})
        for digest in ["0" * 64, "A" * 64, "0" * 63, 1, None]:
            changed = copy.deepcopy(reference)
            changed["processes"][0]["_command_ref"] = digest
            with self.subTest(digest=digest), self.assertRaises(SampleCodecError):
                decode_sample(changed, state)
        changed = copy.deepcopy(reference)
        changed["processes"][0]["command"] = "abc"
        with self.assertRaisesRegex(SampleCodecError, "both"):
            decode_sample(changed, state)

    def test_invalid_identity_command_container_and_state_refuse(self):
        invalid = [process(pid=True), process(pid=0), process(pid=-1), process(pid="7"),
                   process(start=""), process(start=" "), process(start=None),
                   process(start="a\0b"), process(command=None), {"pid": 1}]
        for value in invalid:
            for operation in [encode_sample, decode_sample]:
                with self.subTest(value=value), self.assertRaises(SampleCodecError):
                    operation(sample(value), {})
        for row in [None, [], {}, {"processes": None}, {"processes": [None]},
                    {"processes": [], 1: "not a JSON key"}]:
            for operation in [encode_sample, decode_sample]:
                with self.subTest(row=row), self.assertRaises(SampleCodecError):
                    operation(row, {})
        for state in [None, [], {"7@birth-A": "abc"}, {(True, "A"): "abc"}, {(7, "A"): 1}]:
            for operation in [encode_sample, decode_sample]:
                with self.subTest(state=state), self.assertRaises(SampleCodecError):
                    operation(sample(), state)

    def test_empty_samples_and_dictionary_isolation(self):
        self.assertEqual(decode_sample(encode_sample(sample(), {})[0], {})[0], sample())
        _, log_one = encode_sample(sample(process()), {})
        full, log_two = encode_sample(sample(process()), {})
        self.assertIn("command", full["processes"][0])
        log_two[(7, "birth-A")] = "different"
        self.assertEqual(log_one[(7, "birth-A")], "abc")


if __name__ == "__main__":
    unittest.main()
