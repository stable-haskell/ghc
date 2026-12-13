#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for fixtures245: native-pipeline producer pins ghc-jvm-link v2 -> v3.

Regression: producer-output assertions in tests/e2e/test_native_*_pipeline.py
pinned the emitted .link.json version at 2 while the unified compiler
producer (LinkMetadata.linkVersion, def3d7d3a) emits 3; the direct form
link["version"] == 2 in test_native_int_tail_call_pipeline.py was the exact
missed reproducer a tuple-only bump would leave behind. Both forms failed
before this fix and pass after.
Positive (+): every producer pin across the owned pipeline corpus equals
the producer version parsed from LinkMetadata.hs (exactly 43 pins).
Negative (-): the real prune consumer refuses v2/v4/string/missing link
versions closed, synthetic v2/v4/quoted pins do not satisfy the pin check,
and the unrelated JSTG "2.2-draft" document pin stays frozen (no blanket
version replace). Synthetic builder dicts ("version": 2) are a deliberate
freeze outside this slice's producer-assertion ownership.
"""
from __future__ import annotations
import glob, importlib.util, io, re, unittest, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TUPLE_RE = re.compile(r'''["']ghc-jvm-link["'],\s*(\d+),''')
DIRECT_RE = re.compile(r'''link\["version"\],\s*(\d+)\)''')
ABI = "ghc-jvm-rts-0.4-draft"


def producer_version() -> int:
    text = (ROOT / "native-hs/driver/LinkMetadata.hs").read_text(encoding="utf-8")
    match = re.search(r"^linkVersion = (\d+)$", text, re.M)
    assert match, "LinkMetadata.linkVersion not found"
    return int(match.group(1))


def producer_pins(text: str) -> list[str]:
    return TUPLE_RE.findall(text) + DIRECT_RE.findall(text)


def pin_ok(text: str) -> bool:
    pins = producer_pins(text)
    return len(pins) == 1 and pins[0] == str(producer_version())


def load_prune():
    path = ROOT / "scripts/prune_executable_metadata.py"
    spec = importlib.util.spec_from_file_location("prune_executable_metadata245", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def program_jar(prune, link_doc: dict) -> bytes:
    entry = {"declaring_module": "Main",
             "entry": {"entity": "binding", "module": ":Main", "name": "main",
                       "ns": "v", "unit": "main"},
             "io": True, "schema": 1}
    stream = io.BytesIO()
    with zipfile.ZipFile(stream, "w") as archive:
        archive.writestr(prune.ENTRY_PATH, prune._canonical(entry).encode())
        archive.writestr("hs/main/Main.link.json",
                          prune._canonical(link_doc).encode())
    return stream.getvalue()


class Fixtures245TriadTest(unittest.TestCase):
    def test_regression_exact_v2_producer_pins_now_match_producer(self):
        # Tuple form (algebraic_tree) and direct form (int_tail_call) both
        # pinned 2 pre-fix against producer 3; each failed then, passes now.
        self.assertEqual(producer_version(), 3)
        tree = (ROOT / "tests/e2e/test_native_algebraic_tree_pipeline.py").read_text(encoding="utf-8")
        tail = (ROOT / "tests/e2e/test_native_int_tail_call_pipeline.py").read_text(encoding="utf-8")
        self.assertTrue(pin_ok(tree), "tuple producer pin must equal producer version 3")
        self.assertTrue(pin_ok(tail), "direct link[version] producer pin must equal 3")

    def test_positive_all_producer_pins_equal_linkmetadata_version(self):
        pins = []
        for path in sorted(glob.glob(str(ROOT / "tests/e2e/test_native_*_pipeline.py"))):
            pins.extend(producer_pins(Path(path).read_text(encoding="utf-8")))
        self.assertEqual(len(pins), 43, "producer pin census changed; recount before trusting")
        self.assertTrue(all(pin == str(producer_version()) for pin in pins), pins)

    def test_negative_prune_consumer_refuses_non_v3_closed(self):
        prune = load_prune()
        base = {"format": "ghc-jvm-link", "version": 3, "rts_abi": ABI,
                "unit": "main", "module": "Main", "class": "hs/main/Main",
                "bindings": []}
        missing = {key: value for key, value in base.items() if key != "version"}
        for doc in (dict(base, version=2), dict(base, version=4),
                    dict(base, version="3"), missing):
            with self.subTest(version=doc.get("version", "<missing>")):
                with self.assertRaises(prune.PruneError) as caught:
                    prune._read_program(program_jar(prune, doc))
                self.assertIn("expected ghc-jvm-link version 3", str(caught.exception))

    def test_negative_synthetic_pins_and_frozen_unrelated_version(self):
        for snippet in ('("ghc-jvm-link", 2, "main", "Main")',
                        '("ghc-jvm-link", 4, "main", "Main")',
                        '("ghc-jvm-link", "3", "main", "Main")',
                        'assertEqual(link["version"], 2)'):
            with self.subTest(snippet=snippet):
                self.assertFalse(pin_ok(snippet), snippet)
        tree = (ROOT / "tests/e2e/test_native_algebraic_tree_pipeline.py").read_text(encoding="utf-8")
        self.assertIn('"2.2-draft"', tree, "unrelated JSTG document pin must stay frozen")


if __name__ == "__main__":
    unittest.main()
