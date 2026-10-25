# SPDX-License-Identifier: Apache-2.0
"""Fresh-Hello ModuleRequest end-to-end acceptance scaffolding (UNRUN).

Fresh-Hello end-to-end command list (runs only inside the existing
admitted controller once the Haskell producer and Java writer land;
until then every end-to-end leg below skips cleanly):

  1. Fresh source: write a new Hello module with a changed greeting
     (never a cached/boot Hello) under the caller-owned temp root and
     record its bytes plus SHA-256.
  2. Request production: run the Haskell ModuleRequest producer on the
     fresh JSTG lowering to emit exactly one canonical
     `mplan-module-v2` request file (`request.json`).
  3. Java replay: run the mechanical Java writer on `request.json`
     (existing single-plan consumer plus fixed CodeABI boilerplate;
     no STG inference) to emit the finished module JAR.
  4. Copied standalone JAR assertions: copy (never link) the JAR to a
     second directory, launch it standalone twice, and assert both
     runs print exactly EXPECTED_GREETING with empty runtime stderr.
  5. Cleanup: remove every temp root, staged request, and copied JAR.

Proposed Make target (for the Makefile owner; NOT added here):

  .PHONY: accept-module-request-fresh-hello
  accept-module-request-fresh-hello:
  \tpython3 -B tests/e2e/test_native_module_request_pipeline.py -v

  The target must stay controller-bound: it runs the refusal-corpus leg
  purely, and the fresh-Hello leg only when GHC_JVM_NATIVE_PLAN_LEASED=1
  with the producer/writer bindings present; otherwise it skips.

Refusal-corpus leg (runs today): the JSON files under
tests/e2e/fixtures-module-request/ each pair with one EXPECTED refusal
substring below, mirroring native-hs/plan-model/ModuleRequestCheck.hs.
The harness loads them with pure json.load now and feeds each raw text
to run_validator_request() once the integrator wires validator file
input. Nothing here claims the end-to-end pipeline passes.
"""
from __future__ import annotations

import json
import os
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURE_DIR = ROOT / "tests" / "e2e" / "fixtures-module-request"

LEASE_VAR = "GHC_JVM_NATIVE_PLAN_LEASED"

EXPECTED_GREETING = b"Hello, fresh ModuleRequest!\n"

# Fixture filename -> expected validator refusal substring, mirroring
# the ModuleRequest decode/validate refusal shapes. The duplicate-key
# shape stays Haskell-side: JSON text cannot survive json.load with
# duplicates, so no fixture can carry it.
EXPECTED = {
    "bad-schema.json": "unexpected request.module_schema",
    "bad-coverage.json": "unexpected request.coverage",
    "extra-key.json": 'unknown key "zzz"',
    "missing-coverage.json": 'missing key "coverage"',
    "unknown-kind.json": 'unknown binding kind "worker"',
    "refused-under-full.json": "requires empty refused bindings",
}


def load_corpus() -> dict[str, tuple[str, object]]:
    """Purely load every refusal fixture; returns name -> (raw, parsed)."""
    corpus = {}
    for name in sorted(EXPECTED):
        path = FIXTURE_DIR / name
        raw = path.read_text(encoding="utf-8")
        corpus[name] = (raw, json.loads(raw))
    return corpus


def run_validator_request(raw: str) -> str:
    """Feed one raw request to the validator file-input runner.

    Integration point for the producer/writer lane: once the runner
    accepts file input, implement this helper to return the refusal
    message. Until then it skips so the corpus leg stays non-claiming.
    """
    raise unittest.SkipTest(
        "validator file-input runner not wired yet; corpus loads purely only"
    )


class ModuleRequestRefusalCorpus(unittest.TestCase):
    def test_corpus_loads_as_json(self) -> None:
        corpus = load_corpus()
        self.assertEqual(sorted(corpus), sorted(EXPECTED))
        for name, (raw, _doc) in corpus.items():
            self.assertTrue(raw, f"empty fixture: {name}")
            self.assertIn(EXPECTED[name][:8], EXPECTED[name])

    def test_corpus_refusals_once_runner_lands(self) -> None:
        if os.environ.get(LEASE_VAR) != "1":
            self.skipTest(
                "NOT ACCEPTANCE: existing admitted controller required "
                f"({LEASE_VAR}=1 unset); marker alone is not proof"
            )
        for name, (raw, _doc) in load_corpus().items():
            with self.subTest(fixture=name):
                refusal = run_validator_request(raw)
                self.assertIn(EXPECTED[name], refusal)


class FreshHelloModuleRequestPipeline(unittest.TestCase):
    def test_fresh_hello_end_to_end(self) -> None:
        if os.environ.get(LEASE_VAR) != "1":
            self.skipTest(
                "NOT ACCEPTANCE: existing admitted controller required "
                f"({LEASE_VAR}=1 unset); marker alone is not proof"
            )
        self.skipTest("producer/writer not landed: fresh-Hello run stays UNRUN")


if __name__ == "__main__":
    unittest.main()
