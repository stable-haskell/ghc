# SPDX-License-Identifier: Apache-2.0
"""Flagship simplex-chat kernel parity triad: ``+`` / ``-`` / regression.

Lane 28-6A wires the ``simplex-chat`` kernel parity slice through
``scripts/run_flagship_simplex_probe.py``: a real SMP/XFTP
state-machine + bounded STM ``TQueue`` loopback program plus masked
``throwTo`` teardown, compiled and executed under the pinned GHC 9.14
native oracle, with a byte-identical JVM leg whenever the
``jvm-unknown-java25-ghc`` toolchain is installed cleanly.

INV-QUAL-007 triad coverage in this file:

* regression: the pinned multi-seed stdout (exact per-seed count/sum
  lines plus the ``ok`` canary) replays byte-identical against
  ``EXPECTED_*`` pins and the pinned ``Main.hs`` SHA-256 provenance,
  reruns are deterministic, and the ``--check``/``--json`` CLI and
  status-document contract holds;
* positive (+): multi-seed stress across seeds 7/42/1337 with exact
  queue count/sum closed forms, per-seed framing/nonce pins, and masked
  async cancellation shutting down cleanly;
* negative (-): oversized frames, bad state transitions, nonce replay,
  and truncated payloads are each refused deterministically with zero
  crashes, and mutated sources/stdouts never compare equal.

The JVM differential leg is asserted honestly: byte-identical stdout
when the toolchain is present, otherwise an explicit skip record that
names the native-oracle-only evidence.
"""
from __future__ import annotations

import copy
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_simplex_probe as P


#: Module-level cache: one live probe run per test-session process.
_DOC_CACHE: dict | None = None
_PROBLEMS_CACHE: list[str] | None = None


def _fresh_status() -> tuple[dict, list[str]]:
    global _DOC_CACHE, _PROBLEMS_CACHE
    if _DOC_CACHE is None:
        doc, problems = P.collect_status()
        _DOC_CACHE = doc
        _PROBLEMS_CACHE = problems
    assert _DOC_CACHE is not None and _PROBLEMS_CACHE is not None
    return copy.deepcopy(_DOC_CACHE), list(_PROBLEMS_CACHE)


def _rec_by_key(doc: dict) -> dict[tuple[str, str], dict]:
    return {(r["probe"], r["backend"]): r for r in doc["probes"]}


#: Pinned per-seed stdout lines (queue sum closed form: 64*s*1000+2016).
EXPECTED_SEED_LINES = (
    b"seed=7 sm=CLOSED ack=16 queue count=64 sum=450016 "
    b"frames=16 nonceFinal=16",
    b"seed=42 sm=CLOSED ack=16 queue count=64 sum=2690016 "
    b"frames=16 nonceFinal=16",
    b"seed=1337 sm=CLOSED ack=16 queue count=64 sum=85570016 "
    b"frames=16 nonceFinal=16",
)

EXPECTED_OK_LINE = b"simplex-probe ok seeds=3"
EXPECTED_TEARDOWN_LINE = b"teardown=cancelled"

EXPECTED_REFUSAL_LINES = (
    b"refused:oversized",
    b"refused:bad-transition",
    b"refused:nonce-replay",
    b"refused:truncated",
    b"simplex-refusal ok refused=4",
)


class TestSimplexPositive(unittest.TestCase):
    """Positive (+) legs: multi-seed stress and masked cancellation."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.doc, cls.problems = _fresh_status()

    def test_no_live_problems(self) -> None:
        self.assertEqual(self.problems, [])

    def test_native_probe_passes_byte_identical(self) -> None:
        rec = _rec_by_key(self.doc)[("simplex-probe", "native")]
        self.assertEqual(rec["verdict"], "pass")
        self.assertEqual(rec["compile_rc"], 0)
        self.assertEqual(rec["run_rc"], 0)
        self.assertTrue(rec["stdout"])

    def test_multi_seed_stress_exact_sums(self) -> None:
        """All three seeds print exact count/sum closed forms (+)."""
        rec = _rec_by_key(self.doc)[("simplex-probe", "native")]
        lines = rec["stdout"].splitlines()
        for seed_line in EXPECTED_SEED_LINES:
            self.assertIn(seed_line.decode("utf-8"), lines)
        self.assertEqual(lines[-1], EXPECTED_OK_LINE.decode("utf-8"))

    def test_per_seed_framing_nonce_pins(self) -> None:
        """Strict framing/nonce evolution is pinned per seed (+)."""
        rec = _rec_by_key(self.doc)[("simplex-probe", "native")]
        self.assertIn(b"ack=16", rec["stdout"].encode("utf-8"))
        self.assertIn(b"frames=16 nonceFinal=16",
                      rec["stdout"].encode("utf-8"))
        self.assertIn(b"sm=CLOSED", rec["stdout"].encode("utf-8"))

    def test_masked_cancellation_clean_shutdown(self) -> None:
        """Scheduler throwTo teardown shuts the worker down cleanly (+)."""
        rec = _rec_by_key(self.doc)[("simplex-probe", "native")]
        lines = rec["stdout"].splitlines()
        self.assertIn(EXPECTED_TEARDOWN_LINE.decode("utf-8"), lines)

    def test_ok_canary_present(self) -> None:
        rec = _rec_by_key(self.doc)[("simplex-probe", "native")]
        self.assertTrue(
            rec["stdout"].encode("utf-8").endswith(
                EXPECTED_OK_LINE + b"\n"))

    def test_determinism_fresh_compile_rerun(self) -> None:
        """A fresh compile+run reproduces the pinned bytes exactly (+)."""
        rec = _rec_by_key(self.doc)[("simplex-probe", "native")]
        compiler, _version = P.resolve_oracle()
        self.assertIsNotNone(compiler)
        assert compiler is not None
        with tempfile.TemporaryDirectory() as tmp:
            rerun = P.run_leg(compiler, "simplex-probe", P.PROBE_HS,
                              P.EXPECTED_PROBE_STDOUT, Path(tmp), "native")
        self.assertEqual(rerun["verdict"], "pass")
        self.assertEqual(rerun["stdout"].encode("utf-8"),
                         rec["stdout"].encode("utf-8"))


class TestSimplexNegative(unittest.TestCase):
    """Negative (-) legs: corrupt inputs fail closed, never crash."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.doc, cls.problems = _fresh_status()

    def test_refusal_probe_passes(self) -> None:
        rec = _rec_by_key(self.doc)[("simplex-refusal", "native")]
        self.assertEqual(rec["verdict"], "pass")
        self.assertEqual(rec["compile_rc"], 0)
        self.assertEqual(rec["run_rc"], 0)

    def test_all_four_refusals_deterministic(self) -> None:
        """oversized / bad-transition / nonce-replay / truncated (-)."""
        rec = _rec_by_key(self.doc)[("simplex-refusal", "native")]
        self.assertEqual(rec["stdout"].encode("utf-8"),
                         P.EXPECTED_REFUSAL_STDOUT)
        lines = rec["stdout"].splitlines()
        for line in EXPECTED_REFUSAL_LINES:
            self.assertIn(line.decode("utf-8"), lines)

    def test_comparator_rejects_empty(self) -> None:
        """Empty stdout never matches, on either side (-)."""
        self.assertFalse(P.compare_stdout(b"", P.EXPECTED_PROBE_STDOUT))
        self.assertFalse(P.compare_stdout(P.EXPECTED_PROBE_STDOUT, b""))
        self.assertFalse(P.compare_stdout(b"", b""))

    def test_comparator_rejects_mutation(self) -> None:
        """One flipped byte breaks byte-identity (-)."""
        good = P.EXPECTED_PROBE_STDOUT
        bad = good[:-2] + b"4\n"
        self.assertNotEqual(good, bad)
        self.assertFalse(P.compare_stdout(good, bad))

    def test_mutated_source_diverges(self) -> None:
        """A tampered kernel no longer matches the pin (-)."""
        compiler, _version = P.resolve_oracle()
        self.assertIsNotNone(compiler)
        assert compiler is not None
        tampered = P.PROBE_HS.replace("seeds=3", "seeds=3-tampered")
        self.assertNotEqual(
            P.probe_source_sha(tampered), P.probe_source_sha(P.PROBE_HS))
        with tempfile.TemporaryDirectory() as tmp:
            rec = P.run_leg(compiler, "simplex-probe", tampered,
                            P.EXPECTED_PROBE_STDOUT, Path(tmp), "native")
        self.assertEqual(rec["verdict"], "fail")
        self.assertEqual(rec["detail"], "stdout-divergence")

    def test_tampered_sha_invalidates_document(self) -> None:
        """A stale/tampered probe source fails validation (-)."""
        doc, _problems = _fresh_status()
        doc["probes"][0]["source_sha256"] = "0" * 64
        self.assertTrue(P.validate_status(doc))


class TestSimplexRegression(unittest.TestCase):
    """Regression legs: pins, provenance, CLI/schema contract."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.doc, cls.problems = _fresh_status()

    def test_pinned_stdout_replay(self) -> None:
        """Native legs replay the pinned bytes exactly (regression)."""
        recs = _rec_by_key(self.doc)
        self.assertEqual(
            recs[("simplex-probe", "native")]["stdout"].encode("utf-8"),
            P.EXPECTED_PROBE_STDOUT)
        self.assertEqual(
            recs[("simplex-refusal", "native")]["stdout"].encode("utf-8"),
            P.EXPECTED_REFUSAL_STDOUT)

    def test_source_sha_provenance(self) -> None:
        """Records pin the exact compiled Main.hs bytes (regression)."""
        recs = _rec_by_key(self.doc)
        self.assertEqual(
            recs[("simplex-probe", "native")]["source_sha256"],
            P.probe_source_sha(P.PROBE_HS))
        self.assertEqual(
            recs[("simplex-refusal", "native")]["source_sha256"],
            P.probe_source_sha(P.REFUSAL_HS))

    def test_seeds_contract(self) -> None:
        self.assertEqual(self.doc["seeds"], [7, 42, 1337])

    def test_check_exit_zero_and_writes_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "simplex-status.json"
            self.assertEqual(
                P.main(["--check", "--json", str(target)]), 0)
            doc = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(P.validate_status(doc), [])

    def test_status_document_valid(self) -> None:
        self.assertEqual(P.validate_status(self.doc), [])
        self.assertEqual(self.doc["tool"], P.TOOL)
        self.assertEqual(self.doc["tool_version"], P.TOOL_VERSION)

    def test_compat_profile_names_contract(self) -> None:
        """INV-COMP-003 names the source/JSTG/RTS/JVM profiles."""
        compat = self.doc["compat"]
        self.assertEqual(compat["ghc_source_profile"], "stable-ghc-9.14")
        self.assertEqual(compat["jstg_abi"], "jstg-2.2-draft")
        self.assertEqual(compat["rts_abi"], "ghc-jvm-rts-0.4-draft")
        self.assertEqual(compat["jvm_version"], "25")

    def test_jvm_leg_honest(self) -> None:
        """JVM leg is byte-identical or an explicit named skip."""
        recs = _rec_by_key(self.doc)
        native = recs[("simplex-probe", "native")]["stdout"]
        for leg in ("simplex-probe", "simplex-refusal"):
            jvm = recs[(leg, "jvm")]
            if P.resolve_jvm_toolchain() is not None:
                self.assertEqual(jvm["verdict"], "pass")
                self.assertEqual(
                    jvm["stdout"],
                    recs[(leg, "native")]["stdout"],
                    f"JVM backend diverged on {leg}")
            else:
                self.assertEqual(jvm["verdict"], "skip")
                self.assertIn("native-oracle-only", jvm["detail"])
                self.assertIn(P.JVM_TOOLCHAIN_NAME, jvm["detail"])
        self.assertTrue(native)


if __name__ == "__main__":
    unittest.main()
