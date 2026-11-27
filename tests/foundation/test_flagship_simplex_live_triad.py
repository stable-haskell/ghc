# SPDX-License-Identifier: Apache-2.0
"""Flagship simplex-chat live parity triad: ``+`` / ``-`` / regression.

Lane flagship-apps (``flag-simplex``, P2) wires end-to-end JVM execution
for the remaining ``simplex-chat`` runtime pillars through
``scripts/run_flagship_simplex_probe.py`` v2.0: SMP/XFTP state machines,
STM/async delivery, strict canonical framing, ``aeson``-shape JSON and
``attoparsec``-shape streaming conformance, deterministic
encrypted-frame / SQLite-journal persistence simulation, masked async
cancellation, and the verified pure+FFM libsodium/SQLite contract
(``INV-FFI-001`` pure-simulation default, ``INV-FFI-002`` exact
allowlist, explicit profile classification).

INV-QUAL-007 triad coverage in this file:

* regression: the pinned multi-seed stdout of all four legs replays
  byte-identical against the ``EXPECTED_*`` pins and the pinned
  ``Main.hs`` SHA-256 provenance, the status schema (seeds, tool
  version, FFM section, totals) holds, and reruns are deterministic;
* positive (+): live native vs JVM differential execution with
  byte-identical stdout across seeds, the FFM/bounded-resource
  handshake verifies, and the loopback SMP/XFTP trace is valid;
* negative (-): truncated frames, tampered MAC/nonce tags, out-of-order
  state transitions, non-allowlisted FFM symbols, and invalid
  ``--seed`` inputs all fail closed deterministically with zero
  crashes, and mutated sources/stdouts never compare equal.

The JVM differential legs are asserted honestly: byte-identical stdout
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


#: Pinned per-seed loopback lines (two-peer exchange + sims).
EXPECTED_LOOPBACK_LINES = (
    b"seed=7 loopback a2b=8 b2a=8 json=ok stream=ok "
    b"journal=16 replay=ok enc=ok",
    b"seed=42 loopback a2b=8 b2a=8 json=ok stream=ok "
    b"journal=16 replay=ok enc=ok",
    b"seed=1337 loopback a2b=8 b2a=8 json=ok stream=ok "
    b"journal=16 replay=ok enc=ok",
)

EXPECTED_LOOPBACK_OK = b"simplex-loopback ok seeds=3"

#: Pinned FFM handshake lines (pure-simulation contract).
EXPECTED_FFM_LINES = (
    b"ffm allowlist=8 caps=ok profile=pure-simulation",
    b"refused:all-allowlisted-resolve",
    b"refused:non-allowlisted",
    b"refused:empty-symbol",
    b"refused:trailing-evil",
    b"refused:tampered-mac",
    b"refused:oversized",
    b"refused:bad-transition",
    b"simplex-ffm ok refused=7",
)


class TestSimplexLivePositive(unittest.TestCase):
    """Positive (+) legs: differential parity, handshake, loopback trace."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.doc, cls.problems = _fresh_status()

    def test_no_live_problems(self) -> None:
        self.assertEqual(self.problems, [])

    def test_native_loopback_passes_byte_identical(self) -> None:
        rec = _rec_by_key(self.doc)[("simplex-loopback", "native")]
        self.assertEqual(rec["verdict"], "pass")
        self.assertEqual(rec["compile_rc"], 0)
        self.assertEqual(rec["run_rc"], 0)
        self.assertTrue(rec["stdout"])

    def test_native_ffm_passes_byte_identical(self) -> None:
        rec = _rec_by_key(self.doc)[("simplex-ffm", "native")]
        self.assertEqual(rec["verdict"], "pass")
        self.assertEqual(rec["compile_rc"], 0)
        self.assertEqual(rec["run_rc"], 0)
        self.assertTrue(rec["stdout"])

    def test_multi_seed_loopback_trace_valid(self) -> None:
        """All three seeds print the exact loopback exchange pins (+)."""
        rec = _rec_by_key(self.doc)[("simplex-loopback", "native")]
        lines = rec["stdout"].splitlines()
        for seed_line in EXPECTED_LOOPBACK_LINES:
            self.assertIn(seed_line.decode("utf-8"), lines)
        self.assertEqual(lines[-1], EXPECTED_LOOPBACK_OK.decode("utf-8"))
        for token in ("a2b=8", "b2a=8", "json=ok", "stream=ok",
                      "journal=16", "replay=ok", "enc=ok"):
            self.assertIn(token, rec["stdout"])

    def test_ffm_handshake_verifies(self) -> None:
        """FFM/bounded-resource handshake verifies the contract (+)."""
        self.assertEqual(P.verify_ffm_contract(), [])
        ffm = self.doc["ffm"]
        self.assertEqual(ffm["profile"], "pure-simulation")
        self.assertEqual(tuple(ffm["allowlist"]), P.FFM_ALLOWLIST)
        self.assertEqual(dict(ffm["caps"]), P.FFM_CAPS)
        self.assertIn(ffm["handshake"]["linker"],
                      ("available", "unavailable"))
        rec = _rec_by_key(self.doc)[("simplex-ffm", "native")]
        for line in EXPECTED_FFM_LINES:
            self.assertIn(line.decode("utf-8"),
                          rec["stdout"].splitlines())

    def test_jvm_differential_byte_identical_or_honest_skip(self) -> None:
        """Live native vs JVM differential parity across all legs (+)."""
        recs = _rec_by_key(self.doc)
        for leg in ("simplex-probe", "simplex-refusal",
                    "simplex-loopback", "simplex-ffm"):
            native = recs[(leg, "native")]["stdout"]
            jvm = recs[(leg, "jvm")]
            if P.resolve_jvm_toolchain() is not None:
                self.assertEqual(jvm["verdict"], "pass")
                self.assertEqual(jvm["stdout"], native,
                                 f"JVM backend diverged on {leg}")
            else:
                self.assertEqual(jvm["verdict"], "skip")
                self.assertIn("native-oracle-only", jvm["detail"])
                self.assertIn(P.JVM_TOOLCHAIN_NAME, jvm["detail"])
        self.assertTrue(recs[("simplex-loopback", "native")]["stdout"])

    def test_determinism_fresh_loopback_rerun(self) -> None:
        """A fresh loopback compile+run reproduces the pinned bytes (+)."""
        compiler, _version = P.resolve_oracle()
        self.assertIsNotNone(compiler)
        assert compiler is not None
        with tempfile.TemporaryDirectory() as tmp:
            rerun = P.run_leg(compiler, "simplex-loopback", P.LOOPBACK_HS,
                              P.EXPECTED_LOOPBACK_STDOUT, Path(tmp),
                              "native")
        self.assertEqual(rerun["verdict"], "pass")
        rec = _rec_by_key(self.doc)[("simplex-loopback", "native")]
        self.assertEqual(rerun["stdout"], rec["stdout"])

    def test_determinism_fresh_ffm_rerun(self) -> None:
        """A fresh FFM compile+run reproduces the pinned bytes (+)."""
        compiler, _version = P.resolve_oracle()
        self.assertIsNotNone(compiler)
        assert compiler is not None
        with tempfile.TemporaryDirectory() as tmp:
            rerun = P.run_leg(compiler, "simplex-ffm", P.FFM_HS,
                              P.EXPECTED_FFM_STDOUT, Path(tmp), "native")
        self.assertEqual(rerun["verdict"], "pass")
        rec = _rec_by_key(self.doc)[("simplex-ffm", "native")]
        self.assertEqual(rerun["stdout"], rec["stdout"])


class TestSimplexLiveNegative(unittest.TestCase):
    """Negative (-) legs: corrupt inputs fail closed, never crash."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.doc, cls.problems = _fresh_status()

    def test_truncated_frame_refused(self) -> None:
        """The refusal kernel pins truncated-frame refusal (-)."""
        rec = _rec_by_key(self.doc)[("simplex-refusal", "native")]
        self.assertIn("refused:truncated", rec["stdout"].splitlines())

    def test_tampered_mac_refused(self) -> None:
        """A tampered MAC tag is refused by the FFM kernel (-)."""
        rec = _rec_by_key(self.doc)[("simplex-ffm", "native")]
        self.assertIn("refused:tampered-mac", rec["stdout"].splitlines())

    def test_nonce_replay_refused(self) -> None:
        """A replayed nonce is refused by the refusal kernel (-)."""
        rec = _rec_by_key(self.doc)[("simplex-refusal", "native")]
        self.assertIn("refused:nonce-replay", rec["stdout"].splitlines())

    def test_out_of_order_transition_refused(self) -> None:
        """Bad state transitions are refused on both kernels (-)."""
        refusal = _rec_by_key(self.doc)[("simplex-refusal", "native")]
        ffm = _rec_by_key(self.doc)[("simplex-ffm", "native")]
        self.assertIn("refused:bad-transition",
                      refusal["stdout"].splitlines())
        self.assertIn("refused:bad-transition", ffm["stdout"].splitlines())

    def test_non_allowlisted_ffm_symbols_refused(self) -> None:
        """Non-allowlisted FFM symbols fail closed deterministically (-)."""
        for evil in ("crypto_pwn", "", "sqlite3_open_v2;rm",
                     "system", "malloc", "memcpy", "open", "read",
                     "sodium_init ", " SQLITE3_OPEN_V2"):
            self.assertFalse(P.ffm_symbol_allowed(evil), evil)
        for good in P.FFM_ALLOWLIST:
            self.assertTrue(P.ffm_symbol_allowed(good), good)
        rec = _rec_by_key(self.doc)[("simplex-ffm", "native")]
        self.assertIn("refused:non-allowlisted",
                      rec["stdout"].splitlines())
        self.assertIn("refused:empty-symbol", rec["stdout"].splitlines())
        self.assertIn("refused:trailing-evil", rec["stdout"].splitlines())

    def test_invalid_seed_inputs_fail_closed(self) -> None:
        """Invalid ``--seed`` inputs raise deterministically (-)."""
        for good in ("7", "42", "1337"):
            self.assertIn(P.parse_seed_text(good), (7, 42, 1337))
        for bad in ("", "abc", "-7", "7 ", " 42", "6", "0", "9999",
                    "13.37", "7;rm", "0x2a"):
            with self.assertRaises(ValueError, msg=bad):
                P.parse_seed_text(bad)

    def test_comparator_rejects_mutation(self) -> None:
        """One flipped byte breaks byte-identity on new legs too (-)."""
        good = P.EXPECTED_LOOPBACK_STDOUT
        bad = good[:-2] + b"4\n"
        self.assertNotEqual(good, bad)
        self.assertFalse(P.compare_stdout(good, bad))
        good_ffm = P.EXPECTED_FFM_STDOUT
        bad_ffm = good_ffm[:-2] + b"8\n"
        self.assertFalse(P.compare_stdout(good_ffm, bad_ffm))
        self.assertFalse(P.compare_stdout(b"", good))

    def test_mutated_loopback_source_diverges(self) -> None:
        """A tampered loopback kernel no longer matches the pin (-)."""
        compiler, _version = P.resolve_oracle()
        self.assertIsNotNone(compiler)
        assert compiler is not None
        tampered = P.LOOPBACK_HS.replace("seeds=3", "seeds=3-tampered")
        self.assertNotEqual(
            P.probe_source_sha(tampered), P.probe_source_sha(P.LOOPBACK_HS))
        with tempfile.TemporaryDirectory() as tmp:
            rec = P.run_leg(compiler, "simplex-loopback", tampered,
                            P.EXPECTED_LOOPBACK_STDOUT, Path(tmp), "native")
        self.assertEqual(rec["verdict"], "fail")
        self.assertEqual(rec["detail"], "stdout-divergence")


class TestSimplexLiveRegression(unittest.TestCase):
    """Regression legs: pins, provenance, CLI/schema contract."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.doc, cls.problems = _fresh_status()

    def test_pinned_stdout_replay_all_legs(self) -> None:
        """All four native legs replay the pinned bytes (regression)."""
        recs = _rec_by_key(self.doc)
        self.assertEqual(
            recs[("simplex-loopback", "native")]["stdout"].encode("utf-8"),
            P.EXPECTED_LOOPBACK_STDOUT)
        self.assertEqual(
            recs[("simplex-ffm", "native")]["stdout"].encode("utf-8"),
            P.EXPECTED_FFM_STDOUT)
        self.assertEqual(
            recs[("simplex-probe", "native")]["stdout"].encode("utf-8"),
            P.EXPECTED_PROBE_STDOUT)
        self.assertEqual(
            recs[("simplex-refusal", "native")]["stdout"].encode("utf-8"),
            P.EXPECTED_REFUSAL_STDOUT)

    def test_source_sha_provenance_all_legs(self) -> None:
        """Records pin the exact compiled Main.hs bytes (regression)."""
        recs = _rec_by_key(self.doc)
        self.assertEqual(
            recs[("simplex-loopback", "native")]["source_sha256"],
            P.probe_source_sha(P.LOOPBACK_HS))
        self.assertEqual(
            recs[("simplex-ffm", "native")]["source_sha256"],
            P.probe_source_sha(P.FFM_HS))
        self.assertEqual(
            recs[("simplex-probe", "native")]["source_sha256"],
            P.probe_source_sha(P.PROBE_HS))
        self.assertEqual(
            recs[("simplex-refusal", "native")]["source_sha256"],
            P.probe_source_sha(P.REFUSAL_HS))

    def test_seeds_and_tool_version_contract(self) -> None:
        self.assertEqual(self.doc["seeds"], [7, 42, 1337])
        self.assertEqual(self.doc["tool"], P.TOOL)
        self.assertEqual(self.doc["tool_version"], "2.0")

    def test_status_schema_parity(self) -> None:
        """Status schema parity: 8 records, FFM section, totals."""
        self.assertEqual(P.validate_status(self.doc), [])
        self.assertEqual(len(self.doc["probes"]), 8)
        self.assertEqual(self.doc["totals"]["probes_total"], 8)
        self.assertEqual(self.doc["totals"]["probes_fail"], 0)
        ffm = self.doc["ffm"]
        self.assertEqual(ffm["profile"], "pure-simulation")
        self.assertEqual(list(ffm["allowlist"]), list(P.FFM_ALLOWLIST))
        self.assertEqual(dict(ffm["caps"]), dict(P.FFM_CAPS))

    def test_check_exit_zero_and_writes_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "simplex-live-status.json"
            self.assertEqual(
                P.main(["--check", "--json", str(target)]), 0)
            doc = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(P.validate_status(doc), [])

    def test_digest_determinism(self) -> None:
        """The status digest is stable across reruns (regression)."""
        self.assertEqual(P.status_digest(self.doc),
                         P.status_digest(copy.deepcopy(self.doc)))

    def test_compat_profile_names_contract(self) -> None:
        """INV-COMP-003 names the source/JSTG/RTS/JVM profiles."""
        compat = self.doc["compat"]
        self.assertEqual(compat["ghc_source_profile"], "stable-ghc-9.14")
        self.assertEqual(compat["jstg_abi"], "jstg-2.2-draft")
        self.assertEqual(compat["rts_abi"], "ghc-jvm-rts-0.4-draft")
        self.assertEqual(compat["jvm_version"], "25")


if __name__ == "__main__":
    unittest.main()
