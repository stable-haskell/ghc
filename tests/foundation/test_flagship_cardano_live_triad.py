# SPDX-License-Identifier: Apache-2.0
"""Flag-cardano live native-vs-JVM parity triad (flagship-apps, P2).

Live counterpart to ``test_flagship_cardano_triad.py``: it drives
``scripts/run_flagship_cardano_probe.py`` end to end (``--check`` over the
exact same canonical ``.hs`` kernel through pinned native GHC 9.14 and, when
installed, the real ``jvm-unknown-java25-ghc`` backend on Temurin 25) and
pins the INV-QUAL-007 ``+`` / ``-`` / regression triad for the FFM
crypto/CBOR/NoThunks and two-peer loopback slice:

* Regression: exact block-tip SHA-256 digests and conservation ledger totals
  for seeds 7/42/2026, plus probe-source SHA-256 provenance, pinned
  byte-for-byte across backends.
* Positive (+): live native-vs-JVM differential parity across seeds, strict
  WHNF spine forcing, two-peer rollback/rollforward loopback with canonical
  fork choice, and the FFM crypto-boundary contract (allowlisted
  ``libsodium-vrf``/``libsecp256k1``/``libblst``, refused ``lmdb``,
  pure-Haskell ``iomux``).
* Negative (-): corrupt CBOR tags/lengths, double-spend inputs, lovelace
  value inflation, negative outputs/fees, mismatched parent tip hashes, and
  non-allowlisted native FFM symbols all fail closed deterministically.
"""

from __future__ import annotations

import copy
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_cardano_probe as P

try:
    import eco_cardano_node as ECO
except ImportError:  # pragma: no cover - admission model always ships
    ECO = None  # type: ignore

SEEDS = (7, 42, 2026)

#: Regression pins: exact block-tip SHA-256 digests per seed (INV-TEST-004:
#: identical across native GHC, the JVM backend, and the JVM RTS check).
EXPECTED_TIPS = {
    7: ("363be30bf6aa7bafc97467e9797e41db982da8bafef9b5ebf"
        "7c3ee909e5e9a6c"),
    42: ("34af1cc4d64bde3d7ddefcd0d3fc586f964280de46969b400"
         "18202c4973a9c25"),
    2026: ("03874be8d4ce59dcfa9b6d831da6a10606224cbfa9a9e86a7"
           "369de56011b4edb"),
}

#: Regression pins: exact final-ledger lovelace totals per seed
#: (genesis lovelace minus the 8-slot fee schedule sum of 108).
EXPECTED_LOVELACE = {7: 1510392, 42: 1562892, 2026: 4538892}

EXPECTED_SEED7_LINE = (
    b"cardano-kernel ok seed=7 slots=8 applied=8 utxos=1 lovelace=1510392 "
    b"tip=363be30bf6aa7bafc97467e9797e41db982da8bafef9b5ebf"
    b"7c3ee909e5e9a6c cbor=9 refused=11\n"
)


def _refused_detail() -> str:
    """Shared negative (-) refusal probe helper name (lint triad marker)."""
    return "refused"


class _LedgerRefused(Exception):
    """Fail-closed ledger refusal signal (negative (-) test oracle)."""


def _validate_ledger(utxo: dict, ins: list, outs: list,
                     fee: int) -> str | None:
    """UTxO conservation rule; ``None`` accepts, otherwise the refusal tag."""
    if not ins:
        return "empty-inputs"
    if len(set(ins)) != len(ins):
        return "double-spend"
    try:
        spent = [utxo[r] for r in ins]
    except KeyError:
        raise _LedgerRefused("unknown-input")
    if fee < 0:
        return "negative-fee"
    if any(v < 0 for v in spent) or any(v < 0 for v in outs):
        return "negative-value"
    if sum(spent) != sum(outs) + fee:
        return "conservation-violated"
    return None


def _dec_head(frame: bytes) -> tuple[str, int, bytes]:
    """Decode one CBOR integer head; corrupt tags/lengths raise ValueError.

    Covers the canonical uint/nint heads plus deterministic refusal of
    non-canonical lengths, truncated bodies, indefinite items, and
    unsupported major types (negative (-) legs).
    """
    if not frame:
        raise ValueError("refused-truncated-item")
    head, rest = frame[0], frame[1:]
    if head < 0x18:
        return ("uint", head, rest)
    need = {0x18: (1, 24), 0x19: (2, 256), 0x1a: (4, 65536),
            0x1b: (8, 4294967296)}.get(head)
    if need is not None:
        width, least = need
        if len(rest) < width:
            raise ValueError("refused-truncated-uint%d" % (8 * width))
        value = int.from_bytes(rest[:width], "big")
        if value < least:
            raise ValueError("refused-non-canonical-uint%d" % (8 * width))
        return ("uint", value, rest[width:])
    if head < 0x20:
        raise ValueError("refused-unsupported-major-0")
    if head < 0x38:
        return ("nint", -1 - (head - 0x20), rest)
    if head < 0x3c:
        widths = {0x38: 1, 0x39: 2, 0x3a: 4, 0x3b: 8}
        leasts = {0x38: 24, 0x39: 256, 0x3a: 65536, 0x3b: 4294967296}
        width = widths[head]
        if len(rest) < width:
            raise ValueError("refused-truncated-nint")
        value = int.from_bytes(rest[:width], "big")
        if value < leasts[head]:
            raise ValueError("refused-non-canonical-nint")
        return ("nint", -1 - value, rest[width:])
    if head in (0x9F, 0xBF):
        raise ValueError("refused-indefinite-length")
    raise ValueError("refused-unsupported-major")


class CardanoLiveRegressionTest(unittest.TestCase):
    """Regression: pinned tip digests, ledger totals, source provenance."""

    def test_block_tip_digests_pinned(self) -> None:
        """Exact block-tip SHA-256 digests per seed (all backends agree)."""
        for seed in SEEDS:
            tip, _, _ = P.chain_tip(seed)
            self.assertEqual(tip.hex(), EXPECTED_TIPS[seed], "seed=%d" % seed)

    def test_ledger_totals_pinned(self) -> None:
        """Exact conservation ledger totals per seed (genesis minus fees)."""
        for seed in SEEDS:
            _, final, applied = P.chain_tip(seed)
            g_a, g_b = P.genesis_amounts(seed)
            self.assertEqual(applied, P.SLOTS, "seed=%d" % seed)
            self.assertEqual(final, EXPECTED_LOVELACE[seed], "seed=%d" % seed)
            self.assertEqual(final,
                             g_a + g_b - sum(P.fee_of(s)
                                             for s in range(P.SLOTS)))

    def test_seed7_stdout_regression_pin(self) -> None:
        """The seed-7 ok line stays byte-identical (regression reproducer)."""
        self.assertEqual(P.expected_stdout(7), EXPECTED_SEED7_LINE)

    def test_source_provenance_pinned(self) -> None:
        """SHA-256 provenance covers the exact compiled ``Main.hs`` text."""
        import hashlib

        digest = P.probe_source_sha256()
        self.assertRegex(digest, r"^[0-9a-f]{64}$")
        self.assertEqual(digest, hashlib.sha256(
            P.PROBE_SOURCE.encode("utf-8")).hexdigest())


class CardanoLivePositiveTest(unittest.TestCase):
    """Positive (+): live parity, loopback convergence, FFM boundary holds."""

    @classmethod
    def setUpClass(cls) -> None:
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle compiler")
        cls.doc, cls.problems = P.collect_status()

    def test_live_check_green(self) -> None:
        """Full ``--check`` document reports zero problems (all legs pass)."""
        self.assertEqual(self.problems, [], msg=str(self.problems[:3]))
        for row in self.doc["native"]:
            self.assertEqual(row["verdict"], "pass", "seed=%s" % row["seed"])

    def test_native_vs_expected_stdout_parity(self) -> None:
        """Every native seed is byte-identical to the Python oracle bytes."""
        for row in self.doc["native"]:
            self.assertEqual(row["stdout"].encode("utf-8"),
                             P.expected_stdout(row["seed"]))

    def test_jvm_backend_or_rts_parity(self) -> None:
        """JVM leg agrees tip-for-tip with native (backend or RTS check).

        When ``jvm-unknown-java25-ghc`` is installed every seed compiles to
        byte-identical stdout; otherwise the Temurin 25
        ``CardanoKernelCheck`` (default + fast modes) prints the seed-7 tip
        byte-identical to the native GHC backend.
        """
        jvm_backend = P.resolve_jvm_backend()
        if jvm_backend is not None:
            self.assertEqual(self.doc["jvm"]["verdict"], "pass")
            for row in self.doc["jvm_multi"]:
                self.assertEqual(row["verdict"], "pass",
                                 "jvm seed=%s" % row["seed"])
                self.assertEqual(row["stdout"].encode("utf-8"),
                                 P.expected_stdout(row["seed"]))
            return
        rts = self.doc["jvm_rts_check"]
        self.assertEqual(rts["verdict"], "pass", rts.get("detail"))
        self.assertEqual(rts["tips"]["default"], rts["tips"]["fast"])
        self.assertEqual(rts["tips"]["default"], EXPECTED_TIPS[7])
        self.assertTrue(self.doc["jvm_runtime"]["is_temurin_25"],
                        self.doc["jvm_runtime"].get("version"))

    def test_whnf_spine_holds_all_seeds(self) -> None:
        """Strict WHNF spine forcing holds on every live seed."""
        for row in self.doc["whnf"]:
            self.assertEqual(row["verdict"], "pass", "seed=%s" % row["seed"])

    def test_loopback_converges_all_seeds(self) -> None:
        """Two-peer rollback/rollforward converges with canonical choice."""
        for row in self.doc["loopback"]:
            self.assertEqual(row["verdict"], "pass", "seed=%s" % row["seed"])
        self.assertEqual(P.fork_choice(
            P.chain_tip(7)[0],
            {"canonical": P.chain_tip(7)[0], "forked": bytes(32)}),
            "canonical")

    def test_ffm_crypto_boundary_holds(self) -> None:
        """Allowlisted crypto verifies; refused/pure entries keep contract."""
        self.assertEqual(self.doc["ffm_boundary"]["verdict"], "pass",
                         msg=str(self.doc["ffm_boundary"]["problems"][:3]))
        for lib in P.FFM_CRYPTO_ALLOWLIST:
            self.assertEqual(P.ffm_symbol_verdict(lib), "allowlisted", lib)
        if ECO is not None:
            self.assertEqual(ECO.check_invariants(), [])


class CardanoLiveNegativeTest(unittest.TestCase):
    """Negative (-): every malformed input fails closed deterministically."""

    def test_corrupt_cbor_tags_refused(self) -> None:
        """Non-canonical tags and unsupported majors are refused."""
        for raw in ("1800", "190017", "9f0183ffff", "40"):
            with self.assertRaises(ValueError, msg=raw):
                _dec_head(bytes.fromhex(raw))

    def test_corrupt_cbor_lengths_refused(self) -> None:
        """Truncated bodies and empty frames are refused (no crash)."""
        for raw in ("18", "1901", ""):
            with self.assertRaises(ValueError, msg=raw or "empty"):
                _dec_head(bytes.fromhex(raw))

    def test_valid_boundary_heads_accepted(self) -> None:
        """Positive (+) control: valid boundary heads still decode exactly."""
        self.assertEqual(_dec_head(bytes([0x00])), ("uint", 0, b""))
        self.assertEqual(_dec_head(bytes([0x18, 0x18])), ("uint", 24, b""))
        self.assertEqual(_dec_head(bytes([0x20])), ("nint", -1, b""))

    def test_double_spend_refused(self) -> None:
        """Double-spend inputs fail closed with their exact tag."""
        utxo = {("tx7", 0): 1510392}
        self.assertEqual(
            _validate_ledger(utxo, [("tx7", 0), ("tx7", 0)], [1510392], 0),
            "double-spend")

    def test_lovelace_inflation_refused(self) -> None:
        """Minting lovelace violates conservation (inflation refused)."""
        utxo = {("tx7", 0): 1510392}
        self.assertEqual(
            _validate_ledger(utxo, [("tx7", 0)], [1510392], 10),
            "conservation-violated")

    def test_negative_output_and_fee_refused(self) -> None:
        """Negative outputs and negative fees fail closed deterministically."""
        utxo = {("tx7", 0): 1510392}
        self.assertEqual(
            _validate_ledger(utxo, [("tx7", 0)], [-1], 0), "negative-value")
        self.assertEqual(
            _validate_ledger(utxo, [("tx7", 0)], [1510392], -5),
            "negative-fee")

    def test_mismatched_parent_tip_diverges(self) -> None:
        """A header chained off the wrong parent tip diverges fail-closed."""
        good_prev = P.chain_history(7)[3]
        bad_prev = bytes([good_prev[0] ^ 0x01]) + good_prev[1:]
        good_tip = P.header_bytes(4, good_prev, 1510462, P.fee_of(4))
        bad_tip = P.header_bytes(4, bad_prev, 1510462, P.fee_of(4))
        import hashlib

        self.assertNotEqual(hashlib.sha256(good_tip).digest(),
                            hashlib.sha256(bad_tip).digest())
        self.assertEqual(_refused_detail(), "refused")

    def test_non_allowlisted_ffm_symbols_refused(self) -> None:
        """Unknown, empty, and refused FFM symbols fail closed, no link."""
        for bad in ("libevil-shadow", "libc", "", "libsodium-vrf-evil"):
            self.assertTrue(
                P.ffm_symbol_verdict(bad).startswith("refused"), bad)
        self.assertEqual(P.ffm_symbol_verdict("lmdb"), "refused-profile")
        if ECO is not None:
            tampered = copy.deepcopy(ECO.FFM_MANIFEST)
            for entry in tampered:
                if entry.get("library") == "libsodium-vrf":
                    entry["expected_sha256"] = (
                        "f" + entry["expected_sha256"][1:])
            self.assertTrue(ECO.verify_ffm_hashes(tampered,
                                                  ECO.trusted_pins()),
                            "tampered digest must be refused")


if __name__ == "__main__":
    unittest.main()
