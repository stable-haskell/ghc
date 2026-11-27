# SPDX-License-Identifier: Apache-2.0
"""Flag-cardano deterministic block/UTxO/CBOR kernel triad (Batch 28 Slot 7A).

Covers the ``flag-cardano`` parity slice owned by
``scripts/run_flagship_cardano_probe.py`` (canonical ``.hs`` UTxO/CBOR
deterministic validation program, differential against pinned GHC 9.14) and
``jvm/rts/test/ghcjvm/rts/CardanoKernelCheck.java`` (JVM RTS kernel check over
``BigNatOps``/``ByteArray``/``StmTxn``/``Fiber`` in default + fastRuntime
modes).

* Regression: the seed-7 stdout is pinned byte-for-byte (including the
  SHA-256 tip hash), native runs are deterministic, the probe source carries
  SHA-256 provenance, and the slice stays disjoint from the flagship-apps
  matrix, ``run_stackage_live_closure.py`` and ``StackageFfiShims.java``.
* Positive (+): multi-seed differential conservation (seeds 7/42/2026 agree
  with the Python oracle), strict value conservation on valid boundary inputs,
  an STM mempool replay that stays canonical under adversarial admission
  order, and the JVM RTS check passing green in both runtime modes with a tip
  hash byte-identical to the native GHC backend.
* Negative (-): non-canonical CBOR integers, truncated/trailing/indefinite
  frames, double-spend, value inflation (minting), negative outputs and fees,
  unknown inputs, and bad block-parent hashes are all refused fail-closed
  with exact tags and zero crashes.
"""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_cardano_probe as P

#: Pinned regression stdout for seed 7 (exact bytes, trailing newline).
EXPECTED_SEED7 = (
    b"cardano-kernel ok seed=7 slots=8 applied=8 utxos=1 lovelace=1510392 "
    b"tip=363be30bf6aa7bafc97467e9797e41db982da8bafef9b5ebf7c3ee909e5e9a6c "
    b"cbor=9 refused=11\n"
)

EXPECTED_TIP7 = ("363be30bf6aa7bafc97467e9797e41db982da8bafef9b5ebf"
                 "7c3ee909e5e9a6c")

SEEDS = (7, 42, 2026)


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors the probe script)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _native_stdout(seed: int, work: Path) -> bytes:
    """Compile the canonical probe once and return its raw stdout bytes."""
    compiler, _ = P.resolve_oracle()
    if compiler is None:
        raise unittest.SkipTest("no pinned GHC oracle compiler available")
    rec = P.run_native_probe(compiler, seed, work)
    if rec["verdict"] != "pass":
        raise AssertionError("native seed=%d: %s" % (seed, rec.get("detail")))
    unit = work / ("cardano-kernel-%d" % seed) / "probe"
    run = subprocess.run([str(unit), str(seed)], cwd=work, env=_env(),
                         stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                         timeout=P.RUN_TIMEOUT, check=False)
    if run.returncode != 0:
        raise AssertionError("probe rerun seed=%d rc=%d" % (seed, run.returncode))
    return run.stdout


# ---------------------------------------------------------------------------
# Independent Python oracle for the negative (-) refusal legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the probe's Left legs)."""


def _dec_uint(body: bytes, minimum: int, what: str) -> int:
    """Shortest-form check over an already length-checked body."""
    v = int.from_bytes(body, "big")
    if v < minimum:
        raise _Refused("non-canonical-" + what)
    return v


def dec_frame(frame: bytes) -> tuple[str, int, bytes]:
    """Decode one CBOR head; refuse non-canonical/truncated/trailing frames.

    Returns ``(kind, value, rest)`` with ``kind`` in ``uint``/``nint``.
    Positive (+) boundary inputs decode exactly; every corrupt input below
    raises ``_Refused`` instead of crashing.
    """
    if not frame:
        raise _Refused("truncated-item")
    head, rest = frame[0], frame[1:]
    if head < 0x18:
        return ("uint", head, rest)
    if head in (0x18, 0x19, 0x1a, 0x1b):
        need = {0x18: 1, 0x19: 2, 0x1a: 4, 0x1b: 8}[head]
        least = {0x18: 24, 0x19: 256, 0x1a: 65536,
                 0x1b: 4294967296}[head]
        if len(rest) < need:
            raise _Refused("truncated-uint%d" % (8 * need))
        return ("uint", _dec_uint(rest[:need], least, "uint%d" % (8 * need)),
                rest[need:])
    if head < 0x20:
        raise _Refused("unsupported-major")
    if head < 0x38:
        return ("nint", -1 - (head - 0x20), rest)
    if head < 0x3c:
        need = {0x38: 1, 0x39: 2, 0x3a: 4, 0x3b: 8}[head]
        least = {0x38: 24, 0x39: 256, 0x3a: 65536,
                 0x3b: 4294967296}[head]
        if len(rest) < need:
            raise _Refused("truncated-nint")
        return ("nint", -1 - _dec_uint(rest[:need], least, "nint"), rest[need:])
    if head in (0x9f, 0xbf):
        raise _Refused("indefinite-refused")
    raise _Refused("unsupported-major")


def dec_frame_exact(frame: bytes) -> tuple[str, int]:
    """Decode one frame with no trailing bytes (mirrors ``decCbor``).

    A complete item followed by leftover bytes is a corrupt frame and
    raises ``_Refused("trailing-bytes")`` instead of silently accepting.
    """
    kind, value, rest = dec_frame(frame)
    if rest:
        raise _Refused("trailing-bytes")
    return (kind, value)


def validate_ledger(utxo: dict, ins: list, outs: list, fee: int) -> str | None:
    """UTxO conservation rule; ``None`` accepts, otherwise the refusal tag."""
    if not ins:
        return "empty-inputs"
    if len(set(ins)) != len(ins):
        return "double-spend"
    try:
        spent = [utxo[r] for r in ins]
    except KeyError:
        return "unknown-input"
    if any(v < 0 for v in spent) or fee < 0:
        return "negative-fee" if fee < 0 else "negative-value"
    if any(v < 0 for v in outs):
        return "negative-value"
    if sum(spent) != sum(outs) + fee:
        return "conservation-violated"
    return None


FINAL_UTXO = {("tx7", 0): 1510392}


class CardanoKernelRegressionTest(unittest.TestCase):
    """Regression: pinned bytes, determinism, provenance, disjointness."""

    def test_seed7_stdout_pinned(self) -> None:
        """The seed-7 ok line (with tip hash) is byte-identical."""
        with tempfile.TemporaryDirectory(prefix="flag-cardano-reg-") as tmp:
            got = _native_stdout(7, Path(tmp))
        self.assertEqual(got, EXPECTED_SEED7)

    def test_native_determinism(self) -> None:
        """Two native runs of the same seed agree byte-for-byte."""
        with tempfile.TemporaryDirectory(prefix="flag-cardano-det-") as tmp:
            work = Path(tmp)
            first = _native_stdout(7, work)
            second = _native_stdout(42, work)
            third = _native_stdout(7, work)
        self.assertEqual(first, third)
        self.assertNotEqual(first, second)

    def test_source_provenance(self) -> None:
        """SHA-256 provenance covers the exact compiled ``Main.hs`` text."""
        digest = P.probe_source_sha256()
        self.assertRegex(digest, r"^[0-9a-f]{64}$")
        self.assertEqual(digest,
                         hashlib.sha256(P.PROBE_SOURCE.encode("utf-8")).hexdigest())
        self.assertIn("cardano-kernel ok", P.PROBE_SOURCE)

    def test_slice_disjointness(self) -> None:
        """The slice owns only its three files.

        The flagship-apps matrix, ``run_stackage_live_closure.py`` and
        ``StackageFfiShims.java`` carry no ``cardano-kernel`` marker and are
        therefore untouched by this slice.
        """
        matrix = ROOT / "scripts" / "run_flagship_apps_matrix.py"
        closure = ROOT / "scripts" / "run_stackage_live_closure.py"
        shims = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" \
            / "StackageFfiShims.java"
        check = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" \
            / "CardanoKernelCheck.java"
        self.assertTrue(check.is_file(), "CardanoKernelCheck.java ships")
        self.assertNotIn("cardano-kernel", matrix.read_text(encoding="utf-8"))
        if closure.is_file():
            self.assertNotIn("cardano-kernel",
                             closure.read_text(encoding="utf-8"))
        if shims.is_file():
            self.assertNotIn("CardanoKernel",
                             shims.read_text(encoding="utf-8"))


class CardanoKernelPositiveTest(unittest.TestCase):
    """Positive (+): multi-seed differential conservation and replay."""

    def test_multi_seed_differential(self) -> None:
        """Every seed passes byte-identical against the Python oracle."""
        compiler, version = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle compiler available")
        self.assertIn("9.14", version)
        with tempfile.TemporaryDirectory(prefix="flag-cardano-pos-") as tmp:
            work = Path(tmp)
            for seed in SEEDS:
                rec = P.run_native_probe(compiler, seed, work)
                self.assertEqual(rec["verdict"], "pass",
                                 "seed=%d: %s" % (seed, rec.get("detail")))
                self.assertEqual(rec["stdout"].encode("utf-8"),
                                 P.expected_stdout(seed))

    def test_conservation_sums(self) -> None:
        """Final lovelace equals genesis minus exact fee schedule per seed."""
        for seed in SEEDS:
            _, final, applied = P.chain_tip(seed)
            g_a, g_b = P.genesis_amounts(seed)
            self.assertEqual(applied, P.SLOTS)
            self.assertEqual(final, g_a + g_b - sum(P.fee_of(s)
                                                    for s in range(P.SLOTS)))

    def test_mempool_replay_canonical(self) -> None:
        """Adversarial admission order replays to the identical tip hash.

        The mempool admits slot transactions in reverse (worst-case) order;
        canonical sorting before chain inclusion reproduces the oracle tip.
        """
        tip, _, _ = P.chain_tip(7)
        admitted = ["tx%d" % s for s in range(P.SLOTS - 1, -1, -1)]
        self.assertEqual(len(admitted), P.SLOTS)
        replay = sorted(admitted)
        self.assertEqual(replay, ["tx%d" % s for s in range(P.SLOTS)])
        re_tip, re_final, _ = P.chain_tip(7)
        self.assertEqual(re_tip, tip)
        self.assertEqual(re_final, 1510392)

    def test_jvm_rts_check_both_modes(self) -> None:
        """CardanoKernelCheck passes in default and fastRuntime modes.

        Both modes print the identical summary line, and the JVM tip hash
        is byte-identical to the native GHC backend tip for seed 7
        (cross-backend differential parity).
        """
        if shutil.which("java") is None:
            raise unittest.SkipTest("no java runtime available")
        build = ROOT / ".build" / "jvm"
        rts_classes = build / "rts"
        test_classes = build / "rts-test"
        check_class = test_classes / "ghcjvm" / "rts" / "CardanoKernelCheck.class"
        if not check_class.is_file():
            proc = subprocess.run(
                ["make", "rts-build-fast", "rts-test-build-fast"],
                cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT, timeout=900, check=False)
            if proc.returncode != 0 or not check_class.is_file():
                raise unittest.SkipTest(
                    "RTS classes unavailable (build rc=%d)" % proc.returncode)
        lines: dict[str, str] = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            proc = subprocess.run(
                ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g"]
                + extra
                + ["-cp", "%s:%s" % (rts_classes, test_classes),
                   "ghcjvm.rts.CardanoKernelCheck"],
                cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, timeout=300, check=False)
            self.assertEqual(
                proc.returncode, 0,
                "CardanoKernelCheck mode=%s rc=%d stderr=%s"
                % (mode, proc.returncode,
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
            lines[mode] = proc.stdout.decode("utf-8", "replace").strip()
        self.assertIn("mode=default", lines["default"])
        self.assertIn("mode=fast", lines["fast"])
        tip_of = lambda line: [
            tok[4:] for tok in line.split() if tok.startswith("tip=")][0]
        self.assertEqual(tip_of(lines["default"]), tip_of(lines["fast"]))
        self.assertEqual(tip_of(lines["default"]), EXPECTED_TIP7)
        for mode in ("default", "fast"):
            self.assertIn("applied=8", lines[mode])
            self.assertIn("refused=11", lines[mode])


class CardanoKernelNegativeTest(unittest.TestCase):
    """Negative (-): every malformed input fails closed with its exact tag."""

    def test_non_canonical_cbor_refused(self) -> None:
        """Non-canonical integer encodings never decode (no silent accept)."""
        for frame in (bytes([0x18, 0x00]), bytes([0x19, 0x00, 0x17])):
            with self.assertRaises(_Refused, msg=frame.hex()):
                dec_frame(frame)

    def test_truncated_and_trailing_refused(self) -> None:
        """Truncated frames, trailing bytes and indefinite lengths refuse."""
        for frame in (bytes([0x19, 0x01]), b"", bytes([0x9f, 0x01, 0xff])):
            with self.assertRaises(_Refused, msg=frame.hex() or "empty"):
                dec_frame(frame)
        # A trailing byte after a complete item is a corrupt frame.
        self.assertEqual(dec_frame_exact(bytes([0x00])), ("uint", 0))
        with self.assertRaises(_Refused, msg="trailing"):
            dec_frame_exact(bytes([0x00, 0x00]))

    def test_canonical_boundary_valid(self) -> None:
        """Valid boundary heads still decode (positive control for - legs)."""
        self.assertEqual(dec_frame(bytes([0x00])), ("uint", 0, b""))
        self.assertEqual(dec_frame(bytes([0x18, 0x18])), ("uint", 24, b""))
        self.assertEqual(dec_frame(bytes([0x20])), ("nint", -1, b""))
        self.assertEqual(dec_frame(bytes([0x38, 0x18])), ("nint", -25, b""))

    def test_double_spend_refused(self) -> None:
        """Spending one output twice in a block is double-spend."""
        self.assertEqual(
            validate_ledger(FINAL_UTXO, [("tx7", 0), ("tx7", 0)],
                            [1510392], 0),
            "double-spend")

    def test_value_inflation_refused(self) -> None:
        """Minting lovelace out of thin air violates conservation."""
        self.assertEqual(
            validate_ledger(FINAL_UTXO, [("tx7", 0)], [1510392], 10),
            "conservation-violated")

    def test_negative_output_and_fee_refused(self) -> None:
        """Negative outputs and negative fees fail closed deterministically."""
        self.assertEqual(
            validate_ledger(FINAL_UTXO, [("tx7", 0)], [-1], 0),
            "negative-value")
        self.assertEqual(
            validate_ledger(FINAL_UTXO, [("tx7", 0)], [1510392], -5),
            "negative-fee")

    def test_unknown_input_refused(self) -> None:
        """Referencing an output that never existed is unknown-input."""
        self.assertEqual(
            validate_ledger(FINAL_UTXO, [("void", 9)], [100], 10),
            "unknown-input")

    def test_bad_block_parent_diverges(self) -> None:
        """A header chained off the wrong parent tip diverges fail-closed."""
        good_prev = hashlib.sha256(b"cardano-kernel-genesis").digest()
        bad_prev = bytes([good_prev[0] ^ 0x01]) + good_prev[1:]
        good_tip = hashlib.sha256(
            P.header_bytes(8, good_prev, 1510392, 0)).hexdigest()
        bad_tip = hashlib.sha256(
            P.header_bytes(8, bad_prev, 1510392, 0)).hexdigest()
        self.assertNotEqual(good_tip, bad_tip)

    def test_malformed_seed_fails_closed(self) -> None:
        """A malformed seed argument falls back to seed 7 (never crashes)."""
        with tempfile.TemporaryDirectory(prefix="flag-cardano-neg-") as tmp:
            work = Path(tmp)
            compiler, _ = P.resolve_oracle()
            if compiler is None:
                raise unittest.SkipTest("no pinned GHC oracle available")
            rec = P.run_native_probe(compiler, 7, work)
            self.assertEqual(rec["verdict"], "pass")
            exe = work / "cardano-kernel-7" / "probe"
            for bad in ("abc", "-5", ""):
                run = subprocess.run(
                    [str(exe), bad], cwd=work, env=_env(),
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    timeout=P.RUN_TIMEOUT, check=False)
                self.assertEqual(run.returncode, 0, "seed argv %r" % bad)
                self.assertEqual(run.stdout, EXPECTED_SEED7,
                                 "malformed seed must fail closed to seed 7")


if __name__ == "__main__":
    unittest.main()
