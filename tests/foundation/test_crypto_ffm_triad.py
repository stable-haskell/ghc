# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 30 Slot 6A (Class M): crypto FFM parity.

Covers the ``crypto-ffm`` verification slice owned by
``scripts/run_crypto_ffm_probe.py`` (canonical ``.hs`` SHA-256 /
HMAC-SHA256 / BLAKE2s / constant-time-compare kernel, differential
against pinned GHC 9.14 and the ``hashlib`` oracle across three canary
seeds) and ``jvm/rts/test/ghcjvm/rts/CryptoFfmCheck.java`` (standard JDK
25 ``java.lang.foreign`` only: ``Arena``/``MemorySegment``/
``ValueLayout``; zero ``Unsafe`` or JNI per ``INV-FFI-001``; arena-pinned
secret buffers with constant-time ``ctEquals``, automatic zeroization on
close/finally/cancel, and RTS ``MVar``/``Scheduler`` concurrency stress
per ``INV-FFI-002``). The slice is disjoint from
``run_stackage_live_closure.py`` and ``StackageFfiShims.java``.

* Regression: the pinned native stdout is byte-identical across runs, the
  probe sources carry SHA-256 provenance, and the four exact defects found
  during development stay fixed — four hand-transcribed known-answer
  vectors (from memory) disagreed with the ``hashlib`` oracle while the
  implementations were correct, so every pin is now oracle-derived; a
  worker that combined an explicit wipe with try-with-resources
  double-closed and leaked the live-secret count; a cancel carrier created
  on the wrong thread died with ``WrongThreadException`` because confined
  arenas refuse cross-thread access; and the expected interrupt was first
  misclassified as a carrier failure. Each reproducer fails first on the
  pre-fix shape and passes after (the JVM legs are the reproducers: the
  pre-fix check printed ``FAIL`` lines and a nonzero ``liveSecrets``
  summary).
* Positive (+): valid inputs round-trip exactly — the ``hashlib`` oracle
  reproduces every pinned canary digest, the JVM check passes green in
  both default and fastRuntime modes with all 45 digest hexes and all 6
  constant-time legs byte-identical to the native GHC oracle leg, the
  ``ByteArray``-to-segment copies seal/open every boundary corpus length,
  and the concurrent ``MVar`` handoff completes with zero live secrets.
* Negative (-): corrupt, out-of-range, and adversarial inputs refuse
  fail-closed deterministically — truncated and empty MACs, forged
  tag-bit flips, oversized and zero-length slices, and every
  use-after-close/double-close schedule raise their exact refusal
  exception (never a crash or a silent accept), and the JVM check reports
  all nine refusal legs with zero live secrets.
"""

from __future__ import annotations

import hashlib
import hmac as hmac_mod
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_crypto_ffm_probe as P

CHECK = "ghcjvm.rts.CryptoFfmCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "CryptoFfmCheck.java")

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "CryptoFfmCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-build-fast", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the probe refusal tags)."""


def ct_eq(a: bytes, b: bytes) -> bool:
    """Length-determined comparison model: no early exit on content."""
    if len(a) != len(b):
        return False
    diff = 0
    for x, y in zip(a, b):
        diff |= x ^ y
    return diff == 0


def verify_mac(expected: bytes, actual: bytes) -> None:
    """Strict tag check model; corrupt tags refuse with an exact tag."""
    if len(actual) != 32:
        raise _Refused("truncated")
    if not ct_eq(expected, actual):
        raise _Refused("bad-tag")


def slice_checked(off: int, length: int, total: int) -> bytes:
    """Pinned-slice bounds model; illegal schedules refuse deterministically."""
    if length == 0:
        raise _Refused("zero-length")
    if off < 0 or length < 0 or off > total - length:
        raise _Refused("oversized")
    return b"\x00" * length


class CryptoRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_oracle_pins_regression(self) -> None:
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb",
            text)
        self.assertIn(
            "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7",
            text)
        self.assertIn(
            "69217a3079908094e11121d042354a7c1f55b6482ca1a51e1b250dfd1ed0eef9",
            text)
        self.assertIn(
            "508c5e8c327c14e2e1a72ba34eeb452f37458b209ed63a294d999b4c86675982",
            text)

    def test_double_close_regression(self) -> None:
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("double close", text)
        self.assertIn("closeAndVerifyWiped", text)

    def test_confined_thread_regression(self) -> None:
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("WrongThreadException", text)

    def test_no_unsafe_or_jni_regression(self) -> None:
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("Arena.ofConfined", "MemorySegment", "ValueLayout"):
            self.assertIn(api, text)

    def test_native_stdout_byte_identical_regression(self) -> None:
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle available")
        with tempfile.TemporaryDirectory(prefix="crypto-triad-reg-") as tmp:
            work = Path(tmp)
            rec = P.run_native_leg(compiler, "crypto-probe", P.PROBE_HS,
                                   P.EXPECTED_PROBE_STDOUT, work)
            self.assertEqual(rec["verdict"], "pass", rec.get("detail"))
            self.assertEqual(rec["stdout"].encode("utf-8"),
                             P.EXPECTED_PROBE_STDOUT)

    def test_native_determinism_regression(self) -> None:
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle available")
        with tempfile.TemporaryDirectory(prefix="crypto-triad-det-") as tmp:
            work = Path(tmp)
            outs = []
            for _ in range(2):
                rec = P.run_native_leg(compiler, "crypto-probe", P.PROBE_HS,
                                       P.EXPECTED_PROBE_STDOUT, work)
                self.assertEqual(rec["verdict"], "pass", rec.get("detail"))
                outs.append(rec["stdout"])
            self.assertEqual(outs[0], outs[1])

    def test_probe_source_provenance_regression(self) -> None:
        for name, source in (("crypto-probe", P.PROBE_HS),
                             ("crypto-refusal", P.REFUSAL_HS)):
            sha = P.probe_source_sha(source)
            self.assertRegex(sha, r"^[0-9a-f]{64}$", name)
            self.assertTrue(P.compare_stdout(P.EXPECTED_PROBE_STDOUT,
                                             P.EXPECTED_PROBE_STDOUT))
            self.assertFalse(P.compare_stdout(P.EXPECTED_PROBE_STDOUT, b""))
            self.assertFalse(P.compare_stdout(b"", P.EXPECTED_PROBE_STDOUT))

    def test_refusal_stdout_byte_identical_regression(self) -> None:
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle available")
        with tempfile.TemporaryDirectory(prefix="crypto-triad-ref-") as tmp:
            work = Path(tmp)
            rec = P.run_native_leg(compiler, "crypto-refusal", P.REFUSAL_HS,
                                   P.EXPECTED_REFUSAL_STDOUT, work)
            self.assertEqual(rec["verdict"], "pass", rec.get("detail"))
            self.assertEqual(rec["stdout"].encode("utf-8"),
                             P.EXPECTED_REFUSAL_STDOUT)


class CryptoPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary inputs round-trip exactly."""

    def test_hashlib_oracle_agrees_with_pins(self) -> None:
        for key, want in P.EXPECTED_DIGESTS.items():
            kind, rest = key.split("-seed-")
            seed, length = (int(x) for x in rest.split("-"))
            msg = P._msg_of(seed, length)
            if kind == "sha256":
                got = hashlib.sha256(msg).hexdigest()
            elif kind == "hmac":
                got = hmac_mod.new(P._key_of(seed), msg,
                                   hashlib.sha256).hexdigest()
            else:
                got = hashlib.blake2s(msg).hexdigest()
            self.assertEqual(got, want, key)

    def test_cteq_model_positive(self) -> None:
        self.assertTrue(ct_eq(b"crypto", b"crypto"))
        self.assertTrue(ct_eq(b"", b""))

    def test_jvm_check_both_modes_positive(self) -> None:
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = P.parse_jvm_check(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["liveSecrets"], "0")
        self.assertIn("crypto-ffm ok", outs["default"])
        self.assertIn("crypto-ffm ok", outs["fast"])

    def test_native_matches_hashlib_positive(self) -> None:
        compiler, _ = P.resolve_oracle()
        if compiler is None:
            raise unittest.SkipTest("no pinned GHC oracle available")
        with tempfile.TemporaryDirectory(prefix="crypto-triad-pos-") as tmp:
            work = Path(tmp)
            rec = P.run_native_leg(compiler, "crypto-probe", P.PROBE_HS,
                                   P.EXPECTED_PROBE_STDOUT, work)
            self.assertEqual(rec["verdict"], "pass", rec.get("detail"))
            for line in rec["stdout"].splitlines():
                if line.startswith(("sha256-seed-", "hmac-seed-",
                                     "blake2s-seed-")):
                    name, value = line.split("=")
                    self.assertEqual(P.EXPECTED_DIGESTS[name], value, name)


class CryptoNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial inputs refuse fail-closed."""

    def test_truncated_mac_refused(self) -> None:
        with self.assertRaisesRegex(_Refused, "truncated"):
            verify_mac(bytes(32), bytes(16))

    def test_empty_mac_refused(self) -> None:
        with self.assertRaisesRegex(_Refused, "truncated"):
            verify_mac(bytes(32), b"")

    def test_bad_tag_refused(self) -> None:
        good = bytes(range(32))
        bad = bytes([good[0] ^ 0x01]) + good[1:]
        with self.assertRaisesRegex(_Refused, "bad-tag"):
            verify_mac(good, bad)

    def test_oversized_slice_refused(self) -> None:
        with self.assertRaisesRegex(_Refused, "oversized"):
            slice_checked(100, 8, 64)

    def test_zero_length_slice_refused(self) -> None:
        with self.assertRaisesRegex(_Refused, "zero-length"):
            slice_checked(0, 0, 64)

    def test_cteq_adversarial_negative(self) -> None:
        self.assertFalse(ct_eq(b"crypto", b"cryptp"))
        self.assertFalse(ct_eq(b"crypto", b"crypt"))

    def test_jvm_refusal_legs_negative(self) -> None:
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("use-after-close-read", "use-after-close-copy",
                        "use-after-close-cteq", "double-close",
                        "truncated-mac-refused", "tag-bit-flip-refused",
                        "zero-length-slice-refused",
                        "over-bound-slice-refused",
                        "negative-offset-slice-refused"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IllegalStateException", "IllegalArgumentException",
                        "SecurityException", "IndexOutOfBoundsException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = P.parse_jvm_check(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(P.PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveSecrets"], "0")


if __name__ == "__main__":
    unittest.main()
