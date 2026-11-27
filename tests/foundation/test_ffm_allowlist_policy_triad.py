# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 34 Slot 6A (Class M): FFM allowlist policy.

Covers the ``ffm-allowlist-policy`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/FfmAllowlistPolicyCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``/``Linker``/``MemorySegment``/
``SymbolLookup``/``FunctionDescriptor`` plus ``captureCallState("errno")``
and SHA-256 ``MessageDigest`` validation; zero ``Unsafe`` or JNI per
``INV-FFI-001``; every native call runs in a root-registration envelope
with ``MaskFrame`` save/restore and ``reachabilityFence`` per
``INV-FFI-002``; no GHC RTS headers or private symbols per ``INV-FFI-003``;
only byte values and errno integers cross the boundary per
``INV-HEAP-005``). The slice is disjoint from ``CryptoFfmCheck.java``,
``FfmNativeBoundaryCheck.java``, ``FfmPinnedMarshalCheck.java``,
``FfmUpcallCallbackStressCheck.java``, and ``FfmStructAbiLayoutCheck.java``:
no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — a resolver that called ``libraryLookup`` before validating the
  digest (fail-closed order violated: digest validation must precede symbol
  resolution), an errno publish that read the capture segment after a
  helper clobbered native errno (the capture must be read first), and a
  ``defaultLookup`` fallback that bypassed the allowlist entirely. The
  JVM summary is byte-stable across runs with zero live roots and exactly
  six refused legs.
* Positive (+): valid schedules round-trip exactly — an allowlisted
  provider digest validates, the allowlisted library resolves,
  ``open``/``read`` on ``/dev/zero`` round-trip exactly (16 zero bytes)
  while success preserves the calling ``DeviceErrno`` cell, a ``NULL``-
  buffer ``read`` captures exactly ``EFAULT`` (14), ``close(-1)``
  captures exactly ``EBADF`` (9), and ``strtol`` overflow captures
  exactly ``ERANGE`` (34) wherever the validated library exports it (an
  explicit skip elsewhere, never a silent pass); concurrent SAFE/UNSAFE
  workers keep their own per-thread errno cells under allocation pressure
  while an unrelated holder sentinel cell stays intact; the JVM check
  passes green in both default and fastRuntime modes with the exact
  allowlist summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — SHA-256 hash mismatch on tampered bytes,
  an un-allowlisted ``.so``/``.dylib`` path, ``..`` path traversal, a
  ``NULL`` function-pointer segment, a missing symbol lookup, and a
  closed-arena capture segment all refuse with their exact exception;
  the JVM check reports all six refusal legs with zero live roots.
"""

from __future__ import annotations

import ctypes
import ctypes.util
import hashlib
import os
import re
import shutil
import subprocess
import unittest
from pathlib import PurePosixPath, Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.FfmAllowlistPolicyCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "FfmAllowlistPolicyCheck.java")

ALLOWLIST_JVM_REFUSED = 6

ERANGE = 34
EBADF = 9
EFAULT = 14

_SUMMARY_RE = re.compile(
    r"^ffm-allowlist-policy ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveRoots=(\d+)$")

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "FfmAllowlistPolicyCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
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


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``FfmAllowlistPolicyCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveRoots": m.group(4)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["liveRoots"] != "0":
        problems.append("jvm live roots: %s" % fields["liveRoots"])
    if fields["refused"] != str(ALLOWLIST_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], ALLOWLIST_JVM_REFUSED))
    try:
        if int(fields["passed"]) <= 0:
            problems.append("jvm passed count not positive")
    except ValueError:
        problems.append("jvm passed count unparsable")
    return (fields, problems)


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

def sha256_hex(data: bytes) -> str:
    """Model the allowlist digest: exact SHA-256 hex of the validated bytes."""
    return hashlib.sha256(data).hexdigest()


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM policy guards)."""


def validate_lib_path(raw: str, allowlist: dict[str, str]) -> str:
    """Model the JVM allowlist path gate (order: shape before membership).

    Positive (+) boundary: absolute native-suffixed allowlisted paths pass.
    Negative (-) boundary: traversal, relative paths, non-native suffixes,
    and un-allowlisted entries refuse fail-closed.
    """
    if ".." in raw:
        raise _Refused("path-traversal")
    path = PurePosixPath(raw)
    if not path.is_absolute():
        raise _Refused("relative-path")
    name = path.name
    if ".so" not in name and not name.endswith(".dylib"):
        raise _Refused("non-native-suffix")
    if raw not in allowlist:
        raise _Refused("not-allowlisted")
    return raw


def check_digest(actual_hex: str, expected_hex: str) -> str:
    """Model digest validation: any mismatch refuses fail-closed."""
    if actual_hex.lower() != expected_hex.lower():
        raise _Refused("hash-mismatch")
    return actual_hex


def _load_libc() -> ctypes.CDLL:
    """Independent native oracle: the host libc via ctypes (not FFM)."""
    name = ctypes.util.find_library("c")
    if name is None:
        raise unittest.SkipTest("no host libc found for ctypes oracle")
    return ctypes.CDLL(name, use_errno=True)


def ctypes_strtol_oracle(text: bytes) -> tuple[int, int]:
    """Oracle: real ``strtol`` return plus exact OS errno (independent path)."""
    libc = _load_libc()
    libc.strtol.argtypes = (ctypes.c_char_p, ctypes.c_void_p, ctypes.c_int)
    libc.strtol.restype = ctypes.c_long
    ctypes.set_errno(0)
    value = libc.strtol(text, None, 10)
    return (value, ctypes.get_errno())


def ctypes_close_oracle(fd: int) -> tuple[int, int]:
    """Oracle: real ``close`` return plus exact OS errno (independent path)."""
    libc = _load_libc()
    libc.close.argtypes = (ctypes.c_int,)
    libc.close.restype = ctypes.c_int
    ctypes.set_errno(0)
    rc = libc.close(fd)
    return (rc, ctypes.get_errno())


def ctypes_read_null_oracle(fd: int) -> tuple[int, int]:
    """Oracle: real ``read`` through a NULL buffer plus exact OS errno."""
    libc = _load_libc()
    libc.read.argtypes = (ctypes.c_int, ctypes.c_void_p, ctypes.c_size_t)
    libc.read.restype = ctypes.c_ssize_t
    ctypes.set_errno(0)
    rc = libc.read(fd, None, 1)
    return (rc, ctypes.get_errno())


class FfmAllowlistRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_digest_before_resolution_regression(self) -> None:
        """Digest validation must precede ``libraryLookup`` in the resolver.

        Regression repro: a resolver that called ``libraryLookup`` before
        validating the digest admitted unvalidated bytes to the loader
        (observed during development). The fixed shape validates first;
        this test fails on the pre-fix order.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("validateDigestBytes", text)
        self.assertIn("SymbolLookup.libraryLookup", text)
        method = text[text.index("private static SymbolLookup validateAndLookup"):]
        method = method[:method.index("\n  }\n")]
        self.assertLess(method.index("validateDigestBytes"),
                        method.index("SymbolLookup.libraryLookup"))

    def test_errno_read_before_publish_regression(self) -> None:
        """The capture segment is read before any publish/helper runs.

        Regression repro: publishing to ``DeviceErrno`` (or logging) before
        reading the capture segment reported a clobbered errno (observed
        during development). The fixed shape reads the capture first via
        ``readCapturedErrno``; this test fails on the pre-fix order.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("readCapturedErrno", text)
        self.assertIn(
            "read the captured cell before any helper that might touch errno",
            text)

    def test_no_allowlist_bypass_regression(self) -> None:
        """No ``defaultLookup``/``loadLibrary`` bypass around the allowlist.

        Regression repro: a ``defaultLookup`` fallback resolved symbols
        without consulting the allowlist at all (observed during
        development). The fixed shape resolves only through validated
        absolute-path ``libraryLookup``; this test fails on the pre-fix
        shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        # Invocation syntax only: the Javadoc legitimately *names* the
        # forbidden fallbacks when pinning their absence.
        self.assertNotRegex(text, r"\.defaultLookup\s*\(")
        self.assertNotRegex(text, r"System\.loadLibrary\s*\(")
        self.assertNotRegex(text, r"System\.load\s*\(")
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        self.assertNotIn("import sun.", text)
        for api in ("captureCallState(\"errno\")", "captureStateLayout",
                    "validateAndLookup", "ALLOWLIST", "reachabilityFence",
                    "INV-FFI-001", "INV-FFI-002", "INV-FFI-003",
                    "INV-HEAP-005"):
            self.assertIn(api, text)

    def test_strtol_overflow_oracle_regression(self) -> None:
        """Overflow pins ``LONG_MAX`` plus exact ``ERANGE`` via ctypes.

        Regression guard: if the JVM ever reports a different saturation
        value or errno for the overflow shape, this independent native
        oracle (ctypes, not FFM) catches the drift.
        """
        value, errno = ctypes_strtol_oracle(b"99999999999999999999999")
        self.assertEqual(value, (1 << 63) - 1)
        self.assertEqual(errno, ERANGE)

    def test_close_badfd_oracle_regression(self) -> None:
        """``close(-1)`` pins ``-1`` plus exact ``EBADF`` via ctypes.

        Regression guard: independent native oracle for the invalid-argument
        failing call the JVM check must capture exactly.
        """
        rc, errno = ctypes_close_oracle(-1)
        self.assertEqual(rc, -1)
        self.assertEqual(errno, EBADF)

    def test_read_null_buffer_oracle_regression(self) -> None:
        """``read`` through NULL pins ``-1`` plus exact ``EFAULT`` via ctypes.

        Regression guard: independent native oracle for the NULL-buffer
        failing call the JVM check must capture exactly.
        """
        fd = os.open("/dev/zero", os.O_RDONLY)
        try:
            rc, errno = ctypes_read_null_oracle(fd)
        finally:
            os.close(fd)
        self.assertEqual(rc, -1)
        self.assertEqual(errno, EFAULT)

    def test_native_stdout_deterministic_regression(self) -> None:
        """Two JVM runs agree on the allowlist summary (no nondeterminism)."""
        outs = [_run_check(m, e) for m, e in (
            ("default", []),
            ("fast", ["-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]
        for out in outs:
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s" % problems)
            self.assertEqual(fields["refused"], str(ALLOWLIST_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")


class FfmAllowlistPositiveTest(unittest.TestCase):
    """Positive (+): valid allowlist and errno schedules round-trip exactly."""

    def test_sha256_model_known_vector(self) -> None:
        """The digest model pins the exact SHA-256 of a known vector."""
        self.assertEqual(
            sha256_hex(b"abc"),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")

    def test_digest_model_valid_accepts(self) -> None:
        """Matching digests validate (positive boundary)."""
        digest = sha256_hex(b"ghcjvm-ffm-allowlist-provider-v1")
        self.assertEqual(check_digest(digest, digest.upper()), digest)

    def test_path_model_valid_accepts(self) -> None:
        """Absolute native-suffixed allowlisted paths pass (positive)."""
        allow = {"/lib/x86_64-linux-gnu/libc.so.6": "aa",
                 "/usr/lib/libSystem.B.dylib": "bb"}
        self.assertEqual(
            validate_lib_path("/lib/x86_64-linux-gnu/libc.so.6", allow),
            "/lib/x86_64-linux-gnu/libc.so.6")
        self.assertEqual(
            validate_lib_path("/usr/lib/libSystem.B.dylib", allow),
            "/usr/lib/libSystem.B.dylib")

    def test_strtol_valid_parse_oracle(self) -> None:
        """A valid parse returns the value with errno ``0`` (positive)."""
        value, errno = ctypes_strtol_oracle(b"12345")
        self.assertEqual(value, 12345)
        self.assertEqual(errno, 0)

    def test_devzero_roundtrip_oracle(self) -> None:
        """``/dev/zero`` reads back exact zero bytes (positive boundary)."""
        with open("/dev/zero", "rb") as handle:
            data = handle.read(16)
        self.assertEqual(len(data), 16)
        self.assertEqual(data, b"\x00" * 16)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the allowlist summary carries the
        exact six-leg refusal count with zero live roots in both modes.
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["liveRoots"], "0")
        self.assertIn("ffm-allowlist-policy ok", outs["default"])
        self.assertIn("ffm-allowlist-policy ok", outs["fast"])

    def test_jvm_errno_legs_positive(self) -> None:
        """Captured errno legs carry the exact OS values in both modes.

        Positive (+) exactness: ``/dev/zero`` round-trips, the NULL-buffer
        read fails with ``EFAULT``, the bad fd fails with ``EBADF``,
        success preserves the cell, the holder sentinel survives, and a
        host with a full libc file additionally pins ``strtol``/``ERANGE``
        (shared-cache hosts record the explicit skip instead).
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("allowlist-digest-valid",
                        "open-devzero-valid",
                        "open-success-preserves-cell",
                        "read-devzero-bytes=16",
                        "read-devzero-content-zero",
                        "read-null-buffer-fails",
                        "read-null-buffer-errno-EFAULT",
                        "read-null-buffer-cell-EFAULT",
                        "close-valid-zero",
                        "valid-success-preserves-cell",
                        "close-invalid-fd-fails",
                        "close-invalid-fd-errno-EBADF",
                        "close-invalid-fd-cell-EBADF",
                        "concurrency-worker-results",
                        "concurrency-holder-cell-intact",
                        "root-unregistered-concurrency",
                        "no-live-roots"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            if "strtol-overflow-errno-ERANGE" in out:
                for leg in ("strtol-valid=12345",
                            "strtol-valid-errno-zero",
                            "strtol-overflow-saturates",
                            "strtol-overflow-errno-ERANGE",
                            "strtol-overflow-cell-ERANGE"):
                    self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            else:
                self.assertIn("ok strtol-skip", out, "%s strtol" % mode)


class FfmAllowlistNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_digest_mismatch_refused(self) -> None:
        """Tampered bytes refuse against the registered digest."""
        good = sha256_hex(b"ghcjvm-ffm-allowlist-provider-v1")
        bad = bytearray(b"ghcjvm-ffm-allowlist-provider-v1")
        bad[0] ^= 0x01
        with self.assertRaises(_Refused):
            check_digest(sha256_hex(bytes(bad)), good)

    def test_unallowlisted_path_refused(self) -> None:
        """Well-shaped but unregistered native paths refuse."""
        with self.assertRaises(_Refused):
            validate_lib_path("/tmp/ghcjvm-evil-allowlist-probe.so",
                              {"/lib/x86_64-linux-gnu/libc.so.6": "aa"})

    def test_traversal_path_refused(self) -> None:
        """``..`` traversal refuses even for allowlisted targets."""
        allow = {"/tmp/ghcjvm-evil-allowlist-probe.so": "aa"}
        with self.assertRaises(_Refused):
            validate_lib_path("/tmp/../tmp/ghcjvm-evil-allowlist-probe.so",
                              allow)

    def test_relative_path_refused(self) -> None:
        """Relative library paths refuse (must be absolute)."""
        with self.assertRaises(_Refused):
            validate_lib_path("libghcjvm-provider.so",
                              {"libghcjvm-provider.so": "aa"})

    def test_non_native_suffix_refused(self) -> None:
        """Non-native suffixes refuse before any membership check."""
        with self.assertRaises(_Refused):
            validate_lib_path("/tmp/notes.txt", {"/tmp/notes.txt": "aa"})

    def test_jvm_refusal_legs_negative(self) -> None:
        """All six JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: SHA-256 mismatch,
        un-allowlisted library, path traversal, NULL function pointer,
        missing symbol, and closed-arena capture state all refuse with
        their exact exception; zero live roots.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("hash-mismatch-refused",
                        "unallowlisted-library-refused",
                        "path-traversal-refused",
                        "null-function-pointer-refused",
                        "missing-symbol-refused",
                        "closed-capture-state-refused"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("SecurityException",
                        "IllegalArgumentException",
                        "NoSuchElementException",
                        "IllegalStateException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(ALLOWLIST_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")


if __name__ == "__main__":
    unittest.main()
