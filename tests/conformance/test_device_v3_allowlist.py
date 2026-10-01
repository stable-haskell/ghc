# SPDX-License-Identifier: Apache-2.0
"""Device v3: the ADR 0015 versioned allowlist file is well-formed.

Every row carries the six required fields (symbol, convention, C signature,
Java behaviour, errno mapping, test). Exact-value pins guard the contract a
reader will implement from: symbol/convention/safety triples, the C
signatures, the carried H1 label, and the Java classes. This test names the
production classes (DeviceWrite, DeviceTty, DevicePoll, DeviceLocale,
DeviceThreads, DeviceErrno) so the java-gating test sees the suite drive
them through ghcjvm.rts.DeviceCheck.
"""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ALLOWLIST = ROOT / "docs" / "adr" / "0015-allowlist-v3.json"

REQUIRED_ROW_FIELDS = (
    "symbol",
    "convention",
    "c_signature",
    "java_behaviour",
    "errno_mapping",
    "test",
)

# (symbol, convention, safety) for every version-3 row.
EXPECTED_TRIPLES = [
    ("write", "capi", "unsafe"),  # H1 row, carried from ADR version 2
    ("write", "capi", "unsafe"),  # ghc-internal c_write
    ("write", "capi", "safe"),  # ghc-internal c_safe_write
    ("isatty", "ccall", "unsafe"),
    ("fdReady", "ccall", "safe"),
    ("fdReady", "ccall", "unsafe"),
    ("localeEncoding", "ccall", "unsafe"),
    ("rtsSupportsBoundThreads", "ccall", "unsafe"),
    ("__hscore_get_errno", "ccall", "unsafe"),
]

EXPECTED_C_SIGNATURES = {
    "write": "ssize_t write(int fd, const void *buf, size_t count)",
    "isatty": "int isatty(int fd)",
    "fdReady": "int fdReady(int fd, bool write, int64_t msecs, bool isSock)",
    "localeEncoding": "const char *localeEncoding(void)",
    "rtsSupportsBoundThreads": "HsBool rtsSupportsBoundThreads(void)",
    "__hscore_get_errno": "int __hscore_get_errno(void)",
}

# Row symbol -> the production Java class implementing it.
EXPECTED_JAVA_CLASS = {
    "write": "ghcjvm.rts.DeviceWrite",
    "isatty": "ghcjvm.rts.DeviceTty",
    "fdReady": "ghcjvm.rts.DevicePoll",
    "localeEncoding": "ghcjvm.rts.DeviceLocale",
    "rtsSupportsBoundThreads": "ghcjvm.rts.DeviceThreads",
    "__hscore_get_errno": "ghcjvm.rts.DeviceErrno",
}

# (symbol, safety, carried) -> the exact Class.method(signature) string the
# row must name. A signature drift (e.g. fdReady boolean flags instead of
# the long words CBool lowers to) fails here, not in a reader.
EXPECTED_JAVA = {
    ("write", "unsafe", True): "ghcjvm.rts.FdWrite.write(long fd, Object addr, long count)",
    ("write", "unsafe", False): "ghcjvm.rts.DeviceWrite.write(long fd, Object addr, long count)",
    ("write", "safe", False): "ghcjvm.rts.DeviceWrite.write(long fd, Object addr, long count)",
    ("isatty", "unsafe", False): "ghcjvm.rts.DeviceTty.isatty(long fd)",
    ("fdReady", "safe", False): "ghcjvm.rts.DevicePoll.ready(long fd, long write, long msecs, long isSock)",
    ("fdReady", "unsafe", False): "ghcjvm.rts.DevicePoll.ready(long fd, long write, long msecs, long isSock)",
    ("localeEncoding", "unsafe", False): "ghcjvm.rts.DeviceLocale.encodingBytes()",
    ("rtsSupportsBoundThreads", "unsafe", False): "ghcjvm.rts.DeviceThreads.boundThreads()",
    ("__hscore_get_errno", "unsafe", False): "ghcjvm.rts.DeviceErrno.get()",
}


class AllowlistV3(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.doc = json.loads(ALLOWLIST.read_text(encoding="utf-8"))

    def test_version_is_3(self) -> None:
        self.assertEqual(self.doc["allowlist_version"], 3)
        self.assertEqual(self.doc["adr"], "0015-hello-device-layer")

    def test_profile_names_every_inv_comp_003_axis(self) -> None:
        profile = self.doc["profile"]
        for axis in ("ghc_source", "jstg_abi", "rts_abi", "jvm", "machine_model", "platform_profile"):
            self.assertTrue(profile.get(axis), f"profile axis {axis} missing")

    def test_every_row_has_the_six_required_fields(self) -> None:
        rows = self.doc["rows"]
        self.assertEqual(
            sorted((r["symbol"], r["convention"], r["safety"]) for r in rows),
            sorted(EXPECTED_TRIPLES),
        )
        for row in rows:
            for field in REQUIRED_ROW_FIELDS:
                self.assertTrue(
                    row.get(field),
                    f"row {row.get('symbol')}/{row.get('safety')} lacks {field}",
                )

    def test_c_signatures_match_the_pinned_ghc_source(self) -> None:
        for row in self.doc["rows"]:
            self.assertEqual(
                row["c_signature"],
                EXPECTED_C_SIGNATURES[row["symbol"]],
                f"row {row['symbol']}/{row['safety']}",
            )

    def test_h1_row_carried_unchanged(self) -> None:
        carried = [r for r in self.doc["rows"] if r.get("carried")]
        self.assertEqual(len(carried), 1)
        row = carried[0]
        self.assertEqual(row["symbol"], "write")
        self.assertEqual(row["version_added"], 2)
        self.assertEqual(row["jstg_label"], "ghczuwrapperZC0ZCmainZCMainZCwrite")
        self.assertIn("ghcjvm.rts.FdWrite", row["java"])

    def test_new_rows_point_at_device_shims_and_pending_census_labels(self) -> None:
        for row in self.doc["rows"]:
            if row.get("carried"):
                continue
            self.assertEqual(row["version_added"], 3)
            self.assertIn(EXPECTED_JAVA_CLASS[row["symbol"]], row["java"])
            self.assertIsNone(row["jstg_label"], f"row {row['symbol']}")
            self.assertIn("pending-D-census", row["jstg_label_status"])

    def test_java_classes_exist(self) -> None:
        seen = set()
        for row in self.doc["rows"]:
            dotted = row["java"].split("(")[0].rsplit(".", 1)[0]
            seen.add(dotted)
        self.assertIn("ghcjvm.rts.FdWrite", seen)
        for dotted in sorted(seen):
            src = ROOT / "jvm" / "rts" / "src" / (dotted.replace(".", "/") + ".java")
            self.assertTrue(src.is_file(), f"missing {src}")

    def test_java_field_pins_the_full_method_signature_per_row(self) -> None:
        rows = self.doc["rows"]
        self.assertEqual(len(rows), len(EXPECTED_JAVA))
        for row in rows:
            key = (row["symbol"], row["safety"], bool(row.get("carried")))
            self.assertIn(key, EXPECTED_JAVA, f"unexpected row {key}")
            self.assertEqual(row["java"], EXPECTED_JAVA[key], f"row {key}")
            # The pinned signature must exist in the named source file, so a
            # drift between the row and the code fails here.
            dotted = row["java"].split("(")[0]
            params = row["java"][len(dotted):]
            cls, _, method = dotted.rpartition(".")
            src = ROOT / "jvm" / "rts" / "src" / (cls.replace(".", "/") + ".java")
            self.assertIn(
                f"{method}{params}",
                src.read_text(encoding="utf-8"),
                f"row {key}: {method}{params} not found in {src.name}",
            )

    def test_write_rows_name_the_dv6_buffer_dependency(self) -> None:
        for row in self.doc["rows"]:
            if row["symbol"] == "write" and not row.get("carried"):
                self.assertIn("DV-6", row["java_behaviour"], f"row {row['safety']}")
                self.assertIn("third address class", row["java_behaviour"], f"row {row['safety']}")

    def test_boundthreads_row_names_the_threaded_path_closure(self) -> None:
        rows = [r for r in self.doc["rows"] if r["symbol"] == "rtsSupportsBoundThreads"]
        self.assertEqual(len(rows), 1)
        self.assertIn("DV-10", rows[0]["java_behaviour"])
        self.assertIn("threadWaitWrite", rows[0]["java_behaviour"])

    def test_test_fields_name_real_tests(self) -> None:
        import importlib

        for row in self.doc["rows"]:
            dotted = row["test"].split("::")[0].replace("/", ".").removesuffix(".py")
            module = importlib.import_module(dotted)
            for part in row["test"].split("::")[1:]:
                self.assertTrue(
                    hasattr(module, part),
                    f"{row['test']}: {part} missing",
                )
                module = getattr(module, part)

    def test_profile_versions_equal_abi_java_and_profiles(self) -> None:
        abi_src = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Abi.java").read_text(
            encoding="utf-8"
        )

        def _abi_const(name: str) -> str:
            for line in abi_src.splitlines():
                if name in line and "=" in line and '"' in line:
                    return line.split('"')[1]
            raise AssertionError(f"Abi.java constant {name} not found")

        initial = json.loads((ROOT / "profiles" / "initial-profile.json").read_text(encoding="utf-8"))
        for axis, const in (("jstg_abi", "JSTG_ABI"), ("rts_abi", "RTS_ABI")):
            self.assertEqual(
                self.doc["profile"][axis],
                _abi_const(const),
                f"JSON profile.{axis} vs Abi.java {const}",
            )
            self.assertEqual(
                self.doc["profile"][axis],
                initial[axis],
                f"JSON profile.{axis} vs profiles/initial-profile.json",
            )
