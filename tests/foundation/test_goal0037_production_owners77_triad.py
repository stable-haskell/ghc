# SPDX-License-Identifier: Apache-2.0
"""Production compiler and runtime must admit exactly the same guest owners."""
from pathlib import Path
import re
import unittest

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
MSTG = ROOT / "native-hs/mstg"


def owners(source, start, end):
    body = source.split(start, 1)[1].split(end, 1)[0]
    return re.findall(r'"ghcjvm/rts/([A-Za-z0-9_$]+)"', re.sub(r'(?://|--).*', '', body))


class ProductionOwners(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.general = owners((RTS / "Loader.java").read_text(), "RTS_ALLOWLIST = Set.of(", ");")
        cls.ledger = (RTS / "PosixGuestCalls.java").read_text()
        cls.restricted = owners(cls.ledger, "METHODS = Map.ofEntries(", "));")
        cls.loader = cls.general + cls.restricted
        cls.compiler = owners((MSTG / "JvmEmitVerify.hs").read_text(), "loaderRtsAllowlist =\n", "\n  ]")

    def test_regression_char8(self):
        # The 424-document production build refused the Char8 guest
        # after emission, although the RTS already admitted its helper.
        self.assertIn("ByteStringPrimitives", self.loader)
        self.assertIn("ByteStringPrimitives", self.compiler)

    def test_regression_shared_caf_owner(self):
        # HsVarsReal was lowered, then refused by production ABI preflight
        # because only the JVM loader recognized this exact store owner.
        self.assertIn("HsVarsStore", self.loader)
        self.assertIn("HsVarsStore", self.compiler)

    def test_positive_exact_mirror_and_real_ffi_entries(self):
        self.assertCountEqual(self.loader, self.compiler)
        self.assertEqual(len(self.loader), len(set(self.loader)))
        lower = (MSTG / "JvmProductionLower.hs").read_text()
        for owner in ("PosixIdentityOps", "TextPrimitives", "StaticPtrOps", "PosixExecOps",
                      "ProcessWaitOps", "BoundEntryOps", "PosixSignalOps", "PosixDlOps", "HsVarsStore"):
            with self.subTest(owner=owner):
                self.assertIn(owner, self.loader)
                self.assertIn(owner, lower)
                self.assertTrue((RTS / (owner + ".java")).is_file())

    def test_negative_runtime_controls_and_lookalikes(self):
        for owner in ("Main", "JarMain", "Dispatcher", "Loader", "Linker", "RtsFlags",
                      "HsVarsStoreExtra", "HsVarsStore$Slot", "PosixSignalOps$Lease", "ByteStringPrimitivesExtra", "SignalIngressDrain"):
            self.assertNotIn(owner, self.compiler)
            self.assertNotIn(owner, self.loader)
        self.assertNotIn("PosixSignalOps", self.general)
        signal = self.ledger.split('"ghcjvm/rts/PosixSignalOps", Set.of(', 1)[1].split('))', 1)[0]
        self.assertCountEqual(re.findall(r'"([^"]+)"', signal),
                              ["readNoCldstop()J", "writeNoCldstop(J)V"])
