# SPDX-License-Identifier: Apache-2.0
"""Check the pinned STM reexports and process wrapper ownership."""
import json
from pathlib import Path
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import build_testsuite_closure as btc

SYNC = "GHC.Internal.Conc.Sync"


def module(mod, *names):
    return {"bindings": [{"kind": "bind", "binds": [
        {"binder": {"id": {"module": mod, "name": name, "entity": "binding"}}}
        for name in names]}]}


class PinnedOwners(unittest.TestCase):
    def test_regression_fresh_optimized_batch(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for unit, mod, names in [
                ("stm-2.5.3.1", "Control.Concurrent.STM.TVar", ["modifyTVar", "stateTVar"]),
                ("process-1.6.29.0", "System.Process", ["createProcess", "readProcess"]),
                ("process-1.6.29.0", "System.Process.Posix", ["createProcess_Internal"]),
            ]:
                (root / f"{unit}_{mod}.jstg.json").write_text(
                    json.dumps(module(mod, *names), separators=(",", ":")))
            tracked = {"stm-2.5.3.1", "process-1.6.29.0"}
            self.assertFalse(tracked & btc._stale_batch_units(root))
            for f in root.glob("*.json"):
                old = f.read_text()
                f.write_text("{}")
                self.assertIn(f.name.split("_")[0], btc._stale_batch_units(root))
                f.write_text(old)

    def test_positive_actual_definitions(self):
        btc._check_sync_definitions(module(SYNC, "newTVar", "readTVar"))

    def test_negative_imports_are_not_definitions(self):
        for bad in [None, {}, module("GHC.Conc", "newTVar", "readTVar"),
                    dict(module(SYNC, "newTVar"), externals=[{"name": "readTVar"}]),
                    module(SYNC, "readTVar")]:
            with self.assertRaisesRegex(ValueError, "GHC.Internal.Conc.Sync"):
                btc._check_sync_definitions(bad)
