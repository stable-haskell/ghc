# SPDX-License-Identifier: Apache-2.0
"""Native oracle for the H0 literal bytes.

putStr of a literal, not putStrLn. The JVM stores those bytes in a static
Addr#. This test does not run a JVM program and does not observe the bytes
on the JVM.
"""

from __future__ import annotations

import importlib.util
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
EXPECTED = b"Hello JVM!"


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def oracle_ghc(root: Path) -> Path:
    manifest = json.loads((root / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    return Path(manifest["nix_output_path"]) / "bin" / "ghc"


class H0StringBytes(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        sys.path.insert(0, str(SCRIPTS))
        cls.procgroup = load_module("procgroup_h0", SCRIPTS / "procgroup.py")
        cls.sandbox = load_module("jvm_sandbox_h0", SCRIPTS / "jvm_sandbox.py")
        cls.agent_env = load_module("agent_env_h0", SCRIPTS / "agent_env.py")

    def test_native_putstr_is_the_literal_bytes(self) -> None:
        ghc = oracle_ghc(ROOT)
        self.assertTrue(ghc.is_file(), f"oracle ghc missing: {ghc}")
        src = ROOT / "tests" / "h0" / "HelloBytes.hs"
        work = Path(tempfile.mkdtemp(prefix="h0-string-"))
        try:
            shutil.copy(src, work / "Main.hs")
            build = self.procgroup.run(
                [str(ghc), "--make", "-O0", "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"],
                cwd=work,
                timeout=180,
                env=self.agent_env.sanitize_env(),
            )
            self.assertEqual(
                build.returncode,
                0,
                f"oracle build failed rc={build.returncode}\n{build.stderr}",
            )
            prog = work / "prog"
            record = self.sandbox.launch(
                [str(prog)],
                readable=self.sandbox.native_inputs(prog),
                timeout=30,
                cpu_seconds=60,
                jdk=None,
            )
            self.assertIsNone(record.ended, f"native run ended by {record.ended}")
            stdout = record.stdout if isinstance(record.stdout, bytes) else record.stdout.encode()
            self.assertEqual(record.status, 0, stdout)
            self.assertEqual(stdout, EXPECTED)
        finally:
            shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
