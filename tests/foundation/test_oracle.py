#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import hashlib
import json
import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from run_oracle_0001 import CaptureError, write_expected_preflight  # noqa: E402
from verify_native_ghc_provenance import (  # noqa: E402
    MANIFEST,
    OracleGhcError,
    resolve_oracle_ghc,
)

HOST_CACHE_GHC = ROOT / ".cache/ghc-native/src/_build/dist/bin/ghc"
RUNNERS = (
    ROOT / "scripts/run_oracle_smoke.py",
    ROOT / "scripts/run_oracle_0001.py",
)


def _env(**extra: str) -> dict[str, str]:
    env = os.environ.copy()
    env.pop("GHC_ORACLE", None)
    env.update(extra)
    return env


def _run_runner(script: Path, args: list[str] | None = None, **extra_env: str) -> subprocess.CompletedProcess:
    argv = [sys.executable, str(script)]
    if args:
        argv.extend(args)
    return subprocess.run(
        argv,
        cwd=ROOT,
        capture_output=True,
        text=True,
        env=_env(**extra_env),
    )


class OracleSmokeGuardTests(unittest.TestCase):
    def test_oracle_sources_exist(self) -> None:
        names = {p.stem for p in (ROOT / "oracle/src").glob("*.hs")}
        self.assertEqual(names, {"Hello", "Arith", "Seq", "Bottom", "Adt"})

    def test_runners_do_not_default_to_host_cache(self) -> None:
        for script in RUNNERS:
            text = script.read_text(encoding="utf-8")
            self.assertNotIn(
                ".cache/ghc-native/src/_build/dist/bin/ghc",
                text,
                msg=f"{script.name} still defaults to the unbound host cache compiler",
            )
            self.assertIn("resolve_oracle_ghc", text)
            self.assertIn("artifacts/native-ghc/manifest.json", text)

    def test_missing_native_ghc_fails_closed(self) -> None:
        proc = _run_runner(ROOT / "scripts/run_oracle_smoke.py", ["--ghc", "/no/such/ghc"])
        self.assertEqual(proc.returncode, 2)
        self.assertIn("not bound", proc.stderr.lower())
        self.assertNotIn("native oracle GHC not found", proc.stderr)

    def test_oracle_0001_missing_compiler_fails_closed(self) -> None:
        proc = _run_runner(ROOT / "scripts/run_oracle_0001.py", ["--ghc", "/no/such/ghc"])
        self.assertEqual(proc.returncode, 2)
        self.assertIn("not bound", proc.stderr.lower())
        self.assertNotIn("native oracle GHC not found", proc.stderr)

    def test_host_cache_override_is_rejected(self) -> None:
        """AC10 round 9, H1. This began by asserting HOST_CACHE_GHC.is_file()
        with the message "F13 host binary must still exist to reject". That
        belief is false, and measuring it is what settled the matter: the
        runner rejects the path whether or not the file exists --

            run_oracle_0001.py --ghc .cache/ghc-native/.../ghc   (absent)
            rc=2  "refusing unbound host binary ... .cache/ghc-native is not
                   bound by the manifest"

        Rejection is by PATH, not by existence. The assertion protected
        nothing and gated the whole test on a gitignored 170 MB build product,
        so `make check` was red on a clean clone for a SECOND reason that
        oracle/0003/evidence/2026-09-06-h8-clean-checkout/ANALYSIS.md did not
        record. Every assertion about BEHAVIOUR below is unchanged and now
        runs everywhere instead of only on a machine carrying that binary.
        """
        for script in RUNNERS:
            proc = _run_runner(script, ["--ghc", str(HOST_CACHE_GHC)])
            self.assertEqual(proc.returncode, 2, proc.stderr)
            err = proc.stderr.lower()
            self.assertIn(".cache/ghc-native", err)
            self.assertTrue("not bound" in err or "refusing" in err)

    def test_ghc_oracle_env_unbound_is_rejected(self) -> None:
        for script in RUNNERS:
            proc = _run_runner(script, GHC_ORACLE="/no/such/ghc")
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertIn("not bound", proc.stderr.lower())

    def test_resolve_oracle_ghc_uses_committed_manifest(self) -> None:
        manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
        bound = Path(manifest["binary_path"])
        path = resolve_oracle_ghc()
        self.assertEqual(path, bound)
        self.assertTrue(path.is_file())
        digest = hashlib.sha256(path.read_bytes()).hexdigest()
        self.assertEqual(digest, manifest["binary_sha256"])
        accepted = resolve_oracle_ghc(override=bound)
        self.assertEqual(accepted, bound)

    def test_resolve_oracle_ghc_rejects_host_cache_and_unbound(self) -> None:
        with self.assertRaises(OracleGhcError) as unbound:
            resolve_oracle_ghc(override=Path("/no/such/ghc"))
        self.assertIn("not bound", str(unbound.exception).lower())
        with self.assertRaises(OracleGhcError) as host:
            resolve_oracle_ghc(override=HOST_CACHE_GHC)
        self.assertIn(".cache/ghc-native", str(host.exception))

    def test_write_expected_preflight_refuses_dirty_existing_and_failures(self) -> None:
        with self.assertRaises(CaptureError):
            write_expected_preflight(dirty=True, expected_exists=False, compile_failures=[])
        with self.assertRaises(CaptureError):
            write_expected_preflight(dirty=False, expected_exists=True, compile_failures=[])
        with self.assertRaises(CaptureError):
            write_expected_preflight(
                dirty=False, expected_exists=False, compile_failures=["WeakKeyDeadCycle"]
            )
        write_expected_preflight(dirty=False, expected_exists=False, compile_failures=[])


if __name__ == "__main__":
    unittest.main()
