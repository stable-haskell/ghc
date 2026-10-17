#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Worker-gate acceptance regression (thin orchestration wrapper).

Compiles the COMMITTED ``native-hs/jstg-reader/GateCheck.hs`` (plus
``Jstg/Gate.hs`` and ``Jstg/Json.hs``, read-only) with the pinned oracle
GHC only -- ``ghc --make`` into an owned ``/tmp`` dir, base-only, no
cabal -- then runs the resulting binary against the real captured O1
document and asserts exit 0 plus the real-worker-accepted line and all
nine negative-refused lines.

If the doc or the toolchain is absent: LOUD SKIP (not failure, not
acceptance). This file performs no product-code compiles beyond this
one bounded binary, runs nothing else, and edits no oracle or fixture.
"""
from __future__ import annotations

import hashlib
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
READER_DIR = ROOT / "native-hs" / "jstg-reader"
GATECHECK_SRC = READER_DIR / "GateCheck.hs"
GHC_BIN = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
GHC_SHA256 = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"
REAL_DOC = ROOT / "out" / "jstg-scalar-control-bound-20261016" / "O1" / (
    "demo-e2e-fliiilgw/JstgOnlyScalarConsumer.test_O1/artifacts/jstg"
    "/ScalarSupport.jstg.json"
)
NEGATIVE_LABELS = [
    "op-minus",
    "wrong-literal",
    "x-plus-x",
    "wrong-ref-ord",
    "extra-body-arg",
    "result-word",
    "kind-thunk",
    "missing-free",
    "missing-type-reps",
]


def loud_skip(message: str) -> None:
    print(f"LOUD SKIP test_worker_gate_vectors: {message}")
    raise unittest.SkipTest(message)


class WorkerGateVectorsTest(unittest.TestCase):
    def test_gatecheck_accepts_real_worker_refuses_negatives(self) -> None:
        if not GHC_BIN.is_file():
            loud_skip(f"pinned GHC absent: {GHC_BIN}")
        digest = hashlib.sha256(GHC_BIN.read_bytes()).hexdigest()
        if digest != GHC_SHA256:
            self.fail(
                f"REFUSED: GHC binary sha256 mismatch: got {digest}, "
                f"want {GHC_SHA256}"
            )
        if not GATECHECK_SRC.is_file():
            loud_skip(f"committed GateCheck.hs absent: {GATECHECK_SRC}")
        if not REAL_DOC.is_file():
            loud_skip(f"real captured O1 doc absent: {REAL_DOC}")
        with tempfile.TemporaryDirectory(prefix="worker-gate-") as tmp:
            binary = Path(tmp) / "gatecheck"
            compile_proc = subprocess.run(
                [
                    str(GHC_BIN),
                    "--make",
                    f"-i{READER_DIR}",
                    str(GATECHECK_SRC),
                    "-o",
                    str(binary),
                    "-outputdir",
                    tmp,
                ],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(
                compile_proc.returncode,
                0,
                f"GateCheck compile failed:\n{compile_proc.stderr}",
            )
            run_proc = subprocess.run(
                [str(binary), str(REAL_DOC)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(
                run_proc.returncode,
                0,
                f"GateCheck exited {run_proc.returncode}:\n"
                f"{run_proc.stdout}\n{run_proc.stderr}",
            )
            self.assertIn("real-O1-worker accepted", run_proc.stdout)
            for label in NEGATIVE_LABELS:
                self.assertIn(
                    f"negative refused: {label}", run_proc.stdout
                )


if __name__ == "__main__":
    unittest.main()
