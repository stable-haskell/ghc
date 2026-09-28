# SPDX-License-Identifier: Apache-2.0
"""XB-1: the unknown-result-lane fallback fails closed for non-raise primops.

X0b's fallback wrote `"lifted"` for ANY primop with an unknowable result
lane (fail-open). XB-1 restricts the `"lifted"` representative (spec V8.1)
to the five never-returning raise primops (`raise#`, `raiseIO#`,
`raiseUnderflow#`, `raiseOverflow#`, `raiseDivZero#`); every other primop
with an unknowable result lane refuses the module (`Left
["representation not known: operation result"]`, frontend rc=3, no
document).

No source program reaches the non-raise branch: GHC's
representation-polymorphism check rejects every other rep-poly primop use
(GHC-55287), and only the raise family has a result-only representation
variable (pinned `primops.txt.pp`). So the negative is a synthetic-STG
probe: `fixtures/xb1-failclosed/Xb1Probe.hs` builds `StgOpApp` nodes by
hand and calls the frontend's exported `exportModule` directly. The probe
is compiled against the worktree's `frontend/src`, so it tests exactly
the exporter sources under `check`:

- non-raise (`+#`) at `b :: TYPE r` is refused with the exact message;
- each of the five raise primops at `b :: TYPE r` keeps `["lifted"]`;
- non-raise (`+#`) at `Int#` keeps the exact `["int"]`.

Failing-first: on the parent (pre-XB-1 `Export.hs`) the probe's negative
case exports with the placeholder, the probe exits 1, and this test
FAILS. Replay by copying this file and `fixtures/xb1-failclosed/` into a
scratch worktree at the parent and running this module there.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "xb1-failclosed"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
FRONTEND_SRC = ROOT / "frontend" / "src"
TIMEOUT = 600

PROBE_CHECKS = [
    "XB1 non-raise-unknown-refused: PASS",
    "XB1 raise-kept: PASS",
    "XB1 raiseIO-kept: PASS",
    "XB1 raiseUnderflow-kept: PASS",
    "XB1 raiseOverflow-kept: PASS",
    "XB1 raiseDivZero-kept: PASS",
    "XB1 non-raise-concrete-kept: PASS",
    "XB1 SUMMARY: 7/7 pass",
]


def oracle() -> Path:
    return Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"])


def build_probe(work: Path) -> Path:
    """Compile Xb1Probe.hs against the worktree's frontend sources."""
    ghc = oracle() / "bin" / "ghc"
    if not ghc.is_file():
        raise AssertionError(f"oracle {ghc} is not realized")
    probe = work / "xb1probe"
    r = procgroup.run(
        [str(ghc), "-O0", "-Wall", "-package", "ghc",
         "-i" + str(FRONTEND_SRC), "-outputdir", str(work / "out"),
         "-o", str(probe), str(FIXTURES / "Xb1Probe.hs")],
        cwd=work, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"probe build failed:\n{r.stderr}")
    return probe


class FailClosedFallback(unittest.TestCase):
    def test_non_raise_unknown_lane_refused_raise_lanes_kept(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            probe = build_probe(work)
            r: subprocess.CompletedProcess = procgroup.run(
                [str(probe)], cwd=work, capture_output=True, text=True,
                timeout=TIMEOUT)
            self.assertEqual(
                r.returncode, 0,
                f"probe failed (pre-XB-1 exporter gates nothing):\n{r.stdout}\n{r.stderr}")
            for line in PROBE_CHECKS:
                self.assertIn(line, r.stdout)


if __name__ == "__main__":
    unittest.main()
