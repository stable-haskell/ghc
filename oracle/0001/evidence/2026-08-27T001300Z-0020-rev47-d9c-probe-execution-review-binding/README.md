# D9c execution-review dual-commit binding (001300Z)

Bounded design + implementation slice from probe commit `277ae6c467ed2a1c2e3cfe95dff4a3e243616e5b`, preflight commit `4f8d801ded975c7c1b7871de3659c2ca239c578a`, and report commit `3c2dd80d06aec4d21edcfde9babbd08b1482e0f8`.

**No live probe execution. No true execution-review permission record.**

## Scope

| Artifact | Role |
|---|---|
| `probe-contract.json` (design) | `required_execution_evidence_id`, dual-commit binding, no CLI contract override |
| `scripts/d9c_live_attribution_probe.py` | Pinned contract only; confined `validate_probe_evidence_directory` |
| `Makefile` | `d9c-attribution-probe-run` requires `EVIDENCE_DIR`; never creates permission files |
| `tests/provenance/test_d9c_live_attribution_probe_execution_review_binding.py` | Stale/partial binding, missing evidence dir, bypass guards |

## Execution-review binding

Operator `execution-review.json` must bind **both**:

- `implementation_commit` → `277ae6c467ed2a1c2e3cfe95dff4a3e243616e5b`
- `preflight_implementation_commit` → `4f8d801ded975c7c1b7871de3659c2ca239c578a`

Plus existing gates: `baseline_commit`, drv token, contract hash, `required_execution_evidence_id` (not 211500Z implementation id), false permission flags.

Live execution evidence directory must be exactly `oracle/0001/evidence/2026-08-27T003500Z-0020-rev47-d9c-live-attribution-probe-execution`.

## Supervised probe entry

```bash
make d9c-attribution-probe-run EVIDENCE_DIR=oracle/0001/evidence/2026-08-27T003500Z-0020-rev47-d9c-live-attribution-probe-execution
```

Requires existing evidence directory with `AUTHORIZED`, `authorized.json`, bound `execution-review.json`, and all preflight hooks. The target **never** creates permission files.

## Red evidence (parent state at 3c2dd80)

| | Value |
|---|-------|
| Command | `python3 -m unittest tests.provenance.test_d9c_live_attribution_probe_execution_review_binding -v` |
| Exit status | **1** |
| Failure kind | ImportError: `ORACLE_0001_EVIDENCE_ROOT`, `run_probe_cli`, `validate_probe_evidence_directory` missing from probe module |
| Capture | Binding test module injected at baseline `3c2dd80`; module import failed before individual test methods ran |

Artifacts: `parent-state-red-test-output.txt`, `red-test-summary.json`.

## Green evidence (post-remediation)

| | Value |
|---|-------|
| Command | `python3 -m unittest tests.provenance.test_d9c_live_attribution_probe_execution_review_binding -v` |
| Exit status | **0** |
| Focused suite | **20/20 OK** |

Artifacts: `green-test-output.txt`, `green-test-summary.json`.

## Hash manifest

Authoritative set in `artifact-hashes.json` **excludes** `SHA256SUMS` and `artifact-hashes.json` (223000Z pattern).

Verify:

```bash
cd oracle/0001/evidence/2026-08-27T001300Z-0020-rev47-d9c-probe-execution-review-binding
shasum -a 256 -c SHA256SUMS
```

Cross-check JSON manifest:

```bash
python3 - <<'PY'
import hashlib, json
from pathlib import Path
root = Path(".")
manifest = json.loads((root / "artifact-hashes.json").read_text())
for name, expected in manifest["files"].items():
    got = hashlib.sha256((root / name).read_bytes()).hexdigest()
    assert got == expected, f"{name}: {got} != {expected}"
print("artifact-hashes.json OK")
PY
```

## Review

- **`execution-review-binding-adversarial-review-corrected.json`**: accepted after coordinator audit remediation; `probe_execution_permitted` false
- **`execution-review-binding-adversarial-review.json`**: **SUPERSEDED**
- **`prior-test-failure-analysis.json`**: in-progress fixture mismatch (not flake) for one interim gate run

## Still open

- `D9C-PROBE-P1-02`: operator execution review with `probe_execution_permitted: true` (not created)
- `D9C-IMPL-P1-06`: live drv-token association unvalidated

## Hard false

nix build / live probe / Rev47 build / launch / retry / wire20 / push / true execution permission record
