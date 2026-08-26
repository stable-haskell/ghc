# 071100Z D9c evidence-only integration candidate

Prepares a safe evidence-only integration candidate after discarding the experimental supervision episode.

## Accepted (candidate scope)

- **D9b** `042300Z` capture evidence + `053000Z` post-run review
- Corrected `artifact-hashes.json` (no self-hash), `target-artifact-hashes.json`, `errata.json`, exact transcripts

## Held (evidence only, not integrated)

- **D9c** concept in `054000Z` launch-contract + fixtures
- Review history `055000Z`, `063000Z`, `065000Z` with **findings open**

## Discarded (not integrated)

Experimental code from supervisor rabbit-hole episode:

- `scripts/nix_process_attribution.py`
- `scripts/disk_watch.py`
- `scripts/d9c_launch_contract.py`
- `tests/foundation/test_nix_process_attribution.py`
- `tests/provenance/test_d9c_launch_contract.py`
- `tests/provenance/test_d9c_instrumented_same_drv_check_054000Z.py`

## Restored to HEAD

- `scripts/agent_supervisor.py`
- `tests/foundation/test_supervisor.py`

## Verdict

| Field | Value |
|-------|-------|
| integration | **false** |
| integration_candidate | **true** |
| evidence_only | **true** |
| launch / fix / retry / wire20 | **false** |

## Next gate

One fresh **evidence-only integration review**. No build, live proof, launch, or commit until separately authorized.
