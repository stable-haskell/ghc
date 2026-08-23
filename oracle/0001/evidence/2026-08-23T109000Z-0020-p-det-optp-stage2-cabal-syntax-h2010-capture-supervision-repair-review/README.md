<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture supervision repair review (109000Z)

Fresh read-only operations/correctness review of the 108000Z-prescribed supervisor
repair for the H2010 capture path only.

## Verdict

| Question | Answer |
|----------|--------|
| F108-H1 resolved (no-output cap)? | **YES** — `run_supervised` polls log growth; no `readline()` |
| F108-H2 resolved (orphan on SIGTERM)? | **YES** — `terminate_process_group` + `wait_process_group_gone` + SIGTERM/INT handlers |
| Capture retry MAY? | **YES** — technical prerequisite met; operator `AUTHORIZED` + single NEW-drv still required |
| Semantic wire MAY? | **NO** — H2010 ord=1 gate still unnamed |

## Evidence

- `supervise_nix_build.attempt1-broken.py` preserved (107000Z raw facts)
- `supervise_nix_build.py` successor delegates to `scripts/agent_supervisor.py`
- `tests/provenance/test_optp_stage2_cabal_syntax_h2010_capture_supervision_107000Z.py`
- `tests/foundation/test_supervisor.py` descendant reap tests
