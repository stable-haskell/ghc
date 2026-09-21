<!-- SPDX-License-Identifier: Apache-2.0 -->
# Integration gate, attempt 1 — TMPDIR inside the tree

FACT. `spikes-build-check` on master `9cc9b323` passed all six spikes
(exit 0). Log: `spikes-build-check.log`.

FACT. The first `check-report` set `TMPDIR` to
`oracle/0000/evidence/2026-09-22-periodic-review-1334-integration-gate/check-report-tmp`,
which is inside the repository. `nix develop` nested its shell there, and
the tests inherited that directory. Summary: 26/28 passed, 2 failed.
Recorded exit 2. Log: `check-report-attempt1-tmpdir-in-tree.log`.

## Failing tests

`backend.tests.test_sandbox.SandboxTests.test_sibling_tmpdir_file_is_denied`
(262 tests, 1 failure). The location precondition requires the plant to
sit under `/tmp` or `/var/folders`. The plant was

`…/check-report-tmp/nix-shell.xS37Ut/jvm-ac9-sib-hbp415v4`

so the assertion `False is not true` fired before the sandbox denial ran.

`test_manifest.ManifestContractTests.test_handoff_validate_passes`
(212 tests, 1 failure). Handoff validation walked the same tree and
rejected

`…/jvm-ac9-plant-t4vs9y6w/.docker/config.json`

with `invalid JSON` / `Expecting value: line 1 column 1 (char 0)`.

## Disposition

This is a gate-setup defect. The integrated diff was not changed. Nothing
was committed and no review tag was created after this attempt. The temp
directory was removed before the rerun; it was untracked and held only
this run's `nix-shell.*`, `nix-develop-*`, and `jvm-*` plants.
`make validate` then passed.

A second start, `check-report-attempt2-stale-make-wrapper.log`, never
reached a target. PATH still contained a `make` wrapper from the first
attempt, that wrapper called itself, and the process died with
`fork: Resource temporarily unavailable` (exit 128). No test ran. The
wrapper was removed before the next run.
