<!-- SPDX-License-Identifier: Apache-2.0 -->
# Monitoring notes (170000Z live run)

## Heartbeat `silent=` field — reporting defect (live run only)

**Recorded:** 2026-08-26T000300Z (operator monitoring note)

The supervisor launched for this run (`supervise.pid` at launch) uses a
heartbeat loop that formats:

```text
silent={int(now - started)}
```

That value equals **wall time since supervisor start**, not the interval since
last combined stdout/stderr growth.

**Authoritative no-output enforcement** is inside `scripts/agent_supervisor.py`
`run_supervised()`: it tracks `last_output` when `stdout_path + stderr_path`
byte size increases and terminates with `stop=no-output` when
`(now - last_output) > no_output_seconds` (3600s for this run).

### Operational implication

- Growing `nix-build.stderr.log` / `nix-build.log` ⇒ `run_supervised` resets
  its no-output clock; the build is not silently stalled from the supervisor's
  enforcement perspective.
- `wrapper.log` / `supervise.stdout` heartbeats must **not** be used to infer
  no-output cap proximity during this live run.
- Use log byte growth and `run_supervised` footer (`stop=no-output` vs other)
  at completion.

### Post-exit obligations (do not block live run)

1. Record this limitation in completion triage and any adversarial review for
   170000Z.
2. On-disk `supervise_nix_build.py` corrected for future runs (see git diff;
   not applied to the in-memory supervisor for this PID).
3. Do not treat pre-fix heartbeat `silent=` lines as evidence of cap behavior.
