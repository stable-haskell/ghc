# Governance schemas

These schemas constrain autonomous multi-agent execution before compiler-specific schemas exist.

- `subagent-task.schema.json` — exact bounded task contract.
- `subagent-report.schema.json` — machine-checkable completion/evidence report.
- `leases.schema.json` — active path leases and status.
- `goal-state.schema.json` — roadmap dependency/status state.

Goal 0000 must choose and pin a JSON Schema validator inside Nix, add schema-validation Make targets, and test malformed/unknown-field cases. The handoff validator currently performs structural JSON checks without external dependencies.
