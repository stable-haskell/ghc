# Governance schemas

These schemas constrain autonomous multi-agent execution before compiler-specific schemas exist.

- `subagent-task.schema.json` — exact bounded task contract.
- `subagent-report.schema.json` — machine-checkable completion/evidence report.
- `leases.schema.json` — active path leases and status.
- `goal-state.schema.json` — roadmap dependency/status state.
- `source-manifest.schema.json` — immutable source pins, including not-used classification and empty-archive stamps.
- `profile.schema.json` — named compatibility profile.
- `goal-0001-experiment.schema.json` — Goal 0001 frozen experiment contract.
- `native-ghc-artifact.schema.json` — Goal 0020 native oracle binary bind.
- `jstg-v2.schema.json` — Goal 0022 JSTG v2 module document structure; `docs/spec/JSTG-V2.md` is normative.

Nix pins `python3Packages.jsonschema`. `make source-verify` validates instances when that package is on `PYTHONPATH`. The handoff validator still parses JSON without it.
