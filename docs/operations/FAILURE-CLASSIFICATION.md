# Failure classification and autonomous response

| Class | Meaning | Automatic retry | Required action |
|---|---|---:|---|
| implementation defect | code/test fails its frozen contract | no | add/minimize regression, fix in fresh coherent commit |
| oracle defect | expected result/normalizer/reference is wrong | no | freeze implementation, independent oracle review, invalidate affected run |
| profile mismatch | source/JSTG/RTS/JDK/platform artifacts differ | no | stop, repair manifests or select explicit profile |
| dependency drift | hash/version/source differs | no | stop; verify/update through dedicated pin goal/ADR |
| infrastructure | transport, auth, transient machine/tool failure | once | fresh context/worktree; retain both attempts |
| timeout/no output | agent/build stops producing supervised progress | once only if infrastructure | terminate tree, preserve evidence, diagnose |
| resource cap | CPU/RSS/disk/process/log hard limit exceeded | no | terminate, preserve evidence, reduce scope/remediate |
| scope violation | agent changes denied path or expands task | no | reject slice; inspect for security/contract impact |
| security incident | secret access, sandbox escape, unallowlisted native load | no | stop affected work, invalidate results, incident/RCA/credential response |
| architecture falsification | invariant cannot hold under required semantics | no | keep dependents blocked; new ADR/remediation/alternative experiment |
| unsupported boundary | Cmm/private RTS/foreign-prim/assembly/platform unavailable | no | classify/diagnose; do not silently shim semantics |
| flaky result | non-reproducible pass/fail with unknown cause | no | quarantine as failure until explained |

## Two-attempt rule

After two failed implementation or diagnosis attempts on the same architecture/JMM/FFI/reachability/security issue, stop editing and obtain a fresh read-only adversarial review. The next action must be a narrowed experiment, ADR, or remediation goal—not a third unstructured attempt.

## Fail-closed state transition

A failed or unresolved goal never marks its successors ready. `state/goal-state.json` records `failed-gate` or remains `active` with a blocker. A remediation goal may be inserted with explicit dependencies and no renumbering of historical goals.
