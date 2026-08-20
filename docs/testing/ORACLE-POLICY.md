# Oracle independence policy

## 1. Oracle classes

- **Native GHC oracle:** same source profile compiled/executed by the pinned native GHC.
- **Structural oracle:** schema/verifier/linker validity.
- **Reference model:** small independent state machine for scheduler, reachability, arrays, or primops.
- **Metamorphic witness:** relations that must hold across transformed inputs/runs.
- **Protected regression corpus:** cases and expected results unavailable for modification by the current implementation slice.
- **Platform ABI oracle:** C test library and native layout checks.

## 2. Ownership separation

An implementation subagent may add a public failing regression, but it may not alter:

- protected expected results;
- native-output normalizers;
- release thresholds;
- test classification used to calculate support;
- hidden seeds/cases;
- oracle library implementation for the feature it is fixing.

The governor or separately leased oracle agent owns those paths. Changes require a dedicated commit and re-baselining explanation before implementation evaluation.

## 3. Normalization

A normalizer must:

- remove only documented nondeterminism;
- preserve semantic differences;
- be deterministic and versioned;
- have positive and negative tests;
- emit before/after records for mismatches;
- never turn an unexpected crash/timeout into success.

## 4. Qualification freeze

Before a qualification run, commit and hash:

- source/runtime/backend;
- oracle and expected data;
- normalizer versions;
- profile/toolchain manifests;
- seeds and order commitment;
- thresholds and exclusions.

The run aborts on dirty/mismatched inputs. Thresholds cannot change after outcomes are visible.

## 5. Disagreement handling

When native GHC and another witness disagree:

1. preserve both outputs;
2. check profile/flags/undefined behavior;
3. reduce the case;
4. inspect public semantics and pinned source;
5. classify as implementation bug, oracle bug, target-defined behavior, profile mismatch, or unresolved;
6. do not choose the convenient answer silently.
