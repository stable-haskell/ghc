# Normative invariants and proof obligations

This document expands the invariant IDs in `AGENTS.md`. A goal may add stronger local requirements but may not weaken these without an accepted ADR and explicit dependent-goal reconciliation.

## Compiler seam

| ID | Invariant | Required proof |
|---|---|---|
| I-001 | Normalized JSTG is produced after STG transformations/unarisation and before Cmm. | Adapter unit/golden tests and source-location audit. |
| I-002 | JSTG contains no direct serialization of unstable GHC internal values. | Schema review, dependency boundary test, adapter-only imports. |
| I-003 | Each supported GHC release has an explicit adapter and feature manifest. | Version fixtures and rejection of mismatched profiles. |
| I-004 | Unknown required JSTG feature/version fails closed. | Negative compatibility tests. |

## Stack and control

| ID | Invariant | Required proof |
|---|---|---|
| I-010 | Every semantic continuation is explicit before a semantic safe point. | Live-location verifier plus runtime assertions. |
| I-011 | A semantic safe point contains no unique Haskell liveness only in Java frames/locals. | Adversarial generated programs and stack/root audit. |
| I-012 | Direct-call depth is bounded independently of source recursion. | Static SCC classification, runtime fuel test, no host overflow stress. |
| I-013 | Haskell stack overflow is catchable/configurable according to the selected profile. | Differential tests. |
| I-014 | Stack capture/inspection reflects the explicit semantic stack. | `cloneMyStack#`/IPE tests and normalized oracle comparison. |

## Laziness and exceptions

| ID | Invariant | Required proof |
|---|---|---|
| I-020 | Exactly one owner evaluates a claimed thunk; contenders block/wake correctly. | Deterministic races and stress tests. |
| I-021 | Update state remains recoverable under synchronous/asynchronous exceptions. | Injected failures at every transition. |
| I-022 | `noDuplicate#`-protected observable effects are not replayed because Java frames were discarded. | Differential regression suite. |
| I-023 | CAF failure/evaluation is RTS-defined, not `<clinit>`-defined. | Class-init fault tests and CAF retry behavior. |

## Concurrency

| ID | Invariant | Required proof |
|---|---|---|
| I-030 | Java interruption is never the semantic delivery mechanism for arbitrary Haskell exceptions. | Static forbidden-API check and runtime test. |
| I-031 | `throwTo` rendezvous, masking, interruptibility, and target termination behavior match the profile. | Deterministic scheduler matrix. |
| I-032 | Waiter cleanup is correct under cancellation/exception races. | State-machine/property tests. |
| I-033 | Bound-thread native identity remains stable for the duration promised by the API. | Native callback/thread-id tests. |

## Reachability and GC

| ID | Invariant | Required proof |
|---|---|---|
| I-040 | Physical administrative references are not automatically semantic roots. | HRP trace fixtures. |
| I-041 | Cyclic and chained ephemeron cases match the selected GHC oracle or are explicitly rejected before support claim. | Goal 0001 and Goal 0012 corpus. |
| I-042 | Blocked-fiber continuations may retain resources physically without defeating semantic deadlock detection. | Self-retaining and mutual-cycle tests. |
| I-043 | Raw closure objects cannot escape uncontrolled Java code. | API visibility/static analysis and integration tests. |
| I-044 | Guest heap/custom collector is absent unless an accepted ADR authorizes it. | Dependency/code audit. |

## FFI

| ID | Invariant | Required proof |
|---|---|---|
| I-050 | Every native pointer has an owner/lifetime classification. | Runtime checks and use-after-close negative tests. |
| I-051 | Callback attachment registers semantic roots and scheduler/bound-thread state. | Native-thread callback matrix. |
| I-052 | Candidate/native test code receives no secret-bearing environment or unrestricted path. | Security tests. |
| I-053 | Private GHC RTS ABI is never mislabeled as ordinary FFI. | Package scanner classifications. |

## Evidence and releases

| ID | Invariant | Required proof |
|---|---|---|
| I-060 | Implementation and oracle ownership are separated. | File ownership and branch audit. |
| I-061 | Every support claim maps to tests and a profile. | Generated claim matrix. |
| I-062 | Expected results/thresholds are immutable during a qualification run. | Manifest hash and dirty-tree guard. |
| I-063 | Release artifacts are reproducible and content-addressed. | Detached rebuild and hash comparison. |
