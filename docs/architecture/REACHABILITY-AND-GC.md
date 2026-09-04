# Haskell semantic reachability over JVM object storage

## Status

This is the preferred hypothesis, not an assumed success. Goal 0001 must produce an executable proof or a falsification record before general runtime implementation depends on it. Goal 0012 productionizes only the accepted outcome.

## 1. Problem statement

JVM physical reachability is not identical to Haskell semantic reachability for at least:

- weak pointers with ephemeron-style key/value relations;
- finalizer activation and lifetime records;
- blocked-indefinitely detection where retained continuations reference their own blocking resources;
- stable-name bookkeeping;
- scheduler/foreign administrative roots that must keep state physically available without making it semantically live.

Using Java weak references alone cannot express all conditional relations. A complete physical guest heap would provide control but would sacrifice JVM allocation, JIT-visible fields, final-field publication, and mature collectors.

## 2. Hybrid thesis

Use ordinary Java objects and ordinary fields for Haskell closures. Maintain a controlled runtime object model and an RTS semantic tracing pass. The pass classifies edges independently from the physical Java references that keep data available.

The Java collector determines when storage is physically reclaimed. The Haskell pass determines when runtime structures should clear/release administrative references, activate weak values/finalizers, or deliver blocked-indefinitely exceptions.

## 3. Root classes

### True semantic roots

- runnable/current fibers and their explicit live state;
- user-reachable thread handles according to the selected semantics;
- CAF/static Haskell roots;
- stable pointers;
- active foreign-call/callback root frames;
- runtime roots explicitly specified by public semantics.

### Administrative physical roots

- weak records and their physically retained key/value/finalizer objects;
- blocked fibers and wait resources retained for diagnosis/exception delivery;
- stable-name table entries;
- finalizer state machines;
- native callback records awaiting completion;
- observability records within a bounded retention policy.

Administrative roots are not inserted into the initial semantic mark set merely because Java holds them strongly.

## 4. Edge classes

Generated/runtime shape metadata identifies:

- ordinary strong closure edge;
- weak key;
- conditional value/finalizer;
- resource-to-waiter relation;
- waiter/continuation-to-resource ordinary reference that may not justify liveness during deadlock analysis;
- stable/foreign owner edge;
- administrative-only edge;
- primitive/no edge.

The classification must be closed over every runtime object kind. Unknown/unclassified reference fields are a fatal validation error.

## 5. Global pass algorithm

At a completed RTS safepoint handshake:

```text
marked := traceStrong(trueSemanticRoots)

repeat
  changed := false

  for weak in allActiveWeakRecords:
    if weak.key is marked and any conditional target of weak is not marked:
      traceStrong(weak.value)
      activate any semantics-required finalizer reachability
      changed := true

  for resource in allWaitResources:
    if resource is independently marked:
      for waiter in resource.waiters:
        if waiter not marked:
          traceStrong(waiter under wait-edge policy)
          changed := true
until not changed
```

After the fixed point:

- weak records whose key is inactive are atomically transitioned to cleared/finalization state;
- finalizers are scheduled exactly once under the selected semantics;
- blocked fibers not justified by a semantically reachable blocking resource receive the appropriate blocked-indefinitely exception and become scheduler roots again;
- obsolete stable-name/admin records are removed according to identity guarantees;
- physical references are released after state transitions make that safe;
- host GC later reclaims objects.

The actual GHC weak-pointer algorithm and public behavior are the oracle. The pseudocode is a hypothesis, not proof.

**AMENDMENT 2026-09-05 (A-09).** The guard above previously read
`if weak.key is marked and weak.value is not marked`. That conjunct is
ANTI-MONOTONE -- marking more can make it false -- and the finalizer activation
sits inside it while this section fixes no enumeration order for
`allActiveWeakRecords`. Two conforming implementations could therefore disagree
about whether a finalizer is activated, so the section did not define a unique
fixed point, and line 87's "After **the** fixed point" presupposed a uniqueness
it did not provide.

Witness, not argument: pinned corpus graph `random-004`, node `w5`, activated
under two enumeration orders and not a third; and a minimal non-degenerate
witness `R->K`, `wa=(K,V,finalizer FA)`, `wb=(K,V,no finalizer)`, where forward
marks `FA` and reverse does not. The divergence reaches `deRefWeak`: with
`FA->K2` and `wc=(K2,V2)`, one order leaves `wc` live and the other CLEARS it,
which also contradicted line 90's "finalizers are scheduled exactly once" being
well-defined.

Resolved to the KEY-CONDITIONED reading, which restores monotonicity and a
unique fixed point. The licence is the sentence directly above: section 4 is a
normative classification and classes value and finalizer as ONE class
("conditional value/finalizer"), so one class takes one activation condition;
this pseudocode is a self-declared hypothesis and yields to it.

Verified executably over the pinned 32-graph corpus: key-conditioned agrees with
the independent tracer 32/32 under ALL enumeration orders, while the literal
reading gave 31/32, 30/32 and 30/32. Under the literal reading the E1 PASS
condition ("matches the independent reference model") was not merely unmet, it
was not a WELL-DEFINED PREDICATE.

Invalidated by: a GHC-behaviour capture showing real GHC strands a finalizer when
the value is already marked -- the sentence above makes GHC the oracle, and such
an observation would beat this textual argument outright.

## 6. Critical test cases

Goal 0001 must include:

1. key live, value live only through weak relation;
2. key dead, value points directly back to key;
3. chained ephemerons where activation of one value makes another key live;
4. inactive cycle of multiple weak keys/values;
5. finalizer references key/value and attempts resurrection;
6. repeated HRP and exactly-once clearing/finalization;
7. blocked fiber continuation strongly references its own MVar;
8. two fibers/two MVars forming a closed wait cycle;
9. an externally reachable MVar keeps blocked waiter continuations semantically available;
10. STM retry cycles and wakeup/cancellation races;
11. active native callback/foreign frame prevents premature semantic death;
12. Java host GC before/during/after requested HRP without loss or false activation.

## 7. Safepoint and concurrency requirements

- No mutator changes classified edges during the trace unless an explicit snapshot/write-barrier protocol is later designed.
- All capabilities publish current fiber state.
- Native calls either block the global pass under a bounded policy or expose registered roots without requiring Java stack inspection.
- A timeout aborts the HRP attempt and records an incident; it does not guess roots.
- Finalizers are scheduled after the pass, not executed while global tracing locks are held.

## 8. Performance measurements

Measure separately:

- safepoint handshake latency;
- objects/edges visited;
- mark-set memory;
- weak/resource fixed-point rounds;
- admin-retention overhead between passes;
- pause distribution on synthetic and representative lazy heaps;
- trigger frequency;
- host-GC interaction;
- worst-case adversarial weak chains.

Correctness gate precedes performance acceptance. Goal 0001 only needs bounded prototype evidence; Goal 0012 sets production thresholds from measurements.

## 9. Falsification outcomes

The hybrid is falsified if any required case cannot be represented without uncontrolled Java roots, if exact semantic roots cannot be enumerated, or if the necessary protocol contradicts stack/FFI invariants.

A performance result alone does not automatically falsify semantics; it triggers comparison of optimizations and narrower managed subheaps. A complete custom heap is the final alternative, not the first.
