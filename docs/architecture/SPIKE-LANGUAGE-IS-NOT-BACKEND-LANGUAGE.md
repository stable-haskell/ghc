# The spikes are written in Java. The backend is not.

2026-09-05. Recorded because the modelling choice is easy to misread as a
constraint, and misreading it would make Goal 0001's bounds look narrower than
they are.

## The backend emits bytecode, and one joint already proves it

`spikes/classfile` IS bytecode synthesis. It builds classes with the JDK 25
Class-File API (`ClassFile.of().build(...)`) through `Generator` / `Splitter` /
`Emitter`; it tests method splitting against the 64 KB code limit and
constant-pool sharding against 65535; and it validates with BOTH the library
verifier and `java -Xverify:all`.

The frozen pins are bytecode-level limits, not Java-language ones: split block
8000, method code 65535, pool 65535. `make forbidden` scans `javap` output
rather than source text, precisely because the bytecode is the artifact of
record.

Emitting `.java` was never the plan. The spikes are written in Java for
LEGIBILITY AND REVIEW -- a human and a reviewer can read them -- and that is a
modelling choice, not a statement about the implementation strategy.

## Where the misreading actually bites

`spikes/reachability` FORBIDS `java.lang.ref.WeakReference`. This is a
METHODOLOGICAL prohibition, not a claim that the backend cannot use one: using
`WeakReference` to demonstrate ephemeron semantics would assume the conclusion
the experiment exists to test.

The cost is recorded rather than hidden. HRP-007 and HRP-008 are VACUOUS for
exactly this reason -- under the prohibition the tracer has no admissible way to
observe a real host-GC loss, so both rows contribute no positive confirmation
and the joint reads PASS-WITH-BOUND rather than PASS.

The real backend's options there are wide open. NOTHING MEASURED IN GOAL 0001
CONSTRAINS THEM.

## What direct synthesis does not buy

Bytecode freedom does not remove the platform constraints the other joints
exist to measure:

  * the JVM still will not grow a stack -- hence the trampolining and the
    explicit semantic stack of `spikes/stack` and ADR 0002;
  * there are still no general tail calls;
  * the collector still cannot be driven -- hence `spikes/deadlock` existing at
    all, and hence S-6 having to be MEASURED against the oracle rather than
    assumed.

Those bounds are real and are not artefacts of writing the spikes in Java.
