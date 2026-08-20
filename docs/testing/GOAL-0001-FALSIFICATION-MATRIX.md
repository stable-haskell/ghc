# Goal 0001 critical falsification matrix

This matrix is frozen before spike implementation. Exact native outputs and thresholds are recorded by Goal 0001; the categories and failure meaning are not changed after outcomes.

## Reachability and weak pointers

| ID | Graph | Required observation | Falsifies hybrid when |
|---|---|---|---|
| HRP-001 | true root → key; weak(key,value) | value activated/retained | value clears or finalizes |
| HRP-002 | only weak record holds key/value; value → key | key/value semantically inactive | cycle remains permanently active |
| HRP-003 | root → key1; weak(k1,v1); v1 → key2; weak(k2,v2) | fixed point activates v1 then v2 | one-pass algorithm misses v2 |
| HRP-004 | inactive two-ephemeron cycle | all inactive | Java strong admin refs make it active |
| HRP-005 | key dies after prior active pass | weak transitions exactly once | stale mark or repeated finalization |
| HRP-006 | finalizer references key/value | profile-specific finalizer/resurrection result | tracer cannot represent required phase ordering |
| HRP-007 | host GC before semantic pass request | no premature loss because admin refs retain records | key/value becomes unavailable before semantic decision |
| HRP-008 | repeated host GC during mutator phases | semantics independent of host timing | host GC timing changes fixed semantic outcome |
| HRP-009 | long ephemeron chain | fixed point terminates within bounded resources | unbounded/nonterminating or wrong activation |
| HRP-010 | deliberate unclassified closure reference field | validation/runtime fails closed | tracer silently ignores field |

## Blocked-indefinitely reachability

| ID | Graph | Required observation | Falsifies hybrid when |
|---|---|---|---|
| DEAD-001 | admin registry → blocked fiber → continuation → its MVar | MVar not independently reachable; deliver blocked exception while retaining continuation | continuation’s Java reference prevents detection |
| DEAD-002 | two blocked fibers/resources in closed cycle | both classified through selected GHC behavior | cycle remains semantically live solely from admin roots |
| DEAD-003 | user root → MVar with blocked waiter | no false blocked exception | wait-edge policy ignores a true root |
| DEAD-004 | user root → ThreadId/fiber but resource otherwise dead | match selected GHC semantics | model cannot classify thread-handle roots |
| DEAD-005 | STM retry watch cycle | selected blocked behavior | stale watches or false liveness |
| DEAD-006 | wakeup races with semantic pass | one valid transition, no lost/double wake | no atomic state protocol exists |
| DEAD-007 | async exception races with blocked delivery | continuation catches exactly one valid exception path | fiber lost or double-enqueued |
| DEAD-008 | native callback/foreign frame references resource | registered root prevents premature dead classification | native roots are not enumerable |

## Stack, safe points, and asynchronous interruption

| ID | Scenario | Required observation | Falsifies design when |
|---|---|---|---|
| STACK-001 | deep self recursion | loop/bounce, no host overflow | Java stack grows with source depth |
| STACK-002 | mutually recursive SCC | bounded accelerator depth | unbounded direct calls |
| STACK-003 | unknown higher-order chain | generic apply/trampoline remains correct | host stack becomes semantic |
| STACK-004 | semantic safe point with deliberate hidden Java local | verifier/assertion rejects it | hidden liveness passes silently |
| STACK-005 | exception during thunk before update | update/black-hole state recoverable | only Java frame held continuation |
| STACK-006 | exception after effect but before update under noDuplicate | no duplicate effect on resume/retry | effect repeats |
| STACK-007 | contender waits on interrupted owner | wakes/resumes/receives exception per profile | permanent black hole/waiter |
| STACK-008 | stack capture in bounded direct region | force bounce/materialization first | capture omits semantic frames |
| STACK-009 | logical stack limit | catchable Haskell overflow | host StackOverflowError used |
| STACK-010 | pending async in non-allocating loop | delivered according to declared poll profile | only allocation can deliver |
| STACK-011 | competing async requests | valid atomic ordering/rendezvous | lost/double delivery |
| STACK-012 | masked interruptible block | selected delivery behavior | Java interruption leaks through |

## FFM

| ID | Scenario | Required observation | Falsifies baseline when |
|---|---|---|---|
| FFI-001 | scalar/struct downcall | C oracle agreement | standard API/layout insufficient |
| FFI-002 | upcall from Haskell-owned native call | callback/root lifetime correct | callback cannot attach safely |
| FFI-003 | callback from unrelated native thread | RTS attachment/bound policy correct | uncontrolled Java/native state required |
| FFI-004 | reentrant callback | no deadlock/root loss | scheduler transition cannot represent it |
| FFI-005 | safe long call | other fibers progress | capability semantics impossible |
| FFI-006 | unsafe long call | declared capability retention | behavior cannot be controlled |
| FFI-007 | interruptible call | explicit platform result | must force-kill arbitrary native code |
| FFI-008 | segment close/use-after-close | deterministic safe failure | UAF/native crash unavoidable in supported path |
| FFI-009 | callback after owner close | rejected/no callback entry | stale upcall can enter freed state |
| FFI-010 | bound native thread ID | stable in promised scope | JVM/runtime cannot preserve identity |

## Classfile/JVM limits

| ID | Scenario | Required observation | Falsifies splitter when |
|---|---|---|---|
| JVM-001 | huge straight-line function | deterministic block split and verifier pass | emission fails/retries nondeterministically |
| JVM-002 | huge case fanout | verifier-safe switch/block structure | method/pool limit crossed |
| JVM-003 | huge module/symbol pool | deterministic class sharding | constant-pool/table overflow |
| JVM-004 | deeply nested representations | valid stack maps | verifier mismatch |
| JVM-005 | repeated builds/paths | identical output hashes | names/order include nondeterminism |
| JVM-006 | malformed JSTG/live metadata | reject before emission | invalid class reaches JVM |

## Storage micro-prototype

| ID | Scenario | Required observation | Falsifies design when |
|---|---|---|---|
| STOR-001 | host-object vs handle/slab measurements | raw host-object vs handle/slab measurements recorded; no semantic waiver from speed | performance used as a semantic pass |

## Decision rule

The governor issues one result per architectural joint:

```text
PASS               required cases represented and reviewed
PASS-WITH-BOUND     represented with an explicit bounded target-defined limitation
FAIL-IMPLEMENTATION prototype defect; repeat once after justified fix
FAIL-ARCHITECTURE   baseline cannot satisfy required semantics
UNRESOLVED          evidence insufficient; dependent goals stay blocked
```

A performance result alone cannot turn a semantic failure into `PASS-WITH-BOUND`. A failed architecture requires a new ADR and remediation goal before the roadmap changes.
