# JVM-hosted Haskell RTS semantics

## 1. Runtime entities

### Capability

A scheduler authority normally backed by one Java platform thread. It owns local runnable queues, sparks, completions, and accounting. A capability may hand a fiber to another capability according to affinity/bound-thread rules.

### Fiber / TSO

A Haskell thread containing:

- current code block and closure;
- explicit segmented stack;
- argument/result banks;
- masking and interruptibility state;
- pending asynchronous exceptions;
- block reason/token;
- capability and bound-thread association;
- allocation/preemption/direct-call fuel;
- profiling and source stack state.

### Closure

A runtime-private Java object described by an info/shape table. Immutable fields are final where possible. Mutability is narrowly located and ordered.

## 2. Entry and apply

Generated entry points are representation-aware. Generic apply paths are arity-specialized enough to avoid universal boxed arrays in common cases. PAPs retain argument representations and preserve application order.

Unknown closure entry must distinguish:

- evaluated constructor/value;
- function with arity;
- thunk/CAF;
- PAP;
- indirection;
- black hole;
- invalid/runtime object kinds.

## 3. Explicit frames

The initial frame set:

```text
RET_CASE       resume case alternative selection
RET_CALL       resume caller/result consumption
UPDATE         update thunk/CAF after evaluation
CATCH          exception handler and prior mask state
MASK_RESTORE   restore masking state
APPLY          apply remaining oversaturated arguments
UNDERFLOW      link segmented stack chunks
FOREIGN        native call/callback transition state
PROFILE        cost-centre/IPE metadata
CAPTURE        explicit stack capture boundary
```

Each frame has a shape ID and typed primitive/reference slots. Stack mutation is tested independently from generated code.

## 4. Safe-point handshake

A capability acknowledges a global semantic stop only after its current fiber has bounced to the dispatcher and published all live state. Fibers blocked in native calls are represented by foreign frames and classified by safe/unsafe/interruptible policy. Bound callback threads attach before entering Haskell.

A timeout in the handshake is a runtime incident, not permission to trace partial Java state.

## 5. Thunks and black holes

The exact state machine and memory order are generated/documented as code and diagrams during Goal 0006. Required principles:

- CAS or equivalent single owner claim;
- waiter registration resilient to owner completion races;
- acquire observation of completed indirectee;
- release publication of result/state;
- explicit update frame before interruptible work;
- wake all relevant contenders exactly once;
- preserve/revert suspended computation according to asynchronous exception semantics;
- owner death cannot wedge a permanent black hole.

## 6. Exceptions and masking

Mask state is a fiber field plus explicit restoration frames. Blocking operations declare whether they are interruptible. Asynchronous requests are ordered and delivered only through scheduler coordination at semantic safe points.

Java exceptions crossing generated code are translated only through controlled runtime boundaries. Never catch `Throwable` broadly and reinterpret VM-fatal conditions as Haskell exceptions.

## 7. Scheduler objects

MVar, TVar, timer, I/O wait, black-hole wait, and native-call wait structures record:

- state/version;
- deterministic waiter identity/order policy;
- cancellation token;
- reachability relation category;
- capability wake target;
- observed completion/exception outcome.

A waiter removed by cancellation/async exception cannot later be woken as though still waiting.

## 8. Memory ordering

Every mutable field is listed in a generated memory-order table with:

- writers/readers;
- allowed races;
- VarHandle mode;
- happens-before requirement;
- corresponding litmus/stress test.

Use the weakest mode justified by evidence only after correctness. A stronger initial mode is acceptable when documented, but cannot accidentally become an observable promise without review.

## 9. Runtime invariant failures

Invariants fail loudly with a deterministic diagnostic bundle containing:

- profile and artifact IDs;
- fiber/capability state;
- explicit stack summary;
- closure state transition;
- recent scheduler events;
- source locations;
- no secrets or raw credential-bearing environment.

Do not continue after corrupted stack/frame/closure state.
