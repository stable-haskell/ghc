# Architectural Specification: Content-Addressed GHC (`STG -> JVM`) for AI-Native Software

## 1. Context & Design Objectives

This specification targets an **STG-to-JVM bytecode compiler** designed for high-velocity Human-AI and autonomous AI software synthesis. Under a behavioral verification paradigm (*"software is what software does"*), the compiler and runtime must optimize for three primary metrics:

1. **Sub-Millisecond Incremental Turnaround:** An AI repair loop mutates individual expressions hundreds of times per minute. Module-level `.hi` recompilation cascades and JVM restart/classloader overhead must be eliminated.
2. **Pervasive Laziness Without Telemetry Blindness:** Haskell's lazy evaluation enables clean producer-consumer decoupling and declarative algorithms, but breaks naive stack-based profiling. **JDK Flight Recorder (JFR)** must accurately attribute CPU, heap allocation, and thunk-depth metrics to *lexical producers* as well as *downstream consumers*.
3. **Zero-Leak Hot Evaluation:** Failed AI synthesis candidates and QuickCheck mutations must execute at full HotSpot C2 JIT speed and be garbage-collected automatically from JVM memory once discarded.

---

## 2. Core Challenges in an `STG -> JVM` Pipeline

| Challenge | Root Cause | Impact on AI Loop |
| :--- | :--- | :--- |
| **Recompilation Cascades** | Standard GHC tracks dependencies at module granularity; editing one helper invalidates downstream modules. | Drops verification throughput from $10^3$ mutations/sec to $< 1$ mutation/sec. |
| **Metaspace Exhaustion** | Loading thousands of mutated `.class` files into standard `ClassLoader` hierarchies retains class metadata permanently unless entire loaders are orphaned. | Resident verification daemons OOM or lose JIT warmup state. |
| **Causal Attribution under Laziness** | In STG graph reduction, Module A allocates a thunk, Module B wraps it, and Module C forces it. Naive JVM stack traces blame Module C for Module A's work. | AI agents optimize the wrong function during latency/allocation repair loops. |
| **Silent Space Leaks** | AI-generated code accidentally uses lazy accumulators (e.g., `foldl` instead of `foldl'`), creating $O(N)$ chains of unevaluated heap thunks. | Tail-latency spikes and OOMs without clear compile-time warnings. |

---

## 3. Adapting the Unison Content-Addressed Architecture to GHC

Instead of identifying top-level bindings and closures by `(Package, Module, OccName)`, every normalized definition is identified by a **256-bit BLAKE3 cryptographic hash** of its canonical structure and dependency hashes.

### 3.1 Where to Hash in an Existing `STG -> JVM` Compiler

Because your compiler already lowers `STG -> JVM bytecode`, you should use a **Two-Tier Content-Addressed Pipeline** rather than discarding STG:

1. **Semantic Identity Hash ($H_{\text{sem}}$) at Pre-Optimization Core (Desugared System FC):**
   * Computed immediately after GHC typechecking and desugaring (before cross-module inlining).
   * Gives $O(1)$ cache lookup for **QuickCheck verification certificates** and **Demand/Strictness summaries**. If an AI renames variables, reformats code, or regenerates an $\alpha$-equivalent helper, $H_{\text{sem}}$ is identical.
2. **Codegen Artifact Hash ($H_{\text{stg}}$) at Normalized STG:**
   * Computed over the post-Simplifier, post-Worker/Wrapper `StgTopBinding` AST (where strictness unboxing, arity expansion, and explicit free-variable lists `StgRhsClosure [Id] ...` are finalized).
   * Keys the compiled `.class` bytecode blobs in the Content-Addressable Store (CAS).

$$\text{Source} \xrightarrow{\text{GHC Desugar}} \text{Normalized Core } (H_{\text{sem}}) \xrightarrow{\text{Simplify + Prep + STG}} \text{Normalized STG } (H_{\text{stg}}) \xrightarrow{\text{Codegen}} \text{JVM Bytecode}$$

### 3.2 Solutions for GHC + JVM Collisions

#### Trap A: Cross-Function Inlining & Strictness Analysis vs. Separate Hashing
* **Problem:** Lazy Haskell requires GHC's Demand Analyzer and Worker/Wrapper split to avoid boxing numbers and thunks in tight loops. Separate compilation normally inhibits cross-module unboxing unless `.hi` unfoldings retrigger cascades.
* **Solution:** Because $H_{\text{sem}}$ is **immutable**, any strictness signature, CPR (Constructed Product Result) info, or inline unfolding derived for $H_{\text{sem}}$ is **permanently valid and never invalidates**. Store `{StrictnessSig, UnfoldingCore, H_stg}` in the CAS under key $H_{\text{sem}}$. Downstream bindings inline across hash boundaries with zero invalidation risk.

#### Trap B: Typeclass Coherence ("Orphan Instances")
* **Problem:** Two branches or agent runs might define distinct `Ord TxId` instances, threatening invariant corruption in `Data.Map`.
* **Solution:** By the time GHC reaches Core and STG, **typeclasses do not exist**—they are already desugared into explicit dictionary records (`$fOrdTxId`) passed as ordinary value parameters! Because the dictionary's hash is baked directly into the call site's AST hash, `Map.insert #Hash_Ord1` and `Map.insert #Hash_Ord2` produce **distinct hashes** and cannot silently collide at the bytecode level. Enforce global coherence exclusively in the **Human-Locked Namespace Environment** (mapping human names to hashes).

#### Trap C: Readable JFR Flamegraphs & Stack Traces ("Hex Soup")
* **Problem:** Naming classes `hs/cas/Stg_8f3a9c12` makes JVM stack traces and JFR flamegraphs unreadable to humans and LLMs.
* **Solution (Symbol Sidecar + JFR Constant Pool):**
  1. Populate the standard JVM `.class` `SourceFile` attribute with the human module name (e.g., `"Ledger/Tx.hs [Ledger.Tx.validateTx #8f3a9c]"`), and emit accurate `LineNumberTable` bytecode attributes from GHC `RealSrcSpan` annotations (`StgTick SourceNote`).
  2. Maintain an in-memory `ConcurrentHashMap<Long, SymbolMetadata>` mapping truncated 64-bit hash IDs (`costCenterId`) to `(ModuleName, QualifiedName, SrcSpan, H_sem)`. Emit a periodic JFR metadata event (`@Period("beginChunk")`) so offline tools and the live AI test harness automatically resolve `costCenterId` back to human source locations.

---

## 4. Walkthrough: Canonical Hashing of SCCs, ADTs, and Dictionaries

To guarantee deterministic hashes regardless of identifier naming or declaration order, implement the canonicalizer over Core/STG using **BLAKE3** with domain-separation tags.

### 4.1 Step 1: $\alpha$-Normalization via De Bruijn Indices

Replace all local binders (`Id`s bound by $\lambda$, `case`, or local `let`) with two-level indices:
* **Local Stack Index:** `LocalVar(depth)` where `depth` $\in \mathbb{N}$ counts binder nesting outward from $0$.
* **External Hash Reference:** `ExtRef(H_dep, projectionIndex)` for any top-level function, constructor, or typeclass dictionary defined outside the current Strongly Connected Component (SCC).
* **Strip Non-Semantic Ticks:** Strip `SourceNote` / lexical span ticks before computing $H_{\text{sem}}$ and $H_{\text{stg}}$ (preserve spans separately in the sidecar symbol table so moving a function down 5 lines in a file does not change its hash!).

### 4.2 Step 2: Hashing Mutually Recursive Bindings (SCCs)

Suppose we have a mutually recursive binding group:

```haskell
evenN 0 = True
evenN n = oddN (n - 1)

oddN 0 = False
oddN n = evenN (n - 1)
```

If `evenN` and `oddN` are swapped in the source file, they must still yield identical hashes.

1. **Partition into Minimal SCCs:** Run Tarjan's SCC algorithm on the dependency graph of the binding group. Singleton non-recursive bindings (`NonRec`) hash directly. For a mutually recursive `Rec [b_0, ..., b_{k-1}]`:
2. **Compute Structural Pre-Hashes (Tie-Breaking):**
   * Replace *all* intra-SCC references (`evenN`, `oddN`) temporarily with a single indistinguishable sentinel token `SelfEdge`.
   * Alpha-normalize local parameters (`n` $\to$ `LocalVar(0)`) and external references (`-`, `True`, `False` $\to$ `ExtRef(...)`).
   * Compute `preHash(b_i) = BLAKE3(Tag_PreSCC || normalizedBytes(b_i))`.
3. **Canonical Ordering:**
   * Sort the bindings $[b_0, \dots, b_{k-1}]$ ascending by `preHash(b_i)`.
   * *(Edge case: If two bindings have identical `preHash`—meaning they are structurally isomorphic modulo self-wiring—break ties deterministically by refining `SelfEdge` Partition Refinement / 1D Weisfeiler-Lehman colorings until canonical order stabilizes).*
4. **Final SCC Merkle Hash:**
   * Once sorted into canonical slots $0 \dots k-1$, replace every intra-SCC reference to $b_j$ with `MutualRef(j)`.
   * Compute the unified component hash:
     $$H_{\text{SCC}} = \text{BLAKE3}\left(\texttt{0x02\_REC\_SCC} \;\|\; k \;\|\; \text{encode}(b'_0) \;\|\; \dots \;\|\; \text{encode}(b'_{k-1})\right)$$
5. **Projection Identity:**
   * Each member $j$ of the SCC is globally addressed as `(H_SCC, j)`. In our example, `evenN` resolves to `(#a94f..., 1)` and `oddN` resolves to `(#a94f..., 0)` regardless of source ordering or function names.

### 4.3 Step 3: Hashing Algebraic Data Types (ADTs)

ADTs can also be mutually recursive (e.g., `Expr` referencing `Stmt` and `Stmt` referencing `Expr`).

1. **Group `TyCon`s into SCCs** just like value bindings.
2. **Canonicalize Type Parameters:** Replace universally quantified type variables (`a`, `b`, `k`) with De Bruijn type indices `TyVar(0), TyVar(1), ...` in order of appearance in the `TyCon` binder list.
3. **Constructor Ordering Policy:**
   * **Preserve Constructor Declaration Order (or Normalize by Field Signature?):** In STG, `case` alternatives dispatch on 0-based `DataCon` tags (`ConAlt tag`). Keep constructor order *as declared* within each `TyCon` (replacing constructor *names* with positional tags $0 \dots m-1$), OR sort constructors canonically by field-type hashes and remap `DataCon` tags during STG lowering. Keeping positional constructor order while stripping constructor/type *names* gives **structural nominalism**: renaming `Approved`/`Rejected` keeps the same hash unless you mix in an optional nominal salt for `newtype` domain safety.
   * **Recommendation for AI Safety:** Include a `NominalTag` mode for domain boundary types (human-locked `.sig` files mix the qualified type name into $H_{\text{ADT}}$ so `newtype Usd = Usd Int` and `newtype Eur = Eur Int` do **not** collapse to the same hash!), while internal compiler-synthesized closures/records remain purely structural.
4. **DataCon Addressing:** Constructor $c$ of type $t$ in ADT component $H_{\text{ADT}}$ is addressed as `(H_ADT, t, c)`. In STG bytecode, all ADTs of arity $\le 4$ can share pre-compiled generic Valhalla/JVM carrier classes (`Con0`, `Con1_Obj`, `Con2_LongObj`, etc.) carrying an `int conTag` field, completely eliminating per-ADT classloading!

### 4.4 Step 4: Hashing Typeclass Dictionaries

In GHC Core and STG, a `class Monad m` or `class Eq a` is just a regular product `DataCon` holding function closures and superclass dictionaries:
* An instance `instance Eq User` compiles to a top-level STG value binding `$fEqUser = D:Eq eqUser neqUser`.
* Hash `$fEqUser` using the **exact same Step 1 & Step 2 pipeline** as any ordinary top-level binding! No special-case hashing machinery is required at the STG layer.

---

## 5. Runtime Design: Lock-Free Lazy `Thunk`, JFR Cost-Centers, and Hidden Classes

### 5.1 Virtual-Thread-Safe Lock-Free `Thunk` (SMP Blackholing)

On Java 21–25+ with **Virtual Threads**, millions of thunks may exist on the heap simultaneously. Do **not** use `synchronized` blocks on every thunk (which inflates object monitor headers and risks carrier pinning if FFI occurs). Instead, implement GHC's classic **lock-free atomic blackholing** via `java.lang.invoke.VarHandle`:

* **Unforced State:** `state` points to a `ThunkPayload` (or `null` if subclass fields hold captured free variables directly, with `state == UNEVALUATED`).
* **Evaluating State (`BLACKHOLE` / `WaiterNode`):** Thread 1 atomically CASes `state` from `UNEVALUATED` to a lightweight `BlackHole` token bound to `Thread.currentThread()`.
  * **Deterministic `<<loop>>` Detection:** If the *same* thread re-enters a `BlackHole` it already owns, throw `NonTerminationException` immediately instead of deadlocking!
  * **Contention Parking:** If Virtual Thread 2 hits a `BlackHole` owned by Virtual Thread 1, it CASes a lock-free `WaiterNode` onto the `BlackHole` stack and calls `LockSupport.park(this)`—cleanly unmounting the Virtual Thread from its OS carrier thread!
* **Evaluated State (Indirection):** Once evaluation produces Weak Head Normal Form (`whnf`), write the result via `STATE.setRelease(this, whnf)`, null out captured free-variable fields on the thunk subclass (**critical to prevent GC drag / space leaks!**), and `LockSupport.unpark` any queued waiters.

```java
package ghc.jvm.runtime;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.concurrent.locks.LockSupport;

public abstract class Thunk {
    private static final Object UNEVALUATED = new Object();
    private static final VarHandle STATE;

    static {
        try {
            STATE = MethodHandles.lookup()
                .findVarHandle(Thunk.class, "state", Object.class);
        } catch (ReflectiveOperationException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    // Transitions: UNEVALUATED -> BlackHole -> WHNF Value
    private volatile Object state = UNEVALUATED;

    // 64-bit truncated BLAKE3 hash of the lexical STG allocation site
    public final long lexicalCostCenterId;

    protected Thunk(long lexicalCostCenterId) {
        this.lexicalCostCenterId = lexicalCostCenterId;
    }

    /** Implemented by generated HiddenClass bytecode; computes WHNF and clears free vars. */
    protected abstract Object compute() throws Throwable;

    /** Zeroed out after forcing so GC reclaims captured free variables immediately. */
    protected abstract void clearFreeVars();

    public final Object force() throws Throwable {
        Object current = STATE.getAcquire(this);
        if (current != UNEVALUATED && !(current instanceof BlackHole)) {
            return current; // Fast path: already in WHNF (single volatile-acquire read)
        }
        return forceSlowPath();
    }

    private Object forceSlowPath() throws Throwable {
        final Thread self = Thread.currentThread();
        final BlackHole myBh = new BlackHole(self);

        while (true) {
            Object witness = STATE.compareAndExchangeAcquire(this, UNEVALUATED, myBh);
            if (witness == UNEVALUATED) {
                // We won the race to evaluate this thunk
                long prevCc = CostCenterContext.push(this.lexicalCostCenterId);
                try {
                    Object whnf = unwrapIndirections(compute());
                    clearFreeVars(); // Crucial: break references to captured STG free vars!
                    Object old = STATE.getAndSetRelease(this, whnf);
                    if (old instanceof BlackHole bh) {
                        bh.wakeAll();
                    }
                    return whnf;
                } catch (Throwable ex) {
                    // Revert or poison blackhole and wake waiters so nobody hangs forever
                    Object old = STATE.getAndSetRelease(this, UNEVALUATED);
                    if (old instanceof BlackHole bh) {
                        bh.wakeAll();
                    }
                    throw ex;
                } finally {
                    CostCenterContext.restore(prevCc);
                }
            }

            if (witness instanceof BlackHole bh) {
                if (bh.owner == self) {
                    throw new NonTerminationException(this.lexicalCostCenterId);
                }
                bh.parkCurrentThread(this);
                continue; // Re-read state upon wakeup
            }

            // Another thread finished evaluating while we raced
            return witness;
        }
    }

    private static Object unwrapIndirections(Object val) throws Throwable {
        while (val instanceof Thunk t) {
            val = t.force();
        }
        return val;
    }

    private static final class BlackHole {
        final Thread owner;
        volatile Waiter waiters; // Treiber stack of parked virtual/platform threads
        private static final VarHandle WAITERS;

        static {
            try {
                WAITERS = MethodHandles.lookup()
                    .findVarHandle(BlackHole.class, "waiters", Waiter.class);
            } catch (ReflectiveOperationException e) {
                throw new ExceptionInInitializerError(e);
            }
        }

        private static final Waiter COMPLETED = new Waiter(null, null);

        BlackHole(Thread owner) { this.owner = owner; }

        void parkCurrentThread(Object blocker) {
            Thread t = Thread.currentThread();
            Waiter node = new Waiter(t, null);
            while (true) {
                Waiter head = waiters;
                if (head == COMPLETED) return; // Evaluation just completed!
                node.next = head;
                if (WAITERS.compareAndSet(this, head, node)) {
                    LockSupport.park(blocker); // Cleanly unmounts Java 21+ Virtual Thread
                    return;
                }
            }
        }

        void wakeAll() {
            Waiter head = (Waiter) WAITERS.getAndSet(this, COMPLETED);
            while (head != null && head != COMPLETED) {
                LockSupport.unpark(head.thread);
                head = head.next;
            }
        }
    }

    private static final class Waiter {
        final Thread thread;
        Waiter next;
        Waiter(Thread thread, Waiter next) { this.thread = thread; this.next = next; }
    }
}
```

### 5.2 JFR Lexical Cost-Center Attribution & Space-Leak Oracles

To solve causal attribution under laziness, attach lightweight JFR events and a Virtual-Thread-local cost-center register (`CostCenterContext`):

1. **Dual Attribution (`lexicalCostCenterId` vs `forcingCostCenterId`):**
   * When `CostCenterContext.push(this.lexicalCostCenterId)` runs in `forceSlowPath()`, any allocation or nested thunk creation inherits the lexical producer's cost center.
   * Emit a custom `@Threshold("10 us")` JFR event (`ghc.ThunkForceEvent`) recording *both* `producerHashId` and `consumerHashId`—giving the AI agent exact producer/consumer edges when diagnosing latency.
2. **Automated Space-Leak Behavioral Oracle:**
   * During QuickCheck property runs, maintain an atomic or per-thread `thunkChainDepth` counter inside `unwrapIndirections` / `forceSlowPath`.
   * If `thunkChainDepth > MAX_ALLOWED_DEPTH` (e.g., $K = 4096$), immediately emit a `ghc.SpaceLeakDetectedEvent(producerHashId, consumerHashId, depth)` and fail the property test with an actionable diagnostic telling the AI agent which exact function needs a strictness bang (`!`) or `foldl'`.

### 5.3 Zero-Leak Dynamic Loading via `defineHiddenClassWithClassData`

When compiling STG closures to JVM bytecode in a long-lived verification daemon, **do not** register classes in a standard named `ClassLoader`. Why? Because standard classes cannot reference hidden classes by symbolic JVM class names, and standard classloaders retain dead AI hallucinations in Metaspace.

Instead, pair **Java Hidden Classes** (`MethodHandles.Lookup.defineHiddenClassWithClassData`) with **`CONSTANT_Dynamic` (`condy`)**:

1. **How Cross-Hash Linking Works Without Symbolic Class Names:**
   * Suppose STG function `#HashA` calls `#HashB` and allocates thunk `#HashC`.
   * `#HashA`'s generated `.class` bytecode does **not** hardcode `invokestatic hs/HashB.eval`. Instead, it loads `#HashB`'s `MethodHandle` (or functional interface singleton) from its own **ClassData** slot via `ConstantBootstraps.classDataAt( Lookup, "_", MethodHandle.class, slotIndex )` using a `CONSTANT_Dynamic` constant-pool entry (`ldc` + `invokeExact`).
   * HotSpot C2 treats `MethodHandle` constants loaded via `CONSTANT_Dynamic` from `classData` as **compile-time constants (`@Stable`)**—inlining across `#HashA` $\to$ `#HashB` with **zero overhead**, identical to a direct `invokestatic`!
2. **Automatic Garbage Collection of Failed AI Candidates:**
   * Pass `ClassOption.STRONG` **omitted** (default weak hidden class relationship):
   ```java
   List<Object> deps = List.of(handleForHashB, constructorForThunkC);
   MethodHandles.Lookup hiddenLookup = residentLookup.defineHiddenClassWithClassData(
       bytecodeBytesForHashA,
       deps,
       /* initialize = */ true
       // Notice: NO ClassOption.STRONG!
   );
   MethodHandle entryPoint = hiddenLookup.findStatic(
       hiddenLookup.lookupClass(), "entry", entryMethodType
   );
   ```
   * While the resident CAS cache or active test holds `entryPoint`, `#HashA` stays JIT-compiled in C2 code cache. The instant an AI mutation fails QuickCheck or a space-leak oracle and `entryPoint` is dropped, **the JVM garbage collector reclaims both the heap objects and `#HashA`'s hidden class metadata automatically!**

---

## 6. Implementation Checklist for the Compiler Agent

1. **[ ] AST Canonicalizer & BLAKE3 CAS:** Implement De Bruijn $\alpha$-normalization + Tarjan SCC tie-breaking (`preHash` sort) on Core ($H_{\text{sem}}$) and STG ($H_{\text{stg}}$). Strip `SourceNote` spans into a sidecar `SymbolTable` before hashing.
2. **[ ] Generic ADT Runtime Carriers:** Emit shared `Con0`..`ConN` (and primitive-specialized `Con_Long`, `Con_Double`) carrier classes rather than generating a fresh JVM `.class` per Haskell data constructor.
3. **[ ] Bytecode Emitter via `java.lang.classfile` (JDK 24+):** Emit STG closures as subclasses of `ghc.jvm.runtime.Thunk` (for updatable `StgRhsClosure`s) or static `entry` methods (for known-arity functions), wiring external hash dependencies exclusively via `CONSTANT_Dynamic` + `ConstantBootstraps.classDataAt`.
4. **[ ] Free-Variable Nulling (`clearFreeVars`):** Verify that every generated `Thunk` subclass zeroes its captured reference fields before `STATE.getAndSetRelease(this, whnf)` completes—otherwise evaluated thunks retain dead object graphs and trigger false-positive space leaks.
5. **[ ] JFR Invariant Harness:** Register `ThunkForceEvent`, `SpaceLeakDetectedEvent`, and the periodic `SymbolDictionaryEvent` in the resident JVM test runner so every QuickCheck failure returns human-readable Haskell names, lexical spans, and exact thunk chain depths to the AI repair loop.
