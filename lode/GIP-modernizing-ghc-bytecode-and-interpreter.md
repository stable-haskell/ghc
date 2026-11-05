# GIP: Modernizing GHC ByteCode and the RTS Interpreter

## Metadata

| Field | Value |
|---|---|
| Status | Draft for technical discussion; no implementation or performance qualification claimed |
| Review date | 2026-11-05 |
| Scope | Bytecode generation, representation, execution, native interoperability, external-interpreter transport, and cross-target compile-time execution |
| Proposed name | **BCOv2**: typed, dual-bank register bytecode |
| Reviewed GHC source | `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` |
| Repository GHC pin | `stable-haskell/ghc`, revision `2c2ebfa8a18a017f023d3681efc98e6731281abd` |
| Reviewed JVM-GHC checkout | `/Users/angerman/Projects/zw3rk/jvm-ghc`, HEAD `d68415f188dc3b7189e9f62bdb770f0da77b9854` |
| Evidence | Static source inspection and independent compiler, runtime, and protocol reviews |
| Measurements | No compiler builds, execution benchmarks, hardware-counter measurements, or TH timing experiments performed |
| Compatibility policy | Preserve BCOv1 during migration; introduce explicit format, runtime, and protocol versioning |

The repository pin is recorded in `flake.lock:20–34`. The supplied source’s `configure.ac:9–15` defaults to version `9.14`; this does not establish a particular upstream release tarball or patch version. References to “GHC 9.14” below mean **this inspected source snapshot**.

Unless explicitly identified as JVM-GHC paths, source citations are relative to the GHC source root above. Citation links point into that exact local tree.

## Abstract / Executive Summary

This proposal introduces a versioned register-bytecode format, an explicit execution-frame contract, and a symbolic installation protocol for GHC’s interpreter. Its purpose is to improve maintainability, make costs measurable, and support execution environments whose object model and calling conventions differ from the native RTS.

The proposed architecture has five parts:

1. A normalized, typed execution representation derived from **already-unarised STG**, retaining explicit local control flow and debugging information.
2. BCOv2 instructions addressing separate scalar and reference register banks, with fixed-width instructions selected per function.
3. Explicit activation and continuation frames, with precise root ownership and resumable state.
4. Native calling-convention adapters isolated from ordinary interpreted calls and returns.
5. Versioned, bounded installation bundles that batch resolution and allocation while preserving TH callback ordering and runtime-resource ownership.

Several premises commonly used to motivate this redesign do not hold in the inspected source:

| Premise | Verified correction |
|---|---|
| Bytecode generation precedes Unarise | Bytecode already runs mandatory `StgUnarise`, followed by bytecode-specific `StgBcPrep`. |
| Unarise eliminates the need for tuple-return adapters | Unarise leaves multi-value returns. Native register-and-stack calling conventions still require adapters. |
| Every push or slide mutates `bco_bitmap` | The BCO bitmap describes argument or continuation layouts. These handlers do not mutate it per instruction. |
| Every interpreted foreign call prepares an `ffi_cif` | CIF preparation occurs during linking. Execution still copies arguments, constructs argument pointers, and calls `ffi_call`. |
| `CreateBCOs` installs BCOs one at a time | It already installs a mutually recursive group in one request and parallelizes serialization internally. |
| All primitive operations call native wrappers | Some arithmetic and bit operations already have bytecode implementations. |

The defensible proposal is therefore **not** “move bytecode after Unarise and remove the interpreter’s obsolete machinery.” It is to establish a cleaner execution contract at that existing boundary, separate internal execution from external ABI obligations, and evaluate independently selectable implementation changes.

No runtime bottleneck or speedup is established by this review. The first implementation stage must instrument the existing system before selecting performance changes.

## 1. Motivation & Quantified Pain Points in GHC 9.14’s Current `StgBCO` / `interpretBCO`

### 1.1 The actual compilation pipeline

For module bytecode generation, the inspected pipeline is:

```text
Core
  → add implicit bindings
  → CorePrep
  → CoreToStg
  → mandatory Unarise
  → optional STG CSE / lambda lifting
  → StgBcPrep
  → dependency/free-variable and code-generation preparation
  → StgToByteCode
  → ProtoBCO
  → assembly into UnlinkedBCO
  → resolution into ResolvedBCO
  → runtime BCO creation
```

`hscInteractive` runs CorePrep, calls `myCoreToStg ... True`, and then invokes `byteCodeGen`. `myCoreToStg` calls `coreToStg` and `stg2stg`. The configured STG pipeline explicitly places mandatory Unarise before `StgBcPrep`. Interactive expression compilation also uses the bytecode STG path. [Driver/Main.hs:2133–2158, 2379–2386, 2770–2795][g-main]; [Driver/Config/Stg/Pipeline.hs:38–46][g-stg-config].

“Post-Unarise” is necessary but insufficient to identify an interface. A replacement must state whether it consumes STG before or after:

- bytecode-specific breakpoint preparation;
- join-point rewriting;
- free-variable annotation;
- dependency sorting;
- evaluatedness and pointer-tagging preparation.

These transformations are not interchangeable. The existing pipeline adds dependency/free-variable information and performs `enforceEpt`; bytecode-specific evaluatedness handling is conservative. [Stg/Pipeline.hs:88–105, 139–150][g-stg-pipeline]; `compiler/GHC/Stg/EnforceEpt.hs:638–645`.

### 1.2 What Unarise removes—and what it preserves

Unarise eliminates tuple- and sum-valued binders and expands argument occurrences into component arguments. It deliberately leaves unboxed tuples in return positions. Unboxed sums become tag-plus-payload tuples, with overlapping payload slots where representations permit. [Stg/Unarise.hs:9–130][g-unarise].

Two distinctions remain essential:

**Lifted and unlifted references are both GC references, but have different evaluation semantics.** A dual reference bank must not erase this distinction and accidentally enter an unlifted value. The Unarise implementation explicitly preserves separate lifted and unlifted pointer slots. [Stg/Unarise.hs:133–167][g-unarise].

**Zero-width arguments still participate in application.** Void/state arguments remain in function argument positions even though they occupy no payload words. The runtime recognizes `stg_ap_v_info` as one argument occupying zero words. [Stg/Unarise.hs:1050–1095][g-unarise]; [Interpreter.c:973–974, 1206–1210][g-interpreter].

For example:

```text
f :: Int# -> State# RealWorld -> ...
```

has two application arguments but only one scalar payload word on a 64-bit target. BCOv2 must preserve both quantities.

### 1.3 Bytecode-specific normalization loses useful control-flow structure

`StgBcPrep`:

- moves breakpoints directly beneath closure bindings;
- converts `StgLetNoEscape` into `StgLet`;
- protects not-necessarily-lifted join points using a void argument.

Its explanatory note states that the existing bytecode generator treats joins as ordinary variables rather than local jump targets. [Stg/BcPrep.hs:50–95, 156–213][g-bcprep].

This is a concrete architectural opportunity: a new bytecode lowering can retain joins as local blocks, avoiding the need to represent some local control transfers as closure applications.

It is not a measured performance finding. Preserving joins also requires a replacement for the existing breakpoint placement and representation-polymorphic join handling.

### 1.4 Tuple machinery implements native interoperability

The current bytecode machine keeps values on its stack, but orders multi-value arguments and results according to native register assignment and spill locations. `layoutNativeCall` explicitly computes this arrangement. [ByteCode/Types.hs:117–150][g-types]; [StgToByteCode.hs:1592–1649][g-stg-bc].

For multiple non-void results, the generator emits a call-information word, a helper tuple BCO, and `RETURN_TUPLE`, assembled into the RTS tuple-return instructions. The helper BCO provides GC and resumption information; it is not a heap-boxed Haskell tuple. [StgToByteCode.hs:471–484, 1682–1797][g-stg-bc].

The native bridges save return registers before entering the interpreter and restore registers when returning to compiled code. [StgMiscClosures.cmm:220–282, 367–411][g-misc].

The inspected implementation has a concrete limit:

> A native tuple return may spill at most **62 words** through the supported `stg_ctoi_tN` family.

This is not a limit of 62 source tuple elements. Some components travel in registers; some representations occupy multiple words on particular targets. The call-information encoding also uses 24 register-mask bits and an 8-bit continuation offset. [ByteCode/Asm.hs:975–1037][g-asm].

BCOv2 can remove this native arrangement from **internal interpreted calls**. It cannot remove native ABI conversion from mixed interpreted/native execution.

### 1.5 Instruction encoding: measurable size facts, unmeasured execution costs

The instruction stream consists of `Word16` units. The low eight opcode bits select the handler; `0x8000` selects large operands. Eligible operands expand to target-word width when any eligible operand in that instruction requires widening. Explicit `SmallOp` operands remain 16-bit. [ByteCode/Asm.hs:259–288, 323–337, 410–418, 537–555][g-asm]; [Interpreter.c:97–115, 1509–1514][g-interpreter].

The following sizes are exact encoding arithmetic, excluding pools and BCO headers:

| Instruction | Small operands | Large operands, 32-bit target | Large operands, 64-bit target |
|---|---:|---:|---:|
| `PUSH_L` | 4 bytes | 6 bytes | 10 bytes |
| `PUSH_LL` | 6 bytes | 10 bytes | 18 bytes |
| `PUSH_LLL` | 8 bytes | 14 bytes | 26 bytes |
| `SLIDE` | 6 bytes | 10 bytes | 18 bytes |

The corresponding operand declarations appear in `ByteCode/Asm.hs:580–583,638`.

For example, represented as numeric 16-bit units:

```text
PUSH_L 7:
    0002 0007

PUSH_L 65536, 64-bit target:
    8002 0000 0000 0001 0000

PUSH_LL 7 65536, 64-bit target:
    8003 0000 0000 0000 0007 0000 0000 0001 0000
```

The existing generator already fuses adjacent local pushes. Three small `PUSH_L` instructions occupy 12 bytes; a small `PUSH_LLL` occupies 8 bytes. Conversely, one large and two small independent pushes occupy 18 bytes on a 64-bit target, while a widened `PUSH_LLL` occupies 26 bytes. These facts demonstrate an encoding tradeoff, not a runtime regression. [StgToByteCode.hs:284–292][g-stg-bc].

Assembly also performs an initial short-jump sizing pass and repeats sizing with long jumps when necessary. [ByteCode/Asm.hs:198–229][g-asm].

A fixed-width format removes this particular relaxation problem. It can increase the size of short instructions and must be evaluated against the existing compact encoding.

### 1.6 Stack traffic and GC layout are separate concerns

`PUSH_L`, `PUSH_LL`, `PUSH_LLL`, `SLIDE`, allocation instructions, and application instructions make operand movement explicit. That is a plausible source of instruction and memory traffic. Its execution-time share is unknown.

The claim that each such operation mutates a pointer bitmap is incorrect.

`StgBCO` contains instruction, literal, and reference-array pointers, arity and size fields, and an inline bitmap. The bitmap describes function arguments or continuation free variables. It is copied at construction. [Closures.h:418–446][g-closures]; `rts/PrimOps.cmm:2171–2178`.

The interpreter instead reconstructs a GC-valid stack at selected boundaries. Its source explains both function and continuation cases, including the continuation-entry slides that remove conversion headers. [Interpreter.c:1384–1414][g-interpreter].

The bitmap is consumed by PAP and return-frame scanning. Its placement also reflects a compacting-GC restriction on layout-metadata indirection. [Scav.c:371–373, 2009–2019][g-scav]; [Closures.h:424–430][g-closures].

BCOv2 should therefore claim:

- less dependence on mixed scalar/reference operand-stack layouts;
- fewer explicit operand-stack rearrangements where register allocation succeeds;
- a simpler relationship between register representation and root classification.

It should not claim to eliminate a per-instruction bitmap-update cost that this implementation does not incur.

### 1.7 Dispatch and application: structural findings

`interpretBCO` initializes local code and pool pointers, fetches an instruction, and executes `switch (bci & 0xFF)`. Handlers commonly return to `nextInsn`. Optional counters already record instruction and opcode-pair frequencies. [Interpreter.c:1463–1514][g-interpreter].

This establishes the dispatch architecture. It does not establish:

- the machine-code form selected by a particular C compiler;
- branch-target-buffer aliasing as a measured problem;
- repeated C-stack state reloads on every instruction;
- dispatch as the dominant cost.

In fact, the interpreter keeps code and pool pointers in locals across ordinary dispatch. It explicitly reloads them after a foreign call that may have moved the BCO. [Interpreter.c:1466–1472, 2899–2907][g-interpreter].

Closure entry follows indirections with an acquire load, handles several closure forms directly, and falls back to native RTS execution where necessary. PAP application distinguishes argument count from occupied words and handles exact, under-, and overapplication. [Interpreter.c:791–928, 1206–1346][g-interpreter].

No per-call-site inline cache is apparent in these examined paths. That is an opportunity to investigate, not evidence that all entries repeatedly execute an identical expensive path.

### 1.8 FFI and IPC: existing work must be credited

FFI signatures are resolved during linking into prepared CIFs. Per-execution work remains in argument copying, argument-pointer construction, runtime transition handling, and `ffi_call`. [ByteCode/Linker.hs:98–100][g-linker]; [GHCi/FFI.hsc:65–94][g-ffi]; [Interpreter.c:2806–2907][g-interpreter].

Similarly, `CreateBCOs` already accepts a whole group. The loader builds a shared index environment, resolves the selected BCOs, and calls it once. Serialization uses chunks of at most **100 BCOs**, processed in parallel within that single message. [Linker/Loader.hs:1008–1020][g-loader]; [GHCi/Message.hs:664–689][g-message].

Residual small requests remain, but their latency contribution must be measured separately from bytecode execution.

### 1.9 What is quantified—and what remains unknown

This review establishes:

- exact instruction widths and widening rules;
- the 62-native-spill-word tuple-return limit;
- the 24-plus-8-bit native call-information layout;
- existing 100-BCO serialization chunks;
- concrete stack, FFI, linking, and serialization operations.

It does **not** establish a percentage of runtime spent in any of them.

The performance program begins by collecting phase times and costs. Source complexity and operation counts can guide instrumentation, but cannot select an optimization by themselves.

## 2. Proposed Architecture: Post-Unarise Dual-Bank Register BCO (`BCOv2`)

### 2.1 Separate three contracts

BCOv2 shall separate:

1. **Semantic input:** normalized STG-derived operations, representations, calls, results, and debugging identities.
2. **Portable artifact:** instructions, descriptors, symbolic references, literals, and source metadata.
3. **Runtime realization:** native RTS frames, JVM objects, or another target’s execution structures.

A serialized artifact must not encode native heap offsets, process addresses, Cmm registers, or Java object identities as its semantic interface.

```mermaid
flowchart TD
    U["Unarised STG"] --> V1["Existing BcPrep and BCOv1"]
    U --> N["BCOv2 normalization and validation"]
    N --> B["BCOv2 code and symbolic descriptors"]
    B --> C["Native RTS register interpreter"]
    B --> J["JVM Fiber interpreter or generated classes"]
    B --> O["Other qualified target engines"]
    C <--> A["Native call and return adapters"]
    A <--> NC["Compiled GHC code"]
    C --> R["Explicit frames and RTS services"]
    J --> JR["Explicit Fiber frames and JVM RTS services"]
```

The portable format is not itself a requirement to introduce a new native closure tag. That is an in-memory implementation choice. Conversely, a new layout cannot safely reuse the old closure tag without updating every consumer that assumes `StgBCO`.

### 2.2 Define the normalization seam precisely

The proposed compiler adapter branches from unarised STG **before existing `StgBcPrep` discards local join structure**.

Its replacement preparation pass must:

- retain joins as local blocks where their lifetime and control-flow conditions permit;
- derive concrete argument, environment, and result representations;
- retain liftedness separately from pointerhood;
- make logical application arity explicit;
- preserve source and breakpoint occurrence identities;
- produce closure environments and dependency information;
- lower operations into a verified control-flow graph;
- make no unsupported assumption that a reference is already evaluated or tagged.

The adapter may reuse existing analyses. It must not serialize GHC’s internal STG datatypes as a stable format.

For JVM-GHC, this semantic input can align with JSTG. Upstream adoption should not require GHC to adopt JVM-specific runtime objects or every existing JSTG deployment choice.

### 2.3 Activation model

An activation conceptually contains:

```text
Activation
    code owner and entry identity
    current PC
    suspended/resumption state
    scalar-window extent
    reference-window extent
    continuation link
    environment and argument/result descriptors
    live-location/debug-map identity
```

The machine has two logical banks:

```text
W[i]  scalar values, floating-point bit patterns, and classified addresses
R[i]  GC-traced references
```

For the initial 64-bit execution profile:

- `W` slots are 64-bit containers;
- `Float#` uses a specified 32-bit bit pattern within a slot;
- `Double#` uses a 64-bit bit pattern;
- narrow integer operations specify extension and truncation;
- `R` slots preserve lifted/unlifted representation metadata;
- void/state values occupy no physical slot.

A bank is a logical interface. Native implementations need not allocate two heap arrays per activation. A native frame can contain adjacent scalar and reference regions on the explicit Haskell stack.

The initial profile is explicitly 64-bit. That does not make BCOv2 a transparent replacement for supported 32-bit GHC configurations. BCOv1 remains available until a separately specified 32-bit realization is qualified.

### 2.4 Calls, arity, and results

Descriptors must distinguish:

| Quantity | Meaning |
|---|---|
| Application arity | Number of logical arguments, including relevant zero-width arguments |
| Scalar payload count | Number of occupied scalar slots |
| Reference payload count | Number of occupied reference slots |
| Environment layout | Captured variables and their representations |
| Remaining PAP arity | Arguments still required after partial application |
| Result shape | Ordered result components and their bank locations |

The current generator already separates these concepts: raw BCO arity includes arguments and captured free variables, while exposed PAP arity and captured payload sizes are tracked separately. [StgToByteCode.hs:365–387, 548–553, 583–587][g-stg-bc].

A known saturated call transfers arguments according to its descriptor. An unknown application uses generic apply semantics. Underapplication allocates a PAP; overapplication creates an explicit continuation for remaining arguments.

A multi-value return uses an ordered result shape, for example:

```text
ResultShape 17:
    component 0: Int64       → W[0]
    component 1: LiftedRef   → R[0]
    component 2: Float64     → W[1]
```

This ordering is semantic. A native adapter maps it to GHC registers and spill slots only when crossing that boundary.

### 2.5 Register windows do not remove continuations

Non-tail calls preserve a caller activation and its precise resume PC. Tail calls reuse the incoming continuation and may reuse storage after completing a safe argument transfer.

The following remain explicit Haskell state:

- return/case continuations;
- thunk update frames;
- exception and masking frames;
- application and oversaturation frames;
- underflow frames;
- profiling and stack-observation frames;
- FFI transition frames.

Argument and result transfers must have parallel-copy semantics when windows overlap. Sources remain rooted until all destination references have been installed. Only then may obsolete source references be cleared.

Suspended callers retain their own liveness and debugging maps. Recording only the currently executing frame is insufficient.

### 2.6 Semantic preservation obligations

A BCOv2 engine must preserve:

- CAF identity and update ownership;
- thunk entry, black-holing, and exception behavior;
- exact, partial, and oversaturated application;
- asynchronous exceptions and masking;
- scheduler suspension and resumption;
- stack capture and debugger behavior;
- native-call classification and lifetime requirements;
- profiling identities and applicable cost-centre behavior.

The register machine changes operand placement. It does not redefine Haskell evaluation or scheduling.

## 3. Instruction Set Specification, Fixed-Width 32/64-Bit Encoding & GC Bitmap Simplification

### 3.1 Artifact structure

A proposed artifact contains:

```text
Header
    magic
    format major/minor
    required feature set
    semantic machine profile
    primop and runtime interface versions
    section directory

Sections
    functions and instruction streams
    representation and call descriptors
    closure/environment descriptors
    constants and literal bytes
    symbolic imports and exports
    group-local references
    native-boundary descriptors
    source and breakpoint metadata
    liveness and variable-location maps
```

The wire format uses explicit integer widths and canonical byte ordering. Section references are bounded offsets or indices.

Canonical artifacts contain no:

- heap addresses;
- `StablePtr` values;
- native function addresses;
- JVM references;
- mutable inline-cache contents;
- runtime CAF state.

Those belong to a per-load realization.

### 3.2 Fixed width per function

The proposed baseline supports two instruction modes, selected once for each function.

**32-bit mode**

| Format | Fields |
|---|---|
| ABC | opcode:8, A:8, B:8, C:8 |
| ABx | opcode:8, A:8, Bx:16 |
| Ax | opcode:8, Ax:24 |

**64-bit mode**

| Format | Fields |
|---|---|
| ABC | opcode:8, reserved:8, A:16, B:16, C:16 |
| ABx | opcode:8, reserved:8, A:16, Bx:32 |
| Ax | opcode:8, reserved:8, Ax:48 |

Rules:

1. A function contains only instructions of its declared width.
2. All fields use specified bit positions; decoding never depends on C bit-field layout.
3. Reserved bits must be zero in the initial format.
4. Opcode definitions determine operand banks and field interpretations.
5. PC values count instructions, not bytes.
6. Relative branch displacements are signed and measured from the following instruction.
7. Constants too large for an immediate reside in a typed constant pool.
8. Calls with many operands refer to immutable descriptors.
9. If any field fails to fit, the assembler selects 64-bit mode for that function or rejects a declared resource-limit violation.
10. No hidden prefix changes the width of subsequent instructions.

This removes variable-length operand decoding and branch-size relaxation within a function. It also makes 32-bit mode capable of naming 256 slots per bank and 64-bit mode capable of naming 65,536 slots per bank, subject to lower resource limits.

It does not guarantee smaller programs. A current two-byte instruction becomes four bytes in 32-bit mode. Descriptor tables also consume space and introduce loads.

LuaJIT provides a relevant precedent for 32-bit ABC/AD instruction fields. Dalvik provides a precedent for register-based frames, but its encoding uses multiple instruction formats and sizes; it is not evidence that every register VM should use one universal fixed width. [LuaJIT bytecode definition](https://github.com/LuaJIT/LuaJIT/blob/v2.1/src/lj_bc.h); [Dalvik bytecode specification](https://source.android.com/docs/core/runtime/dalvik-bytecode).

### 3.3 Core instruction families

The following specifies the proposed semantic core. Numeric opcode allocation remains an implementation-stage deliverable.

| Family | Representative operations | Required semantics |
|---|---|---|
| Scalar movement | `MOV_W`, `CONST_W` | Copy or materialize an explicitly typed scalar |
| Reference movement | `MOV_R`, `CONST_R` | Copy a traced reference or load a linked reference-table entry |
| Environment access | `LOAD_ENV_W`, `LOAD_ENV_R` | Access validated closure-environment fields |
| Constructor operations | `ALLOC_CON`, `LOAD_FIELD_W`, `LOAD_FIELD_R`, `TAG` | Respect target constructor layout and evaluation rules |
| Closure construction | `ALLOC_FUN`, `ALLOC_THUNK`, recursive-group initialization | Initialize every field before publication |
| Primitive operations | `PRIM` with a versioned typed descriptor | Define widths, effects, results, and exceptional behavior |
| Control flow | `JMP`, conditional branch, `SWITCH` | Branch only to valid instruction boundaries |
| Evaluation | `ENTER` | Evaluate a lifted closure to the required form and resume explicitly |
| Application | `CALL_KNOWN`, `APPLY`, `TAILCALL_KNOWN`, `TAILAPPLY` | Preserve logical arity and PAP/oversaturation behavior |
| Return | `RETURN` with a result descriptor | Transfer an ordered scalar/reference result vector |
| Runtime transitions | `RTS_OP`, `FOREIGN_CALL`, `POLL` | Materialize state and invoke the defined runtime service |
| Debugging | `BREAK` | Preserve occurrence identity, visible variables, and resume semantics |

A generic typed `PRIM` descriptor avoids consuming a separate opcode for every width and primitive-operation combination. Common primitives may later receive dedicated opcodes after measurement.

The current interpreter already has direct arithmetic and bit-operation bytecodes. BCOv2 extends or reorganizes that coverage; it does not introduce direct primitive execution for the first time. [StgToByteCode.hs:667–674][g-stg-bc]; [ByteCode/Asm.hs:708–772][g-asm].

### 3.4 Example lowering

Consider a normalized local block:

```text
x : Int64
y : Int64
k : local continuation receiving Int64

z = addInt64 x y
jump k(z)
```

A register lowering can assign the result directly to the continuation’s incoming slot:

```text
PRIM addInt64, inputs=[W0,W1], outputs=[W2]
JMP k
```

No operand-stack push or slide is required for this transfer.

This example does not imply that all moves disappear. Register-pressure handling, argument permutation, overlapping windows, and incompatible join assignments still require moves or spills.

### 3.5 Verification

Before execution, the loader verifies:

- header versions, required features, and machine profile;
- section bounds, alignment, counts, and integer-overflow checks;
- instruction widths and reserved bits;
- opcode validity and operand kinds;
- register and pool indices;
- branch destinations;
- definite initialization of readable registers;
- representation compatibility at control-flow merges;
- call argument/result layouts;
- closure environment and constructor field layouts;
- safepoint and suspended-frame maps;
- breakpoint/source-map references;
- declared resource limits.

Verification must be bounded in memory and time. Malformed graphs and recursive metadata must not cause unbounded verifier recursion.

Structural verification does not turn arbitrary Haskell, unsafe operations, or native FFI into sandbox-safe code. Execution capabilities and process isolation remain separate requirements.

### 3.6 GC: separate pointer classification from liveness

A dual-bank design makes **pointer classification** simple:

- `R` contains references;
- `W` is not scanned as references.

It does not automatically solve **liveness**.

Scanning every reference ever written into a window would retain dead objects and could affect weak references, finalization, and memory behavior. Therefore BCOv2 needs liveness maps for active and suspended states.

The reference implementation should use this discipline:

1. Initialize reference slots to a recognized empty value.
2. At each GC-visible state, retain every live reference in owned, registered storage.
3. Clear dead reference slots before publishing that state.
4. Record the current or suspended PC and corresponding map identity.
5. Scan the reference region using frame-local layout information.
6. Reload borrowed addresses after moving GC or stack relocation.

For the native RTS, the initial frame representation should live within the explicit Haskell stack and participate in its existing mutation/dirty-stack protocol. Frame extents needed by collectors must be directly available; they must not violate the compacting collector’s layout-indirection constraint.

For JVM execution, dead references must be nulled in both active and suspended reusable windows. A semantic liveness bitmap alone does not prevent Java’s collector from retaining objects reachable through an `Object[]`.

An optimized native implementation may later scan sparse live-reference maps instead of clearing and scanning whole regions. That alternative requires its own collector and stack-walking qualification.

The simplification is consequently:

> Bank identity determines pointerhood; static state maps determine liveness; explicit frames determine ownership and resumption.

It is not “all GC metadata disappears.” More safepoint maps can increase metadata size compared with BCOv1’s relatively sparse reconstruction boundaries.

### 3.7 Addresses require separate lifetime rules

`Addr#` is not a GC reference merely because it points into memory associated with a Haskell value.

BCOv2 must classify addresses as appropriate to the target:

- static/native addresses with an owner;
- pinned-storage addresses;
- borrowed addresses valid only within a bounded region;
- target-specific address handles.

A heap-derived address cannot be kept in `W` across movement or suspension without the required pinning, owner reference, or reconstruction mechanism. The dual-bank representation must not conceal roots inside integer-looking values.

## 4. Modern Interpreter Engine: `musttail` Threaded Dispatch, Superinstructions & Bytecode Quickening / Inline Caching

### 4.1 Keep instruction semantics independent of dispatch

The initial BCOv2 engine should use a portable switch implementation as:

- the reference execution engine;
- a fallback on unsupported toolchains;
- a correctness comparison for optimized dispatch.

Alternative engines should execute the same verified artifacts and share generated opcode metadata where practical.

This permits dispatch experiments without simultaneously changing register allocation, FFI behavior, or linking.

### 4.2 Tail-call-threaded handlers

A tail-call-threaded implementation assigns instructions or instruction families to small C functions. Each handler tail-calls the next handler with a uniform signature.

The key correctness requirement is a **guaranteed** tail call on every handler-cycle edge. Ordinary optimization-dependent tail-call elimination is insufficient.

Clang’s `musttail` applies to a return statement and imposes constraints on argument counts, types, calling conventions, and local lifetimes. `preserve_none` can change register usage, but its ABI is documented as unstable. Both features should remain private implementation details behind compiler/target feature tests. [Clang attribute reference](https://clang.llvm.org/docs/AttributeReference.html#musttail).

The authoritative resumable state and every live root must reside in registered, activation-owned storage. Handlers may borrow values into C locals between safepoints. They must materialize state before any operation that can suspend, collect, inspect, or relocate it, and reload borrowed addresses afterward.

The execution context belongs to a TSO/activation. It cannot be one global context or a single OS-thread-local context: capability migration, nested interpreter entry, and FFI callbacks make those models inadequate.

If a build cannot guarantee bounded handler-stack depth, it selects the switch engine. It must not silently compile handler recursion as ordinary calls.

CPython 3.14 is a relevant precedent for small C opcode functions connected by tail calls. Its documentation reports a preliminary 3–5% geometric-mean improvement for a particular comparison and recommends PGO. That result is evidence about CPython’s configuration, not a prediction for GHC. [Python 3.14 interpreter documentation](https://docs.python.org/3.14/whatsnew/3.14.html#whatsnew314-tail-call).

UPB’s fast decoder also uses `UPB_MUSTTAIL` dispatch, but it is a parser implementation rather than a Haskell interpreter. [UPB dispatch source](https://github.com/protocolbuffers/protobuf/blob/main/upb/wire/decode_fast/dispatch.h).

### 4.3 Computed-goto token threading

A computed-goto engine can dispatch through a table of handler labels while retaining integer opcodes in artifacts.

Potential advantages include distinct indirect-branch sites and reduced central-loop control flow. Potential costs include larger text, instruction-cache pressure, and compiler-dependent merging of dispatch sites.

The implementation must:

- retain token bytecode rather than serializing code addresses;
- validate opcodes before indexing dispatch tables;
- preserve safepoint and debugger semantics;
- support the selected compiler’s extension explicitly;
- retain the switch fallback.

GNU labels-as-values define the relevant extension. They do not establish a performance advantage for this interpreter. [GCC labels-as-values documentation](https://gcc.gnu.org/onlinedocs/gcc/Labels-as-Values.html).

### 4.4 Correct use of external engine precedents

The following distinctions matter:

- **LuaJIT:** relevant for register-bytecode encoding and specialized execution design; not evidence that GHC should adopt C `musttail` dispatch.
- **WebKit LLInt:** an interpreter tier.
- **WebKit FTL:** an optimizing compiler tier.
- **V8 Sparkplug:** a baseline machine-code compiler, not a `musttail` interpreter.

Sparkplug is relevant to a possible later baseline-compilation tier and to preserving interpreter-compatible frame conventions. It is not evidence for a particular dispatch implementation. [WebKit execution tiers](https://docs.webkit.org/Deep%20Dive/JSC/JavaScriptCore.html); [V8 Sparkplug design](https://v8.dev/blog/sparkplug).

### 4.5 Superinstructions

Candidate fusions include:

| Candidate | Semantic intent |
|---|---|
| `ENTER_LOCAL` | Evaluate an existing reference register without an intermediate operand-stack push |
| `PUSH_CONT_ENTER` | Establish a continuation and evaluate a closure |
| `ALLOC_CON_RETURN` | Allocate a constructor and return it through the current continuation |
| `UNBOXED_ARITH_BRANCH` | Perform a selected scalar operation and branch on its result |
| `APPLY_FUN1` | Apply one logical argument to a guarded function shape |

These are candidates for measured selection, not a required initial opcode inventory.

Each fusion needs a specification of:

- input/output registers;
- intermediate roots;
- allocation and poll points;
- exception behavior;
- profiling effects;
- debugger-visible positions;
- fallback or unfused equivalence.

Fusion must not remove a required poll, breakpoint, update-frame action, or observable exception boundary. Debug mode may de-fuse an operation or use its logical suboperation map.

BCOv1 already has small superinstructions such as `PUSH_LL` and `PUSH_LLL`. BCOv2 should build on that experience rather than describe instruction fusion as absent.

### 4.6 Evaluation and application are different operations

`ENTER` evaluates a closure. A function is already in weak-head normal form; entering it does not apply an argument.

Consequently, a proposed specialization named `ENTER_FUN_ARITY1` must not silently mean “call this unary function.” Application belongs to a distinct operation such as `APPLY_FUN1`.

Likewise:

- entering a constructor can return an already evaluated value;
- entering an indirection must follow the current target with the established ordering;
- entering a thunk must preserve update and black-hole behavior;
- applying a PAP must preserve captured arguments and remaining arity.

The existing acquire load on indirection entry is a concrete ordering obligation. [Interpreter.c:791–797][g-interpreter].

### 4.7 Inline-cache design

The initial cache design should specialize **call shape and dispatch metadata**, not memoize evaluation results.

A cache entry may contain:

```text
call-site identity
expected closure/info shape
logical arity and representation descriptor
target code identity
loader generation
specialized handler identity
```

On each hit:

1. Observe the current closure through the required runtime protocol.
2. Check the expected shape and loader generation.
3. Confirm the application conditions.
4. Execute the specialized path with equivalent polling, profiling, and debugging behavior.
5. Otherwise use the generic path.

Caches must not permanently classify a mutable thunk as a constructor or remember an indirection target without revalidation.

Even static info-table or code addresses can become invalid on unload. Entries require generation checking and code-owner lifetime rules. Any heap reference stored in a cache requires GC visibility, relocation, barriers where applicable, and a decision about semantic reachability.

### 4.8 Prefer side-table quickening initially

Keep canonical instructions immutable and store specialization in a per-load side table:

```text
canonical instruction PC → specialization entry
```

Benefits include stable PCs, deterministic artifacts, unchanged source maps, and easier invalidation.

Per-capability tables can reduce shared mutation, but must still respect code lifetime and capability migration. Shared tables need defined publication and synchronization.

In-place instruction rewriting can be considered later. It would require:

- atomic publication;
- width preservation;
- original-PC reconstruction;
- breakpoint coordination;
- invalidation on unload;
- compatibility with aliased instruction storage.

The existing `newBCO#` surface exposes array-aliasing behavior. A new immutable-code contract should use a distinct versioned construction path rather than silently changing that behavior.

## 5. Eliminating `libffi` Bottlenecks & Unboxed-Tuple Trampolines

### 5.1 Identify the work that actually occurs

`StgToByteCode` emits an `FFIInfo` signature and call-safety flags. During linking, `PrepFFI` allocates the argument-type array and CIF and calls `ffi_prep_cif`. [StgToByteCode.hs:2084–2098][g-stg-bc]; [ByteCode/Linker.hs:98–100][g-linker]; [GHCi/FFI.hsc:71–83][g-ffi].

Each executed `CCALL` then:

1. Obtains the prepared CIF.
2. Copies arguments out of the TSO stack.
3. Constructs libffi’s argument-pointer array.
4. Restores the Haskell thread’s `errno`.
5. Constructs a GC-valid stack and roots the BCO.
6. Suspends the thread when required.
7. Calls `ffi_call`.
8. Resumes and handles exceptional changes to the stack.
9. Reloads moved code/pool pointers.
10. Saves `errno` and transfers the result.

These operations are explicit in [Interpreter.c:2772–2926][g-interpreter].

The source explains why arguments are copied: suspension can relinquish ownership of the TSO stack, and the stack may move. Removing the copy without replacing that lifetime guarantee is incorrect.

### 5.2 Establish a reusable foreign-call descriptor

BCOv2 should represent a foreign call with a descriptor containing:

- ABI and calling convention;
- argument and result representations;
- static symbol or dynamic-address source;
- safety and interruptibility classification;
- marshalling plan;
- root and owner requirements;
- applicable `errno` behavior;
- callback/reentry requirements;
- target/profile capabilities.

Prepare reusable descriptor state during loading.

Signature interning may reduce repeated preparation, but must key on all ABI-relevant fields. Its benefit remains to be measured. The current system already performs preparation outside the execution loop.

### 5.3 Retain libffi as the general fallback

A staged implementation should compare:

**Prepared libffi path.**  
Retain broad dynamic-call coverage while improving descriptor reuse and bounded scratch-storage management where measurements justify it.

**Signature-indexed static stubs.**  
Provide compiled stubs for a finite set of common signatures. Each stub uses a correct platform ABI declaration and receives an appropriately typed target function pointer. Do not implement arbitrary calling conventions by casting every address to one universal C function type.

**Generated wrappers or a later baseline tier.**  
For statically known imports, an existing compilation path may produce a native wrapper. Runtime code generation is a separate deployment and security decision, with executable-memory, cache, toolchain, and amortization costs.

Specialized stubs can remove libffi-specific argument-pointer construction and dispatch for admitted signatures. They do not remove scheduler transitions, roots, reentry handling, or the target ABI.

The initial implementation should use bounded scratch storage. It need not reproduce the existing variable-length C stack arrays visible in `Interpreter.c:2812–2814`.

### 5.4 Preserve safe, unsafe, and interruptible semantics

Every specialized path must retain the appropriate behavior for:

- capability release and reacquisition;
- blocking and interruption;
- callbacks into Haskell;
- bound-thread requirements;
- exception delivery;
- object and stack movement;
- pinned/native storage ownership;
- `errno`, where applicable.

Unsafe calls are not universally interchangeable with safe calls simply because a faster stub exists. An unsafe callback that violates the supported runtime contract must not become an accidental supported path.

### 5.5 Separate Haskell tuple returns from C FFI returns

Two mechanisms must remain distinct:

1. **Haskell multi-value returns**, using GHC’s native calling convention at compiled-code boundaries.
2. **C ABI calls**, described by FFI signatures and platform ABI rules.

Replacing libffi does not eliminate Haskell tuple-return conversion. Flattening Haskell tuples does not solve C aggregate or variadic ABI handling.

For internal BCOv2 execution, a result descriptor and register-bank transfer replace native-register ordering, `call_info`, and helper tuple BCOs.

At the native boundary, an adapter still must:

- assign scalar and reference components to native registers and stack slots;
- establish collector-visible state;
- preserve continuation and update state;
- handle suspension and resumption;
- restore the result ordering expected by the receiver.

The current 62-spill-word limitation can disappear from BCOv2-to-BCOv2 calls. Removing it from mixed native calls requires a separately designed and tested bridge. It is not an automatic consequence of the new instruction set.

### 5.6 JVM-specific foreign execution

For JVM-GHC, foreign calls must use the selected platform profile and the project’s JDK FFM boundary. Native object-header arithmetic such as the current bytecode generator’s `SWIZZLE` handling cannot be copied into JVM object execution. [StgToByteCode.hs:1948–1981][g-stg-bc].

A pure JVM profile should reject unavailable native operations precisely. It should not silently execute them in a different host-native interpreter.

## 6. Zero-Copy BCO Bundles & Batched `iserv` Protocol for Template Haskell / Cross-Target GHCi

### 6.1 Existing batching and caching

The starting point already includes substantial batching:

| Operation | Existing behavior |
|---|---|
| `CreateBCOs` | One mutually recursive group per request |
| BCO serialization | Parallel chunks of at most 100 BCOs within that request |
| Top-level strings | Allocated in a batch per compiled-bytecode unit |
| Symbol lookup | Positive-result cache |
| Remote-reference release | Pending releases drained in a batch |
| Module finalizers | List-shaped request, executed in order |

Relevant sources include [Linker/Loader.hs:977, 985–991, 1008–1020, 1712–1717][g-loader]; [Runtime/Interpreter.hs:266–269, 554–563, 699–712][g-runtime-interpreter]; [GHCi/Message.hs:664–689][g-message].

More granular operations remain:

- residual `BCONPtrStr` and `BCONPtrFS` literals issue singleton `MallocStrings` requests;
- unresolved symbols can require individual lookups;
- `LookupClosure` does not use the symbol-address cache;
- constructor info tables are allocated individually;
- FFI signatures can be prepared individually during literal resolution.

[ByteCode/Linker.hs:92–100][g-linker]; [Runtime/Interpreter.hs:527–529][g-runtime-interpreter]; [Linker/Loader.hs:1028–1031][g-loader].

These are concrete batching seams. Their contribution to TH latency is not quantified here.

### 6.2 Current transport and serialization constraints

Ordinary remote calls write a message and decode its result. Handle-backed writes flush the stream. Top-level process access is serialized with a lock; delayed responses support nested interactions rather than arbitrary concurrent multiplexing. [GHCi/Message.hs:703–728][g-message]; `compiler/GHC/Runtime/Interpreter/Process.hs:44–67`.

The inspected message decoder begins with an opcode, rather than a general length-delimited envelope containing protocol version and correlation identifiers. [GHCi/Message.hs:566–584][g-message].

Current BCO serialization also carries machine-sized representation concerns. `ResolvedBCO` documents a historical cross-word-size defect and the element-wise serialization used to avoid treating a 64-bit producer’s word buffer as 32-bit words. BCO creation rejects mixed endianness. [GHCi/ResolvedBCO.hs:112–137][g-resolved]; [GHCi/CreateBCO.hs:52–57][g-create].

A new format must resolve these issues explicitly, not infer portability from byte-array storage.

### 6.3 Proposed protocol envelope

Before accepting executable content, peers negotiate:

```text
protocol major/minor
required capabilities
frontend source / TH schema profile
BCOv2 format version
target runtime and primop ABI
machine model and endianness
execution target and platform profile
session identifier and loader generation
resource limits
```

For JVM-GHC, negotiation additionally includes JSTG ABI where applicable, JVM version, RTS ABI, and the pure/native profile.

Each frame includes:

```text
frame length
message kind
request identifier
parent request identifier for callbacks
session/generation identity
bounded payload
```

The protocol must define unknown-message behavior, malformed-length handling, nesting limits, terminal outcomes, and compatibility rejection.

A matching GHC frontend remains necessary for pinned TH syntax and reification behavior. A versioned envelope does not make existing `Binary` instances for TH syntax release-independent. [GHCi/TH/Binary.hs:18–72][g-th-binary].

### 6.4 Symbolic installation bundles

Replace repeated compiler-driven pointer resolution with an operation conceptually like:

```text
InstallBundle
    code and descriptor sections
    recursive-group identities
    typed symbolic imports
    literal allocation requests
    FFI preparation requests
    constructor descriptions
    exports
    debug/profiling metadata
```

The worker can:

1. Validate bounds and compatibility.
2. Reserve identities for the recursive group.
3. Resolve symbolic imports.
4. Allocate runtime resources.
5. Connect group-local references.
6. Publish exports only after successful completion.

BCO creation currently uses `fixIO` over the group. Any replacement must preserve mutually recursive linking rather than split it into independently visible partial installs. [GHCi/CreateBCO.hs:43–49, 108–119][g-create].

Native symbol resolution must preserve existing lookup order. The current code searches the main/global symbol table before package DLLs specifically to avoid selecting a different boot-library CAF such as `stdout`. [ByteCode/Linker.hs:223–243][g-linker].

### 6.5 Define “zero-copy” narrowly

A flat, offset-based arena can avoid reconstructing deeply nested compiler-side records and can permit direct reads of immutable code and descriptor sections.

It cannot make every part of installation zero-copy:

- pipes or sockets still transfer bytes;
- non-native byte ordering may require decoding;
- runtime closures and root tables must be allocated;
- symbolic imports must be resolved;
- reference tables must participate in GC;
- JVM execution may require arrays or generated classes;
- mapped resources require explicit lifetime ownership.

The initial objective should be **bounded-copy installation with directly readable immutable sections**.

Shared-memory or mapped-file transport may be added after profiling identifies transfer or decoding as material. Such a transport requires immutable backing, safe ownership transfer, and protection against changes between validation and execution. A serializer brand or flat-buffer layout does not provide those guarantees by itself.

### 6.6 Resource ownership and unload

Existing native string allocation explicitly lacks lifetime tracking and retains the allocated memory. [GHCi/Run.hs:425–438][g-run].

A persistent worker should instead assign owners to:

- code and metadata arenas;
- literal storage;
- exported values;
- imported references;
- FFI descriptors and libraries;
- classloader generations;
- active and suspended executions.

However, an arena cannot be freed merely because an export handle was released. Live closures, callbacks, suspended frames, or escaped native addresses may still depend on it. Where escape cannot be tracked safely, worker-lifetime retention is preferable to premature reclamation.

Batching literal allocation must preserve requested allocation and alias identities. Deduplicating bytes is not automatically permission to merge observable addresses.

Handles should be opaque and qualified by session and generation. Worker restart invalidates old handles. Closure-reference caching must account for ownership because successful `LookupClosure` creates a stable reference that keeps its target alive. [GHCi/RemoteTypes.hs:83–109][g-remote]; `libraries/ghci/GHCi/ObjLink.hs:282–288`.

### 6.7 Preserve TH callback order

Most `Quasi` operations issue a callback and await a result. Some operations, including location and local Q-state access, are handled locally. Recovery uses ordered markers and subsequent error checks. [GHCi/TH.hs:165–223][g-th].

TH execution has semantic dependencies involving:

- generated names;
- declarations and reification;
- diagnostics and failure;
- recovery scopes;
- dependent files;
- finalizer registration;
- module-local Q state;
- arbitrary `runIO`.

The initial protocol must preserve this order. It should batch installation and resource preparation, not speculate across arbitrary Q operations.

Also, not every source-level message implies a payload-bearing response round trip. Unit-result messages and the recovery-marker handling require more careful accounting. `StartRecover` and `EndRecover` are handled as ordered markers without a frontend reply in the examined branches. `compiler/GHC/Tc/Gen/Splice.hs:1825–1840`.

### 6.8 Cancellation and failure

The existing interpreter communication code uses `uninterruptibleMask_` to avoid desynchronizing the stream during an asynchronous exception. [Runtime/Interpreter.hs:218–225][g-runtime-interpreter].

For a worker with explicit cancellation and heartbeat requirements, the protocol needs an independently serviced control path. Cancellation cannot depend on reading another request from the same stream while the worker is blocked executing the previous request.

Define:

- cooperative cancellation points;
- cancellation/completion races;
- bounded termination of an unresponsive worker;
- cleanup of unpublished installations;
- invalidation of outstanding handles;
- restart behavior;
- diagnostic preservation.

Installation can be transactional with respect to publication of new exports. Arbitrary TH `runIO`, native-library initialization, and completed frontend callbacks cannot generally be rolled back.

A failed or disconnected splice must not be replayed automatically.

## 7. Direct Alignment with `jvm-ghc` — JSTG / Dual-Lane `Fiber` Execution & Goal 0014

### 7.1 Existing contracts align with the proposal

JVM-GHC’s architecture places its stable boundary after unarisation and before Cmm. JSTG carries concrete representations, flattened tuple/sum layouts, calls, closure forms, source metadata, and runtime requirements without native heap offsets or Cmm registers. [JVM-GHC architecture plan:85–145][j-plan].

The JSTG design explicitly distinguishes lifted references, unlifted references, scalar widths, addresses, vectors, and zero-width values. Products and sums describe flattened slots after unarisation. [JSTG-V1-DESIGN.md:91–109][j-jstg].

The runtime’s `Fiber` already exposes:

```java
long[] w;
Object[] r;
```

It also maintains separate explicit-stack lanes and requires dead reference registers and slots to be null at semantic safe points. [Fiber.java:10–39][j-fiber].

This is a concrete alignment of execution concepts. It is not proof that an upstream BCOv2 artifact can run unchanged on the current JVM runtime.

### 7.2 Current BCO support is deliberately narrow

The inspected `Bco.java` admits exactly:

```text
PUSH_G 0
ENTER
```

with a specified instruction byte sequence, empty literals, one reference-table entry, zero arity, and a copied bitmap. It explicitly describes itself as a partial dialect and rechecks aliased inputs. [Bco.java:4–41, 43–64, 148–196][j-bco].

Its execution path selects the reference and returns the existing `Abi.ENTER` action through the runtime. [BcoOps.java:163–187][j-bco-ops].

This establishes a bounded compatibility slice. It does not establish a general GHC bytecode interpreter, full TH execution, or completed GHCi support.

### 7.3 Two execution strategies can share the semantic boundary

**Interpret BCOv2 on the JVM.**

A Java engine executes verified register instructions using explicit `Fiber` state and runtime services.

Potential benefits:

- low per-statement code-generation latency;
- fewer generated classes;
- direct correspondence between guest PC and source/debug metadata.

Potential costs:

- bytecode dispatch and decoding;
- additional register-window storage;
- less specialization by the host JIT.

**Compile the normalized representation to JVM classes.**

The current backend model emits code blocks that return explicit runtime actions.

Potential benefits:

- host JIT compilation of guest operations;
- reuse of established backend/runtime interfaces.

Potential costs:

- emission and verification latency;
- classloader and metaspace management;
- code-cache growth during incremental sessions.

Both should preserve the architecture’s rule that no unique live Haskell state remains solely in Java locals or Java frames at a semantic safe point. Host JVM GC may run independently using JVM maps. [JVM-GHC architecture plan:179–202, 323–347][j-plan].

Neither strategy should be selected on intuition alone.

### 7.4 Share semantics without forcing a format replacement

A practical sharing boundary includes:

- representation descriptors;
- logical versus physical arity;
- closure and environment schemas;
- explicit control-flow and result shapes;
- primop identities;
- source and breakpoint identities;
- validation rules;
- worker lifecycle semantics.

BCOv2 need not replace canonical JSTG documents.

The current JSTG contract permits a binary encoding only after profiling demonstrates need and requires preservation of the abstract model and canonical hashing relationship. [JSTG-V1-DESIGN.md:7–17][j-jstg].

BCOv2 can therefore be a derived executable format while JSTG remains the normalized compiler boundary.

### 7.5 Goal 0014 integration

Goal 0014 requires a versioned JVM worker, frontend-served Q operations, controlled loading, cancellation, isolation, and a qualified GHCi profile. Its acceptance includes at least 100 TH and 50 GHCi/incremental cases. [Goal 0014:13–27, 97–105][j-goal14].

BCOv2 contributes:

| Goal 0014 concern | BCOv2 contribution |
|---|---|
| Staged execution | Portable code or a shared normalized lowering input |
| Versioned protocol | Negotiated format, runtime, frontend, and target profiles |
| Reification | Ordered callbacks to matching GHC |
| Incremental loading | Generation-qualified imports, exports, and code ownership |
| Cancellation | Explicit safepoints and a separately serviced control path |
| Classloader lifecycle | Resource ownership independent of source-module names |
| Debugging | PC/source maps and logical-variable locations |
| Reproducibility | Deterministic canonical artifacts and explicit dependencies |

BCOv2 does not by itself implement typed splices, annotations, finalizers, dependent-file behavior, native-source staging, or process isolation.

### 7.6 Cross-target execution is not raw BCO portability

The inspected GHC interpreter abstraction already distinguishes native `iserv`, JavaScript, and Wasm environments. The interactive JavaScript path generates JavaScript rather than simply running native BCO bytes. [Runtime/Interpreter.hs:210–216][g-runtime-interpreter]; [Driver/Main.hs:2770–2795][g-main].

A common normalized representation can reduce duplicated semantic lowering. It does not make these targets share:

- object layout;
- pointer tagging;
- native addresses;
- FFI capabilities;
- scheduler implementations;
- executable-code loading.

Every compile-time execution request must identify the intended execution profile. Target-dependent code must not silently run in a different host profile.

Source, typechecker, and Core plugins continue to run in the matching GHC frontend under the project’s existing architecture. Backend normalization does not relocate those plugins.

## 8. Staged Migration Plan, Backwards Compatibility & Evaluation Benchmarks

### 8.1 Stage 0 — Instrument and establish the baseline

Add default-off instrumentation and commit it before implementing performance changes.

Measure these phases separately:

| Area | Measurements |
|---|---|
| Compiler preparation | CorePrep, CoreToStg, Unarise, bytecode preparation |
| Bytecode production | generation, assembly, descriptors, code and metadata bytes |
| Linking | symbol lookup, cache hits/misses, closure lookup, string allocation, FFI preparation |
| Transport | request counts, bytes, serialization, decoding, payload-bearing waits |
| Installation | validation, runtime allocation, recursive linking, publication |
| Execution | opcode counts, entry/application shapes, stack movement, allocation, GC, native transitions |
| TH | splice execution, callbacks by kind, frontend callback service time |
| Lifecycle | startup, cancellation, release, unload, retained memory and code |

Use existing interpreter counters where appropriate, but do not treat frequency as time.

For dispatch studies, inspect generated machine code and use supported hardware counters or sampling to distinguish dispatch, branch misses, instruction-cache behavior, memory traffic, and runtime-service costs.

Nested callbacks require exclusive/inclusive timing definitions so that worker wait time and frontend service time are not counted twice.

Record cold worker startup and controlled reuse separately.

### 8.2 Stage 1 — Specify and validate a small BCOv2 core

Implement:

- representation and arity descriptors;
- fixed-width encoding;
- assembler/disassembler;
- bounded structural verification;
- reference execution semantics.

The first runnable native slice should include:

- scalar operations;
- constructor creation and case analysis;
- a known call;
- a local join;
- a multi-value return;
- an explicit continuation;
- forced GC at each admitted safe boundary.

Do not initially combine this with musttail dispatch, a JIT, or a new transport.

A discriminating acceptance example should include a mixed scalar/reference result, a zero-width argument, and a live reference surviving a call and collection.

### 8.3 Stage 2 — Integrate full runtime semantics

Extend execution through:

- thunks and CAFs;
- PAPs and overapplication;
- exception and masking frames;
- suspension and resumption;
- stack growth and capture;
- profiling;
- debugger entry, stepping, and resumption.

For a native implementation using new BCO/frame kinds, audit and update all relevant consumers:

- generic apply and generated apply code;
- PAP and closure scanners;
- moving, compacting, and nonmoving collectors;
- stack walking and async unwinding;
- scheduler transitions;
- debugger capture;
- profiling and heap inspection.

Existing code explicitly dispatches on `BCO` and assumes `StgBCO` arity/layout. The new representation cannot be hidden behind those assumptions. Relevant sites include `rts/Apply.cmm:101–118`, `utils/genapply/Main.hs:962`, [Scav.c:371–373][g-scav], and `rts/sm/NonMovingMark.c:1120`.

An alternative implementation may preserve compatible native wrappers and translate the artifact into existing layouts. That reduces some integration changes but constrains the register-frame design. The implementation must choose and document one approach.

### 8.4 Stage 3 — Native boundaries and foreign calls

Implement explicit adapters for:

- BCOv2 to compiled native functions;
- compiled native functions to BCOv2 closures;
- scalar and multi-value returns in both directions;
- applicable BCOv1/BCOv2 crossings;
- safe, unsafe, and interruptible foreign calls.

Begin with prepared libffi descriptors. Add signature-indexed stubs only if baseline measurements justify them.

Exercise GC, stack movement, exceptions, and callback reentry at these boundaries.

### 8.5 Stage 4 — Installation bundles and worker lifecycle

Introduce the versioned envelope and bundle installation independently of the dispatch engine.

Preserve the old protocol through explicit compatibility selection. Do not silently send new opcodes to an older worker.

Qualify:

- mutually recursive groups;
- symbol search order and CAF identity;
- missing and duplicate exports;
- partial installation failure;
- stale handles;
- truncated and oversized frames;
- resource cleanup;
- callback ordering;
- cancellation at each installation phase;
- worker death and restart.

### 8.6 Stage 5 — Optional execution optimizations

Evaluate one change at a time:

1. Switch versus computed goto versus guaranteed-tail-call dispatch.
2. Register allocation and window-transfer strategies.
3. Selected superinstructions.
4. Guarded call-site specialization.
5. Foreign-call stub coverage.
6. A baseline compiler or JVM class-generation tier, if warranted.

Each experiment uses the same semantic workloads and attributes changes to the relevant phase.

If measurement contradicts the proposed mechanism, reject or revise the optimization explicitly. Do not preserve a preferred design by changing the benchmark population after observing results.

### 8.7 Backwards compatibility

BCOv1 remains supported during migration.

The compatibility contract includes:

- existing GHCi user behavior;
- existing `newBCO#`/`BCO#` construction and aliasing behavior;
- native and interpreted code interoperability;
- debugger-visible variables and stepping;
- profiling and stack-observation behavior;
- remote-reference lifetimes;
- supported target profiles.

A versioned constructor or loader API should distinguish BCOv2. New bytes must never be interpreted as a legacy `Word16` stream accidentally.

Canonical artifacts, runtime layouts, and transport protocols have separate versions. Supporting one BCOv2 format version does not imply support for every primop, FFI profile, or frontend TH schema.

Retiring BCOv1 is a later decision requiring coverage of the currently supported configurations or an explicit upstream compatibility decision. The initial 64-bit prototype is not grounds to remove 32-bit or other existing support.

### 8.8 Debugging and provenance are first-class migration work

Current breakpoint metadata distinguishes source identities from individual code-generation occurrences. It also records variable locations and result types. [ByteCode/Breakpoints.hs:52–97, 165–183][g-breakpoints].

The current generator accounts for AP_STACK offsets and creates synthetic breakpoints at continuation entry, including step-out behavior before alternative selection. [StgToByteCode.hs:394–432, 1333–1437][g-stg-bc].

BCOv2 must provide:

- stable source breakpoint identities;
- occurrence identities after duplication or inlining;
- PC-to-source mappings;
- logical-variable locations, including flattened components;
- explicit unavailable/optimized-out states;
- resumable continuation snapshots;
- mappings through fusion or specialization.

Native IPE generation is a different mechanism. It operates through the Cmm/native path and native provenance structures; it cannot simply replace bytecode source maps. [Driver/Main.hs:2325–2341][g-main]; [Driver/GenerateCgIPEStub.hs:43–65, 194–252][g-ipe].

### 8.9 Correctness benchmark matrix

| Area | Required cases |
|---|---|
| Representation | zero-width arguments, narrow integers, float/double bits, mixed lifted/unlifted references |
| Unboxed values | nested products, sum tags and overlapping payloads, mixed reference/scalar results |
| Application | exact, under-, and overapplication; zero-payload arguments; PAPs across execution modes |
| Laziness | CAF sharing, update ownership, recursive thunks, black holes, exceptions during evaluation |
| Control flow | local joins, tail recursion, nested continuations, window overlap, stack underflow |
| GC | forced collection at admitted boundaries, compacting/nonmoving paths, dead-reference clearing |
| Concurrency | masking, `throwTo`, blocking, capability migration, relevant ordering litmus tests |
| Debugger | breakpoints, step-in/out, nested cases, captured variables, resume after collection |
| FFI | static/dynamic targets, mixed signatures, safe/unsafe/interruptible calls, callbacks, `errno` |
| Linking | recursive modules, CAF identity, symbol ordering, unload/reload, stale references |
| TH | typed/untyped splices, reification, recovery, finalizers, annotations, dependent files, quasiquotes |
| Protocol | malformed frames, incompatible profiles, cancellation races, crashes, bounded cleanup |

Use native GHC execution as an independent oracle where applicable. Preserve original failing cases, flags, outputs, runtime settings, and seeds.

For larger tuple returns, distinguish:

- BCOv2-only execution;
- mixed native execution;
- existing BCOv1 refusal behavior.

Passing one category does not qualify the others.

### 8.10 Performance benchmark matrix

Measure both kernels and real user paths.

| Workload | Question answered |
|---|---|
| Nonallocating scalar loops | Dispatch/decode and poll overhead |
| Constructor traversal | Loads, cases, entry, and representation traffic |
| Closure-heavy higher-order code | Environment access, PAPs, generic application |
| Lazy allocation-heavy code | Allocation, update frames, and GC interaction |
| Mixed tuple/sum returns | Internal result transfer versus native adapters |
| Short repeated foreign calls | Marshalling and call-dispatch overhead |
| Long foreign calls | Transition cost and cancellation without overstating dispatch relevance |
| Many small GHCi statements | Fixed compilation, installation, and protocol costs |
| Large recursive bytecode groups | Serialization, validation, linking, and allocation |
| TH-heavy packages | End-to-end compile time and callback behavior |
| Long incremental sessions | Retention, unload, code growth, and classloader lifecycle |

Report:

- end-to-end wall time;
- phase wall and CPU time;
- allocation and peak residency;
- artifact, descriptor, and debug-map sizes;
- instruction count and operand-movement counts;
- native/interpreter transition counts;
- request and byte counts;
- latency distributions;
- retained memory after unload;
- cancellation and cleanup latency.

For JVM claims, benchmark both **OpenJDK HotSpot C2/Temurin and GraalVM**. Separate startup, warmup, and settled execution. Do not compare a warming candidate with a settled baseline.

Pin compiler versions, optimization flags, PGO/LTO settings, platform, libraries, runtime flags, and workload inputs. Alternate candidate and baseline runs where appropriate and report uncertainty rather than only a best run.

### 8.11 Decision criteria

Before each experiment, record the target cost, workload population, resource limits, and acceptance thresholds.

A change should become the default only when:

1. Its semantic and lifecycle checks pass.
2. The relevant end-to-end workload improves or meets a separately accepted architectural objective.
3. Regressions in startup, memory, code size, debugging, and supported configurations are understood.
4. Measurements support the claimed mechanism.
5. A maintained fallback remains available where required.

For a phase occupying fraction \(p\) of total time, speeding that phase up by factor \(s\) yields an idealized overall speedup of:

\[
S = \frac{1}{(1-p) + p/s}
\]

The value of \(p\) must come from measurement. A large interpreter-loop improvement may have little effect on a TH workload dominated by frontend work, callbacks, or loading.

### 8.12 Proposed adoption boundary

The initial proposal should approve:

- instrumentation;
- a versioned normalized execution contract;
- a verified BCOv2 prototype;
- explicit native-boundary design;
- a separately versioned worker/bundle experiment.

It should leave default dispatch selection, FFI specialization coverage, binary transport choices, and BCOv1 retirement contingent on their own evidence.

No production-readiness, compatibility-completion, Goal 0014 completion, or performance-improvement claim follows from this document.

## Source Reference Index

The source review used file discovery, `rg -n` searches, numbered source reads with `nl -ba`, and read-only Git revision/status inspection. Existing repository changes were not modified. No builds, runtime tests, benchmarks, or commits were performed.

The existing `lode/2026-10-16-hello-jar-size-and-startup.md` was inspected for local conventions. Its JVM packaging measurements are unrelated to native BCO dispatch and are not reused as evidence for this proposal.

[g-main]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/Main.hs
[g-stg-config]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/Config/Stg/Pipeline.hs
[g-stg-pipeline]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Stg/Pipeline.hs
[g-unarise]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Stg/Unarise.hs
[g-bcprep]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Stg/BcPrep.hs
[g-stg-bc]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/StgToByteCode.hs
[g-types]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/ByteCode/Types.hs
[g-asm]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/ByteCode/Asm.hs
[g-linker]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/ByteCode/Linker.hs
[g-breakpoints]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/ByteCode/Breakpoints.hs
[g-ipe]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/GenerateCgIPEStub.hs
[g-interpreter]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/rts/Interpreter.c
[g-closures]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/rts/include/rts/storage/Closures.h
[g-misc]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/rts/StgMiscClosures.cmm
[g-scav]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/rts/sm/Scav.c
[g-runtime-interpreter]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Runtime/Interpreter.hs
[g-loader]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Linker/Loader.hs
[g-message]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/Message.hs
[g-resolved]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/ResolvedBCO.hs
[g-create]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/CreateBCO.hs
[g-ffi]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/FFI.hsc
[g-run]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/Run.hs
[g-remote]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/RemoteTypes.hs
[g-th]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/TH.hs
[g-th-binary]: /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghci/GHCi/TH/Binary.hs
[j-plan]: /Users/angerman/Projects/zw3rk/jvm-ghc/docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md
[j-jstg]: /Users/angerman/Projects/zw3rk/jvm-ghc/docs/architecture/JSTG-V1-DESIGN.md
[j-fiber]: /Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Fiber.java
[j-bco]: /Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Bco.java
[j-bco-ops]: /Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/BcoOps.java
[j-goal14]: /Users/angerman/Projects/zw3rk/jvm-ghc/goals/0014-template-haskell-interpreter-ghci.md