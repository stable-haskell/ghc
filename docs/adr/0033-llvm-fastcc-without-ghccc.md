<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0033 — Stock LLVM `fastcc` + Post-STG SSA Calling Convention vs. Upstream `ghccc` (`cc 10`)

- **Status:** Accepted
- **Date:** 2026-11-24
- **Extends:** [`docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md`](../architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md), [`0029-amend-0026-v1-5-tailcall.md`](0029-amend-0026-v1-5-tailcall.md)
- **Preserves:** `INV-COMP-001` (post-`unarise` normalized `JSTG`/`MSTG` handoff before `Cmm`), `INV-STACK-001..005` (C/host stack never load-bearing for Haskell correctness; explicit Haskell stack at semantic safe points; bounded direct-call accelerators), `INV-RTS-001..002` (RTS-owned fibers, capabilities, async exception delivery)

## Context

Upstream GHC's `-fllvm` backend (`GHC.CmmToLlvm`) requires a GHC-specific custom calling convention inside LLVM itself — **`ghccc` (`cc 10`)** — paired with Tables-Next-To-Code (`TNTC`) function prefix data and per-architecture `llvm-targets` tables.

Whenever GHC targets a new or less mainstream architecture under `-fllvm` (for example IBM z/Architecture `s390x-ibm-linux-gnu` in [GHC MR `!14867`](https://gitlab.haskell.org/ghc/ghc/-/merge_requests/14867), `riscv64`, or `loongarch64`), both LLVM (`*CallingConv.td` / `*ISelLowering.cpp`) and GHC must implement, ship, and version-lock custom `ghccc` register assignments before `-fllvm` can generate working code.

By contrast, our pure-Haskell post-STG bitcode backend ([`MstgToLlvmBitcode.hs`](../../native-hs/llvm-bitcode/MstgToLlvmBitcode.hs) + [`LlvmBitcodeWriter.hs`](../../native-hs/llvm-bitcode/LlvmBitcodeWriter.hs)) lowers `MSTG` **before `Cmm`** (`INV-COMP-001`) using **stock LLVM `fastcc`**, opaque `ptr` SSA values, intra-function SSA `phi` tail loops, and Post-`TNTC` GOT-indexed info tables (`__ghc_entry_got[infoId]` + `.rodata` `__ghc_info_table[infoId]`), with **zero `ghccc` (`cc 10`) functions**.

This ADR records *why* upstream `-fllvm` needed `ghccc`, *why* `MSTG -> .bc` does not, the **four real engineering drawbacks** of giving up `ghccc`, and the exact invariants by which we mitigate every one of them without custom LLVM patches.

---

## Why Upstream `-fllvm` Needed `ghccc` (`cc 10`)

Upstream GHC lowers `STG -> Cmm -> LLVM`. By the time code reaches `Cmm`, structured control flow and function returns have already been destroyed:

1. **Universal CPS Shattering:** Every `case` expression with a non-trivial scrutinee pushes a return-continuation info pointer onto the explicit STG `Sp` stack and splits the function into two separate top-level `CmmProc`s. Returning a value is **never** an LLVM `ret` — it is an indirect tail jump `jump Sp[0](BaseReg, Sp, Hp, R1..R6, F1..F4, D1..D2, SpLim)`.
2. **10–18 Live Virtual Registers Across Every Basic-Block Edge:** Because `BaseReg`, `Sp`, `Hp`, `SpLim`, and `R1..R6` are threaded as explicit parameters between tiny shattered continuation procs on almost every basic block, any calling convention that passes only 5–8 GPRs (spilling the rest to the C stack) or saves/restores callee-saved registers in prologues/epilogues pays catastrophic spill traffic.
3. **Mandatory Universal Tail-Call Elimination:** Because *returns* are compiled as indirect tail calls in `Cmm`, failing to tail-call-optimize a single `Cmm` jump overflows the C stack immediately. Standard C and stock `fastcc` ABIs have callee-saved registers and caller/callee stack-cleanup rules that prevent arbitrary signature-changing indirect tail jumps without `-tailcallopt` or `ghccc`'s "all registers caller-saved" contract.

In short: **`ghccc` exists only because `Cmm` already committed to software-managed CPS continuations and globally pinned STG virtual registers before LLVM ever sees the program.**

---

## Decision

**`MSTG -> LLVM .bc` uses stock LLVM `fastcc` (and standard `ccc` at RTS/C FFI boundaries) with Post-`TNTC` GOT dispatch, never `ghccc` (`cc 10`).**

Lowering from `MSTG` *above* `Cmm` eliminates all three preconditions that forced `ghccc` to exist:

1. **Self-Tail Recursion Lowers to SSA `phi` Loops, Not Calls:**
   Over 90% of hot STG tail calls (`go i acc`, folds, binary searches, scanners, state machines) become intra-function LLVM basic-block backedges with header `phi` nodes (`MstgToLlvmBitcode.hs`). There is zero call instruction, zero ABI boundary, and LLVM's `LoopVectorize`, `LICM`, `SCEV`, and `IndVarSimplify` see natural loops directly.
2. **`case` Evaluation Uses Hardware `call fastcc` / `ret` + Callee-Saved Registers:**
   A `case f x of ...` stays inside a single LLVM SSA function. Across the `call fastcc`, LLVM's register allocator naturally keeps live caller values in architectural callee-saved registers (`%rbx`/`%r12..%r15` on `x86_64`, `x19..x28` on `aarch64`, `%r6..%r13` on `s390x`), and returns execute CPU `ret` instructions predicted at >99% accuracy by the hardware Return Stack Buffer (RSB), rather than indirect `jmp *(%rbp)` jumps that thrash branch-target buffers.
3. **First-Class Multi-Slot SSA Returns & Interprocedural Optimization:**
   Unarised workers return multi-field structs (`{ i64, i64, double }`, `{ i64, ptr }`) in registers via `fastcc`, with zero `ptrtoint`/`inttoptr` casts. Stock LLVM passes (`inline`, `sroa`, `ipsccp`, `argpromotion`, ThinLTO) optimize across Haskell function boundaries identically to Rust or C++.
4. **Immediate Portability Across Every Stock LLVM Target (Including `s390x`):**
   Because every upstream LLVM backend implements `ccc` and `fastcc` as Tier-1 tablegen conventions, `MSTG -> .bc` targets `x86_64`, `aarch64`, `armv7a`, `riscv64`, `ppc64le`, and IBM z/Linux `s390x` (`s390x-ibm-linux-gnu`) using stock `clang`/`llc` without waiting on GHC/LLVM `ghccc` patches such as MR `!14867`.

---

## Honest Drawbacks of Not Using `ghccc` — and Required Mitigations

Dropping `ghccc` is **not** a free lunch. Naive `fastcc` compilation of arbitrary Haskell has four genuine failure/overhead modes compared to `ghccc`. Every `MSTG -> .bc` tier must implement the corresponding mitigation below:

### 1. Mutual & Higher-Order Cross-Function Tail Calls (`INV-STACK-001`, `INV-STACK-004`, `INV-STACK-005`)

- **Drawback:** Intra-function `phi` loops only handle *self*-tail recursion. Mutual tail recursion (`even n -> odd (n - 1)`), state-machine function tables, and unknown tail applications (`apply1 f x` in tail position) cross LLVM function boundaries. In stock LLVM, `tail call fastcc` is *advisory* and may degrade to a stack-growing `call` + `ret` whenever caller and callee stack-parameter footprints differ — which would turn `O(1)`-space Haskell tail recursion into native C-stack overflow (`SIGSEGV`), violating `INV-STACK-001` and `INV-STACK-005`.
- **Mitigation (Three-Tier Tail Protocol, mirroring ADR 0029 on JVM):**
  1. **Intra-module known mutual tail SCCs (`Contify` / State-Switch Merger in `Mstg.Opt`):** Merge mutually tail-recursive functions within an SCC into a single `fastcc` SSA function with a tag-dispatched loop header (`phi` over unioned parameters), turning mutual tail calls into zero-cost branches.
  2. **Uniform-signature dynamic entry (`musttail`):** Indirect closure/continuation entry functions that share the canonical uniform entry signature `(ptr %cap, ptr %closure) -> ...` use LLVM's **`musttail`** marker where ABI-compatible, guaranteeing zero C-stack growth verified by LLVM's IR verifier.
  3. **Bounded direct-call fuel + RTS trampoline bounce (`INV-STACK-004`):** General cross-signature `fastcc` calls carry a bounded depth budget on `Capability` (`cap->directDepth`, e.g. `64`). When `directDepth` reaches zero (or on suspension/async interrupt), the callee records a lightweight `Bounce` continuation on the explicit Haskell `Fiber` stack and returns cleanly to the top-level RTS scheduler loop (`O(1)` C stack).

### 2. Unpinned Runtime State (`Capability *`, Nursery `Hp` / `HpLim`)

- **Drawback:** Under `ghccc`, `BaseReg` (`Capability *`), `Hp`, and `HpLim` occupy permanently stolen hardware registers across the entire program — a bump allocation is two instructions (`add Hp, N; cmp Hp, HpLim`) with zero loads or stores of `Hp`. Under stock `fastcc`, no register is globally stolen across compilation units; fetching `Capability *` from TLS (`__thread`) or reloading/storing `cap->hp` around every tiny allocation would add measurable memory traffic.
- **Mitigation:**
  1. **Explicit `ptr noalias nonnull align 8 %cap` Leading Parameter:** Every runtime-aware `fastcc` worker passes `%cap` as parameter 0 (`%rdi` on `x86_64`, `x0` on `aarch64`, `%r2` on `s390x`), eliminating TLS lookups completely. Pure arithmetic workers (`$pure` / `$unboxed` with zero allocation or safepoints) omit `%cap` altogether so all argument registers stay free for user values.
  2. **Basic-Block / Path `HeapCheckCoalesce` + SSA `Hp` Caching:** Within any function (after LLVM inlining!), `Mstg.Opt` coalesces nursery allocations per path into a single `hp + totalBytes <= hpLim` check, keeping `hp` in an SSA register across all intermediate constructor stores and writing `cap->hp` back once before non-inlined calls or returns.

### 3. Precise Moving-GC Root Discovery & Asynchronous Unwind (`throwTo` / `catch#`) Across Native `fastcc` Frames (`INV-STACK-002`, `INV-STACK-003`)

- **Drawback:** Under `Cmm` + `ghccc`, the native C stack holds *zero* Haskell frames — every live pointer across a call was already pushed onto the explicit STG `Sp` stack with a static bitmap info table, making moving GC and `raiseAsync` stack-stripping trivial. Under `fastcc`, if a function holds live `Closure *` values in native callee-saved registers or LLVM stack spill slots across a call that triggers moving GC or `throwTo`, an RTS scanner that only walks `Fiber->sp` would miss or corrupt native stack roots.
- **Mitigation (`INV-STACK-002`, `INV-STACK-003`):**
  1. **Unboxed `$pure` / `$unboxed` Direct Workers Hold Zero Heap Roots Across Safe Points:** Scalar/off-heap workers contain no movable `Closure *` roots and require zero stackmaps.
  2. **Explicit Haskell Stack Spill at Semantic Safe Points (`INV-STACK-003`):** Whenever a function crosses a semantic safe point (allocation slow path, thunk force that may suspend/GC, `catch#`/`mask#` scope, or preemptible backedge) with live `Closure *` values, live heap pointers are materialized in an explicit Haskell `Fiber` stack frame (`Sp`) before the safe point and reloaded from the frame on resume — never left uniquely in unrecorded LLVM stack slots (`INV-STACK-003`). *(Future optional fast path: LLVM `gc "statepoint-example"` `addrspace(1)` stackmaps may be evaluated via ADR benchmark A/B only if explicit safe-point frame materialization ever shows up on allocation-heavy profiles.)*

### 4. High-Arity Workers on Register-Constrained C/`fastcc` ABIs (Notably `s390x` 5 GPR Args)

- **Drawback:** GHC's worker/wrapper pass (`$wfoo`) routinely unboxes tuples/records into workers with 8–14 scalar parameters. `ghccc` steals callee-saved registers to pass up to 10 GPR + 6 FP arguments in registers, whereas stock C/`fastcc` passes **8** GPRs on `aarch64`, **6** GPRs on `x86_64`, and only **5** GPRs (`%r2..%r6`) + **4** FPRs (`%f0, %f2, %f4, %f6`) on `s390x` (spilling parameter 6+ into `s390x`'s 160-byte + arg-overflow stack frame).
- **Mitigation:**
  1. **Intra-module & ThinLTO Inlining:** Internal `fastcc` helpers inline into their callers under `opt -O2` / `-flto=thin`, erasing the parameter-passing ABI completely.
  2. **Target-Aware Arity Cap / `Capability` Scratch Spill for Non-Inlined High-Arity Workers:** When a non-inlined recursive or cross-module worker exceeds the target's `fastcc` register budget (e.g. `> 5` GPRs on `s390x` once `%cap` occupies `%r2`), `Mstg.Opt` / `MstgToLlvmBitcode` caps unarised expansion or packs cold overflow scalars into `%cap->argBuf` / a stack-allocated struct pointer rather than churning C-stack overflow slots on every call.

---

## Target Endianness & `s390x` Bitcode Implications

Avoiding `ghccc` means `s390x-ibm-linux-gnu` requires **no** LLVM calling-convention patches (`!14867` is unnecessary for `.bc`), and [`LlvmBitcodeDriver.hs`](../../native-hs/llvm-bitcode/LlvmBitcodeDriver.hs) already queries `clang --target=<triple> -S -emit-llvm` for the authoritative `target datalayout` (`E-m:e-i1:8:16-i8:8:16-i64:64-f128:64-v128:64-a:8:16-n32:64` on z/Linux). However, `s390x` is **big-endian (`ELFDATA2MSB`, `E-...`)**, so bitcode portability additionally requires:

1. No hardcoded little-endian (`e-m:o-...`) fallback datalayout when targeting non-host triples (`--target=s390x-ibm-linux-gnu` must resolve an `E-m:e-...` layout fail-closed).
2. Explicit endianness separation in `ByteArray#` / `Addr#` multi-byte unaligned/word intrinsics (`indexWord64Array#` host-endian vs `byteSwap64#` explicit-endian, never assuming byte 0 is LSB when comparing packed ASCII prefixes by `i64` load).
3. Verifying `BitcodeWriter` / `BitcodeReader` bitstream serialization (LLVM bitcode containers themselves are specification-defined little-endian bitstreams regardless of target endianness, while constant byte arrays inside the IR carry target memory order).

## Consequences

- **Zero fork/patch dependency on LLVM or upstream GHC `-fllvm`:** Stock `clang` / `opt` / `llc` (LLVM 16–21+) compiles `.bc` on every supported CPU architecture immediately.
- **Superior scalar, loop, and call/return codegen:** Hardware RSB `call`/`ret`, callee-saved registers across `case` calls, and native SSA `phi` loops remain intact.
- **Explicit stack & GC discipline required:** Cross-function mutual tail calls, `%cap`/`hp` threading, and safe-point root materialization follow the four rules above rather than relying on `Cmm`'s universal CPS + `ghccc` register pinning.
