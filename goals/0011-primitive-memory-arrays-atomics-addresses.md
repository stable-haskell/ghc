# Goal 0011 — Implement Primitive Memory, Arrays, Atomics, Addresses, and Stable Handles

- **Status:** active
- **Mode:** RTS/primop implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0010; Goal 0024 (primop ABI / memory families)
- **Phase:** Phase D — memory substrate
- **Created:** 2026-08-20

## Context

Modern GHC code relies on primitive arrays, mutable cells, byte arrays, atomics, stable pointers/names, pinned storage, addresses, and precise RuntimeRep mappings. These must have explicit JMM and lifetime contracts before broad primop/base support.

Edge revision (2026-10-01; verdict GOAL-0027-e1011a3e, G-2/G-5;
reviewed alongside Goal 0027, not folded into it): the non-goal
pointer for HRP-core/weak-firing re-homes from 0012 to 0027, and new
RTS classes with reference fields land with trace descriptors per the
governor-frozen schema (or the build fails). Rationale: 0011 runs
concurrently with the 0027 freeze, so the moving baseline needs a
landing rule; no 0011 scope is removed.

GR-6/GR-11 update (2026-10-01; verdict GOAL0027-REVISIONS-87c56cbb,
pre-result): the landing rule applies from the 0027 GR revision's
integration, not from the schema freeze. A class landing before the
schema freezes is classified by the governor at 0027's step-1 freeze;
the acceptance criterion below is vacuous until the schema freezes.
This is a strengthening (earlier start), not a weakening: no 0011
scope is removed.

## Objective

Implement object/primitive arrays, MutVar-like cells, byte arrays and views, freeze/shrink semantics, atomic operations, pinned/native storage, native and pure address profiles, stable pointers, provisional stable names, and a generated memory-order/lifetime table.

## Hypotheses or required outcomes

- Array/MutableArray/SmallArray/ByteArray wrappers and identity rules.
- Primitive/endian/aligned/unaligned access and atomics.
- Unsafe freeze and in-place logical shrink behavior.
- Pinned/native segment storage and one-way storage migration on address exposure where selected.
- Native `Addr#` and pure abstract address profile separation.
- Stable pointer table and stable-name identity table prepared for HRP integration.
- Field/operation memory-order and lifetime matrix.

## Pre-execution reconciliation gate

- Read current AGENTS, this goal, relevant contracts/source and existing evidence.
  Check the concrete data/interface prerequisites of the selected slice; whole
  prerequisite-goal completion is required for final claims where specified,
  not for independent preparation or implementation that does not consume it.
- Reconcile current owners and changed paths. Preserve pins, independent expected
  results and acceptance meaning. Keep a short existing status note.
- Use the focused check needed for the change. Reuse applicable results and run
  broader relevant checks once on an assembled batch. `make ready` and release
  matrices belong to explicit qualification, not routine BUILD preflight.
- No commit-count review clock, approval packet, compulsory clean-master reset
  or ritual doctor/resources/check suite. Use environment/resource checks when
  there is an actual uncertainty. Preserve user changes and hard resource limits.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No final Weak#/HRP-core/finalizer-firing/MVar-deadlock semantics; Goal 0027. No stable-name cleanup/compact/CAF-SRT/STM-deadlock verdict; Goal 0012.
- No broad primop completeness; Goal 0013.
- No vector optimization.
- No silent machine-address emulation in the native profile.

## Protected surfaces

- Machine/profile definitions.
- Memory-order table and native ABI oracle.
- No Unsafe/JNI/private API without ADR.
- Stable-name equality guarantees cannot be claimed before Goal 0012 lifecycle integration.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Primitive/object array and mutable-cell runtime implementation.
- [ ] Byte-array storage wrapper with logical length/capacity/freeze/pin/native state.
- [ ] VarHandle-based access/atomic operation layer and JMM litmus suite.
- [ ] Pinned/native segment allocator/owner scopes and address conversion API.
- [ ] Pure-profile abstract address implementation/diagnostics.
- [ ] Stable pointer/name tables with explicit root/administrative classifications.
- [ ] Trace descriptors for every new RTS class with a reference field, per the governor-frozen schema (landing rule applies from the 0027 GR revision's integration: descriptor ships with the class or the build fails; pre-schema-freeze interim classes are classified by the governor at 0027's step-1 freeze).
- [ ] ABI/endian/alignment/aliasing/lifetime differential and negative corpus.
- [ ] Machine-readable operation memory-order/lifetime inventory.

## Implementation sequence

1. Generate/freeze required primitive memory operation inventory from pinned GHC.
2. Implement object/primitive arrays and identity/freeze/shrink semantics.
3. Implement typed byte-array views and endian/alignment behavior.
4. Implement atomics with initially conservative documented VarHandle modes; add litmus/stress.
5. Implement native segment/pinning/storage migration and alias preservation.
6. Implement profile-specific addresses and fail-closed cross-profile operations.
7. Implement stable pointer/name skeletons and root classifications.
8. Run native ABI/JMM/lifetime review and preserve all regressions.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: arrays/byte arrays/freeze/shrink/access.
- Writer B: atomics/native segments/addresses/stable handles after interfaces freeze.
- Reviewer/oracle: read-only JMM, aliasing, endian, native lifetime, and profile audit.
- Governor owns operation inventory and memory-order/lifetime contracts.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Array/byte-array identity, clone/copy/freeze/shrink behavior matches the selected cases and never relies on changing Java array length.
- [ ] All supported aligned/unaligned/endian accesses and bounds failures have positive/negative tests.
- [ ] Atomic operations pass operation-specific functional and JMM stress/litmus tests.
- [ ] Pinned/native addresses remain valid for their declared owner scope; aliases observe storage migration consistently.
- [ ] Use-after-close, wrong-profile, misalignment, overflow, and invalid conversion fail safely and deterministically.
- [ ] Stable pointers maintain strong registered roots and reject stale/freed handles.
- [ ] Stable names satisfy same-object equality tests and defer semantic-death cleanup to Goal 0012 explicitly.
- [ ] Every mutable operation has a documented VarHandle mode/happens-before rationale and test ID.
- [ ] Every new RTS class with a reference field landed after the 0027 GR revision's integration ships its trace descriptor once the schema is frozen; a missing descriptor fails the build (vacuous until the schema freeze; interim classes are classified by the governor at 0027's step-1 freeze — GR-6/GR-11).
- [ ] No unresolved critical/high JMM, aliasing, native lifetime, stable-handle, or profile finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Array/bytearray positive/negative/differential matrix.
- [ ] Freeze/shrink/alias identity.
- [ ] Endian/alignment/bounds.
- [ ] Atomic functional + jcstress/litmus.
- [ ] Pinned migration/address lifetime negatives.
- [ ] Stable pointer/name lifecycle skeleton.
- [ ] Cross-profile rejection.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Required operation cannot be expressed without private unsafe JVM APIs.
- Storage migration breaks alias/identity semantics.
- Memory ordering remains unprovable after review.
- Native address lifetime cannot be tied to explicit owners.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze memory operation/profile inventory.
2. Add arrays/mutable cells.
3. Add byte arrays/views/freeze/shrink.
4. Add atomics/memory-order tests.
5. Add native segments/pinning/migration.
6. Add addresses/stable handles.
7. Review fixes and completion.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial active-goal commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Interfaces and protected paths reconciled:** pending
- **Delegated runs, branches, budgets, and integration verdicts:** pending
- **Independent reviewer and findings:** pending
- **Exact commands and results:** pending
- **Positive/negative/regression/differential/stress tests:** pending
- **Oracle/profile/source/artifact hashes:** pending
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security/licensing decisions:** pending
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** pending
- **Detached clean-checkout result:** pending
- **Next permitted goal or remediation:** pending

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). IDs owned here, all
`reported`, current checks pending: D-008 (aligned pin),
D-011 (addr wrap), D-016 (pinned copy overlap, latent),
D-020 (pinned grow, latent), D-025 (frozen pin snapshot),
D-035 (array-index bypass, with 0024). No product change; no new
acceptance requirements.

### D-011 status: effective-offset candidate held; plusAddr contract disputed (2026-10-21)

The bounded candidate `d5ef8866d` (tree `6150a0c8`) adds checked
effective-offset arithmetic to STATIC `readCharOff` and NATIVE
`readInt8Off`/`writeInt8Off`, with `AddrEffectiveOffsetCheck`. It is
SOURCE-only and UNRUN, and is HELD, NOT ADOPTED: it also refuses
modulo-restored final addresses, whose validity depends on the selected
profile contract. It does not decide chained `plusAddr#`, wordBits,
MANAGED/PURE behavior, or carrier/FFI/CAS semantics.

Pinned matching GHC source (revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`,
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`) describes
`Addr#` as a machine address (`compiler/GHC/Builtin/primops.txt.pp:
2386-2399`); `plusAddr#` lowers to word-width `MO_Add`
(`compiler/GHC/StgToCmm/Prim.hs:1218`,
`compiler/GHC/Cmm/MachOp.hs:256`) and is catalogued `NoEffect`,
`can_fail=false`. The only relevant address-add constant-folding rule
found is right-zero identity (`compiler/GHC/Core/Opt/ConstantFold.hs:
855`). These source facts make modulo restoration plausible, but do
not by themselves establish the selected native profile's compatibility
contract or runtime result. The Goal 0011 AC overflow wording does not
settle that distinction.

A maintained discriminator was prepared in
`conformance/addr/AddrWordWrapRestore/Main.hs`
(commit `44aeb01dd2d31a4fce4797318cf1a997cf52d0cb`): with a valid
literal pointer and no intermediate dereference, it compares two
`minBound` `plusAddr#` steps followed by a valid final read against
`indexCharOffAddr# (plusAddr# p minBound) minBound`, alongside ordinary
in-span controls. It is not registered and has not been compiled or
run; native O0/O1 and JVM comparisons remain UNRUN. D-011 stays OPEN.
No acceptance criterion, ADR, oracle, or manifest is changed.

### D-011 native observations and current Int8 discrepancy (2026-10-31)

The original `AddrWordWrapRestore` source now ran freshly with the pinned
GHC at both `-O0` and `-O1`: stdout `(1,65,65,65,66,65)\n`, empty stderr,
exit0. A separate maintained `AddrWordWrapLoads/Main.hs` compares character
and Int8 reads through the same restored effective address. Both native
builds print `(65,65)\n`, empty stderr, exit0. No intermediate displaced
address is dereferenced. Thus the report's blanket premise that every
modulo-restored final address is invalid does not match this native profile.

A bound current RTS component returns character65 but refuses the equivalent
Int8 read with `static addr+offset overflow`. The two existing
`StaticRead8Check` negative-add-overflow assertions explicitly require that
refusal. They remain unchanged: a candidate fix and any proposed expectation
delta must distinguish selected native semantics from an intentional target
restriction before integration. Do not apply the held blanket `addExact`
candidate or weaken unrelated range, lifetime, profile or alignment controls.
This is native-reference/component evidence, not installed Haskell/JVM
qualification or D-011 closure. Exact source/tool/artifact/output bindings:
`.build/deliverables/runtime-addr-wrap-native-20261031/accepted-bindings.json`.

### D-008 source repair and qualification queue (2026-10-21)

The [single defect ledger](../DEFECTS.md) records the supported-input
alignment mismatch and its exact source bindings. Pinned GHC requires
power-of-two alignment and supplies at least word alignment. Candidate
`cf897f4a389924989723352a2fa592f7e7d91309` retains effective alignment in
shared Pin metadata and aligns the lazy native envelope and its exact
logical view. Same-Pin replacement preserves it; fresh resize keeps the
existing minimum alignment because GHC permits a fresh unpinned result.
Allocation charges, storage gates, owner lifetime and public APIs stay intact.
Impossible padding is checked before direct allocation, without changing
successful lazy-constructor charging. Invalid non-power-of-two refusal is
selected target safety, not a native oracle requirement.

Independent repository regressions `2f04a94c` then
`616f5ddcc7c78e637b4a7d4d31a276d2ad047014` observe actual native addresses
through Java and compiled Haskell source using both contents primops,
remAddr#, 8/64/4096 alignment and lifetime touches. Java also covers aliases,
exact view replacement, bounds and oversized valid-alignment refusal.
Product delta has independent SOURCE CLEAR review; Root read all four
fixture files and the boundary delta, parsed TEST.toml and checked diffs.
Compilation and all Java/native O0/O1/JVM execution remain UNRUN. Allocator
coincidence prevents a guaranteed old-code address failure. Shared Make
wiring and batch integration remain Muse-owned; no runtime qualification,
new implemented-name count, acceptance change or D-008 closure is claimed.

### Pinned alignment component execution (2026-10-30)

The retained D-008 `AlignedPinnedByteArrayCheck` now executes: 216 assertions
PASS against the unchanged qualified92b RTS (integrated fixcf897f4a3), strict
javac25 plus Java256MiB/native-access under the existing restricted controller.
Evidence: `/private/tmp/jvm-ghc-pinned-bytearray-baseline-check-1` and its owned
source/test/JDK/RTS binding record. This is component qualification only; the
compiled-Haskell/native differential remains open. No new primop names.

Pinned `primops.txt.pp:2041-2054` permits resize to allocate a new unpinned
array and makes old-array use afterwards undefined. Original allocation
alignment does not establish custom alignment preservation after resize.
A proposed stronger resize-alignment patch is held as an unqualified proposal,
not a confirmed D-008 compatibility defect; original overlap/freeze/lifetime
fixtures can proceed independently. Existing goals and acceptance stay intact.

### D-011 Int8 fixture and held candidate (2026-11-01)

`conformance/addr/AddrWordWrapRestoreInt8/Main.hs` is recorded (SHA256
`8e236a20b7d7264dd04bbe73a0f493265502d6248b4fcd78e32d7cc0eabe832d`;
authored in the addr-wrap worktree at `38b8d6625`, native `-O0`/`-O1`
outputs recorded under
`/private/tmp/jvm-ghc-addrwordwrap-int8-native-1549-check`). Fresh pinned GHC
at both `-O0` and `-O1` prints `(-128,128)` with empty stderr and exit 0: the
same restored first byte `0x80` viewed signed (`Int8`) and unsigned (`Word8`).
No intermediate displaced address is dereferenced.

The `Addr.java` wrapping candidate (`a37e9159d`/`38b8d6625`, STATIC
`readInt8Off`) remains HELD and is NOT integrated: it would refuse
modulo-restored effective addresses that the native profile accepts, while
`StaticRead8Check`'s two `static-negative-add-overflow` assertions explicitly
require refusal on those paths. Per `INV-TEST-001`/`INV-TEST-003` the existing
test assertions are not weakened without an explicit profile decision.
Neither `Addr.java` nor `StaticRead8Check.java` is touched. This is
native-reference plus fixture evidence, not installed-Haskell/JVM
qualification or D-011 closure.

### Phase 11 defect closure (2026-11-02)

`D-011` (address effective-offset overflow) and `D-035`
(target-defined primop rows) are closed with verification notes in
`DEFECTS.md`:

- `D-011`: STATIC `readCharOff` refuses on `token + offset`
  overflow and NATIVE `readInt8Off`/`writeInt8Off` route through
  checked `byteAddress`; `AddrEffectiveOffsetCheck` 40/40 PASS via
  `make rts-addr-effective-offset-check`, keeping `plus` wrapping
  intact.
- `D-035`: closed as pinned target-defined behavior
  (`primops/target_defined.json` `R8-01..R8-03`,
  `INV-TEST-001`/`INV-TEST-003`), no product change.
