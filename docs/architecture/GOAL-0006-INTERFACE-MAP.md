<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 — interface and path map

Reconciliation gate step 5, written at `3f66d620` on 2026-09-18, before
activation. Prerequisite Goal 0005 complete at `ea5fd3f9`. It maps ownership
and protected surfaces for lazy closures, PAPs, black holes, and CAFs. It
changes no acceptance criterion. `docs/testing/GOAL-0006-FREEZE.md` and
ADR 0013 fix the bar.

## 1. Protected (governor-owned; never silently edit)

| Surface | Path |
|---|---|
| Goal criteria | `goals/0006-lazy-closures-paps-blackholes-cafs.md` |
| Goal 0006 freeze | `docs/testing/GOAL-0006-FREEZE.md` |
| Goal 0005 freeze §14 / §7.8 | `docs/testing/GOAL-0005-FREEZE.md` |
| N01/N02 EXPECT + expected | `oracle/0005/corpus/N01*/EXPECT`, `N02*/EXPECT`, `oracle/0005/expected/**` |
| Audit/classifier scripts | `scripts/goal0005_{audit,classify,expected,negative}.py` |
| ADR 0012 (+ 0010–0011) | `docs/adr/0012-dispatcher-execution-abi.md` |
| ADR 0013 (memory order) | `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md` |
| Profile | `profiles/initial-profile.json` |
| No `<clinit>` Haskell eval | `jvm/rts/src/ghcjvm/rts/Loader.java`; INV-RTS-003 |
| Abi kind/status numbering | `jvm/rts/src/ghcjvm/rts/Abi.java` |

## 2. Existing RTS / compiler surfaces

| Path | Role | Lease |
|---|---|---|
| `jvm/rts/.../Abi.java` | Reserved THUNK/PAP/BLACKHOLE/INDIRECTION; ENTER/BLOCK | protected |
| `jvm/rts/.../Info.java` | Immutable descriptors | writer-B extend kinds; writer-A emit |
| `jvm/rts/.../Code.java` | Trampoline target | writer-A |
| `jvm/rts/.../Fiber.java` | Explicit stack (UPDATE/APPLY frames) | governor serializes or single writer |
| `jvm/rts/.../Dispatcher.java` | Safe-point loop; ENTER/BLOCK/apply entry | writer-A |
| `jvm/rts/.../Con.java` | Constructor family | writer-B siblings |
| `jvm/rts/.../Linker.java` | Statics; cycle refuse | writer-B CAF/cycles |
| `jvm/rts/.../Loader.java` | Allowlist + `<clinit>` ban | governor for allowlist |
| `jvm/compiler/.../Admission.java` | Lazy/PAP refusal arms | writer-A + governor (diagnostics) |
| `jvm/compiler/.../LocalFunctions.java` | Known locals gate | writer-A |
| `jvm/compiler/.../Codegen.java` | Emit blocks / UPDATE-APPLY | writer-A |
| `jvm/compiler/.../Jstg.java` (`Closure`) | IR with `update`/`args` | writer-A consume |
| `jstg2/`, `docs/spec/JSTG-V2.md` | Contract complete for 0006 | protected |

## 3. Admission arms to flip (after Goal 0005 §14)

Join saturation stays. Addr# string arm stays refused unless a separate
decision says otherwise.

- top-level thunk/CAF
- let-bound thunk/function value
- recursive let-bound constructors
- function/local used as value
- unknown / under/over-saturated call
- Linker cyclic top-level constructors

## 4. Writer split (after freeze; disjoint leases)

Aligned with `goals/0006-…md` multi-agent decomposition:

- **writer-A:** closure/PAP/apply codegen and runtime paths — Admission,
  LocalFunctions, Codegen, Dispatcher ENTER/apply, UPDATE/APPLY emission,
  manifest kinds
- **writer-B:** thunk/BH/CAF/indirection state machines and tests in disjoint
  runtime paths — heap objects, VarHandle table implementation, Linker CAF
  registry, deterministic race harness
- **governor:** §14, ADRs, profile, oracle EXPECT, activation, Loader allowlist;
  any file both writers need is serialized or governor-owned

## 5. Paths this goal adds

| Path | Content | Author |
|---|---|---|
| `docs/testing/GOAL-0006-FREEZE.md` | the bar | governor |
| `docs/adr/0013-…md` | INV-RTS-004 / ordering | governor; operator accepts |
| `docs/architecture/GOAL-0006-INTERFACE-MAP.md` | this map | governor |
| `oracle/0006/corpus/`, `oracle/0006/expected/` | differential corpus | governor |
| `oracle/0006/AC-STATUS.md`, `oracle/0006/evidence/` | status and evidence | governor |
| `jvm/rts/` new heap types | Thunk/PAP/BH/Indirection | writer-B |
| `jvm/compiler/` admission/codegen | arm flips, frames | writer-A |
| `tests/goal0006/` (name TBD) | state-machine, litmus, differential | writers + governor |

## 6. Activation blockers

- **D1 met** (ADR 0013 accepted 2026-09-18 with litmus seeds/N). Activation is
  the next dedicated commit.
- Carried open items listed in freeze §10 do not block activation.
