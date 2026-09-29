<!-- SPDX-License-Identifier: Apache-2.0 -->
# Void-argument application design note (post-DNI)

Status: DRAFT skeleton. Authority: verdict `VOID-ARG-APPLY-56e2c3e3.md`
(DO-NOT-INTEGRATE) over review `VOID-ARG-APPLY-56e2c3e3-REVIEW.md`.
Prose + tables only; no code, no fixtures, no pins.

## VD-1: Arity counting rule (void formals count)

**Rule.** The runtime PAP/function arity counts every formal,
including zero-width (`State#`/void) formals. A void application step
decrements the outstanding count by one and consumes no payload. Filling
the last lane of `\x s -> ...` therefore yields a PAP with one argument
still outstanding — it waits for the void step (`stg_ap_v` analogue) —
and only the void step may saturate and enter it.

**GHC reference** (pinned `ghc-src` rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd`, narHash verified against
`sources/manifest.json:9-23`):

- `compiler/GHC/StgToCmm/ArgRep.hs:155-172`: `slowCallPattern` counts
  void reps toward the generic-apply arity — `(P:P:V:_)` selects
  `stg_ap_pv` with RepArity 2 (:162) and `(V:_)` selects `stg_ap_v`
  with RepArity 1 (:164).
- `utils/genapply/Main.hs:692-694,982,994`: the generated apply loads
  `StgFunInfoExtra_arity` / `StgPAP_arity` and compares it against that
  void-counting argument count (`arity == n_args`).
- `rts/include/stg/MiscClosures.h:331`: `RTS_RET(stg_ap_v)` — the void
  apply is a real entry point, not an erasure.

**JVM counter-shape that disagrees** (master @ `a97dfe89`):

- `jvm/rts/src/ghcjvm/rts/Pap.java:109-115`: `ofFunction` sets
  `arity = fun.wordArgs + fun.refArgs` — lanes only. The javadoc at
  `:105-108` states the lanes-only scale explicitly.
- `jvm/rts/src/ghcjvm/rts/Info.java:21-23`: `Info` carries `wordArgs`
  / `refArgs` only; there is no void-formal count.
- `jvm/compiler/src/ghcjvm/compiler/Codegen.java:914-915`: local
  function values set `arityLeft` to the `laneCounts` sum.
- `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1253-1257`:
  `undersatPap` skips zero-width formals while filling, with a comment
  asserting the lane-only scale.
- Consequence (the VA-1 mechanism): filling the last lane of a
  2-formal `\x s -> ...` reaches `arityLeft == 0`, so `applyWord`
  returns `Saturated` (`Pap.java:127-139`) and the function runs
  before the void step is reached.

**Localization.** Known-call arity already counts voids:
`Admission.java:129` sets `Top` arity to `c.args().size()` (all
formals). Only the *runtime* PAP count omits them. The code WP must
move the runtime count (`Info` + `Pap.arityLeft` + the
`applyWord`/`applyRef` countdown + the `undersatPap` fill loop) onto
the all-formals scale; no `Admission` arity change is implied.

## VD-2: Per-shape payload-less void convention

TODO: one paragraph + one example per shape; return-point/payload
convention each.

| Shape | Convention | Return point / payload |
|---|---|---|
| known function | TODO | TODO |
| unknown function | TODO | TODO |
| PAP (saturated lane-needing / 0-lane) | TODO | TODO |
| over-saturated | TODO | TODO |
| undersaturated (thunk re-entry vs named fault) | TODO | TODO |

## VD-3: Refusal-test flip table

TODO: which of the 73 mixed void refusals (41 VA-1
trailing-`State#` shape) flip per shape; new negative each flip gains.

| Shape (VD-2) | Refusals flipping | New negative gained |
|---|---|---|
| TODO | TODO | TODO |

## VD-4: Reviewer probes as acceptance hooks

TODO: `uk`, `fk`, `iu`, `ifk`, `pu`, `gu`, `u mkAct` — native
-O0/-O1 behavior quoted, VD-2 shape pinned. Claim no more than native.

| Probe | Native -O0 | Native -O1 | Pins shape |
|---|---|---|---|
| `uk` | TODO | TODO | TODO |
| `fk` | TODO | TODO | TODO |
| `iu` | TODO | TODO | TODO |
| `ifk` | TODO | TODO | TODO |
| `pu` | TODO | TODO | TODO |
| `gu` | TODO | TODO | TODO |
| `u mkAct` | TODO | TODO | TODO |

## VD-5: CF8-1 (`pu` CCE, `gu` 7)

TODO: where it fits in VD-2/VD-3; what the note requires of the code WP.

## ADR impact

TODO: which ADR if any; draft OD-A erratum text inline if needed
(do NOT edit `docs/adr/`).

## Open questions for adversarial review

- TODO
