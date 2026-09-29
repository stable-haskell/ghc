<!-- SPDX-License-Identifier: Apache-2.0 -->
# Void-argument application design note (post-DNI)

Status: DRAFT skeleton. Authority: verdict `VOID-ARG-APPLY-56e2c3e3.md`
(DO-NOT-INTEGRATE) over review `VOID-ARG-APPLY-56e2c3e3-REVIEW.md`.
Prose + tables only; no code, no fixtures, no pins.

## VD-1: Arity counting rule (void formals count)

TODO: counting rule, where it lives, GHC `stg_ap_v` cite, JVM
counter-shape that disagrees.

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
