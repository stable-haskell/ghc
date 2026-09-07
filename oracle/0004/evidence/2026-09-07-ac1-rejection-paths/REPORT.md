<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC1 — the rejection paths, exercised by the governor

AC1 is *"the backend consumes only validated JSTG and rejects an
unvalidated/feature-mismatched bundle."* The ledger listed the tests that
cover it. This is the governor exercising the paths directly, at
`40f00f54`, so the row rests on an observation rather than on a test name.

Each probe mutates the valid corpus bundle and calls
`admit.lower_bundle(text, addPrim_binding, frozen_profile)`.

| probe | outcome | rule cited |
|---|---|---|
| valid bundle (control) | admitted | — |
| `requires=safepoints` | refused | R2.6 |
| `requires=ffi` | refused | R2.6 |
| magic `…-v2` | refused | R1.2 |
| `novel=1` | refused | R2.4 |
| `x-note=hello` | **admitted** | R2.5 |
| truncated to 3 lines | refused | R2.1, no modules declared |
| empty | refused | FAIL-CLOSED |

Two admits, and both are correct. The valid bundle is the control: if it
refused, every other row would be meaningless, since a reader that refuses
everything trivially "rejects an unvalidated bundle". The `x-` header must
also admit — `docs/policy/JSTG-VERSION-POLICY.md` makes `x-` keys a
compatible addition that a v1 reader accepts without interpreting. A version
policy that admits `x-` while refusing `requires` and unknown keys is the
whole fail-closed shape, and all three arms were observed.

Every refusal names the rule that produced it, which is what AC5's
"precise diagnostics" asks for on the admission side.

## Scope

This covers the bundle-text half of AC1. The other half — a `Binding` whose
identity is not an export of the admitted bundle — was closed separately
(F5) and observed refusing: `lower_bundle(GOLDEN, Binding("Ghost.f", …))`
gives `identity Ghost.f is not an export of the admitted bundle`. Before
that fix it lowered to `ghcjvm.p…ab.Ghost.f$s0`.

Not covered here: bundles that are byte-valid but semantically hostile in
ways R1–R5 do not constrain. R4.1 admits seven forms; anything else refuses
by name, so the admitted surface is small by construction.
