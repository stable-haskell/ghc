<!-- SPDX-License-Identifier: Apache-2.0 -->
# 134500Z — Rev46 adversarial review (design-only)

Fresh cleared-context read-only review of bounded Rev46 package-dist `build/` configure-header
materialization. **No build launched.**

## Verdict

| Gate | Value |
|------|-------|
| `fix_accepted` | **true** |
| `first_realization_permitted` | **false** (operator authorization required) |
| `retry_permitted` | false |
| `wire20_permitted` | false |
| `check_rebuild_permitted` | false |

## Findings

1. **Topology exactness (PASS):** Predicate requires exactly six parts with fixed
   `stage2/build/<host|build>/<platform>/<package>/build` shape. Negatives exclude
   Rev43/44/45 classes, `stage2/src/.../build`, and extra nesting. Package id is opaque.

2. **Header-only filtering (PASS):** Materializer copies only top-level regular `.h` files;
   tests reject `.hi`, `.o`, `.hs`, executables, nested trees, symlinks.

3. **Containment / concurrency (PASS):** Existing `under_out` + `roots` containment;
   symlink-escape negative; concurrent transform test; rsp/copyback/autogen/hsc2hs boundaries
   covered in contract suite.

4. **Outdir/include alias (PASS):** Production directory `-I` equals `-outputdir`; fix
   materializes on `include_dir` cache hit for package-dist suffix.

5. **Regression coverage (PASS):** Rev43 `build/include`, Rev44 `build/lib/include`,
   Rev45 `stage2/src/.../lib/include`, wire19 dummy FP stability unchanged.

6. **First realization eligibility (PASS with gate):** One supervised first realization is
   **eligible for operator authorization** after this design commit; not self-authorized.

## Helper SHA

`645e0eefe03a22df75d8ef6583b1a8ef55dd98fefcae49edb7ff1daff15d2da1`
