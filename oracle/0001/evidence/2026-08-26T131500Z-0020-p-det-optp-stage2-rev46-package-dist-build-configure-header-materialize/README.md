<!-- SPDX-License-Identifier: Apache-2.0 -->
# 131500Z — Rev46 package dist build/ configure-header materialization (design)

Bounded Revision 46 implementation for 110000Z/120000Z isolated failure class. **No build launched.**

## Topology predicate (FACT)

Exact six-part `$out` suffix:

```text
stage2/build/<role>/<platform>/<package>/build
```

| Part | Constraint |
|------|------------|
| `len(parts)` | **6** exactly |
| `parts[0]` | `stage2` |
| `parts[1]` | `build` |
| `parts[2]` | `host` or `build` (production-proven roles only) |
| `parts[3]` | opaque platform triple (e.g. `aarch64-apple-darwin`) |
| `parts[4]` | opaque package id (not hardcoded; e.g. `directory-1.3.10.0`) |
| `parts[5]` | `build` |

**Not matched:** `.../build/include` (Rev43), `.../build/lib/include` (Rev44),
`stage2/src/.../lib/include` (Rev45), `stage2/src/.../build`, extra nested segments,
wrong roles (`install`, etc.), arbitrary suffixes ending in `build`.

## Materializer

`materialize_package_dist_build_configure_headers`: copies **only** top-level regular
`.h` files from the real package dist `build/` directory into SHADOW. Skips subdirectories,
symlinks, `.hi`/`.o`/`.hs`/executables/package DB artifacts.

When `-I` aliases the same path as `-outputdir` (production directory topology), headers
materialize on the `include_dir` pass even if `path_map` was seeded by `outdir`.

## Helper

| Field | Value |
|-------|--------|
| SHA | `645e0eefe03a22df75d8ef6583b1a8ef55dd98fefcae49edb7ff1daff15d2da1` |
| Prior (Rev45) | `74777d73626516bf86945754e534a147c57b997cca29b25baf20a772a6c25d6d` |

Forensics: `rev45-first-110000Z`. No wire20/retry/check-rebuild.
