# Rev49 stage1 package-dist build/ configure headers (073000Z)

## Cause
064000Z: `host:directory` Completed; `build:directory` failed HsCpp
`HsDirectoryConfig.h` not found. Configure wrote the header under
`stage1/build/build/.../build/`. Bootstrap optp (Rev48) rewrote `-I` into an
empty SHADOW because `_is_stage2_package_dist_build_suffix` matched only
`stage2`.

Post-check `072252Z` was a stale handoff-manifest mismatch against preserved
run files — not a test to weaken.

## Fix
Reuse existing `materialize_package_dist_build_configure_headers` by accepting
`stage1` as well as `stage2` on the same six-part topology. No new logger,
framework, or flag family.

## Gates
Local tests green. No heavy retry until independent review ACCEPT and a fresh
standing-auth package.
