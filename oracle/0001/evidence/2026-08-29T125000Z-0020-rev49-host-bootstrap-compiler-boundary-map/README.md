# 125000Z — Host vs build Cabal compiler → optp boundary map

Read-only map for Goal 0020 Rev49 gap `host_stage1_componentsgraph_live_argv_absent`.

## Verdict

`stage1/build/build` Cabal embeds `$out/e4-bootstrap-ghc/bin/ghc` (Rev48
`--with-build-compiler` wrap) and therefore hits `optp_out_stable`.
`stage1/build/host` Cabal embeds raw bootstrap `/nix/store/fddf91s2…/bin/ghc`
(`--with-compiler=$(GHC0)` never rewritten) and bypasses the wrapper.

## Smallest existing capture boundary

Extend `plan_bootstrap_farm` / `apply_bootstrap_farm` so bootstrap
`--with-compiler` uses the same `e4-bootstrap-ghc` path. Existing CG argv
capture then records host post-rewrite argv. No new logger.

See `boundary.json`. No push. No heavy build in this step.
