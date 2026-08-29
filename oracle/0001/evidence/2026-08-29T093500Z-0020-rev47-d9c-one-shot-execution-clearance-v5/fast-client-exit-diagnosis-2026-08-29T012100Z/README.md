# 093500Z fast client exit diagnosis

Preserve the consumed capture reproducer and the verified Nix client behavior
that explains a 45s stimulus returning in <1s.

Key contrast (dry-run, offline, substitute false):

- bare `…stimulus.drv` → no "this derivation will be built"
- `…stimulus.drv^*` / `…stimulus.drv^out` → lists the derivation to build

Do not retry live on this package.
