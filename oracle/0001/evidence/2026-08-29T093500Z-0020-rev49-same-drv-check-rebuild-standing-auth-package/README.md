# Rev49 same-drv check-rebuild package (093500Z)

Baseline: **073500Z** SUCCESS / **001f3b1** / out `vbraz0ir…` / drv `4k1kwii8…`.
Post-success gates **091853Z** / **092332Z**. Review **094000Z ACCEPT**.

Rule-14 AUTHORIZED present. One supervised `nix-build --check` permitted. AC6 false until comparison.

## Attempt outcome (2026-08-29T10:17:25Z)

Same-drv `--check` **NONDETERMINISM** (`done exit=1`, wall 2309.9s). Baseline `vbraz0ir…` preserved; check out `9v0a56s…` produced. Nix: output differs. AUTHORIZED consumed. **AC6 false**.
