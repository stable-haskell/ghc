<!-- SPDX-License-Identifier: Apache-2.0 -->
# Preflight — L1 same-drv nix-build --check

- [x] 140000Z first realization exit 0; out `0rrzas9h…` valid
- [x] harvest validation_ok (UsageFile shadow + Cabal guard)
- [x] drv `crac99dk…` exists; outputs baseline `0rrzas9h…`
- [x] argv form: `nix-build DRV --check` (not `nix build --check`)
- [x] caps: max-jobs 1, cores 4, substitute false, wall 14400, no-output 3600
- [x] durable Cursor background shell (no short-lived nohup orphan)
- [x] independent launch review ACCEPT (152000Z) before AUTHORIZED
- [x] AC6 false until Nix check succeeds; no push; no Option A broaden
