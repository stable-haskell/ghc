<!-- SPDX-License-Identifier: Apache-2.0 -->
# Preflight — T1 tool-Paths discovery first realization

- [x] HEAD 912337f implements T1 discovery wire
- [x] 163500Z discovery-wire adversarial ACCEPT; 162500Z T1 ACCEPT parent
- [x] unit tests tool_paths sticky 9/9; Option A regression green
- [x] make check / make ready green on 912337f
- [x] drv 37vifr7r (out g9glfjsy absent)
- [x] supervise argv: `nix build .#native-ghc` (no `--check` / `--rebuild`)
- [x] caps: max-jobs 1, cores 4, substitute false, wall 14400, no-output 3600
- [x] independent launch review ACCEPT before AUTHORIZED
- [x] AC6 false; no Option A broaden; L1 untouched; no push
