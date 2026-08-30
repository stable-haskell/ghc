<!-- SPDX-License-Identifier: Apache-2.0 -->
# Preflight — L1 rts-headers inject `-I` first realization

- [x] HEAD a0cd406 implements L1 only in `nix/optp_out_stable.py`
- [x] 134500Z adversarial ACCEPT L1; unit test `test_l1_rts_headers_inject_I_134500Z` green
- [x] make check / make ready green on a0cd406
- [x] drv crac99dk (new; out 0rrzas9h absent)
- [x] supervise argv: `nix build .#native-ghc` (no `--check` / `--rebuild`)
- [x] caps: max-jobs 1, cores 4, substitute false, wall 14400, no-output 3600
- [x] independent launch review ACCEPT (140500Z) before AUTHORIZED
- [x] AC6 false; wire20 false; no Option A broaden; no push
