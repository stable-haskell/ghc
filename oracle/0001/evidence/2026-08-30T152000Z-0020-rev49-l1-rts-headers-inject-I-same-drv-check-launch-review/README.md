<!-- SPDX-License-Identifier: Apache-2.0 -->
# 152000Z — L1 same-drv `nix-build --check` launch review

**Verdict: ACCEPT** — one Rule-14 supervised `nix-build DRV --check` of
drv `crac99dk` (baseline out `0rrzas9h`, HEAD `a09238b`, impl `a0cd406`) is
launch-permitted after AUTHORIZED is written: baseline present, 140000Z
harvest `validation_ok`, argv matches proven 104500Z form (not
`nix build --check`), no `--rebuild`, AUTHORIZED absent, package
`gates.launch_permitted`/`ac6` false, Option A / `paths_out_placeholder`
untouched by L1. AC6 only if Nix reports match. No push. This review did
not launch and did not write AUTHORIZED.
