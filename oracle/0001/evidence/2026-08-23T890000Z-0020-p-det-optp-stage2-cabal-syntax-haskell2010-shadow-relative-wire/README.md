<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-H2010-SHADOW-RELATIVE semantic wire (890000Z)

880000Z MAY: copy `47d14740…` proposed helper over `nix/optp_out_stable.py` only.
No capture env; `native-ghc.nix` / `flake.nix` / wrappers unchanged.

Supervise: `supervise_nix_build.py` (requires `AUTHORIZED`). Wall 14400s,
no-output 1200s, `nix build .#native-ghc --offline`, out-link
`.cache/native-ghc-pdet-optp-cabal-syntax-haskell2010-shadow-relative-wire`.

Pre-wire helper: `prev_optp_out_stable.py` (`de900dd4…`).

## First realization (FALSIFIED)

Supervised NEW-drv `c4c6fqg5…` (~1591s; nix exit 1). Wired helper reverted to
`de900dd4…` post-build.

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** |
| stage2 **build** | lib | **Completed** (140/140; **not OptP-wrapped**) |
| stage2 **host** | lib configure | `OptPOutStableError` logged (line 2) |
| stage2 **host** | lib build | **Failed** exit 2 (`[Cabal-7125]`); no `[1 of 140]` |

Host package log SHA **byte-identical** to falsified 830000Z (`9bf3ccec…`).
Shadow header materialized under `build/.p-det-optp-out-stable/…` but no
`ghc.*.rsp` and no module compile.

Preserve prior incomplete outs unchanged (including `q1ggqd1…`, `346c8c7…`,
`kv818iqs…`).
