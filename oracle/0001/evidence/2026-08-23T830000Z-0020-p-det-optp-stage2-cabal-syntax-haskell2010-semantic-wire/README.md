<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-HASKELL2010 semantic wire (830000Z)

820000Z MAY: copy `a95fd399…` proposed helper over `nix/optp_out_stable.py` only.
No capture env; `native-ghc.nix` / `flake.nix` / wrappers unchanged.

Supervise: `supervise_nix_build.py` (requires `AUTHORIZED`). Wall 14400s,
no-output 1200s, `nix build .#native-ghc --offline`, out-link
`.cache/native-ghc-pdet-optp-cabal-syntax-haskell2010-wire`.

Pre-wire helper: `prev_optp_out_stable.py` (`de900dd4…`).

## First realization (FALSIFIED)

Supervised NEW-drv `m024pyq0…` (~1647s; nix exit 1). Wired helper reverted to
`de900dd4…` post-build.

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** |
| stage2 **build** | lib | **Completed** (140/140; **not OptP-wrapped** per 740000Z) |
| stage2 **host** | lib configure | `OptPOutStableError` still logged |
| stage2 **host** | lib build | **Failed** exit 2 (`[Cabal-7125]`); no host module compiles |

Build 140/140 is **not evidence** about Haskell2010 or NIP semantic probes.

**Next downstream:** stage2 host `process-1.6.29.0` **Completed**; failure at
stage2 host `Cabal-syntax` after `Building library` with no `[1 of 140]`.

Preserve prior incomplete outs unchanged (including `346c8c7…`, `12kacb1j…`,
`d3402mv6…`).
