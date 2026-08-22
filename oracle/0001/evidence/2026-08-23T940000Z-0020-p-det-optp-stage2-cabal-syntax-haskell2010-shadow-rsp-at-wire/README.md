<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-H2010 combined shadow-rsp @ semantic wire (940000Z)

930000Z MAY: copy `d1cc1226…` proposed helper over `nix/optp_out_stable.py` only.
Combined stack: `47d14740` shadow-relative `-optP` + `838c2902` writable shadow rsp
+ `d1cc1226` exact `@` binding. No capture env; `native-ghc.nix` / `flake.nix` /
wrappers unchanged.

Supervise: `supervise_nix_build.py` (requires `AUTHORIZED`). Wall 14400s,
no-output 1200s, `nix build .#native-ghc --offline`, out-link
`.cache/native-ghc-pdet-optp-cabal-syntax-haskell2010-shadow-rsp-at-wire`.

Pre-wire helper: `prev_optp_out_stable.py` (`de900dd4…`).

## First realization (abort before falsifier)

Supervised NEW-drv `l9f70nwq…` (~809s; nix exit 1). Wired helper reverted to
`de900dd4…` post-build.

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** (host 140/140; zero OptP lines) |
| stage2 **host** | Cabal-syntax | **Not reached** |
| stage2 **host** | libffi-clib | `OptPOutStableError`; build exit 2 |

H2010 stage2 host falsifier **unevaluated**. Incomplete out `xcgj3blf…` preserved.
Prior incomplete outs (`kv818iqs…`, etc.) unchanged.
