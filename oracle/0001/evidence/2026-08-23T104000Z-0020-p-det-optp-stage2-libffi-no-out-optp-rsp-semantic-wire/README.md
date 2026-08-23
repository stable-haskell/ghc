<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi no_out_optp rsp semantic wire (104000Z)

102000Z/103000Z MAY: copy `594d9b63…` proposed helper over `nix/optp_out_stable.py`
only (Revision 24 `cwd_local_rsp_relative_optp` dispatch). No capture env;
`native-ghc.nix` / `flake.nix` / wrappers unchanged.

Supervise: `supervise_nix_build.py` (requires `AUTHORIZED`). Wall 14400s,
no-output 1200s, process cap 24, log cap 2GiB, `nix build .#native-ghc --offline`,
out-link `.cache/native-ghc-pdet-optp-libffi-no-out-optp-rsp-semantic-wire`.

Pre-wire helper: `prev_optp_out_stable.py` (`de900dd4…`).

The raw `AUTHORIZED` record and original `wire_parent_commit` preserve the
build-time parent. Standing-authorized attribution cleanup later mapped that
content-identical parent from `bf9a21e…` to `0b15e3d…`; `measurements.json`
records both identities.

## First realization (partial)

Supervised NEW-drv `5r4d6j6v…` (~3592s; nix exit 1). Wired helper `594d9b63…`
**retained** (libffi rsp falsifier met).

| Phase | Package | Result |
|-------|---------|--------|
| stage1 host | Cabal-syntax | **Completed** (140/144; zero OptP; `95bf30ac…`) |
| stage2 host | libffi-clib | **Completed** (no OptPOutStableError; `dc09b5ef…`) |
| stage2 **host** | Cabal-syntax | `OptPOutStableError` (`9bf3ccec…`); Cabal-7125; exit 2 |

Libffi rsp falsifier: **evaluated, met**. H2010 stage2-host falsifier:
**evaluated, not met**. Incomplete out `pxnbg7z82…` preserved.
