<!-- SPDX-License-Identifier: Apache-2.0 -->
# DX1 P-DIAG-STAGE2-FWRITE run (diagnosis)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Isolated review
`937678e` **MAY** proceed. Wiring `1c82d42` is wrap-only
`-fwrite-if-self-recomp-flags` after `-fobject-determinism`.
Not E6/E7. Not an AC6 fix.

## Realizations (same drv)

Drv `/nix/store/1wax7zhy0bbvwms2jmgflb9n4yf7hriq-ghc-jvm-native-oracle-9.14.drv`
(new vs E5 `0qpldayc`; wrap NAR change).

| Realization | Output | Wall | Exit |
|---|---|---:|---:|
| `nix build .#native-ghc … --offline` | `y7gqq93dpg27p2iz0svnhahbgqhrhq2y` | 3588.7 s | 0 |
| `nix build .#native-ghc --rebuild …` | check `d6gjiy0ps6cadg9cxklif8dd7h7752ax` | 5201.9 s | 1 |

Nix: `may not be deterministic: output y7gqq93d… differs`.
No `ghc-9.8.4: unrecognised flag` in either log.

Wrap scripts are **byte-identical** and exec registered
`y7gqq93d…/cabal-store/stage1/…/bin/ghc -fobject-determinism
-fwrite-if-self-recomp-flags`. Host GHC 9.14 via `$out/e4-host-ghc/bin/ghc`.
Build GHC 9.8.4 untouched.

Reader for `--show-iface`: first-realization `$out/bin/ghc` only.
Check `d6gjiy0…/bin/ghc` was **not** executed.

## Named IfaceDynFlags member

Every stored Dummy and ordinary pair (`ghc-bignum` Dummy,
`ghc-prim` Dummy, `Data.Maybe`, `Id`) has:

- ABI hash equal
- src hash equal
- `cpp-options.includes` equal (registered `y7gqq93d` `$out` paths)
- `cpp-options.opts` equal (`-U__PIC__-D__PIC__`)
- `js-options.signature` fingerprint0 `[]`
- `cmm-options.signature` fingerprint0 `[]`
- **`cpp-options.signature` differs** (non-zero fingerprint, empty way list)

That dump field is `ifaceCppSig` / GHC `opt_P_signature`
(`toolSettings_opt_P_fingerprint` plus way `-optP` strings).
Way list is `[]` both sides. The Fingerprint half differs.

`Paths_Cabal` also differs in ABI and src (as in E5) plus the same
`cpp-options.signature` member.

Flags fingerprint and interface hash follow that member. fwrite
stored detail (`no detailed info` absent). Outputs were not
normalized.

This is **not** AC6 of `0qpldayc` and **not** Goal 0020 completion.
