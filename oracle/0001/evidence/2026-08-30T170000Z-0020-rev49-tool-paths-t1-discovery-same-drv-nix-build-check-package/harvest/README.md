# T1 same-drv `--check` harvest (FAIL)

**Not an oracle.** AC6 remains false.

## Result

| Field | Value |
|-------|-------|
| exit | 1 |
| wall | 2536.0s |
| drv | `/nix/store/37vifr7rz826fz2j6v2w1fj2ym00rzk1-ghc-jvm-native-oracle-9.14.drv` |
| baseline | `/nix/store/g9glfjsysmzzlf81xsrqiipkskx06pna-ghc-jvm-native-oracle-9.14` |
| check alternate | `/nix/store/016a94m0jv0h4v4sz1vl7i6vqnxslrv8-ghc-jvm-native-oracle-9.14` |
| scratch formula | `make_fallback_scratch(37vifr7r, g9glfjsy) == 016a94m0` (MATCH) |

Check path is nix-invalid (Darwin `--check` scratch); mirrored under `.cache/preserved-check-016a94m0/`.

## Closed

- **T1 tool Paths:** `Paths_{alex,happy,hsc2hs,happy_lib}` `.hi` byte-equal; `.hs` declared-only on both outs.
- **L1:** all stage1 `.hi` equal (incl. NoRegs); UsageFile/opaque-root class closed across outs.

## Residual (smallest root)

Same sticky class as pre-T1 tool Paths, but modules **outside** T1 allowlist:

- `Paths_haddock_api` — baseline `src_hash` = md5(final `.hs`); check `src_hash` = md5(`.hs` with declared→scratch)
- `Paths_hpc_bin` — same formula

Final `.hs` identical on both outs (declared embedded).

## Propagation

First 100 differing stage2 `ghc-9.14` `.hi`: all `abi_iface_propagation_src_equal` (src equal, ABI/iface differ). Stage2 NoRegs same.

## Do not

- Alter T1 / L1 / Option A until residual proven + independently reviewed.
- Broaden Cabal `eeee`.
- Launch another heavy build until unit gates + review ACCEPT.
