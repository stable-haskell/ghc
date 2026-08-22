<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CONFIGURE — proposal (not wired)

Bounded semantic fix for Cabal configure-class `modes=none leftover=0`
`$out` `-optP` fail-closed `err=no-primary-source` after STAGE2-DIAG
capture. **Not** QUERY passthrough (does not leave `$out` paths in
hashed argv strings). **Not** literal empty-input passthrough.

Incomplete out (preserved; do not GC):
`/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`

## FACT

| Observation | Value |
|-------------|--------|
| Live helper SHA-256 | `3d09332cd7f36a873fc149d7ce7adf834bb8e18e06f10b7e83596df4ebdf249d` |
| Live `ARGV_SHAPE_ON_ERROR` | `False` (shape-off after STAGE2-DIAG capture) |
| Lifecycle revision | 7 (`cleanup_shadow` not in `main()` finally) |
| STAGE2-DIAG wrap-probe subclass | `err=no-primary-source` |
| `-c tiny.c` + hp2ps/unlit macros | rc=0 (transform works when source present) |
| Mixed `--info` + optP macros | rc=2, still `err=no-primary-source` (must stay fail-closed) |
| QUERY passthrough | unchanged (`--numeric-version`, `--print-libdir`, `--abi-hash`) |
| `processArgs` race | closed (lifecycle rev 7) |

Trusted configure-class shape (340000Z wrap-probe; see
`captured/wrap-probe-shape.txt`):

```
OptPArgvShape v1 modes=none leftover=0 rsp=0 n=2 err=no-primary-source : -optP-include -optP<macros>
```

## INFERENCE

Stage2 hp2ps/unlit Cabal configure probes pass only `$out` `-optP`
macros with no compile/query mode flags and no source tokens. Live
`identify_source_dirs` fail-closes with `no-primary-source`. A bounded
cwd-only shadow path (same `hashed_rel` relative strings, copy under
`cwd/.p-det-optp-out-stable/…` via existing `materialize_one`) should
let configure proceed without broadening QUERY or leaving `$out` in argv.

## MAP (after isolated MAY)

Copy `proposed_optp_out_stable.py` over `nix/optp_out_stable.py` only.
Wrap script and `native-ghc.nix` unchanged. One supervised first
realization of the **new** drv. No `--rebuild` until that succeeds.

Proposed helper revision 9:

1. Add `is_configure_optp_only_probe(expanded, out)`.
2. In `transform()`, when `collect_out_optp_files` is non-empty and the
   probe is true, set `source_dirs=[cwd_real]` only and rewrite shadows;
   do **not** call `identify_source_dirs`.
3. Keep hashed `-optP` relative strings; no `-I.` / `-iquote .`.
4. Keep QUERY allowlist unchanged; mixed `--info`+optP still fail-closed.
5. Keep `ARGV_SHAPE_ON_ERROR=False`; `cleanup_shadow` out of `finally`.

## MUST NOT

- Broaden `QUERY_PASSTHROUGH_TOKENS`
- Passthrough configure argv byte-for-byte (QUERY-style skip)
- Leave `$out` absolute paths in rewritten `-optP` strings
- Add `-I.` / `-iquote .`
- Restore `cleanup_shadow` into `main()` finally
- `--rebuild` before new-drv first realization after MAY
- E6 / E7
- Complete Goal 0020 / capture `oracle/expected/0001/`
- Edit live `nix/` before isolated MAY

## Protected

- pin `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- query allowlist `{--numeric-version, --print-libdir, --abi-hash}`
- Goal 0020 AC6 empty until two matching realizations of post-fix drv
- preserve `2i7nbiyx` / `izarymsg` incomplete out
- DX1 untracked partial README intent merged into this bundle
