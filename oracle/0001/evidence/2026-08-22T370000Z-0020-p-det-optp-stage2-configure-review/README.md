<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CONFIGURE — adversarial review

Read-only isolated review of proposed rev 9 helper
(`857208aac131503e289dc25cc3802ac87f2da05549237c4242083761444bb6fd`)
over live `nix/optp_out_stable.py` (`3d09332cd7f36a873fc149d7ce7adf834bb8e18e06f10b7e83596df4ebdf249d`).

## VERDICT

**MAY wire** — copy
`oracle/0001/evidence/2026-08-22T360000Z-0020-p-det-optp-stage2-configure/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` only.

`may_wire=true`. `children_active=false`.

## MAY scope

- Helper copy only; wrap `28800b1e…` and `native-ghc.nix` `33b3e1f4…` unchanged.
- One supervised **first realization of the new drv** after wire permitted.
- **No `--rebuild`** until that first realization succeeds.
- `ARGV_SHAPE_ON_ERROR` stays `False`.

## MUST NOT

- Broaden `QUERY_PASSTHROUGH_TOKENS` or QUERY-style byte-for-byte configure passthrough.
- Add `-I.` / `-iquote .` / restore `fwrite` / restore `cleanup_shadow` in `main()` finally.
- Start E6 / E7; complete Goal 0020; fill AC6; write `oracle/expected/0001/`; unblock Goal 0001.
- GC incomplete out `izarymsg` or discard DX1 untracked evidence.
- `--rebuild` before post-MAY first realization succeeds.
- Push.

## CHECK summary

| # | Question | Result |
|---|----------|--------|
| 1 | `is_configure_optp_only_probe` strict enough? | YES for trusted shape; `--info` as separate GHC token blocked; rsp expansion checked; residual medium if optP-only argv smuggles extra non-`$out` `-optP` paths alongside `$out` macros (not Cabal configure shape). |
| 2 | cwd-only shadow CPP / no `-I.` leak? | YES — `-include` relative opens from cwd; shadow under `cwd/.p-det-optp-out-stable/`; `rewrite_optp_argv` refuse checks unchanged. |
| 3 | hp2ps/unlit fix without E6/E7 / QUERY broaden? | YES — cwd shadow transform (not QUERY skip); allowlist identical; mixed `--info`+optP still fail-closed. |
| 4 | Lifecycle rev 7 preserved? | YES — `cleanup_created`/`is_unique_rsp_path`/`main()` finally unchanged; no `cleanup_shadow` in finally. |
| 5 | Post-MAY gate? | YES — first new-drv realization permitted; no `--rebuild` until success; shape stays off. |
| 6 | izarymsg / DX1 preserved? | YES — not touched by this review. |

## Residual (not MAY-blocking)

- Configure probe matches any optP-only argv with ≥1 `$out` file, not only `cabal_macros.h` basename.
- optP-only + `$out` macros + extra non-`$out` `-optP` values would forward non-`$out` paths unchanged (live fail-closed); not observed in wrap-probe shape.

## Protected

Incomplete out:
`/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`
