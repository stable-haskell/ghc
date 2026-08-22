<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-ACTUAL-CAPTURE — adversarial review

Read-only isolated review of proposed capture helper
(`9446361ef14993f42492b6dab1417aa0dc6d243e06c580c538a1a0e2fc985c99`)
over live rev 9 `nix/optp_out_stable.py`
(`857208aac131503e289dc25cc3802ac87f2da05549237c4242083761444bb6fd`).

Base commit `3025507` (forensic bundle committed). Capture **not wired**.

## VERDICT

**MAY wire** — copy
`oracle/0001/evidence/2026-08-22T390000Z-0020-p-det-optp-stage2-actual-invocation-forensic/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` only.

`may_wire=true`. `children_active=false`.

## MAY scope

- Helper copy only; unified diff vs live rev 9 is 25 lines (capture hook + `argv_shape_line` prefix kwarg).
- One supervised **first realization of a NEW drv** with `GHC_JVM_OPTP_CAPTURE=1` in builder env permitted after wire.
- **No `--rebuild` of failed drv `zw70mjmv`** until capture succeeds and a separate semantic MAY authorizes fix.
- `ARGV_SHAPE_ON_ERROR` stays `False`; configure probe / QUERY allowlist / lifecycle rev 7 unchanged.

## MUST NOT

- Broaden QUERY or `is_configure_optp_only_probe` from synthetic wrap-probe alone.
- Treat capture as semantic fix; proceed to semantic fix without fresh proposal+MAY from captured shape.
- Leave `GHC_JVM_OPTP_CAPTURE=1` for AC6 or routine builds.
- Set `ARGV_SHAPE_ON_ERROR=True`.
- Edit `native-ghc.nix` / wrap for persistent env unless separately authorized (builder env for one capture build is permitted).
- `--rebuild zw70mjmv`, E6, E7, Goal 0020 completion, AC6, `oracle/expected/0001` change, push.
- GC incomplete out `m75zq7di` / `izarymsg` or discard DX1 evidence.

## CHECK summary

| # | Question | Result |
|---|----------|--------|
| 1 | Diff bounded (capture only)? | YES — only `CAPTURE_PREFIX`, `capture_on_error_enabled()`, `argv_shape_line(..., prefix=)`, and env-gated print in `OptPOutStableError` handler. |
| 2 | Security / redaction? | YES — reuses `argv_shape_line` + `SECRET_SUBSTR`; error-path + env gate; default off. |
| 3 | Fail-first tests adequate? | YES — 6/6 pass; live lacks hook; proposed emits capture on cabal-like argv with env=1. |
| 4 | MAP alignment? | YES — one NEW-drv supervised capture build after wire; semantic fix blocked until separate MAY. |
| 5 | MUST NOT preserved? | YES — no E6/E7/completion/AC6/oracle change; preserve m75zq7di/izarymsg/DX1. |
| 6 | Falsifier documented? | YES — absent capture or synthetic `modes=none n=2` shape falsifies hypothesis. |

## Falsifiers (post-wire)

- No `OptPArgvCapture v1` in hp2ps/unlit package logs with capture env set.
- Capture shows only synthetic 2-token shape (`modes=none n=2`) without extra Cabal tokens.

## Protected

Incomplete outs:

- `/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14`
- `/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`

Failed first realization drv: `zw70mjmv…` (do not `--rebuild` until capture + semantic MAY).
