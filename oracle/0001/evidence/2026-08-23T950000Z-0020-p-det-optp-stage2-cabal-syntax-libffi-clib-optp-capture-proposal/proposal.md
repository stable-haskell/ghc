<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi-clib OptP capture proposal (950000Z, not wired)

## Problem (FACT, 940000Z)

Supervised combined semantic wire `d1cc1226…` aborted at **stage2 host
libffi-clib** (`OptPOutStableError` line 2; build exit 2). Stage2 host
Cabal-syntax falsifier point **not reached**. Package log alone does not record
argv branch, exception code, or rsp shape — **no argv/semantics inference
without capture**.

## Smallest diagnostic (Revision 22)

Base: `d1cc1226…` combined semantic (unchanged when flags off).

| Piece | Role |
|-------|------|
| `GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE=1` | Requires CAPTURE=1 + V2=1; gate only |
| `is_libffi_invocation_cwd` | Match cwd topo containing `/libffi-clib` |
| `OptPLibffiTrace v1` | Every libffi invocation: `enter`, `branch`, `exit`/`error` |
| v2 + path | `OptPArgvCapture v2`, `OptPRspCapture`, `OptPCaptureExc`, `OptPPathTrace` on libffi paths |
| `proposed_native_ghc_libffi_trace.fragment` | Sandbox-only env injection |
| `native-ghc-capture-libffi` flake fragment | Temporary capture drv |

## Package ordering (FACT)

See `package-ordering.md`. Stage2 `rts` build precedes stage2 host libffi;
Cabal-syntax stage2 host **not scheduled** in 940000Z incomplete out.

## Falsifier (capture wire only)

One supervised NEW-drv with capture drv must emit for **every** stage2 host
libffi OptP invocation:

- `OptPLibffiTrace v1 ord=N phase=enter stage=stage2 …`
- `OptPLibffiTrace v1 ord=N phase=branch name=… order=…`
- v2 argv/rsp lines and `OptPCaptureExc` on error ord
- `phase=exit` or `phase=error` with final `rc`

Extract from `$out/stage2/logs/host/.../libffi-clib-3.5.2-…` only.

## MUST NOT

Wire on `.#native-ghc`; semantic wire `d1cc1226` without separate MAY; capture
on routine builds; `--rebuild` incomplete outs; Goal completion; push.
