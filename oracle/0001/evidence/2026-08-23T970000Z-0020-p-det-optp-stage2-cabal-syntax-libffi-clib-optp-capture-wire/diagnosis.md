<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi-clib OptP capture — diagnosis (970000Z)

## Verdict (FACT)

**Capture succeeded.** Supervised NEW-drv `jmpk37i2m572yhhf70ga19ga17d721mv` (~1228.5s;
nix exit 1). Live recipe restored `de900dd4…` / `33b3e1f4…` / `da4f6fc3…`.

## Package ordering (FACT)

Same abort ordering as 940000Z: stage1 host libffi **Completed**; stage1 host
Cabal-syntax **140/140**; stage2 host libffi **OptPOutStableError** + exit 2;
stage2 host Cabal-syntax **not reached**.

## Capture extract (FACT)

Stage2 host libffi package log (`ecb38ffb…`, 10 lines) contains:

| Line | Content |
|------|---------|
| v2 | `modes=-c leftover=1 rsp=1 n=27 err=other` |
| rsp | 27-token `-c` compile rsp |
| exc | `err=other msg=shadow relative path escapes cwd` |
| enter | `ord=0 phase=enter stage=stage2 rsp=1` |
| branch | `name=no_out_optp order=0 n=27` |
| error | `ord=1 phase=error rc=2 err=other` |

No `OptPPathTrace v1` lines in package log (path trace buffer empty at error ord).

## vs Cabal-syntax H2010 class (INFERENCE)

| Axis | libffi stage2 host (970000Z) | Cabal-syntax H2010 (860000Z capture) |
|------|------------------------------|--------------------------------------|
| branch | `no_out_optp` order=0 | `h2010_library_make` / shadow-relative |
| exc msg | `shadow relative path escapes cwd` | same msg (860000Z ord=1) |
| argv class | `-c` PIC compile rsp (n=27) | 215-token `--make` H2010 rsp |
| probe | not H2010 predicate | `h2010_probe=1` |

**INFERENCE:** Distinct libffi-specific invocation class (`no_out_optp`, `-c` rsp);
not Cabal-syntax H2010 falsifier evidence.

## H2010 falsifier (FACT)

Stage2 host Cabal-syntax log path **absent** in incomplete out `p5nn5pjx…`.
Falsifier remains **explicitly unevaluated**.

## Unknowns

- Why `shadow relative path escapes cwd` on `-c`/no_out_optp libffi rsp (no path trace)
- Whether stage2 libffi build exit 2 after OptP error is independent of GHC compile
- Root cause of 940000Z vs 970000Z wall delta (~809s vs ~1229s)
