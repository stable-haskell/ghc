<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 combined shadow-rsp @ semantic wire — abort before falsifier (940000Z)

## Verdict (FACT)

**Wire success criteria not met.** Supervised NEW-drv `l9f70nwq…` (~809s; nix exit 1)
wired helper `d1cc1226…` reverted to live `de900dd4…` post-build. Stage2 host
Cabal-syntax falsifier point **not reached**.

## Package progression

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** (host 140/140; zero OptP lines) |
| stage2 build | lib | **Not reached** |
| stage2 **host** | lib | **Not reached** |
| stage2 **host** | libffi-clib | `OptPOutStableError` (line 2); build exit 2 |

## vs 890000Z shadow-relative wire (FACT)

| Item | 890000Z (`47d14740`) | 940000Z (`d1cc1226`) |
|------|---------------------|----------------------|
| Wall | ~1591s | **~809s** |
| stage2 host Cabal-syntax reached | yes | **no** |
| stage2 host Cabal-syntax OptP | yes (`9bf3ccec…`) | n/a |
| stage1 host Cabal-syntax 140/140 | yes | **yes** (`9f9f1e37…`) |
| Abort site | Cabal-syntax host build | **libffi-clib host build** |

**INFERENCE:** Combined semantic wire changes realization ordering/timing; H2010
falsifier on stage2 host Cabal-syntax remains **unevaluated** in this slice.

## Falsifier assessment (FACT)

930000Z falsifier: stage2 **host** Cabal-syntax compiles modules; no
`OptPOutStableError`; rewritten `-optP` and `@rsp` under approved shadow.

- stage2 host Cabal-syntax: **not reached**
- Global nix log: zero `OptPOutStableError` string matches
- stage2 host libffi package log line 2: `OptPOutStableError` (**orthogonal**)

## Hygiene

Live helper restored `de900dd4…`. No nix/flake/capture/oracle edits.
Incomplete out `xcgj3blf…` preserved (not rebuilt). Prior incomplete outs
(`kv818iqs…`, etc.) unchanged.

## Unknowns

- Whether stage2 host Cabal-syntax would pass with `d1cc1226` if libffi did not abort
- Root cause of stage2 libffi `OptPOutStableError` + exit 2 (capture off)
- Whether libffi abort is flaky infrastructure or helper-induced ordering
