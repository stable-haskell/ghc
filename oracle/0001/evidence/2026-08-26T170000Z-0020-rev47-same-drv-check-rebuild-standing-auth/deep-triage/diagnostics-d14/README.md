# D14 — wrapper reconstruction of stage1 LBI argv

Feed byte-identical D12 `ComponentsGraph` LBI argv through existing
`cabal-e1` / `optp_out_stable` transforms under `rrrvffhf` and `mbc1anad`.

## Verdict

**Not faithful.** Production stage1 bootstrap GHC is untouched by optp;
`cabal-e1.rewrite_argv` does not mutate ghc `-I`/`-optP`/`-outputdir` flags.
Wrapper replay cannot name the changed `fingerprintDynFlags` cpp member.

Keep D13 one-command bootstrap argv logger as the minimal remaining gap.
