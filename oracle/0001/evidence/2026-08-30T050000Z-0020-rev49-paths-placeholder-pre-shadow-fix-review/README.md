# 050000Z — Pre-shadow Option A fix review

**Verdict: ACCEPT**

045000Z failed because `apply_paths_out_placeholder` mutated optp shadow
`Paths_*.hs` after copy. Fix: rewrite originals before `ghc_argv_after_transform`.
Regressions cover keep/break identity and call-site order. Rule-14 next after gates.
