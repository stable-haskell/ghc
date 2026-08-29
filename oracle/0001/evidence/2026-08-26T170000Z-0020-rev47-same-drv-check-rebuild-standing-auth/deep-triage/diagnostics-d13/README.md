# D13 — production cpp member identification (read-only)

Question: which `fingerprintDynFlags` cpp member(s) changed for stage1
`Distribution.Backpack.ComponentsGraph` between 160000Z and 170000Z?

## Verdict

**Not uniquely identifiable from committed evidence.**

Live stage1 ghc argv is absent. LBI-rendered `-I` / `-optP` / `-outputdir` /
`-stubdir` (and implied `setStubDir` include) are raw-equal. Flag hashes still
differ. Configure logs show different `$out` hashes but are not compile argv.

## Smallest next capture (not implemented)

Write-only bootstrap-ghc logger for the single `ComponentsGraph` compile on the
next authorized supervised run. No recipe fix.

## Gates

`fix_permitted` / `retry_permitted` / `heavy_build_permitted` / AC6: **false**.
