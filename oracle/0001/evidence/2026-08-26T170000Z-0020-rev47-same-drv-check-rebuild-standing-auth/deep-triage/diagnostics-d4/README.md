<!-- SPDX-License-Identifier: Apache-2.0 -->
# D4 — Paths_Cabal / Paths_haddock_api stage2 log + LBI characterization

Goal 0020 active. Read-only. No build of the oracle drv. No fix/retry/wire20/commit.

Parent: `2026-08-26T023000Z-0020-rev47-d1-d3-diagnostics-adversarial-review` (D4 permitted).

## Verdict (labels)

| Claim | Label |
|-------|-------|
| Exact compile-time argv / `ghc.*.rsp` for Paths_* | **ABSENT** (FACT) |
| Cabal / haddock-api compile logs among 19 changed `*.log` | **none** (FACT) |
| LBI-rendered library argv (Cabal `componentGhcOptions`) baseline≡check | **equal** raw and store/nonce-norm (RECONSTRUCTION — **not** exact argv) |
| Flags fingerprint on lib Paths_*.hi | **equal** (D3) |
| ABI / interface / src hash on lib Paths_*.hi | **differ** (D3) |
| Autogen `Paths_*.hs` / `cabal_macros.h` | **byte-identical** (D3) |
| stage2 `Paths_*.o` | **byte-identical** (FACT) |
| Compiler recorded in LBI | `ghc-9.14` via `e4-host-ghc` (RECONSTRUCTION) |
| Package.conf.d `.conf` name set | **equal**; `package.cache` **differs** |
| Causal input for src-hash drift | **UNKNOWN** |

## Exact argv absence (FACT)

Searched baseline `rrrvffhf…` and check `mbc1anad…`:

- No `.rsp` / `.args` / `ghc.*.rsp` under either package’s stage2 host tree
- No `stage2/**/*.log` mentioning `Paths_Cabal` or `Paths_haddock_api`
- Capture logs (`nix-build.stderr.log`, `supervise.stdout`, `wrapper.log`) do not mention those modules
- 19 content-changed logs are configure `config.log` only; **zero** for Cabal or haddock-api

**Do not treat missing argv as reconstructed fact.**

## Smallest reconstruction (LBI)

Helper: prior `RenderLbiArgv.hs` (011500Z), compiled against baseline `bin/ghc` + `Cabal-3.17.0.1`.

| Package | argv count | raw equal | norm equal |
|---------|------------:|:---------:|:----------:|
| Cabal-3.17.0.1 | 70 | yes | yes |
| haddock-api-2.33.0 | 86 | yes | yes |

Persisted LBI for **both** sides embeds baseline out `rrrvffhf…` in `-outputdir` / `-package-db` / `-optP-include` (same-drv `--check` `$out` identity in saved config). Compiler: `ghc-9.14`. Language includes `-XHaskell2010` (haddock also extension flags).

`setup-config` itself is **not** store/nonce-norm equal (embedded module iface hashes differ). `cache/config` **is** norm-equal. LBI **argv render** ignores those hash-table diffs.

## Other characterization

- **cwd:** no preserved process cwd; nearest recorded dir is LBI `buildDir` (reconstruction)
- **mtimes:** epoch+1s both sides — not ordering-useful
- **dependent files:** `addDependentFile` paths+hashes equal (D3)
- **package DB ordering:** sorted `.conf` names equal; cabal-store `package.cache` differs; Cabal `package.conf.inplace/package.cache` identical

## Gates

`fix_permitted` / `retry_permitted` / `wire20_permitted` / AC6: **false** pending fresh review.

## Artifacts

- `d4-summary.json`, `exact-argv-absence.json`, `changed-logs-compare.json`, `package-db-ordering.json`
- `Cabal-3.17.0.1-d4.json`, `haddock-api-2.33.0-d4.json`
- `lbi-render/*.{argv,meta,summary,modules,odir}.txt`
