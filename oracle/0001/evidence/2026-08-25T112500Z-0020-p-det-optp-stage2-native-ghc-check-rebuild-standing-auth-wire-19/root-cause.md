<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire 19 mismatch — facts vs hypotheses

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No E6/E7. No semantic recipe edit.
AC6 / I-063 are **not** weakened. No wire 20. No fix decision.

## Facts

1. Same drv `4wma2186…` as wire-18 success; classic `nix-build DRV --check`
   with substitute false completed under standing-auth supervision
   (`done exit=1`, wall ≈2562.4s).
2. Nix error: may not be deterministic; baseline out `1jsdhs6s…` differs from
   check rebuild path `vpfkzw57…`.
3. Identities:
   - baseline NAR `sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k`
   - baseline `bin/ghc` `d48ea7725e436d3e66f6854d10206024fc43154f0c406e8cb9bfef31fa2c8a7f`
   - check NAR base32 `095gbjndijkvk5vjvyjiwk9rd8xpzc1ka113gxb7wplhmchrrwq6`
     (SRI `sha256-BvOcIauQXn5WfyMENQP7t6OW0+RR+i13mXvK2KxcryQ=`)
   - check `bin/ghc` `c6627d615a0cdee86373f956d0b584198e6d210d29c6731fccc1d32ac37eb60f`
   - check path **not** valid in Nix DB; bit-identical copy at
     `.cache/forensics/wire-19/vpfkzw57…`.
4. Tree inventory: 22080 files each; 0 only-on-one-side; **13556** content
   changes. By suffix: `.hi` 11367, `.o` 1665, `.hi-boot` 154, `.a` 22, …
   By top: `cabal-store` 4570, `stage2` 3488, `stage1` 3270, `lib` 2227,
   `bin` 1.
5. `bin/ghc` (160999632 bytes both): first diff at offset 1864 is LC_UUID
   (`298A9E4C-…` vs `DDE1F169-…`). All remaining diffs lie inside
   `LC_CODE_SIGNATURE` (dataoff 159751440). **Total diff bytes 1069.
   Zero payload diffs outside UUID+codesig.** Unique ASCII strings ≥8
   identical. Both embed registered out `1jsdhs6s…` 323×; **zero**
   sandbox `/nix/var/nix/builds/nix-*-*/` strings.
6. `.hi` first-diff histogram includes offset 13 (**5418** files). Sample
   `ghc-prim`/`ghc-bignum` `Dummy.hi` and `base` `Prelude.hi`: ABI hash
   equal; flags fingerprint and interface hash differ; remainder of
   `--show-iface` text matches after those two lines. `Paths_Cabal.hi` /
   `Paths_haddock_api.hi` also differ in ABI hash and src hash.
7. Some cabal-store `.hi` pairs have **identical** parsed iface fields /
   identical `--show-iface` text but unequal raw bytes (binary layout
   without printed-field change).
8. Sample package `.conf` diffs are often a single `abi:` line.
9. `lib/settings` byte-identical; mtime/mode diffs 0 across the walk.
10. Check-rebuild build dir from stderr:
    `/nix/var/nix/builds/nix-42115-324110903` (not embedded in either
    `bin/ghc`).

## Hypotheses (not decisions)

- **H1:** Dominant `.hi` class is flags-fingerprint / interface-hash
  nondeterminism (E5 lineage), not the early sandbox-nonce OptP path
  class (nonce absent from `bin/ghc` and from changed `.hi` nonce scan).
- **H2:** `bin/ghc` LC_UUID (+codesig) is Mach-O linker nondeterminism
  and/or an effect of linking already-differing objects; it does **not**
  by itself explain 11367 `.hi` diffs.
- **H3:** Differing `.o`/`.a` may be an independent codegen class or a
  consequence of earlier stage nondeterminism; unproven.
- **H4:** Package-conf `abi:` line diffs are secondary to package ABI
  hash drift from differing `.hi`.

## Explicitly not claimed

- AC6 / reproducibility.
- A chosen fix or recipe edit.
- That UUID, CDHash, or codesign is the root cause of `.hi` drift.
- That OptP shadow/Rev41 work is incomplete or complete for AC6.

## Required next step

Fresh cleared-context read-only adversarial review of this evidence
**before** any fix decision. No wire-20 retry yet.
