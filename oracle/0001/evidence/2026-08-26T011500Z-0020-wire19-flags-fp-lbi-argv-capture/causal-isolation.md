<!-- SPDX-License-Identifier: Apache-2.0 -->
# Causal isolation note (011500Z LBI capture)

## Question

Can preserved `setup-config` drive recovery of the exact Dummy/Prelude
compile argv and reproduce observed wire-19 flags fingerprints?

## Verdict

**No.** LBI argv recovered, but identical across baseline/check and does
not reproduce wire-19 Dummy FPs. Cause remains **UNKNOWN**.

## Facts

1. Setup replay not viable (no Setup exe / no out-tree sources).
2. Cabal LBI deserialize OK; renderGhcOptions yields 32/35-arg argv.
3. baseline≡check argv (both `1jsdhs6s…` paths).
4. Dummy `-ohi` repro FP `819089a1…` ≠ `d5aff65c…`/`ad5e2fcd…`.

## Missing

Compile-time capture or fwrite detail on wire-19 `.hi`.
