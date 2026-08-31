<!-- SPDX-License-Identifier: Apache-2.0 -->
# Nix check self-ref remap probe (200000Z)

Read-only probe of the remaining non-optp candidate after 190000Z: Nix
`--check` scratch→canonical hash rewriting on output bytes after GHC writes
a self-consistent check-`$out` `.hi`.

## Method

1. Inspect preserved C3 `nix-build --check` log (`110000Z`) and Nix 2.35
   `derivation-builder.cc` rewrite path (`RewritingSink` / `outputRewrites`).
2. No pre-finalization `.hi` bytes survive; reconstruct by **reverse** equal-length
   store-hash substitution `hm27f8b1… → 1zczfqng…` on preserved check `.hi`
   (inverse of Nix scratch→canonical rewrite).
3. GHC 9.14 API probe: test self-consistency of reconstructed pre-final bytes;
   identity / negative / baseline controls; deep sample 50.

No implementation, Rule-14, build, push, or AC6.
