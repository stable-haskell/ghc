<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review request — 210000Z pre-hash UsageFile lever

## Scope

`oracle/0001/evidence/2026-08-31T210000Z-0020-rev49-c3-iface-hash-prehash-lever-cpp-fixture/`

Read-only fixture + probe outputs. No production diff. No Nix/full build.

## Claims

1. **FACT:** Raw absolute `-I` under equal-length `/tmp` synthetic roots yields
   root-dependent, self-consistent `mi_iface_hash` with UsageFile embedding the
   32-char root token (`hdr.h`).
2. **FACT:** Equal-length `TOK_B→TOK_A` on raw B `.hi` simulates Nix
   scratch→canonical stale-hash (stored stays B; recompute diverges); reverse
   restores exact B bytes + consistency; deadbeef negative and identity controls hold.
3. **FACT:** Manual relative `-I.p-det-optp-out-stable/include` and current
   `optp.stabilize_out_rooted_includes_and_outdirs` (with shadow header
   materialize) produce root-independent, self-consistent, byte-identical A/B
   ifaces (`mi_iface_hash=08b1fc6726c66a3cd43a40b7ba592ea6`;
   sha256=`64b3866698cbc6a3bd158d8b406500bc972cdc98c4f57b48001aba0cf1181444`);
   Nix rewrite no-op.
4. **FACT:** `-optc`/`-optP` `-ffile-prefix-map` does not remove root dependence
   on GHC 9.14; no-CPP control is path-independent.
5. **INFERENCE:** Smallest successful lever among tested existing mechanisms is
   `relative_I_pre_ghc` (also realized by optp stabilize for out-rooted `-I`).

## Ask

ACCEPT / ACCEPT-WITH-ERRATA / REJECT for:

- `causal_lever_proven` (pre-hash relative `-I` / optp stabilize as writable
  fix surface for the UsageFile-`$out` / Nix-remap residual class)
- `fix_permitted` for a **minimal** production change that only extends
  relative-`-I` / stabilize coverage to the include class that embeds `$out`
  in UsageFile — not broader wrapper rewrites, not Rule-14, not AC6

Keep `build_permitted` / `retry_permitted` / `rule14_permitted` / `push` /
`ac6` false regardless unless explicitly justified.

## Review status

**ACCEPT-WITH-ERRATA** — `review.json` recorded.
`causal_lever_proven=true`, `fix_permitted=true`, `implementation_permitted=true`
(minimal relative-I / stabilize(+materialize) coverage only).
`build_permitted` / `retry_permitted` / `rule14_permitted` / `push` / `ac6` remain **false**.
See errata F1–F4 in `review.json`.
