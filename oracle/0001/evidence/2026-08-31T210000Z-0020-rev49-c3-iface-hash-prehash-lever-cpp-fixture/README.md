<!-- SPDX-License-Identifier: Apache-2.0 -->
# Pre-hash UsageFile lever fixture (210000Z)

Read-only one-module CPP fixture under two equal-length synthetic output
roots. Baseline oracle GHC 9.14 only. No production edits, Nix, or full builds.

## Method

1. Tracked header `include/hdr.h` under `{tok}-out/` with `tok` ∈ {`a`×32, `b`×32}.
2. **Raw absolute `-I`:** reproduce root-dependent self-consistent `mi_iface_hash`
   with UsageFile embedding the root token (temp roots under `/tmp`, not
   `/var/folders`, so GHC records the include).
3. **Simulated Nix stale:** equal-length `TOK_B→TOK_A` byte subst on raw B `.hi`
   (scratch→canonical); prove stored hash stays B while as-is recompute diverges;
   reverse restore equals B bytes and self-consistency. Negative `deadbeef` and
   identity controls.
4. **Levers tested (existing mechanisms only):**
   - manual relative `-I.p-det-optp-out-stable/include`
   - `optp.stabilize_out_rooted_includes_and_outdirs` (plus header materialize into shadow `-I`)
   - `-optc`/`-optP` `-ffile-prefix-map` (GHC 9.14 has no driver `-ffile-prefix-map`)
5. **Controls:** no-CPP path independence; identity; negative.
6. Every `.hi` decoded/recomputed with `/tmp/ProbeWriteSiteUsageOutRestore`
   (180000Z GHC API probe).

## Result (summary)

| Case | Outcome |
|------|---------|
| Raw absolute `-I` | Root-dependent; self-consistent; token in UsageFile |
| Nix stale sim | Inconsistent after rewrite; reverse restores |
| Manual relative `-I` | **Works** — equal hashes; Nix rewrite no-op |
| optp stabilize | **Works** — same hashes as manual |
| clang file-prefix-map | Fails — still root-dependent |
| no-CPP | Path-independent |

**Smallest successful lever:** `relative_I_pre_ghc`  
Exact lever `mi_iface_hash` A=B=`08b1fc6726c66a3cd43a40b7ba592ea6`  
Exact lever sha256 A=B=`64b3866698cbc6a3bd158d8b406500bc972cdc98c4f57b48001aba0cf1181444`

## Permissions

All closed until independent review ACCEPT for `causal_lever_proven` and
minimal-fix permission. No Rule-14, retry, push, or AC6 claim.
