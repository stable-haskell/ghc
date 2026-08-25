<!-- SPDX-License-Identifier: Apache-2.0 -->
# Standing-auth wire 19 (112500Z) — check-rebuild result + comparison

Goal 0020 reproducibility probe for drv `4wma2186…`.
**No semantic change. No wire 20. No AC6. No fix decision.**

| Field | Value |
|-------|--------|
| Parent (launch) | `901ae02` (evidence parent `bedccea`) |
| Mode | `nix-build DRV --check` (real check rebuild) |
| Drv | `/nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv` |
| Supervise | `done exit=1` wall ≈2562.4s |
| Baseline out | `/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14` |
| Baseline NAR | `sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k` |
| Baseline `bin/ghc` | `d48ea772…` |
| Check out (invalid) | `/nix/store/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14` |
| Check NAR base32 | `095gbjndijkvk5vjvyjiwk9rd8xpzc1ka113gxb7wplhmchrrwq6` |
| Check `bin/ghc` | `c6627d615a0cdee86373f956d0b584198e6d210d29c6731fccc1d32ac37eb60f` |
| Preserved copy | `.cache/forensics/wire-19/vpfkzw57…` (gitignored) |

## Outcome (FACT)

Nix proved nondeterminism:

```text
error: derivation '…4wma2186….drv' may not be deterministic: output "…1jsdhs6s…" differs
```

Valid supervised check rebuild (token `checking outputs of '…4wma2186….drv'…`);
substitutions disabled; offline; `--max-jobs 1` / `--cores 4`; no `--rebuild`.
Wire-18 out remains valid under `.cache/native-ghc-standing-auth-wire-18`.

## Comparison summary (FACT)

See `comparison.json`, `forensics/`, `IDENTITIES.txt`, `root-cause.md`.

- File lists equal (22080 each). Content differs in **13556** paths.
- Dominant class: **11367 `.hi`**, then 1665 `.o`, 154 `.hi-boot`, 22 `.a`, `bin/ghc`, …
- `bin/ghc`: equal length; **only** LC_UUID (16B) + adhoc LC_CODE_SIGNATURE differ (1053B); **no** other payload bytes; unique printable ASCII strings identical; **zero** `/nix/var/nix/builds/` nonces.
- Sample `Dummy.hi` / `Prelude.hi`: ABI equal; **flags fingerprint** and **interface hash** differ; first binary diff often at offset **13**.
- `lib/settings` identical; mtimes/modes match; check `bin/ghc` was **not** executed.

## Hold census (230000Z characterization under 220000Z hold)

See `forensics/census-hold/`. Read-only; no recipe edit; no wire 20; no retry.

- **P0-01 corrected:** matching-compiler parse only; version-error text never
  counted as semantic equality. **11367/11367 parse_ok**.
- Primary rates: flags-fingerprint class **7790 (68.53%)**; ABI/src **3577
  (31.47%)**; interface-hash-only **0**; raw-only **0**. Paths_* **23/23**
  ABI/src. Causal flags-fp input: **UNKNOWN**.
- Mach-O execs (35): 17 uuid/codesig-only; 14 size; 4 payload. `.o` (1665):
  1631 payload; 34 size; 0 uuid-only.
- Explicit AC6 rejections: UUID/codesig-only and sandbox-nonce OptP are **not**
  sufficient. `fix_permitted` remains **false**.

## Next

Fresh cleared-context read-only review of whether census + causal-UNKNOWN
suffice to permit a fix proposal. **No wire 20 / no standing-auth retry.**
