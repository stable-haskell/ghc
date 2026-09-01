<!-- SPDX-License-Identifier: Apache-2.0 -->
# 046000Z — Independent Rule-14 first-realization clearance review (O3 + F1)

Cleared-context adversarial review of dossier
`2026-09-01T045000Z-0020-rev49-o3-f1-first-realization-rule14-clearance`.

044000Z accepted F1 O1 TDD at semantic implementation
`7edd4e1539e4e0ba8bbdab315b6901287f23a4a1` (`ACCEPT-WITH-ERRATA`) and
left `rule14` / `build` / `first_realization` **false**. TDD green is
not Rule-14. This package is the required fresh clearance for **exactly
one** first realization of the **NEW** stable-ghc-9.14 derivation.

Reviewed tip: `46766eee9965614822f435fcc6af223fdf67a4a0` (docs-only 044
record; helper identical to `7edd4e1`).

**Verdict:** `ACCEPT-WITH-ERRATA`

| bit | value |
| --- | --- |
| `rule14_permitted` | **true** |
| `build_permitted` | **true** |
| `first_realization_permitted` | **true** |
| `launch_permitted` | **true** (named one-shot only) |
| `attempts_permitted` | **1** |
| `retry_permitted` | **false** |
| `same_drv_check_permitted` | **false** |
| `ac6` | **false** |
| `push` | **false** |
| `did_not_launch` | **true** |
| `did_not_create_authorized_marker` | **true** |
| `did_not_nix_build` | **true** |

**Bound NEW drv:**
`/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv`
**(exists)**

**Expected NEW out (absent):**
`/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14`

**Helper SHA-256:**
`92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302`

This review did **not** launch Nix, did **not** write `AUTHORIZED`,
and did **not** run `nix-build` / `nix build`. Standing-auth package
creation is a **separate later task**.

See `REVIEW.md` / `review.json` / `conclusion.json`.
