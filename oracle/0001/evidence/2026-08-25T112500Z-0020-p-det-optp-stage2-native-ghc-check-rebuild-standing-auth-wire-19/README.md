<!-- SPDX-License-Identifier: Apache-2.0 -->
# Standing-auth wire 19 (112500Z) — check-rebuild of wire-18 drv

Goal 0020 reproducibility probe for drv `4wma2186…` / out `1jsdhs6s…`.
**No semantic change.** Preserve wire-18 store path; no GC.

| Field | Value |
|-------|--------|
| Parent | `bedccea` |
| Mode | `nix-build DRV --check` (see `CHECK-SEMANTICS.md`) |
| Prefer `nix build --check` | **unsupported** on Nix 2.35.2 |
| Profile | stable-ghc-9.14 / offline substitutes / `--max-jobs 1` / `--cores 4` |
| Caps | wall 14400 / no-output 3600 |
| Out-link | `.cache/native-ghc-standing-auth-wire-19-check` |
| Baseline out hash | `sha256:1ppavbj5…` |
| Baseline `bin/ghc` | `d48ea772…` |

`AUTHORIZED` is local-only. Launch verification `ok: true` (heartbeat +
`checking outputs of …drv…` token; wire-18 out preserved). Status: running
until `done` footer.
