<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage1 copy SIGKILL: codesign invalid page; forensic re-sign

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe **not** edited.
No native-ghc derivation build. Stage2 check compiler **not** executed.
E6/E7 **not** started. Preserved E5 copy tree **byte-for-byte unchanged**.

## Result

The compile-time victim is the copied stage1 **`ghc` itself**, not
`unlit` or `clang`. macOS crash report
`ghc-2026-08-21-183805.ips`: `SIGKILL (Code Signature Invalid)`,
termination namespace `CODESIGNING` / `Invalid Page`, parent Python.
`codesign --verify` of that `ghc` is invalid (`code or signature have
been modified`). `unlit` on the copy still verifies.

Ad-hoc re-sign was applied **only** to a duplicate of stage1
(`codesign --force --sign -`). Original copy SHA-256 remains
`f1c6474fabb90eb4ddf4fe98afa01fc09b7bd8c8e87711778f92d17ffcfa567d`.
Re-signing is **forensic enablement**, not a recipe.

After repair, orig vs repaired-copy Dummy and Empty compiles with
identical argv/env/`-package-db`/`-fwrite-if-self-recomp-flags`
produced **byte-identical `.hi` files**. Every IfaceDynFlags member
matches. `opt_P_signature` is fingerprint0 on both sides.

Two different stage1 GHC binaries, given the same argv, do **not**
produce different flags. The E5 every-`.hi` flags mismatch is **not**
explained by stage1 compiler identity.

No live-recipe proposal.

## Layout

- `inspect/` — codesign verify, IPS extract, killed-process
- `duplicate/` — resign command and before/after hashes
- `probes/orig`, `probes/repaired-copy` — Dummy/Empty `.hi` + dumps
- `decoded/ifacedynflags-diff.json`
