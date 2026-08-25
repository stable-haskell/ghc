<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth semantic wire 11 (111800Z) — **infrastructure-invalid**

**Not semantically valid.** Supervision breach: supervisor and nix child
vanished; logs contain only launch + `child_started` (469 bytes); no heartbeat
or `done` footer. A hand-edited `launch-verification.json` with `ok: true` was
invalid and is replaced by an audited `ok: false` record.

`nix-build.stderr.log` is preserved **only** as an untrusted diagnostic from an
orphan build (libffi-clib `ar` failure); it does not evaluate 103500Z.

Parent: `c7b6c19`. Intended helper: `a8dcd96f…`. Semantic `.#native-ghc` only.

See `diagnosis.md`, `measurements.json`.
