<!-- SPDX-License-Identifier: Apache-2.0 -->
# QUARANTINE — branch `ghc-9.14` is not this pin

Operator correction 2026-08-21: the exact stable-haskell/ghc branch is
**`stable-ghc-9.14`**, NOT `ghc-9.14`.

This slice resolved `stable-ghc-9.14` **before** inspecting workflows:

- SHA `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- GET `https://api.github.com/repos/stable-haskell/ghc/commits/stable-ghc-9.14`
- Matches `flake.lock` `ghc-src.rev` and `sources/manifest.json`

**Rejected / not fetched this slice:**

- branch `ghc-9.14`
- tag `ghc-9.14.1-release`
- SHA `902339d332fb4ce2b3c87dcac1ee6495d41ad886` (upstream 9.14.1 mirror)

ADR 0007 already rejects that tree. Prior evidence that names `ghc-9.14`
as a *rejected alternative* (for example
`oracle/0001/evidence/2026-08-20T115800Z-stable-ghc-ci-gap-map/`) remains
quarantine labelling, not a source of CI topology for this slice.

This slice did **not** GET workflows, Makefile, or commits from
`ghc-9.14`. Do not treat any such bytes as Goal 0020 CI comparison.
