<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 probe+shadow-rel diagnostic capture — aborted (107000Z)

Authorized from `e7c20a7`. Temporary capture recipe wired; helper `594d9b63…`
unchanged. Supervised NEW-drv `.#native-ghc-capture-cabal-syntax-h2010`.

**Verdict (FACT):** supervision failure on attempt 1. Build aborted before
stage2-host Cabal-syntax. H2010 ord=1 falsifier **unevaluated**.

Historical broken supervise script preserved as
`supervise_nix_build.attempt1-broken.py`. Repaired successor:
`supervise_nix_build.py` (109000Z; `agent_supervisor.run_supervised`).

See `diagnosis.md`, `measurements.json`, `abort-record.md`,
`orphan-cleanup.md`, and review chain 108000Z/109000Z.
