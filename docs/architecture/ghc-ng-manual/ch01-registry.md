This chapter provides an exhaustive, source-verified inventory of every architectural modification and added subsystem in `stable-ghc-ng-9.14` relative to stock upstream `ghc-9.14`. Every entry below is backed by real on-disk source paths mechanically checked by `scripts/render_ghc_ng_docs.py --check`, cites its governing architectural invariants (`INV-*` / `ADR-*`), and reports its honest maturity status:

- **`SHIPPED`** — Implemented, verified by focused/corpus checks, and integrated on `master`.
- **`QUALIFYING`** — End-to-end functional implementation actively burning down large upstream conformance or parity matrices.
- **`IN_PROGRESS`** — Active production cutover or packaging track with explicit remaining milestones (never over-claimed as complete).
- **`ISOLATED`** — Developed off `master` on a dedicated branch to protect core release stability.

Use the interactive search box and subsystem/status filters below to inspect any modification across all 15 subsystems:

{{REGISTRY_TABLE}}
