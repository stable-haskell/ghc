This chapter catalogs every architectural modification and added subsystem in `stable-ghc-ng-9.14` relative to stock upstream `ghc-9.14`. Every entry cites verified on-disk source modules checked automatically at build time and carries an explicit maturity status:

- **`SHIPPED`** — Implemented, verified by focused and corpus checks, and integrated on `master`.
- **`QUALIFYING`** — End-to-end functional implementation actively burning down upstream conformance or parity matrices.
- **`IN_PROGRESS`** — Active production cutover or packaging track with explicit remaining milestones.
- **`ISOLATED`** — Developed off `master` on a dedicated branch to protect core release stability.

Filter by keyword, subsystem, or status to inspect all 15 subsystems:

{{REGISTRY_TABLE}}
