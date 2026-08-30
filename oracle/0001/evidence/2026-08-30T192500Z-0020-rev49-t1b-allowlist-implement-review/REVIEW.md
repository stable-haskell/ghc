# T1b implement review (192500Z)

**VERDICT: ACCEPT-WITH-ERRATA**

Scoped allowlist extension only:

- `Paths_haddock_api.hs`
- `Paths_hpc_bin.hs`

Remove `@unittest.expectedFailure` on the two T1b unit tests. Docstring names T1b.

No Option A broaden, no L1 change, no discovery-wire change, no heavy build in implement commit. AC6 false.
