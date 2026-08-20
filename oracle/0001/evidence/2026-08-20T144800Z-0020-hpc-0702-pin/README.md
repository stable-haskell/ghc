<!-- SPDX-License-Identifier: Apache-2.0 -->
# Pin verification: hpc-0.7.0.2 library sdist

Immutable Hackage sdist used by CI stage1 as **host hpc-0.7.0.2 (lib)**.
Not `hpc-bin`. License BSD-3-Clause. `directory >= 1.1 && < 1.4` admits
CI's `directory-1.3.10.0`.

| Field | Value |
|---|---|
| URL | `https://hackage.haskell.org/package/hpc-0.7.0.2/hpc-0.7.0.2.tar.gz` |
| Git rev | none (Hackage tarball) |
| SHA-256 | `f081380becd2836416eaa7cca507a124e1207bb2f825427ddf9151ca8f76b69d` |
| NAR / SRI | `sha256-8IE4C+zSg2QW6qfMpQehJOEge7L4JUJ935FRyo92tp0=` |
| nix-base32 | `17dnfs7wllcivxyl49gqn9xj1q94l43sbk57x8b690yjxh5ki0gh` |

Selected bind: inject this hashed path into rewritten `cabal.project.stage1`
`packages:`. Do not synthesize a Hackage `01-index`.
