<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native GHC `--rebuild` forensics (read-only)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No third compiler build.
`nix/native-ghc.nix` was **not** edited. AC6 / I-063 are **not**
weakened.

Both realizations were still on disk. The check output
`vpsl64q976hs7qbjzfqr7kg5sq3c65s0…` is **not** a valid Nix path
(no GC root possible). A bit-identical copy was taken at
`.cache/forensics/` (gitignored) before any GC. Original remains
valid at `fwm0rr1n…` (GC root `.cache/native-ghc`).

## What differs (content)

2244 of 3280 tree entries: every `.hi` (2215), 15 `.a`, 13 `HS*.o`,
`bin/ghc`. Config/package-db bytes match. NAR uid/gid is not a
factor.

## Smallest verified compiled-in input

303 `bin/ghc` strings of `/nix/var/nix/builds/nix-PID-NONCE/` with
seven identical relative suffixes (happy/alex Cmm/Parser sources,
RTS AutoApply headers, Platform Constants). Nonce
`nix-40913-764422641` vs `nix-41031-19990418`. Same class in
`HSghc-9.14.o`, RTS objects, `Paths_Cabal.hi`,
`Paths_haddock_api.hi`.

That class does **not** explain the other 2213 `.hi` files.

Proposal: `proposal.md` (P-DET-PREFIX, P-DET-PATHS, P-DET-IFACE).
Not executed.
