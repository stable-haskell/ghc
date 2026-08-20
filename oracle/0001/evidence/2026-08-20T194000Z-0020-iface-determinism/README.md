<!-- SPDX-License-Identifier: Apache-2.0 -->
# Interface-determinism forensics (read-only, `--show-iface`)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No third compiler build.
`nix/native-ghc.nix` was **not** edited. AC6 / I-063 are **not**
weakened.

Both realizations were still on disk. Matching `bin/ghc --show-iface`
from each tree. Comparison normalized **only** the two known output
prefixes

- `/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14`
- `/nix/store/vpsl64q976hs7qbjzfqr7kg5sq3c65s0-ghc-jvm-native-oracle-9.14`

to `$GHC_ORACLE_OUT`. Full and diff SHA-256 are in
`show-iface/summary.json` and `measurements.json`.

## What `--show-iface` shows after store-prefix-norm

All seven dumps still differ.

Non-Paths (`Dummy`, `Id`, `ComponentsGraph`, `Prelude`, `Parser`):
ABI hash, src hash, opt/hpc/plugin/orphan hashes match. Interface
hash and flags fingerprint differ. Pretty-print ±2 lines each.
No `/nix/var/nix/builds` after store-norm.

Paths (`Paths_Cabal`, `Paths_haddock_api`): ABI, src, interface, and
flags hashes differ. Six Cabal install-dir CStrings still contain
`/nix/var/nix/builds/nix-PID-NONCE/source/_build/stage2/store/...`.

## Offsets 12–32

Magic `01face64` + `"9140"` + empty way tag occupy bytes 0–9.
Bytes 10–25 are four big-endian RelBin Word32 table pointers
(ext-fields, FastString, Name, IfaceType). First-diff offset 12–13
is the LSB of those pointers when payload size changes.
Offset 31–32 is `mi_iface_hash` (two ULEB128 Word64s) when pointers
match (`Id.hi`). Later body includes `IfaceSelfRecomp` flags
fingerprint. See `iface-header-layout.json`.

Flags fingerprint hashes `includePaths` (`-I`), not `ghcVersionFile`.
Dumps lack detailed flag lists (`-fwrite-if-self-recomp-flags` off).

## Flags

GHC 9.14 has `-fobject-determinism` (off, unused). No Haskell
`-fdebug-prefix-map`. No `SOURCE_DATE_EPOCH` reader. CI/Makefile
already pass `-fhide-source-paths -j` (progress + parallelism).
settings link flags have `-Wl,-no_fixup_chains`, not `-no_uuid`.
Response-file log hits are `ar @FILE` / merge-objects configure
probes only.

## Plan

`proposal.md` replaces 192200Z `P-DET-PREFIX` with ordered E1–E7
and independent falsifiers. Not executed.
