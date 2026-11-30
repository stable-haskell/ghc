# Alpha.1: Abolish `system-cxx-std-lib` & Replace `ghc-toolchain` Probing

Slice `alpha1-abolish-ghc-toolchain` (`toolchain-liblink-alpha1`, P1).
Upstream: `stable-haskell/ghc#10`, `#20`, `#18`, `#13`.

## Problem

GHC's configure path runs the `ghc-toolchain` binary at configure time to
probe the C/C++ toolchain (which C++ standard library the linker accepts,
which `ld`/`ar`/`nm` to record in `settings`). Under cross compilation the
probe compiler and the target linker disagree, producing fragile
configure-time C++ stdlib failures; the observations then bloat
cross-toolchain settings with host facts. Separately, the `system-cxx-std-lib`
hack smuggles the C++ runtime through the package database as if it were a
Haskell unit.

## Decision

A declarative per-target platform-toolchain plan replaces both mechanisms:

* `scripts/alpha1_toolchain_plan.py` is the machine-readable source of truth:
  every supported target triple resolves CC/LD/AR/NM/RANLIB, readelf,
  merge-objs behaviour, and C++ runtime link words from a fixed table.
  Nothing is probed; no subprocess is ever spawned.
* `native-hs/driver/toolchain/PlatformToolchain.hs` mirrors the table in Haskell
  for downstream consumers (`resolvePlan` / `validatePlan`, both total).
* `patches/stable-ghc-alpha1/abolish-system-cxx-std-lib-ghc-toolchain.patch`
  carries the upstream change against the pinned `stable-ghc-9.14` tree
  (flake `ghc-src` revision): `#10` drops the C++ stdlib probe macro
  (`m4/fp_find_cxx_std_lib.m4`), `#20` stops installing the fake unit into
  the package database (`hadrian/src/Rules/Generate.hs`), `#18` deletes
  the fake package definition, `#13` records the declarative C++ runtime
  link words (`cxxStdLibFor` default, mirrored as `cxx-runtime-libs`).

Note [Declarative platform toolchain plan]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unknown triples fail closed; conflicting C++ runtime injection and empty
tool paths fail closed. There is no default toolchain, no guessing, and no
configure-time execution of any kind on the cross path.

Note [Settings schema invariants]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An emitted `settings` mapping always satisfies: every required key present,
non-empty, and whitespace-free except explicit flag lists; `merge-objs`
exactly `YES` or `NO`; `cxx-runtime-libs` a non-empty `;`-separated word
list over the closed vocabulary `-lc++ -lstdc++ -lm -lc`; and neither
`system-cxx-std-lib` nor `ghc-toolchain` appearing anywhere.

## Supported declarative cross targets

| Triple | C compiler | C++ runtime | merge-objs |
|---|---|---|---|
| `aarch64-darwin` | `clang` | `-lc++` | NO |
| `x86_64-darwin` | `clang` | `-lc++` | NO |
| `aarch64-linux` | `aarch64-linux-gnu-gcc` | `-lstdc++;-lm` | YES |
| `x86_64-linux` | `gcc` | `-lstdc++;-lm` | YES |
| `armv6-linux-gnueabihf` | `arm-linux-gnueabihf-gcc` | `-lstdc++;-lm` | YES |
| `s390x-linux-gnu` | `s390x-linux-gnu-gcc` | `-lstdc++;-lm` | YES |
| `ppc64-linux-gnu` | `powerpc64-linux-gnu-gcc` | `-lstdc++;-lm` | YES |

Darwin links the C++ runtime with `-lc++`; GNU/Linux targets link
`-lstdc++ -lm`. Darwin `merge-objs` is `NO` (the native linker merges);
GNU targets use `YES`.

## Verification

* `python3 scripts/alpha1_toolchain_plan.py --check-repo` — zero unit
  emission, zero subprocess `ghc-toolchain` invocation (exit 0).
* `python3 -m unittest tests.foundation.test_alpha1_abolish_ghc_toolchain_triad`
  — full `+` / `-` / regression triad (`INV-QUAL-007`).
* Structural patch check: the patch is a well-formed unified diff whose
  removed lines carry the abolished markers, whose added lines carry the
  declarative replacements, and which applies cleanly (`git apply --check`
  and `patch --dry-run`) against representative pre-images. Context lines
  are representative of the `stable-ghc-9.14` layout: re-run
  `git apply --check` against a live checkout (the pinned GHC source tree)
  before upstream submission and rebase context as needed.
* `make check-alpha1-toolchain` (no Python in the wired path): the
  `driver-link` block greps the abolish patch surface (removed lines
  carry `system-cxx-std-lib` / `ghc-toolchain` probe markers, added
  lines carry the declarative replacement) and scans the native
  `--emit-settings` output for either abolished marker, failing closed.

## Native driver (zero-Python self-hosting)

`native-hs/driver/toolchain/ToolchainDriver.hs` (`Main`, built as
`alpha1-toolchain` by `check-alpha1-toolchain`) is the self-hosted
counterpart of the oracle: `--list-targets` and `--emit-settings
TRIPLE` resolve the same fixed rows from `PlatformToolchain` and render
byte-identical settings text with no probing, no subprocess, and no
Python at build or run time (`INV-COMP-006`). Downstream native
consumers compile against the `c-compiler` word and link the RTS-free
`liblink.a` archive with the `ar`/`ranlib` words this driver reports
for their triple; `PlatformToolchain.validatePlan` refuses any plan
field carrying the abolished `system-cxx-std-lib` / `ghc-toolchain`
markers, mirroring the oracle's schema invariant, so the native path
enforces abolition by itself. Triads:
`tests/foundation/test_alpha1_toolchain_driver_triad.py` and
`tests/foundation/test_alpha1_declarative_cc_triad.py`
(`INV-QUAL-007`).

## Compatibility (`INV-COMP-003`)

GHC source profile `stable-ghc-9.14`; settings schema 1 (`SCHEMA = 1` in the
resolver); 64-bit machine model; pure profile (no native user C-FFI
implied by this slice).
