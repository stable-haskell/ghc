<!-- SPDX-License-Identifier: Apache-2.0 -->
# 020000Z post-hash Nix gates (Phase 0 AC6 adoption)

After staging the Phase 0 AC6 same-drv `nix-build --check` unsoundness
adoption slice
(`nix/phase0-selfref-probe.nix`, `nix/phase0-usagefile-probe.nix`,
`oracle/0001/evidence/2026-09-02T010000Z-0020-phase0-ac6-check-unsoundness/`,
`tests/provenance/test_phase0_ac6_check_unsoundness_recipe.py`, and the
`Makefile` `phase0-ac6-check-unsoundness-check` target that wires the new
test into `check`) on top of `master` HEAD `cd042a5` and regenerating
`MANIFEST.json`/`SHA256SUMS`, exact bounded commands:

- `timeout 1800 nix develop -c make check` -> `CHECK_EXIT=0`
  (`2026-09-02T04:52:19Z`-`04:57:57Z`)
- `timeout 1800 nix develop -c make ready` -> `READY_EXIT=0`
  (`2026-09-02T04:57:59Z`-`05:03:34Z`)

Numeric exits via `$?` after each unpiped `timeout` command (see
`GATE.json`). The new `phase0-ac6-check-unsoundness-check` target's 13 tests
(`tests.provenance.test_phase0_ac6_check_unsoundness_recipe`) all ran and
passed inside both gate runs (`serial-make-check.nix.log` line ~815-827);
neither log contains `FAIL`, `ERROR`, or a traceback. Following this
package's own precedent
(`oracle/0001/evidence/2026-09-01T057000Z-0020-rev49-post-hash-nix-gates/`),
this gate package is itself created after the gate run and is included by
one further, non-rebuilding `make hashes` pass before commit (the gates
already passed against a tree differing only by the absence of this
package's own three small files, which cannot themselves affect `make
check`/`make ready`'s pass/fail outcome).

Following this commit's hard-gate requirement, `native-ghc.drvPath` was
re-evaluated against the same `HEAD` (`cd042a5`) both immediately before
this slice was staged and is re-checked again against the new `HEAD` after
this commit; see the top-level task report for both values. This package
did not build, delete, or otherwise touch the protected native-GHC oracle
derivation `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv`.
No `nix build`, same-drv `--check`, second realization, or push.
