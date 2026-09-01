<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 039000Z O3 rts-1.0.3 UsageFile TDD design

## Mandate

Cleared-context review of
`oracle/0001/evidence/2026-09-01T039000Z-0020-rev49-c3-fs1-leading-dash-rts-usagefile-tdd-design/`.

Prior **038000Z** left `tdd_design_step_permitted=true` and
`implementation_permitted=false` / `fix_permitted=false`, authorizing a
**TDD design only** against:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

This review must decide whether that design is sound enough to permit
failing-first test edit, allowlisted O3 implementation/fix, and a local
no-nix TDD step — without Rule-14, nix-build, AC6, push, or frontier
closure.

Parent HEAD expected: `0d969a9`. Subject must be docs/evidence only.

## Independent checks (performed)

1. **Subject artifacts read.** `DESIGN.md`, `design.json`,
   `probes/option-probe.json`, `conclusion.json`, `README.md`,
   `SHA256SUMS`. Subject self-permissions correctly keep
   `design_accepted` / implementation / fix / test_edit false pending this
   review. `SHA256SUMS` verifies for all listed files when checked from
   the subject directory.

2. **Subject tree scope.** Subject contains only evidence docs + probe
   JSON (`README.md`, `DESIGN.md`, `design.json`, `conclusion.json`,
   `probes/option-probe.json`, `SHA256SUMS`). No subject edits under
   `nix/`, `tests/`, `goals/`, or `docs/adr/`. Parent HEAD is
   `0d969a9` (`Record UsageFile remap locus pin and review (037/038).`).

3. **Authorization match.** Consumed **038000Z** named surface string is
   exact. Scope remains 199 remap seeds; explicit noncoverage of **34**
   minority seeds and **88** stage1 non-hi; `does_not_claim_ac6` /
   `does_not_close_root_frontier` stated. No Option A / Paths_* broaden;
   package.conf remains read-only; L1 `rts-headers-*` is extend-beside,
   not weakened.

4. **Probe interpretation spot-check (stored `option-probe.json`).**
   - **O1** `-I` SHADOW only: MachDeps + ghcautoconf relative; **ghcversion
     absolute** under `$out/.../rts-1.0.3/include`.
   - **O2** relative `-ghcversion-file` only: ghcversion relative;
     **MachDeps + ghcautoconf absolute**.
   - **O3** combo: **all three relative** under SHADOW.
   - **Neg** abs `-ghcversion-file` + rel `-I`: ghcversion stays absolute.
   Therefore O1/O2 alone are insufficient; O3 is the minimal sufficient
   lever set. Optional live re-probe against installed baseline
   `/nix/store/6zcyg977…-ghc-jvm-native-oracle-9.14` was attempted; a
   first harness attempt failed on misplaced `LANGUAGE` pragma (probe HS
   shape), and further shell retries were unavailable in-session. Stored
   probe results remain internally consistent with 037 confound facts and
   mandate expectations. Non-blocking.

5. **L1 reuse / production plan.** Current
   `nix/optp_out_stable.py` already provides `materialize_include_tree`,
   `parse_package_conf_include_dirs`, `find_rts_headers_out_include_dirs`,
   `inject_rts_headers_shadow_include`, and wire-in inside
   `stabilize_out_rooted_includes_and_outdirs`. Design proposes parallel
   rts-lib helpers (`is_rts_lib_unit`, `find_rts_out_include_dirs`,
   `inject_rts_shadow_include_and_ghcversion_file`) called beside L1 —
   extend-only; do not weaken rts-headers predicates/tests. Rejects O4
   package.conf mutation and O5 equal-length `$out` placeholders.

6. **Failing-first / coverage / budget.** New allowlisted test file
   specified with red signatures on `0d969a9`, positives (parse, discover
   via package-id and db-scan, inject `-I`, inject/rebase
   `-ghcversion-file`, coexist with L1), negatives/boundaries (no-op,
   idempotent, skip symlinks, no rewrite non-`$out`, attached
   `-ghcversion-file=` FS1 lesson), equal-length self-consistency,
   rollback (revert O3 + new test; L1 still green), and resource budget
   (unit soft 60s / hard 180s; disk soft 20 MiB / hard 100 MiB; network
   disabled; nix-build and Rule-14 forbidden in TDD step).

7. **Allowlist minimality.** Exactly two paths:
   `nix/optp_out_stable.py` and
   `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py`.
   Protected: goals, accepted ADRs, oracle expectations, Paths_*, GHC/Cabal
   trees, package.conf writes, L1 tests, AC6/goal criteria.

## Design assessment

O3 is the correct preferred option: probes prove `-I` alone cannot relativize
forced `ghcversion` UsageFile, and `-ghcversion-file` alone cannot relativize
package-include MachDeps/autoconf (and nested) UsageFiles. Materializing the
`$out` `rts-[0-9]*` include tree into SHADOW and injecting relative `-I` plus
relative `-ghcversion-file` matches the named surface and reuses existing L1
FS primitives with a small blast radius.

## Errata (non-blocking; bind in impl)

1. **`-ghcversion-file` “or missing”.** Primary obligation is rebase of an
   existing `$out`-rooted absolute `-ghcversion-file` / attached form.
   Inject-when-absent must be fail-closed and only when an `$out`-rooted
   rts-lib include dir with `ghcversion.h` was discovered; do not invent
   abs `$out` paths and do not inject when discovery no-ops.

2. **Db-scan without `-package-id`.** Broader than L1’s
   `find_rts_headers_out_include_dirs` (which requires matching package-id).
   Acceptable for wired-in/transitive coverage of this channel, but keep
   safety latches: `is_rts_lib_unit` excludes `rts-headers-` / `rts-fs-`;
   only `$out`-rooted include-dirs; prefer `ghcversion.h` existence check;
   fail closed on parse/I/O errors; never write `.conf`.

3. **Predicate wording.** `startswith("rts-")` minus headers/fs is adequate
   for known `rts-1.0.3`; do not broaden to libffi / ghc-internal / other
   include families in this slice.

4. **Third “failing-first” materialize test** is soft (shared L1 primitive
   may already be green). Keep the two hard reds on inject `-I` and
   inject/rebase `-ghcversion-file` as the gate.

5. **Optional live O3 re-probe** not completed cleanly in this review
   session; stored probe JSON interpretation independently confirmed by
   reading results. Coordinator may optionally re-run offline O3 before
   wiring if desired; not a hold.

## Decision

| bit | value |
| --- | --- |
| `design_accepted` | **true** |
| `test_edit_permitted` | **true** (new failing-first file only) |
| `implementation_permitted` | **true** (allowlisted O3 optp edit only) |
| `fix_permitted` | **true** (same allowlist / named surface) |
| `local_no_nix_tdd_implementation_step_permitted` | **true** (unit tests + optp edit; **no** nix-build) |
| `exact_named_surface` | quote above |
| `touched_path_allowlist` | two paths above |
| `rule14_permitted` | false |
| `build_permitted` | false |
| `retry_permitted` | false |
| `ac6` | false |
| `push` | false |
| `root_frontier_closed` | false |

## Verdict

**ACCEPT-WITH-ERRATA.** Proceed with allowlisted failing-first test edit +
O3 implementation under a local no-nix TDD step. Do not open Rule-14, do
not nix-build in that step, do not claim AC6, do not push, and do not
close the root frontier. Success on the 199 UsageFile channel does not
imply coverage of the 34 minorities or 88 stage1 non-hi channels.
