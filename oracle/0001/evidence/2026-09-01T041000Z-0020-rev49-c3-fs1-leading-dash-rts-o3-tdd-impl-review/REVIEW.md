<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 041000Z O3 rts-lib TDD implementation

## Mandate

Cleared-context review of commit
`aac89ba59519eaf65c16e88b0ea1840670eb1875` against:

1. `AGENTS.md` / `Agents.md` INV-TEST-001 / INV-TEST-003 (no oracle/test
   weakening);
2. Active goal `goals/0020-native-ghc-reproducible-oracle-provenance.md`;
3. Design package
   `oracle/0001/evidence/2026-09-01T039000Z-0020-rev49-c3-fs1-leading-dash-rts-usagefile-tdd-design/`;
4. Design review
   `oracle/0001/evidence/2026-09-01T040000Z-0020-rev49-c3-fs1-leading-dash-rts-usagefile-tdd-design-review/`
   (verdict ACCEPT-WITH-ERRATA; local no-Nix TDD permitted; Rule-14 /
   build / retry / AC6 / push / root_frontier_closed false).

Reviewer is not the implementer. Production was not patched. No commit,
push, AUTHORIZED, nix-build, or Rule-14 from this pass. Goal 0020 is
not marked complete.

Exact named surface (040000Z, must not be broadened):

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

Labels used below: **FACT**, **INFERENCE**, **HYPOTHESIS**.

## Independent checks (performed)

1. **Subject commit identity. FACT.**
   `git rev-parse HEAD` =
   `aac89ba59519eaf65c16e88b0ea1840670eb1875`. Author
   `Moritz Angermann <moritz@zw3rk.com>`. No `Co-authored-by` / LLM
   attribution. Parent =
   `97127b8355697efe71579653d48128bfb65fd802`
   (`Record O3 rts UsageFile TDD design and review (039/040).`).
   Production TDD parent named by the mandate =
   `0d969a9945ab9d944353e951ce8498220871804c`.

2. **Diff scope. FACT.** `git show --name-status aac89ba` changes
   exactly five paths:

   | path | role |
   | --- | --- |
   | `nix/optp_out_stable.py` | 040 allowlist (production) |
   | `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py` | 040 allowlist (new tests) |
   | `docs/progress/index.html` | expected handoff hygiene |
   | `MANIFEST.json` | expected handoff hygiene |
   | `SHA256SUMS` | expected handoff hygiene |

   `git diff --name-only 97127b8 aac89ba -- goals docs/adr oracle/expected schemas flake.nix flake.lock sources artifacts state AGENTS.md Agents.md`
   is empty. L1 test blob
   `tests/provenance/test_l1_rts_headers_inject_I_134500Z.py` is
   identical on parent and subject
   (`6103840e58e04fd91e8d8490e7c1ffdfe3533201`). `git diff --check`
   reports no whitespace errors. MANIFEST/SHA256SUMS hashes for the
   two allowlisted files and `docs/progress/index.html` match the
   bytes on disk.

3. **Parent red. FACT.** Neither `97127b8` nor `0d969a9`
   `nix/optp_out_stable.py` defines `is_rts_lib_unit`,
   `find_rts_out_include_dirs`, or
   `inject_rts_shadow_include_and_ghcversion_file`. Loading parent
   `97127b8` via `importlib` and calling
   `stabilize_out_rooted_includes_and_outdirs` on the failing-first
   argv shape yields **no** SHADOW `rts-1.0.3/include` `-I` and leaves
   absolute `$out/.../ghcversion.h` on `-ghcversion-file`. The new
   test file does not exist on `97127b8`.

4. **Specified unit tests. FACT.** Command (no nix-build):

   ```
   python3 -m unittest tests.provenance.test_optp_rts_include_ghcversion_usagefile_039000Z tests.provenance.test_l1_rts_headers_inject_I_134500Z -v
   ```

   Result: **23 tests, 0.147s, OK** (16 O3 + 7 L1).

5. **INV-TEST-001 / INV-TEST-003. FACT.** The subject does not edit
   `oracle/expected/`, Goal 0020 acceptance-criteria text (AC6 remains
   unchecked at `goals/0020-native-ghc-reproducible-oracle-provenance.md:144-146`),
   accepted ADRs, or L1 test expectations. New tests assert the
   designed O3 behavior; they do not relax prior oracles, thresholds,
   or L1 negatives.

6. **040 errata binding (do not change 040 conclusions).**

   | # | 040 erratum | Disposition |
   | --- | --- | --- |
   | 1 | inject-when-missing fail-closed and discovery-gated; primary path is rebase of abs `$out` `-ghcversion-file` including attached form | **Bound.** `find_rts_out_include_dirs` must return a `$out`-rooted rts-lib include with regular `ghcversion.h` (`nix/optp_out_stable.py:3446-3448`). `rel_gv` is set only when the materialized SHADOW file exists and is not a symlink (`3458-3460`). `_rebase_or_inject_ghcversion_file` rebases split and attached `-ghcversion-file=` (`3401-3418`); inject-when-absent runs only if no slot was seen (`3423-3430`) and only when the caller passed `rel_gv`. Non-`$out` values are left (`3379-3382`). Attached `$out` form becomes split relative (`3412-3415`) so remainder `=/abs` cannot join cwd (FS1 lesson). Tests: failing-first rebase, `test_inject_relative_ghcversion_file_when_missing`, `test_rebase_attached_ghcversion_file_no_fs1_join_bug`, `test_no_rewrite_non_out_ghcversion_file`, `test_noop_without_out_rts_include`. |
   | 2 | package-db scan without `-package-id` is broader than L1; keep `is_rts_lib_unit` + `$out` + `ghcversion.h`; never write conf | **Bound.** Scan of regular `*.conf` stems through `is_rts_lib_unit` (`3328-3346`); include-dirs kept only if `out_relative_suffix` matches and `ghcversion.h` is a regular file (`3355-3361`). `parse_package_conf_include_dirs` is read-only (`3160-3166`). Fail-closed on `OSError`. Tests: `test_discover_from_package_db_scan`, `test_discover_skips_include_dir_without_ghcversion`. |
   | 3 | do not broaden predicate beyond rts-lib units | **Bound.** `is_rts_lib_unit` is `startswith("rts-")` minus `rts-headers-` / `rts-fs-` (`3277-3282`), matching DESIGN.md §4.1. Tests exclude `libffi-clib-3.5.2` and `ghc-internal-9.1400.0` (`test_parse_is_rts_lib_unit`). No libffi / ghc-internal include materialize. |
   | 4 | third materialize failing-first is soft; gate on inject `-I` and inject/rebase `-ghcversion-file` | **Bound.** Hard reds are `test_failing_first_injects_shadow_I_for_rts_lib_unit` and `test_failing_first_injects_or_rebases_relative_ghcversion_file`. Nested copy / skip `.hi` `.o` / skip symlink is asserted inside the first red (L1 `materialize_include_tree` reuse), not as a third hard red. |
   | 5 | optional live O3 re-probe not completed cleanly; stored probe interpretation confirmed | **Unchanged.** This TDD slice did not add a live UsageFile probe. Stored `probes/option-probe.json` still shows O1 leaves abs `ghcversion`, O2 leaves abs MachDeps/autoconf, O3 all relative. |

7. **Wire-in loci. FACT.** O3 is invoked beside L1 inside
   `stabilize_out_rooted_includes_and_outdirs`:

   - early `not has_target` branch: condition now
     `find_rts_headers_out_include_dirs(...) or find_rts_out_include_dirs(...)`
     (`3607-3609`); both injectors run (`3635-3640`); fail-closed
     return of original argv when no writable `rel_base` (`3632-3633`);
   - end inject after L1 (`3757-3762`).

   Tests exercise the early branch (failing-first argv has no `$out`
   `-I` / outdir) and the `has_target` path (L1 coexist uses autogen
   `-I$out/.../autogen`).

8. **Test matrix vs 039 design. FACT.** Present: parse; discover via
   `-package-id` and db-scan; inject SHADOW `-I` before `-package-db`;
   inject/rebase relative `-ghcversion-file`; attached
   `-ghcversion-file=` FS1; L1 coexist (distinct destinations, no
   clobber); equal-length `$out` string equality; no-op without
   `$out` rts include; no-op without writable `rel_base`; no-op
   `rts-headers-*` / `rts-fs-*` only; idempotent; no rewrite of
   non-`$out` `-ghcversion-file`; skip include-dir without
   `ghcversion.h`; module docstring names 34 / 88 / Not AC6.

9. **Nearby SHA-pin tests. FACT / not this slice.**
   `tests/provenance/test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z.py`
   pins `LIVE_SHA=77d5aae8…`. Parent `97127b8` optp is already
   `245a6cf9…`; subject is `4b559e2f…`. That pin was stale **before**
   this commit. Per mandate, not treated as an O3 defect.

## Implementation assessment

O3 helpers are an extend-only twin of L1:

- reuse `materialize_include_tree`, `parse_package_conf_include_dirs`,
  insert-before-`-package-db`, SHADOW `.p-det-optp-out-stable`;
- distinct destination `…/lib/rts-1.0.3/include` vs L1
  `…/rts-headers-*/include`;
- no package.conf writes, no Paths_*, no Option A, no GHC tree patch.

On the designed `stabilize_out_rooted_includes_and_outdirs` surface,
the two hard reds go green, L1 remains green, and 040 errata 1–4 are
mechanically bound.

**INFERENCE.** Local unit TDD for the named 199 UsageFile *channel
levers* (SHADOW `-I` + relative `-ghcversion-file`) is complete enough
to accept the allowlisted edit. It is **not** evidence that a live
Nix realization of drv identity will equalize the 199 `.hi` files.

## Findings

### F1 — question / medium — `transform()` / absolutize leftover attached token

- **Path/line:** `nix/optp_out_stable.py:2537` (`-ghcversion-file` in
  `absolutize_non_optp_path_args` attached prefixes);
  `:2578-2580` (strip `=/` before abs); `:2632-2638`
  (`prefix + abs_val(rem)`); O3 matcher `:3401-3418` (split and
  `-ghcversion-file=` only); inject-when-missing `:3423-3430`.
- **Requirement:** 040 errata 1 primary path is rebase of attached
  `$out` `-ghcversion-file=`; FS1 lesson: do not create `/=/` join.
  Design wire-in is `stabilize_out_rooted_includes_and_outdirs` (039
  DESIGN.md §4.2). Full wrap order in `transform` is rewrite_optp →
  (sometimes) absolutize → stabilize (`4040-4045`).
- **FACT.** Direct `stabilize()` of `-ghcversion-file=$out/...` rebases
  to split SHADOW (tested). Independent probe: `absolutize` of the
  same attached token yields a **single** argv item
  `-ghcversion-file$out/...` (the `=` is dropped). O3 does not treat
  that token as a ghcversion-file slot, so inject-when-missing **adds**
  split relative `-ghcversion-file` **and leaves the mangled `$out`
  token in argv**.
- **FACT.** Absolutize-before-stabilize in `transform()` runs only when
  `out_files` is non-empty **and** (`shadow_exec` or
  `branch == "cabal_make"`) (`4039-4045`). Split
  `-ghcversion-file PATH` is **not** in absolutize `separate`, so that
  form survives and O3 rebases it.
- **INFERENCE.** This is a live-wrap interaction **outside** the 039/040
  unit-TDD surface (L1-style `stabilize()` tests). The `=`-dropping
  concatenation is **pre-existing** (094800Z); O3 newly *adds* a
  relative flag when it does not recognize the mangled token.
- **HYPOTHESIS.** The 199 library compiles may mostly *lack* an
  `$out`-rooted `-ghcversion-file` on user argv and instead get forced
  `-include $out/.../rts-1.0.3/include/ghcversion.h` from the rts
  package (037 CPP trace). In that case inject-when-missing on
  `stabilize()` is the live lever and this leftover does not fire.
- **Failure scenario if hypothesis is false:** a compile that both
  (a) carries attached `-ghcversion-file=$out/.../ghcversion.h` and
  (b) hits absolutize before stabilize could present GHC with an
  extra mangled `$out` token plus a relative `-ghcversion-file`.
- **Remediation (not applied here):** do not open Rule-14 on TDD green
  alone. A later bounded wrap-path unit (absolutize then stabilize /
  full `transform()`) may be required before a supervised capture.
  Do **not** silently rewrite 094800Z SHA pins.

### F2 — low — predicate docstring vs implementation

- **Path/line:** `nix/optp_out_stable.py:3277-3282`.
- **FACT.** Docstring says `rts-[0-9]*`. Implementation is
  `startswith("rts-")` minus `rts-headers-` / `rts-fs-`, which is
  exactly DESIGN.md §4.1 and 040 errata 3.
- **FACT.** Independent probe: `is_rts_lib_unit("rts-headers")` and
  `is_rts_lib_unit("rts-fs")` (no trailing hyphen + version) are
  **True**; `libffi-clib-*` / `ghc-internal-*` remain False.
- **INFERENCE.** Safety latches (`$out` include + regular
  `ghcversion.h`) still apply. Known live unit is `rts-1.0.3`.
- **Remediation:** non-blocking; do not broaden to libffi /
  ghc-internal. Optional docstring tighten later, not this slice.

### F3 — low — noncoverage latch is comment-level

- **Path/line:**
  `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py:8-10,437-441`.
- **FACT.** `test_explicit_noncoverage_comment_in_module` only asserts
  the substrings `34`, `88`, and `Not AC6` appear in the test file.
- **INFERENCE.** Adequate as a documentation latch for 039/040
  explicit noncoverage; it is not behavioral coverage of those
  channels (and must not be read as such).

No critical or high finding on the allowlisted TDD surface.

## Goal 0020 / AC6

**FACT.** Goal 0020 AC6 checkbox remains empty. Subject commit does
not edit `goals/0020-native-ghc-reproducible-oracle-provenance.md`.
Progress hygiene text still says AC6 false / frontier open. Completing
Goal 0020 or checking AC6 from this TDD green would violate
INV-TEST-003.

## Decision

| bit | value |
| --- | --- |
| `impl_accepted` | **true** |
| `tests_accepted` | **true** |
| `allowlist_honored` | **true** (plus expected hygiene) |
| `errata_bound` | **true** |
| `design_surface_honored` | **true** |
| `exact_named_surface` | quote above |
| `n_remap_seeds_in_scope` | 199 |
| `explicit_noncoverage` | 34 minority; 88 stage1 non-hi |
| `rule14_permitted` | **false** (TDD green is not Rule-14; F1 wrap path untested) |
| `build_permitted` | **false** |
| `retry_permitted` | **false** |
| `ac6` | **false** |
| `push` | **false** |
| `root_frontier_closed` | **false** |
| `first_realization_permitted` | **false** |

## Verdict

**ACCEPT-WITH-ERRATA.** Accept the allowlisted local-no-Nix O3 TDD
implementation as matching the 039/040 design on
`stabilize_out_rooted_includes_and_outdirs`. Do not open Rule-14, do
not nix-build from this review, do not claim AC6, do not push, and do
not close the root frontier. Success of these units does not cover
the 34 minorities or 88 stage1 non-hi channels.
