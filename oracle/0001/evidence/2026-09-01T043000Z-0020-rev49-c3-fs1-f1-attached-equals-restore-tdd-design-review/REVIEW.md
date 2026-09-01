<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 042000Z F1 attached-equals restore TDD design

## Mandate

Fresh, cleared-context review of
`oracle/0001/evidence/2026-09-01T042000Z-0020-rev49-c3-fs1-f1-attached-equals-restore-tdd-design/`
against:

1. `Agents.md` INV-TEST-001 / INV-TEST-003 (no oracle/test weakening);
2. Active goal `goals/0020-native-ghc-reproducible-oracle-provenance.md`;
3. Prior 041000Z ACCEPT-WITH-ERRATA of O3 TDD
   (`oracle/0001/evidence/2026-09-01T041000Z-0020-rev49-c3-fs1-leading-dash-rts-o3-tdd-impl-review/`),
   which left `rule14_permitted=false` because of wrap-path F1 leftover;
4. Live `nix/optp_out_stable.py` at parent HEAD
   `8425c8dfd6eebc72b13f9a81e9589976da9500d1`.

Reviewer is not the designer. Do not trust the writer's summary. The
stored 042 probe is not authority. Production, tests, oracles, ADRs,
goals, and 042 files were not edited. No commit, push, AUTHORIZED,
nix-build, or Rule-14. Implementation must not start in this review.
Goal 0020 is not marked complete.

Labels: **FACT**, **INFERENCE**, **HYPOTHESIS**.

Exact named wrap-path surface (042000Z, must not be broadened to 34 or
88):

> attached `-ghcversion-file=/abs` reconstruction must restore `=`;
> wrap-path (absolutize then stabilize) must not leave a mangled `$out` token

O3 199-only surface remains:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

## Independent checks (performed)

1. **Subject artifacts read. FACT.**
   `README.md`, `DESIGN.md`, `design.json`,
   `probes/reconstruction-probe.json`, `conclusion.json`, `SHA256SUMS`.
   Subject self-permissions keep `design_accepted` /
   `implementation_permitted` / `fix_permitted` / `test_edit_permitted`
   / `local_no_nix_tdd_permitted` false pending this review. Rule-14 /
   build / retry / AC6 / push / `root_frontier_closed` are already
   false.

2. **SHA256SUMS. FACT.** Checked from the subject directory with
   `shasum -a 256 -c SHA256SUMS`. All five listed files OK.
   Independent `shasum -a 256` of the same files matched the listed
   digests.

3. **Subject is docs/evidence only. FACT.** Subject tree:

   - `README.md`
   - `DESIGN.md`
   - `design.json`
   - `conclusion.json`
   - `probes/reconstruction-probe.json`
   - `SHA256SUMS`

   No subject paths under `nix/`, `tests/`, `goals/`, or `docs/adr/`.
   `git diff HEAD -- nix tests goals docs/adr` is empty.
   `git diff --name-only HEAD` is empty. The 042 package is untracked
   evidence only. `git rev-parse HEAD` =
   `8425c8dfd6eebc72b13f9a81e9589976da9500d1`
   (`Record O3 TDD implementation review (041000Z).`).

4. **Helper identity. FACT.**
   `nix/optp_out_stable.py` SHA-256 at HEAD, at `8425c8d`, and at O3
   impl `aac89ba59519eaf65c16e88b0ea1840670eb1875` is the same:
   `4b559e2fd0188c5c977500470308f74ef9e52aa0e106c691b9ca4ededda36550`.
   Design claim “aac89ba / 8425c8d identical helper” is true.

5. **Authorization match. FACT.** Consumed 041000Z named O3 surface
   string is exact. F1 is a wrap-path defect on that 199-only UsageFile
   channel. 042 `n_remap_seeds_in_scope` is 199. Explicit noncoverage
   of **34** minority seeds and **88** stage1 non-hi. `does_not_claim_ac6`
   / `does_not_close_root_frontier` stated. Goal 0020 AC6 checkboxes at
   `goals/0020-native-ghc-reproducible-oracle-provenance.md:140-146`
   remain empty. This review did not edit the goal.

6. **Exact reconstruction loop (live). FACT.**
   `absolutize_non_optp_path_args` at
   `nix/optp_out_stable.py:2512`. Attached prefixes
   `:2525-2538` include `-ghcversion-file` at `:2537`. Nested
   `abs_val` at `:2557-2581`:

   - empty / already-absolute / NUL → unchanged (`:2558-2559`);
   - SHADOW token preserve (`:2562-2563`);
   - sentinel `"-"` / `"=-"` (`:2565-2566`);
   - `-i` shorthand dirs (`:2568-2574`);
   - leading-dash preserve (`:2576-2577`);
   - 094800Z `=/` strip (`:2578-2580`): `if val.startswith("=/"): return val[1:]`;
   - else cwd join (`:2581`).

   Attached reconstruction (`:2631-2641`):

   ```
   for prefix in attached:
       if arg.startswith(prefix) and len(arg) > len(prefix):
           rem = arg[len(prefix):]
           if prefix == "-i" and rem in _I_INCLUDE_SHORTHAND_DIRS:
               out.append(attached_i_include(abs_val(rem)))
           else:
               out.append(prefix + abs_val(rem))
   ```

   For `-ghcversion-file=/abs`: prefix=`-ghcversion-file`, rem=`=/abs`,
   `abs_val` strips `=/` to `/abs`, emit is `prefix + /abs` =
   `-ghcversion-file/abs`. The `=` is dropped.

7. **Independent live probe (not the stored JSON). FACT.** Loaded live
   HEAD helper via `importlib`. Results:

   | input | live `absolutize` at HEAD |
   | --- | --- |
   | `-ghcversion-file=/abs` | `-ghcversion-file/abs` (`=` dropped) |
   | split `-ghcversion-file` `/abs` | unchanged |
   | `-I/abs` | unchanged |
   | `-package-env=-` | `-package-env=-` (not `==-`) |
   | `-foo=/abs` | unchanged |
   | `-odir=/abs` / `-hidir=/abs` / `-outputdir=/abs` / `-package-db=/abs` | generic `=` drop |
   | exact `-ghcversion-file` | unchanged (`len(arg) > len(prefix)` false) |
   | 094800Z `GHCV` attached | path present; `/=/` absent; `=` still dropped |

   Already-relative attached
   `-ghcversion-file=.p-det-optp-out-stable/…` cwd-joins because rem
   `=.p-det-…` is not SHADOW and is not `=/`. Live from repo cwd:
   `-ghcversion-file/<cwd>/=.p-det-optp-out-stable/…`.

   Pairwise `startswith` among the twelve attached prefixes: **no**
   collisions. Design rejection of O2 as unnecessary for
   `-odir`/`-outputdir` is correct (`-odir` is not a prefix of
   `-outputdir`).

8. **Wrap-path (absolutize then stabilize). FACT.** Temporary O3-shaped
   layout: `$out` rts-1.0.3 include + regular `ghcversion.h` +
   `package.conf.d`. Attached
   `-ghcversion-file=$out/…/ghcversion.h`.

   - `stabilize()` only: one split relative SHADOW `-ghcversion-file`;
     no mangled token; O3 `-I` SHADOW rts-lib present.
   - `absolutize` then `stabilize()`: relative split **injected**
     **and** leftover `-ghcversion-file/$out/…` token;
     `n_ghcversion_file_flags = 2`; `has_mangled` true.
   - Same leftover with L1 coexist argv (rts-headers + rts-lib +
     autogen `-I`): both SHADOW `-I` families present **and** mangled
     leftover remains.

   O3 matcher `_rebase_or_inject_ghcversion_file`
   (`nix/optp_out_stable.py:3386-3430`) accepts split
   `-ghcversion-file` VALUE and attached `-ghcversion-file=VALUE`
   only (`:3401-3418`). Mangled `-ghcversion-file/abs` is not a slot,
   so inject-when-missing (`:3423-3430`) adds the relative pair.

9. **Transform order. FACT.** When `out_files` is non-empty and
   (`shadow_exec` or `branch == "cabal_make"`):
   `absolutize_non_optp_path_args` then
   `stabilize_out_rooted_includes_and_outdirs`
   (`nix/optp_out_stable.py:4039-4045`). Named TDD wrap is those two
   helpers, not a full `transform()` Cabal-make run.

10. **094800Z tests. FACT.**
    `tests/provenance/test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z.py:43-49`
    live attached assert: `GHCV` present in `out[0]` and `/=/` absent.
    They do **not** require `=` to stay dropped. Restoring `=` still
    satisfies those two asserts. Sentinel test `:58-62` already
    requires `-package-env=-`.

11. **Protected tests currently green on HEAD. FACT.** Local
    `python3 -m unittest` (no nix-build) of 094800Z + O3 039000Z + L1
    134500Z: **28 tests, 0.136s, OK**. Design requires they remain
    green without editing those files.

12. **O3 `_extract_gv` blindness. FACT.**
    `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py:48-62`
    extracts only split and `-ghcversion-file=` forms. A mangled
    `-ghcversion-file/$out` leftover is invisible to that helper.
    Wrap-path assertions must inspect raw tokens.

13. **Allowlist minimality. FACT.** 042 names exactly:

    - `nix/optp_out_stable.py`
    - `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py`

    Protected: `goals/**`, `docs/adr/**`, `oracle/**/expected/**`,
    `nix/paths_out_placeholder.py`, L1 test file, O3 test file,
    094800Z test file, package.conf writes, GHC/Cabal trees.
    Failing-first + positives + negatives + wrap-path O3/L1 coexist +
    34+88 noncoverage + no AC6 + rollback + budget are specified.

14. **`rebase_relative_path_args` is the same emit shape, not this
    slice. FACT.** `nix/optp_out_stable.py:3898-3905` does
    `prefix + _rebase_rel_path(rem)`. `_rebase_rel_path` (`:3821-3837`)
    cwd-joins rem `=/abs` because `os.path.isabs("=/abs")` is false.
    On the named wrap-path, O3 converts restored attached `$out`
    `-ghcversion-file=` to split relative **before** FS1 rebase
    (`stabilize_out_rooted_haskell_sources` `:3968`). Design correctly
    keeps rebase out of this slice unless a test proves F1 there.

## Option assessment

| ID | Verdict | Why |
| --- | --- | --- |
| **O1** peel one leading `=` from rem; `abs_val(payload)`; `prefix+sep+resolved` | **Preferred / accept** | Single reconstruction emit (`:2638`). Restores `=` without cwd-join because payload is `/abs` (absolute early-return) or SHADOW (preserve). O3 then sees `-ghcversion-file=` and rebases; no leftover. |
| O2 longest-prefix among `attached` | **Reject for this slice** | **FACT:** no `startswith` collisions among the twelve attached prefixes. Not required to fix F1. |
| O3 teach O3 to parse mangled `-ghcversion-file/abs` | **Reject** | Symptom only. Other attached flags stay mangled. Hides the reconstruction bug. Broadens the O3 matcher. |
| O4 distinct `-ghcversion-file=` attached prefix | **Reject** | Order-dependent: current list matches shorter `-ghcversion-file` first (`:2537` then loop `:2632`). Adding `=`-suffix prefix after that entry never fires. Does not restore generic `-odir=` / `-hidir=` / `-package-db=`. Design also forbids reordering prefixes. |

**INFERENCE.** O1 is the minimal local production change for the named
wrap-path leftover. Adjacent positives (other attached `=` flags,
SHADOW-relative attached) are the same emit-site peel, not a second
mechanism.

## Design assessment

The causal account matches live HEAD:

1. 094800Z `abs_val` `=/` strip prevents `/=/` cwd-join;
2. reconstruction `prefix + abs_val(rem)` drops the separator;
3. O3 does not recognize the mangled token;
4. inject-when-missing adds relative `-ghcversion-file` and leaves
   `$out` in argv.

Failing-first reds on parent (absolutize drops `=`; wrap-path leftover
plus relative split), positives (restore `=`; split unchanged; SHADOW
kept; wrap-path one relative; L1 coexist), and negatives ( `-I/abs`;
unrelated attached restore; sentinel no `==-`; foreign `-foo=`;
non-`$out` latch; exact prefix not attached) are specified. Resource
budget (unit 60s/180s; disk 20/100 MiB; network disabled; nix-build
and Rule-14 forbidden) and rollback (revert O1 + new test; re-run
094800Z + L1 + O3) are specified.

**INFERENCE.** The design is sound enough to permit local no-Nix TDD
on the two-path allowlist after this review is recorded.

**FACT.** This review does not implement, does not add the test file,
and does not nix-build.

## Findings

No critical or high finding on the design surface. Non-blocking
errata to bind in the TDD impl:

### E1 — medium if unbound — peel payload, do not wrap `abs_val(rem)`

- **Path/line:** proposed emit at `nix/optp_out_stable.py:2638`;
  sentinel `abs_val` `:2565-2566`.
- **FACT.** Live `-package-env=-` is preserved because rem `=-` hits
  `abs_val` sentinel and is concatenated as `prefix + "=-"`.
- **FACT.** A buggy emit `prefix + "=" + abs_val(rem)` with rem `=-`
  would yield `-package-env==-` because `abs_val("=-")` returns `=-`.
- **Requirement:** DESIGN.md §4 steps 1–3: peel one leading `=` from
  rem; `abs_val(payload)`; emit `prefix + sep + resolved`. Negative
  `package_env_sentinel_no_double_equals` must stay in the new file.
- **Do not** change `abs_val` sentinels, `=/` backup strip, SHADOW
  preserve, or leading-dash preserve.

### E2 — medium if unbound — wrap-path must inspect raw mangled tokens

- **Path/line:** O3 `_extract_gv` at
  `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py:48-62`;
  O3 matcher `nix/optp_out_stable.py:3401-3418`.
- **FACT.** `_extract_gv` skips tokens that are neither split
  `-ghcversion-file` nor `-ghcversion-file=`. Independent wrap-path
  leftover is exactly such a token.
- **Requirement:** failing-first wrap-path test must assert the raw
  `-ghcversion-file/$out…` leftover on parent and its absence after
  O1. Do not copy `_extract_gv` as the only check. Do not edit the
  O3 test file.

### E3 — low — stored wrap_path JSON is summary-only

- **Path:** 042 `probes/reconstruction-probe.json` `wrap_path` object
  has no argv and no live tokens.
- **FACT.** Independent live wrap-path with an O3-shaped temp tree
  confirms the interpretation (`has_mangled` true; relative split
  present; n=2).
- **Remediation:** non-blocking. This review’s live probe is the
  authority. TDD tests must construct their own argv/FS layout.

### E4 — low — `rebase_relative_path_args` still joins rem `=/abs`

- **Path/line:** `nix/optp_out_stable.py:3821-3837`, `:3898-3905`.
- **FACT.** `_rebase_rel_path("=/abs")` is not `isabs`, not sentinel,
  not SHADOW, so it cwd-joins.
- **INFERENCE.** Named wrap-path still works because O3 rebases
  restored attached `$out` `-ghcversion-file=` to split relative
  before FS1 rebase. Other attached flags are not this slice.
- **Requirement:** do not edit `rebase_relative_path_args` here.
  Prefer two-helper wrap (absolutize then stabilize), not a full
  `transform()` Cabal-make run, for the failing-first reds.

### E5 — low — 094800Z SHA pin vs live helper is already stale

- **Path/line:** 094800Z `LIVE_SHA` constant vs live helper SHA-256
  `4b559e2f…`. Behavioral live tests `:43-49` do **not** hash the
  live file.
- **FACT.** Full 094800Z file is green on HEAD (includes pin test of
  evidence blobs, not live helper bytes).
- **Requirement:** do not “fix” the 094800Z SHA pin in this F1 slice.
  041 already held that pin as not an O3 defect.

No other attached-prefix collision finding. O2 remains out of scope.

## Goal 0020 / AC6

**FACT.** AC6 checkboxes remain empty. Subject does not edit
`goals/0020-native-ghc-reproducible-oracle-provenance.md`. Completing
Goal 0020 or checking AC6 from this design, or from later TDD green,
would violate INV-TEST-003. Root frontier remains open. 34 and 88
remain explicitly uncovered.

## Decision

**ACCEPT-WITH-ERRATA.**

Permit, after this review is recorded:

- `design_accepted=true`
- `test_edit_permitted=true` (new failing-first file only)
- `implementation_permitted=true` / `fix_permitted=true` for O1 at
  the attached reconstruction emit only
- `local_no_nix_tdd_permitted=true`

Keep false: `rule14_permitted`, `build_permitted`, `retry_permitted`,
`ac6`, `push`, `root_frontier_closed`.

Implementation must not start in this review.

## Commands run

```
cd oracle/0001/evidence/2026-09-01T042000Z-0020-rev49-c3-fs1-f1-attached-equals-restore-tdd-design
shasum -a 256 -c SHA256SUMS
git rev-parse HEAD
git diff HEAD --stat -- nix tests goals docs/adr
git show aac89ba:nix/optp_out_stable.py | shasum -a 256
python3  # live importlib probe of absolutize + wrap-path + L1 coexist
python3 -m unittest \
  tests.provenance.test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z \
  tests.provenance.test_optp_rts_include_ghcversion_usagefile_039000Z \
  tests.provenance.test_l1_rts_headers_inject_I_134500Z -v
```

No nix-build. No AUTHORIZED. No push. No production/test edits.
