<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 044000Z F1 attached-equals restore TDD implementation

## Mandate

Fresh, cleared-context review of commit
`7edd4e1539e4e0ba8bbdab315b6901287f23a4a1`
(`Restore attached '=' after absolutize remainder peel (F1 O1).`)
against:

1. `Agents.md` INV-TEST-001 / INV-TEST-003 (no oracle/test weakening);
2. Active goal `goals/0020-native-ghc-reproducible-oracle-provenance.md`;
3. Design package
   `oracle/0001/evidence/2026-09-01T042000Z-0020-rev49-c3-fs1-f1-attached-equals-restore-tdd-design/`;
4. Design review
   `oracle/0001/evidence/2026-09-01T043000Z-0020-rev49-c3-fs1-f1-attached-equals-restore-tdd-design-review/`
   (verdict ACCEPT-WITH-ERRATA;
   `design_accepted` / `test_edit_permitted` / `implementation_permitted`
   / `fix_permitted` / `local_no_nix_tdd_permitted` TRUE;
   `rule14` / `build` / `retry` / `ac6` / `push` / `root_frontier_closed`
   FALSE).

Reviewer is not the implementer. Do not trust the writer's summary.
Production, tests, oracles, ADRs, goals, and 042/043 files were not
edited in this pass. No commit, push, AUTHORIZED, nix-build, or
Rule-14. Goal 0020 is not marked complete.

Labels: **FACT**, **INFERENCE**, **HYPOTHESIS**.

Exact named wrap-path surface (043000Z, must not be broadened to 34 or
88):

> attached `-ghcversion-file=/abs` reconstruction must restore `=`;
> wrap-path (absolutize then stabilize) must not leave a mangled `$out` token

O3 199-only surface remains:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

043 errata that this impl must bind:

1. Peel one leading `=` from attached rem, `abs_val(payload)`, emit
   `prefix+sep+resolved`. Do not emit `prefix+'='+abs_val(rem)`
   (sentinel rem `=-` would become `-package-env==-`).
2. Wrap-path tests must inspect raw `-ghcversion-file/$out` leftover
   tokens. O3 `_extract_gv` skips mangled form. Do not edit
   094800Z / L1 / O3 tests.
3. Stored 042 wrap_path JSON is summary-only. Tests must construct
   their own argv/FS.
4. Keep `rebase_relative_path_args` out of this slice.
5. 094800Z `LIVE_SHA` pin is already stale. Do not edit 094800Z.

## Independent checks (performed)

1. **Subject commit identity. FACT.**
   `git rev-parse HEAD` =
   `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1`. Author
   `Moritz Angermann <moritz@zw3rk.com>`. No `Co-authored-by` / LLM
   attribution. Parent =
   `a77270bbcfc5a9803a6f3900fe53188ef7414f43`
   (`Record F1 attached-equals restore TDD design and review (042/043).`).
   Production TDD parents named by the mandate:
   `aac89ba59519eaf65c16e88b0ea1840670eb1875` and
   `8425c8dfd6eebc72b13f9a81e9589976da9500d1`.

2. **Diff scope. FACT.** `git diff --name-status a77270b 7edd4e1`
   changes exactly five paths:

   | path | role |
   | --- | --- |
   | `nix/optp_out_stable.py` | 043 allowlist (production) |
   | `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py` | 043 allowlist (new tests) |
   | `docs/progress/index.html` | expected handoff hygiene |
   | `MANIFEST.json` | expected handoff hygiene |
   | `SHA256SUMS` | expected handoff hygiene |

   `git diff --name-only a77270b 7edd4e1 -- goals docs/adr oracle/expected schemas flake.nix flake.lock sources artifacts state AGENTS.md Agents.md oracle/0001/contract.json oracle/0001/src`
   is empty. `git diff --check` reports no whitespace errors.

   Protected test blobs are identical on parent and subject:

   | path | blob |
   | --- | --- |
   | 094800Z | `070abbe253b2e51639cdd92b5b0bac8171a60190` |
   | O3 039000Z | `6552b94a0f887e49d67f485b315bd600c321707e` |
   | L1 134500Z | `6103840e58e04fd91e8d8490e7c1ffdfe3533201` |

   The new test file is absent on `a77270b`.

3. **Helper identity. FACT.**
   `nix/optp_out_stable.py` SHA-256:

   | rev | sha256 |
   | --- | --- |
   | `a77270b` / `aac89ba` / `8425c8d` | `4b559e2fd0188c5c977500470308f74ef9e52aa0e106c691b9ca4ededda36550` |
   | `7edd4e1` (subject) | `92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302` |

   Nested `abs_val` body hash is identical on parent and subject
   (`10a9c89fed3ae064…`, 1326 bytes). Function-body hashes of
   `rebase_relative_path_args`, `_rebase_rel_path`,
   `_rebase_or_inject_ghcversion_file`, and
   `_maybe_rebase_ghcversion_file_value` are identical. The only new
   nested def is `reattach` inside `absolutize_non_optp_path_args`.

   New test file SHA-256:
   `1aa29fb8bd010a1ad48b7b1486d2508082023e02f7b88166a1c6a669fd6ce78d`
   (10728 bytes). MANIFEST.json and SHA256SUMS match those bytes.

4. **Authorization match. FACT.** Consumed 043000Z named surface
   string is exact. `n_remap_seeds_in_scope` remains 199. Explicit
   noncoverage of **34** minority seeds and **88** stage1 non-hi.
   Goal 0020 AC6 checkboxes at
   `goals/0020-native-ghc-reproducible-oracle-provenance.md:143-146`
   remain empty. This review did not edit the goal. 042 and 043
   `SHA256SUMS` still verify.

5. **O1 reconstruction (live subject). FACT.**
   `absolutize_non_optp_path_args` at
   `nix/optp_out_stable.py:2520`. Attached prefixes `:2533-2546`
   include `-ghcversion-file` at `:2545` (order unchanged). Nested
   `abs_val` at `:2565-2588` is unchanged, including:

   - sentinel `"-"` / `"=-"` (`:2573-2574`);
   - 094800Z `=/` strip (`:2587-2588`).

   New nested `reattach` at `:2591-2600` restores `=` from the
   **original** remainder. Attached emit at `:2651-2658`:

   ```
   if prefix == "-i" and rem in _I_INCLUDE_SHORTHAND_DIRS:
       out.append(attached_i_include(abs_val(rem)))   # original rem
   else:
       payload = rem[1:] if rem.startswith("=") else rem
       out.append(reattach(prefix, rem, abs_val(payload)))
   ```

   This is peel-then-payload, then `prefix+sep+resolved`. It is **not**
   `prefix+'='+abs_val(rem)`. The `-i` shorthand branch still uses
   original remainder (`src`, not `=src`), as DESIGN.md §4 step 2
   required.

6. **Independent reconstruction probe (HEAD vs parent helper). FACT.**
   Loaded both helpers via `importlib`. Results:

   | input | parent `4b559e2f…` | subject `92511ff4…` |
   | --- | --- | --- |
   | `-ghcversion-file=/abs` | `-ghcversion-file/abs` (`=` dropped) | `-ghcversion-file=/abs` (`=` restored; no `/=/`) |
   | split `-ghcversion-file` `/abs` | unchanged | unchanged |
   | `-I/abs` | unchanged | unchanged |
   | `-package-env=-` | `-package-env=-` | `-package-env=-` (not `==-`) |
   | `-foo=/abs` | unchanged | unchanged |
   | `-odir=/abs` / `-hidir=/abs` / `-outputdir=/abs` / `-package-db=/abs` | generic `=` drop | `=` restored |
   | exact `-ghcversion-file` | unchanged | unchanged |
   | already-relative `-ghcversion-file=.p-det-optp-out-stable/…` | cwd-join `…/=.p-det-…` | SHADOW kept with `=` |

   Counterfactual `prefix+'='+abs_val(rem)` with rem `=-` would emit
   `-package-env==-` because `abs_val("=-")` returns `=-`. Live subject
   peels payload `-` first, so the sentinel stays `-package-env=-`.

7. **Wrap-path (absolutize then stabilize). FACT.** Temporary O3-shaped
   layout: `$out` rts-1.0.3 include + regular `ghcversion.h` +
   `package.conf.d`. Attached
   `-ghcversion-file=$out/…/ghcversion.h`. Two-helper wrap only
   (not full `transform()`), matching 043 errata 4.

   - **Parent:** absolutize yields mangled
     `-ghcversion-file/$out/…/ghcversion.h`. Stabilize injects split
     relative SHADOW `-ghcversion-file` **and leaves the mangled
     token**. `n_ghcversion_file_flags = 2`. Raw leftover matches
     `startswith("-ghcversion-file/")`.
   - **Subject:** absolutize restores
     `-ghcversion-file=$out/…/ghcversion.h`. Stabilize rebases to
     **one** split relative SHADOW value. Mangled leftover empty.
     `$out` is absent from ghcversion-file flags.

   O3 matcher `_rebase_or_inject_ghcversion_file`
   (`nix/optp_out_stable.py:3407-3440`) is byte-identical to parent.
   It still accepts split `-ghcversion-file` VALUE and attached
   `-ghcversion-file=VALUE` only (`:3421-3440`). It was **not** taught
   to parse mangled `-ghcversion-file/abs`.

8. **Transform order unchanged. FACT.** When `out_files` is non-empty
   and (`shadow_exec` or `branch == "cabal_make"`):
   `absolutize_non_optp_path_args` then
   `stabilize_out_rooted_includes_and_outdirs`
   (`nix/optp_out_stable.py:4059-4065`). Named TDD wrap is those two
   helpers.

9. **`rebase_relative_path_args` out of slice. FACT.** Emit remains
   `prefix + _rebase_rel_path(rem)` at `:3920-3922`. Independent
   probe on **both** helpers: attached
   `-ghcversion-file=/abs` still cwd-joins rem `=/abs` through
   `_rebase_rel_path` (`:3841-3856`) because `os.path.isabs("=/abs")`
   is false. Function body is unchanged. Not this slice.

10. **Parent red. FACT.** Copied subject test file + parent helper
    into an isolated temp tree (`ROOT` resolved to that tree). Command:

    ```
    python3 -m unittest tests.provenance.test_optp_f1_attached_equals_restore_042000Z -v
    ```

    Result: **13 tests, 8 FAIL, 5 OK, 0.041s**. Named reds fail:

    - `test_failing_first_absolutize_restores_equals_on_attached_abs_ghcversion_file`
      — live token is `-ghcversion-file/abs` (no `=`).
    - `test_failing_first_wrap_path_leaves_no_mangled_out_ghcversion_token`
      — leftover is raw `-ghcversion-file/$out/…/ghcversion.h`.

    Adjacent reds also fail on parent: SHADOW-relative attached,
    unrelated attached restore, wrap-path single relative, L1 leftover,
    non-`$out` attached form, equal-length leftover. Tests that must
    stay green on parent do: split form, `-I/abs`, sentinel, foreign
    `-foo=`, comment latch.

11. **Specified unit tests on subject. FACT.** Command (no nix-build):

    ```
    python3 -m unittest \
      tests.provenance.test_optp_f1_attached_equals_restore_042000Z \
      tests.provenance.test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z \
      tests.provenance.test_optp_rts_include_ghcversion_usagefile_039000Z \
      tests.provenance.test_l1_rts_headers_inject_I_134500Z -v
    ```

    Result: **41 tests, 0.171s, OK** (13 F1 + 5 094800Z + 16 O3 + 7 L1).
    `python3 -m py_compile` of the two allowlisted files succeeded.
    Wall time is inside the 042 budget (soft 60 s / hard 180 s).

12. **INV-TEST-001 / INV-TEST-003. FACT.** The subject does not edit
    `oracle/expected/`, Goal 0020 acceptance-criteria text, accepted
    ADRs, or 094800Z / L1 / O3 test expectations. New tests assert
    restored `=` and absence of raw `-ghcversion-file/` leftovers.
    They do not relax prior oracles, thresholds, or 094800Z
    behavioral asserts (`GHCV` present and `/=/` absent at
    `tests/provenance/test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z.py:43-49`).
    Restoring `=` still satisfies those two asserts. Sentinel test
    at `:58-62` still requires `-package-env=-`.

13. **043 errata binding.**

    | # | 043 erratum | Disposition |
    | --- | --- | --- |
    | 1 | peel payload then `abs_val`; do not `prefix+'='+abs_val(rem)` | **Bound.** Call site peels (`:2657-2658`). `reattach` uses original rem for sep (`:2598-2600`). Sentinel test `:211-216`. Live `-package-env=-` not `==-`. `abs_val` sentinels / `=/` strip / SHADOW / leading-dash unchanged. |
    | 2 | wrap-path inspects raw `-ghcversion-file/$out` leftovers; do not use O3 `_extract_gv` alone; do not edit 094800Z/L1/O3 | **Bound.** `_mangled_gv_tokens` at `:39-41` is `startswith("-ghcversion-file/")`. Parent red leftover is exactly that form. 094800Z/L1/O3 blobs identical. |
    | 3 | stored 042 wrap_path JSON is summary-only; tests construct argv/FS | **Bound.** Tests build temp `$out` trees (`:78-93`, `:105-123`, `:139-161`). This review's live wrap-path is independent authority. |
    | 4 | keep `rebase_relative_path_args` out of slice; prefer two-helper wrap | **Bound.** Function hash identical. `_wrap` is absolutize then stabilize (`:87-93`), not `transform()`. |
    | 5 | do not edit 094800Z SHA pin | **Bound.** Blob identical. Behavioral 094800Z tests green. Pin still hashes evidence `proposed_optp_out_stable.py`, not live helper bytes. |

14. **Test matrix vs 042 design. FACT.** Present in
    `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py`:

    - failing-first absolutize restore (`:95-103`);
    - failing-first wrap-path leftover (`:105-123`);
    - split form unchanged (`:125-129`);
    - already-relative attached SHADOW kept with `=` (`:131-137`);
    - wrap-path one relative ghcversion-file + O3 `-I` (`:139-161`);
    - L1 coexist on wrap-path (`:163-190`);
    - `-I/abs` no-equals unchanged (`:192-195`);
    - unrelated attached `-odir=` / `-hidir=` / `-package-db=` restore (`:197-209`);
    - sentinel no `==-` (`:211-216`);
    - foreign `-foo=/abs` unchanged (`:218-221`);
    - non-`$out` attached restored and not rewritten by O3 (`:223-243`);
    - equal-length `$out` wrap-path string equality (`:245-274`);
    - module docstring names 34 / 88 / Not AC6 (`:12-13`, `:276-280`).

    DESIGN.md §5.3.5 (lone exact prefix `-ghcversion-file` is not
    attached payload) is **not** a named test. Independent probe
    shows the `len(arg) > len(prefix)` guard leaves that token
    unchanged on parent and subject. `design.json`
    `negative_boundary_tests` does not list it.

15. **Hygiene. FACT.** Progress page at subject says F1 TDD green,
    Rule-14 false, AC6 false, frontier open, and holds for this
    review. It does not mark Goal 0020 complete. SPDX Apache-2.0 is
    on the new test file (`:2`) and the helper header (`:2`).

16. **Pre-existing `test_live_maps_separate_i_isrc_to_src`. FACT /
    not this slice.**
    `tests/provenance/test_optp_stage2_cabal_syntax_h2010_include_isrc_shorthand_101500Z.py:38-43`
    expects `len(out)==2` for `["-i", "-isrc", "--make"]`. Live
    `absolutize` on **parent and subject** returns **len=3**:
    `['-i', '-i/…/Cabal-syntax/src', '--make']`. The F1 emit change
    is not on the separate `-i` DIR path (`:2615-2637`). Same length
    on both helpers. Not an F1 regression.

## Implementation assessment

O1 is the single reconstruction emit in
`absolutize_non_optp_path_args`:

- peel one leading `=` from attached remainder;
- `abs_val(payload)` with unchanged sentinels / `=/` backup strip /
  SHADOW preserve;
- rebuild `prefix + sep + resolved`;
- `-i` shorthand still matches original remainder;
- O3 matcher unchanged (no mangled-token parser);
- attached prefix order unchanged;
- `rebase_relative_path_args` unchanged.

On the designed two-helper wrap-path, parent leftover is gone and
O3 rebases restored attached `$out` `-ghcversion-file=` to one split
relative SHADOW token. L1 `-I` still injects beside O3.

**INFERENCE.** Local unit TDD for the named wrap-path leftover is
complete enough to accept the allowlisted edit. It is **not**
evidence that a live Nix realization will equalize the 199 `.hi`
files. Full `transform()` is not in this suite (043 asked for
two-helper wrap). TDD green is not Rule-14 permission.

**FACT.** This review does not implement, does not nix-build, and
does not write AUTHORIZED.

## Findings

No critical or high finding on the allowlisted TDD surface.

### F1 — low — noncoverage latch is comment-level

- **Path/line:**
  `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py:12-13,276-280`.
- **FACT.** `test_explicit_noncoverage_comment_in_module` only asserts
  the substrings `34`, `88`, and `Not AC6` appear in the test file.
- **INFERENCE.** Adequate as a documentation latch for 042/043
  explicit noncoverage. It is not behavioral coverage of those
  channels and must not be read as such.

### F2 — low — `rebase_relative_path_args` still joins rem `=/abs`

- **Path/line:** `nix/optp_out_stable.py:3841-3856`, `:3920-3922`.
- **FACT.** `_rebase_rel_path("=/abs")` is not `isabs`, not sentinel,
  not SHADOW, so it cwd-joins. Identical on parent and subject.
- **INFERENCE.** Named wrap-path still works because O3 rebases
  restored attached `$out` `-ghcversion-file=` to split relative
  **before** FS1 rebase (`stabilize_out_rooted_haskell_sources`
  `:3950`). Other attached flags are not this slice.
- **Requirement:** do not edit `rebase_relative_path_args` here.
  Keep Rule-14 closed.

### F3 — low — DESIGN.md §5.3.5 exact-prefix test is absent

- **Path/line:** DESIGN.md §5.3.5 vs new test file; live guard
  `nix/optp_out_stable.py:2652` (`len(arg) > len(prefix)`).
- **FACT.** Lone `-ghcversion-file` is unchanged on parent and
  subject. Split form is tested (`:125-129`). `design.json` named
  negatives do not include the lone prefix.
- **INFERENCE.** Non-blocking gap vs DESIGN.md prose. Not a
  reconstruction defect.

### F4 — low / not this slice — 101500Z `len==3` vs expected `2`

- **Path/line:**
  `tests/provenance/test_optp_stage2_cabal_syntax_h2010_include_isrc_shorthand_101500Z.py:38-43`.
- **FACT.** Parent and subject helpers both emit three tokens for
  `["-i", "-isrc", "--make"]`. The F1 attached reconstruction is not
  on that path.
- **INFERENCE.** Pre-existing. Do not treat as an F1 regression. Do
  not edit 101500Z in this slice.

### F5 — low / not this slice — 094800Z SHA pin remains stale

- **Path/line:** 094800Z `LIVE_SHA` vs live helper SHA-256
  `92511ff4…`. Behavioral live tests `:43-49` do **not** hash the
  live file.
- **FACT.** Full 094800Z file is green on the subject (pin test of
  evidence blobs, not live helper bytes). Blob unchanged.
- **Requirement:** do not “fix” the 094800Z SHA pin in this F1 slice.

No attached-prefix reordering. O3 was not taught to parse mangled
tokens. No `prefix+'='+abs_val(rem)` emit.

## Goal 0020 / AC6

**FACT.** AC6 checkboxes remain empty. Subject does not edit
`goals/0020-native-ghc-reproducible-oracle-provenance.md`. Completing
Goal 0020 or checking AC6 from this TDD green would violate
INV-TEST-003. Root frontier remains open. 34 and 88 remain
explicitly uncovered. 199-only O3 surface is unchanged.

## Decision

| bit | value |
| --- | --- |
| `impl_accepted` | **true** |
| `tests_accepted` | **true** |
| `allowlist_honored` | **true** (plus expected hygiene) |
| `errata_bound` | **true** (043 errata 1–5) |
| `design_surface_honored` | **true** |
| `exact_named_surface` | quote above |
| `n_remap_seeds_in_scope` | 199 |
| `explicit_noncoverage` | 34 minority; 88 stage1 non-hi |
| `rule14_permitted` | **false** (TDD green is not Rule-14) |
| `build_permitted` | **false** |
| `retry_permitted` | **false** |
| `first_realization_permitted` | **false** |
| `ac6` | **false** |
| `push` | **false** |
| `root_frontier_closed` | **false** |

## Verdict

**ACCEPT-WITH-ERRATA.** Accept the allowlisted local-no-Nix F1 O1 TDD
implementation as matching the 042/043 design on attached
reconstruction and two-helper wrap-path. Do not open Rule-14, do not
nix-build from this review, do not claim AC6, do not push, and do
not close the root frontier. Success of these units does not cover
the 34 minorities or 88 stage1 non-hi channels.

## Commands run

```
git rev-parse HEAD
git log -1 --format=fuller 7edd4e1539e4e0ba8bbdab315b6901287f23a4a1
git diff --stat --name-status --check \
  a77270bbcfc5a9803a6f3900fe53188ef7414f43 \
  7edd4e1539e4e0ba8bbdab315b6901287f23a4a1
git diff --name-only a77270b 7edd4e1 -- goals docs/adr oracle/expected \
  schemas flake.nix flake.lock sources artifacts state AGENTS.md Agents.md
python3 -m py_compile nix/optp_out_stable.py \
  tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py
python3 -m unittest \
  tests.provenance.test_optp_f1_attached_equals_restore_042000Z \
  tests.provenance.test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z \
  tests.provenance.test_optp_rts_include_ghcversion_usagefile_039000Z \
  tests.provenance.test_l1_rts_headers_inject_I_134500Z -v
# parent red: isolated temp tree with a77270b helper + subject tests
python3  # live importlib probe HEAD vs parent: reconstruction, wrap-path,
         # sentinel, rebase join, 101500Z len=3
```

No nix-build. No AUTHORIZED. No push. No production/test edits in
this review.
