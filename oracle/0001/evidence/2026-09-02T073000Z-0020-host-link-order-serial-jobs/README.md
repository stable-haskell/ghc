<!-- SPDX-License-Identifier: Apache-2.0 -->
# Host `--make` link-order determinism: extend C3 serial-jobs coercion to host link invocations

Bounded, test-driven fix for a proven, experimentally-demonstrated defect:
GHC's `--make` links executables in **compile-completion order**, not
source/module order, and `cabal.project.common` forces `-j` on every host
GHC invocation, so under `-j` the link order — and the linked executable's
bytes — is a scheduling race.

Labels below follow `INV-TEST-002`: **FACT** (verified directly against a
file, source excerpt, or command output cited), **INFERENCE** (follows
deductively from stated FACTs), **HYPOTHESIS** (plausible, not verified
here), **DECISION** (the choice made and why).

## 0. Scope and the Revision-49 freeze

`agent-scratch/2026-09-02-reproducibility-recovery-plan/PLAN.md` froze
`nix/optp_out_stable.py` at Revision 49 pending Phase 1's report (that
freeze concerns the `$out`-shadowing machinery: Rev 42-49 shadow
materializers, T1 `.drv`-parse normalization, the `eeee` placeholder, FS1
source-argv relativization, O3 rts include). Phase 1 has since reported
(`oracle/0001/evidence/2026-09-01T*` gates; `PLAN.md` §1 row 4). **DECISION**
(recorded here per the task brief, not silently assumed): this change is a
deliberate, narrow exception to that freeze. It touches a different
subsystem — job-count coercion inside `finalize_ghc_argv` — reuses the
existing `coerce_bootstrap_serial_jobs` (C3) mechanism verbatim, and does
not add, edit, or remove any `$out`-shadowing code path. No `Revision 50`
log entry was added to the module docstring; the docstring's revision log
is left exactly as Revision 49 left it. This is recorded explicitly rather
than either silently treating the file as unfrozen or refusing to touch it.

## 1. The defect (root cause, given by the task; re-cited here for the record)

**FACT** (source lines named in the task brief; re-verified against the
GHC excerpts already committed under `oracle/0001/evidence/*/sources/`
and, for the mode-default fact in §2.1, against the live pinned source
tree directly):
- `GHC/Driver/Pipeline.hs:413` `hptCollectObjects` collects link inputs
  from the Home Package Table **unsorted**.
- `GHC/Unit/Home/PackageTable.hs:245-249` is a bare `foldr` over the HPT,
  whose iteration order is **insertion order** — modules are inserted as
  they finish compiling, i.e. **compile-completion order**, not any fixed
  source/dependency order.
- `cabal.project.common`: `program-options: ghc-options: -fhide-source-paths -j`
  — every host GHC invocation this build runs gets a bare `-j`.

**FACT** (demonstrated experimentally, `agent-scratch/2026-09-02-linkorder-experiment/CONCLUSION.json`,
out of scope for this commit but cited for provenance — not modified,
not re-run here): on a 3-module fixture with the live oracle compiler,
`-j` produced 2 distinct link orders and 20 distinct SHA-256 hashes over
20 runs; `-j1` produced 1 order and 1 hash over 20 runs;
`-fobject-determinism` does not fix the order race (still 2 orders in 5
further `-j` runs).

**FACT** (`agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json`
`DECISIVE_ANSWER`, out of scope, not modified/re-run here): in the real
build, all 8,047 `.o`/`.a` files are byte-identical across two
realizations; only the three statically-linked executables (`ghc`, `hpc`,
`hsc2hs`) differ. **INFERENCE** (already drawn in that package, restated
here because it directly motivates the predicate's `-o`-required bound):
the nondeterminism is downstream of code generation, at the `ld64` link
step, not in the compiler or in library archiving.

**FACT** (`nix/optp_out_stable.py`, prior to this change):
`coerce_bootstrap_serial_jobs` (C3, `oracle/0001/evidence/2026-08-31T02*`)
was applied in `ghc_argv_after_transform`'s `finalize_ghc_argv` **only**
when `inject_object_determinism` is `False` (the bootstrap 9.8.4 compiler
path). The host 9.14 path (`inject_object_determinism=True`) returned
`args` unchanged regardless of shape — the host compiler, which links
`ghc-bin`, `hpc`, and `hsc2hs`, kept `-j` unconditionally. That is the gap
this change closes.

## 2. The fix

`nix/optp_out_stable.py`:

- New pure predicate `is_host_make_link_invocation(argv: list[str]) -> bool`
  (added directly after `coerce_bootstrap_serial_jobs`, ~line 411).
- `finalize_ghc_argv` (inside `ghc_argv_after_transform`) extended: when
  `inject_object_determinism` is `True` (host path) **and**
  `is_host_make_link_invocation(args)` is `True`, it now also calls
  `coerce_bootstrap_serial_jobs(args)` — the exact same C3 function the
  bootstrap path already uses, per the task's "prefer reusing
  `coerce_bootstrap_serial_jobs` over writing a parallel implementation."
  All other host invocations (the vast majority: boot library `--make`
  builds with no single `-o` executable) are returned unchanged, exactly
  as before.
- New diagnostic-only trace, `host_link_serial_jobs_trace_emit` /
  `HOST_LINK_SERIAL_JOBS_TRACE_PREFIX = "OptPHostLinkSerialJobsTrace v1"`.
  **[updated 2026-09-02T090000Z: this was originally gated behind
  `GHC_JVM_OPTP_CAPTURE_HOST_LINK_SERIAL_JOBS_TRACE=1` ("off by default,
  zero cost otherwise"), as this paragraph first said. It is now emitted
  UNCONDITIONALLY, with that env gate removed.** This line is the proof
  obligation for the C3-HOST-LINK class: `-j1` is deterministic by
  construction only if the link pass actually received it, and a lucky
  `-j` run is byte-identical to a correct `-j1` run — an env-gated proof
  the recipe never enables is no proof at all, and the recipe never set
  that variable, so the original gate was unfalsifiable in practice. The
  emitted line's content (`o=<target>`, `jobs_before`, `jobs_after`) is
  fully deterministic, so emitting it unconditionally cannot perturb
  reproducibility; Cabal captures it into `$out/stage*/logs/**` like every
  other build-time log line, where a harvest step can read it. `jobs_after`
  is read from the argv object actually returned to the caller after
  coercion, never from the `BOOTSTRAP_SERIAL_JOBS` constant — an earlier
  version read the constant, which would have printed `jobs_after=-j1`
  whether or not the coercion actually ran, making the line a *claim*
  rather than an *observation*; an adversarial review caught this and it
  was corrected in the same change that removed the env gate.] It prints one
  line per matching invocation recording the `-o` target and the job flags
  before/after coercion, so a future real build's log is independently
  greppable for proof that `-j1` actually reached every executable link
  pass — a matching output hash alone does not prove that, since a lucky
  `-j` run can coincidentally match. §5 records why this exists and its
  scope.

### 2.1 The exact predicate, and why (corrected; see §3.1 for the correction)

```python
_HOST_LINK_ALWAYS_EXCLUDE = frozenset({"-no-link", "-shared"})

def is_host_make_link_invocation(argv: list[str]) -> bool:
    if any(tok in _HOST_LINK_ALWAYS_EXCLUDE for tok in argv):
        return False
    other_primary_mode_tokens = mode_token_set() - {"--make"}
    if any(tok in other_primary_mode_tokens for tok in argv):
        return False
    return any(argv[i] == "-o" and i + 1 < len(argv) for i in range(len(argv)))
```

Operates on the **already response-file-expanded** argv — the same argv
`finalize_ghc_argv` always receives. `transform()`'s first line is
`expanded = expand_response(argv)`, and every non-passthrough path builds
`argv_out` from that expansion before `finalize_ghc_argv(argv_out)` is
ever called; this is unconditional, independent of whether the caller's
original invocation used an `@rsp` token (`had_response_file`). This is
the same structural guarantee the pre-existing C3 bootstrap coercion has
always relied on. §4.2 records the direct on-disk-`@rsp` test added to
prove this rather than rely on the structural argument alone.

Three conditions, each load-bearing:

1. **Make-mode: the literal `--make` token is present, OR no primary-mode
   flag at all is present.** **FACT**, verified directly against the
   pinned source tree present on this host,
   `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/ghc/GHC/Driver/Session/Mode.hs`
   (`nix eval --raw .#native-ghc` sources this drv; `PLAN.md` §1 row 2
   already cites this exact store path as `= drv src`), `parseModeFlags`,
   lines 183-188:
   ```haskell
   parseModeFlags args = do
     ((leftover, errs1, warns), (mModeFlag, units, errs2, flags')) <-
           processCmdLineP mode_flags (Nothing, [], [], []) args
     let mode = case mModeFlag of
                Nothing     -> doMakeMode
                Just (m, _) -> m
   ```
   An argv with **no** primary-mode flag at all (`mModeFlag = Nothing`)
   defaults to `doMakeMode`. `isCompManagerMode DoMake = True` and
   `isLinkMode DoMake = True` (same file, lines 168-176) — a mode-less
   invocation goes through the exact same HPT-based compile-and-link path
   an explicit `--make` selects; it is squarely inside the defect
   surface, not outside it. "No primary-mode flag present" is tested via
   `mode_token_set()`, the full `mode_flags` CLI vocabulary already
   defined and used elsewhere in this file
   (`--make`/`-c`/`-M`/`-E`/`-C`/`-S`/`--run`/`-unit`/`--backpack`/
   `--interactive`/`--abi-hash`/`-e`/`--frontend` plus the
   help/version/`--print-*`/query family), with `"--make"` itself removed
   from the "other flag present" check. Any other explicit primary-mode
   flag (`-c`/`-M`/`-E`/`-C`/`-S`/`--interactive`/`-e`/`--abi-hash`/
   `--run`/…) still excludes — `test_mode_less_still_excludes_other_explicit_modes`
   pins this. `-c` specifically never actually links regardless of
   whether `--make` also appears: the same file's `setMode` merge (around
   line 277) documents `-- -c/--make are allowed together, and mean
   --make -no-link`.
2. **A separate `-o <path>` present** (`Session.hs`: `"o"` is `SepArg`,
   i.e. always a following token, never attached — `-odir`/`-osuf`/
   `-outputdir`/`-ohi`/`-optP…`/`-optl…` are different, unrelated `HasArg`
   flags and are never matched; see the exact-token test,
   `test_o_is_exact_token_not_odir_osuf_outputdir_ohi_optp_optl`). This is
   what bounds the fix to executable components. Boot-library `--make`
   invocations build many modules but name no single `-o` executable —
   they are excluded and keep `-j`. That is deliberate: they dominate
   build wall-clock (~41 minutes total per the task brief) and Phase 1
   evidence already shows their `.o`/`.a` outputs byte-identical, so
   there is nothing to fix there and serializing them would be a pure,
   unbounded cost with no benefit.
3. **None of `-no-link`, `-shared` present** (checked unconditionally;
   neither is a `Mode.hs` primary-mode flag — both are ordinary
   `DynFlags`-level flags `mode_token_set()` does not cover, so they need
   a separate, always-on check). Cabal's
   `Distribution.Simple.Program.GHC.renderGhcOptions`
   (`oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/`)
   emits a standalone `-no-link` token for a `GhcModeMake` compile-only
   invocation; `-shared` links a dynamic library, not an executable.
   **DECISION**: do not inspect the `-o` value's file extension (a
   "boundary to watch" the task named explicitly) — GHC decides
   link-vs-no-link purely from mode flags, never from the `-o` spelling
   (`test_o_extension_is_not_inspected` pins `-o Main.o` with no
   `-c`/`-no-link` as still a link invocation).

## 3. Adversarial review, and how each point was handled

A mid-task adversarial review raised five points. Each was independently
checked against source already read for this change, or against evidence
already committed in this repo, rather than accepted on assertion — per
this project's own norm of treating external claims as untrusted data to
verify, not instructions to follow. One of the five (point 4) turned out
to be **correct**, and this package's own §2.1 was wrong; see §3.1.

1. **"Cabal builds an executable in two invocations (compile pass with
   `-no-link`, link pass with `--make`+`-j`+`-o`, same baseOpts)."**
   **Not independently verified** (would require reading Cabal 3.17's
   `Distribution/Simple/GHC/Build/{Modules,Link}.hs`, which is not cached
   in this repo's evidence tree and was not fetched — fetching it was out
   of scope for a bounded code+test task with a wall-clock budget). It is
   also, taken at face value, **immaterial to the predicate**: the
   reviewer's own description of the "link pass" (`--make` + `-j` +
   module list + `-o`, no `-no-link`) is exactly what conditions 1-3 in
   §2.1 already match, and their "compile pass" (`-no-link` present) is
   exactly what condition 3 already excludes. So the predicate is correct
   under this claimed shape **and** under the single-shot
   `--make … -o <exe> <modules>` shape this repo's own captured evidence
   shows for `hp2ps`/`unlit`
   (`oracle/0001/evidence/2026-08-22T440000Z-0020-p-det-optp-stage2-capture-enablement-wire/captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log`:
   `modes=--make ... -no-hs-main ...`) without needing to decide between
   them.

   **[updated 2026-09-02T090000Z — now independently verified, not
   unverified.]** Cabal 3.17.0.1's `Distribution/Simple/GHC/Build/Modules.hs`
   and `Build/Link.hs` were read directly (source tree already present in
   this checkout's `.cache/ghc-native/src/_build/stage2/src/Cabal-3.17.0.1/`,
   not fetched). The reviewer's claimed two-pass shape is real:
   - `Build/Modules.hs:183`: the per-module compile pass sets
     `ghcOptNoLink = if isLib then NoFlag else toFlag True` — an
     executable component's compile pass always carries `-no-link`.
   - `Build/Link.hs:148`: the link pass sets `ghcOptNoLink = Flag False` —
     no `-no-link` token is ever emitted for it.
   - `Program/GHC.hs` (`renderGhcOptions`) renders both passes as
     `--make` (line 760, `Just GhcModeMake -> ["--make"]`) with the module
     list and `-j` (from `ghcOptNumJobs`/`baseOpts`, shared between the two
     `GhcOptions` records both passes build from), and the `-no-link` token
     conditionally at line 767 (`["-no-link" | flagBool ghcOptNoLink]`,
     directly downstream of the two `ghcOptNoLink` settings above), with
     `-o` emitted at line 967 (`concat [["-o", u out] | out <- flag
     ghcOptOutputFile]`) only for the link pass's `GhcOptions` (the compile
     pass's does not set `ghcOptOutputFile`).
   - This confirms the reviewer's point precisely: `-no-link` is the
     **only** token that distinguishes the two passes' rendered argv — both
     carry `--make`, both carry `-j`, both carry the same module list; the
     compile pass additionally carries `-no-link` and no `-o`, the link
     pass carries `-o` and no `-no-link`. This is exactly why
     `is_host_make_link_invocation`'s condition 3 (§2.1, "none of
     `-no-link`, `-shared` present") is unconditional and load-bearing
     rather than a redundant belt-and-braces check: it is the one
     structural signal that actually separates the two Cabal-generated
     invocations from each other.
   - Corroborated against a realized build's own output, not just source:
     `$out/stage2/logs/host/aarch64-apple-darwin/ghc-bin-9.14-ghc` shows
     two distinct `--make` runs against the same module list — a compile
     pass ending `[10 of 10] Compiling Main` followed by a fresh
     `--make` process whose output is `[1 of 10] … [10 of 10] Compiling
     Main` then `[11 of 11] Linking` — i.e. the link pass recompiles
     nothing (every module is already up to date) and immediately links,
     matching the `-no-link`-then-no-`-no-link` shape read from source.
   - Taken together with the immateriality argument already in this
     point (the predicate matches this shape whether or not it is the
     literal one Cabal uses), this closes the "not independently
     verified" gap the review raised: the two-pass shape is now a
     verified fact, not an unverified-but-immaterial assumption.
2. **"The predicate must run on the expanded argv, not raw `user_argv`,
   or it will never fire."** **Verified incorrect for this
   implementation** by direct source reading: `transform()`'s first line
   is `expanded = expand_response(argv)`, and `finalize_ghc_argv` (in the
   non-passthrough branch, the only branch relevant to a `--make` link
   invocation) is called on `argv_out = list(result.argv)`, built from
   that expansion — never on raw `user_argv`. This is the same guarantee
   the pre-existing, already-shipped C3 bootstrap coercion has always
   relied on. The review's suggested **test** was still adopted as
   additional, direct (not just structural) proof:
   `test_host_make_link_input_at_rsp_file_on_disk_still_coerces` writes a
   real `@path.rsp` file to disk and passes only the `@`-token as
   `user_argv`, confirming `-j`/`-o`/`--make` living inside it are still
   read via `expand_response` and correctly coerced.
3. **"Exact `-o` token; never `-odir`/`-osuf`/`-outputdir`/`-ohi`/
   `-optP…`/`-optl…`."** Already true of the implementation (`argv[i] ==
   "-o"`, exact string equality). Adopted the suggested negative test,
   `test_o_is_exact_token_not_odir_osuf_outputdir_ohi_optp_optl`.
4. **"Make-mode = `--make` present OR no mode flag at all."** Initially
   rejected here, then **corrected and adopted** after a second round —
   see §3.1. The initial rejection cited the wrong source excerpt; the
   review's claim was right.
5. **"Emit a trace proving `-j1` reached each link pass; a matching hash
   alone is not proof."** Adopted, within this task's guardrails (no live
   build was run or is claimed here — that guardrail forbids it). Added
   `host_link_serial_jobs_trace_emit`, gated behind its own env var,
   following the existing `OptP*Trace v1` line-format convention in this
   file (simplified to an immediate `print`, not the buffered
   list-then-`flush()`-in-`main()` pattern the other traces use, to avoid
   touching `main()`'s existing, intricate exception-path flush wiring —
   consistent with the review's own "confine the change to
   `finalize_ghc_argv` plus one pure predicate" scope instruction).
   Covered by `HostLinkSerialJobsTraceTests` (§4.3).

Two citations from the review's first pass (`GHC/Types/Unique/DFM.hs:338-344`,
`GHC/Driver/Make.hs:1081-1087`) are noted but **not independently
verified** here and are not relied upon by anything in this package.

### 3.1 Self-correction: the `--make`-only predicate was wrong

**What happened.** This package's first version excluded a mode-less argv
(no `--make`, no `-c`, just `-o` and sources) from
`is_host_make_link_invocation`, citing a comment on the `PostLoadMode`
data declaration in an evidence-tree excerpt
(`oracle/0001/evidence/2026-08-22T240000Z-0020-p-det-optp-abi-hash/sources/GHC.Driver.Session.Mode.DoAbiHash.hs`):
`"StopBefore StopLn is the default"`, read as "no mode flag → OneShot, not
CompManager". A second review round challenged this and cited
`GHC/Driver/Session/Mode.hs:183-188` `parseModeFlags` directly.

**Verification, not deference.** Per this project's own norm (and
per `AGENTS.md`'s "never speculate about root causes; investigate and
verify first"), the claim was checked against the actual pinned source
tree on this host rather than accepted on either side's say-so:

```
$ find /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source -path "*GHC/Driver/Session/Mode.hs"
/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/ghc/GHC/Driver/Session/Mode.hs
$ sed -n '178,188p' .../GHC/Driver/Session/Mode.hs
parseModeFlags args = do
  ((leftover, errs1, warns), (mModeFlag, units, errs2, flags')) <-
        processCmdLineP mode_flags (Nothing, [], [], []) args
  let mode = case mModeFlag of
             Nothing     -> doMakeMode
             Just (m, _) -> m
```

**FACT**, confirmed directly: no primary-mode flag defaults to
`doMakeMode`. The evidence-tree excerpt's comment
(`"-- StopBefore StopLn is the default"`) is attached to the `StopBefore
StopPhase` **constructor** in the `PostLoadMode` data declaration
(`Mode.hs:84-96`) — it documents that constructor's own default
`StopPhase` field value, and is unrelated to what mode a mode-less
command line resolves to. Conflating the two was a misreading of a
derived excerpt rather than the primary source itself; re-reading
`Mode.hs:159-173` (`isLinkMode`/`isCompManagerMode`, both `True` for
`DoMake`) closes the question fully: a mode-less link-shaped invocation
is exactly as vulnerable to the compile-completion HPT order race as an
explicit `--make` one.

**Correction applied.**
- `is_host_make_link_invocation`: condition 1 changed from "literal
  `--make` present" to "`--make` present, or no primary-mode flag present
  at all" (§2.1), reusing the already-existing `mode_token_set()` helper
  (the same full `mode_flags` CLI vocabulary used elsewhere in this file)
  rather than inventing a parallel set.
- Docstring rewritten to cite `Mode.hs:183-188` directly (primary source,
  with the exact store path) instead of the derived excerpt, and to state
  the corrected reasoning.
- Two now-obsolete tests fixed: the predicate-level
  `test_implicit_make_o_present_is_not_link` (asserted `False` for the
  mode-less case) was removed as a straight duplicate of the new,
  corrected `test_mode_less_argv_with_o_is_link_per_parseModeFlags_default`
  (same argv, corrected assertion, primary-source citation in its
  docstring); the end-to-end
  `test_host_implicit_make_with_o_untouched` was rewritten to
  `test_host_mode_less_with_o_coerces_end_to_end` asserting the corrected
  behavior. This is **not** the test-weakening `INV-TEST-003` forbids:
  both tests encoded a factually wrong claim about GHC's own semantics,
  verified wrong against the primary pinned source, not "weakened after
  observing a failure to make a gate pass" against a correctness property
  that still holds.
- A new negative test, `test_mode_less_still_excludes_other_explicit_modes`,
  confirms the broadened rule does not over-broaden: `-M`/`-E`/`-C`/`-S`/
  `--interactive`/`--abi-hash`/`--run` each still exclude even without a
  literal `--make`, since `mode_token_set() - {"--make"}` still contains
  them.

**Practical impact, per the review's own note (independently plausible,
not separately re-verified here): none for the current build.** Cabal's
`renderGhcOptions` (already cited in §2.1/§1) renders `GhcModeMake` as an
explicit `"--make"` token, so today's actual host invocations hit the
same branch under either reading. The correction matters for
**robustness**: the narrow version had no safety margin against any
invocation that ever omits the mode flag, and the false comment would
have misled the next reader of this file.

## 4. Method — strict TDD

### 4.1 RED, round 1 (`logs/RED.log`)

`tests/provenance/test_optp_stage2_host_link_serial_jobs_073000Z.py`
written first, run before any production change. **FACT**: 24 tests, 10
errors (`AttributeError: module ... has no attribute
'is_host_make_link_invocation'` — the predicate did not exist yet) and 6
failures (the core coercion behavior: `-j`/`-j8`/`-j=4` not stripped for a
host `--make -o` link invocation; the flag-order-independent case; the
`had_response_file=True` output-rsp case; the "link invocation with no
`-j` still gets `-j1`" case). 8 tests already passed — these are the
negative/boundary cases (`-c` untouched, `-no-link` untouched, `-shared`
untouched, mode-less-with-`-o` untouched under the *then*-current, later
corrected, understanding, non-link-no-`-j` untouched) that are true of
the *unfixed* code by construction (it does nothing on the host path),
captured here as the "adjacent negative" half of the failing-first
requirement.

### 4.2 GREEN, round 1 (`logs/GREEN.log`)

`is_host_make_link_invocation` added (require-literal-`--make` version);
`finalize_ghc_argv` extended to call it and reuse
`coerce_bootstrap_serial_jobs`. All 24 tests passed after one test-only
fix (`test_host_make_link_rsp_contains_j1_not_j` initially asserted the
wrong output-argv length — it forgot the host path always prepends
`-fobject-determinism`; corrected to assert the OBJDET-then-`@rsp` shape,
not a production-code change). Six further tests were added after GREEN,
in response to the adversarial review's first pass (§3 points 2, 3, 5):
the exact-token negatives, the on-disk-`@rsp` input test, and the
trace-emission tests (`HostLinkSerialJobsTraceTests`, 4 tests). These
were **not** independently proven to fail first — the exact-token test
exercises already-correct behavior (verified immediately passing), and
the trace tests exercise a small purely-additive diagnostic function
written just before its own tests, a deviation from strict TDD recorded
here rather than left unstated. State at the end of round 1: 30/30 tests
pass (`logs/GREEN.log`).

### 4.3 RED, round 2 — the mode-less correction (`logs/RED-correction-mode-less.log`)

Per §3.1, a new failing-first test was added **before** touching
production code again:
`test_mode_less_argv_with_o_is_link_per_parseModeFlags_default`
(`HostLinkPredicateTests`), asserting `is_host_make_link_invocation(["-j",
"-o", "prog", "Main.hs"])` is `True`. **FACT**: run in isolation against
the still-unfixed (require-literal-`--make`) predicate, this failed
(`AssertionError: False is not true`); the adjacent negative added in the
same commit, `test_mode_less_still_excludes_other_explicit_modes`
(confirms `-M`/`-E`/`-C`/`-S`/`--interactive`/`--abi-hash`/`--run` still
exclude), already passed — the then-current predicate already excluded
every explicit non-`--make` mode flag via its literal-`--make`
requirement, it just also over-excluded the mode-less case.

### 4.4 GREEN, round 2 (`logs/GREEN-corrected.log`)

`is_host_make_link_invocation` and its docstring rewritten per §2.1/§3.1;
two now-factually-wrong tests fixed per §3.1 (one removed as a duplicate,
one rewritten to assert the corrected behavior). Full file re-run: 31/31
tests pass (`logs/GREEN-corrected.log`). The pre-existing C3 bootstrap
test file
(`tests/provenance/test_optp_stage2_rev49_t1b_bootstrap_c3_serial_jobs_021500Z.py`)
re-run **unmodified** a second time: 6/6 pass, unaffected (its fixture
argv has no `-o`, so it never reaches the changed condition either way).

### 4.5 Full-suite and gate evidence (final, post-correction)

The test module (unchanged name) stays wired into the `native-ghc-recipe`
Makefile target's test list (the established local pattern for wiring
`optp_out_stable.py` tests into a runnable target; that particular target,
`native-ghc-recipe`, is not itself a dependency of `make check`, matching
how the pre-existing C3 test is wired).

**[updated 2026-09-02T090000Z: this test module is nonetheless *not*
skipped by `make check` overall.** A later, separate correction pass in
this same evidence package (`TEST-REPAIR.md`, Task 1) added a dedicated
`host-link-serial-jobs-check` Makefile target that runs this exact module
(`tests.provenance.test_optp_stage2_host_link_serial_jobs_073000Z`) on its
own, and wired that new target into `check:`'s prerequisite list. So while
the `native-ghc-recipe` sentence above remains true taken literally, it is
no longer the whole picture: `make check` now does exercise these 31
tests, via `host-link-serial-jobs-check`, not via `native-ghc-recipe`. See
`TEST-REPAIR.md` in this same directory for the gate wiring and
`Makefile`'s `check:` target, which lists `host-link-serial-jobs-check`
among its prerequisites.]

**Controlled before/after diff, same working tree, re-run after the
correction** (`git stash` push/pop around `nix/optp_out_stable.py`, the
new test file, `Makefile`, `MANIFEST.json`, `SHA256SUMS` — not a separate
worktree, to eliminate any untracked-fixture environment difference; the
pre-change baseline itself is unchanged by the correction, since the
correction touches only the same two files already diffed, so it was not
re-measured — `logs/native-ghc-recipe-baseline-pre-change.log` from round
1 stands):

| | pre-change (`logs/native-ghc-recipe-baseline-pre-change.log`) | post-correction (`logs/native-ghc-recipe-post-correction.log`) |
|---|---|---|
| tests run | 545 | 576 (545 + 31 final) |
| failures | 9 | 9 |
| errors | 1 | 1 |
| skipped | 1 | 1 |
| failing test names | identical set, both runs | identical set, both runs |

**FACT**: the 9 failures + 1 error are byte-identical in name and cause
before this change and after the correction:
`test_cleanup_shadow_api_unlinks_sibling_inflight_rsp` (ERROR),
`test_goal_blocked_pin`, `test_live_wrap_execs_helper_no_fwrite`,
`test_reproducer_script_proves_panic`, `test_evidence_and_live_sha`,
`test_live_sha_and_configure_prev`, `test_hashes` (make_semantic pin),
`test_live_no_capture_enablement_after_capture`, `test_pins`
(base_capture_proposal pin), `test_rev43_materializes_headers_into_transformed_i_shadow`.
Several of these are hash-pin tests asserting a literal, hard-coded SHA-256
of `nix/optp_out_stable.py`'s content as of an earlier commit
(`test_optp_stage2_make_semantic.py`'s `LIVE_SHA`, last touched at commit
`1bc406a`, itself several commits stale relative to `master` HEAD
`6ffb6f0` before this change even started — confirmed by `git log
--oneline -- nix/optp_out_stable.py` showing five more recent commits to
that file than to the pin test). **These were already failing on clean
`master` HEAD (`6ffb6f0`), independent of this change** — confirmed by
running the identical target against the identical working tree with this
change stashed out (round 1, `logs/native-ghc-recipe-baseline-pre-change.log`).
Per the task's explicit instruction ("Do not weaken, skip, or edit any
existing test... If an existing test fails, that is a finding — stop and
report it"), **none of these pre-existing failures were touched.** This is
reported as a finding, not silently absorbed: this repo's
`nix/optp_out_stable.py` content-pin tests are, as of `master` HEAD
`6ffb6f0`, already stale by several commits and need an update pass
independent of this task.

`make hashes` was re-run after the correction (regenerates `MANIFEST.json`/
`SHA256SUMS` from current tracked-file content; a pure, non-semantic
regeneration this project's own `validate` gate requires after any
tracked-file edit — `git status --porcelain` after `make hashes` shows
only `MANIFEST.json`/`SHA256SUMS` changed, still unstaged; `git add`/
`git commit` were not run per the "do not commit" guardrail).

`timeout 1800 nix develop -c make check` (post-correction, final,
`logs/make-check-final.log`): **exit 0** (`check: validation, source
pins, and foundation tests passed`; the log's final line,
`MAKE_CHECK_EXIT=0`, is the literal `$?` of the unpiped
`timeout 1800 nix develop -c make check` invocation, appended by
`; echo "MAKE_CHECK_EXIT=$?"` after it — not inferred from the absence of
`FAIL:`/`ERROR:` text alone, though there is none of that either). An
earlier, pre-correction run (`logs/make-check-pre-correction.log`) also
passed but is superseded — it ran against the round-1 (incorrect)
predicate and is kept only for the record of the sequence, not as the
operative gate result.

## 5. Guardrails honored

- No `nix build`/`nix-build` of the oracle was run; no store path deleted;
  no GC run. Reading `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`
  in §3.1 was a read of an already-realized, pre-existing store path (the
  GHC source tree the pinned `native-ghc` derivation already depends on
  and PLAN.md already cites) — not a build, not a new realization.
- `.cache/`, `agent-scratch/2026-09-02-phase1-*`, and
  `agent-scratch/2026-09-02-linkorder-experiment/` were read (for
  citation) but not modified.
- The `$out`-shadowing machinery (Rev 42-49 shadow materializers, T1,
  `paths_out_placeholder.py`, FS1) was not touched.
- No commit was made; `git status --porcelain=v1 -uno` at the end of the
  task is recorded in the final report, not in this file (this file is
  itself part of the unstaged diff).
