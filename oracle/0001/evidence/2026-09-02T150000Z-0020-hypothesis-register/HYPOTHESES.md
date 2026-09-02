<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0020 reproducibility hypothesis register

- Compiled: 2026-09-02, read-only investigation, no `nix build`/`nix-build` run.
- Scope: every hypothesis (live, confirmed, refuted, or quietly abandoned)
  bearing on Goal 0020's AC6 (native-GHC oracle reproducibility) found under
  `oracle/0001/evidence/**`, `agent-scratch/**`, and
  `agent-scratch/2026-09-02-reproducibility-recovery-plan/PLAN.md`.
- Companion files: `hypotheses.json` (machine-readable, same content,
  structured), `GAPS.md` (regression-test gaps, the operator's actual ask).
- Labels follow this repo's **INV-TEST-002** (`AGENTS.md:77`): every claim
  is a **FACT** (verified directly against a file/store query/source line),
  **INFERENCE** (follows from facts), **HYPOTHESIS** (not yet tested), or
  **DECISION** (a choice made). Status (CONFIRMED/REFUTED/OPEN/SUPERSEDED)
  and INV-TEST-002 label are recorded separately below because they answer
  different questions: status is "where do we currently stand," the label
  is "how was this established."

**A note on how this register was built.** Several evidence files were
being actively edited by a concurrent agent *while this investigation ran*
(`oracle/0001/evidence/2026-08-31T255000Z-…/conclusion.json` and
`agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json` both grew
additive `correction_2026-09-02` blocks between my first and second read).
This register reflects their state as read; treat it as a snapshot, not a
live feed. Every claim below was re-derived from primary evidence (source
line numbers, hashes, test files, Makefile targets) — the seed summary this
register started from was **not** trusted at face value, and several of its
claims turned out to be imprecise, unlocatable, or in need of correction;
those corrections are recorded explicitly, not silently applied.

---

## Summary table

| ID | One-line statement | Status | Gated in `make check`? |
|----|---|---|---|
| H1 | Same-drv `--check` is an unsound AC6 instrument | **CONFIRMED** | ✅ yes |
| H2 | GHC `--make` link order races under `-j` | **CONFIRMED** (fix active, not yet proven sufficient) | ✅ yes |
| H3 | Export-warning `Ord Name` sort is Unique-order-dependent (Root 1) | **CONFIRMED** | ❌ no |
| H4 | `GHC.Cmm.Info.Build` join-point flip (Root 2) | **OPEN / UNVERIFIED** — flagship untested claim | ❌ no |
| H5 | ~152 files embed the build-dir nonce | **PARTIALLY CONFIRMED** (prose only, no committed scan) | ❌ no (only a trivial proxy is pinned) |
| H6 | "`-j1` everywhere ⇒ determinism" | **REFUTED as stated** | ❌ no |
| H7 | `ghc-iserv` leaks nonce into a `.hi` | **OPEN**, evidence points against it | ❌ no |
| H8 | Withdrawn "five ABI roots" claim | **SUPERSEDED** (chain fully recovered) | n/a (documentation only) |
| H9 | Meta: single-draw ≠ proof of determinism | **CONFIRMED** as a recurring real mistake | ❌ no (new proposal) |

Plus **17 sub-hypotheses** (S1–S11, P1–P6) surfaced by a full sweep of every
`HYPOTHESIS`-labeled evidence file and of `PLAN.md` — several explicitly
**ASSUMED-AND-UNTESTED** (S1, S3, S9, S10; P2, P4, P5, P6). See §2.

---

## 1. Primary hypotheses (H1–H9)

### H1 — Same-drv `--check` is an unsound AC6 instrument

**Status: CONFIRMED. Label: FACT.**

Nix `--check`/`--rebuild` against a valid, present output builds into a
`makeFallbackPath` scratch path (Darwin always takes this branch — no
sandbox chroot to hold `$out` constant, and this host runs
`sandbox = false`), then blind-rewrites only the *hash part* of the scratch
path to the canonical hash across every output byte after the build exits.
Any hash a tool computed *over* those bytes during the build — GHC's
`mi_iface_hash` over `UsageFile` paths, Mach-O `LC_UUID`, code-signature
`cdhash` — is left stale, manufacturing a diff even for an otherwise fully
deterministic build.

- **Evidence:** `oracle/0001/evidence/2026-09-02T010000Z-0020-phase0-ac6-check-unsoundness/README.md`
  (4 numbered FACT results); Nix 2.35.2
  `src/libstore/unix/build/derivation-builder.cc:417-430,1131`;
  `compiler/GHC/Iface/Recomp/Flags.hs:56-62,84,138-165`.
- **Validation method:** `nix eval --impure -f nix/phase0-selfref-probe.nix
  <attr>.drvPath`, then build — a 5-second proxy fixture, not a full oracle
  build.
- **Regression test:** `tests/provenance/test_phase0_ac6_check_unsoundness_recipe.py`,
  wired into `check:` via `phase0-ac6-check-unsoundness-check`
  (`Makefile:27-28,48`).
- **Fix:** measurement change — AC6 is now evaluated by preserve/delete/
  rebuild-at-identical-`$out`, not same-drv `--check`.

### H2 — GHC `--make` link order races under `-j`

**Status: CONFIRMED (mechanism, and the fix is proven to activate). NOT yet
proven sufficient — see below. Label: FACT (mechanism); INFERENCE (that the
fix alone closes AC6).**

`hptCollectObjects` (`compiler/GHC/Driver/Pipeline.hs:413`) folds over the
Home Package Table in whatever order modules were *inserted*
(`compiler/GHC/Unit/Home/PackageTable.hs:245-249`), and parallel upsweep
inserts each module as its worker thread finishes
(`compiler/GHC/Driver/Make.hs:826-845`). Link order is therefore
compile-completion order, which races under `-j`.

- **Evidence:** `agent-scratch/2026-09-02-linkorder-experiment/CONCLUSION.json`
  — 20/20 runs under bare `-j`: 2 distinct orders, 20 distinct SHA-256; 20/20
  under `-j1`: 1 order, 1 hash. Real pre-fix oracle pair
  (`agent-scratch/2026-09-02-phase1-macho-identity/IDENTITY.json`): all 8047
  `.o`/`.a` inputs byte-identical, yet linked `bin/ghc` differs, first diff
  at the Mach-O `LC_UUID` offset — consistent with identical objects fed to
  `ld64` in a different order.
- **UNVERIFIED claim from the seed:** the "1,410-symbol two-module swap"
  detail does not appear anywhere in the evidence tree (exhaustive grep).
  Drop it or re-source it before repeating it.
- **Regression test:** `tests/provenance/test_optp_stage2_host_link_serial_jobs_073000Z.py`
  (unit-level: predicate + coercion + trace emission), wired into `check:`
  via `host-link-serial-jobs-check` (`Makefile:30-31,48`).
- **Fix:** `nix/optp_out_stable.py` (`is_host_make_link_invocation`,
  `finalize_ghc_argv`), commit `3aafa1e`. Proven to *fire*
  (`agent-scratch/2026-09-02-harvest-proof/POST_FIX_PROOF.json`:
  `proof_holds: true`, 8/8 traced).
- **What is NOT yet shown:** a fresh post-fix delete-and-rebuild pair at the
  same `$out` (`/nix/store/yazzhana…`) still differs: `bin/ghc`
  `d1dfe946…` → `feb75525…`. The fix's mechanism is active; end-to-end
  byte-identity is not established. See H4/H8/H9.

### H3 — Export-warning `Ord Name` sort is Unique-order-dependent ("Root 1")

**Status: CONFIRMED. Label: FACT.** This is the mechanism that the withdrawn
seed hypothesis H8 was originally (wrongly) explained away from, then
restored to (see H8's chain below).

`aggregate_warnings` sorts export-warning spans with `Ord Name`
(`compiler/GHC/Tc/Gen/Export.hs:663`), and `Name`'s `Ord` instance
(`compiler/GHC/Types/Name.hs:597-598,642-643`) is `cmpName = … nonDetCmpUnique
…` — its own Haddock says *"this instance is implemented via
nonDetCmpUnique… not stable across deserialization or rebuilds… For a
deterministic lexicographic ordering, use `stableNameCmp`."*

- **Evidence — empirically confirmed, not just from source:**
  `agent-scratch/2026-09-02-proxy-root1/CONCLUSION.json`. One module,
  compiled twice with opposed Unique seeds
  (`-dinitial-unique=0/+1` vs `-dinitial-unique=16777215/-1`): warning order
  flips `Bounded2,minBound2,maxBound2,foo,bar` →
  `bar,foo,maxBound2,minBound2,Bounded2` (reproducing the shape of the
  reported `base:Data.Enum` `minBound`/`maxBound` swap); ABI hash
  `6b4e4b4c…` → `49a38833…`; every other fingerprint (export avails,
  per-declaration) identical; a same-seed rerun is byte-identical, isolating
  the seed as the sole variable.
- **Validation method:** the proxy-root1 fixture above — seconds, no full
  build.
- **Regression test: NONE EXISTS in the tracked tree.** A draft
  (`agent-scratch/2026-09-02-root1-fix/`) is not promoted. See GAPS.md.
- **Fix: proposed, not landed.** `agent-scratch/2026-09-02-root1-fix/root1-stable-sort.patch`
  changes `Export.hs:663`'s `n1 \`compare\` n2` to
  `n1 \`stableNameCmp\` n2`. Not built or tested end-to-end (guardrails
  forbid a build for this investigation).

### H4 — `GHC.Cmm.Info.Build` join-point flip ("Root 2") — **the flagship untested claim**

**Status: OPEN / UNVERIFIED. Label: HYPOTHESIS**, and explicitly,
repeatedly self-labeled `UNVERIFIED-BY-THIS-CORRECTION` by every one of the
three documents that cite it.

The claim: a Core-level join-point-vs-duplicated-continuation decision in
`GHC.Cmm.Info.Build` is Unique-order-dependent and lies outside
`-fobject-determinism`'s documented guarantee — confirmed true as *general*
reasoning
(`docs/users_guide/using-optimisation.rst:1063-1066`: *"requires an
additional renaming pass **before** the Cmm pipeline"* — a Cmm-internal
decision genuinely would be out of scope). The *specific instance* — that
`GHC/Cmm/Info/Build.o` really differs, 193,656 vs 193,336 bytes, between two
real realizations — is **not independently verified anywhere in this
repository**:

- Cited in three places
  (`oracle/0001/evidence/2026-08-31T255000Z-…/conclusion.json`
  `correction_2026-09-02` fact C3;
  `agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json`
  `correction_2026-09-02` fact C2; `PLAN.md:184-196`), and **all three**
  attach the same disclaimer: taken from "the authorizing review," not
  independently re-derived, no build run to check it.
- **The seed's own cited hash, `df866a0b…`, appears nowhere in the tracked
  tree** — exhaustive, repeated grep (all file types, `.git`/`.worktrees`
  excluded) found zero matches, at every point during this investigation.
- **The "authorizing review" itself could not be located** as its own
  package anywhere under `oracle/0001/evidence/` or `agent-scratch/`, by
  three independent searches (this agent and two dispatched sub-agents). Its
  conclusions are quoted three times; its evidence is quoted zero times.

**A different, mechanistically distinct, genuinely confirmed finding exists
in the same source module, worth not confusing with Root 2:** `GHC.Cmm.Info.Build`'s
`buildSRT`/`oneSRT` (`Set.toList` over `Ord (IdLabel …)`) drives a proven
2-byte SRT-slot transposition in `GHCi/Message.o` and a 9-byte string-table
drift in `GHC/Platform/NoRegs.o` — but this is a **stage1** effect, produced
by the **bootstrap GHC 9.8.4** compiler, not the stage2/host 9.14 compiler
Root 2 is about. Evidence:
`oracle/0001/evidence/2026-08-31T003000Z-0020-rev49-t1b-check-stage1-macho-locus-trace/locus.md`.
This one **does** have a landed regression test —
`tests/provenance/test_optp_stage2_rev49_t1b_check_stage1_macho_locus_003000Z.py`
— but it is only wired into `native-ghc-recipe`, not `check` (see GAPS.md).

- **Validation method (cheap, no new build):** the yazzhana pair's first
  realization is preserved as a hash-verified NAR
  (`.cache/second-realization-preservation/yazzhana.nar`); extract
  `GHC/Cmm/Info/Build.o` from both sides with the already-existing
  `agent-scratch/2026-09-02-phase1-comparison/compare_objects.py` and
  independently confirm or refute the byte-size claim with `nm`/`objdump`.
- **Regression test:** NONE EXISTS. Cannot be written responsibly until the
  underlying claim is independently verified — see GAPS.md.
- **Fix:** none proposed; no known code locus to patch until verified.

### H5 — ~152 files embed the Nix build-directory nonce

**Status: PARTIALLY CONFIRMED. Label: FACT-as-narrated, no primary
machine-checkable artifact.**

`PLAN.md:165` gives an itemized histogram (56 under `stage1/`, 96 under
`stage2/`, 0 under `cabal-store/`/`bin/`/`lib/`/`share/`) against a
28,880-file, 6,967,935,257-byte full realization; the `phase0-ac6` README
independently cites the same 152/0 split. **Note:** `PLAN.md:38` says
"about 153" — treat the itemized 152 as authoritative, the "153" as
executive-summary rounding, not a second measurement (no genuine
discrepancy).

- **No committed scan script or raw file list was found** reproducing the
  exact 152 — the count currently rests on prose in two documents.
- **A useful, already-explained wrinkle:** an independent cross-check
  (`agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json`,
  `nonce_census`) found only **8 of the expected 152** files landed in its
  own automatic nonce-classification bucket on a real comparison run — not
  a refutation of the 152 figure, but a demonstrated limitation of a literal
  text-regex nonce classifier: most of the 152 are Cabal Binary-serialized
  caches that also encode the nonce string's *length* as a separate binary
  integer field, and this run's two nonces differed in digit count (19 vs
  20 characters), breaking the literal-text mask. Directly verified on one
  file (`stage1/cache/build-compiler`).
- **Regression test:** NONE EXISTS for the real 152-file census (only a
  trivial `selfref-nonce` synthetic proxy is pinned inside H1's test). See
  GAPS.md.
- **Fix:** none — accepted, currently-unfixable limitation on the full-NAR
  AC6 clause (binary-SHA-256 and `lib/`/`share/`-subtree clauses are
  unaffected).

### H6 — "`-j1` everywhere ⇒ determinism"

**Status: REFUTED AS STATED, superseded by H9. Label: INFERENCE, drawn from
a single sample, since corrected by its own authors.**

The claim rests on **one** pair (`frvy7jwa`, pre-H2-fix): stage1 (C3
`-j1`) *and* stage2 (host, nominally `-fobject-determinism`-protected)
objects were **both** 100% byte-identical (0/8047 diffs); only the three
*linked* executables differed. That single sample does not actually
distinguish "`-j1` half never flips" from "nothing flipped this time" — and
a **second** pair (`yazzhana`, post-H2-fix) directly falsifies the
generalization: 7 of 8,149 `.o`/`.a` files differ, including a genuine
stage2/host module object (`GHC/Cmm/Info/Build.o`, the H4/Root-2 claim).

**A tempting alternative reading — that `ld64` itself is internally
nondeterministic given byte-identical inputs — does not hold up either**,
on the fuller picture: pair 1's divergence (identical `.o`, different
`bin/ghc`) is fully explained by H2's confirmed link-*order* race (pair 1
predates the H2 fix); pair 2's divergence includes a genuine object
*content* difference (H4). No instance of "`ld64` produces different output
from byte-identical inputs in the same order" is actually demonstrated
anywhere in this tree. See sub-hypothesis P1.

- **Fix:** none — this is a corrected mental model. Do not re-assert "the
  bootstrap half is always identical" as a standing fact; see H9 for what
  would be needed to say that responsibly.

### H7 — `ghc-iserv` leaks the nonce into a `.hi`

**Status: OPEN, evidence points against it. Label: HYPOTHESIS** — no
document in the tree states this claim as formulated; it looks like a
plausible-sounding extrapolation from H1's general mechanism, applied
speculatively to `ghc-iserv` specifically, never actually tested.

`ghc-iserv.cabal(.in):64` does literally read `include-dirs: .` (FACT), and
the `ifaceCppIncludes`/`mi_flag_hash` mechanism H1 documents is real — but
demonstrated only on a synthetic bare probe, never on `ghc-iserv`. Against
it: H5's own 152-file basename census contains **no `.hi` basename at all**,
and H1's own README notes the live build's `stabilize_out_rooted_includes_and_outdirs`
step already closes this channel project-wide, by construction — which, if
true, argues against a live leak for any standard-recipe package, `ghc-iserv`
included.

- **Validation method (cheap, no new build):** grep a preserved oracle
  output for `stage2/build/host/*/ghc-iserv-*/build/ghc-iserv/ghc-iserv-tmp/*.hi`
  for the literal nonce or an `$out`-rooted `-I`, and `--show-iface` it.
- **Fix:** none — not confirmed as a real, currently-observed defect.
  Consider formally downgrading/retiring unless the validation step above
  finds something.

### H8 — Withdrawn "five independent ABI roots" claim

**Status: SUPERSEDED, exactly as seeded — full four-stage chain recovered.**

| Stage | When | File | What it says |
|---|---|---|---|
| Gen 0 (original) | 2026-08-31T255000Z | `oracle/0001/evidence/2026-08-31T255000Z-…/conclusion.json` | 5 independent roots found in a 16-seed census; own hypothesis: "Unique- or iface-fingerprint nondeterminism… same family as prior Unique/-j1 investigations" — untested at the time. |
| Gen 1 (wrong retraction) | 2026-09-01T010000Z | `.../2026-09-01T010000Z-…/conclusion.json` | Retracts Gen 0, blames `$out`-path-string artifacts instead (`unique_nondeterminism_established: false`). |
| Gen 1 review | 2026-09-01T011000Z | `.../2026-09-01T011000Z-…/review.json` | Accepts Gen 1 with errata. |
| Gen 2 (correction, restores Gen 0) | 2026-09-02T12:13:00Z | additive block inside Gen 0's own `conclusion.json` | A delete-and-rebuild (immune to the `--check` scratch-path mechanism Gen 1 invoked) *still* shows `bin/ghc`/`lib/` differing → Gen 1's explanation is positively excluded; Gen 0's classification is restored as CONFIRMED, naming **Root 1** (= H3, independently re-verified here) and **Root 2** (= H4, left explicitly UNVERIFIED) as the mechanisms. |

**Two evidence-hygiene flags, worth fixing regardless of the science:**

1. Gen 2 claims Gen 1 and its review "now carry their own dated
   `superseded_2026-09-02` cross-reference." **Checked directly: neither
   file contains any such field.** A false/premature claim inside the
   correction itself.
2. The "authorizing review" Gen 2 cites (for the `d1dfe946`→`feb75525` pair
   and the Root 1/Root 2 write-up) could not be found anywhere in the tree
   — see H4.

- **Fix:** none — documentation-only correction, no implementation
  authorized.

### H9 — Methodological: a single matching draw is not proof of determinism

**Status: CONFIRMED as a real, recurring failure mode in this project's own
history — added at the coordinator's direction after independent
confirmation that the underlying pattern is real, well-evidenced, and
already caught two analyses out.**

Two named instances of the exact fallacy, both later corrected by their own
authors:

1. `agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json`'s original
   `DECISIVE_ANSWER`/`overall_outcome` generalized **one** clean pair
   (`frvy7jwa`, 0/8047 object diffs) into a standing claim ("the compiler
   side is deterministic, only `ld64` is not") — retracted by its own
   `correction_2026-09-02` block once a second pair showed a genuine object
   diff.
2. `PLAN.md`'s §3.2 table generalized the same single pair into a
   prediction ("if real: `lib/` fails, `bin/ghc` still equal") — withdrawn
   by its own `2026-09-02T12:13:00Z` note once falsified.

The three draws on record so far: **0** flipped module objects
(`frvy7jwa`), **≥1** (`yazzhana`, includes the H4/Root-2 claim), **~5**
independent roots (`255000Z`, measured under the AC6-unsound `--check`
instrument — included for the pattern, not as a valid AC6 draw).

**Quantitative validation method.** Model each rebuild comparison as an
independent Bernoulli trial with unknown flip probability *p*. Zero flips
in *N* trials bounds *p* above (Clopper-Pearson, one-sided) at 95%
confidence by *p*_upper ≈ 3/*N* (rule of three). Concretely:

| Trials with 0 flips | Upper bound on flip rate at 95% confidence |
|---|---|
| N = 20 (already run, link-order fixture) | ≤ 10% |
| N = 300 | ≤ 1% |
| N = 3,000 | ≤ 0.1% |

A full oracle build is ~40–75 minutes; N=300 of those is >200 CPU-hours —
not a realistic way to establish a confidence bound. The cheap proxy fixture
(a single-module compile, ~1–2 seconds, as in `proxy-root1`) makes N=300–3,000
trials a matter of minutes. **Caveat on the existing proxy-root1 evidence
itself:** it used 2 deliberately-opposed seeds plus 1 rerun (N=3) — correct
methodology for an *existence* proof (does the mechanism ever flip? yes),
wrong methodology for a *frequency* estimate. A follow-up needs many
realistic (not maximally adversarial) seed draws.

- **Regression test:** NONE EXISTS. Two proposals in GAPS.md: a confidence-bound
  test using the cheap fixture, and an immediately-actionable schema/lint
  gate on evidence files that assert a determinism verdict without stating
  their trial count.
- **Fix (process):** require the trial-count/confidence-bound discipline
  above for any future "X is deterministic" claim; treat H6 as the concrete
  casualty already on record — it stays OPEN/REFUTED-AS-STATED until a
  properly-powered bound exists.

---

## 2. Sub-hypotheses found by the full sweep (S1–S11, P1–P6)

Full detail, citations, and status for each is in `hypotheses.json`
(`sub_hypotheses` array). Headline items:

**Quietly abandoned, never formally resolved:**
- **S1** — an absolute `-optP`/`-outputdir` stub path as the flags-fingerprint
  driver. Stated as HYPOTHESIS across 5 successive review rounds
  (2026-08-25T234500Z → 2026-08-26T012500Z), then simply stops being
  mentioned. Never confirmed, never refuted.

**Explicitly ASSUMED-AND-UNTESTED:**
- **S3** — live stage1 argv seals `$out` into an unprinted flag-hash
  component of `.hi`; D13/D14 state outright it is "unresolvable without
  live argv or `-fwrite-if-self-recomp-info`" — and neither was ever run.
- **S9** — a wrapper `-ghcversion-file` absolutize-ordering bug, with an
  author-acknowledged "failure scenario if hypothesis is false" that was
  never checked.
- **S10** — a process-identity race in this project's own D9c test
  supervisor; only an *inference* that it's unrelated to build determinism
  is offered, the race itself was never investigated. Risk: a spurious gate
  failure could be misread as a real regression.
- **P2** — content-addressed Nix derivations would "hide, not fix" the AC6
  divergence. This is the load-bearing justification for the plan's
  decision to reject CA builds entirely, and it was never checked against a
  real CA build.
- **P4, P5, P6** — a second derivation output for full-NAR reproducibility,
  retiring the reproducibility wrapper to a minimal shim, and cross-host
  reproducibility, are all honestly labeled as untested plans/predictions in
  `PLAN.md`, but each is currently load-bearing for a future completion
  claim and none has been executed even once.

**Tested and resolved (kept for the record, not open items):**
- **S4** — refuted a simpler prior assumption (bin/ghc drift is NOT
  UUID/codesign-only).
- **S5, S6, S7** — successive refinements of H1's mechanism, tested with
  varying completeness; S6 is specifically H8's rejected Gen-1 mechanism.
- **S8** — tested, inconclusive (an unprinted-ModIface-field theory that
  did not pan out).
- **P1, P3** — folded into H2/H4 (P1) or refuted outright (P3, `n_time_class: 0`).

---

## 3. What changed from the seed summary

For transparency, here is what this investigation corrected relative to the
seed hypotheses handed to it (none of these were assumed correct without
re-derivation):

- **H2**: the "1,410-symbol two-module swap" detail is not in the evidence
  tree — flagged UNVERIFIED, not repeated as fact. Also: the fix is proven
  to *activate*, but a fresh post-fix rebuild pair still diverges — "fixed"
  would overstate the current state.
- **H4**: the specific hash `df866a0b…` and the "authorizing review" that
  is the sole source for Root 2's byte counts could not be located anywhere
  in the tracked tree — this is now the register's flagship
  assumed-and-never-independently-tested item, not a quietly-accepted fact.
- **H5**: no committed scan script exists for the headline 152-file count;
  it currently rests on prose in two documents, and an independent
  cross-check's classifier only caught 8/152 (explained, not contradictory).
- **H6**: refuted as generally stated, once a second data point arrived
  mid-investigation; folded into the new H9.
- **H7**: no document in the tree actually states this claim; downgraded
  from an implied-settled seed item to an openly speculative one, with
  evidence pointing against it.
- **H8**: the seed's one-paragraph summary is accurate, but the actual
  citation chain is four documents deep and includes a citation the
  correction itself makes falsely (the "cross-reference" claim) — recovered
  and flagged.
- **H9**: added at the coordinator's explicit direction mid-investigation,
  after this agent's own read of `PLAN.md` independently located the same
  primary evidence (§3.4, "The zero-draw lesson") the coordinator was
  describing.
