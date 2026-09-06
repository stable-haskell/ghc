<!-- SPDX-License-Identifier: Apache-2.0 -->
# Can the gate's own checks fail? Four tested by mutation

Every commit in this goal cites `check-report 17/17`. The AC10 rounds applied
"can this check fail?" to the test suites for eighteen rounds and **never to
the seventeen gate targets themselves**. If one of them cannot fail, every
`17/17` reads stronger than it is.

Four were tested by planting the defect each is written to catch.

| check | mutation | result |
|---|---|---|
| `no-tracked-build-artifacts-check` | a tracked `.o` in the index | **rc=2**, naming `patches/ghc/jstg/planted.o` |
| `validate` | a manifest sha256 set to zeros | **rc=2** |
| `goal-status-consistency-check` | `"Goal 0019 is complete."` planted in `docs/roadmap/` | **rc=2** |
| `source-verify` | `sources[5].sha256` set to zeros | **rc=0** — see below |
| all four | restored | rc=0 |

## `source-verify`'s scope is narrower than its name, and that is not a hole

`--require-hashes` verifies each source's `nar_hash` against `flake.lock`, and
the empty-01-index stamp's digest. It does **not** verify the recorded
`sha256` of a hackage tarball — `sources[5]` is `hpc-0.7.0.2`, carrying both
`nar_hash` and `sha256`, and zeroing the latter passes.

**The tamper is still caught, one check earlier.** `sources/manifest.json` is
itself pinned in `MANIFEST.json`, and `make validate` — the FIRST prerequisite
of `check` — returns rc=2 on the same mutation. So the gate holds; what is
narrower than it sounds is the individual target, not the whole.

Worth stating because `source-verify`'s help text is *"Verify GHC/JDK/profile
pins; fail closed on origin or hash mismatch"*, and a reader could reasonably
run it alone and believe every recorded hash had been checked. Five of the
fifteen sources carry a `sha256`; none of those five values is compared
against a fetched artifact by this target.

## What this does NOT establish

Four of seventeen were tested. The remaining thirteen —
`adapter-tests`, `foundation-tests`, `corpus-phase-check`,
`progress-report-check`, `supervisor-launch-check`,
`nix-realization-evaluate-check`, `d9c-attribution-probe-check`,
`phase0-ac6-check-unsoundness-check`, `host-link-serial-jobs-check`,
`no-live-authorized-check`, `manifest-inputs-check`,
`supervise-realization-check`, `native-ghc-recipe` — were **not** mutated
here. Three of them wrap test suites this goal has attacked at length; the
rest have not been shown able to fail, and absence of a test is not evidence
of a defect.

Four passing mutations bound nothing: at 0 misses over 4 the rate is bounded
at ~3/4, which is no bound at all.

## The instrument, twice

The first attempt at the `.o` mutation reported **rc=0 and looked like a
hole**. `git add` had refused the file — `.gitignore` covers `.o` — so nothing
was ever tracked and the check correctly found nothing. `git add -f` applied
it and the check failed as it should.

That is the fifth instrument error in this session's sweeps and the fifth
caught before it became a finding. The pattern is consistent enough to state:
**every one was a mutation that silently did not apply**, and every one would
have read as a defect in the thing being tested.

---

## A third flake sighting, recorded because the family is growing

Running `check-report` immediately after these mutations, it went red once on
`d9c-attribution-probe-check` →
`test_identity_verification_failure_enriches_exact_proc`. Round 18 listed that
same test as known-open: *"observed once in `make check` at baseline in the
mirror; passed twice on isolated re-run"*.

Re-measured here: **0/12 in isolation**, the check alone rc=0, and
`check-report` 17/17 on the immediate re-run. Same signature as the supervisor
race in §8 — fails inside a full gate run, never reproduces in isolation.

That makes **three** tests with this signature:

    test_default_callers_use_client_pgid_only              §8, 0/170 draws
    test_identity_verification_failure_enriches_exact_proc  0/12, this sighting
    test_optp_stage2_...mkdir_race_070800Z                 9/20 idle, UNGATED

The first two are indistinguishable by draws and share a mechanism class:
supervision, subprocess timing, only inside a full run. **Not merged into one
finding**, because a shared signature is not a shared cause and this project
has recorded that inference closing a root cause wrongly twice. Recorded so a
fourth sighting lands against a population rather than as another one-off.

---

## Two more checks tested; one carries a false claim about itself

| check | mutation | result |
|---|---|---|
| `no-live-authorized-check` | `AUTHORIZED` planted under `oracle/0001/evidence/` | **rc=2**, "Live AUTHORIZED launch gate(s) found" |
| `no-live-authorized-check` | the same file at `oracle/0003/AUTHORIZED` | rc=0 — outside its scope |

The guard is live. Its DOCSTRING was not accurate: it claimed *"it fails on
ANY file named exactly `AUTHORIZED`, wherever it appears"*, while `EVIDENCE`
is `oracle/0001/evidence` and line 1 of the same docstring says so. Two
sentences, eleven lines apart, describing different guards.

**The scope is correct, not merely narrower**, which is why this is LOW and
not a gap: the consumer is bounded identically —
`d9c_live_attribution_probe.py` defines `ORACLE_0001_EVIDENCE_ROOT` and
resolves the marker beneath it. A stray `AUTHORIZED` outside that tree is not
a live launch gate, so not catching it is right.

Corrected in place, with the measurement and the reason the scope is right, so
the next reader is not left choosing between two sentences. Six of seventeen
checks now tested.

---

## Batch three: eight of seventeen now tested

| check | mutation | result |
|---|---|---|
| `manifest-inputs-check` | `artifacts/native-ghc/manifest.json` `inputs[0]` → `"TAMPERED"` | **rc=2** |
| `supervisor-launch-check` | disable the `forbidden_keys` rejection | **rc=2**, `FAIL: test_hand_promoted_note_rejected` |
| `corpus-phase-check` | (proven earlier) `C5Unar` banner rewrite | **rc=2** |

Running total, checks shown able to fail: `validate`,
`no-tracked-build-artifacts-check`, `goal-status-consistency-check`,
`no-live-authorized-check`, `manifest-inputs-check`,
`supervisor-launch-check`, `corpus-phase-check` — plus `adapter-tests` and
`foundation-tests`, which eighteen AC10 rounds have attacked directly. Nine of
seventeen.

**Untested:** `source-verify` (shown NARROW, backstopped by `validate`),
`progress-report-check`, `nix-realization-evaluate-check`,
`d9c-attribution-probe-check`, `phase0-ac6-check-unsoundness-check`,
`host-link-serial-jobs-check`, `supervise-realization-check`,
`native-ghc-recipe`.

## The instrument, a sixth time — and this one is a different mistake

`supervisor-launch-check` first reported **rc=0** when I disabled "the first
raising guard" in `verify_supervisor_launch.py`. That looked like a check
which cannot fail. It was not: the guard I disabled is one no fixture
exercises.

The five earlier instrument errors were all *mutations that silently did not
apply*. This one applied perfectly and was simply **aimed at the wrong
thing** — a branch the test never reaches. Mutating the property the test
ASSERTS (`forbidden_keys`) turned it red immediately.

So the rule the earlier five taught — assert your anchor applied — is
necessary and not sufficient. A mutation can apply, change real code, and
still prove nothing, because the question is never "did I change something"
but "did I change the thing this check claims to catch".

---

## Batch four: ten of seventeen, and the aiming lesson repeats

    progress-report-check   rename an <h2> ("Current position")   rc=0
    progress-report-check   remove a REQUIRED section id
                              (id="challenges")                   rc=2
                              FAIL: test_required_sections_and_current_gate_are_present

**Ten of seventeen** now shown able to fail.

The first mutation applied cleanly — the heading really was renamed — and
still proved nothing, because "Current position" is not one of the six ids the
test requires (`overview journey learning challenges commits next`). Removing
one that IS required turned it red at once.

That is the same aiming error as `supervisor-launch-check`, one batch later,
made by someone who had just written the lesson down. It is easier to state
than to obey: a mutation must target the property the check ASSERTS, and
"looks like the kind of thing this check is about" is not the same test.

## Instrument errors this session: seven, all caught

Before that one, the mutation for this same check failed a seventh time in the
older way: the glob `docs/progress/*.md` matched nothing, `$F` was empty, and
the script tried to read `.` — `IsADirectoryError`. The report is
`docs/progress/index.html`, not Markdown. `rc=0` again meant nothing.

Tally, because the shape is now well-evidenced:

    mutation silently did not apply     6   (empty var, wrong anchor,
                                            .gitignore, failed sed x2, glob)
    mutation applied but wrong aim      2   (supervisor-launch, progress-report)

**Every one produced a plausible rc=0 that would have read as "this check
cannot fail".** Eight opportunities to file a false finding about the gate;
none filed, because each was checked before it was believed.

---

## Batch five: twelve of seventeen

    phase0-ac6-check-unsoundness-check   inject "native-ghc.nix" into
                                           nix/phase0-selfref-probe.nix       rc=2
                                           FAIL: test_neither_fixture_references_native_ghc_oracle

    host-link-serial-jobs-check          is_host_make_link_invocation()
                                           forced to return False             rc=2
                                           FAIL: test_explicit_make_with_o_and_no_stop_flags_is_link

**Twelve of seventeen** shown able to fail. Remaining untested:
`nix-realization-evaluate-check`, `d9c-attribution-probe-check`,
`supervise-realization-check`, `native-ghc-recipe` — the four that shell out
to nix — plus `source-verify`, separately recorded as narrow and backstopped.

## An eighth instrument error, and it is a new spelling of an old one

Locating the host-link module, my extractor was
`grep -oE 'tests\.[a-z_.0-9]+'` and the module is
`test_optp_stage2_host_link_serial_jobs_073000Z` — **the character class
excluded the trailing uppercase `Z`**. It produced a real-looking module name
that does not exist, the file lookup found nothing, and the batch reported
`subject file: none`.

That is the same family as the empty `$M` that produced "12/12 failures" and
the glob that produced `IsADirectoryError`: **a pattern that silently matches
less than it should**. Three of the eight are now character-class or glob
errors specifically, which is a sharper category than "the mutation did not
apply" and worth naming separately: the harness was searching, found
something, and the something was wrong rather than absent.

Running tally: **8 instrument errors, 8 caught, 0 filed as findings.**

---

## Batch six: fourteen of seventeen — and a test whose name contradicts itself

    supervise-realization-check    neuter initial_state()             rc=2
    d9c-attribution-probe-check    replace the AUTHORIZED marker name rc=2

**Fourteen of seventeen.** Untested: `nix-realization-evaluate-check`,
`native-ghc-recipe`, and `source-verify` (recorded narrow, backstopped).

### The find, which corrects nothing but explains a confusion

Listing that check's tests surfaced this, in a GATED file:

    def test_probe_caps_no_output_is_1200(self) -> None:
        self.assertEqual(self.contract["caps"]["no_output_seconds"], 180)

**The name says 1200. The assertion says 180.** Its sibling two lines down is
honest — `test_probe_wall_less_than_oracle_14400` asserts `<= 14400` and then
`== 180`. So the probe budget was cut from 1200 to 180, the assertions were
updated, and this one name was not.

This sits directly beside the §8 confusion. The ungated
`test_run_supervised_d9c_default_no_output_is_1200` fails `180 != 1200`, and
its first assertion — `d9c_caps_from_schema().no_output_seconds == 1200` —
PASSES; only its second, comparing what `run_supervised_d9c_check` actually
passes against the CAP, fails. My earlier analysis holds: the schema says
1200, the probe contract says 180, and the runner correctly uses the probe's.

But a reader auditing this area meets two tests named `..._is_1200`, one
passing while asserting 180 and one failing at 180, and the names are the
worst possible guide to which is which.

**Not renamed.** Renaming changes an existing test's identity, and the same
rule that keeps me out of assertions applies. Recorded instead, with the two
tests side by side, because the next person to touch the D9c caps will hit
exactly this.

---

## Complete: sixteen of seventeen shown able to fail

    native-ghc-recipe                flake.nix: cabal-install-317 = cabalInstall317
                                       -> pkgs.cabal-install                    rc=2
    nix-realization-evaluate-check   inject `import nix_realization_evaluate`
                                       into the 047 supervisor evidence file    rc=2

**Sixteen of seventeen gate targets now have a demonstrated failing mutation.**

The seventeenth is `source-verify`, and it is not untested — it is recorded
above as NARROWER than its help text: zeroing a hackage tarball's recorded
`sha256` passes it, while `validate` (the first prerequisite of `check`)
catches the same tamper at rc=2. So every target in the gate either fails on a
defect it claims to catch, or is backstopped by one that does.

**What that is worth, stated precisely.** `check-report 17/17` now means
something it did not mean at the start of this sweep: sixteen of those
seventeen have been observed rejecting a planted defect aimed at the property
they assert. It does NOT mean the gate is complete, or that each check catches
everything in its domain — one killing mutation per target bounds nothing. It
means none of the seventeen is a check that cannot fail, which was the open
question.

## Instrument errors: ten, all caught, none filed

Two more in this batch, both of the search-found-the-wrong-thing kind:

* `native-ghc.nix` has no `sha256 = "…"` / `rev = "…"` to zero — the anchor
  assertion fired, `ANCHOR NOT FOUND`, and the `rc=0` beside it meant nothing.
  The test asserts about `flake.nix` and the `Makefile`, not about a pin in
  that file.
* The 047 subject is `EV047 / name` — evidence files — and my extractor looked
  for `SCRIPTS / "…"`, printing `subject: scripts/?`.

Final tally for the session:

    mutation silently did not apply    8
    mutation applied but wrong aim     2
                                      --
                                      10   caught: 10   filed as findings: 0

Every one produced a plausible `rc=0`. The discipline that caught all ten is
mechanical and worth stating as the deliverable of this sweep: **assert the
anchor exists before mutating, assert the mutation changed the file, and check
that the thing you changed is the thing the check asserts.** Two of the ten
passed the first two tests and failed the third.
