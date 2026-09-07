<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposed wordings — so the four criteria decisions are approve-or-reject

Each decision in `PENDING-OPERATOR-DECISIONS.md` asks you to decide AND then
compose the text. This file removes the second half: it is the exact wording I
would apply, quoted against the exact line it replaces, so you can answer yes,
no, or "yes but say it this way".

**Nothing here is applied.** These are criteria and normative-document changes;
applying one without your word is the thing I have refused to do all week.

---

## §11 — AC10, `goals/0003-…md:98`

Current:

> - [ ] Fresh independent review maps code to every normative rule with no
>   unresolved critical/high gap.

Proposed:

> - [ ] Fresh independent review maps code to every normative rule with no
>   unresolved critical/high gap. **R1.6 is enforced at two levels and graded
>   against both: syntactic scans over the source, and a runtime check that
>   the shipped CLI surface exposes only v1's subcommands and emits only text.
>   An evasion that requires reading the syntactic scans and writing around
>   them is recorded as a STATED BOUND, not a critical/high gap, provided the
>   runtime check still catches it.**

*Why this and not a weaker sentence.* It does not exempt R1.6 from review; it
says what the gate defends against, which nothing currently does. Measured:
two of the three evasions round 18 predicted for a nineteenth round survive
the syntactic scans and die at the runtime check. Without a sentence of this
shape, rounds 15–18's R1.6 findings are gaps by definition and the row cannot
be closed by any repair — which is round 18's own conclusion.

---

## §9 — AC1, `goals/0003-…md:89`

Current:

> - [ ] Normative spec describes every v1 node, representation, ID, edge,
>   safe-point, feature, and error condition used by the corpus.

Proposed:

> - [ ] Normative spec describes every v1 representation, ID, edge, feature and
>   error condition **that a v1 DOCUMENT CARRIES**. Nodes and safe-points are
>   deliberately out of scope per ADR 0009: the document carries a digest of
>   the STG body, not its AST, so `case`, `let` and safe-points are not
>   describable in v1 and are reserved feature names instead.

*Why.* Measured: four of seven categories are described, `Addr#` occurs 42
times across all seven modules with the spec's only mention being a §6 reserved
feature name, and the node category is a scope decision ADR 0009 already took —
its inventory counted `case` and `let` and its decision paragraph did not take
them. The current wording quantifies over what the CORPUS uses; the encoding
carries less than that, so AC1 as written cannot be met and is recorded PARTIAL
for a reason that is not a defect.

---

## §7 — AC5, `goals/0003-…md:93`

Add after the existing criterion:

> **"Rejected before codegen" means rejected by the v1 reader OR by the
> adapter, whichever sees the construct.** Classes the adapter can see in the
> dump but the reader cannot see in the document are ADAPTER work, and are
> listed with their status rather than counted against the validator.

*Why, and this is the one I got wrong once.* I claimed both readings converge
because ADR 0009 requires a fixture "drawn from the corpus". An audit refuted
it: the adapter's negative fixtures — `A4.hs`, `B2.hs`, `B2sym.hs`,
`C1Arrow.hs`, `FPrim.hs`, `T3.hs`, `T4.hs` — are none of them corpus modules.
This project constructs fixtures. **So this really does reopen four classes as
adapter work**, and adopting it is a scope decision, not a wording tidy.
`GOAL-0003-FREEZE.md` item 3 currently says the opposite and is frozen, so
approving this also means amending that document.

---

## §10 — R5.2's propagated refusal

Add to `docs/spec/JSTG-V1.md` after R5.2:

> **R5.2a — SCOPE.** A refusal that PROPAGATES carries no form and no source
> location, because the module refused by propagation applies no form. R3.4
> gives no production for such a record, so a propagated refusal is **not
> expressible in a v1 document**. R5.2 is enforced by the adapter; a v1
> document records only the refusals R3.4 can express. Making it expressible
> requires a third R3.4 production and is a version bump under
> `JSTG-VERSION-POLICY.md`.

*Why this rather than changing R3.4.* The gap is latent — one module is REFUSE
in the pinned corpus and zero refs point into it — and a guard now fails the
day that changes. Stating the limit costs a paragraph; changing the encoding
costs a version. R5.1a is the precedent: a rule that states a limit, with a
test pinning it.

---

## What approving any of these costs mechanically

    §11   one line in goals/0003-…md:98
    §9    one line in goals/0003-…md:89
    §7    one paragraph in goals/0003-…md + an amendment to GOAL-0003-FREEZE.md
          (frozen: its digest in tests/foundation/test_normative_documents_frozen.py
          must be updated in the same commit, or the gate goes red)
    §10   one paragraph in docs/spec/JSTG-V1.md
          (frozen the same way, plus RULE_DIGESTS and RESIDUE_DIGEST in
          patches/ghc/jstg/test_spec_coverage.py)

Every one of those digest updates is mechanical and I have done each before;
the reason they are listed is that §7 and §10 are **not** one-line changes
once the freeze is accounted for, and a decision sheet that implied otherwise
would be mispricing them the way I mispriced §5.


---

## §11 / AC10 — threat model. **Drafted by the Fable reviewer, not by me.**

Fable blocked option A partly on authorship: *"a criteria revision and its
supporting measurement should not both come from the guard's author."* I wrote
the guards, so I am the wrong author for this sentence. The text below is the
reviewer's own, quoted from its verdict, so that objection does not attach to
it. Evidence: `oracle/0003/evidence/2026-09-07-fable-review-decision-11/`.

It is not adopted. It is here to be approved, edited or rejected.

> R1.6 is checked at two levels. (i) Syntactic scans over tracked `*.py` under
> `patches/ghc`, `scripts/`, `spikes/`, `nix/` (`test_single_model.py`); their
> bound is any construction they do not enumerate, and that bound is extensible
> by reading them. (ii) A runtime check (`test_cli_surface.py`) that the
> subcommand set advertised by `jstg --help` equals the pinned set and that each
> subcommand, run with default options on the frozen bundle, writes stdout that
> is UTF-8 with no control byte other than LF and TAB. It does not read stderr,
> does not exercise options, does not observe files written, and does not
> distinguish text-armoured payloads from v1 text. A finding inside a stated
> bound is recorded as a BOUND. A finding that a surface inside (ii)'s coverage
> emits a second encoding, or that a stated bound is reachable by a plausible
> non-adversarial change, is a HIGH.

**Two amendments this session's work forces on that text**, offered so it is not
adopted stale:

1. Clause (ii) now understates the instruments. Since Fable wrote it, three more
   landed: exact-bytes goldens over stdout **and stderr** across every pinned
   option, an import audit recording loads **as they happen**, and an argument
   surface read from the parser with argparse asserted as the sole dispatcher.
   The "does not read stderr / does not exercise options" clauses are no longer
   accurate.
2. It should name what the adversarial round left **open**: option *values*
   (F4), a codec inside a permitted module (F5), an environment trigger (F6),
   and `test_`-named files (F7). F5 and F6 are structural — a behavioural
   instrument cannot see a branch nothing takes — and saying so is the
   difference between a stated bound and a hopeful one.

Fable's own separate note, which stands regardless of the option chosen:
`V1_SUBCOMMANDS` includes `fuzz`, and the spec never mentions fuzz, so the pin
is *"the subcommands the tool ships"*, not *"the subcommands v1 defines"*.


---

# The last two: §9 (AC1) and §7 (AC5), drafted as approve-or-reject

These are the only things left blocking Goal 0003's completion record. AC10 is
settled (PARTIAL on R1.6, by your option B). Both of these are **structurally
the same problem as §11**: a criterion phrased against artifacts the v1
encoding does not carry, so the answer changes with which document you read as
binding. The §11 remedy applies — state the scope, in artifact terms, as an
invalidating revision.

**Drafted by me.** Unlike §11's threat model, I have no authorship conflict
here: these are scoping statements about the spec and the corpus, not about
guards I wrote. Still proposals; edit or reject freely.

## §9 / AC1 — proposed revision text

> **AC1 scope.** "Describes every node, representation, ID, edge, safe-point,
> feature and error condition the corpus uses" is read as **what a v1 document
> carries**, not what the compiler dumps contain. A v1 `stg` record carries a
> sha256 digest of the STG body, so forms inside it are outside the encoding by
> construction — `validate.py` has **0** occurrences of `Addr` and `refuse.py`
> has 7, which is where that boundary falls.
>
> A category that ADR 0009 deliberately scoped out, and that `refuse.py`
> refuses at the adapter, counts as **described**: the disposition is stated
> and enforced, which is what a reader needs. A category with neither a
> description nor a refusal does not.
>
> On that reading AC1 is **satisfied**: ID, edge, error-condition and feature
> are described; representation and node are scoped out by ADR 0009 and
> refused at the adapter; safe-point is unused by the corpus.

**Cost if you approve:** AC1 → DEMONSTRATED with the scope written down, so the
next reviewer does not re-find it. **If you reject:** AC1 stays PARTIAL and
needs either an `Addr#` rule in the frozen spec or an AC1 rewording.

## §7 / AC5 — the fork, and what each branch costs

AC5: *"Referential, arity/application, RuntimeRep, case/tag, control-flow,
safe-point/live-root, trace-descriptor, and FFI-profile errors are rejected
before codegen."* Measured: **1 of 8** rejected.

The fork is **where** "rejected before codegen" happens. `GOAL-0003-FREEZE.md`
item 3 says the validator refuses; AC5's own words do not say. They disagree
for exactly four classes.

| branch | AC5 becomes | cost |
|---|---|---|
| **the freeze binds** (validator refuses) | **2 of 8**, and 6 are impossible without a v1 encoding change | one sentence; honest today |
| **AC5 alone binds** (anything before codegen) | **2 of 8 now**; 4 more are adapter work | measured 2026-09-07: NOT the cheap branch. Presence-based rules give **6 false positives**; the obvious arity rule is **unsound** — `C5Unar` has `Arity=1` with two parameters because an unboxed tuple unarises. A sound check needs unarised widths. |

**Recommended: the freeze binds**, and AC5 is recorded **PARTIAL at 2 of 8**
with the reason — the encoding carries a digest, so six classes are not
decidable by a reader at all. That is the same shape as AC10's outcome:
bounded, stated, not waived.

> **AC5 scope.** "Rejected before codegen" means **the validator refuses**, per
> `GOAL-0003-FREEZE.md` item 3. A v1 `stg` record carries a digest, not forms,
> so RuntimeRep, case/tag, control-flow, arity, safe-point/live-root and
> trace-descriptor errors are not decidable by a v1 reader. AC5 is **PARTIAL at
> 2 of 8** — referential (R2.2/R3.3/R5.2) and FFI-profile (adapter labels) —
> and closing the rest requires the forms to travel with the document, which is
> a v1 encoding change and therefore a version bump.

**If you approve both**, Goal 0003's criteria are fully graded and I can write
the completion record.
