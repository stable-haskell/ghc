<!-- SPDX-License-Identifier: Apache-2.0 -->
# H5 is two problems, and only one of them is a spec defect

Periodic review 928's H5 reads: *"The v1 format cannot express the refusals
R4.1 and R5.2 normatively require."* Verified against source, the two halves
have different causes and need opposite responses. The review conflated them.

## Measured

Replacing the corpus bundle's own REFUSE record — no other edit:

    the record today:
      status | C7Reject | REFUSE | form=unpackClosure#
             | reason=info-table-pointer-and-raw-closure-payload
             | source=C7Reject.hs:15

    R5.2 shape (what refuse.propagate_refusal actually emits):
      status  C7Reject  REFUSE  reason=reaches-refused-module
      -> R5.1: is REFUSE but its record lacks ['form', 'source']

    R4.1 shape (what the spec REQUIRES be emitted):
      status  C7Reject  REFUSE  form=quotRemWord2#
              reason=unclassified-stg-form  source=C7Reject.hs:12
      -> R5.1: refuses form 'quotRemWord2#', but R5.1 denies
         'unpackClosure#'; a refusal citing an ADMITTED form is incoherent

## Half one — R4.1: an IMPLEMENTATION bug against the frozen spec

Not a format limitation. **R3.4 gives the production
`status <module> REFUSE form=<f> reason=<r> source=<file>:<line>` — any `f`,
any `r`.** R4.1 requires that a document applying an unadmitted form *"MUST be
refused as `unclassified-stg-form`"*. That shape is expressible under R3.4 and
mandated by R4.1.

`validate.py:334-341` rejects it anyway, because it applies R5.1's *content*
checks to EVERY REFUSE record:

    elif kv["form"] != DENIED_FORM:
        r.fail("R5.1", ... "a refusal citing an ADMITTED form is incoherent")

R5.1's own text is scoped: *"`unpackClosure#` reaches an info-table pointer…
**A module applying it** MUST carry `status ... REFUSE` naming the form, the
reason …"*. Its final sentence — *"A `REFUSE` record missing any of the three
is invalid"* — is about the PRESENCE of the three fields, which R3.4 already
requires, not about which form any refusal may name.

So the validator refuses a document the spec mandates, and explains it with a
premise that is false: `quotRemWord2#` is not admitted; being unadmitted is
exactly why R4.1 requires the refusal.

**This is fixable in code without touching the spec** — fixing an
implementation to match a frozen spec is not a spec change. The faithful check
is the PAIR, kept fail-closed so `form=banana reason=because` still fails:

* reason `info-table-pointer-and-raw-closure-payload` ⇒ form must be
  `unpackClosure#`  (R5.1)
* reason `unclassified-stg-form` ⇒ any form  (R4.1)
* any other reason ⇒ invalid

## Half two — R5.2: a genuine spec gap, and it is LATENT

`refuse.py:603` emits:

    REFUSE module={mod} reason=reaches-refused-module via={via}

No form, no source — correctly, because a module refused by PROPAGATION
applies no form and has no source line to cite. **R3.4 has no production for
that record.** This one really is a format gap, and no code change fixes it:
R3.4 would have to gain a third production, which is a v1 encoding change and
therefore a version bump under `JSTG-VERSION-POLICY.md`.

**But it is latent, not live, and the review did not measure this.** Counted
in the pinned corpus:

    modules REFUSE today        1   (C7Reject)
    ref records INTO C7Reject   0

Nothing reaches the refused module, so `propagate_refusal` never produces a
propagated refusal, and no such record has ever needed writing. The gap is in
what v1 could describe, not in what the pipeline emits.

## Why this distinction decides what to do

Treating H5 as one finding invites one of two errors. Fixing "the format"
would mean editing a frozen spec for a case that is only an implementation
bug. Fixing "the validator" would mean patching around a real encoding gap
until someone adds a `ref` into a refused module and the adapter emits a
record no reader can accept.

* **R4.1 half: implement.** Governor-owned code fix, no spec change, no
  operator decision. Held only because AC10 round 18 is reading `validate.py`
  right now, and moving a file under a running reviewer is how Goal 0002
  earned a verdict against a tree that had already changed.
* **R5.2 half: operator decision**, recorded as handoff §10. Same shape as
  AC5 and AC1 — the criterion is expressible only through an encoding change
  the version policy classifies as a new version.

## Bound

One corpus, one refused module, zero inbound refs. That the propagated shape
is unreachable TODAY is a statement about the pinned corpus, not about v1. Any
future corpus with a `ref` into a refused module makes it live immediately.
