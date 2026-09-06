<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check, and the resolution of round 10's M3

Verified against source at `a713adbe`, and the delegate's mutation re-run in
the MAIN checkout.

## The delegate's claims, each checked

    display_path returns hs.name, as a STATED invariant     CONFIRMED (refuse.py:262,
                                                            docstring records the F8 history)
    SOURCE_LOC = ^[A-Za-z0-9_.-]+:\d+$  (no separator)      CONFIRMED (validate.py:46)
    "basename" appears nowhere in JSTG-V1.md                CONFIRMED (0 occurrences)
    test_bundle_contains_no_path_token catches a regression CONFIRMED

Mutation re-run here, not taken on report: mirror of HEAD, sentinel seeded with
`cp -Rp`, `refuse.py` no-op control SURVIVED, anchor `    return hs.name`
occurs exactly once. `return hs.name` -> `return str(hs)`: **KILLED**, first
killer `test_bundle_contains_no_path_token`, with
`test_bundle_is_independent_of_corpus_location`, `test_build_from_real_dumps`
and `test_cli_membership_printed_before_hash` also red. Agrees with the
delegate.

Verdict accepted: **the spec is consistent.** R3.4 leaves `<file>` unspecified
and R3.5 constrains it to carry no separator; jointly they require a
slash-free token, which is what the emitter writes and what the golden bundle
carries. They demand opposite things only under a reading of `<file>` as
"filesystem path", which the spec never states.

## M3 is resolved, and NOT by regenerating anything

Round 10 filed as MEDIUM that `bundle-run{1,2,3}.txt` are committed v1
documents violating R3.5, and I had queued regeneration as an operator
decision about Goal 0002's frozen evidence. Measurement says that framing was
wrong in a way that changes the answer.

    golden bundle.txt   7 stg records
    bundle-run1.txt     0 stg records

They are not v1 documents that violate a rule. They are PRE-stg-record
artifacts from the F8-era emitter, and their own `.build` sidecar preserves the
defect verbatim:

    MEMBERSHIP_OK: non-empty seven-module set present before hash
    NO_LEAK: no path/time/pid/hostname in bundle

`NO_LEAK` printed over a document carrying `oracle/0002/corpus/C7Reject.hs:15`
— exactly what `display_path`'s docstring records as F8, where `bundle.LEAK`
matched only absolute prefixes.

Three consequences:

1. **Nothing validates them as v1 documents.** The only tests that reference
   them are the two added this round, which use them as a leaking FIXTURE.
2. **AC4 does not rest on them today.** `test_bundle_is_independent_of_corpus_location`
   builds from the live emitter and asserts byte-identity across locations —
   stronger evidence than three frozen files, and it is one of the tests the
   mutation above turns red.
3. **Regenerating them would destroy evidence and break tests.** It would erase
   a preserved instance of F8 and remove the only tracked non-synthetic leaking
   document, which two new tests depend on.

So M3 closes as NOT A DEFECT. No operator decision is needed and none is
requested. What would be a defect is a NEW artifact of this shape, and
`test_bundle_contains_no_path_token` is verified above to catch exactly that.
