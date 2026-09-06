<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC10 round 10 — fresh independent rule-to-code review

- **Reviewer:** fresh session, no prior stake in Goal 0003.
- **Tree state at review:** `004ee3d5` (the task named `407146da`; HEAD had
  advanced twice before I began, and advanced again to `7b8ddda7` while I
  worked). `git diff --stat 004ee3d5..7b8ddda7 -- patches/ghc docs/spec
  docs/policy docs/adr` is **empty**, so every finding below holds at
  `7b8ddda7` unchanged.
- **Read-only:** no tracked file was modified. `git status --porcelain |
  grep -v '^??'` is empty. Mutation testing ran in a throwaway
  `git worktree add --detach`, since removed and pruned.
- **All commands run with `PYTHONDONTWRITEBYTECODE=1`.** Every exit code
  quoted below was read from `$?` on the line immediately after the command,
  with no pipeline and no intervening command substitution.

## Method

1. Read the spec, then all six implementation modules, tracing each rule to a
   file:line.
2. For every rule, built a violating document and ran it through the CLI —
   **90 hand-built probes**, plus a **2280-case systematic sweep** mutating
   every line and every field of the frozen bundle.
3. **Mutation testing.** 44 targeted mutations of `validate.py`, `features.py`
   and `cli.py` (each rule check individually neutralised to `if False`), run
   against the whole 152-test jstg suite; then 15 more against `refuse.py`,
   `observe.py` and `bundle.py` run against the adapter, identity and sentinel
   suites. A surviving mutant is a check no test can distinguish from its
   absence.
4. Read every test that greps source, checking whether it can pass on its own
   docstring (this project's failure class 3).

**Baseline:** the jstg suite is 152 tests, `OK`. `patches/ghc/adapter` 62
tests `OK`, `identity` `OK`. `patches/ghc/sentinel` is **rc=0 in the working
tree and rc=1 on a clean checkout** — see MEDIUM 5.

## Rule-by-rule table

Every row was traced to source and exercised. "Can it fail?" means I ran a
document that violates the rule and observed a refusal, or explain why none
can be built.

| rule | enforcing site | can it fail? | test | verdict |
|---|---|---|---|---|
| R1.1 | `cli.py:74-84` (`_read_document`: decode, `b"\r"`, trailing `\n`) | **yes** — CRLF rc=2, no trailing newline rc=2, invalid UTF-8 rc=2, empty file rc=2 (parse `Refusal`) | `test_R1_1_a_CRLF_document_is_refused`, `..._without_a_trailing_newline_is_refused` | PASS |
| R1.2 | `features.py:56-59`; applied at `cli.py:98-101`, `129-132`, `293-296` | **yes** — bad magic rc=2 from all 7 commands incl. `fuzz`; magic with a tab suffix rc=2 | `test_every_interpreting_command_refuses_a_non_v1_magic`, `test_fuzz_refuses_a_seed_document_it_does_not_admit` | PASS |
| R1.3 | `canonical.py:159-171` | classification rule, not a constraint; all three branches exercised | `test_parse_is_lossless_for_every_line`, `test_unrecognised_RECORD_KIND_is_preserved_not_dropped` | PASS |
| R1.4 | `canonical.py:151-181` | **yes** — the *narrowed* claim is pinned and the *unrestricted* one is asserted false | `test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not`, `test_idempotent_over_three_rounds` | PASS (breadth note, MEDIUM 3) |
| R1.5 | `canonical.py:161-171` (both unknown-kind and bare-line branches) | **yes** — mutation dropping unknown kinds is killed | `test_unrecognised_line_is_preserved_not_dropped` + the RECORD_KIND sibling | PASS |
| R1.6 | no runtime code; AST scan of every non-test `*.py` in `patches/ghc/jstg` | **yes** — module list is globbed, so a new `second_model.py` is caught the moment it exists | `test_single_model.py` (4 tests) | PASS |
| R2.1 `not` is provenance | `features.py:28` (`not` in `KNOWN_HEADERS`, value never read) | correctly **cannot** refuse: `not=anything-else` validates rc=0 | `test_R2_1_the_not_header_value_is_never_grounds_for_refusal` | PASS |
| R2.1 key uniqueness | `validate.py:174-177` | **yes** — duplicate `scheme=` rc=2 | `test_R2_1_a_header_key_appears_at_most_once` | PASS |
| R2.1 `modules` present / non-empty | `validate.py:161-169` | **yes** — header absent, `modules=`, `modules=,,,`, `modules=C1Prim,,C2Data` all rc=2 | `test_R2_1_a_document_with_no_modules_header_is_refused`, `..._an_EMPTY_modules_list_is_refused`, `..._an_empty_ELEMENT_...` | PASS |
| R2.2 | `validate.py:207-210` (export), `339-344` (stg/status) | **yes** — undeclared module in each of the three positions rc=2 | `test_R2_2_module_not_declared`, `test_R2_2_stg_record_names_undeclared_module` | PASS |
| R2.3 | `validate.py:71` `IDENTITY`, `181-184`, `203-205`, `221-222` | **yes** — `scheme=NOT-module.occ` rc=2; `export C1.Prim.addPrim` rc=2 (dotted module) | `test_R2_3_scheme_value_is_checked_not_just_present`, `test_R2_3_a_dotted_module_name_is_refused` | PASS (LOW 2) |
| R2.4 | `features.py:77-81` | **yes** — `bogus=1` rc=2 | `test_unknown_NON_prefixed_header_is_rejected` | PASS |
| R2.5 | `features.py:74-76`, `Verdict.unknown_optional`; surfaced by `cli.py:189-197` | accept: yes. Name-in-verdict: **only** in the dataclass and in `feature-inventory`; `jstg validate` is silent | `test_unknown_OPTIONAL_field_is_accepted_and_named`, `test_feature_inventory_names_unknown_optional` | **MEDIUM 4** |
| R2.6 | `features.py:63-71` | **partly** — `requires=ffi` rc=2, but `requires=`, `requires=,,,`, `requires= ` all rc=**0** | `test_unknown_REQUIRED_feature_is_rejected`, `test_every_interpreting_command_refuses_a_reserved_feature` (both use a *non-empty* value) | **MEDIUM 1** |
| R3.1 shape/order | `validate.py:61,135-140,186-190,243-259` | **yes** — missing digest, non-hex, uppercase hex, wrong length, absent, duplicated, out of order: 6 distinct rc=2 | 8 `test_R3_1_*` | PASS |
| R3.1 digest from banner | `observe.py:72-80` (`stg_body` raises on pre-banner bytes); `bundle.py:120-121` | **yes** for the banner guard (mutation killed) | `test_missing_banner_fails_closed`, `StgBodyFailClosedTests` | PASS (LOW 4) |
| R3.2 | `validate.py:135-140`, `299-301` | **yes** — zero fields, trailing junk, unsorted: rc=2 | 3 `test_R3_2_*` | PASS (LOW 1) |
| R3.3 | `validate.py:135-140`, `212-237`, `302-304` | **yes** — one endpoint, bare-module target, malformed occ, self-reference, undeclared src, undeclared target module, unsorted: 7 rc=2 | 8 `test_R3_3_*` | PASS (LOW 1) |
| R3.4 | `validate.py:68,192-196,271-297` | **yes** — bare `status`, no verdict, `MAYBE`, extra fields on `ACCEPT`, duplicate, missing, `ACCEPT` retaining refusal fields: 7 rc=2 | 7 `test_R3_4_*` | PASS |
| R3.5 (reader) | `validate.py:28-29` `LEAKY`, `107-130` (kind, fields, header key, header value) | **yes** — all 4 surfaces and all 6 token arms refuse | 7 `test_R3_5_*` | PASS (LOW 3) |
| R3.5 (writers) | `bundle.py:40-47` `LEAK`, gate at `205-212`; **no gate in any `jstg` write path** | `jstg canonicalize`/`hash`/`pretty`/`diff` **emit** a leaking document at rc=0 | `test_hash_and_canonicalize_do_not_leak_paths` — fixture carries no path; cannot fail | **HIGH 1** |
| R4.1 | `refuse.py:149` `DENY_FORMS`, `154` `ALLOW_FORMS`, `469-482` | **yes** — both branches killed by mutation; `/##` and `(#,,#)` REFUSE `unclassified-stg-form` | `test_every_applied_corpus_form_is_specified`, `test_allowlist_matches_R4_1_in_both_directions` (both directions, with firing controls) | PASS |
| R4.2 | no runtime code; realised by `ALLOW_FORMS` carrying only `(#,#)` among unboxed cons | descriptive; the pin fires on a spec edit | `test_R4_2_shapes_are_pinned` (scoped to R4.2's own span **and** R4.1's table) | PASS |
| R4.4 | no dedicated code; realised by `C4Rec` classifying ACCEPT with 2 join binders | **yes** — the test asserts both directions (join binder accepted; same body with an unadmitted form refused) | `test_R4_4_a_join_binder_is_admitted_not_treated_as_unknown` | PASS |
| R4.3 | `refuse.py:265-285` `source_location` | **yes** — changing the `else 0` fallback to `else 1` is killed | `test_R4_3_introduced_form_reports_line_zero`, `..._control_holds_across_files...`, `test_a_missing_source_file_is_not_reported_as_line_zero` | PASS |
| R5.1 | `validate.py:39,43,46,306-337` | **yes** — stripped fields, admitted form, wrong reason, non-`file:line` source, empty field: 5 rc=2 | 5 `test_R5_1_*` | PASS |
| R5.1a | documented scope limit, no code | correctly **cannot** fire: the field-stripped `ACCEPT` flip validates rc=0, as the rule states | `test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` | PASS |
| R5.2 | `validate.py:346-357` (reader); `refuse.py:551-600` `propagate_refusal` (emitter) | **yes** — `ref C6Xmod C7Reject.inspect` with C6Xmod ACCEPT rc=2; adapter mutation killed by 3 tests | `test_R5_2_accepted_module_reaches_a_refused_one`, adapter propagation tests | PASS (transitivity holds by induction over the direct-edge check; verified) |

### Mutation testing result

**44 of 44** mutations of `validate.py` / `features.py` / `cli.py` were
**killed**. Zero survived. Every rule check in the reader is live and
distinguishable from its absence — no dead guard, no self-validating check.

Of 15 adapter-side mutations, **13 killed, 2 survived**: `bundle.cmd_build`'s
leak gate (MEDIUM 2) and `body_digest(stg_body(...))` vs `body_digest(text)`
(LOW 4, an equivalent mutant).

Two earlier adapter rows in my run appeared "killed" only because the sentinel
baseline was already red; I re-ran them with per-test baseline diffing and the
corrected result is the one above. That is the same `$?`-style trap the commit
log records, caught here by comparing failing *test names*, not exit codes.

## Findings, most severe first

### HIGH 1 — R3.5 is enforced on the read path only; four `jstg` commands emit a document carrying a path, at rc 0, silently

R3.5: *"A document MUST NOT carry a path or a nondeterministic token."*
Its own rationale in the spec: *"The reader and the emitter share one pattern
(`validate.LEAKY`, `bundle.LEAK`), asserted equal, because two readers
disagreeing about what a leak is would let one publish what the other
refuses."*

`jstg canonicalize` is a third writer of v1 documents (`cli.py:155-160`,
"canonical form on stdout"). It routes through `_read_bundle`, which applies
**admission only** (`features.check`) and never `validate`. So a document that
`jstg validate` refuses under R3.5 is re-emitted verbatim on stdout at rc 0
with an empty stderr. `hash` publishes a digest of it; `pretty` and `diff`
print the path.

**Reproducer (exact bytes).** Take the frozen bundle and replace one field:

    cp patches/ghc/corpus/observed/bundle.txt /tmp/leaky.txt
    perl -pi -e 's{source=C7Reject\.hs:15}{source=/Users/angerman/build-7f3a/C7Reject.hs:15}' /tmp/leaky.txt

The last line is then, byte for byte (tabs shown as `\t`):

    status\tC7Reject\tREFUSE\tform=unpackClosure#\treason=info-table-pointer-and-raw-closure-payload\tsource=/Users/angerman/build-7f3a/C7Reject.hs:15

Measured, `cd patches/ghc/jstg`:

    $ PYTHONDONTWRITEBYTECODE=1 python3 cli.py validate /tmp/leaky.txt >/dev/null 2>&1
    $ echo $?
    2                                  # R3.5 + R5.1, correct

    $ PYTHONDONTWRITEBYTECODE=1 python3 cli.py canonicalize /tmp/leaky.txt > /tmp/out.txt 2> /tmp/err.txt
    $ echo $?
    0
    $ grep -c '/Users/angerman/build-7f3a' /tmp/out.txt
    1
    $ wc -c < /tmp/err.txt
    0                                  # no diagnostic at all

`hash` returns `f54e03c27b0f…` at rc 0 — a "canonical" digest of a
path-carrying document, i.e. a digest that moves with the build directory.
That is the AC4/F2 determinism defect resurfacing through the CLI. `pretty`
and `diff` both print the absolute path at rc 0.

The same holds with **no crafted input at all**, on a file this repository
tracks:

    $ PYTHONDONTWRITEBYTECODE=1 python3 cli.py canonicalize ../corpus/observed/bundle-run1.txt > /tmp/f2.txt 2>&1
    $ echo $?
    0
    $ grep -o 'oracle/0002/corpus/C7Reject.hs:15' /tmp/f2.txt
    oracle/0002/corpus/C7Reject.hs:15

`oracle/0002/corpus/C7Reject.hs:15` is the *literal* token R3.5 cites as the
Goal 0002 F8 defect.

**Why the tests do not see it.** The only test in the jstg suite that claims
this property is `test_cli.py:413 test_hash_and_canonicalize_do_not_leak_paths`.
Its whole fixture is `BUNDLE`, the frozen bundle, which carries no path. It
therefore measures only whether the CLI echoes its own `argv` path into
stdout/stderr, and it would pass identically if the leak check did not exist
anywhere. That is failure class 2 — a claim over zero observations — and the
test's name asserts the general property it cannot reach.
`grep -rn "leak" patches/ghc/jstg/test_cli.py test_view.py` returns exactly
this one line.

**Why this is HIGH and not MEDIUM.** It is fail-open: forbidden content
reaches an output artifact at exit 0 with no diagnostic. It has a reproducer
that needs no crafted file. And this project has twice ruled that a rule
applied by `validate` alone must be swept across every interpreting command —
that is what `test_every_interpreting_command_refuses_a_non_v1_magic` (round 4
CRITICAL, R1.2) and `test_every_interpreting_command_refuses_a_reserved_feature`
(round 5, R2.6) exist for. R3.5 never received that sweep, and unlike R1.2/R2.6
its violation is *published* rather than merely tolerated.

**The honest counter-argument, stated.** One can argue R3.5 is a semantic rule,
that `_read_bundle` deliberately applies admission only, and that refusing
semantically invalid documents in `canonicalize` would defeat its purpose of
normalising *before* validating. I considered that and still call it HIGH,
because R3.5 differs from every other semantic rule in one respect that the
rule's own text names: an unsorted export list harms nobody when written out,
and a machine-local path does. Whoever adjudicates this should adjudicate that
distinction, not the reproducer, which is not in doubt.

**Smallest sufficient repair (not applied):** apply `validate.LEAKY` to the
model in `_read_bundle`, or refuse to *write* when the model leaks; and give
`test_hash_and_canonicalize_do_not_leak_paths` a fixture that actually carries
a path.

### MEDIUM 1 — `requires=` with an empty value list is admitted; R2.6 says any `requires` value MUST be refused

`features.py:63-71`:

    if key in REQUIRE_KEYS:
        for feat in (f.strip() for f in value.split(",") if f.strip()):
            if feat not in SUPPORTED_FEATURES:
                return Verdict("REJECT", ...)
        continue

When the value yields no non-empty feature, the generator is empty, the loop
body never runs, and `continue` skips both the `KNOWN_HEADERS` test and the
`x-` prefix test below it. Note `requires` is **not** in R2.1's defined key
list, so R2.4 ("a header key that is neither defined in R2.1 nor prefixed
`x-` MUST be refused") is bypassed as well.

**Reproducer.** Insert one line after `unit=main` in the frozen bundle:

    $ sed 's/^unit=main$/unit=main\nrequires=/' patches/ghc/corpus/observed/bundle.txt > /tmp/r.txt
    $ PYTHONDONTWRITEBYTECODE=1 python3 patches/ghc/jstg/cli.py validate /tmp/r.txt
    r.txt: valid; 32 records, 6 headers
    $ echo $?
    0

Same at rc 0 for `requires=,,,` and `requires= `. Control: `requires=ffi`
gives rc 2.

This is the un-swept sibling of round 8's M1 (`modules=`) and round 9's M3
(`modules=,,,`) — the identical empty-value shape at the third header that
parses a comma list. Impact is bounded (an empty `requires` names no feature,
so nothing unsupported is silently admitted), which is why it is MEDIUM and
not HIGH.

### MEDIUM 2 — the emitter's `NO_LEAK` gate is not covered by any test, and it is reachable

`bundle.py:205-212`:

    leaks = assert_no_leak(text)
    if leaks:
        ...
        return 2
    print("NO_LEAK: no path/time/pid/hostname in bundle")

Neutralising `if leaks:` to `if False:` **survives** the adapter, identity and
sentinel suites in full (verified with per-test baseline diffing). Tests cover
`assert_no_leak` as a function; nothing covers its wiring into `cmd_build` —
which is precisely the F8 shape, where `NO_LEAK` printed above a live path.

It is not dead code. `PRIMOP_TOKEN` (`refuse.py:72`) is
`([A-Za-z_][A-Za-z0-9_']*#+|[-+*/<>=~]+#+)`, which matches `/##`, GHC's
unboxed `Double` division. Measured:

    forms_in_dump:  ['/##']
    classify:       REFUSE  form=/##  reason=unclassified-stg-form
    status line:    'status\tCX\tREFUSE\tform=/##\treason=unclassified-stg-form\tsource=nope.hs:missing'
    assert_no_leak: ["LEAK '/'"]

So a corpus applying `/##` drives the gate, and no test would notice if it
stopped firing.

### MEDIUM 3 — three committed v1 documents violate R3.5, and R1.4's "every committed artifact" is asserted over one artifact of four

`grep -rl '^GHC-JVM-ADAPTER-BUNDLE-v0$'` finds four tracked JSTG documents:
`bundle.txt` and `bundle-run{1,2,3}.txt`, all under
`patches/ghc/corpus/observed/`. Measured:

    bundle.txt       validate rc=0
    bundle-run1.txt  validate rc=2   R3.5: 'source=oracle/0002/corpus/C7Reject.hs:15'
    bundle-run2.txt  validate rc=2   (same)
    bundle-run3.txt  validate rc=2   (same)

`features.check` **admits** all three (`not=jstg-v1` is provenance per R2.1),
so they are v1 documents by the reader's own policy and they carry a relative
path R3.5 forbids. Nothing in the tree reads them (`grep -rn bundle-run` over
`*.py`/`Makefile`/`*.md` outside `oracle/` returns nothing), so they are inert
historical evidence of F8 — which caps the severity — but no gate asserts that
committed bundles conform.

Relatedly, R1.4 says *"For every artifact committed under this specification,
`write(parse(x))` MUST equal `x`"*, and `test_canonical.py` only ever opens
`bundle.txt`. I measured the property directly for all four: **it holds**
(`True, True, True, True`). So R1.4 is satisfied in fact; what is missing is
the quantifier in the test.

### MEDIUM 4 — `jstg validate`'s verdict does not name unknown optional fields

R2.5: *"A reader MUST accept it, MUST NOT interpret it, and MUST name it in
its verdict."*

    $ sed 's/^unit=main$/unit=main\nx-provenance=run17/' patches/ghc/corpus/observed/bundle.txt > /tmp/x.txt
    $ PYTHONDONTWRITEBYTECODE=1 python3 patches/ghc/jstg/cli.py validate /tmp/x.txt
    x.txt: valid; 32 records, 6 headers
    $ echo $?
    0

The field is not named. It *is* carried in `features.Verdict.unknown_optional`
(`features.py:46,74-76`) and printed by `jstg feature-inventory`, and the
version policy cites `features.check` as the locus for R2.5 — so the rule is
arguably held where the spec points. The risk is an operator who runs only the
reader's primary command and receives a verdict that, by the letter of R2.5,
omits what it must name. Mutation confirms the dataclass half is tested
(removing `unknown_optional.append` is killed).

### MEDIUM 5 — `make check` is red on a clean checkout (pre-existing, known, out of AC10's scope)

`patches/ghc/sentinel/test_observe.py:353 test_real_evidence_passes` requires
`patches/ghc/sentinel/build/Sentinel.o` and `.hi`, which
`patches/ghc/sentinel/.gitignore:2` excludes. Measured, in a
`git worktree add --detach` of HEAD:

    sentinel suite rc=1
    FAIL: test_observe.DisabledEvidenceTests.test_real_evidence_passes  (AssertionError: 2 != 0)

versus rc=0 in the working tree, which carries the products from a previous
build. `Makefile:77-81` (`adapter-tests`) runs the sentinel suite with
`|| exit 1` and `check` depends on it, so `make check` cannot go green on a
fresh clone.

This is already documented in the tree — the sibling test's docstring at
`test_observe.py:133-153` states it plainly — and round 9's H1 explicitly
deferred the decision ("H8 removes a whole test and argues its coverage exists
elsewhere, which is a judgement about coverage and stays with the operator").
I record it because it means any "make check green" claim about Goal 0003's
evidence is machine-local, but it is a gate-health issue, not a gap in the
rule-to-code mapping, so it does **not** enter the AC10 verdict.

### LOW 1 — duplicate `export` and `ref` records are accepted; duplicate `stg` and `status` are refused

Inserting a second identical `export C1Prim.addPrim` (adjacent, so sortedness
still holds) validates rc=0; likewise a duplicated `ref`. Duplicate `stg`
(`validate.py:250-251`) and duplicate `status` (`283-284`) are refused. The
spec is silent for `export`/`ref`, so this is neither a rule with no check nor
a check with no rule — but the asymmetry is undocumented.

### LOW 2 — the `scheme` header may be absent and `module.occ` is still assumed

Deleting `scheme=module.occ` validates rc=0, and identities are still parsed
as `module.occ`. R2.1 requires only `modules` to be present; R2.3 says
`scheme` *names* the identity scheme without saying it must appear. Code and
spec agree; recording it because "the document said one thing and the reader
did another" is the defect R2.3's value check was added for, and absence is
the remaining case.

### LOW 3 — the measured bound on R3.5's token arms

R3.5 names six literal token classes and `LEAKY` implements exactly those six
(pinned equal to `bundle.LEAK`, arm count asserted). Consequently these pass
R3.5, and I state them as a bound rather than claiming coverage: `PID=3` /
`Pid=3` (refused, but as an unknown header under R2.4 — fail-closed by
accident, not by R3.5), `hostname:z`, `2026-09-06T10` (no trailing colon),
`x-t=2026-09-06 10:00:00` (space instead of `T`), and glued forms such as
`mypid=7` where `\b` does not fire. Rule text and code agree in every case, so
this is a scope statement about the rule, not a defect in the code.

### LOW 4 — an equivalent mutant at the digest/banner seam

Replacing `body_digest(stg_body(text, HEADER))` with `body_digest(text)` in
`bundle.build_text` survives the whole suite. It is genuinely equivalent on
the pinned corpus: `body_digest` drops blank lines, the committed dumps have
only a blank line ahead of the banner, and `classify_all` already calls
`stg_body` earlier in `build_text`, so pre-banner content still fails closed.
Not a live hole; recorded because no test pins the digest to the post-banner
slice independently of the classifier.

### LOW 5 — a body line repeating the magic is accepted

Duplicating the magic line so the second copy lands in the body validates
rc=0; it is preserved as an unrecognised record per R1.3/R1.5. Harmless,
noted for completeness.

## Nulls (traced, nothing found)

I found **no** CRITICAL/HIGH gap in R1.1, R1.2, R1.3, R1.4, R1.5, R1.6, R2.1,
R2.2, R2.3, R2.4, R3.1, R3.2, R3.3, R3.4, R4.1, R4.2, R4.3, R4.4, R5.1, R5.1a
or R5.2 — each traced to source, each exercised with a violating document, and
each check in the reader shown killable by mutation.

I specifically looked for, and did **not** find:

- **A check that cannot fail.** 44/44 reader mutations killed; 2 adapter
  survivors, one an equivalent mutant (LOW 4) and one a wiring gap (MEDIUM 2).
- **A claim over zero observations.** One instance, and it is the load-bearing
  one: `test_hash_and_canonicalize_do_not_leak_paths` (HIGH 1). The spec
  coverage suite's own guards against this class are real — `MIN_RULES`,
  `len(self.tracked) < 100`, `len(listed) >= 8`, `assertGreaterEqual` on the
  rule extract, and `unresolved_citations` returning `["<nothing>"]` rather
  than `[]` — each with a firing control in `CitationResolverControls`.
- **A test that matches its own docstring.** Every source-grepping test I found
  now works over the AST rather than the text
  (`test_no_rule_mentions_a_ghc_object_identity`,
  `test_new_commands_use_shared_read_bundle`,
  `test_schema_module_defines_no_dataclass_and_calls_no_parse`,
  `test_single_model.py`), and the spec-text pins are scoped to a single rule's
  span rather than the whole document (`test_spec_constants_match_the_code`,
  `test_every_applied_corpus_form_is_specified`,
  `test_R3_5_states_the_prohibition_the_code_enforces`). None can pass on prose
  that names the forbidden token.
- **A rule validated against the wrong field.** R3.5 now scans the record KIND,
  every record field, the header KEY and the header value; all four mutations
  killed; all four refuse in the CLI.
- **Interpretation before admission.** All seven commands admit before
  interpreting, `fuzz` included; all three admission call sites are killed by
  mutation. `canonical.parse` runs before `features.check` but is lossless and
  emits nothing.

I also verified R4.4's citations against the artifact rather than the prose:
`C4Rec-stg.txt:36` is `let-no-escape {`, line 40 is
`[LclId[JoinId(1)(Nothing)], Arity=1, ...]`, line 41 is `{even} \j [k]`, and
the dump contains exactly 2 `\j` binders and 2 `JoinId` occurrences — the
counts the rule claims.

**Sampling bound.** The systematic sweep ran 2280 mutations of the frozen
bundle; 563 were accepted, and I inspected the accepted set by class. That
bounds the rate of undetected single-field fail-opens of the kind the sweep
generates, not of all defects. Zero surviving mutants out of 44 bounds the
rate of untested reader checks at roughly 3/44 ~ 7% at 95%; it does not
establish zero.

## Verdict

One HIGH remains open (HIGH 1). Four MEDIUM and five LOW are recorded above.

AC10: BLOCKED BY 1 CRITICAL/HIGH
