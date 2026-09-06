# JSTG v1 — normative specification

- **Status:** normative, Goal 0003
- **Scope:** fixed by ADR 0009 — v1 specifies what the pinned corpus uses;
  everything else is a declared feature a v1 reader refuses.
- **Corpus:** the seven modules frozen by `docs/testing/GOAL-0003-FREEZE.md`.

Every rule below is followed by the artifact that exercises it. A rule with no
exercising artifact is not in this document; ADR 0009 explains why.

## 1. Document and encoding

**R1.1** A JSTG v1 document is UTF-8 text, line-oriented, LF-terminated, with a
trailing newline. *(`bundle.txt`; `patches/ghc/jstg/canonical.py`.)*

**R1.2** The first line is the magic `GHC-JVM-ADAPTER-BUNDLE-v0` and carries no
separator. A document whose first line differs is not v1 and MUST be refused
without further interpretation. *(`features.check`, magic branch.)*

**R1.3** Every subsequent non-blank line is either a HEADER — `key=value`, no
tab — or a RECORD — tab-separated, first field the kind. A line that is
neither is preserved verbatim per R1.5. *(`canonical.parse`, header/record
split; `test_parse_is_lossless_for_every_line`.)*

**R1.4** Canonical form is IDEMPOTENT and byte-stable over its own output:
`write(parse(write(b)))` MUST equal `write(b)` byte for byte, and `parse` MUST
be total over its own output. For every artifact committed under this
specification, `write(parse(x))` MUST equal `x`.

This is deliberately NOT the unrestricted claim that `write(parse(x))` equals
`x` for EVERY input. R1.3 treats a blank line as no line, so a document padded
with blank lines round-trips to its unpadded form and the byte equality fails
by design — `canonicalize` on a padded document emits fewer bytes than it read.
Two tests REQUIRE that behaviour (`test_hash_ignores_blank_line_padding`,
`test_hash_is_padding_invariant_and_semantically_sensitive`), so the parser is
right and the earlier unrestricted wording was the error. A rule stated more
broadly than its code can hold is a rule no artifact can satisfy.
*(`test_canonical.py`, three rounds; corrected from AC10 round 5, finding M3.)*

**R1.5** A reader MUST preserve headers and records it does not recognise, in
order. Dropping an unrecognised line breaks R1.4 and is forbidden.
*(`test_unrecognised_line_is_preserved_not_dropped`.)*

**R1.6** There is exactly one semantic model. A reader MUST NOT maintain a
second representation with independent meaning, and v1 defines no binary
encoding. *(AC9; `test_single_model.py`.)*

## 2. Headers

**R2.1** Defined keys: `kind`, `not`, `scheme`, `unit`, `modules`. `not`
records a format this document is explicitly NOT — Goal 0002 emitted
`not=jstg-v1` to mark its output as not-yet-the-spec. A v1 reader MUST NOT
treat it as a version claim, and MUST NOT reject a document on its value: it is
provenance, not semantics. *(The AC10 review noted a v1 reader validating a
document whose own header says `not=jstg-v1`; that is intended and now stated.)*
 Order is
emission order and is canonical.

A key MUST appear at most once: two headers with the same key and different
values are a contradiction the reader cannot resolve. `modules` MUST be present
and MUST name at least one module — R2.2, R3.1-R3.4 and R5.2 all quantify over
the declared modules, so a document declaring none satisfies every one of them
vacuously while the reader reports "valid" having checked nothing.

*Both stated after AC10 round 8: the code enforced them and the rule did not
name them.* *(`features.KNOWN_HEADERS`; the five headers of `bundle.txt`;
`test_frozen_bundle_is_accepted`;
`test_R2_1_a_header_key_appears_at_most_once`;
`test_R2_1_an_EMPTY_modules_list_is_refused`.)*

**R2.2** `modules` is a comma-separated list naming every module the document
describes. Every `stg`, `export` and `status` record MUST refer to a module in
it. *(`modules=C1Prim,C2Data,C3Clos,C4Rec,C5Unar,C6Xmod,C7Reject`.)*

**R2.3** `scheme` names the identity scheme. v1 defines `module.occ`: an
identity is a module name, a `.`, and an occurrence name. The module part
carries NO dot in v1 — every corpus module is flat (`C1Prim`, `C6Xmod`), and
per ADR 0009 v1 specifies what the corpus uses. A dotted module such as
`Data.List` is therefore refused by a v1 reader, and support for it is part of
the `hierarchical-modules` feature, reserved in section 6. *(`scheme=module.occ`;
`validate.IDENTITY`; the AC10 review found this restriction real in the code and
absent from this rule.)*

**R2.4** A header key that is neither defined in R2.1 nor prefixed `x-` MUST be
refused. An unrecognised header is not assumed harmless.
*(`test_unknown_NON_prefixed_header_is_rejected`.)*

**R2.5** A key prefixed `x-` is optional. A reader MUST accept it, MUST NOT
interpret it, and MUST name it in its verdict.
*(`test_unknown_OPTIONAL_field_is_accepted_and_named`.)*

**R2.6** `requires` names features the reader must implement. v1 implements
NONE, so any `requires` value MUST be refused. *(`SUPPORTED_FEATURES` empty;
`test_unknown_REQUIRED_feature_is_rejected`.)*

## 3. Records

**R3.1** `stg  <module>  <sha256>` — a canonical digest of that module's STG
body. One per module in `modules` order. The digest covers the body from its
banner line; content before the banner is refused, not skipped.
*(`observe.stg_body`; `bundle.body_digest`.)*

**R3.2** `export  <identity>` — one exported identity, `module.occ` per R2.3.
Sorted. Fifteen in the corpus. *(`identity.extract`.)*

**R3.3** `ref  <from-module>  <to-identity>` — a cross-module reference.
Sorted. Three in the corpus, all from `C6Xmod`. *(`ref C6Xmod C1Prim.addPrim`.)*

**R3.4** `status  <module>  ACCEPT` or
`status  <module>  REFUSE  form=<f>  reason=<r>  source=<file>:<line>` — the
admissibility verdict. *(`status C7Reject REFUSE form=unpackClosure#`.)*

**R3.5** A document MUST NOT carry a path or a nondeterministic token. This
covers a record's KIND and every field, and a header's KEY and value — the
whole document, not records alone. Refused tokens: `/` and `\` (a path,
absolute OR relative, in either separator), `pid=`/`pid:`/`pid <digits>`,
`hostname=`, and an ISO timestamp `YYYY-MM-DDThh:`.

*Widened from "no field of any record may contain `/`" after AC10 round 8
found the code refusing six token classes and scanning two surfaces that the
rule named none of — "a check with no rule there is a defect" cuts both ways,
and the code was right. The reader and the emitter share one pattern
(`validate.LEAKY`, `bundle.LEAK`), asserted equal, because two readers
disagreeing about what a leak is would let one publish what the other
refuses.* *(Goal 0002 F8: `NO_LEAK` once printed over
`source=oracle/0002/corpus/C7Reject.hs:15`; `test_leak_detects_every_arm_it_claims_to`.)*

## 4. Forms the corpus uses

**R4.1** v1 admits exactly these applied forms, and a document applying any
other MUST be refused as `unclassified-stg-form`:

| form | kind | what it reaches |
|---|---|---|
| `+#` | primop | unboxed Int addition |
| `+##` | primop | unboxed Double addition |
| `int2Double#` | primop | representation change |
| `word2Int#` | primop | representation change; unarise-introduced |
| `I#` | constructor | boxes an `Int#` |
| `D#` | constructor | boxes a `Double#` |
| `(#,#)` | constructor | unboxed 2-tuple, return position |
| `unpackClosure#` | primop | **DENIED**, see R5.1 |

*(Measured across all seven post-unarise dumps; `refuse.forms_in_dump`.)*

**R4.2** The unboxed sum `(# Int# | Char# #)` and the unboxed 2-tuple are the
only unboxed shapes v1 defines. *(`C5Unar.hs`; `C5Unar-stg.txt`.)*

**R4.4** A `let-no-escape { ... }` block introduces JOIN BINDERS. A join
binder is printed with `\j` in place of `\r` or `\u`, carries
`[LclId[JoinId(n)(...)]]` binder info, and may be `Rec`. v1 admits it as a
binding form, not as a distinct node kind, and a reader MUST NOT treat `\j` as
an unknown binding. *(`C4Rec-stg.txt:36` `let-no-escape {`, line 40
`[LclId[JoinId(1)(Nothing)]`, line 41 `{even} \j [k]`; two join binders in
that post-unarise dump; `C4Rec-stg-initial.txt` carries `JoinId` too.)*

*Added after the AC10 review found ADR 0009's decision text names the
let-no-escape while this document omitted it — a construct the corpus applies
and the spec did not specify. The first version of this rule described `\j`
from assumption; the wording above was read off the dump.*

**R4.3** Unarise MAY introduce forms absent from the source. `word2Int#` is the
instance in the corpus, from `Note [Casting slot arguments]`. A form so
introduced has no source line, and a diagnostic naming it MUST report line 0
rather than fabricate one. *(`refuse.source_location`;
`test_R4_3_introduced_form_reports_line_zero`.)*

## 5. The one error condition

**R5.1** `unpackClosure#` reaches an info-table pointer and a raw closure
payload. A module applying it MUST carry `status ... REFUSE` naming the form,
the reason `info-table-pointer-and-raw-closure-payload`, and a source
location. A `REFUSE` record missing any of the three is invalid.
*(`C7Reject-stg.txt:17`, the only denied primop the corpus applies;
`validate.py` R5.1 check; `test_R5_1_refusal_without_form_reason_source`.)*

**R5.1a — SCOPE, and it is a real limit.** A v1 reader CANNOT determine that a
module *ought* to be refused **when the document carries no record of the
applied form**. Stripping `C7Reject`'s `form`/`reason`/`source` and flipping it
to `status C7Reject ACCEPT` produces a document this reader validates clean —
verified. What remains is a `stg` DIGEST, which says nothing about the module's
forms. Deciding which modules are refusable is the adapter's job (`refuse.py`,
whose classifier took thirteen review rounds), and the JSTG boundary checks
only that a refusal, when present, is well formed.

**The narrow claim is the honest one.** Flipping the verdict while RETAINING
the fields is a DIFFERENT case, and it IS refused — under R3.4, because
`ACCEPT` carrying `form=`/`reason=`/`source=` matches neither of R3.4's two
productions. The AC10 confirmation round found the wider claim false for
exactly that document: the form was in the record the whole time, and R4.1
names it DENIED. Closing the remaining, genuinely-unknowable case would require
the document to carry the applied forms, which is a v1 encoding change and
therefore a governor decision, not a validator patch. *(`test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected`; recorded from the AC10
review's finding 1 and narrowed by its confirmation round.)*

**R5.2** Refusal propagates: a module reaching a refused module through a
cross-module reference is itself refused. The graph is `modules` per R2.2 —
library-mediated reachability is out of scope for this rule and belongs to the
boundary check. *(`propagate_refusal`; Goal 0002 review 11 finding 2.)*

## 6. Known unspecified — reserved feature names

Per ADR 0009 these are NOT v1 rules. A producer emitting one MUST declare the
feature; a v1 reader refuses it under R2.6.

| feature | covers |
|---|---|
| `safepoints` | safe-points, stacks, TSOs, blackholes, PAPs |
| `casts` | width and `Addr` unarise casts, incl. the UNRESOLVED `int2Addr#`/`addr2Int#` |
| `ffi` | `__primcall`, `__ffi_*` foreign calls |
| `concurrency` | exceptions, STM, async, MutVars, weak/stable pointers, threads |
| `unboxed-shapes` | sums and tuples beyond the 2-sum and 2-tuple |
| `sized-numerics` | sized ints/words and `Float#` |
| `hierarchical-modules` | dotted module names, e.g. `Data.List` (R2.3) |

Reserved so a later goal EXTENDS rather than discovers. Each arrives with its
rules and its fixtures together, in the goal that can exercise it.
