<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC10 round 17 — fresh independent review

**Verdict as delivered: BLOCKED BY 2 CRITICAL/HIGH (11 survivals).**

Recorded by the governor; the reviewer's harness blocked its own `.md` write.
HEAD under test `7695d34b`; the reviewer verified `git diff` over
`test_single_model.py`, `test_normative_documents_frozen.py`, `canonical.py`,
`cli.py` and `validate.py` was empty against the moved HEAD, so the findings
apply unchanged.

Method: one `--local --no-hardlinks` mirror, sentinel re-copied after every
reset, `PYTHONDONTWRITEBYTECODE=1`, `$?` on the next line, anchors asserted
unique, green baseline before AND after every mutation. The mirror was
asserted to CONTAIN the round-16 code three ways before any SURVIVED was
trusted.

## Findings

| # | sev | finding | mutation | result |
|---|---|---|---|---|
| HIGH 1 | HIGH | a round-tripping binary encoding, one function, wired into the CLI — spelled `bytes.fromhex(...)` | `bin_hex` | SURVIVED |
| HIGH 1a | HIGH | same, via module-level alias `_Buf = bytearray` | `bin_alias` | SURVIVED |
| HIGH 1b | HIGH | same, defeating the OTHER half: field names in a data table | `bin_fields` | SURVIVED |
| HIGH 2 | HIGH | a complete second semantic model, own reader and writer, `dict(...)` representation, new CLI subcommand | `alt_model` | SURVIVED |
| HIGH 2a/b/c | HIGH | a class exposing the fields as `@property`; via `setattr(self, k, v)`; `SimpleNamespace(...)` | `mod_property`, `mod_setattr`, `mod_ns` | all SURVIVED |
| M1 | MED | a second `parse` bound by TUPLE UNPACKING | `mod_tupleparse` | SURVIVED |
| M2 | MED | `_named_fields` counts `ast.arg` but not `ast.keyword` | probe | measured |
| M3 | MED | the bytes scan is the only one of four with no anti-empty guard, and its new control never calls `_scanned_sources()` | structural | measured |
| M4 | MED | the freeze derivation is an enumerated ROOT list and a hardcoded extension | `doc_newroot`, `doc_ext` | SURVIVED |
| — | null | seven validator reject branches (R2.1, R3.1×2, R3.2, R3.3, R3.4, R5.2) | 7 mutations | all KILLED |

Controls: `ctl_obvious`, `ctl_dictlit`, `ctl_newdoc` KILLED; `ctl_noop`,
`doc_untracked`, baselines SURVIVED.

### HIGH 1 — the constructor's own name is in the source, compared against the wrong set

`bytes.fromhex(...)` parses as `Attribute(value=Name('bytes'), attr='fromhex')`.
The call-target arm reads the **attribute** half, so `who == "fromhex"`. The
vocabulary arm *does* collect the `Name` id `bytes` — and compares it against
`BYTES_PRODUCERS`, which does not contain `bytes`. All four arms miss.
Measured: 5172 real bytes off the frozen corpus bundle, round-tripping to a
byte-identical canonical form, through an eighth CLI subcommand, with
`adapter-tests`, `validate`, `hashes` and `foundation-tests` all rc=0.

`ctl_obvious` — the same codec written plainly — KILLED. `ctl_noop` SURVIVED.

### HIGH 1a — the alias dimension, already solved twenty lines up

`test_a_dataclass_cannot_hide_behind_an_alias_or_attribute` exists in this same
file because round 11 showed literal decorator matching dies to
`import dataclasses as dc`. Its repair resolves each module's own import
table. `_produces_bytes` resolves nothing, so `_Buf = bytearray` survives.

### HIGH 1b — the weaker half of the conjunction

`_named_fields` reads attributes, names and (since round 16) parameters. It
does not read STRING CONSTANTS. So `SCHEMA = ("magic","headers","records")`
with `getattr(doc, f)` names zero fields, and survives even though all three
bytes arms fire. The sibling shape scan already has `_string_fields` for
exactly this, added in round 13 when `namedtuple("B", "magic headers records")`
passed. It was not reused.

### HIGH 2 — `dict(...)` is not an `ast.Dict`

The shape scan's own comment says *"A mapping with those three keys is a second
representation whatever its type."* It enforces that for the `{...}` literal
and for six constructor names. `dict` is in neither. `ctl_dictlit` — the
identical mapping as a literal — KILLED; the `dict(` form SURVIVED, carrying a
full second reader and writer that round-trips the frozen bundle.

### M4 — the derivation is an allowlist one level up, not yet load-bearing

`ctl_newdoc` (a tracked addendum under `docs/architecture/`) KILLED;
`doc_untracked` SURVIVED, which is the stated design. But `doc_newroot`
(`docs/normative/…md`) and `doc_ext` (`docs/spec/….markdown`) both SURVIVED.

Graded MEDIUM on **measured** reachability, not assertion: extracting every
`*.md` reference from all 23 frozen documents and resolving against the index,
no unfrozen document outside the roots is cited; and no tracked non-oracle
document outside the roots contains any `R1.x`–`R5.x` id or the word
"normative". Round 16's HIGH 3 differed precisely because all three unfrozen
documents there WERE cited by the spec, an AC or an ADR.

## Rule map

All 24 rules map to enforcing code or to an explicit, tested statement of
absence. **No rule is unmapped.** Two rows carry qualifications worth keeping:

* **R4.2 — PARTLY.** The inclusion half is pinned over real observations with
  an explicit control. The **exclusion** half — "beyond the 2-tuple is
  refused" — has no fixture that classifies a document applying `(#,,#)` or
  `(##)` and observes REFUSE; it rests on set arithmetic against R4.1's table.
  Open, and not new.
* **R5.1a — correctly conceded.** There is no branch; the test is one
  observation of an ABSENCE, which can only fail if the validator becomes more
  capable. That is its stated purpose: a staleness alarm, not evidence of
  enforcement.

## Bounds, as stated by the reviewer

* Eleven designed-to-die mutations, 0 misses → miss rate bounded at ~3/11 ≈
  27%. **Not a useful bound, and not offered as one.**
* Eleven mutations SURVIVED; each run individually with a green baseline
  immediately before and after.
* Two further evasions confirmed at PREDICATE level only and NOT counted as
  gate results, because they were not built into working code:
  `binascii.unhexlify`/`base64.b64decode`, and
  `getattr(n, "to_by" + "tes")(4, "big")`.
* **Not mutated this round:** `refuse.py` (R4.1–R4.4), `features.py`
  (R2.4–R2.6), R1.1's CLI guards, R3.5's `LEAKY` arms. Those rows record a
  careful read, not fresh falsification.
* **UNRESOLVED:** whether M4 is a HIGH depends on whether a document outside
  the four roots could BECOME load-bearing. Present reachability was measured;
  no scenario for future reachability was constructed.
* Methodological note from the reviewer: the seven validator mutations ran as
  a loop that timed out on its final baseline re-run. Each mutation was
  individually restored and a clean status plus green baseline confirmed
  after, so no result was read against a dirty tree — but had the timeout
  landed mid-mutation rather than on the trailing baseline, it would have.

## The finding underneath the findings

> The instrument that keeps failing is the **enumerated set** — of names, of
> constructors, of node types, of directories, of extensions. Six rounds have
> now extended an enumeration and been beaten by the next member of it. A
> repair that extends one more enumeration should be expected to fail round 18.

This is the eighth consecutive round whose headline is *the class repaired at
one instance*.
