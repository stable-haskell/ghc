<!-- SPDX-License-Identifier: Apache-2.0 -->
# H4 — ALLOW_FORMS versus spec R4.1

Measurement only. HEAD `fb8f9c2d`. `refuse.py`, `docs/spec/JSTG-V1.md`, and
tests were not edited.

**FACT.** Computed by importing `refuse.ALLOW_FORMS` and parsing the R4.1
table with the same regex `test_spec_coverage.py` uses
(`^\| \`([^`]+)\` \|` on the span from `**R4.1**` to `**R4.2**`).

## 1. Set difference both ways

R4.1 table (8):

```
(#,#)  +#  +##  D#  I#  int2Double#  unpackClosure#  word2Int#
```

ALLOW_FORMS (15):

```
(# _| #)  (# _| | #)  (# | |_ #)  (# |_ #)  (# |_| #)
(##)  (#,#)  (#,,#)  (#,,,#)
+#  +##  D#  I#  int2Double#  word2Int#
```

DENY_FORMS: `unpackClosure#`

| direction | forms |
|---|---|
| **ALLOW_FORMS − R4.1** | `(##)` `(#,,#)` `(#,,,#)` `(# _\| #)` `(# \|_ #)` `(# _\| \| #)` `(# \|_\| #)` `(# \| \|_ #)` |
| **R4.1 − ALLOW_FORMS** | `unpackClosure#` |

`unpackClosure#` is in the R4.1 table as **DENIED** (R5.1) and in
`DENY_FORMS`, not `ALLOW_FORMS`. R4.1 − ALLOW − DENY is empty. The
contradiction is **eight allowlist entries with no R4.1 row**, not a
missing deny.

`test_spec_coverage.test_every_applied_corpus_form_is_specified` compares
the R4.1 table to `forms_in_dump` on the seven **post-unarise** corpus
dumps. It never reads `ALLOW_FORMS`. That is why this gap is invisible
to it.

## 2. Dead vs live among ALLOW-only forms

**FACT.** `refuse.forms_in_dump` on the seven committed post-unarise
dumps `patches/ghc/corpus/observed/C{1Prim,2Data,3Clos,4Rec,5Unar,6Xmod,7Reject}-stg.txt`:

| form | post applications | pre (`*-stg-initial.txt`) |
|---|---|---|
| `(##)` | none | none |
| `(#,,#)` | none | none |
| `(#,,,#)` | none | none |
| `(# _\| #)` | none | none (token appears as a **case pattern** in `C5Unar-stg-initial.txt:16`, not an application; `forms_in_dump` = `['(#,#)']` only) |
| `(# \|_ #)` | none | none (pattern at `:17`) |
| `(# _\| \| #)` | none | none |
| `(# \|_\| #)` | none | none |
| `(# \| \|_ #)` | none | none |

Post-unarise applied set (the classified phase) is exactly the R4.1
table including `unpackClosure#`:

```
(#,#)  +#  +##  D#  I#  int2Double#  unpackClosure#  word2Int#
```

Pre-unarise applied set is the same minus `word2Int#` (unarise-inserted).

**All eight ALLOW-only forms are dead on the pinned corpus.** They are
live only on non-corpus fixtures:

- `fixtures/ubx-apply-adapter-real.txt` applies `(#,#)` `(#,,#)` `(##)`
  (and also `int2Word#`, which is **not** in ALLOW_FORMS; classify today
  is REFUSE `form=int2Word#`).
- `fixtures/ubx-apply-initial-real.txt` applies `(#,#)` `(#,,#)` `(##)`
  `(# _| #)` `(# |_ #)` — classify today **ACCEPT**.
- `fixtures/ubx-more-initial-real.txt` applies `(#,,,#)` `(# _| | #)`
  `(# |_| #)` `(# | |_ #)` — classify today **ACCEPT**.

## 3. Reserved feature that would own each ALLOW-only form

If the form were moved **out of v1** (section 6):

| form | feature | why |
|---|---|---|
| `(##)` | `unboxed-shapes` | 0-tuple, beyond the 2-tuple R4.2 names |
| `(#,,#)` | `unboxed-shapes` | 3-tuple |
| `(#,,,#)` | `unboxed-shapes` | 4-tuple |
| `(# _\| #)` `(# \|_ #)` | `unboxed-shapes` | 2-sum **DataCon applications**. R4.2 already names the 2-sum *type*; these tokens are not in the R4.1 table. Not width/`Addr` casts, not FFI, not sized numerics. |
| `(# _\| \| #)` `(# \|_\| #)` `(# \| \|_ #)` | `unboxed-shapes` | 3-alternative sums, beyond the 2-sum |

None of the eight is `casts`, `sized-numerics`, or `ffi`.

## 4. Candidate fixes (wording only — not chosen)

### A — NARROW the allowlist to the R4.1 table

Sketch, `refuse.py` `ALLOW_FORMS`:

```diff
     "D#",
     "I#",
     "int2Double#",
-    "(##)",
     "(#,#)",
-    "(#,,#)",
-    "(#,,,#)",
-    "(# _| #)",
-    "(# |_ #)",
-    "(# _| | #)",
-    "(# |_| #)",
-    "(# | |_ #)",
 }
```

Keep `unpackClosure#` in `DENY_FORMS`. Do not add it to `ALLOW_FORMS`.

**What would break**

- **Pinned corpus classify:** nothing. The seven post-unarise dumps do
  not apply any of the eight tokens. `test_six_accepted` /
  `test_corpus_split` stay six ACCEPT, C7Reject REFUSE
  `unpackClosure#`.
- **Goal 0002 recorded verdicts** (`oracle/0002/evidence/2026-09-06-completion/COMPLETION-RECORD.md`
  AC6: six ACCEPT, C7Reject REFUSE; golden bundle hash `9917dd52`):
  **not invalidated.** Those dumps and the bundle do not carry the eight
  forms.
- **`test_spec_coverage.test_every_applied_corpus_form_is_specified`:**
  still green (it never reads `ALLOW_FORMS`).
- **`test_refuse.py` `forms_in_dump` tests**
  (`test_ubx_apply_adapter_sees_tuple_constructors`,
  `test_ubx_apply_initial_sees_sum_constructors`): **still green.**
  They assert visibility of the tokens, not `ALLOW_FORMS` membership
  and not `classify_text` ACCEPT.
- **Classify of those fixtures would change** (not currently asserted):
  `ubx-apply-initial-real.txt` ACCEPT → REFUSE first extra form
  (`(##)` or `(#,,#)`); `ubx-more-initial-real.txt` ACCEPT → REFUSE
  `(#,,,#)` or a 3-sum con. `ubx-apply-adapter-real.txt` is already
  REFUSE on `int2Word#`.

### B — AMEND R4.1 / R4.2 to list what the classifier admits

Sketch, `docs/spec/JSTG-V1.md` R4.1 table (add eight rows):

```diff
 | `(#,#)` | constructor | unboxed 2-tuple, return position |
+| `(##)` | constructor | unboxed 0-tuple |
+| `(#,,#)` | constructor | unboxed 3-tuple |
+| `(#,,,#)` | constructor | unboxed 4-tuple |
+| `(# _| #)` | constructor | unboxed 2-sum left (pre-unarise) |
+| `(# |_ #)` | constructor | unboxed 2-sum right (pre-unarise) |
+| `(# _| | #)` | constructor | unboxed 3-sum alt 1 (pre-unarise) |
+| `(# |_| #)` | constructor | unboxed 3-sum alt 2 (pre-unarise) |
+| `(# | |_ #)` | constructor | unboxed 3-sum alt 3 (pre-unarise) |
 | `unpackClosure#` | primop | **DENIED**, see R5.1 |
```

R4.2 today: *“The unboxed sum `(# Int# | Char# #)` and the unboxed
2-tuple are the only unboxed shapes v1 defines.”* That sentence would
have to change if the table admits 0/3/4-tuples and 3-sums, e.g.:

```diff
-**R4.2** The unboxed sum `(# Int# | Char# #)` and the unboxed 2-tuple are the
-only unboxed shapes v1 defines. *(C5Unar.)*
+**R4.2** v1 defines the unboxed-sum and unboxed-tuple **DataCon applications**
+listed in R4.1, including the 0/2/3/4-tuples and the 2- and 3-alternative
+sum cons. The pinned corpus applies only `(#,#)` (and the 2-sum *type*
+`(# Int# | Char# #)`). *(C5Unar; allowlist also covers pre-unarise cons.)*
```

**What would break**

- **`test_spec_coverage.test_every_applied_corpus_form_is_specified`:**
  **FAIL.** It requires `listed == applied` on the seven post-unarise
  dumps. Adding eight forms that `forms_in_dump` never sees on those
  dumps is exactly the “spurious table entry” case the test was
  tightened to catch (AC10 review, finding 9). Passing it would need a
  **test change** (compare table to `ALLOW_FORMS`, or drop “no more”).
- **Adapter corpus tests and Goal 0002 recorded verdicts:** unchanged.
  Classifier behaviour is already the wider set.
- **Section 6 `unboxed-shapes`:** overlapping claim. The feature is
  “sums and tuples **beyond** the 2-sum and 2-tuple”. Listing 0/3/4
  tuples and 3-sums in R4.1 moves that surface into v1 and empties
  most of `unboxed-shapes`.

## Not a third option here

This note does not recommend A or B. `int2Word#` remains unclassified
(scratch adapter dump; not in ALLOW_FORMS; not in R4.1). That is a
separate getCasts question.

## Reproduction

```text
import refuse, re
from pathlib import Path
spec = Path("docs/spec/JSTG-V1.md").read_text()
table = spec[spec.index("**R4.1**"):spec.index("**R4.2**")]
listed = set(re.findall(r"^\| `([^`]+)` \|", table, re.M))
allow = set(refuse.ALLOW_FORMS)
# allow - listed ; listed - allow
```
