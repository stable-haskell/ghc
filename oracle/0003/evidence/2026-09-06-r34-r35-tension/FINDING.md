<!-- SPDX-License-Identifier: Apache-2.0 -->
# R3.4 `source=` vs R3.5 path ban

HEAD `a713adbe`. Read-only. Spec not edited.

## Finding

**THE SPEC IS CONSISTENT.**

R3.4 requires a REFUSE record to carry `source=<file>:<line>`. R3.5 forbids
`/` and `\` in every field of that record. Together they require a
slash-free file token. They do not demand opposite things of one document.

The tension exists only if `<file>` is read as "filesystem path, including
directories." That reading is not in the spec. The documents that cannot
satisfy both are the stale `bundle-run{1,2,3}.txt` files, which put a
relative path in `source=`. Those are not legitimate v1 documents; they
are F8 leftovers. A v1 document uses a slash-free token (the emitter
writes a basename) and satisfies both rules.

## 1. Is `<file>` specified as a basename?

**Unspecified.** Exact R3.4 text (`docs/spec/JSTG-V1.md:109-111`):

```
**R3.4** `status  <module>  ACCEPT` or
`status  <module>  REFUSE  form=<f>  reason=<r>  source=<file>:<line>` — the
admissibility verdict.
```

The word "basename" does not appear in that rule, or anywhere else in
`JSTG-V1.md`. The citation is `status C7Reject REFUSE form=unpackClosure#`,
which does not mention `source=` at all.

R3.5 (`:113-117`) then constrains the token:

```
Refused tokens: `/` and `\` (a path, absolute OR relative, in either
separator), …
```

It names `/` and `\` as path. It does not say "therefore `<file>` is a
basename." The joint effect is: whatever `<file>` is, it must not contain
those separators.

Code, not spec: `validate.SOURCE_LOC` (`validate.py:45-46`) is
`^[A-Za-z0-9_.-]+:\d+$`, commented "per R3.4, with no path separator
(R3.5)". That is the reader encoding the joint constraint. It is not
spec text.

## 2. What the emitter produces

`refuse.source_location` (`refuse.py:265-286`) always formats
`{display_path(hs)}:{line}`.

`refuse.display_path` (`refuse.py:249-262`) is:

```
return hs.name
```

The docstring is a stated invariant, not an accident of one path:

- title: "The source file's BARE NAME, for a canonical diagnostic."
- history: F8 truncated at `'oracle/0002/corpus/'` and published
  `source=oracle/0002/corpus/C7Reject.hs:15`
- "The module is already named in the record, so the basename loses
  nothing."

Every REFUSE diagnostic goes through `source_location` (`refuse.py:454,
461, 470, 478`). `bundle.canonical_status_line` copies the `source=`
field from that diagnostic into the document. There is no second
code path that writes a directory component.

Today's golden `patches/ghc/corpus/observed/bundle.txt` has
`source=C7Reject.hs:15`. `jstg validate` on it: rc=0.

The tracked `bundle-run{1,2,3}.txt` have
`source=oracle/0002/corpus/C7Reject.hs:15`. `jstg validate`: rc=2, first
diagnostic R3.5 (path in the field), and also R5.1 (`SOURCE_LOC` rejects
the same token as "not `<file>:<line>`"). Those files also lack `stg`
records (R3.1), so they are not a clean R3.4-vs-R3.5 minimal pair.

## 3. Can a legitimate v1 document need a slash in `source=`?

**No.** What forbids it:

1. **R3.5** — `/` and `\` in any field are refused, relative or absolute.
2. **The status record already names the module.** R3.4's `<file>` is a
   diagnostic locator, not the module identity (R2.2 / the `status`
   module field). Two files with the same basename would be two files
   for the same v1 module name; v1 module names are unique in `modules`
   and, per R2.3, carry no dot. `hierarchical-modules` is reserved
   (section 6), not v1.
3. **Corpus layout.** All seven sources sit in one directory,
   `oracle/0002/corpus/{Module}.hs`. A subdirectory does not change the
   module name or the basename the emitter writes.
4. **The emitter invariant** `hs.name`, and **the reader charset**
   `SOURCE_LOC`, both refuse a directory component. Those are
   implementations of R3.5 on this field, not a second spec rule.

A producer that put `source=subdir/C7Reject.hs:15` would satisfy a
path-reading of R3.4 and violate R3.5. v1 does not require that producer
shape. The golden document satisfies both rules with `C7Reject.hs:15`.

## 4. Regression test for a path in `source=`

**Named test:**
`patches/ghc/adapter/test_bundle.py` ::
`BundlePathIndependenceTests.test_bundle_contains_no_path_token`

It builds a bundle from the live emitter and asserts no line contains
`/`. A sibling,
`test_bundle_is_independent_of_corpus_location`, asserts the bundle is
byte-identical when the corpus is copied to another directory.

`test_c7_refused_with_location_and_form` only `assertIn("C7Reject.hs:15",
msg)`. A path `…/C7Reject.hs:15` still contains that substring, so that
test would **not** catch the regression.

### Mutation (isolated mirror, not the worktree)

- Mirror: `git archive HEAD` of `a713adbe` → `/tmp/jvm-ghc-r34-r35-mirror`,
  `git init && git add -A && git commit`, `git ls-files` = 7310.
- `PYTHONDONTWRITEBYTECODE=1`. Sentinel `build/` seeded with `cp -Rp`.
  Sentinel not scored (H8).
- Anchor `    return hs.name` occurs **exactly once**
  (`refuse.py:262`).
- **No-op** (comment only on `refuse.py` SPDX): adapter, identity, jstg
  rc=0. **SURVIVED.**
- **Mutation:** `return hs.name` → `return str(hs)` (path, not basename).
- **KILLED** adapter. First killer:
  `test_bundle_contains_no_path_token`. Also red:
  `test_bundle_is_independent_of_corpus_location`,
  `test_committed_bundle_matches_what_build_text_emits`,
  `test_R4_3_introduced_form_reports_line_zero` (expected
  `C5Unar.hs:0`, got a path).
- jstg stayed green: it validates the **tracked** golden, which was not
  rebuilt. The catching tests are the emitter tests in adapter.

File restored after the row. Spec and main checkout untouched.

## Bound

Checked: R3.4 and R3.5 spec text; `display_path` / `source_location` /
`canonical_status_line`; golden vs `bundle-run{1,2,3}` under
`jstg validate`; `SOURCE_LOC`; corpus directory listing; the display_path
mutation above.

Not checked: Windows `\` on a real basename; a corpus with two files of
the same basename in different directories (v1 has no such module pair);
whether Goal 0002's original F8 write-up matches this reading; a
`jstg validate` of a *rebuilt* leaking bundle after the mutation (the
adapter tests already cover emission).

No spec edit proposed.
