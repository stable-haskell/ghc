<!-- SPDX-License-Identifier: Apache-2.0 -->
# MEDIUM-R — withheld fix, and the approval it needs

> **Restored 2026-09-10 from corruption.** This file was 18,684,253 bytes and
> 344,057 lines across commits `a1f3b58b`, `637e77f2`, `bd571ce3`, `3b4afadc`;
> it holds only 204 distinct lines, of which 79 are a single stray character
> prepended to a repeat of line 1. The real 155-line document was intact at
> the **end** of the file, after 343,903 junk lines, and is what follows.
> Restored by keeping that tail verbatim and re-adding the SPDX and title
> lines, which the corrupted file had lost. **No line of content was dropped**
> — every distinct non-junk line in the corrupted file is present here,
> checked by set difference. Nothing was reworded, reordered or summarised.
>
> First bad commit `f42aba8c` (6,639 -> 13,481,895 bytes); last good content
> is `cb9883f3`, but that is a **different, earlier** document — the report was
> rewritten in between, so `cb9883f3` is not a substitute and was not used.
> The MANIFEST/SHA256SUMS entries change with this commit by design: they
> attested a corrupt file.

**`medium-r.patch` — third draft. NOT verified, and `git apply --check`
passing means only that the syntax applies, not that the semantics work.**

Two earlier drafts are kept under `superseded/`, and the second failed for a
reason worth recording: it *relocated* `work-out.bin` and `omit-write.bin`
into a `wscratch` directory but **never passed `write_scratch` to
`_sandbox_profile` at any call site**. Moving a file into a directory grants
no access to it. I described that draft as "supplies `write_scratch` at both
write-test call sites" when the diff did no such thing, and I called it
complete on the strength of `git apply --check` — a syntax check. Twice.

This draft, 7 hunks:

* passes `write_scratch=scratch` at **both** executed call sites, verified by
  grepping the diff for `_sandbox_profile(.*write_scratch=scratch)` — 2 hits;
* in the writes-outside test, keeps the **default** profile asserted to
  contain no `file-write*` at all, then generates the profile actually
  executed with `write_scratch=scratch`;
* in the drop-one test, gives **both** arms the same scratch, so
  `omit_write={"work"}` is the only variable that changes between them, and
  asserts the omitted profile lacks the *scratch* allow rather than the
  work-wide one;
* enforces the boundary it claims: `scratch` must resolve to a **strict**
  subdirectory of `work`, so `work` itself, `cp/`, and a symlink resolving
  outside are all rejected with `ValueError`;
* creates no directory — the caller owns that; the earlier draft's `mkdir`
  inside the profile builder was a side effect in a pure function.

**Draft 4 adds the missing regression**,
`test_the_trust_anchors_are_not_writable_but_scratch_is`. It attempts the two
writes that actually matter and requires both to FAIL:

* `ghcjvm.probe.write` -> `cp/ghcjvm/runtime/Launch.class`, the classpath the
  next launch loads (measured before the fix: 6484 bytes -> 1);
* `ghcjvm.probe.write2` -> the `.sb` profile this launch was given (measured
  before the fix: rewritten to `(allow default)`, after which the next launch
  listed the home at count=252).

With an adjacent control that must SUCCEED: `ghcjvm.probe.workwrite` into
`scratch/allowed.bin`, under the same profile. Without that control the test
could pass by denying everything. It also asserts both anchors are unchanged
byte-for-byte, so a write that fails silently after truncating cannot pass.

Relocating a rule is not evidence the weakness is closed; this is what would
be.

**Status: 7 hunks, 175 lines, unapplied and UNVERIFIED.** `git apply --check`
passes, which establishes syntax only — I have twice mistaken that for
semantics on this patch. Running it needs a complete export and the
infrastructure budget is spent; see `BUDGET-REVISION-PROPOSAL.md`, which asks
for exactly one bounded job.


## The failing control, specified

A red control must reintroduce the defect through the **production path**,
not trip on an interface mismatch. Passing `write_scratch=` to the old
signature raises `TypeError` — that demonstrates the parameter is new, and
nothing about the weakness.

**The correct control:** inside the patched `_sandbox_profile`, replace the
scratch grant with the old work-wide one —

    lines.append(_allow_write_work(work))          # was: (scratch)

— leaving every call site and both write tests unchanged. Expected result:
`test_the_trust_anchors_are_not_writable_but_scratch_is` fails with
`write=ok bytes=1` and a changed `Launch.class` SHA256, because a work-wide
grant covers `cp/` again. `test_writes_outside_work_are_denied_and_work_
write_succeeds` should also fail on its default-profile assertion, since the
default profile would emit `file-write*` once more.

If reverting that one line leaves the suite green, the regression is not
testing what it claims and the patch is not ready — the same standard every
other instrument in this goal was held to.

## Draft 6 — what changed from draft 5

* **Anchors compared by SHA256, not size.** A same-length overwrite is
  precisely the corruption a size check cannot see, and "byte-level" was the
  word I used for a size comparison.
* **Runs against an isolated copy of the classpath** (`cp-probe`). The red
  control writes to a real `Launch.class`; corrupting the shared fixture
  would cascade into every unrelated test that loads it.
* Edits are AST-scoped with asserted match counts. Draft 4's first-occurrence
  replacements landed in `test_each_measured_allow_is_necessary`, which
  precedes both write tests and also contains `_sandbox_profile(self.work)`
  — so `scratch` was referenced where it was never defined, and the real
  `omit-w-full.sb` call was left untouched. Verified now by inspecting each
  function in the patched source: the unrelated method has 0 occurrences,
  the writes test 1, the drop-one test 2.
* Compiles, and a `symtable` walk reports no undefined `scratch` reference.

## Draft 7 — the finite list, checked

Draft 6 was not complete, and the gap was one I had been told about and
still missed: **there are two production assertions, not one.**
`test_writes_outside_work_are_denied_and_work_write_succeeds` has one, and
`test_profile_does_not_allow_slash_or_all_tmpdir` (original line 959) has
another. I scoped my AST edit to the first method and reported the
assertion count from that method alone, so the second would have failed
under the new default. Re-reading the complete patched source — not the
diff, not a grep count — is what found it.

Draft 7:

* **both** production assertions now require `assertNotIn("file-write*")`.
  Verified by re-reading the patched source: `assertIn(_allow_write_work
  (self.work)` occurrences remaining, **0**;
* the builder docstring describes the **intended** behaviour instead of
  still declaring MEDIUM-R unfixed, and no longer says "three assertions".
  The historical declaration stays in `evidence/`, not in the source;
* the promised boundary is now **asserted**, not just claimed:
  `test_write_scratch_boundary_is_enforced` rejects `work` itself, `cp`, a
  descendant of `cp`, and a symlink resolving outside, with a genuine
  subdirectory accepted as the control so the rule is not vacuous.

Status: 8 hunks, unapplied, **unverified**. `git apply --check` is syntax.
The finite list is now checked; running it needs the bounded job in the
budget proposal.

## Static pre-flight — what can be checked without spending the run

Done so the one bounded job is not wasted on an error a read would have
caught. All read-only, on the patched source.

**Name resolution.** Both new tests resolve every loaded name against
module-level imports, assignments and their own locals: **0 unresolved**.
`hashlib`, `shutil` and `tempfile` are all imported.

**Caller census — 26 `_sandbox_profile` call sites, enumerated by AST.**
The question that matters is whether any existing caller silently loses a
write it needs. It does not:

* 18 callers pass no write keyword. All are read-side or deny-side probes —
  order guards, `/Users` denials, the home-credential and sibling-TMPDIR
  tests, `_launch_probe`. None writes.
* `test_each_measured_allow_is_necessary` (3 sites) drop-ones `omit_read`
  and `omit_sys` keys only. Its "full profile still runs" arm needs no write:
  emit and `Launch` complete with none, measured rc=0 `values=3`.
* 8 sites opt in with `write_scratch` — the two write tests, the trust-anchor
  regression, and the five boundary assertions.

**`omit_write` still gates.** The new emit sits inside the existing
`if "work" not in omit_w:` block, so the drop-one arm passing
`write_scratch=scratch, omit_write={"work"}` yields no write allow, and
omission remains the only variable between the two arms.

**What this does not establish.** Whether `sandbox-exec` actually denies the
two anchor writes at runtime, whether the scratch control still succeeds
under the narrowed profile, and whether the boundary rejections raise where
expected. Those need execution. This pre-flight only rules out the failure
modes that a static read can rule out — which is exactly the class of error
that wasted both prior R06 attempts.
