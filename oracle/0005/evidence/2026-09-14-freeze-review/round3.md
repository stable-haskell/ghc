<!-- SPDX-License-Identifier: Apache-2.0 -->
# Round 3 of the review of the Goal 0005 freeze drafts, 2026-09-14

A third fresh read-only reviewer reviewed the text answering round 2 and probed
the frontend at `-O0` and `-O1` (probes outside the repository). **No CRITICAL
or HIGH remains**: 0 critical, 0 high, 9 medium, 9 low. Under the stopping rule
fixed before this round (`freeze-review-round2.md`), the documents are committed
with every MEDIUM closed or declared. There is no round 4.

Round 2 findings the reviewer judged closed: H-A, H-D, H-E, M-1 to M-7, M-9,
M-10, L-1 to L-4, L-7, L-8. Partly closed: H-B (now M1, M2), H-C (M5), M-8 (M3),
L-6 (L7). L-5 (placeholders) is filled in the committed documents.

| Finding | Summary | Disposition in the committed freeze |
|---|---|---|
| M1 | "another" excluded self-recursive local functions (`sumTo#0 free=[n#0, sumTo#0]`) | closed: §7.6 allows an element of its own closure's `free` list |
| M2 | a join point capturing a local known function had no rule (L1 `$j#0 free=[f#0]`) | closed: §7.6 join points carry the function's lifted free variables; N08 counts the expanded list |
| M3 | "NaN-producing" undefined; GHC folds literal FP arithmetic, so the literal-only rule graded nothing | closed by a governor decision: §7.1 allows non-literal `+ - *` under a mechanical magnitude rule (operands are literals of magnitude at most 2^53, integer-to-floating conversions, or one level of such operations), keeps `/`, `sqrt` and floating-to-integer conversions literal-only; the check is part of the classifier, an instrument under §2, committed before the first program |
| M4 | commit coverage and criterion coverage did not compose | closed: §5 each round covers every source commit since activation against its own coverage |
| M5 | order test range, merges, the classifier commit, late programs | closed: §7.4 range from the adding commit, ancestor rule, uncounted programs, classifier-only commits outside the predicate |
| M6 | the classifier could change after results | closed: §7.5 predicate or vector change is an invalidating revision; other changes record verdicts before and after |
| M7 | "sum returns" not computable from JSTG v2 | closed: "multi-value returns"; the sum origin is read from source, a declared dimension; P11 reworded |
| M8 | `frames=` counts pushes; §9 named no programs | closed: §9 names P08 tail, P09 and P10 tail loops, and the classifier confirms no non-tail call in the loop body |
| M9 | partial JAR named too narrowly (`program.jar.building.tmp`) | closed: §7.3 names all three and fixes the output directory's contents |
| L1 | stale "two rounds"; placeholders | fixed |
| L2 | order test location | `tests/goal0005/` in both documents |
| L3 | "refuses that binding" | "the enclosing top-level binding" |
| L4 | audit scope wording | "for each top-level binding reachable from `entry`" |
| L5 | stack-limit fault names no identity; argv needs `--stack-limit` | §7.3 diagnostic names the identity wherever the tool reports one; N10 argv passes `--stack-limit` |
| L6 | SIGSEGV behaviour under HotSpot | §8 "send SIGKILL and SIGSEGV; hs_err kept when present"; declared bound |
| L7 | "minimized" and "the R2 program" undefined | §12 defines the bundle; §10 names the lexically first R2 program |
| L8 | pragma ban has no check; non-general flags do not change `opt_flags` | §7.1 case-insensitive scan; declared bound |
| L9 | ownership list incomplete | §7.7 lists the capture script, classifier and audit |
| 0/1/many | satisfiable, but within-category distinctness can reduce to a primop set | §7.5 declared bound |
