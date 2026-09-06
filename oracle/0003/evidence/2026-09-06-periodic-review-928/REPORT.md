<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic in-depth review — review-877..HEAD (review-928)

Fresh session, cleared context, no prior contact with the tree. Recorded by
the governor; the reviewer's harness blocked its own write.

Range: `review-877` (`3c169f6f`)..`c6139ce7`, 51 commits, 62 files,
+6666/−133. HEAD moved twice during the review, to `7c25c5f9` then
`a7fcc632`; the diff over that span is documents only — no `.py`, no
`Makefile`, no spec — so every finding holds. Read-only: no tracked file was
edited. Green baseline established first: `make check-report` 17/17, EXIT 0.

**Verdict: 5 HIGH, 10 MEDIUM, 10 LOW. No CRITICAL.**

## Findings

| # | sev | file | one line |
|---|---|---|---|
| H1 | HIGH | `oracle/0003/AC-STATUS.md:7,58-60` | "Measured at `b09320cc`" over three measurement vintages — and the guard added in this range mechanically causes it |
| H2 | HIGH | `AC-STATUS.md:15,19,25,49` | AC-STATUS and the completion draft state incompatible values for AC1, AC5 and the round count |
| H3 | HIGH | `patches/ghc/jstg/view.py:139-146` | `jstg diff` prints "order-only; not different" at rc 0 about a pair differing by exactly an R3.2 violation |
| H4 | HIGH | `tests/foundation/test_corpus_observed_frozen.py:3-13` | Its premise is false: `make validate` catches all three mutations. Demonstrated |
| H5 | HIGH | `patches/ghc/jstg/validate.py:296-322` | v1 cannot express the refusals R4.1 and R5.2 require; the diagnostic asserts a false premise |
| M1 | MED | `Makefile:90,107-109` | 17 checks documented as "sixteen"/"thirteen" in five places, three lines above a recipe printing 17/17 |
| M2 | MED | `test_refuse.py:759`, `test_gate_covers_all_suites.py:87` | `unittest.main()` placed BEFORE a class; 4+1 tests vanish on a direct run |
| M3 | MED | `test_spec_coverage.py:439-464` | The guard for round 13's HIGH passes with that bug reinstated. Demonstrated |
| M4 | MED | `test_corpus_observed_frozen.py:219-248` | Named for the gate wiring; never reads the Makefile |
| M5 | MED | `test_spec_coverage.py:254-262` vs `:331-361` | Two span algorithms; `_rule_span("R5.2")` is 1134 chars against a frozen 302 |
| M6 | MED | `scripts/validate_handoff.py:285-306` | The two branches of `iter_handoff_paths()` enumerate different sets |
| M7 | MED | `validate.py:229-232` | A duplicated module in `modules=` is misreported as an stg ordering defect |
| M8 | MED | `test_validate_handoff_root_is_unset_in_gates.py` | Review 871's M7 half-applied: Makefile scan landed, runtime disclosure did not |
| M9 | MED | `test_single_model.py:74,241,622,450` | Scope floors of `> 8` against a 66-file population; the encoder scan has no floor |
| M10 | MED | `Makefile:132` | `ready` depends on `review-status`, so "make ready EXIT 0" is unachievable for most of a cycle |

LOW: Makefile `(190 tests)` vs 299 actual; 5.33s of `time.sleep` = ⅓ of the
jstg suite; R3.5 never scans the magic line; `.PHONY` duplicate + three
omissions; the handoff titled "seven decisions" with nine and no SPDX;
`assertNotIn` over an empty frozenset; a test that punishes making a comment
accurate; "23 rules" where there are 24; feature work continuing during the
mandated stop (51 → 53); and substantial detector redundancy.

## H4 — verified by the governor, and it is the governor's error

MANIFEST.json contains all **106** files under `patches/ghc/corpus/observed/`,
each with a FULL sha256 and byte count, and `validate_handoff.py` compares
both. `make validate` is the FIRST prerequisite of `make check`.

Re-measured in MAIN:

    baseline               validate rc=0
    corpus mutation        validate rc=2
      - manifest size mismatch patches/ghc/corpus/observed/C1Prim-stg-initial.txt
      - manifest hash mismatch patches/ghc/corpus/observed/C1Prim-stg-initial.txt
    restored               validate rc=0

Commit `07e6f612` claimed *"Nothing pinned their bytes. Three mutations
survived the whole gate."* It reported two columns, `foundation=` and
`corpus-phase=`, and called that the whole gate. **`make validate` was never
run.** A claim measured against 2 of 17 checks, reported as all of them.

**The test is still worth keeping, for a reason that appears nowhere in it**,
and which the governor then measured:

    corpus edit + `make hashes`   validate rc=0   <- MANIFEST silently re-pinned
    same state                    foundation rc=2 <- test_every_observed_corpus_file_is_frozen FAILS

`make hashes` regenerates MANIFEST wholesale, so a fixture edit plus one
routine command re-pins it silently. A hash literal in a test file shows up as
a conscious diff line. MANIFEST is stronger for DETECTION; the test table is
stronger against SILENT RE-PINNING. That justification makes 253 lines of
apparent duplication load-bearing instead of accidental.

## H1 — the guard produces the defect it was added to prevent

`AC-STATUS.md` says *"Measured 2026-09-06 at `b09320cc`. (An audit found the
previous version's totals were HEAD values while the SHA named an earlier
commit; the SHA and the numbers must move together or neither can be
reproduced.)"*

Measured by AST-counting test methods at each commit:

    review-877   63 / 29 / 18 / 157 = 267
    b09320cc     66 / 29 / 18 / 169 = 282   <- the SHA the document names
    HEAD         74 / 31 / 18 / 176 = 299   <- the numbers the document carries

And the adjacent `204` is that evidence file's own figure from `27b91f17`;
re-running those twelve modules at HEAD gives 226.

Review 871's M3 was exactly this defect. Its repair added
`test_documented_suite_counts.py`, which forces the breakdown to equal the
tree — so the `299` is a HEAD value *because the guard goes red until it is* —
while **nothing forces the SHA to move with it.** The guard does not prevent
the defect the parenthetical describes; it produces it, every time a test is
added and the number alone is refreshed.

## H3 and H5 — divergences no single-file mutation can find

**H3.** `diff` asserts "order-only; not different" at rc 0 between the golden
bundle and one whose exports are swapped — a pure R3.2 violation. `_semantic`
sorts records, so the property it erases is the property they differ by.
Traceable: the string predates record order being normative (`ac3ad898`);
`validate.py` gained the R3.2 rule in `f274f497`; `tuple(sorted(b.records))`
was added later still, by `fb8f9c2d`, to fix duplicate records comparing
equal. The docstring justifies the HEADER sort; no justification is written
for the record sort, and three normative rules now sit under it.

**H5.** `validate.py:296-322` applies R5.1's content rules to EVERY REFUSE
record. R5.2's propagated refusal carries no form and no source line, so no
conforming v1 document can describe one. R4.1's unclassified-form refusal
trips *"refuses form 'quotRemWord2#', but R5.1 denies 'unpackClosure#'; a
refusal citing an ADMITTED form is incoherent"* — and the premise is false:
`quotRemWord2#` is precisely the unadmitted case. Blast radius is bounded
today because `bundle.assert_membership` hard-pins the seven-module split, so
neither document can be written by the current pipeline. The defect is in the
format and its validator.

**Neither is findable by mutating a single file, which is why eighteen rounds
of mutation testing did not surface them.**

## The ratio — the reviewer's central judgement

    class                 files  inserted  share
    Production Python         7       128   1.9 %
    Test Python              15      2172  32.6 %
    Markdown                 33      3334  50.0 %
    Generated data            6       984  14.8 %
    Makefile                  1        48   0.7 %

Test lines per production line **17:1**; markdown per production line
**26:1**. Nine of 52 commits touched non-test production Python; two of those
changed only diagnostic strings and one removed an `if True:`, so **roughly
six commits changed program behaviour.** The largest single production change
is `cli.py` +41; the largest test change is `test_single_model.py` +569,
rewritten ten times.

> Three of five HIGHs and four of ten MEDIUMs are errors *in* the guards, the
> counts, or the records — not in the product. The marginal round is now
> producing more new claims to verify than defects to fix, and each new claim
> lands in a document that nothing checks. **The ratio is the finding.**

## The suite as a liability

Not volume — habit: *a repair aimed at a reported instance leaves a
near-identical sibling standing rather than replacing it.* Hence three
dataclass detectors, two `parse` detectors, two span algorithms, two module
scopes, and a duplicated R4.1 test across packages. `test_single_model.py` is
663 lines for 10 tests, ~200 of them narrative about rounds 11–17, and a
maintainer cannot tell which of three overlapping detectors is load-bearing.

Python-version coupling runs the opposite way to expectation: no deprecated
node types, so an upgrade will not break it — it will silently **stop finding
things**. `ast.NamedExpr` (3.8), `ast.MatchAs` (3.10) and `ast.TypeAlias`
(3.12) each bind a name and match none of the four enumerated binding forms,
all green today.

**No documented re-pinning procedure exists.** Between `NORMATIVE_DOCS` (23
digests over normalised text), `CORPUS_FILES` (106 over raw bytes),
`RULE_DIGESTS` (24), `RESIDUE_DIGEST`, `SECTION_ORDER`, `RULE_SECTION` and
MANIFEST/SHA256SUMS, fixing one typo in the spec is red in four to five places
across three files, and `make hashes` silences only the manifest half.

## Product code — where NOT to spend effort

Read in full: `canonical.py`, `validate.py`, `features.py`, `cli.py`,
`schema.py`, `view.py`, `refuse.py`, `bundle.py`. *"In better shape than the
surrounding apparatus."* Specifically sound: `parse`/`write` honestly total
and honestly lossy with the blank-line loss stated in R1.4;
`_read_document` correctly the single door, enforcing UTF-8/CR/trailing
newline on bytes; R5.2's pairwise check transitively correct; `refuse.py`'s
boundaries structural rather than enumerated, each with a measured
counter-example. Review 871's H1, L1, L2, L4, L5, L8 verified properly closed
against the tree.

## Checked and found clean

**No unapplied repair in this range** — checked mechanically, not by reading
prose: every added non-comment line ≥12 chars in every `.py/.sh/.nix/.hs/.java`
file searched for in the working tree. Ten (commit, file) pairs showed dropped
lines; every one was superseded by a later commit touching the same file.
Zero silent drops.

MANIFEST/SHA256SUMS consistent at 7351 entries. `LEAKY` and `LEAK`
byte-identical as R3.5 claims. No `FIXME CLAUDE:` markers outside frozen
evidence. `test_bundle.py:169-196` named the best-built test in the range.

## What the reviewer did NOT examine

The AC10 rounds themselves (by instruction); **no mutation testing at all** —
every "this test is guarded" statement rests on reading, with two in-memory
exceptions; `patches/ghc/identity/` and `sentinel/observe.py` as product code;
`tests/provenance/` (215 modules, 118 gated by nothing); 14 of the 20 evidence
directories added in the range; six large test modules not read line by line;
no clean-clone run; the Nix flake, `spikes/`, and most of `scripts/`.

And explicitly: *"Whether the tests are adequate to their criteria. A passing
test proves the code does what the test checks. Nothing here establishes that
AC1–AC9's tests check what AC1–AC9 require."*
