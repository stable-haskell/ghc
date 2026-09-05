# Goal 0002 acceptance criteria — current state

Everything below is derived from the tree, not from commit prose. Numbers were
measured at the time of writing and are reproducible with the commands named.

**This file was rewritten on 2026-09-06.** Eight review rounds had layered
historical narrative on top of it; each section was accurate when written and
several had come to contradict the table (eighth review, finding 6). The
previous version is kept verbatim as
`evidence/AC-STATUS-2026-09-06-superseded.md`. Current state comes first here;
history is below it and is labelled as history.

## Current state

| AC | criterion (abbreviated) | state |
|---|---|---|
| 1 | hook demonstrated after unarisation, with sentinel | DEMONSTRATED |
| 2 | general backend has no GHC-internal dependency | DEMONSTRATED (thin) |
| 3 | no Cmm/native/info-table detail in what is emitted | DEMONSTRATED (thin) |
| 4 | byte-identical bundles across builds and paths | DEMONSTRATED |
| 5 | deterministic, referentially complete symbols | DEMONSTRATED |
| 6 | unsupported STG forms fail with precise diagnostics | DEMONSTRATED |
| 7 | native GHC green; disabled path non-invasive | DEMONSTRATED |
| 8 | plugin transformations appear in exported output | DEMONSTRATED (all three kinds) |
| 9 | adapter patch small, documented, isolated | DEMONSTRATED (patch only) |
| 10 | independent review finds no unresolved critical/high | SATISFIED |

Measured 2026-09-06 at `c64ef381`: 76 unit tests (refuse 34, bundle 13,
identity 11, boundary 8, observe 10); `rerun_criteria.py` 15 arms, 0 failed;
`ac4_rerun.py` 3 builds at 3 distinct paths, one hash, control moves it;
`ac8_rerun.py` PASS; bundle `9917dd52`.

Reproduce:

    python3 patches/ghc/rerun_criteria.py        # 15 arms
    python3 patches/ghc/adapter/ac4_rerun.py     # AC4
    python3 patches/ghc/ac8_rerun.py             # phase check, needs the overlay

## Why two criteria are marked "thin"

**AC2.** The check is an allowlist over Haskell sources, but `backend/` holds
one placeholder `.java` file, so it scans one file and the allowlist is
exercised by nothing. It strengthens when Goal 0004 populates that tree.

**AC3.** The Cmm scan covers 7 emit files, but six are 20-21 byte
`ACCEPT module=Cn` lines; only `C7Reject.refuse` carries content.

## AC8: demonstrated for a Core plugin, after being wrongly claimed once

**Now demonstrated, narrowly.** `patches/ghc/plugin/Ac8Marker.hs` is a real
Core plugin: `installCoreToDos` appends a `CoreDoPluginPass` that rewrites the
RHS of `ac8Marker` to `424242`. `Ac8Target.hs` defines it as `0`. Compiled
through the hook with `-ddump-adapter-stg`:

    with-plugin token '424242#' present=True
    without-plugin token '424242#' present=False

Reproduce: `python3 patches/ghc/ac8_plugin_rerun.py` (0 demonstrated, 2 failed,
3 compiler absent and NOTHING MEASURED). Re-run by the supervisor in the main
checkout, not taken from the delegate's report.

**Scope, all three kinds now answered.**

  * **Core** — DEMONSTRATED. `Ac8Marker.hs` rewrites `ac8Marker`'s RHS to
    424242; the token is present with `-fplugin` and absent without.
  * **Typechecker** — DEMONSTRATED. `Ac8TcPlugin.hs` sets
    `tcPlugin = \_ -> Just ac8Tc` and solves a type family to
    `mkNumLitTy 434343`; `434343##` is present with `-fplugin` and absent
    without. Verified in source that it is a real `tcPlugin`, not a Core pass
    wearing the name.
  * **Frontend** — DEMONSTRATED. `Ac8FrontendRw.hs` installs a static Core pass
    AND drives the pipeline (`setTargets`, `load LoadAllTargets`); the rewrite
    `515151#` is present in the adapter dump under `--frontend` and absent
    without it.

    **This was recorded UNRESOLVED-BY-CONSTRUCTION and that was false** (tenth
    review, finding 1). The old fixture never called `GHC.load`, so the absence
    of STG was chosen by the fixture, and the arm asserted the absence of
    output it had declined to generate — it could not fail. The supervisor
    asked the reviewer whether the verdict was "sound or an excuse" and then
    accepted the excuse.

Reproduce: `python3 patches/ghc/ac8_plugin_rerun.py` (Core) and
`python3 patches/ghc/ac8_more_plugins_rerun.py` (typechecker + frontend). Both
re-run by the supervisor in the main checkout.

The feasibility question was nearly answered wrongly: the delegate first
reported `Have interpreter: NO` and `RTS ways: v` and was about to file
UNRESOLVED on that basis. The binary actually reports `Have interpreter: YES`
and `v thr debug thr_debug`; only `GHC Dynamic: NO` was right, and it does not
by itself decide whether `-fplugin` loads. Measuring settled it.

## The earlier false claim, kept for the record

AC8 asks that *representative frontend/typechecker/Core PLUGIN transformations
appear correctly in exported post-plugin JSTG*. It was marked DEMONSTRATED on
`98558485`, which showed the hook fires and its output is post-unarise — that
is AC1's property in AC1's words. There is no plugin fixture and no plugin run
in the tree. Withdrawn 2026-09-06 (eighth review, finding 1).

A plugin fixture is in progress. Feasibility is a real question: the overlay
reports `GHC Dynamic: NO` with RTS ways `v thr debug thr_debug`, and plugins
normally need a dynamic way. If it cannot load one, the answer is UNRESOLVED
and a governor decision about the criterion, not a workaround.

## AC9's scope limit

The patch is 7 added lines, 0 removed, across three `compiler/GHC/Driver/`
files, default off. That answers "small, documented, isolated". It says
NOTHING about reproducibility of the built compiler: the overlay was built
without the E4 wrapper, so its tool paths are not normalised and it is not
byte-comparable with the pinned oracle. See
`evidence/2026-09-06-overlay-blocker/UNRESOLVED.md`.

## Open work

  * **AC10 — SATISFIED**, on the thirteenth review's verdict at `63dd6c82`:
    *"YES — AC10 can be marked satisfied. No CRITICAL, no HIGH."* It confirmed
    round 12's A-D landed IN THE FILES, read from the working tree rather than
    the diff, because finding A had been a repair claimed in three places and
    never applied. Its three findings were record-integrity only and are fixed
    here.

    Rounds 11, 12 and 13 each returned no CRITICAL and no HIGH.

    THIRTEEN reviews plus a periodic whole-tree review. Rounds 1-10
    each found a defect in the previous repair; six of those were in one
    predicate, `_in_type_position`, and two were false verdicts of the
    supervisor's rather than code defects.

    **Round 11 found no CRITICAL and no HIGH** — the first such round. Its
    three MEDIUMs (a false rationale in a comment, an overstated propagation
    scope, a status file understating the tree) were fixed in `c64ef381`, and
    its conclusion was that with those fixed "the criterion is defensible". A
    twelfth review is checking that claim rather than the supervisor asserting
    it.

    **FAIL-OPEN is settled across five independent rounds.** Reviews 7 through
    11 each attacked it — a real application hidden inside a signature region
    and silently ACCEPTED — with real compiler output, and none produced a
    case. Round 10 swept 222 tokens across 7 corpus dumps, 8 fixtures and 12
    scratch dumps: 124 suppressed, 12 application-shaped, all 12 genuine type
    mentions. Round 11 confirmed the fail-closed edges over-refuse. Every
    defect found in thirteen rounds has been fail-CLOSED. Later rounds should not
    re-attack this predicate.
  * **`getCasts`** — same-width Int/Word and integer widen/narrow are
    ALLOW-able on `word2Int#`'s ground but were NOT added, because no pinned
    artifact exercises them and an unexercised allowlist entry is how the phase
    mismatch hid. `int2Addr#`/`addr2Int#` are UNRESOLVED: they lower to `opNop`
    with `code_size = 0`, but the result type is `Addr#`, the type
    `unpackClosure#` uses for an info-table pointer.
    See `evidence/2026-09-06-corpus-phase-mismatch/GETCASTS-REPORT.md`.
  * **Corpus coverage** — one unboxed-sum shape, so the allowlist is
    under-exercised.
  * **`(#,#)` — CLOSED** (`7fb2bfe3`). Unboxed tuple and sum constructor
    APPLICATIONS are now seen. The discriminator is that GHC prints a
    constructor NAME as commas/bars with no content, so `\(\#,*#\)` matches
    the DataCon; a naive `\(#..#\)` blob also matches `unpackClosure#`'s
    return type, which is the trap that kept this open. Measured: blob hits
    C7Reject once, discriminator zero times.

    That is NOT self-sufficient, and stating it so was wrong (eleventh review
    finding 1, twelfth finding D): a TYPE can print as a bare name too —
    `Proxy (#,#)`, measured. The pattern is safe for two other reasons, both
    verified: `_in_type_position` suppresses the type-position token, and
    `UNBOXED_CON` only ADDS to a list `classify_text` scans for the first
    DENY/unlisted entry, so a spurious match can change WHICH refusal is
    reported but never WHETHER one occurs.

## Review history — what was found, and what closed it

All thirteen reviews are filed verbatim under `evidence/2026-09-06-ac10-review*/`.
**Every one found a defect inside the previous round's repair.** Thirteen rounds, plus a periodic whole-tree review.

| # | severity | what it was | closed by |
|---|---|---|---|
| F1 | CRITICAL | same-line regex: wrapped/underscore/multi-hash primops invisible | `f733f55d` |
| F2 | CRITICAL | bundle carried no STG; body change left hash identical | `fa98affe` |
| F3 | HIGH | refusal did not propagate across module refs | `a1a3b88d`, `e573a7b9` |
| F4 | HIGH | `GHC.Exts.Heap` and others passed the denylist | `17a22896` |
| F5 | HIGH | duplicate top-level binder was not a collision | `51b1c92e` |
| F6 | HIGH | two-line and prose POSTs satisfied the witness | `952fb002` |
| F7 | LOW | prose overstated paths; artifact met the frozen bar | reclassified |
| F8 | HIGH | bundle embedded a path; `NO_LEAK` printed over it | `c56cf583` |
| F9/F10 | MED | `.refuse` unscanned; `--disabled` read nothing | `fbfdaad5` |
| H1 | CRITICAL | `!`-marked applications invisible — F1's class, reintroduced | `6bd498a5` |
| H2 | HIGH | AC7 passed on a 0-byte artifact | `4d5246e9` |
| H3 | HIGH | `::` exemption was line-granular | `6bd498a5` |
| R1 | HIGH | `ccall`/`prim` heads invisible; F1 closed without them | `174a84e7` |
| R3 | MED | `BINDER_META` key list; H3's fix caused false REFUSEs | `174a84e7` |
| R4 | MED | product existence was not evidence; proposed fix was inverted | `174a84e7` |
| 5-1 | HIGH | a `=>` context ended the signature region | `7a6a48fd` |
| 6-1 | HIGH | the `=` of `<=` ended it | `bf67639f` |
| 6-2 | MED | corpus driver regenerated the wrong phase | `bf67639f` |
| 7-1 | HIGH | `rfind("::")` took the kind's `::`, not the binder's | `a4d3349e` |
| 7-2 | HIGH | `SIG_END` matched inside a `Symbol` literal | `a4d3349e` |
| 7-3 | HIGH | the phase repair broke every consumer | `a4d3349e` |
| 8-1 | CRITICAL | **AC8 claimed on a measurement of AC1** | `3a438c54` |
| 8-2 | HIGH | an operator binder NAME defeated the denylist | `3a438c54` |
| 8-3 | HIGH | `make check OUT=…` still rewrote committed files | `3a438c54` |
| 8-4 | HIGH | the only negative control could not say why it fired | `3a438c54` |
| 8-5 | MED | STG before the banner was invisible | `3a438c54` |
| 9-1 | HIGH | nested binder signatures unprotected; first fix was a NO-OP | `38913373` |
| 9-2 | HIGH | committed AC4/AC6 artifacts were two fixes stale | `fd4227cf` |
| 9-3 | MED | a default-on warning would fail-close every consumer | `dfd3e4c4` |
| 9-4 | MED | AC1's property still labelled AC8 in the harness | `dfd3e4c4` |
| 10-1 | HIGH | **AC8 frontend verdict false; its arm could not fail** | `6b4c3415` |
| 10-2 | MED | round-9 evidence unfiled while code cited it | `5f203746` |
| 10-3 | LOW | `stg_body` strict against `--make` stdout | `dfd3e4c4` |
| 11-1 | MED | the discriminator's stated premise was false | comment |
| 11-2 | MED | propagation scope stated absolutely; libraries out of scope | comment |
| 11-3 | MED | this file understated the tree in four places | here |
| 12-A | MED | **round 11's fix was a NO-OP, asserted in three places** | `beca5180` |
| 12-B | MED | ninth status miscount | `beca5180` |
| 12-C | MED | measurement anchor named a commit where the numbers were false | `beca5180` |
| 12-D | LOW | disproved rationale survived in a second file | `beca5180` |
| 13-1 | MED | manifest stale at HEAD | `make hashes` |
| 13-2 | LOW | review table one round short of its own count | here |
| 13-3 | LOW | fail-open section credited 2 rounds, not 5 | here |

Three of these were false claims by the supervisor rather than code defects:
F7's prose, R1 recorded closed against part of its content, and 8-1, which
credited a real measurement to a criterion it does not address.

## The one reassuring negative result

Reviews 7 and 8 both attacked the FAIL-OPEN direction — a real application
hidden inside a signature region and silently ACCEPTED — and neither could
produce one. Review 8 swept the corpus, all fixtures and 25 scratch dumps: 15
applications are suppressed by the predicate and all 15 are genuine type
mentions. Every defect found so far has been fail-CLOSED: a false REFUSE, which
is noisy but not a seam hole.
