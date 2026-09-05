# Goal 0002 AC10 — TENTH independent review

Read-only review at `77b51d0c`, the first with `make ready` green at the
reviewed HEAD. Verdict: **AC10 cannot be marked satisfied** — one HIGH.

## Finding 1 — HIGH. The AC8 frontend verdict was false, and its arm could not fail

`AC-STATUS.md` claimed frontend plugins are **UNRESOLVED-BY-CONSTRUCTION**:
"A FrontendPlugin REPLACES the compilation pipeline, so there is no exported
STG to inspect."

That is wrong. `Ac8Frontend.hs` never called `GHC.load` — its own comment said
so — so the absence of STG was **chosen by the fixture**, not a property of
frontend plugins. The arm asserted `HEADER not in fe_text`: it verified the
absence of output its own fixture declined to generate, and therefore could
not fail.

The reviewer refuted it with one fixture. A frontend plugin that installs a
static Core pass AND drives the pipeline (`setTargets`, `load LoadAllTargets`)
produces real adapter STG. Reproduced independently by the supervisor:

    adapter header present: 1
    rewritten token 515151#: 1

This is finding 8-1's class a second time — a criterion answered by a
measurement that does not address it — and the supervisor accepted it because
it was a convenient answer, having explicitly asked the reviewer whether the
verdict was "sound or an excuse".

Fixed: `Ac8FrontendRw.hs` is the real demonstration, the arm now requires the
rewrite to be PRESENT under `--frontend` and ABSENT without it, and both halves
were observed. AC8 is DEMONSTRATED for all three plugin kinds.

## Finding 2 — MEDIUM. The record was two rounds stale

`AC-STATUS.md` said 13 arms in one place and 12 in another (the tree has 15),
"eight reviews" when nine had run, and the history table recorded nothing from
round 9 or the periodic review. Worse, `refuse.py`, `rerun_criteria.py` and the
corpus Makefile each cite "ninth AC10 review, finding N" as the provenance of
current code while `oracle/0002/evidence/` had no round-9 directory — the
findings that produced `BINDER_SIG`, the stderr sidecar and the `bundle.txt`
refresh existed only as source comments. Corrected, and both missing rounds
filed.

## Finding 3 — LOW/MEDIUM. `stg_body` is strict against a real stdout prefix

`--make` writes `[1 of 1] Compiling ...` and `-ddump-timings` writes timing
lines to STDOUT before the banner; the round-9 sidecar only redirects stderr.
`-c` is clean and the corpus Makefile uses `-c`, so no committed artifact is
affected, but anyone regenerating with `--make` gets `FAIL-CLOSED: N bytes
before the banner` with no hint why.

## Finding 4 — LOW. `STRING_LIT` assumes quotes pair

GHC emits an unpaired `"` for a `'"'` `Char#` literal and for a type-level
`Char`, both verified in real dumps. Two such quotes straddling a `[LclId] =`
could blank a region terminator. The reviewer could not construct it: the `;`
after every alternative and binding resets `bound` first. Recorded, not
repaired.

## Negative result: fourth consecutive independent clearance on fail-open

Instrumented sweep over 7 corpus dumps, 8 fixtures and 12 fresh scratch dumps:
**222 tokens, 124 suppressed by the predicate, 12 of them application-shaped —
all 12 genuine type mentions. Zero fail-open.** Attacked with a wrapped
`__ffi_static_ccall_unsafe` head (a 62-char symbol overflowing 100 columns),
`Proxy '"'`, nested local binder signatures, `n <= 10 =>`, `Proxy "a = b"`,
GADT contexts, operator binders, `forall k (a :: k)`, records, newtype
deriving, mutual recursion, unboxed sums, and the `narrow8Int#` family.

All four `want=2` controls were checked individually and fail for their stated
reason, not via argparse. `Ac8TcPlugin` is a real typechecker plugin
(`tcPlugin`/`tcPluginRewrite` on a `Nat` family).

**The reviewer's recommendation, adopted:** stop re-attacking
`_in_type_position` — four independent negatives is enough — and spend the next
round's budget on the corpus's unexercised shapes.
