<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC10 round 16 — fresh independent review

**Verdict as delivered: BLOCKED BY 3 CRITICAL/HIGH.**

Recorded by the governor because the reviewer's harness blocked its own `.md`
write. Rounds 8, 9 and 12 left no evidence directory at all and survive only
as commit messages; this round is written down so it does not join them.

Reviewer method: two `git clone --local --no-hardlinks` mirrors, seeded with
`cp -Rp patches/ghc/sentinel/build`, `PYTHONDONTWRITEBYTECODE=1`, exit codes
captured without pipelines, each mutation asserting its anchor occurs exactly
once, and each mirror asserted to CONTAIN the code under test before any
SURVIVED was trusted. 34 gate mutations; 6 positive controls KILLED, 4 no-op
controls SURVIVED.

## Findings

| # | sev | finding | mutation | result |
|---|---|---|---|---|
| HIGH 1 | HIGH | a round-tripping binary encoding of the document, in ONE function, wired into the CLI, survives the gate | `bin_bytearray` | SURVIVED at two commits |
| HIGH 2 | HIGH | the same predicate never visits a `lambda` | `bin_lambda` | SURVIVED at two commits |
| HIGH 3 | HIGH | the normative-document freeze is an allowlist omitting the seam ADR and both architecture documents | `doc_adr0001`, `doc_design`, `doc_ifacemap` | all SURVIVED, no-op controls SURVIVED |
| M1 | MED | pre-unarise corpus dumps that two normative documents call "read-only" are pinned by nothing | `corpus_pre`, `corpus_pre_c5`, `corpus_pre_joinid` | SURVIVED; post-unarise control KILLED |
| M2 | MED | the digest is blind to trailing whitespace three ways, two unnamed by the concession | `ws_nbsp`, `ws_first_indent`, `ws_hardbreak` | SURVIVED; indent control KILLED |
| M3 | MED | the bytes-encoder scan is the only scan in its file with NO positive control | structural | — |
| L1 | LOW | `_scanned_sources()` roots are enumerated, not derived | measurement | 66/614 tracked `.py`, 0 unaccounted |
| L2 | LOW | six non-`test_`-named modules under `tests/` fall in neither stated bound | measurement | — |

### HIGH 1 — the predicate was a ten-name vocabulary

`BYTES_PRODUCERS` held `to_bytes, from_bytes, pack, unpack, encode, decode,
tobytes, frombytes, dumps, loads`. A codec built from `bytearray`, `bytes()`,
`memoryview`, `ord` and `chr`, with its magic written
`bytearray([0x4A, 0x53, 0x54, 0x47, ...])` so no `b"..."` literal appeared,
named none of the ten. Measured on the mutated tree: `names_document=True`
(all three fields), `produces_bytes=False`. It produced 1462 real bytes and
round-tripped equal to the original text, through an eighth CLI subcommand.

`ctl_predicate` — the same codec written the obvious way — KILLED. **The
repair worked against the mutation it was written for and against nothing one
step to the side of it.**

### HIGH 2 — `ast.Lambda` is neither `FunctionDef` nor `AsyncFunctionDef`

A module-level `emit = lambda b: ...` using `to_bytes`, `.encode` AND bytes
literals over all three document fields — every ingredient the predicate looks
for — was invisible to the walk. **Round 12 found this exact blind spot at the
entry-point scan and closed it there; the scan added in round 15 reintroduced
it.** The class repaired at one instance, seventh running.

### HIGH 3 — a lease list is not a content gate

Round 15's repair added `docs/architecture/` to
`scripts/agent_leases.PROTECTED_PREFIXES`. That list governs which paths an
agent may be *granted write access to*; no gate target reads it to compare a
document against anything. Round 15's own attack still passed. Three
inversions survived with no-op controls also surviving (so the files are
reachable and were not rejected for an unrelated reason):

* `JSTG-V1-DESIGN.md`: "a binary encoding ... must represent the same abstract
  JSTG model and preserve canonical hashing" → "**is part of v1** ... **need
  not** preserve canonical hashing" — a normative design document asserting
  the exact opposite of R1.6.
* `adr/0001-post-unarise-jstg-seam.md`: "normalized, deterministic, versioned"
  and "may not import GHC internal modules" → "goals rather than requirements"
  and "**may** import". This is the ADR creating the seam v1 exists to
  normalise, whose Decision paragraph R3.5 and AC6 implement.
* `GOAL-0003-INTERFACE-MAP.md`: a fixture's "read-only" → "WRITABLE".

The set had grown 1 → 4 → 5, one document per attack.

## Three claimed repairs re-verified with the reviewer's own attacks — all hold

| id | mutation | result |
|---|---|---|
| `ctl_ac10_weaken` | AC10's own wording "no unresolved critical/high" → "no unresolved critical" | KILLED |
| `ctl_normdocs_swap` | swap `adr/0009` out of `NORMATIVE_DOCS` for `adr/0001`, count kept at five | KILLED |
| `ws_ctl_indent` | indent `## 6. Known unspecified` by four spaces | KILLED |
| `probe_new_rule` | add a new normative rule `**R5.3**` to the spec | KILLED |

## Rule map

All 24 rules (R1.1–R5.2, R5.1a included) map to code or to an explicit,
tested statement of absence. No rule is unmapped. R5.1a correctly has no
enforcing code — it states a limit, and
`test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` pins that limit so
the rule must be rewritten if the reader ever gains the ability.

The gaps are in R1.6's enforcement quality (HIGH 1, HIGH 2), in what pins the
DOCUMENTS stating the rules (HIGH 3, M2), and in what pins the FIXTURES the
rules cite (M1, R4.4's row).

## Bounds the reviewer stated

* **The survivals are the findings; the kills bound nothing.** 0 misses over 6
  designed-to-die mutations bounds the miss rate at ~3/6 = 50% — which is to
  say, not usefully at all.
* R2.x/R3.x/R5.x enforcement was read and mapped, **not mutated** this round.
  Those rows record structure, not fresh falsification.
* `corpus_pre` first reported `foundation=2` from an unrelated supervisor
  flake, not the mutation; re-run in isolation it SURVIVED. Attributed
  correctly only because it was re-run.
* **UNRESOLVED, reported rather than rounded:** whether `ws_nbsp` misleads a
  real reader depends on the renderer. What is measured is that the digest
  cannot see it and the line ceases to be a CommonMark blank line. The
  document was not rendered, so no claim is made about any specific viewer.
