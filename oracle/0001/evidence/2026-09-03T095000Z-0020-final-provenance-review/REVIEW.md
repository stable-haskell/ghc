<!-- SPDX-License-Identifier: Apache-2.0 -->
# Final adversarial provenance review — Goal 0020

Reviewer: independent, cleared-context, read-only. Subject HEAD `839d269`.

## Verdict

**ACCEPT-WITH-ERRATA on the measurement; NOT COMPLETABLE at `839d269`.**
Three P1 findings, all record/consistency defects rather than evidence
defects. The underlying reproducibility result stands. Resolved in `e4dbab9`.

## AC6

AC6 is a disjunction: "reproduces the binary SHA-256 **or** the Nix output
hash." The binary clause is met. The reviewer independently verified the live
third realization: path valid, deriver `9zvzh4…`, `bin/ghc` `4239868a…`,
subtrees `bin sha256-jQC+…` / `lib sha256-5zE8…` / `share sha256-M5QY…`,
`nix-store -q --hash` equal to the manifest's `sha256:11i3ib8j…`.
AC1–AC3, AC5, AC7–AC9 and AC12 hold; AC11 is the completion commit's job;
Goal 0001's acceptance text is unchanged since the goal graph (`2d7906c`).
The NAR clause is not met and is recorded as such.

## Sufficiency

Two clean pairs was the reviewer's own bar, and it re-derived the arithmetic:
at the observed ~0.7 `-j` flip rate, one clean pair occurs ~30% of the time by
chance and two ~9%. Census re-derived independently: 28,880 compared, 248
differing = 139 nonce + 109 non-nonce (73 `cache/build`, 19 `config.log`, 11
stage `cache/*`, 5 `logs/*`, 1 `.hi`), 0 under `bin`/`lib`/`share`. None of the
residue blocks completion. Supervision sound: true maximum silence was
300/165/165 s against the 3600 s cap.

## P1 findings (all resolved in `e4dbab9`)

1. **Live launch gates committed** — three `AUTHORIZED` files, `make check` RED
   at `839d269`; the reported green predated them.
2. **Manifest bound two derivations** — four `inputs` entries kept the
   superseded identity; the verifier checked none of them.
3. **No gate record for the certified HEAD** — now `…090000Z-completion-gates`.

## P2

Per-realization hashes lived only in untracked scratch; pair-1 README
undercounted the non-nonce class (109 in five classes, not 96 in two);
heartbeats record no peak RSS or process counts, a stated deviation from the
goal's resource budget; `nix_output_hash` identifies the third realization
only.

## Correction to the subject's own record

The wall-time spread (6673/3258/2913 s) was attributed to cache warmth. The
reviewer checked the timeline and **excluded** contention: the slow first build
ran alongside light tooling while the two fast builds overlapped a 7 GB restore
and compare. Thermal throttling (the host is a MacBook Air), E-core scheduling
of a serial build, and page cache remain candidates. Open, not explained.

## Process

40 commits since `review-596` at review time; the 45-commit reservation falls
in the next slice.
