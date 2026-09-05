# Goal 0002 AC10 — independent review findings

Read-only review of the seam and determinism work at `13d3e7da`, commissioned
as acceptance criterion 10. AC8 and AC9 were out of scope: no overlay exists.

Verdict returned: **AC10 cannot be marked satisfied.** Two CRITICAL and six
HIGH issues unresolved.

Supervisor status: F1, F2 and F8 CONFIRMED against source on 2026-09-06. The
remainder are recorded as REPORTED and are not treated as established until
reproduced. See `../../AC-STATUS.md`.

## CRITICAL

**F1 `patches/ghc/adapter/refuse.py:28`.** `PRIMOP_APPLY` requires name, `#` and
`[` on ONE line and an alphanumeric name. A line-wrapped `unpackClosure#`
injected into C1Prim yielded `CORPUS: six accepted, C7Reject refused`, exit 0,
bundle written, hash `a5f21b43...` unchanged. Also invisible: `==#`, `+##`,
`reallyUnsafePtrEquality##`, `atomicModifyMutVar_#`, `ccall stg_unpackClosurezh`.
GHC's pretty-printer wraps wide lines, so this needs no adversarial input. The
gate looked green only because `bundle.py:100` hardcodes "C7Reject must REFUSE"
— a name check, not a property.
*Fix:* classify parsed STG, or at minimum scan `\bname#` across line breaks; derive
the expected refusal set from classification, not from a module-name constant.

**F2 `patches/ghc/adapter/bundle.py:59-76`.** The bundle carries no STG content:
header, export names, refs, verdicts. Replacing all seven dumps (~30 KB of real
STG) with 643 bytes of name-only stubs reproduced the published hash exactly.
*Fix:* include a per-module canonical digest of the classified STG body in `build_text`.

## HIGH

**F3 refusal does not propagate.** Each module is classified alone. A module
calling `C7Reject.inspect` shows a plain application, not `name#`, and is
ACCEPTED. `identity.extract` already computes cross-module refs; nothing checks
that no ACCEPTed module reaches a REFUSEd one.

**F4 `patches/ghc/identity/boundary.py:36-49`.** A `backend/` file importing
`GHC.Plugins`, `GHC.Exts.Heap` (`getClosureData`, `StgInfoTable`),
`GHC.Runtime.Heap.Layout`, `GHC.Utils.Outputable`, `GHC.Data.FastString`,
`GHC.Linker.Types`, `GHC.ByteCode.Types`, `GHC.Exts (unpackClosure#)` gives
`PASS: scanned=1 ... no GHC-internal import`, exit 0. `GHC.Exts.Heap` is the
canonical route to info tables from ordinary Haskell. `SCAN_SUFFIX` also skips
`.hs-boot`, `.hsc`, `.scala`, `.kt`, `.c`; `SKIP_PARTS` skips any `build/` or
`observed/` directory.
*Fix:* allowlist `GHC.*` as forbidden except a named set; scan by content, not suffix.

**F5 `patches/ghc/identity/identity.py:148-177, 289-309`.** Identities come from
the source export list, never from dump binders. Two distinct top-level STG
bindings both named `C4Rec.go` gave `export_count=15`, exit 0, no collision. The
`identity-collide` control passes only because `cmd_collide` injects the
duplicate it then detects — a control gated on its own injected flag.

**F6 `patches/ghc/sentinel/observe.py:119`.** The `bdb4e538` witness fix is
partial: a two-line POST (`Unarised STG:` + `C5Unar.swapTup`) still passes. The
bar moved from "empty" to "31 bytes". `compare()` never prints the witness, so
the recorded artifact is byte-identical to a pre-fix run and cannot show the fix
ran.

**F7 AC4 claim exceeds evidence.** `observed/bundle-runs.txt` records
`distinct_paths=2`; `13d3e7da`'s subject and the old AC-STATUS row say three.
Two paths, three runs.

**F8 bundle is path-dependent and prints NO_LEAK over a path.** Same corpus at
`.../mysrc` hashes `3a61198f...`; under `oracle/0002/corpus` hashes
`a5f21b43...`. `bundle.py:140` prints `NO_LEAK` while the bundle contains
`source=oracle/0002/corpus/C7Reject.hs:15`.

## MEDIUM

**F9 AC3 scans near-empty templates.** `observed/cmm-check.log` says
`scanned=6`, not 7: each of the six contains only `ACCEPT module=Cn...`, and
`.refuse` is absent from `SCAN_SUFFIX`, so `C7Reject.refuse` — the only file
with content, and one containing the string "info-table" — is skipped.

**F10 AC7 measures its own flag.** `bundle.py:118-123` returns before reading
anything: `--disabled` exits 0 even with `--corpus /no/such/dir`, and unlinks
`--out`. The `disabled-compare.txt` exit-code table is the real evidence; the
bundle half adds nothing.

## Confirmed sound

Membership genuinely precedes hashing and no bundle is written on failure
(`bundle.py:129-143`). `EMPTY_INPUT` fail-closed paths in `identity.py:154-161`,
`refuse.py:133-140`, `bundle.py:149`. The leak check does fire on a real
`/Users/` path. `--witness` is wired into both Makefiles. The `--compare` usage
error on a missing witness is a hard exit 1.
