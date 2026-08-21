<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage1 fwrite IfaceDynFlags probe

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe **not** edited.
No native-ghc derivation build. Stage2 check compiler **not** executed.
E6/E7 **not** started.

## Result

No live-recipe proposal. Copy stage1 **runs** `--version`,
`--print-libdir`, and `--info` (rc 0) and **SIGKILL (signal 9)** on
`-c Dummy.hs` and `-c Empty.hs` with empty stdout/stderr. Orig stage1
compiled both modules with identical argv (except `argv[0]`), env, and
`-package-db`.

Orig Dummy `.hi` stores IfaceDynFlags. `cpp-options.signature` is
`(00000000000000000000000000000000) []` — `opt_P_signature` /
`toolSettings_opt_P_fingerprint` is `fingerprint0` with no way `-optP`
strings. Copy did not produce a `.hi`, so a field-by-field orig/copy
IfaceDynFlags diff **does not exist**.

`--info` of the two stage1 binaries: 95 keys, **3** value diffs, all
`$topdir` expansions (`unlit command`, `LibDir`, `Global Package DB`).
Haskell CPP flags and C compiler flags are equal. Those three diffs
are not IfaceDynFlags members. Stage1 `lib/settings` files are
byte-identical.

## Failure record (copy `-c`)

- Dummy compile: `rc = -9`, `signal = 9`, stdout empty, stderr empty,
  timeout false, `Dummy.hi` absent
- Empty compile: same
- Not claimed as the E5 flags root cause (INV-TEST-002)

## What is proven

- **FACT:** copy stage1 compile is SIGKILL; orig compile succeeds with
  fwrite detail.
- **FACT:** orig stored `opt_P_signature` is fingerprint0 `[]`.
- **FACT:** settings files equal; `--info` hashed-CPP extras equal.
- **NOT PROVEN:** a differing IfaceDynFlags member on copy (no `.hi`).
- **NOT a recipe:** do not turn SIGKILL, LibDir, or unlit path into a
  knob.

## Interrupted leftovers

See `interrupted/`. Hashed only. Not a comparison pair.

## Layout

- `run_probes.py` — this experiment
- `probes/orig/` — version, info, Dummy.hi + iface dump
- `probes/copy/` — version, info, SIGKILL compile.json
- `decoded/` — info-diff, orig dynflags, probe JSON
- `proposal.md`, `conclusion.json`, `measurements.json`
