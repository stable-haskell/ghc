<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-SHADOW-LIFECYCLE — proposal (not wired)

Do **not** edit `nix/optp_out_stable.py`,
`nix/cabal-e1-storedir-wrapper.py`, or `nix/native-ghc.nix` until an
isolated review **MAY**. Do **not** start a native-ghc build. Not
E6/E7. Preserve stable hashed `-optP` relative strings and CPP
semantics. No `-I.` / `-iquote .`. No fwrite restore.

## Proven defect

See `diagnosis.md`. Live `main()` finally `cleanup_shadow` rmtree of
shared `.p-det-optp-out-stable` races with concurrent wrap-ghc
invocations that still need their unique `@ghc.*.rsp`. Missing rsp →
pinned GHC `processArgs: no arg yet`.

## Mapping after MAY

Copy `proposed_optp_out_stable.py` over `nix/optp_out_stable.py` only.
Wrap script and `native-ghc.nix` unchanged.

Proposed helper revision 7:

1. `cleanup_created` unlinks **only** this invocation's unique
   `ghc.*.rsp` files under the shadow dir.
2. Shared immutable shadow header copies are **not** unlinked by
   `cleanup_created`.
3. `main()` finally does **not** call `cleanup_shadow`.
4. `cleanup_shadow` remains available for explicit non-concurrent /
   post-build cleanup; Nix sandbox discard covers the build tree.
5. Keep query/`--abi-hash` passthrough, `ARGV_SHAPE_ON_ERROR=False`,
   `-fobject-determinism`, no fwrite, no `-I.`.

## Non-goals

- No E6/E7.
- No Goal 0020 completion / Goal 0001 unblock / `oracle/expected/0001/`.
- No change to hashed `-optP` relative path shape
  (`.p-det-optp-out-stable/<$out-suffix>/…`).
- No broadening of pure-query allowlist.
- No `--rebuild` until a **new** drv first realization succeeds after
  the wire.
