<!-- SPDX-License-Identifier: Apache-2.0 -->
# Positive-HIT wherefrom acceptance

`Main.hs` is the HIT-required sibling of the conditional
`where-from/` fixture (same forced-probe discipline, same pinned
imports, same mutable-MBA raw path). Every leg REQUIRES a positive
HIT on both backends: raw flag `1`, `Just` decodes on both the raw
and `getIPE`-wrapper paths, and typed `InfoProv` equality across all
four decodes. A miss anywhere fails the run. Success prints exactly
`wherefrom-hit:ok\n` (17 bytes). Each failed predicate has a distinct
error label and must fail the run.

## Why native needs `-finfo-table-map` and JVM needs no flag

Native GHC emits the info-table provenance map only when
`-finfo-table-map` is passed; without it the IPE map is absent, the
primop has nothing to find, and `whereFrom#` always returns flag `0`
(the conditional suite's native legs therefore exercise the miss leg
only, and its README forbids claiming a native HIT from them). The
`WhereFromEntry` corpus procedure records the same rule: without the
flag the flag/info rows collapse to `0`/`miss` on every runtime, and
only `-finfo-table-map` captures are differential evidence. So the
native legs of this suite add `-finfo-table-map` to the compile argv —
a native-only flag; it is not a JVM option and must never be passed
to the installed `jvm-unknown-java25-ghc` driver.

The JVM backend needs no flag because IPE publication is part of its
default link: `Linker.publishConstructorIpe` publishes each linked
constructor's entry into `IpeRegistry` at link time, before Main
(`IpeRegistry`: "Publication happens at link time before Main;
entries are immutable after"). There is no opt-in switch — a HIT for
the probe constructor is the default-profile expectation, and a miss
is an honest signal (unpublished key), which this fixture treats as
failure. The JVM legs therefore keep the default compile profile
untouched (`-O1` / opt-in `-O0`, no extra flags).

## Predicates (all HIT-required, all backend-agnostic)

The forced probe (`case mkProbe 41# of p@(Probe _) -> do`, one
evaluated `p` shared by all calls) is observed twice through the raw
path and twice through the wrapper path; provenance is compared as
typed `InfoProv` values (`Eq`), never as bytes:

1. `wherefrom-hit:flag-not-hit` — both raw flags must be `1` (a miss
   fails; there is no miss leg here).
2. `wherefrom-hit:hit-empty` — both 72-byte images must differ from
   the `0x5A` sentinel (hit fills the entry).
3. `wherefrom-hit:raw-miss-decode` — both raw typed decodes must be
   `Just`.
4. `wherefrom-hit:wrapper-miss` — both `getIPE` wrapper decodes must
   be `Just`.
5. `wherefrom-hit:raw-decoded-unstable` — the two raw typed decodes
   must be equal (semantic same-input-same-output).
6. `wherefrom-hit:wrapper-decoded-unstable` — the two wrapper typed
   decodes must be equal.
7. `wherefrom-hit:raw-wrapper-decoded-disagree` — raw decode must
   equal wrapper decode (same primop, same key, both paths).

No pointer words, padding, or addresses are compared: byte images are
compared only against the sentinel, never against each other. No
flag value, descriptor, or provenance string appears in stdout:
those are link-defined or target-defined and must never be
byte-compared across runtimes. The raw decode happens INSIDE the
pinned MBA lifetime via `ipeProv`/`peekInfoProv` with `keepAlive#`
covering the whole IO action; no `Ptr` outlives its owner.

## Scope

Constructor domain only, matching the implemented slice: a single
`Probe Int#` with a `NOINLINE` builder. Imports are the public
surface plus pinned `GHC.Internal.InfoProv.Types` (`InfoProv (..)`,
`InfoProvEnt`, `getIPE`, `ipeProv`, `peekInfoProv`) only — the same
direct-`getIPE` core the conditional fixture uses because the
wrapper's defining module `GHC.Internal.InfoProv` is absent from the
JVM closure snapshot.

`tests/e2e/test_packaged_haskell_wherefrom_hit.py` mirrors the
conditional test leg-for-leg (installed JVM `-O1`, opt-in JVM `-O0`,
native `-O0`/`-O1` via `jvm_sandbox.launch`/`native_inputs`,
exact-bytes/empty/exit-0, loud `NOT-ACCEPTANCE` skips, embedded
source mirror byte-assertion, installed-driver staleness check) with
one difference: the native compile argv adds `-finfo-table-map`.
Both backends require exit 0, exactly 17 stdout bytes, and empty
stderr. The existing demo and sandbox helpers provide sanitized
environments, restricted filesystem access, no network, owned
process cleanup, and separate stdout/stderr logs. Compile wall
limits are 1,800 seconds; runtime wall limits are 120 seconds;
native runtime CPU is limited to 60 seconds. Sources and artifacts
are retained before execution.

The prepared install must be refreshed with the current wherefrom
RTS and compiler before JVM qualification, using the accepted boot
snapshot and frontend producer. The test checks the installed driver
against this tree, reads the install's recorded JDK, and never
installs, rebuilds the frontend, or falls back to a cached Main
program.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_WHEREFROM_HIT_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_wherefrom_hit.PackagedHaskellWherefromHit.test_native_O0 \
    tests.e2e.test_packaged_haskell_wherefrom_hit.PackagedHaskellWherefromHit.test_native_O1 -v
GHC_JVM_WHEREFROM_HIT_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_wherefrom_hit.PackagedHaskellWherefromHit.test_01_installed_O1 -v
GHC_JVM_WHEREFROM_HIT_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_WHEREFROM_HIT_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_wherefrom_hit.PackagedHaskellWherefromHit.test_02_installed_O0 -v
```

## Non-goals (explicit)

- The conditional `where-from/` fixture and
  `test_packaged_haskell_wherefrom.py` stay separate and unchanged;
  this suite does not replace or subsume them.
- The original d37/`3310255a` RED in `out/wherefrom-bound-20261016/`
  is preserved, unmodified, as read-only reference.
- No public-wrapper snapshot expansion: `GHC.Internal.InfoProv`
  stays out; the direct-`getIPE` core is the pinned mechanism.
- No full-domain claim: thunks, PAPs, and other non-constructor
  carriers are out of scope (JVM refuses them with a named fault;
  native inspects any current info pointer), so HIT qualification
  here covers the single-word constructor domain only.

Status: QUALIFIED 4/4 2026-10-16 (native `-O0`/`-O1` with
`-finfo-table-map`, installed JVM `-O1`, JVM `-O0` opt-in; exact
17B/empty/0; proof in `out/wherefrom-hit-bound-20261016/`).
Establishes actual HIT + typed decode; no non-Con,
public-wrapper, or full-heap claim. Missing selectors produce
explicit `SKIP (NOT ACCEPTANCE)` results; a skip is never a passed
acceptance case.
