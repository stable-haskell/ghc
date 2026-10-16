<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell wherefrom acceptance

`Main.hs` reaches the `whereFrom#` primop family through pinned base two
ways: raw via `import GHC.Prim (whereFrom#)` (the primop is deliberately
hidden from `GHC.Exts`), and through base's wrapper core via
`import GHC.Internal.InfoProv.Types (InfoProv (..), InfoProvEnt, getIPE,
ipeProv, peekInfoProv)` plus `import GHC.Internal.Ptr (Ptr (..))` for the
typed entry view. Both paths decode provenance to typed `InfoProv` values
and compare semantics, never raw bytes. Success prints exactly
`wherefrom:ok\n` (13 bytes). Each failed predicate has a distinct error
label and must fail the run.

## Semantic repair (final RO recommendation)

The d37 fixture (source `3310255a`) asserted byte-identity of the two
72-byte entry images (`wherefrom:image-unstable`) and RED on JVM: the two
images legitimately differ because the target contract produces fresh
per-call CString copies with privacy-distinct owners, so `img1 == img2` on
HIT contradicts the contract. That invalid byte-identity assumption is
REMOVED; no pointer words or padding are compared anywhere. The repaired
fixture compares TYPED SEMANTIC VALUES (`InfoProv` `Eq`) instead. No
caching was added, no runtime or oracle was changed, and the original RED
stands preserved, unmodified, in `out/wherefrom-bound-20261016/` (read-only
reference: native `-O0`/`-O1` 2/2 PASS, installed JVM `-O1` runtime rc 1
`wherefrom:image-unstable`, stdout 0/stderr 252B).

## Surface (reachability evidence, HEAD d67e8374)

- Pinned primop: `WhereFromOp "whereFrom#"` (`primops.txt.pp` row 714),
  `a -> Addr# -> State# s -> (# State# s, Int# #)`, implemented by
  `WhereFromFamily` (Codegen-owned handler), `WhereFromOps`, and the
  registered `Primops` Spec.
- Pinned base use: `GHC.Internal.InfoProv.Types.getIPE` (source spelling
  `whereFrom##`, STG-normalized to `whereFrom#`). The bootlib JSTG doc
  `GHC.Internal.InfoProv.Types.jstg.json` is in the 204-doc closure (seed
  line 141) and references `whereFrom#` exactly once, in exported worker
  `getIPE1`. That worker's primop footprint is exactly
  `{byteArrayContents#, keepAlive#, newPinnedByteArray#,
  unsafeFreezeByteArray#, whereFrom#}` — all five implemented — with no
  foreign references (the `lookupIPE` ccall is isolated in `$wlookupIPE`).
- The fixture calls `getIPE` directly with the pinned
  `GHC.Internal.InfoProv.whereFrom` core
  (`getIPE obj Nothing $ \ent -> Just <$> peekInfoProv (ipeProv ent)`)
  instead of `GHC.InfoProv.whereFrom` because the wrapper's defining module
  `GHC.Internal.InfoProv` is absent from the closure (only its `Types`
  submodule ships), so the public wrapper cannot link on JVM under the
  current snapshot. The direct import is stable at both `-O0` and `-O1`;
  depending on `-O1` cross-module inlining of the absent wrapper would be
  an optimization-level-dependent link. Direct `GHC.Internal.*` imports in
  fixtures are precedented (e.g. the `stdin-wakeup` packaged fixture).
- The raw path decodes its HIT inside the pinned MBA lifetime through
  typed `ipeProv`/`peekInfoProv`, with `keepAlive#` on the MBA covering the
  whole IO action (the pinned `allocaBytes` Alloc135-141 precedent). No
  `Ptr` is returned for decoding after its owner drops; on a miss no decode
  is attempted and the decode is `Nothing` by construction.

## Predicates (all conditional, all backend-agnostic)

The hit flag is link-defined on both runtimes (native: info-table map
presence; JVM: `IpeRegistry` publication), and provenance bytes are
target-defined, so the program asserts conditional invariants internally
and prints a fixed marker — the clock pattern (`clock:ok`):

1. `wherefrom:flag-domain` — both flags must be in `{0, 1}`.
2. `wherefrom:flag-unstable` — two raw calls on the same closure must
   return the same flag (same-input-same-output).
3. `wherefrom:decoded-unstable` — the two raw typed decodes
   (`Maybe InfoProv`) must be equal (semantic same-input-same-output;
   replaces the removed byte-identity check).
4. `wherefrom:raw-wrapper-decoded-disagree` — the raw typed decode must
   equal the `getIPE` wrapper typed decode (same primop, same key, both
   paths, compared as values).
5. `wherefrom:presence-flag-disagree` — `Just` vs `Nothing` presence of
   all three decodes (both raw, wrapper) must agree with the hit flag.
6. `wherefrom:miss-clobbered` — flag `0` requires BOTH buffers
   byte-identical to the `0x5A` sentinel (miss-leaves-buffer-untouched,
   the native `PrimOps.cmm` / JVM `WhereFromOps` guarantee).
7. `wherefrom:hit-empty` — flag `1` requires BOTH images to differ from
   the sentinel (hit fills the 72-byte entry; the `WhereFromCheck`
   `hit-buffer-filled` precedent).

No pointer words or padding are compared: byte images are compared only
against the sentinel, never against each other.

No flag value, `Just`/`Nothing` branch, descriptor, or provenance string
appears in stdout: those are link-defined or target-defined and must never
be byte-compared across runtimes.

## Scope

Constructor domain only, matching the implemented slice: a single
`Probe Int#` with a `NOINLINE` builder. Thunks, PAPs, and other carriers
are deliberately refused with a named fault on JVM (never a faked miss)
while native inspects any current info pointer, so non-constructor
carriers cannot appear in a differentially stable fixture. The 72-byte
buffer recipe (pinned array, freeze, `Addr#` alias, frozen-byte snapshot)
mirrors `UnpackClosureNativeMain.whereFromDesc`; the probe/builder
discipline mirrors `WhereFromEntry`.

`tests/e2e/test_packaged_haskell_wherefrom.py` copies this exact source
into fresh directories outside the checkout. Native GHC compiles it
separately at `-O0` and `-O1`. The installed CLI compiles fresh source at
`-O1`; a separate explicit opt-in covers `-O0` after `-O1` qualification.
Only the resulting jar is copied into the JVM run directory. Both
backends require exit 0, exactly 13 stdout bytes, and empty stderr. The
existing demo and sandbox helpers provide sanitized environments,
restricted filesystem access, no network, owned process cleanup, and
separate stdout/stderr logs. Compile wall limits are 1,800 seconds;
runtime wall limits are 120 seconds; native runtime CPU is limited to 60
seconds. Sources and artifacts are retained before execution.

The prepared install must be refreshed with the current wherefrom RTS and
compiler before JVM qualification, using the accepted boot snapshot and
frontend producer. The test checks the installed driver against this tree,
reads the install's recorded JDK, and never installs, rebuilds the
frontend, or falls back to a cached Main program.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_WHEREFROM_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_wherefrom.PackagedHaskellWherefrom.test_native_O0 \
    tests.e2e.test_packaged_haskell_wherefrom.PackagedHaskellWherefrom.test_native_O1 -v
GHC_JVM_WHEREFROM_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_wherefrom.PackagedHaskellWherefrom.test_01_installed_O1 -v
GHC_JVM_WHEREFROM_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_WHEREFROM_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_wherefrom.PackagedHaskellWherefrom.test_02_installed_O0 -v
```

Native default runs in this test omit `-finfo-table-map`, so a native
PASS here must NOT be claimed as a native HIT: without the flag native
always misses and the suite exercises the miss leg only.

## OWED (not claimed by this fixture)

- Native hit-path observation with `-finfo-table-map` (without the flag
  native always misses; the flag is intentionally not passed here so the
  legs mirror clock/timer exactly). Owned by the `WhereFromEntry` corpus
  capture procedure with expected-output files. `-finfo-table-map` HIT
  qualification is OWED later: conditional-marker scope here, not a
  full-domain claim.
- `GHC.InfoProv.whereFrom` / `GHC.Internal.InfoProv` wrapper-module
  snapshot extension for JVM linking, if a later goal adopts it.
- JVM Linker IPE-publication observability for user constructors (hit vs
  honest miss on JVM is link-defined; this fixture accepts either).
- Runtime re-admission of closure binding `getIPE1`: its only recorded
  held cause (unimplemented `whereFrom#`) predates this slice, which
  registers and implements the primop; re-admission is the integrator's
  runtime gate.

Status: REPAIRED (source-only) 2026-10-17 — the semantic repair above is
applied but UNRUN: re-qualification on all four legs (native `-O0`/`-O1`,
installed JVM `-O1`, opt-in JVM `-O0`) is OWED to the integrator's leased
window. The original d37/`3310255a` RED stands preserved, unmodified, in
`out/wherefrom-bound-20261016/` (native `-O0`/`-O1` 2/2 PASS, exact
13B/empty/0; installed JVM `-O1` runtime rc 1
`wherefrom:image-unstable`, stdout 0/stderr 252B). Missing selectors still
produce explicit `SKIP (NOT ACCEPTANCE)` results; a skip is never a passed
acceptance case.
