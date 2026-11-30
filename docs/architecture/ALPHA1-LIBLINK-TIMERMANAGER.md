# ALPHA1 liblink + TimerManager strict queue

`alpha1-liblink-timermanager` (Batch 75 Slot 6B): standalone `liblink` RTS
linker extraction (stable-haskell/ghc PR `#202` equivalent) + `TimerManager`
strict queue fix (PR `#201` equivalent).

Pinned provenance: `stable-haskell/ghc` `@ 2c2ebfa8a18a017f023d3681efc98e6731281abd`,
available as `$GHC_JVM_SRC` in `nix develop` (flake input `ghc-src`).

## 1. Standalone `liblink` (PR `#202` equivalent)

Pinned sources: `$GHC_JVM_SRC/rts/linker/LoadNativeObjPosix.c`
(`loadObj`/`loadNativeObj`: `dlopen(path, RTLD_NOW | RTLD_LOCAL)`, error
out-param), `$GHC_JVM_SRC/rts/linker/SymbolExtras.c` (per-object symbol
lookup), `$GHC_JVM_SRC/rts/linker/Elf.c` / `MachO.c` (static object
loading + relocation).

What was extracted (`native-hs/driver/liblink/`):

| Pinned behavior | Extraction |
|---|---|
| `loadNativeObj` `dlopen` with `RTLD_NOW \| RTLD_LOCAL` (see Note [RTLD_LOCAL]) | `liblink_load` keeps the exact mode; eager relocation fails fast, duplicate symbols stay handle-local |
| `errmsg` out-param on load failure | `errbuf/errlen` diagnostic, always NUL-terminated |
| `lookupSymbolInObj` restricted to one object | `liblink_resolve` per-handle lookup, NULL on absent/NULL inputs |
| `unloadObj` `dlclose` path | `liblink_unload`, NULL refused |
| `stgMallocBytes`, `Rts.h`, capability/scheduler/GC coupling | removed; plain `malloc`/`free`, no Haskell heap root (INV-HEAP-002: host objects are not Haskell roots) |

What was deliberately NOT extracted: static `.o` loading (`Elf.c`/`MachO.c`
relocation application), archive loading (`LoadArchive.c`), and Mach-O/ELF
section alignment — those need the RTS code-range/GC machinery and stay
in-tree. The host dynamic loader (`dlopen`) performs relocation for shared
objects, which the harness verifies end to end.

Verification (`make -C native-hs/driver/liblink check`, also driven by the triad):

* `liblink_probe_add(40, 2) == 1042` through a `dlopen` handle proves host
  relocation of the `liblink_probe_offset` global was applied.
* Two handles exporting `liblink_dup_value` resolve to 111/222
  respectively (RTLD_LOCAL isolation).
* Corrupt bytes, missing symbols, empty/NULL paths and handles fail closed
  with diagnostics, exit non-zero nowhere except clean `FAIL` lines.
* `nm -u` on `LibLink.o` shows only libc/`libdyld` undefined symbols;
  compiling `fixtures/rts_coupled.c` (an `stgMallocBytes` caller, the way
  in-tree linker code allocates) against the same host link fails with
  undefined symbols — the regression witness that monolithic RTS coupling
  cannot link standalone while `liblink` can.

The upstream-format patch is
`patches/stable-ghc-alpha1/pr202-liblink-standalone.patch`: new-file-only
hunks adding `rts/linker/standalone/` to a pinned-tree checkout.

### 1a. Static-archive link path (`liblink.a`)

Downstream native-driver static linking consumes `liblink` as an `ar`
archive (`native-hs/driver/liblink` builds `liblink.a` via `$(AR) crus`
+ `$(RANLIB)`, overridable per target), never by recompiling
`LibLink.c` into each consumer. `make check` proves both flows:
`test_liblink` (historical direct flow) and `test_liblink_archive`
(linked against `liblink.a`), each running the full leg matrix green.
`ar t` lists the `LibLink.o` member and `nm` proves the archive
preserves exactly the three public APIs with no RTS undefineds.

Boundary: archives are link-time artifacts only. `liblink_load` of an
archive path fails closed with a diagnostic
(`liblink-archive-load-refused` / `-diagnostic` legs); truncated and
corrupt archives fail the host link or the runtime load closed, and a
memberless archive fails closed at creation or link time. Triad:
`tests/foundation/test_alpha1_liblink_archive_triad.py`.

### 1b. Driver-link wiring (`check-alpha1-toolchain`)

The gate's `alpha1-driver-link` block proves the three native artifacts
interoperate with zero Python at build/run time (INV-COMP-006): the
`alpha1-toolchain` binary resolves the host triple, the exact
driver-reported `c-compiler` word compiles `LibLink.o` and links the
harness while the driver-reported `ar`/`ranlib` words archive
`LibLink.o` into `liblink-driver.a`, the archive-linked harness runs
green against the `make check` probes, and `TimerChurn` `stress 500` /
`model 2000` / `bounds` run green. A tampered compiler or archiver word
fails its step, so the wired words are load-bearing, not decorative;
the emitted settings are scanned for the abolished markers (see
`ALPHA1-ABOLISH-GHC-TOOLCHAIN.md`). Triads:
`tests/foundation/test_alpha1_driver_link_triad.py` and
`tests/foundation/test_alpha1_declarative_cc_triad.py` (INV-QUAL-007).

## 2. `TimerManager` strict queue (PR `#201` equivalent)

Pinned sources:
`$GHC_JVM_SRC/libraries/ghc-internal/src/GHC/Internal/Event/TimerManager.hs`
(`registerTimeout`/`updateTimeout`/`unregisterTimeout`, `editTimeouts`,
`mkTimeout`, `expirationTime` with the `#15158` overflow clamp) and
`$GHC_JVM_SRC/libraries/ghc-internal/src/GHC/Internal/Event/PSQ.hs`.

Defect shape (pre-fix):

```haskell
editTimeouts mgr g = ... atomicModifyIORef' (emTimeouts mgr) f ...
  where f q = (q', wake) where q' = g q; wake = ...
```

`atomicModifyIORef'` forces only the pair to WHNF, so the edited queue
`q'` keeps every `Q.adjust` layer suspended; under rapid timeout churn
residency grows with total updates instead of live timers.

Fix (`native-hs/driver/timermanager/StrictTimeoutQueue.hs`): strict spine
(`Data.Map.Strict`) plus a strict priority field, so each update evaluates
the old chain. `LQueue` keeps the exact pre-fix lazy shape
(`Data.Map.Lazy`, bang-free fields) as the failing-first witness.
`expirationTime` mirrors the pinned overflow clamp and the `us <= 0`
immediate-fire rule; `adjust`/`delete` on absent keys are silent no-ops,
matching PSQ semantics used by `updateTimeout`/`unregisterTimeout`.

Verification (`native-hs/driver/timermanager`, live compiled Haskell, `+RTS -s`
as the independent oracle):

* `churn lazy 2000 100` vs `churn strict 2000 100`: identical op scripts
  (200k `updateTimeout`-style bumps through `modifyIORef'`, the WHNF-only
  forcing of `atomicModifyIORef'`, one `atMost` drain). Measured on
  aarch64-darwin: lazy 4.46 MB maximum residency vs strict 0.21 MB
  (~21x). Both fire exactly 2000.
* `stress 5000`: 5000 registers, 2500 cancels, rest updated, exact
  `fired=2500`, drained to zero.
* `model 20000`: scripted register/update/unregister/advance run of both
  queues against an independent sorted-list reference model; any
  divergence fails closed.
* `bounds`: negative/overflow/unknown-key/empty-drain/firing-boundary
  legs, all fail closed.

## 3. Triad

`tests/foundation/test_alpha1_liblink_timermanager_triad.py` (INV-QUAL-007):

* Regression: lazy residency grows with updates while strict stays O(live
  timers); RTS-coupled TU fails standalone link while `liblink` links.
* Positive: real compiled object load/symbol resolve/call; multi-thousand
  timeout stress with exact counts.
* Negative: corrupt objects, missing/duplicate symbols, negative/overflow
  bounds fail closed.

## 4. Non-goals

Java interop stays out of scope (INV-COMP-005). No GHC behavior is
changed by this slice; the patch artifact is additive-only.
