<!-- SPDX-License-Identifier: Apache-2.0 -->
# S0 preparation — queue C: ManagedSpan probe fixture (SOURCE ONLY, UNRUN)

Goal 0031 S0 preparation scope. New files only under `s0-prep/managed-span/`.
No compilation, no GHC/JVM/python execution, no service/runtime
implementation, no qualification claim, no S0 completion. The ADR 0015
scoped decision stays a prerequisite of any overlay application.

Basis: Goal 0031 S0 candidate section (2026-10-20 concrete revision,
PROPOSAL ONLY) with the exact four candidate `ccall unsafe` STATIC
labels, word domains, failure codes and bounded lease protocol; C
written after reading `~/.config/ai/C_GUIDELINES.md` (portable C11,
SPDX headers, Apache-2.0, no hand crypto, no out-of-bounds calls,
no fake Hello).

## Files (8, small)

- `ManagedSpan.hs` — target-only unit draft: exact four candidate FFI
  declarations plus the total Haskell status decoder (`decodeWriteback`
  / `decodeRelease` into `Either S0Failure ()`, unknown codes fail closed),
  plus the source-level native-oracle ADAPTER (`OracleCaptureArgs` /
  `OracleWritebackArgs`, `s0MaxSnapshot`, `mkOracleCaptureArgs` /
  `mkOracleWritebackArgs`).
- `Fixture_O0.hs` — Haskell ACCEPTANCE source for `-O0` (UNRUN):
  positive path, every documented refusal code, boundary codes, and
  byte/sentinel assertions with unchanged-on-refusal; any failure is
  reported on stderr and exits non-zero.
- `Fixture_O1_O2.hs` — Haskell ACCEPTANCE sources for `-O1`/`-O2` (UNRUN):
  the `-O1` success trip plus byte/sentinel preservation, and the `-O2`
  writeback/release refusal matrices with every entry asserted (not just
  list non-emptiness), boundary codes, and unchanged-on-refusal; any
  failure exits non-zero.
- `s0_oracle.h` / `s0_oracle.c` — bounded native payload-oracle C prep:
  native-only scalar API with ordinary payload pointers copied INSIDE
  the unsafe call and never retained; one outstanding 4096-byte snapshot;
  defensive negative/bounds refusal.
- `NativeOracleProbe.hs` — native-only Haskell FFI executable that calls
  the actual `s0_*` functions using live `Ptr Word8` buffers and their
  actual lengths. It checks C return codes, captured bytes, nonzero-offset
  writes, and unchanged sentinels. It does not call the distinct JVM-label
  imports in `ManagedSpan.hs`.
- `README.md` — this note.

## ABI truth: two DIFFERENT interfaces

The `ghcjvm_s0_*` JVM labels and the `s0_*` native-oracle labels share
only the scalar status/token domains. Labels, arities, and
first-argument kinds differ:

| JVM label (managed-OBJECT) | Oracle label (native-payload-ptr) |
|---|---|
| `ghcjvm_s0_realm_v1`, 0 value args | `s0_realm_v1`, 0 args |
| `ghcjvm_s0_capture_v1`: `ByteArray#` object, off, len (3 args) | `s0_capture_v1`: payload pointer, srclen, off, len (4 args) |
| `ghcjvm_s0_writeback_v1`: realm, incarnation, `MutableByteArray#` object, off, len (5 args) | `s0_writeback_v1`: realm, tok, payload pointer, dstlen, off, len (6 args) |
| `ghcjvm_s0_release_v1`: realm, incarnation (2 args) | `s0_release_v1`: realm, tok (2 args) |

On the JVM path the intrinsic lowering passes the managed `ByteArray`
object through the unlifted lane (bounds come from the object itself);
on the oracle path the caller passes an ordinary payload pointer PLUS
the array's ACTUAL length (`srclen`/`dstlen`, pinned by the adapter's
`ocSrcLen`/`owDstLen` from the bound a `sizeofByteArray#`-style query
reports, never a guess), and the oracle copies inside the call without
retaining the pointer. One MUST NOT be invoked through the other: never
describe invoking C with a NULL/invalid pointer or a
negative/out-of-bounds length. Negatives are refused in Haskell, so the
C defensive path is unreachable from validated callers. No generic FFI,
no `Addr#` carrier, no native library escape; the oracle cannot
establish the JVM object path.

## Native C-oracle probe (prepared Make targets, UNRUN here)

Build and run the standalone payload-oracle probe with the maintained
targets (recorded clang plus the pinned oracle GHC; every object and the
probe binary land under `$(BUILD_ROOT)`, never beside source):

```sh
nix develop -c make native-s0-oracle-probe-check-build   # compile only
nix develop -c make native-s0-oracle-probe-check         # build, then run bounded
```

Run inside `nix develop`: the build target depends on `prepare-demo-tools`,
which records the NIX_CC clang (store path only, never ambient `cc`). The
first run is expected to fail on the release-code mismatch documented in
Goal31; preserve that RED run before any separate oracle-contract review.

The probe exercises one-realm/one-entry admission, wrong-realm refusal,
unchanged destination on a length mismatch, successful nonzero-offset
writeback of captured bytes, release/stale/double-release, zero-length
spans, and the 4096-byte capacity boundary. It supplies ordinary allocated
Haskell byte buffers for the duration of their `withArray` scopes, passes
their pointers only to bounded calls, and never retains them. It never casts
a managed JVM object to a pointer. This is native C-oracle evidence only; no
concurrency, JVM, or managed-runtime behavior is claimed.

## Model/decoder command sketches (not runnable here, UNRUN)

These are future command sketches for the pure model/decoder fixture
sources, not JVM acceptance commands and not the native C-oracle probe
above. In this standalone tree they cannot link: `ManagedSpan.hs` imports
`ghcjvm_s0_*` labels for which no implementations are present. Entry
selection would use `-main-is` once the actual target integration exists:

```sh
ghc -O0 -main-is Fixture_O0 Fixture_O0.hs ManagedSpan.hs -o fixture_O0 && ./fixture_O0
ghc -O1 -main-is Fixture_O1_O2 Fixture_O1_O2.hs ManagedSpan.hs -o fixture_O1 && ./fixture_O1
ghc -O2 -main-is Fixture_O1_O2 Fixture_O1_O2.hs ManagedSpan.hs -o fixture_O2 && ./fixture_O2
```

If linked in the future target integration, the intended exit contract is
0 only when every source-level check holds; failures print their names to
stderr and exit non-zero. The current pure-list fixture bodies do not call
the C oracle and their byte assertions do not establish runtime behavior.

Entry selection honesty: a numbered module (`Fixture_O0`,
`Fixture_O1_O2`) WITHOUT exporter entry support is NOT a runnable JVM
case — no generated numbered entry selection was used and none is
claimed. A JVM run additionally requires the genuine S0 prerequisites:
the actual frontend, the RTS snapshot table with all four label
implementations, the hosted profile/descriptor (`hosted-jdk25-v1` with
`managed-snapshot-v1`), a JDK/JVM runtime, and the milestone build
wiring. No JVM qualification of any kind is claimed here.

## Coverage-honesty note (helper vs compiled)

- **Pure model fixtures, still UNRUN:** the fixtures now assert the
  positive path, every documented refusal code, boundary codes, and the
  byte/sentinel contract (success splices snapshot bytes with sentinels
  intact; every refusal leaves the modeled destination byte-identical;
  release never touches payload bytes) — but as pure list models, NOT
  by execution. The separate native probe is the actual C-call path, but is
  also UNRUN. Cross-realm mismatch paths (`-6`/`-2`),
  stale/repeated release (`-1`), and BUSY modeling are established by
  these source drafts alone.
- **Managed-runtime-only (no native meaning):** writeback `-3`
  (frozen/mutability) and `-4` (destination lifted-cell scan) are
  documented in the header, decoder, fixtures, and adapter but not
  modeled in C. The oracle's `-7` return is modeled via the `activeOps`
  counter but unreachable single-threaded.
- **Compiled claims owed:** actual O0/O1/O2 export lanes and the JVM object
  path remain unproved. Running the native probe will establish only the C
  oracle's pointer/length behavior; it cannot establish JVM lowering or
  agreement between that oracle and the pure-model fixtures. The native
  probe itself is currently UNRUN. A compiled-Haskell
  wrong-kind PASS is not claimed (one admitted kind).
- No generated numbered entry selection was used; no shared paths were
  edited.
