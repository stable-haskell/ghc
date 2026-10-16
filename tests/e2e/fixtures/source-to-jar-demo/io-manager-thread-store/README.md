<!-- SPDX-License-Identifier: Apache-2.0 -->
# IO-manager-thread store acceptance

`Main.hs` exercises the two IO-manager-thread store symbols using their
pinned `ccall unsafe` signatures, `Ptr () -> IO (Ptr ())`. It runs through
ordinary `main :: IO ()` and prints exactly `store:ok\n` (9 bytes) on success.
A false predicate raises `store:failed`; no raw addresses are printed.

The source allocates four distinct StablePtrs: two containing `MVar ()`
for the event slot and two containing `MVar (Maybe ThreadId)` for the timer
slot. Native startup may already own either slot. The fixture therefore
does not require an empty slot or assume its first candidate wins. It treats
returned winners as opaque pointers, checks repeated winner identity and
cross-slot separation, and checks the payloads of owned losers only. A
candidate that wins may be used or emptied by the native RTS, so its MVar
is never read by this test. Unknown winners are never dereferenced or freed.

NULL is a `Ptr ()` GET argument, never a fabricated null StablePtr. Every
preexisting non-NULL snapshot must remain identical; NULL-to-non-NULL
changes are allowed because native startup may publish concurrently. The
old event-manager and timer-manager stores receive NULL GETs only. Their
snapshots are checked for preservation and separation from the new winners;
the fixture never writes differently typed values into those stores.

The final predicate is forced by `if ok` before cleanup. Cleanup frees only
the fixture's losing StablePtrs and preserves installed candidates and
preexisting winners. No pointer comparison is deferred until after a free.
This compiled program does not qualify an initially empty slot's
first-candidate behavior or NULL GET nonmutation during concurrent startup;
the existing isolated Java helper checks retain those discriminators.

`tests/e2e/test_packaged_io_manager_thread_store.py` reuses the qualified
clock/demo helper pattern. It copies the exact source into fresh directories
outside the checkout, compiles native `-O0` and `-O1` separately, and compiles
installed JVM `-O1` once. JVM `-O0` requires a separate explicit opt-in after
`-O1` qualification. Native builds use the default non-threaded RTS; an
additional threaded startup run is outside this slice.

Only the newly built jar is copied elsewhere. The test retains its normal
JarMain manifest and exact `:Main.main` IO entry record; execution follows
the recorded runMainIO path. Both backends require exit 0, exactly 9 stdout
bytes, and empty stderr. Existing helpers provide sanitized environments,
sandboxed execution with no network, process cleanup, and separate logs.
Compile wall limits are 1,800 seconds; run wall limits are 120 seconds;
native runtime CPU is capped at 60 seconds. Sources and artifacts are
retained before execution, including the native sandbox profile.

JVM qualification requires a newly refreshed install containing the current
RTS, compiler, and helpers. The test checks the installed driver against this
tree and uses the install's recorded JDK. The leased outer runner retains
the full install's exact before/after bindings. No frontend rebuild,
historical Main fallback, raw entry, native RTS loading in the JVM, or
independent-oracle change is part of this test.

Focused commands for a leased window with Nix-provided pinned tools:

```sh
GHC_JVM_IO_MANAGER_STORE_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_io_manager_thread_store.PackagedIOManagerThreadStore.test_native_O0 \
    tests.e2e.test_packaged_io_manager_thread_store.PackagedIOManagerThreadStore.test_native_O1 -v
GHC_JVM_IO_MANAGER_STORE_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_io_manager_thread_store.PackagedIOManagerThreadStore.test_01_installed_O1 -v
GHC_JVM_IO_MANAGER_STORE_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_IO_MANAGER_STORE_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_io_manager_thread_store.PackagedIOManagerThreadStore.test_02_installed_O0 -v
```

Status: QUALIFIED 2026-10-16 (all 4 legs) — native -O0/-O1 2/2
plus installed JVM -O1 SAME-source replay 1/1 (18.2 s) plus explicit
JVM -O0 1/1 (87.6 s); exact `store:ok` 9B, empty stderr, exit 0
each; stable inputs; no skips. No full-TimerManager, production
teardown, or general-compat claim.
Missing selectors produce explicit `SKIP (NOT ACCEPTANCE)` results. A skip
is never passed acceptance, and selected execution failures remain failures.
