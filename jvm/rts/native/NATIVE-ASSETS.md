# Packaged native assets (Goal 0028, packaging queue 2)

<!-- SPDX-License-Identifier: Apache-2.0 -->

This note is the asset-manifest record for the standalone launcher: which
native bytes ship inside the jar, how they are pinned, extracted, bound,
unlinked, and granted `-Xrs`. Helpers: `ghcjvm.rts.NativeAssets` (extract
+ bind + unlink) and `ghcjvm.rts.Reexec` (genuine-exec `-Xrs` re-grant).
Both are launcher-internal (`Loader`-UNLISTED, never guest-visible).

## Support matrix (qualified vs branch-present)

| Triple | Status |
|---|---|
| Temurin JDK 25.0.3, `darwin64`/aarch64, `libposixsignal.dylib` | QUALIFIED (built + clean check runs on this host: fresh extraction, unlink-after-bind with continued ops, signal-death zero residue, forged-marker re-exec) |
| `darwin64`/x86_64 | UNSUPPORTED/UNQUALIFIED (selector branch present, unbuilt, unrun) |
| `linux-x86_64`, `linux-aarch64` | UNSUPPORTED/UNQUALIFIED (selector branches present, unbuilt, unrun) |
| Any other JDK | UNSUPPORTED/UNQUALIFIED |

Platform branches in the selectors are not qualification claims. Do not
label a triple from branch presence. Only the legs listed as QUALIFIED
above are claimed; every other path is explicitly untested and unclaimed.

## Frozen asset contract (integrator-owned)

- Index path in jar: `META-INF/ghcjvm/native.json`.
- Schema: `{"schema":1,"assets":[{"path":string,"sha256":string,"role":string}]}`.
  Unknown/duplicate keys, wrong types, and any `schema != 1` refuse loudly.
- Asset jar paths: `native/<platform-key>/<filename>`, `<filename>` a plain
  safe name (no slashes, no `..`). Platform keys are EXACTLY
  `PosixTermOps.layoutName()` values: `darwin64`, `linux-x86_64`,
  `linux-aarch64`. Unknown keys refuse loudly.
- Roles: `signal` (`libposixsignal`, binds `-Dghcjvm.posi.lib`); `term`
  has no `-D` seam (the term lane binds frozen libc providers by absolute
  path), so a current-platform `term` asset refuses loudly rather than
  being silently dropped.
- `sha256` is lowercase hex of the exact asset bytes. Mismatch, empty
  asset, and missing jar entry all refuse loudly.
- The jar manifest carries `Enable-Native-Access: ALL-UNNAMED`
  (assembler's job). Verified on the qualified triple: an image launched
  with zero flags reports `isNativeAccessEnabled() == true`.

## SHA pinning process

1. `scripts/build_native_assets.sh --out <dir>` builds the current-platform
   asset from `jvm/rts/native/posix_signal.c` and prints
   `ASSET path=... sha256=...`.
2. The jar assembler (integrator-owned) places the bytes at
   `native/<platform-key>/<filename>`, writes the index row with that exact
   sha, and ships the manifest grant above.
3. At launch, `NativeAssets` re-hashes the jar bytes AND the post-write
   extracted bytes; either mismatch refuses. The checks additionally assert
   extracted-bytes identity against the just-built asset.

## Extraction, binding, unlink, and call order

Integrator-wired order (no other order is supported):

1. `Reexec.ensureGrants(selfJar, args)` FIRST — genuine `execv` of
   `[javaBin, -Xrs, -Dghcjvm.reexec.xrs=true, -jar, selfJar, ...args]`
   unless marker PLUS a real `-Xrs` in the VM input args is observed (then
   native access is verified and the launcher continues in process). A
   forged marker WITHOUT `-Xrs` re-execs (termination: the exec argv always
   adds `-Xrs`). The pre-exec image is discarded, so this precedes ALL
   process-lifetime state: no extraction, no `NativeBootstrap` selection,
   no pipe creation before it.
2. `NativeAssets.bindPackagedAssets(jarPath)` — extracts this platform's
   assets to fresh `O_EXCL` files under a FRESH randomized private dir
   (`$TMPDIR/ghcjvm-native-<pid>-<16hex>/`, atomic `mkdir`, `0700` dir,
   `0600` files, verified post-write), then sets each role's property.
   Every bind creates a NEW dir; no per-PID reuse. Unsafe parents (symlink,
   non-directory, not owner-writable, writable by non-owner) and preexisting
   symlink/dir/file targets all refuse loudly. A failure after the dir
   exists deletes the incomplete extraction immediately.
3. `NativeBootstrap.selectNative()` / `selectSignalNative()` — read the
   bound properties. No user flags, no repo/Nix/build paths at runtime.
4. `NativeAssets.releasePackagedAssets(dir)` to UNLINK after the native
   bind succeeds — files plus dir are removed; the `Arena.global` binding
   stays live. Release accepts ONLY dirs actually returned by the binder in
   this JVM (owned-path registry); the temp root, unowned paths, and lexical
   `..` escapes refuse loudly.

## Why genuine exec (launcher-design decision, option (a))

`ProcessBuilder` + wait + `System.exit` is NOT a transparent exec: the PID
changes, a child signal death becomes an ordinary numeric exit, and the
original stock HotSpot parent still owns INT/TERM. `Reexec` therefore
`execv`s in place via public FFM (single attempt, exact current-JDK
`java` binary, UTF-8 argv buffers with explicit arena lifetimes, errno
capture, loud failure with the exact argv, no retry, no spawn fallback).
The OS-visible outcome is exactly the `-Xrs` image's outcome. Discriminating
evidence (`ReexecCheck`): pre-exec PID == post-exec record PID == observed
child PID; `-Xrs` exactly once in the new image's JVM input args; grant with
zero flags; `reexec=CONTINUE` in the marked-plus-`-Xrs` image (loop
prevention); forged marker without `-Xrs` still execs and observes `-Xrs`
post-exec; byte-exact argv; exit 0/7 propagation; self-TERM surfacing 143.

## Link/load and lifecycle rules

- LOAD surface (darwin): every `LC_LOAD_DYLIB` must be under `/usr/lib`
  or `/System` (observed: `/usr/lib/libSystem.B.dylib` only); the
  install-id carries the bare filename (`-install_name`, no build path);
  no `/nix` bytes anywhere. Asserted in pure Java by `NativeAssetsCheck`
  (Mach-O walker + byte scan; no `otool` child).
- The `Arena.global` native binding and the process-lifetime pipe are
  RETAINED for life. Release/hook cleanup is FILE REMOVAL ONLY — never
  unload, close, or dispose. After the native bind succeeds the product
  UNLINKS (release); continued helper ops post-unlink (mask snapshot,
  describe, loss counters, scratch install round-trip) prove the binding
  survives file removal on the qualified triple. No unload, no close, no
  hook on this path.
- Signal death leaves ZERO residue on the qualified triple: the product
  unlinks before any death can occur, so nothing remains to clean and no
  shutdown hook is needed or depended upon. Proven by the owned-child death
  probe (bind, unlink, SIGTERM; Python-subprocess negative-signal return
  `-15` plus a normal-exit-143 control; zero files in the parent-visible
  temp scope). The shutdown hook covers normal-exit cleanup of
  not-yet-unlinked dirs only (tests, pre-selection failures). There is NO
  documented-residue waiver for product death paths. No check depends on
  hooks for its verdicts.

## License note

The bundled C (`jvm/rts/native/posix_signal.[ch]`) is self-authored for
this project under `Apache-2.0` (see `SPDX-License-Identifier` headers).
No third-party native code ships in the asset set; the only load
dependency is the host libSystem/libc.

## Open integration dependencies (integrator-owned)

- Jar assembly: `native.json` authoring with pinned shas, asset layout,
  `Main-Class`, and the `Enable-Native-Access: ALL-UNNAMED` manifest
  attribute.
- Launcher wiring: call order above (including post-bind unlink), self-jar
  path plumbing into both helpers, `--profile` flag ownership (unchanged).
- Make targets: asset build, packaged-jar assembly, and check routes for
  `NativeAssetsCheck` / `ReexecCheck` (exact commands in the check
  javadocs).
