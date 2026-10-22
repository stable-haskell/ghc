# Bounded installed-resource digest batches

`ResourceDigestBatch` runs the pinned GNU `sha256sum` through the existing
`SupervisedCapture` boundary. It uses argv only and the `--binary --zero`
record format, then checks raw output bytes against the exact UTF-8 encoding
of each input `FilePath`. It does not implement hashing or weaken the
supervisor, capture, or integrity checks.

Path byte policy: install metadata is decoded as strict UTF-8, so this helper
uses the same explicit UTF-8 representation for the echoed path comparison.
GHC encodes process arguments with its filesystem encoding. A path is accepted
only if its output bytes match the UTF-8 spelling. This makes a non-UTF-8
filesystem encoding fail closed for non-ASCII paths; ASCII paths continue to
work. There is no lossy fallback.

The helper refuses more than 4,096 paths or more than 1 MiB of total path
bytes. Each supervised invocation is limited to 64 paths and 32 KiB of path
argv bytes. Captured stdout is capped at the exact expected record size (at
most about 37 KiB per invocation), with a 64 KiB drain bound. Stderr keeps the
existing 4 KiB cap and drain bound. These limits stay below `Capture`'s hard
limits. Any failed chunk refuses the entire result; hashes preserve request
order and duplicates.

A bare `-` is refused because GNU `sha256sum` treats it as standard input,
even after `--`. Use `./-` or an absolute pathname to hash a file named `-`.

## Focused check

Use the pinned GHC and a fresh owned output directory. The package set matches
`native-jar-check-build`; the module search paths are its required subset plus
this owned directory. The test source has pure parser and captured-outcome
cases; passing the supervisor and pinned `sha256sum` paths adds real supervised
cases for spaces, newline, backslash, Unicode, duplicates, and a missing file.

```sh
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package text -package directory \
  -package filepath -package unix \
  -inative-hs/resource-digest-batch -inative-hs/native-driver \
  -inative-hs/jstg-input -inative-hs/proc-adapter \
  -inative-hs/installed-resources -inative-hs/jstg-reader \
  -outputdir OWNED_DIR \
  native-hs/resource-digest-batch/ResourceDigestBatchCheck.hs \
  -o OWNED_DIR/resource-digest-batch-check
OWNED_DIR/resource-digest-batch-check SUPERVISOR SHA256SUM
```

Run the compiler command under the repository's 600-second build cap and use
fresh owned `OWNED_DIR`, `SUPERVISOR`, and pinned `SHA256SUM` values. This
argument closure was checked against `Makefile`'s `native-jar-check-build`
package set and the exact required subset of its module search paths. The GHC
compile and check are **UNRUN** pending the allocated narrow build window. The
measured production resource-digest phase remains a hypothesis target; this
helper alone provides no speedup evidence.

## Integration seam

`policyShaProvider` is the additive single-file adapter for consumers which
require a staged child. It refuses an absent or unavailable policy before
examining tool paths, delegates one path to `digestPaths`, and accepts exactly
one checked result. It has no unsandboxed fallback. The existing batch API and
legacy `shaProvider` are unchanged. Policy coverage does not by itself prove
that Python executables, libraries or helpers are unreadable.

The four added refusal controls belong to the maintained
`native-resource-digest-batch-check-build` target. Their compilation and
execution, a positive staged-tool run, and installed CLI adoption are **UNRUN**.
The adapter is not selected by the ordinary installed CLI yet; the integration
owner must wire it at the schema/source/document provider boundary and qualify
the effective child policies.

Keep `DigestProvider` and its existing schema/source uses intact. Add a
separate batch provider and all-or-nothing resource verifier that applies the
current `DigestUnavailable`, `MalformedResource`, and `DigestMismatch`
refusals to corresponding request-order results. Route only the installed
resource-digest phase through that verifier. The timing owner should retain the
existing pipeline entry and add a batch-enabled entry or wrapper, so existing
single-file callers and request records remain usable. No memoized discovery
snapshot is needed: pass the batch provider to the stage that already owns
resource discovery. This integration is outside this directory's ownership.
