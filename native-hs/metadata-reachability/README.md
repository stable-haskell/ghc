# Actual metadata reachability

This correctness migration ports the maintained Python pruner's `_roots` and
`_reachable`, including their metadata indexing prerequisites. It makes no
optimization or speed claim. Existing `native-hs/prune-core` remains unchanged.

```haskell
analyzeReachability
  :: LinkMetadata.JVal       -- fixed entry.json
  -> [LinkMetadata.JVal]     -- raw .link.json values in archive order
  -> Either String Reachability

data Reachability = Reachability
  { rootKeys :: [String]
  , reachableKeys :: [String]
  }
```

Both lists contain sorted, unique **full canonical identities**. An error
returns no partial result. Error text is diagnostic; error selection for an
input containing several independent defects is unspecified.

The caller must first perform original whole-program production Linker
validation and bind the supplied metadata to that same immutable program
snapshot. Values must be finite canonical JSON from the existing
`LinkMetadata.parseCanonical`; this helper neither decodes UTF-8 bytes nor
replaces canonical/Linker validation. Use raw `JVal` values. `decodeManifest`
would impose stronger checks on opaque unreachable rows than this operation.

The root is the recorded unnumbered `:Main.main` IO wrapper in its declared
module. Its normal references carry `runMainIO` and the Haskell entry body;
`runMainIO` is not an invented extra root. A unique unnumbered
`GHC.Internal.TopHandler.flushStdHandles` binding is an optional additional
root, using the Python/Linker matching rule without inventing a unit/ns filter.
Binding identities must be globally unique. Static arguments use the last
keyable definition in the binding's defining module. Addr bindings may omit
refs but traverse a refs array when present. Constructor references require
an exact full-key table match and do not enter the binding reached set.
Unreachable bodies/opaque static rows are not given new validation rules.

This slice does not parse/write ZIPs, filter manifests, touch class bytes,
check CRCs/hashes, publish files, remove Python, or wire a production consumer.
`--prune` remains held until qualification and integration. Native graph
qualification and actual installed composition are **UNRUN** at source delivery.

## Pinned dependencies

GHC 9.14 binary:
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`,
SHA-256 `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`.
Use its host package database `lib/package.conf.d`, not its stage2/build
package database. Declare `base-4.22.0.0` and **`containers-0.8`** explicitly.

Within that same immutable GHC store root:

- `lib/package.conf.d/containers-0.8.conf`, SHA-256
  `db472597698ec14378668659144dd09c0a85ac996c06a22058b5b98a406677a0`;
  package id `containers-0.8`, ABI `463147abc8aa8640111c2ea3afdddfcc`,
  declared license BSD-3-Clause. Its config declares the existing boot
  dependencies array-0.5.8.0, base-4.22.0.0, deepseq-1.5.1.0 and
  template-haskell-2.24.0.0. The helper uses only Map/Set; no TH executes.
- `stage2/store/host/aarch64-apple-darwin/lib/containers-0.8/share/doc/LICENSE`,
  SHA-256 `7904b49880da042ab0e3125ef4da8ba2322b7b5e13de13bc6a322e5e2670bc5c`.

JSON values/parser/rendering come from existing `native-hs/link-metadata`,
read-only. The Python oracle is unchanged `scripts/prune_executable_metadata.py`,
SHA-256 `c60c625c5e4fabc5bde9639ae7d02986eaee770b114df68c429c6edba6965cec`.
No packages are downloaded or added to shared build/install declarations.

## Focused checks

`fixtures/cases.json` binds 59 synthetic graph cases: 28 positive and 31
refusal. Cases cover the wrapper/runMainIO path, optional flush identities and
ambiguity, duplicate globals, full identities, constructor membership, addr
refs, module-local last-match statics, static cycles, opaque unreachable rows,
Unicode ordering, a 256-node chain, and repeated/cyclic edges. These are graph
fixtures, not executable-JAR or Linker-prevalidation evidence. Some explicitly
probe helper behavior outside valid prepassed input, including Python's
`schema=True` numeric-equality boundary; they confer no entry-schema waiver.

Pure oracle check (no compiler/program is launched):

```sh
python3 -B native-hs/metadata-reachability/check_oracle.py
```

Under the existing owned, bounded native-helper compiler guard, the next
compile argv is the pinned GHC with:

```text
--make -O0 -Wall -Werror -hide-all-packages
-package-id base-4.22.0.0 -package-id containers-0.8
-inative-hs/link-metadata -inative-hs/metadata-reachability
-outputdir OWNED/objects -o OWNED/metadata-reachability-check
native-hs/metadata-reachability/MetadataReachabilityCheck.hs
```

`check_oracle.py --print-inputs` emits the exact ordered native-checker argv
after checking the independent oracle and every fixture hash. Run the native
checker under the existing network/fork-denied helper sandbox and resource
caps. It emits one canonical JSON decision plus LF per fixture. Its exit 0
means all inputs were decided, including refusals; it is not a PASS claim.
Compare its full captured output, empty stderr and exit with:

```sh
python3 -B native-hs/metadata-reachability/check_oracle.py \
  --observed-stdout OWNED/check.stdout --observed-stderr OWNED/check.stderr \
  --observed-exit 0
```

Only that independent comparison can report a native/Python check PASS.
The native checker is test transport, bounded to 1 Mi characters per fixture,
not a production input/resource API. Production snapshot, byte admission,
supervision and publication remain separate caller obligations.
