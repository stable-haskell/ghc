# Native schema diagnostics

The existing schema probe now has an explicit boot-input mode:

```text
schema-probe [--boot] [--stats|--timings] SCHEMA DOC
```

`--boot` uses `BootCanonicalJson` after the existing strict UTF-8 reader with
a 16 MiB byte cap. The schema still uses the ordinary JSON parser and its
1 MiB cap. Without `--boot`, document parsing and the 64 MiB read cap retain
their existing behavior. Both modes call the same `SchemaValidate` evaluator.
Its 200,000-value preflight, depth, string and evaluation-fuel limits remain
unchanged. Canonical decode success is not semantic admission.

The existing phase timers remain off unless `--timings` or `--stats` is given.
Boot parse timing is labeled `document_boot_canonical_decode_force_tree`;
shape counts and evaluator counters help distinguish an input-bound refusal
from evaluation work. Compare ordinary and measured evaluations in separate
fresh processes. No performance improvement has been established.

Use the existing root targets with bound tools and fresh owned outputs:

```sh
nix develop -c make BUILD_ROOT=OWNED_BUILD PINNED_GHC=BOUND_BOOTSTRAP_GHC \
  native-schema-probe-build native-schema-probecheck-build
OWNED_BUILD/native-cli/bin/schema-probecheck BOUND_SCHEMA BOUND_SMALL_VALID_JSTG
OWNED_BUILD/native-cli/bin/schema-probe --boot --stats BOUND_SCHEMA BOUND_BOOT_DOC
```

Replace placeholders with the selected pinned compiler and exact immutable
input bindings. Run through the established bounded controller and sandbox.
No new driver, dependency, validator, resource allowance or admission receipt
is introduced. A reported `Fail` or `Uncovered` exits zero as a diagnostic
report; read, canonical-decode and usage failures exit nonzero. This program
does not qualify the whole boot corpus or the installed compiler.

Twenty-four additional maintained controls cover argument selection, legacy
parsing, canonical refusals and the exact 200,000/200,001 schema-node boundary.
Their compilation and execution are **UNRUN**; real boot measurements and
production adoption remain outstanding.
