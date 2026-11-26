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

## Boot-schema pipeline regressions

`schema-probecheck` additionally carries `bootPipelineChecks`: the maintained
positive/refusal/boundary regressions for the boot-schema domain route through
`FullValidation.validateBootPipelineStages` (canonical Unicode/escaping/
numbers, key order, duplicate keys, width/depth/key/string size caps against
the boot decoder domain, refusal-vs-barrier ordering with the exact barred
tail, and evaluator stats-shape on the decoded document). The synthetic object
schema there is not the bound JSTG schema; no synthetic outcome qualifies real
boot input. The protected `SchemaValidate`/`FullValidation` oracles and the
old `--boot` flag behavior are unchanged, as are the ordinary-domain
200,000/200,001 expectations.

## Largest-document probe and corpus denominator

`boot-validation-check` adds two diagnostic modes over the same selected
domain; both reference corpus inputs by path and report `SKIP` when the
fixture is absent:

```text
boot-validation-check --probe-largest SCHEMA DOC [REF]
boot-validation-check --corpus-denominator SCHEMA LIST MAX_BYTES_16M
```

`--probe-largest` stages one bound document (expected: the retained corpus
member `GHC.Internal.Classes.jstg.json`, 12426420 B / 1184160 nodes, which
fits the boot decoder domain) with stats, and compares the native summary
against the caller-bound independent pinned-reference line when `REF` is
given. `--corpus-denominator` classifies every listed document independently
(`pass`, `input`, `canonical`, `canonical-boundary`, `unsupported`,
`semantic:<stage>`) and reports the counts with the denominator; it exits zero
as a report even when nothing passes. Neither mode claims corpus-wide
qualification, full Goal 29, or Java-fallback removal: the Java fallback and
the current default selection stay in place until native qualification, and the
protected Python oracle remains the independent reference. Exact Make
targets (pinned compiler, caller-bound immutable inputs, admitted
controller/sandbox):

```text
native-boot-pipeline-probecheck-run
native-boot-largest-doc-probe
native-boot-corpus-denominator
```

Tiny synthetic fixtures live in `native-hs/boot-validation/fixtures/`
(synthetic schema plus two canonical samples under 30 bytes); the retained
corpus inputs are never copied into the repo. No new framework, dashboard,
driver, dependency, or global bound is introduced.
