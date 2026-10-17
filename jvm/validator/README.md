# ghcjvm.validator — independent JSTG v2 validator (Java port)

Validator-author slice of the standalone-adopt integration. New files only;
nothing under `jvm/compiler/` is touched, and no compiler `Reader`/`Admission`
code is reused: this package imports only `java.*`.

## What it is

An independent Java port of the normative finite versioned jstg2 contract
(`jstg2/validate.py`, `jstg2/canonical.py`, `jstg2/header.py`,
`jstg2/finding.py`) against `schemas/jstg-v2.schema.json`. The existing
Python/schema fixtures stay the independent migration oracle; they are not
edited and their receipts are never relabeled as JVM acceptance.

Entry point: `Validator.validate(byte[])` returns a `Validation` with
rule-ordered findings, plus versioned evidence when the document is valid.

## Files

- `Value.java` — canonical JSON value model (object/array/string/number/bool).
- `Canonical.java` — exact V1.1 reader/renderer: canonical UTF-8, duplicate
  keys, code-point key order, number shape, escaping, round-trip check; plus
  Python-`repr` helpers used in diagnostic messages.
- `Lenient.java` — V1.1-vs-V1.3 attribution probe (forgiving JSON read).
- `Schema.java` — the schema-subset engine (shallow definitions, oneOf
  branch-picking, oracle message wording).
- `JstgSchema.java` — the bound contract in code (shallow forms, hand-stripped
  exactly as the oracle strips them).
- `Header.java` — V1.2/V2.3/V2.4/V2.6/V2.7.
- `Structure.java` — phase 2 walk (structure/identities, owning-rule
  attribution).
- `Semantics.java` — phase 3 (scope/ordinals/free variables/tables/external
  declarations/exact features).
- `Finding.java`, `Depth.java`, `Validation.java`, `Evidence.java`,
  `Validator.java` — findings, depth bound, result, evidence, entry point.

## Bindings

- Schema: `jstg-v2.schema.json`
  `28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11`
  (see `Validator.SCHEMA_SHA256`). If that file changes, re-port this package;
  never validate against the stale contract.
- Oracle sources read (not modified): `jstg2/validate.py`
  `2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96`,
  `jstg2/canonical.py`
  `9721cde84dfc74187e789bab2de1fe3778f1018b8a34fe74eee5f61445322974`,
  `jstg2/header.py`
  `9666d45b29642fd8e19168cacbe28accc45ec0a94274dcc581b0cb32b25ac337`,
  `jstg2/finding.py`
  `591819d27dbbda7ba79fb578ea35ea6c0ccb946e06e8e9cf62c0c12cb936d0fa`.
- Message wording follows the pinned `jsonschema` 4.26.0 templates.
- Evidence: `ghcjvm.validator/1.0.0 engine accept
  schema=jstg-v2.schema.json@<sha> contract=2.0-draft,2.1-draft,2.2-draft
  deps=jdk-only doc=sha256:<hex>`, minted only after an actual full
  validation run comes back clean.

## Deliberate differences from the oracle

- Past 100,000 nesting depth the oracle crashes (recursion cap); this engine
  refuses with an attributed V1.1 finding instead of crashing the driver.
- `repr` printability of exotic strings follows Java's Unicode categories, an
  approximation of CPython's table; affected messages concern invalid
  documents only.
- The driver alone publishes staged artifacts; the pruner filters
  bindings/static_defs only from an attested immutable snapshot. This package
  validates fresh source bytes and knows nothing of publishing.

## Status

SOURCE ONLY. Nothing here has been compiled or run: validation itself
(including differential runs against the fixture oracle) is integrator work
under the frozen tiny interfaces (Request/Resources/Validator/Pruner, driver
publishes).
