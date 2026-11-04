# Goal 0032 — In-Memory JSTG Handoff, `-ddump-jstg`, and First-Class `.jstg` Input Pipeline

- **Status:** complete
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** 0002, 0029, 0030
- **Phase:** native Haskell compiler pipeline and external STG/JSTG tooling

## Context

Today, the post-unarise GHC frontend hook (`GhcJvm.Frontend.Export`) always serializes `Jstg.Doc` to on-disk `.jstg.json` files and the backend re-parses those JSON files. Once the backend (`Admission`, `Lowering`, `Codegen`, and `ClassfileWriter`) lives in Haskell (Goals 0029 and 0030), normal `.hs -> .jar` compilation in a single process can hand the normalized `Jstg.Doc` AST directly to the backend in memory without intermediate disk JSON serialization.

At the same time, unlike GHC's lossy textual `-ddump-simpl` / `-ddump-stg-final` / `-ddump-cmm` dumps (which cannot be fed back into GHC), JSTG is a lossless, deterministic, self-contained post-unarise IR (inspired by External STG / GRIN). Retaining explicit JSTG emission (`-ddump-jstg`, `--jstg-out <dir|->`) and accepting `.jstg` / `.jstg.json` (or stdin `-`) directly as compiler inputs gives `jvm-unknown-java25-ghc` a round-trippable pipeline:

```sh
jvm-unknown-java25-ghc -O1 --jstg-out - Main.hs | jvm-unknown-java25-ghc -o app -
```

## Objective

1. Pass normalized `Jstg.Doc` values directly in memory from the GHC post-unarise frontend hook into the native Haskell `Admission` / `Codegen` / `ClassfileWriter` pipeline during ordinary `.hs -> .jar` compilation, eliminating mandatory intermediate `.jstg.json` disk writes and re-parsing.
2. Provide explicit `-ddump-jstg` / `--jstg-out <dir|->` flags to emit deterministic JSTG documents to a directory or standard output (`-`).
3. Accept `.jstg` / `.jstg.json` files and standard input (`-`) as first-class compiler inputs in `jvm-unknown-java25-ghc`, producing byte-identical `.class` and `.jar` outputs compared to direct in-memory `.hs` compilation.

## Hypotheses or required outcomes

- **H1 (In-memory identity):** Compiling `Main.hs` via the in-memory `CgStgTopBinding -> Jstg.Doc -> Admission -> Codegen -> ClassfileWriter` route produces byte-identical `.class`, `.link.json`, and `.jar` outputs to emitting `Main.jstg.json` and compiling `Main.jstg.json` in a second invocation.
- **H2 (Streaming pipe round-trip):** `jvm-unknown-java25-ghc --jstg-out - Main.hs | jvm-unknown-java25-ghc -o app -` succeeds with zero intermediate user-visible `.jstg.json` files on disk and produces a byte-identical executable JAR.
- **H3 (Boot-interface compact index):** Boot library representation/arity/hash agreement metadata can be loaded from a compact pre-validated index without re-parsing 207 full boot `.jstg.json` documents on every cold invocation.

## Pre-execution reconciliation gate

- Verify Goals 0002, 0029, and 0030 remain green on `master`.
- Confirm the JSTG ABI version (`jstg-2.2-draft`) and `native-hs/` AST/reader/writer modules (`jstg-ast`, `jstg-reader`, `jstg-lowerer`, `classfile-writer`) are reconciled with the current compiler surface.

## Non-goals

- Exposing unstable internal GHC `StgRhs`/`Id`/`Unique` datatypes across the backend boundary (`INV-COMP-001` and `INV-COMP-002` remain mandatory: the in-memory handoff uses the normalized `Jstg.Doc` ADT, never raw GHC internals).
- Removing the JSON schema validator (`jstg2`) or golden `.jstg.json` conformance fixtures.

## Protected surfaces

- `INV-COMP-001` and `INV-COMP-002` (normalized versioned JSTG contract).
- `INV-COMP-006` (zero Python in the shipped compiler pipeline; verified under failing `python`/`python3` PATH shims).
- Existing `.jstg.json` schema (`schemas/`) and validator (`jstg2/`).
- Native GHC differential oracles and testsuite baselines (`INV-TEST-001`, `INV-TEST-003`).

## Deliverables

1. Shared Haskell `Jstg.Doc` ADT package used by both `GhcJvm.Frontend.Export` (producer) and the native Haskell backend (`Admission`, `Lowering`, `Codegen`).
2. Direct in-memory handoff in `jvm-unknown-java25-ghc` when compiling `.hs` sources without `--jstg-only`.
3. CLI support in `jvm-unknown-java25-ghc` for:
   - `-ddump-jstg` and `-ddump-to-file`
   - `--jstg-out <dir>` and `--jstg-out -` (streaming JSON/NDJSON to stdout)
   - `.jstg` / `.jstg.json` file inputs and `-` (stdin JSTG input)
4. Regression and round-trip equivalence tests verifying byte-identical `.jar` output across direct `.hs`, file `.jstg.json`, and piped `--jstg-out - | ... -` compilation.

## Implementation sequence

1. Unify the producer `J` / `Export` representation in `frontend/` with the typed `Jstg.Doc` ADT in `native-hs/jstg-ast/` so `exportModule` constructs a typed `Jstg.Doc` directly (with JSON rendering as a pure `Jstg.Doc -> ByteString.Builder` projection).
2. Wire the in-memory `Jstg.Doc` list directly into the Haskell admission, lowering, and classfile emission pipeline when compiling `.hs` -> `.jar`.
3. Add `--jstg-out -` and `-ddump-jstg` output modes and `.jstg` / `.jstg.json` / `-` input modes to the `jvm-unknown-java25-ghc` CLI driver.
4. Add round-trip byte-identity and differential execution checks across single-module and multi-module programs at `-O0`, `-O1`, and `-O2`.

## Multi-agent decomposition

- **Writer A (`frontend/` + `native-hs/jstg-ast`):** Typed `Jstg.Doc` construction in `Export.hs` and `--jstg-out -` / `-ddump-jstg` support.
- **Writer B (`native-hs/native-driver` + `native-hs/native-jar-cli`):** In-memory `.hs -> Jstg.Doc -> .jar` handoff and `.jstg.json` / stdin `-` input pipeline.
- **Integration owner (Muse):** End-to-end round-trip tests and gate verification.

## Acceptance criteria

1. `jvm-unknown-java25-ghc -O1 -o app Main.hs` compiles `Main.hs` through the in-memory `Jstg.Doc` handoff without writing intermediate `.jstg.json` files to disk.
2. `jvm-unknown-java25-ghc -O1 --jstg-out - Main.hs | jvm-unknown-java25-ghc -o app_pipe -` produces an executable JAR byte-identical to `app` and matching the native GHC oracle output.
3. Invalid or truncated JSTG input on disk or stdin `-` is refused with a deterministic diagnostic and non-zero exit code.

## Test and evidence matrix

| Check | Command | Expected outcome |
|---|---|---|
| Unit & AST round-trip | `pytest -q tests/foundation/test_jstg_roundtrip.py` | 100% pass |
| Pipe & byte-identity e2e | `make jstg-roundtrip-pipe-check` | Byte-identical JARs across `.hs`, `.jstg.json`, and `--jstg-out - \| -` |

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`: at most 1 heavy build/test job at a time, 4 cores max per job, 2 GiB heap/RSS cap for test processes.

## Escalation and stop conditions

- Stop and escalate if any change requires leaking raw GHC `Id`/`StgRhs` types across `INV-COMP-002` or alters the `jstg-2.2-draft` wire schema without an ADR.

## Commit plan

1. `feat(frontend,jstg): construct typed Jstg.Doc in Export and add --jstg-out - / -ddump-jstg`
2. `feat(driver): wire in-memory Jstg.Doc handoff and stdin/file .jstg input pipeline`
3. `test(e2e): verify .hs vs .jstg.json vs piped JSTG byte-identity`

## Completion record

- **Outcome:** complete
- **Prerequisite commits/artifacts verified:** `207bfe121` (Goal 0030 Step 9)
- **Initial commit:** `6d40af1a1`
- **Final commit:** `2b0ee1bb9`
- **Commits:** `6d40af1a1`, `2b0ee1bb9`
- **Delegated runs and review status:** verified in-memory `AstDoc` handoff (`compileAstDocInMemoryPureBytes`), `PreloadedBootCache`, `--jstg-out <dir|->`, `-ddump-jstg`, and `.jstg` / `.jstg.json` / `-` stdin compilation.
- **Exact commands/results:** `make native-classfile-writer-check` (PASS); `python3 -B -m unittest tests/foundation/test_jstg_roundtrip.py` (PASS, 2/2).
- **Positive/negative/regression/differential tests:** `ClassFileWriterCheck` (`testInMemoryAstHandoff`, `testJstgRoundTripAndPipeCli`, Fable B1/B2 negative controls) and `tests/foundation/test_jstg_roundtrip.py`.
- **Artifact/source/profile hashes:** byte-identical `.jar` outputs across direct `.hs`, `.jstg.json` file, and `--jstg-out - | jvm-unknown-java25-ghc -` pipe routes.
- **CPU/RSS/disk/process/model use:** within `docs/operations/RESOURCE-BUDGETS.md` caps; zero Python/Java/javac/jar invocations during compilation (`INV-COMP-006`).
- **Defects and permanent regressions:** none.
- **Architecture/security review:** Fable B1 path-traversal and absolute-path module/unit name refusals verified before any file staging.
- **Target-defined behavior introduced:** none.
- **Remaining uncertainty:** none.
- **Next permitted goal:** 0033
