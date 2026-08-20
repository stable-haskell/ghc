# Source and evidence register

Goal 0000 must verify current versions, immutable revisions, licenses, and hashes before implementation. This initial register records the intended primary-source classes and the distinction between source-derived facts and project decisions.

## User-provided analysis

- `inputs/01-source-cross-review.md` — preserved verbatim. It argues for post-unarise STG, explicit semantic stack, host-object/JVM-GC advantages, JVM scheduler implementation, package ecosystem concerns, and an ephemeron caveat.
- `inputs/02-integrated-architecture-baseline.md` — project synthesis, including the unproven HRP hypothesis. It is a decision document, not an external source.

## Verified initial pins (Goal 0000 / ADR 0007)

FACT: the GHC superproject origin is `https://github.com/stable-haskell/ghc`.
FACT: branch `stable-ghc-9.14` at `2c2ebfa8a18a017f023d3681efc98e6731281abd` is the Stable Haskell Edition (cabal-first Makefile, ProjectVersion 9.14).
FACT: `.gitmodules` at that revision is empty.
FACT: tag `ghc-9.14.1-release` (`902339d`) is the upstream 9.14.1 mirror, not this pin.
DECISION: ADR 0007. Exact hashes live in `sources/manifest.json` and `flake.lock`.

Machine-readable pins: `sources/manifest.json`, `profiles/initial-profile.json`.

## GHC primary sources to pin

- GHC source repository and exact selected release tag/commit.
- GHC release notes and users guide for the selected profile.
- STG/Core-to-STG/unarisation implementation modules.
- JavaScript and WebAssembly backend source/design as engineering references.
- primops specification/generator and boot-library sources.
- scheduler, async exception, STM, weak-pointer, stable-name/pointer, compact, FFI, and interpreter/iserv source relevant to behavior.
- GHC testsuite at the same revision.

## JVM primary sources to pin

- selected OpenJDK/JDK release source and documentation.
- Java Virtual Machine Specification for the selected classfile version.
- Java Language/JMM specification sections relevant to final fields, volatile/acquire/release, and thread behavior.
- standard Foreign Function & Memory API documentation/source.
- VarHandle documentation/source.
- selected bytecode library source/release and license.

## Historical/reference implementations

- Eta STG→JVM implementation as non-normative historical evidence.
- GHCJS and GHC Wasm/JS backend patterns for target boot libraries, TH worker/iserv, tests, and source drift.
- Other STG exporters only as implementation references, never normative semantics.

## Source classification

Every research note labels statements:

```text
FACT        directly supported by pinned source/test
INFERENCE   conclusion from facts, with uncertainty
HYPOTHESIS  falsifiable design expectation
DECISION    accepted project choice/ADR
RESULT      executable verified outcome
TARGET      intended behavior not yet verified
```

Do not turn a historical implementation choice into a semantic requirement without an oracle/test or explicit target-defined decision.
