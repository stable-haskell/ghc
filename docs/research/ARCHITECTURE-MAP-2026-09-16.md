# GHC-JVM — Architectural / Structural Diagram

Companion to `REPORT.md` (implementation review, 2026-09-15). Grounded in `docs/adr/0011`, `docs/adr/0012`, `goals/0022`, `scripts/ghc_jvm.py`, and the tree at HEAD `ddd1680b` (review pin `2ad427f7`). FACT unless labeled.

## 1. The active pipeline (Goal 0005 path)

```mermaid
flowchart TB
    subgraph provision["Nix flake (flake.nix) — everything pinned by hash"]
        GHC["Oracle GHC 9.14 fork<br/>(stable-haskell, rev 2c2ebfa8)"]
        JDK["Temurin JDK 25<br/>(javac / jar / Class-File API)"]
        PY["Python 3.12 + jsonschema"]
    end

    SRC["Haskell source (.hs)"]

    subgraph fe["frontend/ — Haskell adapter (ADR 0010)"]
        HOOK["ghc-jvm-frontend<br/>stgToCmmHook inside the oracle GHC<br/>exports post-unarise STG, then chains to real codeGen<br/>(.hi/.o byte-identical to unhooked build)"]
    end

    JSTG["JSTG v2 canonical JSON<br/>(one document per module)"]

    subgraph val["jstg2/ — INDEPENDENT validator (Python)"]
        VAL["canonical bytes → JSON schema → semantics<br/>(fail-closed, per-rule fixtures,<br/>mechanically forbidden from importing frontend/jvm)"]
    end

    subgraph cc["jvm/compiler/ — ghcjvm.compiler (Java 25, ADR 0011)"]
        COMP["Reader (fail-closed) → Admission (per-binding refusals,<br/>cross-document consistency) → Codegen (blocks = methods,<br/>status returns, no cross-block calls) → manifest writer"]
    end

    JAR["byte-reproducible JAR<br/>module .class + .link.json each"]

    subgraph rts["jvm/rts/ — ghcjvm.rts (Java 25, ADR 0012)"]
        RTS["Loader (verify pre-define, ban &lt;clinit&gt;,<br/>constant-pool allowlist)<br/>→ Linker (all checks before any construction;<br/>static chains on explicit frames)<br/>→ Dispatcher trampoline ⇄ Fiber<br/>(2-lane registers + explicit Haskell stack)"]
    end

    OUT["program result · exit 0/2/3/4/5<br/>(ok / usage / link-refused / fault / load-failed)"]

    subgraph oracle["Differential oracle (Goal 0020 + 0005)"]
        DIFF["tests/goal0005 runners:<br/>JVM stdout ≡ oracle/0005/expected/*<br/>(frozen native-GHC outputs, write-once),<br/>re-run under -Xverify:all, in a sandbox"]
        NGHC["native GHC<br/>hash-bound to source via<br/>artifacts/native-ghc/manifest.json"]
    end

    SRC --> HOOK
    GHC -.provisions.-> HOOK
    HOOK --> JSTG
    JSTG --> VAL
    PY -.provisions.-> VAL
    VAL -->|"valid only"| COMP
    JDK -.provisions.-> COMP
    COMP --> JAR
    JAR --> RTS
    RTS --> OUT
    NGHC -.captured once, frozen.-> DIFF
    OUT --> DIFF
```

**Driver:** `scripts/ghc_jvm.py` sequences frontend → jstg2 validation → `ghcjvm.compiler.Main` → `--link-only` link check → rename. The validator always runs before the compiler; the compiler never trusts unvalidated input.

## 2. The frozen Python kernel (`backend/` — Goal 0004, superseded for lowering/emission by ADR 0011 §5)

```mermaid
flowchart TB
    JSTG2["JSTG bundle"] --> ADMIT["backend/admit/admit.py<br/>sealed Admitted token,<br/>refusals name rules"]
    ADMIT --> LOWER["backend/lowering/<br/>Binding → Block (6 op kinds),<br/>typed Refusals, dense slot bank"]
    LOWER --> SPLIT["backend/split/plan.py<br/>cost-model shard planning<br/>(method/pool/shard budgets)"]
    SPLIT --> NAMES["backend/naming/<br/>ghcjvm.p{profile}.{module},<br/>injective, leaky-regex guarded"]
    NAMES --> EMIT["backend/emit/emit.py<br/>text ABI GHC-JVM-BLOCK-v0"]
    EMIT -->|"child JVM per emit"| EMITJ["backend/emit/Emit.java<br/>JDK Class-File API,<br/>verify before write"]
    EMITJ --> RUN["backend/runtime/<br/>Bank · Launch · Loader<br/>(parse+verify+clinit-door pre-define)"]
    ADV["backend/adversarial/<br/>Keep · PlantLeak · Soak<br/>negative-control plants"] -.tests.-> RUN
```

**Status: frozen.** No new features; still gate-wired via `backend-tests` in `make check`; kept as the verified Goal 0004 artifact and negative-test corpus. Its retirement is a written proposal awaiting the operator: `docs/research/PYTHON-BACKEND-RETIREMENT-PROPOSAL.md` (Goal 0022 completion record; ADR 0011 §5 requires the Java compiler to re-establish each property before any of its tests may retire).

## 3. Why Python at all? (the three separate Python roles)

Python appears in **three distinct, deliberate roles** — the frozen backend is only one of them:

| Python code | Role | Why it exists / why it stays |
|---|---|---|
| `jstg2/` | **Independent JSTG v2 validator** | ADR 0011 item 4: the validator "must stay independent of both producer and consumer". A different implementation language makes validator–compiler coupling mechanically detectable (`jstg2/test_independence.py` bans `frontend`/`jvm` imports). This is INV-TEST-001 thinking applied to the input contract: the compiler must not be the judge of its own input. |
| `backend/` | **Frozen Goal 0004 kernel** | Historical: it was the first end-to-end backend (Goal 0004, complete). "No ADR chose Python" (ADR 0011 Context) — it was a de facto spike-era implementation choice, later superseded. ADR 0011 §5 froze it instead of deleting it: its 24 test modules are the standing acceptance evidence for Goal 0004's properties (determinism, verifier safety, admission-only-path, split limits), they still run in `make check`, and each test may only retire after the Java compiler re-establishes the same property and the operator approves. Deleting a completed goal's artifact without a recorded decision would also break the goal-chain evidence discipline. |
| `scripts/`, `tests/` harnesses, `patches/ghc/` support | **Test/differential harness + repository tooling** | ADR 0011 item 4 keeps Python for driving CLIs, differential runners, the subagent governor (`run_agent.py`), sandboxing (`jvm_sandbox.py`), and the Goal 0002/0003 v1 tooling under `patches/ghc/`. Python unittest is the accepted test driver ("a Java test framework would be a new dependency and needs its own decision" — ADR 0011 Consequences). |

**Why lowering/emission moved off Python (ADR 0011 "Why", quoted in substance):** the Python backend lowered in Python, re-encoded blocks to a text format (`GHC-JVM-BLOCK-v0`), then started a fresh JVM per emit to parse that text again with the Class-File API — so the logic lived twice (block termination, identity decoding, `<clinit>` check, once per language), every emit paid a JVM spawn plus a `javac` run, and the compiler could not inspect its own bytes in-process. Consolidating on Java 25 puts code generator, bytecode library, runtime, and ABI constants in one language and one process. Rejected alternatives are recorded: keeping Python (text hop + twin logic), Haskell inside the frontend (would couple codegen to one GHC version's API and there is no pinned verified Haskell classfile library), Kotlin/Scala (a second JVM toolchain for nothing), ASM (extra dependency; the Class-File API ships with the pinned JDK).

**So the short answer:** the Python backend exists because Goal 0004 built the proving kernel in Python before any ADR fixed the implementation language; ADR 0011 (2026-09-14) deliberately froze rather than deleted it — as preserved evidence, a still-gated differential twin, and a negative-test corpus — until an explicit operator decision retires it via the written retirement proposal.

## 4. Runtime execution model in one picture (ADR 0012)

```
            ┌──────────────────────────────────────────────────────┐
            │ Dispatcher.run  (Java frame depth: constant)         │
            │   status = code.run(label, fiber)   ── loop ──┐      │
            └───────┬───────────────────────────────────────╪──────┘
                    ▼                                       │
            ┌──────────────────┐   CONTINUE → next block     │
            │ generated block  │   RETURN    → pop frame     │
            │ b<N>(Fiber):int  │   YIELD     → resume same   ├─◄─┘
            │  (private method)│   DONE      → exit 0        │
            └──────────────────┘   FAULT     → exit 4        │
                    │ writes ALL continuation-live state     │
                    │ (args, free vars, f.next) into the     │
                    │ Fiber BEFORE returning a status        │
                    ▼                                        │
            ┌──────────────────────────────────────────────┐ │
            │ Fiber: long[32] w · Object[32] r (registers) │─┘
            │        explicit 2-lane stack, per-lane limit │
            │        (reserve fault ≠ StackOverflowError)  │
            └──────────────────────────────────────────────┘
```

The Java stack is never load-bearing (INV-STACK-001): blocks never call blocks; every transfer is a status return. Between blocks is the only safe point, and all Haskell state lives in the Fiber (INV-STACK-003, enforced by the opt-in live-extent scan).
