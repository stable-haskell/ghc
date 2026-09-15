# Periodic review, review-1222..3217a684 (46 commits) — the reviewer's report (as returned; condensed where marked)

Reviewer: a fresh read-only general-purpose agent. The task file is
`task.json` in this directory and the role is ADVERSARIAL_REVIEWER.goal.
It worked from the method only. The harness blocked it from writing REPORT.md,
so the agent's final message is the report. Its probes were kept in a
temporary directory on the governor's host and are not part of the tree; the
governor reproduced H1 and H2 from their descriptions (see
oracle/0005/AC-STATUS.md).

Verdict: NOT fit to tag. CRITICAL 0, HIGH 2, MEDIUM 4, LOW 6, questions 2.

## HIGH
H1. Launcher StackOverflowError on a long top-level constructor chain. In
`Linker.java:239-298`, `staticValue` recurses per chain link (line 280) and
scans all `static_defs` per static (lines 259-264, quadratic). `rts/Main.java:76-85`
catches only Refused/Rejected/IOException. Input: `data L = N | C Int# L`,
`x0 = C 1# x1` … `x3000 = N`, a tail `len` loop, `entry n = len x0 n`, ARGS 5;
native 3005 at both levels. JVM with `-Xss256k` or `-Xss512k`: exit 1,
StackOverflowError (Json.renderTo / Linker.key / Linker.staticValue). Origin:
Goal 0022 code, kept by dc38f13a. Reproduced.

H2. No instrument catches a broken yield path in local-function self-tail
loops. `Codegen.java:786-788` (the `loopExtra` writes in `selfTailCall`). Input
T6: `entry n = case mk n of { Q -> 0#; p@(P _ _) -> let go 0# = p; go k = go (k
-# 1#) {- NOINLINE -} in case go n of { P a b -> a +# b; Q -> 1# } }`, -O0,
ARGS 150000; native 150007; the clean JVM prints 150007. With lines 786-788
deleted, T6 exits 4 (NullPointerException), and test_corpus_differential,
test_stack, test_state_and_extent and tests/e2e/test_execution all still pass.
The corpus has no P10 tail loop (test_stack.py:28-29), and word registers are
never cleared, so word-only lifted variables hide the plant. Reproduced.

## MEDIUM
M1. `ghc_jvm.py run` with a relative JAR path exits 5 ("load failed"): only
argv[0] is resolved and the JVM's cwd is work/ (93a7a75c). Reproduced.
M2. Build-time code runs unsandboxed with the inherited environment: the
frontend (Template Haskell in P04DoubleLitCase/P04FloatLitCase), the oracle
`ghc --make`, the link-only JVM step, and determinism builds. Freeze §8 covers
runs only. Read, not reproduced.
M3. 3a8e229e says the N08 continuation gap is "declared in AC-STATUS", but
oracle/0005/AC-STATUS.md does not exist at 3217a684. Round A's report is not
in the tree, and round A finding 12 has no disposition. Reproduced.
M4. The negative verdict checks for leftover JARs only for the build tool;
for compiler-tool cases (N10StaleDocument, N11DeepDocument), `{out_jar}` and
its `.tmp` are not checked (goal0005_negative.py:215-218). Read.

## LOW
L1. 3217a684's trailer says `Goal-0005-Category: none`, though it adds N10/N11
refusal behaviour. The order outcome is unchanged.
L2. jvm_sandbox.profile pastes paths into SBPL text; a path with `"` injects
rules. Rendered, not launched.
L3. `ghc_jvm.py run` returns negative signal statuses (exit 247/250/232), and
USAGE does not list them.
L4. jstg2 validate on N11's 50,000-deep document: exit 2 as documented, after
50.8 s and a 1.94 GB peak RSS; no memory bound on the validator step.
L5. The determinism README says "each build hashes 34 JSTG documents and 68 JAR
entries"; these are totals across the 28 pairs, not per build. The evidence
predates 01fe94d1 and 3217a684, so criterion 6 needs a rerun at the
completion pin.
L6. test_stack.py:170 runs -Xint without -Xss256k (Goal 0022 criterion 6
combined them); T1 passes with both.

## Questions
Q1. Is a stale caller that builds a constructor the callee module no longer
has refused? Not reproduced.
Q2. Where is round A finding 12 dispositioned?

## Checked with no finding (summary)
Sandbox: launchctl submit fails inside the profile. Local and mutual tail loops
at both levels, including fuel 1000 and live extent. The Char# unsigned fix,
sized canonical forms and float literal matching. The Java/Python
local-known-function fixed point. The high-water mark, the two-phase linker,
the loader and state-scan whitelists. The order-test logic. The classifier
round A verdict hashes.

## Not covered (summary)
jstg2 V2-V9 in depth; frontend beyond OPTIONS_GHC; all 179 new primops against
GHC (sampled); native escapes other than launchd; the bundle tool beyond
reading; determinism and bundle reruns; make check (host memory); the JSTG v2
spec and ADR 0010; Goal 0022 completion claims beyond AC11.
