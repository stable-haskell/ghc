# SPDX-License-Identifier: Apache-2.0
"""Upstream GHC testsuite execution route (source-only until leased runs).

Route seam (binding): each selected case compiles its FRESH ``.hs`` through
the INSTALLED target-prefixed compiler (``bin/jvm-unknown-java25-ghc`` under
the env-selected ``GHC_JVM_EXEC_INSTALL_HOME``, never a dev-tree binary);
then ONLY the jar is copied elsewhere and run as plain copied ``java -jar``
under the maintained deny-default sandbox profile.

This module is REAL execution plumbing, not a boolean/text-screen claim:
:func:`run_selected` compiles, copies, runs, and compares bytes. It reuses
the maintained pins/sandbox/resource utilities read-only (``jvm_sandbox``,
``procgroup``, ``agent_env``) and never shells out through a string.

Separate stdio singleton (PINNED but UNRUN): ``GHC_JVM_EXEC_BATCH=stdio``
selects only original cgrun015 through the same execution legs. Its paired
entry requires positive native provenance before the installed leg starts.
The exact golden is A without LF. This is additional paired tooling, not
official-harness acceptance; the original all.T directory g1/nonmoving setup
is preserved and is not a JVM capability claim.

Status: RED-UNVERIFIED. Leased native+JVM execution stays integrator-owned;
until the leased window runs, every leg reports ``red-unverified`` and no
acceptance is claimed. No official whole-testsuite invocation claim and no
Goal 17 claim are made here.

Upstream source (read-only, never copied): the pinned testsuite store at
``TESTSUITE_STORE`` (rev ``TESTSUITE_REV``). Upstream license:
BSD-3-Clause-style GHC license, ``LICENSE:1-12`` under that store; these
cases are not GPL exceptions. License text is NOT copied into this file.

Case selection: primops/should_run T6026 + T21624, codeGen/should_run
cgrun003 + cgrun007. Every declaration is exactly
``test(NAME,normal,compile_and_run,[''])`` in its CORRECT ``all.T`` file
(primops cases in primops, codeGen cases in codeGen); only unchanged
``.hs``/``.stdout`` are used (no companions/stdin/runargs/stderr; exit 0,
empty stderr).

Provisional next batch (PINNED but UNRUN): primops/should_run T7689,
codeGen/should_run cgrun001 + cgrun002 + cgrun004 -- the next exact
suitable normal compile_and_run neighbours (single-line canonical
declarations, ``.hs``+``.stdout`` only, tiny golden outputs). Their
source/stdout hashes and expected bytes are recorded below in
``PROVISIONAL_CASES`` and fail-closed by ``verify_provisional_hashes``
and ``provisional_declarations_exact``. By default they stay OUT of
``CASES`` and out of every execution leg: ``summarize`` reports them
under ``pinned-unrun``/``unrun-outcomes`` as ``unrun`` until a later
leased native+JAR batch qualifies them. The explicit opt-in selector
``GHC_JVM_EXEC_BATCH=provisional`` (see :func:`resolve_cases`) routes
the SAME real ``run_case`` legs at exactly this batch, with
``summarize(..., cases=...)`` denominators reflecting the selected
batch exactly; the default run stays exactly the original 4.
Per-case all.T/flags/input/pin data
ride the shared pins (same ``TESTSUITE_REV``, same
``NATIVE_COMMON_FLAGS``/``INSTALLED_OPT``, no stdin, no per-test flags).

Second normal batch (PINNED but UNRUN): codeGen/should_run cgrun005,
cgrun006, cgrun008 and cgrun009. Explicit ``GHC_JVM_EXEC_BATCH=normal2``
selects only these four via the same execution legs. The unchanged
``.stdout`` oracle for cgrun005 is ``196596\\n``; its source answer comment
is stale. Exact declarations, file pairs and hashes are checked below.
The directory setup adds a g1 way outside fast mode and omits nonmoving
ways; this route selects only the original normal way, never those extras.

Third normal batch (PINNED but UNRUN): codeGen/should_run cgrun010 through
cgrun013. Explicit ``GHC_JVM_EXEC_BATCH=normal3`` selects only these four
via the same execution legs, shared pins and license reference. Their
unchanged sources exercise tuples, dictionaries, mixed unboxed arguments
and overloading. The cgrun013 oracle includes printed quotes and a literal
backslash-n: ``b'"43\\\\n"\\n'``. No companion files, input or per-test flags.

Fourth normal batch (PINNED but UNRUN): codeGen/should_run cgrun014,
cgrun017, cgrun018 and cgrun019. Explicit ``GHC_JVM_EXEC_BATCH=normal4``
selects these four via the same legs and unchanged flags. They exercise
Float/Double printing, cyclic default methods and unboxed Float fields.
cgrun015 uses C putchar and cgrun016 expects exit 1/stderr, so neither is
selected by normal4. cgrun014's golden includes printed quotes and a literal backslash-n;
cgrun017's golden has no trailing newline. No companions or per-test flags.

Fifth normal batch (PINNED but UNRUN): codeGen/should_run cgrun020,
cgrun024, cgrun027 and cgrun028. Explicit ``GHC_JVM_EXEC_BATCH=normal5``
selects these four via the same legs, shared normal-way flags and license.
They cover Integer reading, superclass dictionaries, zero-method classes
and Double case/round. cgrun024's exact golden is ``b"False"`` with no
newline. Selection precedes execution: cgrun026 imports Data.Array.ST and
Data.Array.Unboxed, whose array-package documents are absent from the
current 207-document base snapshot, so it is outside this batch. No
companions, input, per-test flags or extra ways are selected. Each batch
has its own four-case denominator; historical results on other installed
profiles are never promoted to current-profile passes here.

Sixth normal batch (PINNED but UNRUN): codeGen/should_run cgrun031 and
cgrun032. Explicit ``GHC_JVM_EXEC_BATCH=normal6`` selects only these TWO
cases through the same native-first source/JAR route. They exercise mixed
boxed/Int# constructor fields and constructor-pattern functions returning
Int#. Both use only GHC.Base and implicit Prelude; no extra package,
companion, input or per-test flag is required. Their exact goldens are
``b"35\\n35\\n"`` and ``b"42\\n"``. These are the next declared cases after
cgrun028: cgrun029/030 have no declaration or source in this pinned suite.
This batch has denominator 2, independent of every earlier profile/result.

Byte-comparison batch (PINNED but UNRUN): primops/should_run CmpInt8 and
CmpWord8. Explicit ``GHC_JVM_EXEC_BATCH=primops8`` selects only these TWO
normal declarations. Each checks all 65,536 pairs of signed/unsigned byte
values through derived Eq/Ord for six relations, with the independent
64-byte stdout listing six ``Pass:`` lines. Imports are base-only
(Data.Int/Data.Word, Data.List and GHC.Exts); there are no companions,
stdin, stderr, extra ways, run arguments or per-test flags. Shared source
revision, license and native/installed flags apply unchanged. Selection
and hash/declaration checks do not qualify any execution leg.

Byte-arithmetic batch (PINNED but UNRUN): primops/should_run ArithInt8 and
ArithWord8. Explicit ``GHC_JVM_EXEC_BATCH=primops8arith`` selects exactly
these TWO normal declarations via the same native-first fresh-source/JAR
legs. They check 16-argument passing, unary negate/complement, byte add,
subtract, multiply, remainder, quotient and quotient/remainder pairs over
the full byte ranges. Upstream excludes division by zero and signed
minimum/-1 overflow. Each independent golden has eight ``Pass:`` lines;
source LANGUAGE/NOINLINE pragmas are unchanged, base imports only. No
companions, input, stderr, run arguments or per-test flags apply. This
selection does not qualify either leg, including schema/resource admission.

Seventh normal batch (PINNED but UNRUN): codeGen/should_run cgrun033 and
cgrun037. Explicit ``GHC_JVM_EXEC_BATCH=normal7`` selects only these TWO
cases through the unchanged native-first fresh-source/installed-JAR legs.
cgrun033 covers worker/wrapper handling of Int# results and constructor
patterns (GHC.Base only); cgrun037 covers an embedded NUL in a constant
string (Prelude only). Its independent golden is thirteen bytes including
that NUL: ``b"hello\x00 world\n"``. No companion, input, stderr, run argument
or per-test flags; normal directory ways and license apply unchanged.
The two-case denominator is independent of earlier runs and profiles.

Eighth normal batch (PINNED but UNRUN): codeGen/should_run cgrun039 and
cgrun040. Explicit ``GHC_JVM_EXEC_BATCH=normal8`` selects only these TWO
cases through the unchanged native-first fresh-source/installed-JAR legs.
They cover a locally-polymorphic class method and function-valued record
selectors/update, respectively. Both use implicit Prelude only, no extra
source pragmas, companions, stdin, stderr, run arguments or per-test flags.
cgrun039's independent golden is eighteen bytes with printed quotes and
a literal backslash-n: ``b'"Hello, world!\\n"\n'``; cgrun040 is ``b"11\n"``.
The normal way, shared source revision/license and flags apply unchanged;
selection/pin checks do not qualify execution on any installed profile.

Ninth normal batch (PINNED but UNRUN): primops/should_run CmpInt16 and
CmpWord16. Explicit ``GHC_JVM_EXEC_BATCH=normal9`` selects only these TWO
normal declarations via the same native-first fresh-source/installed-JAR
legs. Each checks pairs of signed/unsigned 16-bit values through
derived Eq/Ord for six relations, with the independent 64-byte stdout
listing six ``Pass:`` lines (reduced ranges ``[-50 .. 50]`` /
``[0 .. 100]``: the full range blows memory per the source comment).
Imports are base-only (Data.Int/Data.Word,
Data.List and GHC.Exts); there are no companions, stdin, stderr, extra
ways, run arguments or per-test flags. Shared source revision, license
and native/installed flags apply unchanged. The derived Eq/Ord Boolean
shapes may take the ordinary fallback, so no new case-tree selection is
claimed from this source; retained fresh -O0 JSTG plus plan/receipt
evidence stays required after a coherent install. Until then these cases
are source-UNRUN, never passes. Selection and hash/declaration checks do
not qualify any execution leg.

Tenth normal batch (PINNED but UNRUN): primops/should_run CmpInt32 and
CmpWord32. Explicit ``GHC_JVM_EXEC_BATCH=normal10`` selects only these TWO
normal declarations via the same native-first fresh-source/installed-JAR
legs. Each checks pairs of signed/unsigned 32-bit values through
derived Eq/Ord for six relations, with the independent 64-byte stdout
listing six ``Pass:`` lines (reduced ranges ``[-50 .. 50]`` /
``[0 .. 100]``: the full range blows memory per the source comment).
Imports are base-only (Data.Int/Data.Word,
Data.List and GHC.Exts); there are no companions, stdin, stderr, extra
ways, run arguments or per-test flags. Shared source revision, license
and native/installed flags apply unchanged. The derived Eq/Ord Boolean
shapes may take the ordinary fallback, so no new case-tree selection is
claimed from this source; retained fresh -O0 JSTG plus plan/receipt
evidence stays required after a coherent install. Until then these cases
are source-UNRUN, never passes. Selection and hash/declaration checks do
not qualify any execution leg.

Ways: the route covers the single original ``normal`` way per leg. Native
legs carry NO per-test/threaded/optimization flags beyond the pinned
upstream common recipe (``--make`` mode plus the hadrian
runTestGhcFlags list recorded on NATIVE_COMMON_FLAGS). Installed CLI
legs pass ``-O0`` explicitly (the route's normal default, not the
driver's own O1 default). No ``-threaded`` variant is recorded: the
initial normal ways need no extra variant. Cases run paired: native
first (independent pass required), then installed, then byte comparison.

Evidence: every executed stage records FULL argv, cwd, child env keys
only (never values), stdin-bytes-hash, raw stdout/stderr bytes (stored in
full for these small golden outputs; clipped at EVIDENCE_BYTES_CAP with
an explicit marker beyond), exit code, sandbox end marker, fatal report
text, and artifact+source hashes. Compile evidence is retained even when
the compile raises; run evidence (with its end marker) is retained even
when the run raises. Evidence files plus case inputs (source, oracle,
license lines, bindings) plus produced artifacts (native binary, jar)
are persisted under the caller-owned ``resultdir`` BEFORE any scratch
is deleted, and never deleted here. Owned scratch trees are removed
and the removal is verified into ``cleanup_owned`` (True only when the
tree is actually gone, False otherwise).

JDK: the installed-JVM leg DERIVES ``java`` from the selected install
record (no ambient JAVA_HOME/PATH) and records the derivation, the
binary pin, and a ``java -version`` verification with raw bytes. An
underived or unverified JDK is a setup refusal (unsupported), never a
compile-fail. Owned HOME is pinned for launches. Existing
``sanitize_env`` hygiene is kept everywhere.

Acceptance compares ACTUAL recorded bytes leg-vs-leg and leg-vs-upstream
golden, plus stderr-empty, exit-0, clean-end, and no-fatal-report
checks; no summary-level (length/count) equality is used. A case passes
only with BOTH legs passing.

Inventory: comments-aware parse of both ``all.T`` files counts 53 primops +
174 codeGen = 227 live declarations with no duplicate names. The naive
``test\\(`` regex wrongly admits the COMMENTED duplicate T7319 at codeGen
``all.T:123``; the parser below strips comments first and asserts the
exclusion. Selected 4/227 executed; the other 223 are reported not-run,
never skipped-silently (the pinned-unrun cases are a named
subset of the 223, reported distinctly, never double-counted out of
not-run). Unsupported means ONLY concrete adjudication on an
executed leg, never a count of non-canonical declarations, and never
overlaps not-run. ``summarize`` reports FOUR per-case outcomes distinctly
from leg counts. No regex admits new cases.
"""
from __future__ import annotations

import hashlib
import itertools
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path

HERE = Path(__file__).resolve()
SCRIPTS = HERE.parent

# Pinned upstream testsuite store (read-only root).
TESTSUITE_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
TESTSUITE_STORE = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
PRIMOPS_ALL_T = TESTSUITE_STORE / "testsuite/tests/primops/should_run/all.T"
CODEGEN_ALL_T = TESTSUITE_STORE / "testsuite/tests/codeGen/should_run/all.T"
# Upstream license reference (path+line; text never copied here).
UPSTREAM_LICENSE = TESTSUITE_STORE / "LICENSE"
UPSTREAM_LICENSE_LINES = (1, 12)

# Env selectors. Missing selectors SKIP loudly (never acceptance).
EXEC_INSTALL_HOME_ENV = "GHC_JVM_EXEC_INSTALL_HOME"
NATIVE_GHC_ENV = "GHC_JVM_EXEC_NATIVE_GHC"
#: Batch selector: default run is exactly the original 4 (CASES) with
#: unchanged active denominators; opt-in "provisional", "normal2", "normal3",
#: "normal4", "normal5", "normal6", "normal7", "normal8", "normal9", "normal10", "primops8", "primops8arith" or "stdio" routes
#: the SAME real run_case legs at the respective pinned batch. Any other
#: value fails closed (never silent acceptance, never keyword screening).
EXEC_BATCH_ENV = "GHC_JVM_EXEC_BATCH"
ORIGINAL_BATCH = "original"
PROVISIONAL_BATCH = "provisional"
NORMAL2_BATCH = "normal2"
NORMAL3_BATCH = "normal3"
NORMAL4_BATCH = "normal4"
NORMAL5_BATCH = "normal5"
NORMAL6_BATCH = "normal6"
NORMAL7_BATCH = "normal7"
NORMAL8_BATCH = "normal8"
NORMAL9_BATCH = "normal9"
NORMAL10_BATCH = "normal10"
PRIMOPS8_BATCH = "primops8"
PRIMOPS8_ARITH_BATCH = "primops8arith"
STDIO_BATCH = "stdio"
DEMO_PROG = "jvm-unknown-java25-ghc"

# Bounded execution (borrowed magnitudes from the maintained utilities).
COMPILE_TIMEOUT = 1800.0
RUN_TIMEOUT = 120.0
CPU_FACTOR = 4
JDK_VERSION_TIMEOUT = 60.0

# Installed CLI legs pass -O0 explicitly (route normal default).
INSTALLED_OPT = "-O0"
INSTALLED_LEG = "installed-jvm-O0"
# Native legs: the single original normal way. No per-test/threaded/
# optimization flags beyond the pinned upstream common recipe below
# (hadrian/src/Settings/Builders/RunTest.hs runTestGhcFlags lines 53-61,
# verified: lint/package/diagnostic flags with EXTRA_HC_OPTS empty on a
# registered target, so no -optc-fno-builtin). The helper adds --make
# (mode) plus that recipe verbatim; nothing else.
NATIVE_COMMON_FLAGS: tuple[str, ...] = (
    "--make",
    "-dcore-lint", "-dstg-lint", "-dcmm-lint",
    "-no-user-package-db", "-fno-dump-with-ways",
    "-fprint-error-index-links=never", "-rtsopts",
    "-fno-warn-missed-specialisations", "-fshow-warning-groups",
    "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
    "-Werror=compat", "-dno-debug-output",
)
NATIVE_WAY = "native"
# Pinned native oracle GHC binary hash (fail closed on mismatch).
NATIVE_GHC_SHA256 = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"


@dataclass(frozen=True)
class Case:
    """One selected upstream case (filenames only; bytes stay upstream)."""

    name: str
    subdir: str  # "primops/should_run" | "codeGen/should_run"
    hs_sha256: str
    stdout_sha256: str
    expected: bytes


CASES: tuple[Case, ...] = (
    Case("T6026", "primops/should_run",
         "d5751e50c78c2f919bea22eb04bcf5bbca98cb408a324ea7ae0fa9e0274a34b2",
         "25d4f2a86deb5e2574bb3210b67bb24fcc4afb19f93a7b65a057daa874a9d18e",
         b"11\n"),
    Case("T21624", "primops/should_run",
         "393108bac3dd843d85f481885c5a73da183e41cfc68976eabb394972fbc84a7e",
         "a9ac0c3ac83c40e1b4c3416066d63d324ee9f8c144641dfeed72d140b6557245",
         b"True\n"),
    Case("cgrun003", "codeGen/should_run",
         "834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
    Case("cgrun007", "codeGen/should_run",
         "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6",
         "f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06",
         b"5\n"),
)

#: Provisional next batch: PINNED but UNRUN. Same record shape as CASES
#: (source/stdout hashes intact, expected bytes exact); shared pins
#: (TESTSUITE_REV, NATIVE_COMMON_FLAGS/INSTALLED_OPT, no stdin) apply
#: unchanged. NOT part of any execution leg until a leased batch
#: qualifies them -- run_case/summarize case-outcomes never see them.
PROVISIONAL_CASES: tuple[Case, ...] = (
    Case("T7689", "primops/should_run",
         "cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e",
         "5a739d86002a7da226f1b8d5201d49cffab598cad77b77171a80f5e8bffa9d44",
         b"True\n" * 37),
    Case("cgrun001", "codeGen/should_run",
         "86de77fb84b39fa096c9c28fa7369668701be9f2bd12f9fe6bd67805a8546b5a",
         "012afc755e9b5f3c266526a8e42a581db2ebadaa9ce194fc26ba830a52912b6c",
         b"-42\n"),
    Case("cgrun002", "codeGen/should_run",
         "c91db3de04838bf4873baec7b6f70104f2a9f7d283eaea6c0d5dfbed52f962a9",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
    Case("cgrun004", "codeGen/should_run",
         "1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4",
         "2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a",
         b"9\n"),
)

#: Next four unchanged codeGen normal declarations. PINNED but UNRUN;
#: shared revision, license, flags and empty input apply. No qualification
#: is implied by selecting or hash-checking this batch.
NORMAL2_CASES: tuple[Case, ...] = (
    Case("cgrun005", "codeGen/should_run",
         "19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401",
         "a3aa43b3030cfe76e261cecfcbf8b1b6935f658f603751586e78439435498fee",
         b"196596\n"),
    Case("cgrun006", "codeGen/should_run",
         "8ebf6f7f55e1a67a8c5694ac73b5498c8d16ebc804b2000810850ed9fe5aea82",
         "1a252402972f6057fa53cc172b52b9ffca698e18311facd0f3b06ecaaef79e17",
         b"13\n"),
    Case("cgrun008", "codeGen/should_run",
         "f6aa07adc44bb83acfdec15e831d42b9297890cf288ba486a706083512b67db9",
         "a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164",
         b"12\n"),
    Case("cgrun009", "codeGen/should_run",
         "d812655ef46c6bdd17bce56eed277f037a627d2abd2995e7dd3abee9ae2cffcf",
         "f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06",
         b"5\n"),
)

#: Four more unchanged codeGen normal declarations. PINNED but UNRUN;
#: same revision, license, flags and empty input as the other batches.
NORMAL3_CASES: tuple[Case, ...] = (
    Case("cgrun010", "codeGen/should_run",
         "461806d9f0f46b8c38a61cf74accad2ce1aba32c67cb064c965d24d35b96358a",
         "10159baf262b43a92d95db59dae1f72c645127301661e0a3ce4e38b295a97c58",
         b"7\n"),
    Case("cgrun011", "codeGen/should_run",
         "0ffd5eed0be4ad48b063ce795315c05ccfee54ed25612d032ba76475bdd9ad1f",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
    Case("cgrun012", "codeGen/should_run",
         "7788f5473a40a873c639d55bfe05ebbc1dd06884f4027b221cae0f2eb4ee9bbc",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
    Case("cgrun013", "codeGen/should_run",
         "8b5bd48028237d828166d3b6b7f754f4d844b91d036ed4e3832b579eb635528b",
         "e59660ee960c614fb40611beef4aa18a0589f7268737473eb924ea2c300b7460",
         b'"43\\n"\n'),
)

#: Four further unchanged pure codeGen normal declarations. PINNED but UNRUN;
#: shared revision, license, flags and empty input apply unchanged.
NORMAL4_CASES: tuple[Case, ...] = (
    Case("cgrun014", "codeGen/should_run",
         "219e354c21cdca08cdcd80bd202db49b9c2f05bc945f30e0b844e860d9124e19",
         "a3a2cf633f4e293ab3c0b45cc91ba60141374788900a734449da87627c7e9c6f",
         b'"-42.0 -42.0\\n"\n'),
    Case("cgrun017", "codeGen/should_run",
         "2ea078096af6fca4e7d1ce8dc57515a7db7039340aa98feee9a914bb6324e76d",
         "432b0bae7f04d8a1b9315a510dd5ab9852d62ef8f0d0bdf9d4941db01aa0db0c",
         b"TrueTrueFalse"),
    Case("cgrun018", "codeGen/should_run",
         "6940a1f1b6d6402df87588f075c62e310bcd5c9a8e6f64fc7096b7ba9ef86ade",
         "a670032ef104a9dfed74e02d88efa32d4ef50e716693c29d2e374d9554ec0231",
         b"0.46920002\n"),
    Case("cgrun019", "codeGen/should_run",
         "d8411368da9ed3dff8273293221e58a3b29198576e536e77f959380443092a88",
         "d8802dfef77c7c1e7345ea57146eeb40947f6772ff70815f82fe8bc3b1cfc985",
         b"123400.0\n"),
)

#: Separate stdio singleton: PINNED but UNRUN. Original normal4 is unchanged.
#: This paired tooling is not official-harness acceptance or g1 qualification;
#: the pinned all.T directory setup and source/oracle bytes stay untouched.
STDIO_CASES: tuple[Case, ...] = (
    Case("cgrun015", "codeGen/should_run",
         "dafce2b5380dc25d387e79543c193066d4b7eb6a6b385559dff1985aedfedba9",
         "559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd",
         b"A"),
)


#: Prospective normal5 selection, before execution. Shared pins and normal
#: flags apply; cgrun026's unavailable array-package dependency is excluded.
NORMAL5_CASES: tuple[Case, ...] = (
    Case("cgrun020", "codeGen/should_run",
         "eeca4bcda6fb1ec2fb20f62f5e2429bd20829fbac0b01c1e9d957df156179840",
         "ee3aa64bb94a50845d5024cd4bd20202a4567aed5cd5328c0d97e9920775fc28",
         b"-1\n"),
    Case("cgrun024", "codeGen/should_run",
         "bfa821270fe6834d82df9db5c83a28a9d6e3c6935f04bdfa8c0df88be0670822",
         "60a33e6cf5151f2d52eddae9685cfa270426aa89d8dbc7dfb854606f1d1a40fe",
         b"False"),
    Case("cgrun027", "codeGen/should_run",
         "830a97cc9f4fdf940851967801194299e8b90bd28dfbfee5714f4401e7b8f4af",
         "1a62e878f334291869f88f4b71f8c157ee774b6bdb11d2ca86cccf2b48cef87b",
         b"58\n"),
    Case("cgrun028", "codeGen/should_run",
         "c51aab8a6ab669f22038bf75a3897b9f6a2676cdeaad591aa11aef843d4ee571",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
)

#: Two subsequent base-only codeGen normal declarations, selected before
#: execution. Source/oracle bytes stay upstream; all shared pins apply.
NORMAL6_CASES: tuple[Case, ...] = (
    Case("cgrun031", "codeGen/should_run",
         "8501db36070e4b51ce8df6a73319a056bc46483e30822790c49ba0697421e717",
         "1b53793e8fa838de056369219f8a0423aa0bd8d254b93f9d5fc25d0042fd5837",
         b"35\n35\n"),
    Case("cgrun032", "codeGen/should_run",
         "2d41b551423753f4b4a0a4c6a34848b4ec25fcb11719f339f8e043c48d435792",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
)

#: Two unchanged base-only primops normal declarations. PINNED but UNRUN;
#: expected bytes come from upstream .stdout, not source-derived results.
PRIMOPS8_CASES: tuple[Case, ...] = (
    Case("CmpInt8", "primops/should_run",
         "723145a3e202acc65b8cc471aacda98354a808b8a56436351d5aeea070c15475",
         "d96bfb7adba7841a45bc4323af7eebca7d9d5e1d804d07f7b872e79311d1f011",
         b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n"),
    Case("CmpWord8", "primops/should_run",
         "36d737055606bbdb67af229f91793fcda9e0867615cab810c48ae3f56749a4ae",
         "d96bfb7adba7841a45bc4323af7eebca7d9d5e1d804d07f7b872e79311d1f011",
         b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n"),
)

#: Two unchanged arithmetic primops normal declarations. PINNED but UNRUN;
#: all original source pragmas, native/common flags and upstream oracles stay.
PRIMOPS8_ARITH_CASES: tuple[Case, ...] = (
    Case("ArithInt8", "primops/should_run",
         "12d05c1e52aa8152038b9b2d6930bb7da535b3bf104007b3cbee45a58fb16fb6",
         "2e3866f9334df4080d10776c2866e3603411bd713e8e33c5a9861e08b92bf29d",
         b"Pass: passing Int8# on the stack\nPass: negateInt8#\n"
         b"Pass: plusInt8#\nPass: subInt8#\nPass: timesInt8#\n"
         b"Pass: remInt8#\nPass: quotInt8#\nPass: quotRemInt8#\n"),
    Case("ArithWord8", "primops/should_run",
         "e2a18b4a8742570d8c84e95281c3495ad47de05defc8e3d440a5289170c592f4",
         "6d814d4a7cc0cf684b65748a572622169b53e1b44b6f609d4287987f66ca5500",
         b"Pass: passing Word8# on the stack\nPass: notWord8#\n"
         b"Pass: plusWord8#\nPass: subWord8#\nPass: timesWord8#\n"
         b"Pass: remWord8#\nPass: quotWord8#\nPass: quotRemWord8#\n"),
)

#: Two unchanged base-only codeGen declarations, pinned before execution.
#: cgrun037's NUL is an actual oracle byte, never a string normalizer.
NORMAL7_CASES: tuple[Case, ...] = (
    Case("cgrun033", "codeGen/should_run",
         "e2ec9ff9a98e3b93dcea0102f08c8a7aa564f203a453318c6cf64c62c197923f",
         "a9ac0c3ac83c40e1b4c3416066d63d324ee9f8c144641dfeed72d140b6557245",
         b"True\n"),
    Case("cgrun037", "codeGen/should_run",
         "d115d790105c90db53bdceebba3d9fc1aa2a36f6b57f3cee4e7788814e7a3aec",
         "4823835616c3e788330894251588712f2f85e4224c037eca621a75d5a560b466",
         b"hello\x00 world\n"),
)


#: Two unchanged small, Prelude-only codeGen normal declarations. UNRUN;
#: independent stdout includes the original quoted/escaped string bytes.
NORMAL8_CASES: tuple[Case, ...] = (
    Case("cgrun039", "codeGen/should_run",
         "7adbbcb4a5c993aba1d1990f75c839db46259bd84aecd395211eaf553f1324af",
         "3a2d4b848ba66a458cf30c62f8ec7e305b6a538d2f4167462b4717ef439be466",
         b'"Hello, world!\\n"\n'),
    Case("cgrun040", "codeGen/should_run",
         "614de8758b23644d8541201199609d755d5ff066c1f3e0e1891924d68d4192b5",
         "25d4f2a86deb5e2574bb3210b67bb24fcc4afb19f93a7b65a057daa874a9d18e",
         b"11\n"),
)


#: Two unchanged base-only primops normal declarations (16-bit compare).
#: PINNED but UNRUN; expected bytes come from upstream .stdout, not
#: source-derived results. No new case-tree selection is claimed: derived
#: Eq/Ord Boolean shapes may ordinary-fallback.
NORMAL9_CASES: tuple[Case, ...] = (
    Case("CmpInt16", "primops/should_run",
         "926625e2901a66cb94645c05cdeaf2cc8f9a4fbb9cda00834b92bf85ed0cc34f",
         "d96bfb7adba7841a45bc4323af7eebca7d9d5e1d804d07f7b872e79311d1f011",
         b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n"),
    Case("CmpWord16", "primops/should_run",
         "b08df37b9e21a680e973061ccc963846d6e83620c32fc9eafe493179dce2d86c",
         "d96bfb7adba7841a45bc4323af7eebca7d9d5e1d804d07f7b872e79311d1f011",
         b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n"),
)


#: Two unchanged base-only primops normal declarations (32-bit compare).
#: PINNED but UNRUN; expected bytes come from upstream .stdout, not
#: source-derived results. No new case-tree selection is claimed: derived
#: Eq/Ord Boolean shapes may ordinary-fallback.
NORMAL10_CASES: tuple[Case, ...] = (
    Case("CmpInt32", "primops/should_run",
         "4e29c6a0925091350eb4001187b8b1345d84e3c13d39f1c53583248e2b7884b7",
         "d96bfb7adba7841a45bc4323af7eebca7d9d5e1d804d07f7b872e79311d1f011",
         b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n"),
    Case("CmpWord32", "primops/should_run",
         "8217783bcdd5ce4c7fd8fc57d141f3cbe77da767af7cd8b09abc1db9b0edc8aa",
         "d96bfb7adba7841a45bc4323af7eebca7d9d5e1d804d07f7b872e79311d1f011",
         b"Pass: (==)\nPass: (/=)\nPass: (<)\nPass: (>)\nPass: (<=)\nPass: (>=)\n"),
)


EXPECTED_INVENTORY = {"primops": 53, "codeGen": 174, "total": 227}


def case_dir(case: Case) -> Path:
    return TESTSUITE_STORE / "testsuite/tests" / case.subdir


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verify_case_hashes(cases: tuple[Case, ...] = CASES) -> None:
    """Fail closed: every recorded hash must match before anything is written."""
    for case in cases:
        d = case_dir(case)
        hs = d / f"{case.name}.hs"
        out = d / f"{case.name}.stdout"
        if _sha256(hs) != case.hs_sha256:
            raise ValueError(f"{case.name}.hs hash mismatch; refusing")
        if _sha256(out) != case.stdout_sha256:
            raise ValueError(f"{case.name}.stdout hash mismatch; refusing")
        if out.read_bytes() != case.expected:
            raise ValueError(f"{case.name}.stdout bytes differ from recorded expected")


# ------------------------------------------------ inventory (pure file reads)

_DECL = re.compile(
    r"test\('([^']+)'\s*,(.*?)(multi_compile_and_run|compile_and_run)\s*,\s*\[(.*?)\]\)",
    re.DOTALL,
)


def _strip_comments(text: str) -> str:
    """Cut ``#`` comments; a ``#`` inside quotes is not a comment."""
    out: list[str] = []
    sq = dq = esc = skipping = False
    for ch in text:
        if skipping:
            if ch == "\n":
                skipping = False
                out.append(ch)
            continue
        if esc:
            out.append(ch)
            esc = False
        elif ch == "\\" and (sq or dq):
            out.append(ch)
            esc = True
        elif ch == "'" and not dq:
            sq = not sq
            out.append(ch)
        elif ch == '"' and not sq:
            dq = not dq
            out.append(ch)
        elif ch == "#" and not sq and not dq:
            skipping = True
        else:
            out.append(ch)
    return "".join(out)


@dataclass
class Inventory:
    primops_names: list[str] = field(default_factory=list)
    codegen_names: list[str] = field(default_factory=list)
    noncanonical: list[str] = field(default_factory=list)
    setup_features: list[str] = field(default_factory=list)

    @property
    def total(self) -> int:
        return len(self.primops_names) + len(self.codegen_names)


def _parse_all_t(path: Path) -> tuple[list[str], list[str], list[str]]:
    """Return (live names, non-canonical names, setup features) for one all.T."""
    raw = path.read_text(encoding="utf-8")
    stripped = _strip_comments(raw)
    names: list[str] = []
    noncanonical: list[str] = []
    for m in _DECL.finditer(stripped):
        name, middle, kind, args = m.group(1), m.group(2), m.group(3), m.group(4)
        names.append(name)
        # `middle` carries the declaration's own trailing comma
        # (test('NAME', normal, compile_and_run, [''])).
        if not (kind == "compile_and_run" and middle.strip().rstrip(",").strip() == "normal"
                and args.strip() == "''"):
            noncanonical.append(name)
    setup = [ln.strip() for ln in stripped.splitlines()
             if ln.strip().startswith("setTestOpts")]
    return names, noncanonical, setup


def inventory() -> Inventory:
    inv = Inventory()
    inv.primops_names, nc1, s1 = _parse_all_t(PRIMOPS_ALL_T)
    inv.codegen_names, nc2, s2 = _parse_all_t(CODEGEN_ALL_T)
    inv.noncanonical = nc1 + nc2
    inv.setup_features = s1 + s2
    if len(inv.primops_names) != EXPECTED_INVENTORY["primops"]:
        raise ValueError(f"primops live={len(inv.primops_names)} != 53")
    if len(inv.codegen_names) != EXPECTED_INVENTORY["codeGen"]:
        raise ValueError(f"codeGen live={len(inv.codegen_names)} != 174")
    if inv.total != EXPECTED_INVENTORY["total"]:
        raise ValueError(f"total live={inv.total} != 227")
    # See Note [B3 Exec-route declaration single pass]: one pass over
    # both name lists (no ``list`` concatenation copy) builds the
    # occurrence map backing both the duplicate check and the
    # exactly-once T7319 check, replacing the extra ``list.count`` scan.
    name_counts: dict[str, int] = {}
    for n in itertools.chain(inv.primops_names, inv.codegen_names):
        name_counts[n] = name_counts.get(n, 0) + 1
    dupes = {n for n, c in name_counts.items() if c > 1}
    if dupes:
        raise ValueError(f"duplicate live names: {sorted(dupes)}")
    if name_counts.get("T7319", 0) != 1:
        raise ValueError("commented duplicate T7319 not excluded exactly-once")
    return inv


def _exact_declaration_line(name: str) -> str:
    return f"test('{name}', normal, compile_and_run, [''])"


# Note [B3 Exec-route declaration single pass]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Every declaration batch used to re-read both ``all.T`` files once
# per case (file I/O + decode per case) and rescan every line per
# case (O(cases x lines)).  The fold reads each ``all.T`` once per
# batch and indexes its declaration lines by test name in the same
# pass, so each case is an O(1) dict lookup.  The index is exact:
# case names never contain quotes, so ``by_name[name]`` holds exactly
# the lines starting with ``test('name'`` that the old list
# comprehension collected, in file order (hence identical ``hits``
# / ``strays`` values in every refusal message).
_DECL_NAME_RE = re.compile(r"^test\('([^']*)'")


def _all_t_decl_index(files: dict[str, Path]) -> dict[str, dict[str, list[str]]]:
    """Read each ``all.T`` once; map test name to its declaration lines."""
    index: dict[str, dict[str, list[str]]] = {}
    for subdir, path in files.items():
        by_name: dict[str, list[str]] = {}
        for ln in path.read_text(encoding="utf-8").splitlines():
            m = _DECL_NAME_RE.match(ln)
            if m:
                by_name.setdefault(m.group(1), []).append(ln)
        index[subdir] = by_name
    return index


def selected_declarations_exact(inv: Inventory,
                                cases: tuple[Case, ...] = CASES) -> None:
    """Each selected case is exactly declared in its CORRECT all.T file.

    Combined live-set membership is not enough: T6026/T21624 must sit in
    primops/should_run/all.T and cgrun003/cgrun007 in
    codeGen/should_run/all.T, each exactly once as the canonical line,
    with no stray declaration in the other file.
    """
    live = set(inv.primops_names) | set(inv.codegen_names)
    files = {
        "primops/should_run": PRIMOPS_ALL_T,
        "codeGen/should_run": CODEGEN_ALL_T,
    }
    # See Note [B3 Exec-route declaration single pass].
    index = _all_t_decl_index(files)
    for case in cases:
        if case.name not in live:
            raise ValueError(f"{case.name}: not a live declaration")
        if case.subdir not in files:
            raise ValueError(f"{case.name}: unknown subdir {case.subdir}")
        want = _exact_declaration_line(case.name)
        hits = index[case.subdir].get(case.name, [])
        if hits != [want]:
            raise ValueError(
                f"{case.name}: not exactly {want!r} in {case.subdir}/all.T: {hits!r}")
        for other_subdir in files:
            if other_subdir == case.subdir:
                continue
            strays = index[other_subdir].get(case.name, [])
            if strays:
                raise ValueError(f"{case.name}: stray declaration in "
                                 f"{other_subdir}/all.T: {strays!r}")


def verify_provisional_hashes(
        cases: tuple[Case, ...] = PROVISIONAL_CASES) -> None:
    """Fail closed: every provisional hash must match (same rule as
    :func:`verify_case_hashes`); provisional cases never reach execution."""
    verify_case_hashes(cases)


def provisional_declarations_exact(inv: Inventory) -> None:
    """Each provisional case is exactly declared in its CORRECT all.T.

    Same per-file exactness rule as :func:`selected_declarations_exact`:
    combined live-set membership is not enough. Provisional names must
    never overlap CASES names.
    """
    live = set(inv.primops_names) | set(inv.codegen_names)
    files = {
        "primops/should_run": PRIMOPS_ALL_T,
        "codeGen/should_run": CODEGEN_ALL_T,
    }
    # See Note [B3 Exec-route declaration single pass].
    index = _all_t_decl_index(files)
    selected = {c.name for c in CASES}
    for case in PROVISIONAL_CASES:
        if case.name in selected:
            raise ValueError(f"{case.name}: provisional overlaps executed CASES")
        if case.name not in live:
            raise ValueError(f"{case.name}: not a live declaration")
        if case.subdir not in files:
            raise ValueError(f"{case.name}: unknown subdir {case.subdir}")
        want = _exact_declaration_line(case.name)
        hits = index[case.subdir].get(case.name, [])
        if hits != [want]:
            raise ValueError(
                f"{case.name}: not exactly {want!r} in {case.subdir}/all.T: {hits!r}")
        for other_subdir in files:
            if other_subdir == case.subdir:
                continue
            strays = index[other_subdir].get(case.name, [])
            if strays:
                raise ValueError(f"{case.name}: stray declaration in "
                                 f"{other_subdir}/all.T: {strays!r}")


def normal2_declarations_exact(inv: Inventory) -> None:
    """Check exact normal declarations and no companion/input files."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES}
    if previous & {c.name for c in NORMAL2_CASES}:
        raise ValueError("normal2 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL2_CASES)
    for case in NORMAL2_CASES:
        names = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if names != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {names!r}")


def normal3_declarations_exact(inv: Inventory) -> None:
    """Check exact normal declarations and no companion/input files."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES}
    if previous & {c.name for c in NORMAL3_CASES}:
        raise ValueError("normal3 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL3_CASES)
    for case in NORMAL3_CASES:
        names = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if names != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {names!r}")


def normal4_declarations_exact(inv: Inventory) -> None:
    """Check exact normal declarations, disjoint names and only source/golden."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES + NORMAL3_CASES}
    if previous & {c.name for c in NORMAL4_CASES}:
        raise ValueError("normal4 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL4_CASES)
    for case in NORMAL4_CASES:
        names = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if names != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {names!r}")


def normal5_declarations_exact(inv: Inventory) -> None:
    """Check exact normal declarations, disjoint names and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES}
    if previous & {c.name for c in NORMAL5_CASES}:
        raise ValueError("normal5 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL5_CASES)
    for case in NORMAL5_CASES:
        names = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if names != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {names!r}")


def normal6_declarations_exact(inv: Inventory) -> None:
    """Check disjoint, unique exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES}
    names = [c.name for c in NORMAL6_CASES]
    if len(names) != len(set(names)):
        raise ValueError("normal6 duplicates a selected case")
    if previous & set(names):
        raise ValueError("normal6 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL6_CASES)
    for case in NORMAL6_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


def primops8_declarations_exact(inv: Inventory) -> None:
    """Check unique/disjoint exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES}
    names = [c.name for c in PRIMOPS8_CASES]
    if len(names) != len(set(names)):
        raise ValueError("primops8 duplicates a selected case")
    if previous & set(names):
        raise ValueError("primops8 overlaps an existing batch")
    selected_declarations_exact(inv, PRIMOPS8_CASES)
    for case in PRIMOPS8_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


def primops8arith_declarations_exact(inv: Inventory) -> None:
    """Check unique/disjoint exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                + PRIMOPS8_CASES}
    names = [c.name for c in PRIMOPS8_ARITH_CASES]
    if len(names) != len(set(names)):
        raise ValueError("primops8arith duplicates a selected case")
    if previous & set(names):
        raise ValueError("primops8arith overlaps an existing batch")
    selected_declarations_exact(inv, PRIMOPS8_ARITH_CASES)
    for case in PRIMOPS8_ARITH_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


def normal7_declarations_exact(inv: Inventory) -> None:
    """Check disjoint, unique exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                + PRIMOPS8_CASES + PRIMOPS8_ARITH_CASES}
    names = [c.name for c in NORMAL7_CASES]
    if len(names) != len(set(names)):
        raise ValueError("normal7 duplicates a selected case")
    if previous & set(names):
        raise ValueError("normal7 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL7_CASES)
    for case in NORMAL7_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")

def normal8_declarations_exact(inv: Inventory) -> None:
    """Check disjoint, unique exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                + PRIMOPS8_CASES + PRIMOPS8_ARITH_CASES + NORMAL7_CASES}
    names = [c.name for c in NORMAL8_CASES]
    if len(names) != len(set(names)):
        raise ValueError("normal8 duplicates a selected case")
    if previous & set(names):
        raise ValueError("normal8 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL8_CASES)
    for case in NORMAL8_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


def normal9_declarations_exact(inv: Inventory) -> None:
    """Check disjoint, unique exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                + PRIMOPS8_CASES + PRIMOPS8_ARITH_CASES + NORMAL7_CASES + NORMAL8_CASES}
    names = [c.name for c in NORMAL9_CASES]
    if len(names) != len(set(names)):
        raise ValueError("normal9 duplicates a selected case")
    if previous & set(names):
        raise ValueError("normal9 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL9_CASES)
    for case in NORMAL9_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


def normal10_declarations_exact(inv: Inventory) -> None:
    """Check disjoint, unique exact normal declarations and source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                + PRIMOPS8_CASES + PRIMOPS8_ARITH_CASES + NORMAL7_CASES + NORMAL8_CASES + NORMAL9_CASES}
    names = [c.name for c in NORMAL10_CASES]
    if len(names) != len(set(names)):
        raise ValueError("normal10 duplicates a selected case")
    if previous & set(names):
        raise ValueError("normal10 overlaps an existing batch")
    selected_declarations_exact(inv, NORMAL10_CASES)
    for case in NORMAL10_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


def stdio_declarations_exact(inv: Inventory) -> None:
    """One disjoint original normal declaration, with source/golden only."""
    previous = {c.name for c in CASES + PROVISIONAL_CASES + NORMAL2_CASES
                + NORMAL3_CASES + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                + PRIMOPS8_CASES + PRIMOPS8_ARITH_CASES + NORMAL7_CASES
                + NORMAL8_CASES + NORMAL9_CASES + NORMAL10_CASES}
    if len(STDIO_CASES) != 1:
        raise ValueError("stdio requires exactly one selected case")
    if previous & {c.name for c in STDIO_CASES}:
        raise ValueError("stdio overlaps an existing batch")
    selected_declarations_exact(inv, STDIO_CASES)
    for case in STDIO_CASES:
        files = {p.name for p in case_dir(case).glob(f"{case.name}*")}
        if files != {f"{case.name}.hs", f"{case.name}.stdout"}:
            raise ValueError(f"{case.name}: unexpected companion/input files: {files!r}")


# ------------------------------------------------ selectors (missing => SKIP)

def resolve_demo_cmd(explicit_home: str | None = None) -> Path | None:
    home = explicit_home or os.environ.get(EXEC_INSTALL_HOME_ENV)
    if not home:
        return None
    cmd = Path(home) / "bin" / DEMO_PROG
    return cmd if cmd.is_file() else None


def resolve_native_ghc(explicit: str | None = None) -> Path | None:
    """Resolve the pinned native GHC; fail closed on hash mismatch.

    Existence alone is not identity: the binary bytes must match
    NATIVE_GHC_SHA256, otherwise ValueError (never silent acceptance).
    """
    raw = explicit or os.environ.get(NATIVE_GHC_ENV)
    if not raw:
        return None
    ghc = Path(raw)
    if not ghc.is_file():
        return None
    if _sha256(ghc) != NATIVE_GHC_SHA256:
        raise ValueError(f"native GHC at {ghc} does not match the pinned hash; refusing")
    return ghc


def resolve_cases(batch: str | None = None) -> tuple[Case, ...]:
    """Return the active bounded batch (default: exactly the original 4).

    ``batch`` overrides; otherwise ``GHC_JVM_EXEC_BATCH`` is read
    (absent means ``original``). ``provisional``, ``normal2``, ``normal3``,
    ``normal4``, ``normal5``, ``normal6``, ``normal7``, ``normal8``, ``normal9``, ``normal10``, ``primops8``, ``primops8arith`` and ``stdio`` select
    their respective pinned batches; anything else raises ValueError
    (fail closed). The returned batch runs through the SAME real
    :func:`run_case` legs and the SAME
    :func:`summarize` denominators (via ``cases=``) -- no separate
    plumbing, no keyword screening.
    """
    want = batch if batch is not None else os.environ.get(EXEC_BATCH_ENV, ORIGINAL_BATCH)
    if want == ORIGINAL_BATCH:
        return CASES
    if want == PROVISIONAL_BATCH:
        return PROVISIONAL_CASES
    if want == NORMAL2_BATCH:
        return NORMAL2_CASES
    if want == NORMAL3_BATCH:
        return NORMAL3_CASES
    if want == NORMAL4_BATCH:
        return NORMAL4_CASES
    if want == NORMAL5_BATCH:
        return NORMAL5_CASES
    if want == NORMAL6_BATCH:
        return NORMAL6_CASES
    if want == NORMAL7_BATCH:
        return NORMAL7_CASES
    if want == NORMAL8_BATCH:
        return NORMAL8_CASES
    if want == NORMAL9_BATCH:
        return NORMAL9_CASES
    if want == NORMAL10_BATCH:
        return NORMAL10_CASES
    if want == PRIMOPS8_BATCH:
        return PRIMOPS8_CASES
    if want == PRIMOPS8_ARITH_BATCH:
        return PRIMOPS8_ARITH_CASES
    if want == STDIO_BATCH:
        return STDIO_CASES
    raise ValueError(
        f"unknown {EXEC_BATCH_ENV}={want!r}; want {ORIGINAL_BATCH!r}, "
        f"{PROVISIONAL_BATCH!r}, {NORMAL2_BATCH!r}, {NORMAL3_BATCH!r}, "
        f"{NORMAL4_BATCH!r}, {NORMAL5_BATCH!r}, {NORMAL6_BATCH!r}, {NORMAL7_BATCH!r}, {NORMAL8_BATCH!r}, {NORMAL9_BATCH!r}, {NORMAL10_BATCH!r}, "
        f"{PRIMOPS8_BATCH!r}, {PRIMOPS8_ARITH_BATCH!r} or {STDIO_BATCH!r}; refusing")


# ------------------------------------------------ execution plumbing (leased)

#: Evidence byte cap. Golden outputs are a few bytes and are always stored
#: in full; anything beyond this cap is clipped with an explicit marker
#: (the transport caps underneath are larger, so the marker is reachable).
EVIDENCE_BYTES_CAP = 1 << 20  # 1 MiB

#: stdin disposition for sandbox runs (DEVNULL): sha256 of empty input.
EMPTY_SHA256 = hashlib.sha256(b"").hexdigest()


def _scripts_on_path() -> None:
    if str(SCRIPTS) not in sys.path:
        sys.path.insert(0, str(SCRIPTS))


def _sandbox_child_env_keys() -> list[str]:
    """Child env keys for copied-jar/native run stages.

    The sandbox builds a fixed env (ENVIRONMENT + TMPDIR); read the keys
    read-only from the utility instead of restating them.
    """
    _scripts_on_path()
    import jvm_sandbox  # noqa: E402
    return sorted(set(jvm_sandbox.ENVIRONMENT) | {"TMPDIR"})


@dataclass
class StageEvidence:
    """Full per-stage evidence: argv, cwd, env keys only (never values),
    stdin-bytes-hash, raw stdout/stderr bytes (full up to
    EVIDENCE_BYTES_CAP, explicit truncation marker beyond), exit code,
    sandbox end marker, and artifact+source hashes."""

    argv: list[str] = field(default_factory=list)
    cwd: str = ""
    env_keys: list[str] = field(default_factory=list)
    stdin_sha256: str | None = None
    returncode: int | None = None
    ended: str | None = None  # sandbox "timeout"/"output cap" marker, else None
    stdout: bytes = b""
    stderr: bytes = b""
    stdout_truncated: bool = False
    stderr_truncated: bool = False
    artifact_sha256: str | None = None
    source_sha256: str | None = None
    fatal: str | None = None  # fatal runtime report text (capped), else None

    @property
    def stdout_bytes(self) -> int:
        return len(self.stdout)

    @property
    def stderr_bytes(self) -> int:
        return len(self.stderr)


@dataclass
class JdkEvidence:
    """Installed-JDK verification for the JVM leg.

    The `java` is DERIVED from the selected install record
    (``<home>/libexec/ghc-jvm/jdk-home.txt``), never ambient JAVA_HOME
    or PATH: no ambient interpreter can qualify the run. Records the
    derived paths, the java binary hash (pin), and the raw
    `java -version` bytes. Never records env values. The legacy
    JAVA_HOME booleans stay as fields (always False: JAVA_HOME is never
    consulted) so persisted records keep their shape.
    """

    java_argv0: str = ""
    java_resolved: str = ""
    java_home_set: bool = False
    from_java_home: bool = False
    jdk_home: str = ""
    java_sha256: str | None = None
    version_returncode: int | None = None
    version_stdout: bytes = b""
    version_stderr: bytes = b""
    version_truncated: bool = False
    verified: bool = False
    note: str = ""


@dataclass
class CaseReport:
    name: str
    leg: str
    status: str  # pass | compile-fail | runtime-diff-fail | unsupported | red-unverified
    native_bytes: int = 0
    jar_sha256: str | None = None
    copied_run_bytes: int = 0
    stages: dict[str, StageEvidence] = field(default_factory=dict)
    jdk: JdkEvidence | None = None
    cleanup_owned: bool = False
    note: str = ""
    # Per-stage extra doc entries for persistence (stage name -> dict),
    # e.g. tool pins recorded alongside the stage that used them.
    stage_extra: dict[str, dict[str, object]] = field(default_factory=dict)


class CompileFailed(RuntimeError):
    """A compile step failed; carries its stage evidence (never dropped)."""

    def __init__(self, msg: str, evidence: StageEvidence):
        super().__init__(msg)
        self.evidence = evidence


def _to_bytes(data: object) -> bytes:
    if data is None:
        return b""
    if isinstance(data, bytes):
        return data
    return str(data).encode("utf-8", errors="replace")


def _cap_bytes(data: bytes) -> tuple[bytes, bool]:
    if len(data) > EVIDENCE_BYTES_CAP:
        return data[:EVIDENCE_BYTES_CAP], True
    return data, False


def _build_stage(*, argv: list[str], cwd: object, env_keys: list[str],
                 stdin_sha256: str | None, returncode: int | None,
                 ended: str | None, stdout: object, stderr: object,
                 artifact_sha256: str | None = None,
                 source_sha256: str | None = None,
                 fatal: object = None) -> StageEvidence:
    out, out_tr = _cap_bytes(_to_bytes(stdout))
    err, err_tr = _cap_bytes(_to_bytes(stderr))
    fatal_text = _to_bytes(fatal).decode("utf-8", errors="replace") if fatal else None
    if fatal_text is not None and len(fatal_text) > 8192:
        fatal_text = fatal_text[:8192] + "\n[... fatal report clipped ...]"
    return StageEvidence(
        argv=list(argv), cwd=str(cwd), env_keys=list(env_keys),
        stdin_sha256=stdin_sha256, returncode=returncode, ended=ended,
        stdout=out, stderr=err,
        stdout_truncated=out_tr, stderr_truncated=err_tr,
        artifact_sha256=artifact_sha256, source_sha256=source_sha256,
        fatal=fatal_text)


def _safe_stem(*parts: str) -> str:
    return "-".join(
        "".join(c if (c.isalnum() or c in "._-") else "_" for c in str(p))
        for p in parts)


def _persist_stage(resultdir: Path, case_name: str, leg: str, stage: str,
                   ev: StageEvidence,
                   extra: dict[str, object] | None = None) -> Path:
    """Write one stage's evidence files. Caller-owned dir; never deleted here."""
    resultdir.mkdir(parents=True, exist_ok=True)
    stem = _safe_stem(case_name, leg, stage)
    (resultdir / f"{stem}.stdout").write_bytes(ev.stdout)
    (resultdir / f"{stem}.stderr").write_bytes(ev.stderr)
    doc: dict[str, object] = {
        "case": case_name, "leg": leg, "stage": stage,
        "argv": ev.argv, "flags": ev.argv[1:],
        "cwd": ev.cwd, "env_keys": ev.env_keys,
        "stdin_sha256": ev.stdin_sha256,
        "returncode": ev.returncode, "ended": ev.ended,
        "stdout_file": f"{stem}.stdout", "stdout_len": len(ev.stdout),
        "stdout_truncated": ev.stdout_truncated,
        "stderr_file": f"{stem}.stderr", "stderr_len": len(ev.stderr),
        "stderr_truncated": ev.stderr_truncated,
        "artifact_sha256": ev.artifact_sha256,
        "source_sha256": ev.source_sha256,
        "fatal": ev.fatal,
    }
    if extra:
        doc.update(extra)
    meta = resultdir / f"{stem}.json"
    meta.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return meta


def _persist_jdk(resultdir: Path, case_name: str, leg: str, jdk: JdkEvidence) -> Path:
    """Write the JDK verification files. Caller-owned dir; never deleted here."""
    resultdir.mkdir(parents=True, exist_ok=True)
    stem = _safe_stem(case_name, leg, "jdk")
    (resultdir / f"{stem}.version.stdout").write_bytes(jdk.version_stdout)
    (resultdir / f"{stem}.version.stderr").write_bytes(jdk.version_stderr)
    doc = {
        "case": case_name, "leg": leg,
        "java_argv0": jdk.java_argv0, "java_resolved": jdk.java_resolved,
        "java_home_set": jdk.java_home_set, "from_java_home": jdk.from_java_home,
        "jdk_home": jdk.jdk_home, "java_sha256": jdk.java_sha256,
        "version_returncode": jdk.version_returncode,
        "version_stdout_len": len(jdk.version_stdout),
        "version_stderr_len": len(jdk.version_stderr),
        "version_truncated": jdk.version_truncated,
        "verified": jdk.verified, "note": jdk.note,
    }
    meta = resultdir / f"{stem}.json"
    meta.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return meta


def resolve_install_jdk(demo_cmd: Path) -> tuple[Path, str, str]:
    """Derive (java, jdk_home, java_sha256) from the SELECTED install.

    Reads ``<install-home>/libexec/ghc-jvm/jdk-home.txt`` (the install's
    own record, same self-contained discovery the driver uses) and fails
    closed when the record or the binary is missing. No ambient
    JAVA_HOME or PATH fallback: an unrecorded interpreter never
    qualifies a run.
    """
    home = demo_cmd.resolve().parent.parent
    rec = home / "libexec/ghc-jvm/jdk-home.txt"
    if not rec.is_file():
        raise ValueError(f"install JDK record missing: {rec}; refusing")
    # Note [Install JDK record failures are setup refusals]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # A missing, unreadable, undecodable, or blank install record is
    # a setup refusal (``unsupported``), never a crash and never a
    # compile verdict: the JVM leg cannot qualify without a derived
    # JDK. The legacy bare ``splitlines()[0]`` indexing turned a
    # blank record into an ``IndexError`` escaping :func:`run_case`;
    # non-UTF-8 bytes escaped as ``UnicodeError`` the same way. Both
    # now fail closed as ``ValueError`` alongside the missing-record
    # refusal, with the record path named in the message.
    try:
        text = rec.read_text(encoding="utf-8")
    except (OSError, UnicodeError) as e:
        raise ValueError(f"install JDK record unreadable: {rec}; refusing") from e
    lines = text.strip().splitlines()
    if not lines or not lines[0].strip():
        raise ValueError(f"install JDK record empty: {rec}; refusing")
    jdk_home = lines[0].strip()
    java = Path(jdk_home) / "bin/java"
    if not java.is_file():
        raise ValueError(f"install JDK java missing: {java}; refusing")
    return java, jdk_home, _sha256(java)


def child_env_parity(env):
    """Child-env parity for compile/probe legs (see runner w303 note).

    Returns a copy of ``env`` whose ``PATH`` appends the system dirs
    ``/usr/bin`` and ``/bin`` (deduped, existing order preserved) so
    bare helpers a compiler leg may spawn resolve even on nix-only
    lane PATHs, and whose locale pins ``C.UTF-8`` only when the
    caller set neither ``LANG`` nor ``LC_ALL``. The input mapping is
    never mutated and no pinned case gains stdin/stderr helpers: the
    cases here stay single-file, stdin-free legs.
    """
    out = dict(env)
    parts = [p for p in str(out.get("PATH", "")).split(os.pathsep) if p]
    for extra in ("/usr/bin", "/bin"):
        if extra not in parts:
            parts.append(extra)
    out["PATH"] = os.pathsep.join(parts)
    if not out.get("LC_ALL") and not out.get("LANG"):
        out["LANG"] = "C.UTF-8"
        out["LC_ALL"] = "C.UTF-8"
    return out


def verify_jdk(java: Path, *, timeout: float = JDK_VERSION_TIMEOUT) -> JdkEvidence:
    """Verify the DERIVED install JDK: run `java -version`.

    Takes the java binary from :func:`resolve_install_jdk` (never
    ambient). Records the derivation, the binary pin, and the raw
    version bytes. Keeps sanitize_env() hygiene for the probe child.
    """
    _scripts_on_path()
    import procgroup  # noqa: E402
    from agent_env import sanitize_env  # noqa: E402
    ev = JdkEvidence(java_argv0=str(java), java_resolved=str(java),
                     jdk_home=str(java.parent.parent),
                     java_sha256=_sha256(java))
    try:
        r = procgroup.run([str(java), "-version"], cwd="/tmp", timeout=timeout,
                          env=child_env_parity(sanitize_env()), text=False,
                          input=b"")
    except Exception as e:  # derivation above is still recorded evidence
        ev.note = f"java -version probe failed: {type(e).__name__}: {e}"
        return ev
    out, out_tr = _cap_bytes(_to_bytes(r.stdout))
    err, err_tr = _cap_bytes(_to_bytes(r.stderr))
    ev.version_returncode = r.returncode
    ev.version_stdout, ev.version_stderr = out, err
    ev.version_truncated = out_tr or err_tr
    combined = (out + err).lower()
    ev.verified = r.returncode == 0 and b"version" in combined
    ev.note = ("install JDK accepted (rc=0, version token present)"
               if ev.verified else f"install JDK not accepted (rc={r.returncode})")
    return ev


def compile_native(case: Case, hs: Path, work: Path, ghc: Path,
                   ) -> tuple[Path, StageEvidence]:
    """Build the oracle binary. No per-test flags (single normal way).

    Raises CompileFailed carrying the stage evidence (including timeout
    and transport-cap partials); evidence is never dropped.
    """
    _scripts_on_path()
    import procgroup  # noqa: E402
    from agent_env import sanitize_env  # noqa: E402
    out = work / "native-out"
    out.mkdir(parents=True, exist_ok=True)
    binary = work / "prog"
    argv = [str(ghc), *NATIVE_COMMON_FLAGS, "-outputdir", "out",
            "-o", str(binary), hs.name]
    env = child_env_parity(sanitize_env())
    env["TMPDIR"] = str(work)
    keys = sorted(env)
    source_sha = _sha256(hs)
    try:
        # Empty stdin (EOF pipe), never the coordinator's stdin: the
        # pinned cases are stdin-free (see child_env_parity note).
        r = procgroup.run(argv, cwd=work, timeout=COMPILE_TIMEOUT, env=env,
                          text=False, input=b"")
    except subprocess.TimeoutExpired as e:
        ev = _build_stage(argv=argv, cwd=work, env_keys=keys, stdin_sha256=None,
                          returncode=None, ended="timeout",
                          stdout=getattr(e, "output", None),
                          stderr=getattr(e, "stderr", None),
                          source_sha256=source_sha)
        raise CompileFailed(f"{case.name} native: build timed out", ev) from e
    except procgroup.CaptureTruncatedError as e:
        ev = _build_stage(argv=argv, cwd=work, env_keys=keys, stdin_sha256=None,
                          returncode=None, ended="output cap",
                          stdout=None, stderr=None, source_sha256=source_sha)
        raise CompileFailed(f"{case.name} native: build output refused: {e}", ev) from e
    ev = _build_stage(argv=argv, cwd=work, env_keys=keys, stdin_sha256=None,
                      returncode=r.returncode, ended=None,
                      stdout=r.stdout, stderr=r.stderr, source_sha256=source_sha)
    if r.returncode != 0:
        raise CompileFailed(f"{case.name} native: build rc={r.returncode}", ev)
    return binary, ev


def compile_installed(case: Case, hs: Path, work: Path, demo_cmd: Path,
                      ) -> tuple[Path, StageEvidence]:
    """Compile FRESH .hs via the INSTALLED compiler with -O0 explicit.

    Raises CompileFailed carrying the stage evidence; evidence is never
    dropped.
    """
    _scripts_on_path()
    import procgroup  # noqa: E402
    from agent_env import sanitize_env  # noqa: E402
    jar = work / f"{case.name}.jar"
    argv = [str(demo_cmd), INSTALLED_OPT, "-o", str(jar), hs.name]
    env = child_env_parity(sanitize_env())
    env["TMPDIR"] = str(work)
    env["HOME"] = str(work)
    keys = sorted(env)
    source_sha = _sha256(hs)
    try:
        r = procgroup.run(argv, cwd=work, timeout=COMPILE_TIMEOUT, env=env,
                          text=False, input=b"")
    except subprocess.TimeoutExpired as e:
        ev = _build_stage(argv=argv, cwd=work, env_keys=keys, stdin_sha256=None,
                          returncode=None, ended="timeout",
                          stdout=getattr(e, "output", None),
                          stderr=getattr(e, "stderr", None),
                          source_sha256=source_sha)
        raise CompileFailed(f"{case.name} installed: build timed out", ev) from e
    except procgroup.CaptureTruncatedError as e:
        ev = _build_stage(argv=argv, cwd=work, env_keys=keys, stdin_sha256=None,
                          returncode=None, ended="output cap",
                          stdout=None, stderr=None, source_sha256=source_sha)
        raise CompileFailed(f"{case.name} installed: build output refused: {e}", ev) from e
    ev = _build_stage(argv=argv, cwd=work, env_keys=keys, stdin_sha256=None,
                      returncode=r.returncode, ended=None,
                      stdout=r.stdout, stderr=r.stderr,
                      artifact_sha256=_sha256(jar) if jar.is_file() else None,
                      source_sha256=source_sha)
    if r.returncode != 0 or not jar.is_file():
        present = "present" if jar.is_file() else "missing"
        raise CompileFailed(f"{case.name} installed: build rc={r.returncode} jar={present}", ev)
    return jar, ev


def run_copied_jar(case: Case, jar: Path, run_dir: Path, java_argv0: str,
                    ) -> tuple[bytes, bytes, StageEvidence]:
    """Copy ONLY the jar elsewhere; run plain copied `java -jar` sandboxed.

    Owned HOME is pinned via env_extra (the pinned JDK crashes with HOME
    unset); the home dir rides the readable set so its reads are covered.
    """
    _scripts_on_path()
    import shutil as _shutil
    import jvm_sandbox  # noqa: E402
    copied = run_dir / f"{case.name}-copy.jar"
    _shutil.copyfile(jar, copied)
    home = run_dir / "home"
    home.mkdir(parents=True, exist_ok=True)
    argv = [java_argv0, "-jar", str(copied)]
    jdk: Path | None = None
    jp = Path(java_argv0)
    if jp.is_absolute():
        cand = jp.resolve().parent.parent
        jdk = cand if cand.is_dir() else None
    rec = jvm_sandbox.launch(argv, readable=[copied, home], timeout=RUN_TIMEOUT,
                             cpu_seconds=CPU_FACTOR * int(RUN_TIMEOUT),
                             jdk=jdk, env_extra={"HOME": str(home)})
    out = rec.stdout if isinstance(rec.stdout, bytes) else rec.stdout.encode()
    err = rec.stderr if isinstance(rec.stderr, bytes) else rec.stderr.encode()
    ev = _build_stage(argv=argv, cwd="(jvm_sandbox work dir, sandbox-owned)",
                      env_keys=_sandbox_child_env_keys() + ["HOME"],
                      stdin_sha256=EMPTY_SHA256, returncode=rec.status,
                      ended=rec.ended, stdout=out, stderr=err,
                      artifact_sha256=_sha256(copied),
                      fatal=rec.fatal_error_report)
    return out, err, ev


def run_native_binary(case: Case, binary: Path, home_base: Path,
                      ) -> tuple[bytes, bytes, StageEvidence]:
    """Run the oracle binary under the sandbox (mirrors run_conformance).

    Owned HOME is pinned via env_extra like the JVM leg.
    """
    _scripts_on_path()
    import jvm_sandbox  # noqa: E402
    home = home_base / "native-home"
    home.mkdir(parents=True, exist_ok=True)
    rec = jvm_sandbox.launch([str(binary)],
                             readable=[*jvm_sandbox.native_inputs(binary), home],
                             timeout=RUN_TIMEOUT,
                             cpu_seconds=CPU_FACTOR * int(RUN_TIMEOUT),
                             jdk=None, env_extra={"HOME": str(home)})
    out = rec.stdout if isinstance(rec.stdout, bytes) else rec.stdout.encode()
    err = rec.stderr if isinstance(rec.stderr, bytes) else rec.stderr.encode()
    ev = _build_stage(argv=[str(binary)], cwd="(jvm_sandbox work dir, sandbox-owned)",
                      env_keys=_sandbox_child_env_keys() + ["HOME"],
                      stdin_sha256=EMPTY_SHA256, returncode=rec.status,
                      ended=rec.ended, stdout=out, stderr=err,
                      fatal=rec.fatal_error_report)
    return out, err, ev


def _fresh_hs(case: Case, work: Path) -> Path:
    """Stage a FRESH copy of the case source (hash-verified, never edited)."""
    verify_case_hashes((case,))
    src = case_dir(case) / f"{case.name}.hs"
    dst = work / f"{case.name}.hs"
    shutil.copyfile(src, dst)
    return dst


def _leg_accepts(case: Case, out: bytes, err: bytes, rc: int | None,
                 ended: str | None = None, fatal: str | None = None,
                 ) -> tuple[bool, str]:
    """Byte-level acceptance of one leg: actual bytes vs the upstream
    golden, stderr empty, exit 0, clean end, no fatal report. Never
    length/count equality. A leg that did not end cleanly (timeout/cap)
    or that carries a fatal runtime report is rejected even when its
    bytes happen to match: PASS requires Record.ended is None and no
    fatal report."""
    if ended is not None:
        return False, f"run did not end cleanly: {ended}"
    if fatal:
        return False, "fatal runtime report present"
    if rc != 0:
        return False, f"exit {rc} != 0"
    if err != b"":
        return False, f"stderr not empty ({len(err)} bytes)"
    if out != case.expected:
        return False, (f"bytes differ from upstream golden "
                       f"({len(out)} vs {len(case.expected)} bytes)")
    return True, ("bytes identical to upstream golden; stderr empty; "
                  "exit 0; clean end; no fatal report")


def compare_case_legs(case: Case, native_out: bytes, jvm_out: bytes,
                      native_err: bytes, jvm_err: bytes,
                      native_rc: int | None, jvm_rc: int | None,
                      native_ended: str | None = None,
                      jvm_ended: str | None = None,
                      native_fatal: str | None = None,
                      jvm_fatal: str | None = None,
                      ) -> tuple[bool, str]:
    """Byte-level native/JVM comparison on ACTUAL recorded bytes.

    Each leg must match the upstream exact golden with empty stderr,
    exit 0, clean end, and no fatal report, and the legs must match
    each other byte-for-byte. No summary-level equality is used
    anywhere.
    """
    ok, why = _leg_accepts(case, native_out, native_err, native_rc,
                           native_ended, native_fatal)
    if not ok:
        return False, f"native leg rejected: {why}"
    ok, why = _leg_accepts(case, jvm_out, jvm_err, jvm_rc,
                           jvm_ended, jvm_fatal)
    if not ok:
        return False, f"jvm leg rejected: {why}"
    if native_out != jvm_out:
        return False, "legs differ from each other"
    return True, ("both legs byte-identical to each other and the upstream "
                  "golden; stderr empty; exit 0; clean ends; no fatal reports")


def legs_agree(case: Case, native_rep: CaseReport, jvm_rep: CaseReport,
               ) -> tuple[bool, str]:
    """Apply :func:`compare_case_legs` to the ACTUAL recorded stage bytes
    of two leg reports (never summary counters)."""
    empty = StageEvidence()
    nrun = native_rep.stages.get("run", empty)
    jrun = jvm_rep.stages.get("copied-run", empty)
    return compare_case_legs(case, nrun.stdout, jrun.stdout,
                             nrun.stderr, jrun.stderr,
                             nrun.returncode, jrun.returncode,
                             nrun.ended, jrun.ended,
                             nrun.fatal, jrun.fatal)


def _note_gone(note: str, gone: bool) -> str:
    tag = f"[owned-scratch-gone={gone}]"
    return f"{note} {tag}" if note else tag


def retain_artifact(resultdir: Path, case: Case, leg: str, path: Path) -> str | None:
    """Copy a produced artifact (native binary, jar) into the caller-owned
    resultdir BEFORE its scratch is deleted. Returns the sha or None when
    the artifact is absent (failed compile)."""
    if not path.is_file():
        return None
    dest = resultdir / f"{case.name}-{_safe_stem(leg)}-artifact"
    dest.write_bytes(path.read_bytes())
    return _sha256(dest)


def _persist_case_inputs(resultdir: Path, case: Case) -> None:
    """Retain case inputs BEFORE any scratch is deleted (once per case).

    Writes the staged source bytes, the upstream oracle bytes, the
    license reference lines, and an inputs.json binding record. Guarded
    by a marker so repeated legs persist once.
    """
    resultdir.mkdir(parents=True, exist_ok=True)
    marker = resultdir / f"{case.name}.inputs-done"
    if marker.is_file():
        return
    src = case_dir(case) / f"{case.name}.hs"
    oracle = case_dir(case) / f"{case.name}.stdout"
    (resultdir / f"{case.name}.hs").write_bytes(src.read_bytes())
    (resultdir / f"{case.name}.stdout").write_bytes(oracle.read_bytes())
    lic_lines = UPSTREAM_LICENSE.read_text(encoding="utf-8").splitlines()
    (resultdir / f"{case.name}.LICENSE").write_text(
        "\n".join(lic_lines[UPSTREAM_LICENSE_LINES[0] - 1:UPSTREAM_LICENSE_LINES[1]])
        + "\n", encoding="utf-8")
    (resultdir / f"{case.name}.inputs.json").write_text(json.dumps({
        "case": case.name, "subdir": case.subdir,
        "testsuite_rev": TESTSUITE_REV,
        "hs_sha256": case.hs_sha256, "stdout_sha256": case.stdout_sha256,
        "expected_len": len(case.expected),
        "license": f"{UPSTREAM_LICENSE}:"
                   f"{UPSTREAM_LICENSE_LINES[0]}-{UPSTREAM_LICENSE_LINES[1]}",
    }, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    marker.write_text("inputs retained\n", encoding="utf-8")


def run_case(case: Case, *, demo_cmd: Path | None, native_ghc: Path | None,
             legs: tuple[str, ...] = ("native", "installed"),
             resultdir: Path | None = None) -> list[CaseReport]:
    """Run one case across legs (single normal way per leg).

    ``resultdir`` is caller-owned: every stage's evidence files plus the
    JDK verification are persisted there and NEVER deleted here. Owned
    scratch trees are removed and the removal is verified into
    ``cleanup_owned`` (True only when actually gone, False otherwise).
    """
    reports: list[CaseReport] = []
    rdir = Path(resultdir) if resultdir is not None else None
    if "native" in legs:
        leg = NATIVE_WAY
        if native_ghc is None:
            reports.append(CaseReport(case.name, leg, "red-unverified",
                                      note="native GHC selector absent; leased run owed"))
        else:
            work = Path(tempfile.mkdtemp(prefix=f"exec-{case.name}-{leg}-"))
            before = len(reports)
            cev: StageEvidence | None = None
            extras: dict[str, dict[str, object]] = {
                "compile": {"native_ghc": str(native_ghc),
                            "native_ghc_sha256": NATIVE_GHC_SHA256}}
            try:
                hs = _fresh_hs(case, work)
                binary, cev = compile_native(case, hs, work, native_ghc)
                try:
                    out, err, rev = run_native_binary(case, binary, work)
                except (OSError, ValueError) as e:
                    rev = _build_stage(
                        argv=[f"run {binary.name}"], cwd=str(work),
                        env_keys=[], stdin_sha256=EMPTY_SHA256,
                        returncode=None, ended=type(e).__name__,
                        stdout=b"", stderr=str(e).encode())
                    reports.append(CaseReport(
                        case.name, leg, "unsupported",
                        stages={"compile": cev, "run": rev},
                        stage_extra=extras,
                        note=f"run refused (concrete adjudication): "
                             f"{type(e).__name__}: {e}"))
                else:
                    ok, why = _leg_accepts(case, out, err, rev.returncode,
                                           rev.ended, rev.fatal)
                    reports.append(CaseReport(
                        case.name, leg, "pass" if ok else "runtime-diff-fail",
                        native_bytes=len(out),
                        stages={"compile": cev, "run": rev},
                        stage_extra=extras,
                        note=f"native oracle leg: {why}"))
            except CompileFailed as e:
                reports.append(CaseReport(case.name, leg, "compile-fail",
                                          stages={"compile": e.evidence},
                                          stage_extra=extras,
                                          note=str(e)))
            except (RuntimeError, ValueError) as e:
                stages = {"compile": cev} if cev is not None else {}
                reports.append(CaseReport(case.name, leg, "compile-fail",
                                          stages=stages,
                                          stage_extra=extras,
                                          note=f"{type(e).__name__}: {e}"))
            except Exception as e:  # post-compile surprise: adjudicate, keep evidence
                stages = {"compile": cev} if cev is not None else {}
                reports.append(CaseReport(case.name, leg, "unsupported",
                                          stages=stages,
                                          stage_extra=extras,
                                          note="concrete adjudication: "
                                               f"{type(e).__name__}: {e}"))
            finally:
                if rdir is not None:
                    _persist_case_inputs(rdir, case)
                    for r in reports[before:]:
                        for stage_name, sev in r.stages.items():
                            _persist_stage(rdir, r.name, r.leg, stage_name, sev,
                                           extra=r.stage_extra.get(stage_name))
                    retain_artifact(rdir, case, leg, work / "prog")
                shutil.rmtree(work, ignore_errors=True)
                gone = not work.exists()
                for r in reports[before:]:
                    r.cleanup_owned = gone
                    r.note = _note_gone(r.note, gone)
    if "installed" in legs:
        leg = INSTALLED_LEG
        if demo_cmd is None:
            reports.append(CaseReport(case.name, leg, "red-unverified",
                                      note=f"{EXEC_INSTALL_HOME_ENV} absent; leased run owed"))
        else:
            # JDK setup FIRST: derivation failure or an unverified JDK is
            # a setup refusal (unsupported, concrete), never a
            # compile-fail. The JVM leg cannot qualify without it.
            java_path: Path | None = None
            jdk_ev0: JdkEvidence | None = None
            setup_error: str | None = None
            try:
                java_path, _, _ = resolve_install_jdk(demo_cmd)
                jdk_ev0 = verify_jdk(java_path)
                if not jdk_ev0.verified:
                    setup_error = f"install JDK not verified: {jdk_ev0.note}"
            except ValueError as e:
                setup_error = str(e)
            if setup_error is not None or java_path is None:
                reports.append(CaseReport(
                    case.name, leg, "unsupported", jdk=jdk_ev0,
                    note=f"JDK setup refused (concrete adjudication): {setup_error}"))
                if rdir is not None:
                    _persist_case_inputs(rdir, case)
                    for r in reports[-1:]:
                        if r.jdk is not None:
                            _persist_jdk(rdir, r.name, r.leg, r.jdk)
                return reports
            assert jdk_ev0 is not None
            extras: dict[str, dict[str, object]] = {
                "compile": {"install_cmd": str(demo_cmd),
                            "jdk_home": jdk_ev0.jdk_home,
                            "java_sha256": jdk_ev0.java_sha256,
                            "jdk_verified": jdk_ev0.verified}}
            work = Path(tempfile.mkdtemp(prefix=f"exec-{case.name}-jvm-"))
            before = len(reports)
            cev = None
            jdk_ev: JdkEvidence | None = jdk_ev0
            run_gone: bool | None = None
            try:
                hs = _fresh_hs(case, work)
                jar, cev = compile_installed(case, hs, work, demo_cmd)
                jar_sha = cev.artifact_sha256
                run_dir = Path(tempfile.mkdtemp(prefix=f"exec-{case.name}-rundir-"))
                try:
                    try:
                        out, err, rev = run_copied_jar(case, jar, run_dir,
                                                       str(java_path))
                    except (OSError, ValueError) as e:
                        rev = _build_stage(
                            argv=[f"run {jar.name}"], cwd=str(run_dir),
                            env_keys=[], stdin_sha256=EMPTY_SHA256,
                            returncode=None, ended=type(e).__name__,
                            stdout=b"", stderr=str(e).encode(),
                            artifact_sha256=jar_sha)
                        reports.append(CaseReport(
                            case.name, leg, "unsupported",
                            jar_sha256=jar_sha,
                            stages={"compile": cev, "copied-run": rev},
                            stage_extra=extras,
                            jdk=jdk_ev,
                            note="copied run refused (concrete adjudication): "
                                 f"{type(e).__name__}: {e}"))
                    else:
                        ok, why = _leg_accepts(case, out, err, rev.returncode,
                                               rev.ended, rev.fatal)
                        reports.append(CaseReport(
                            case.name, leg, "pass" if ok else "runtime-diff-fail",
                            jar_sha256=jar_sha, copied_run_bytes=len(out),
                            stages={"compile": cev, "copied-run": rev},
                            stage_extra=extras,
                            jdk=jdk_ev,
                            note=f"executable-JAR acceptance path: {why}"))
                finally:
                    shutil.rmtree(run_dir, ignore_errors=True)
                    run_gone = not run_dir.exists()
            except CompileFailed as e:
                reports.append(CaseReport(case.name, leg, "compile-fail",
                                          stages={"compile": e.evidence},
                                          stage_extra=extras,
                                          jdk=jdk_ev, note=str(e)))
            except (RuntimeError, ValueError) as e:
                stages = {"compile": cev} if cev is not None else {}
                reports.append(CaseReport(case.name, leg, "compile-fail",
                                          stages=stages, jdk=jdk_ev,
                                          stage_extra=extras,
                                          note=f"{type(e).__name__}: {e}"))
            except Exception as e:  # post-compile surprise: adjudicate, keep evidence
                stages = {"compile": cev} if cev is not None else {}
                reports.append(CaseReport(case.name, leg, "unsupported",
                                          stages=stages, jdk=jdk_ev,
                                          stage_extra=extras,
                                          note="concrete adjudication: "
                                               f"{type(e).__name__}: {e}"))
            finally:
                if rdir is not None:
                    _persist_case_inputs(rdir, case)
                    for r in reports[before:]:
                        for stage_name, sev in r.stages.items():
                            _persist_stage(rdir, r.name, r.leg, stage_name, sev,
                                           extra=r.stage_extra.get(stage_name))
                        if r.jdk is not None:
                            _persist_jdk(rdir, r.name, r.leg, r.jdk)
                    retain_artifact(rdir, case, leg, work / f"{case.name}.jar")
                shutil.rmtree(work, ignore_errors=True)
                gone = (not work.exists()) and (run_gone if run_gone is not None else True)
                for r in reports[before:]:
                    r.cleanup_owned = gone
                    r.note = _note_gone(r.note, gone)
    return reports


#: Per-case outcome priority (worst wins): a failed leg beats an
#: unadjudicated one; red-unverified beats pass only by presence.
_CASE_OUTCOME_RANK = {
    "compile-fail": 4,
    "runtime-diff-fail": 3,
    "unsupported": 2,
    "red-unverified": 1,
    "pass": 0,
}


def _aggregate_case(reports: list[CaseReport]) -> str:
    """Worst leg wins, but pass needs BOTH legs.

    A single passing leg never qualifies a case: pass requires the
    native and the installed reports present and passing. Anything less
    is red-unverified (incomplete), never pass.
    """
    if not reports:
        return "not-run"
    worst = max((r.status for r in reports),
                key=lambda s: _CASE_OUTCOME_RANK.get(s, -1))
    if worst == "pass":
        legs = {r.leg for r in reports}
        if NATIVE_WAY not in legs or INSTALLED_LEG not in legs:
            return "red-unverified"
    return worst


def _execution_label(case_outcomes: dict[str, str],
                     pinned_unrun: int) -> str:
    """Derive the summary execution label from actual per-case outcomes.

    Every per-case outcome stays distinct with first-class denominators:
    ``pass`` needs both legs (see :func:`_aggregate_case`);
    ``compile-fail``/``runtime-diff-fail`` fail the batch (FAIL);
    concretely adjudicated ``unsupported`` alone is UNSUPPORTED (never
    confused with unselected ``not-run``); anything else -- partial
    pass, ``red-unverified``-only, or all ``not-run`` -- stays
    RED-UNVERIFIED with the leased-run lineage note.
    """
    total = len(case_outcomes)
    counts = {
        "pass": 0,
        "compile-fail": 0,
        "runtime-diff-fail": 0,
        "unsupported": 0,
        "red-unverified": 0,
        "not-run": 0,
    }
    for outcome in case_outcomes.values():
        if outcome in counts:
            counts[outcome] += 1
    passed = counts["pass"]
    detail = (f"{passed}/{total} cases pass; "
              f"compile-fail={counts['compile-fail']} "
              f"runtime-diff-fail={counts['runtime-diff-fail']} "
              f"unsupported={counts['unsupported']} "
              f"red-unverified={counts['red-unverified']} "
              f"not-run={counts['not-run']} "
              f"pinned-unrun={pinned_unrun}")
    if total > 0 and passed == total:
        return f"PASS ({detail})"
    if counts["compile-fail"] > 0 or counts["runtime-diff-fail"] > 0:
        return f"FAIL ({detail})"
    if counts["unsupported"] > 0:
        return f"UNSUPPORTED ({detail})"
    return (f"RED-UNVERIFIED ({detail}; "
            "leased native+JVM runs integrator-owned)")


def summarize(inv: Inventory, reports: list[CaseReport],
              cases: tuple[Case, ...] = CASES) -> dict[str, object]:
    """First-class denominators, honest counts.

    ``cases`` is the active batch from :func:`resolve_cases` (default:
    exactly the original 4, so default output is unchanged).
    ``case-outcomes`` holds one per-case outcome per ACTIVE case, kept
    distinct from leg counts. ``unsupported`` counts ONLY concretely
    adjudicated legs, never non-canonical declarations. ``not-run`` is
    every declaration outside the active batch, never overlapping
    ``unsupported``. ``pinned-unrun``/``unrun-outcomes`` name the
    pinned opt-in cases NOT in the active batch: under the default batch
    that is all 35 (a subset of not-run, kept inside that count); under
    a four-case opt-in batch it is the other 31, 33 for a two-case batch,
    or 34 for the stdio singleton
    (the active batch is recorded
    under ``case-outcomes`` instead). ``unrun`` never becomes
    ``pass`` without a leased native+JAR qualification. ``execution``
    is derived from the active per-case outcomes via
    :func:`_execution_label` (PASS only at N/N cases pass; FAIL on any
    compile-fail/runtime-diff-fail; UNSUPPORTED on adjudicated
    unsupported alone; else RED-UNVERIFIED), with every other counter
    unchanged.
    """
    active = {case.name for case in cases}
    case_outcomes = {
        case.name: _aggregate_case([r for r in reports if r.name == case.name])
        for case in cases
    }
    unrun_outcomes = {case.name: "unrun"
                      for case in (PROVISIONAL_CASES + NORMAL2_CASES + NORMAL3_CASES
                                   + NORMAL4_CASES + NORMAL5_CASES + NORMAL6_CASES
                                   + PRIMOPS8_CASES + PRIMOPS8_ARITH_CASES + NORMAL7_CASES + NORMAL8_CASES
                                   + NORMAL9_CASES + NORMAL10_CASES + STDIO_CASES)
                      if case.name not in active}
    summary: dict[str, object] = {
        "scanned-all.T": inv.total,
        "selected-bounded": len(cases),
        "case-outcomes": case_outcomes,
        "pinned-unrun": len(unrun_outcomes),
        "unrun-outcomes": unrun_outcomes,
        # Case denominators (active selected cases; pass needs both legs).
        "cases_total": len(cases),
        "cases_pass": sum(1 for v in case_outcomes.values() if v == "pass"),
        # Leg counters below are LEG counts, kept separate from cases.
        "attempted": 0,
        "pass": 0,
        "compile-fail": 0,
        "runtime-diff-fail": 0,
        "unsupported": 0,
        "red-unverified": 0,
        "not-run": inv.total - len(cases),
        "execution": _execution_label(case_outcomes, len(unrun_outcomes)),
    }
    for r in reports:
        if r.status in ("pass", "compile-fail", "runtime-diff-fail"):
            summary["attempted"] = int(summary["attempted"]) + 1
            summary[r.status] = int(summary[r.status]) + 1
        elif r.status in ("unsupported", "red-unverified"):
            summary[r.status] = int(summary[r.status]) + 1
    return summary
