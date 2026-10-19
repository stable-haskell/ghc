#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every NORMATIVE document is frozen, and the spec's arrangement with it.

AC10 round 14 found two HIGHs that are one class seen twice.

**The freeze pinned strings, not the partition.** Rules 12 and 13 froze the
words inside each rule and then the words outside every rule, so text can no
longer be added or removed. But which bytes land in which frozen string is
decided by where the `^## ` section headings sit, and nothing pinned those.
Measured: relocating section 6 to just before R5.1 leaves ALL 25 digests
byte-identical while putting v1's one error condition -- R5.1, R5.1a, R5.2 --
underneath the heading "Known unspecified - reserved feature names" and the
sentence "Per ADR 0009 these are NOT v1 rules". A reader implementing from that
document concludes refusing `unpackClosure#` is optional. `validate.py` refuses
it regardless.

**And the freeze was built for one file.** `docs/policy/JSTG-VERSION-POLICY.md`
opens "Normative for Goal 0003", is this goal's own compatibility-policy
deliverable, and is what AC8 is measured against. It restated R2.4, R2.5 and
R2.6 and was frozen by nothing: three inversions contradicting `features.check`
survived the whole gate. ADR 0009 and GOAL-0003-FREEZE.md were equally open --
the latter defines the vacuous-pass bar every review round leans on.

Four rounds repaired this class at the instance reported and left it open at a
new dimension. So this freezes the SET, derived once and pinned together,
rather than the file that happened to be attacked.
"""
from __future__ import annotations

import hashlib
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

#: AC10 round 15, HIGH 2. The set was four documents because four had been
#: attacked. `goals/0003-…md` carries the ACCEPTANCE CRITERIA this review is
#: measured against, and was frozen by nothing: weakening AC10's own wording
#: from "no unresolved critical/high" to "no unresolved critical" survived the
#: whole gate. GOAL-0003-FREEZE.md, which IS frozen, quotes the rule that these
#: criteria must not move -- so the document forbidding the edit was pinned and
#: the document it protects was not.
#: AC10 round 16, HIGH 3. The set was an ALLOWLIST, and it grew by one
#: document per attack: 1 -> 4 -> 5. Round 16 took the sixth. Three
#: inversions survived the whole gate:
#:
#:   * `JSTG-V1-DESIGN.md`  -- "a binary encoding must represent the same
#:     abstract JSTG model and preserve canonical hashing" rewritten to "IS
#:     PART OF v1 ... need not preserve canonical hashing". A normative design
#:     document asserting the exact opposite of R1.6.
#:   * `adr/0001-post-unarise-jstg-seam.md` -- the ADR creating the seam v1
#:     exists to normalise, whose Decision paragraph R3.5 and AC6 implement;
#:     "normalized, deterministic, versioned" and "may not import GHC internal
#:     modules" rewritten to "goals rather than requirements" and "may import".
#:   * `GOAL-0003-INTERFACE-MAP.md` -- a fixture's "read-only" flipped to
#:     "WRITABLE".
#:
#: Round 15's repair for the same class had been to add `docs/architecture/`
#: to `agent_leases.PROTECTED_PREFIXES`. That is a LEASE-ALLOCATION list: it
#: governs which paths an agent may be granted write access to, and no gate
#: target reads it to compare a document against anything. The repair
#: addressed a different threat from the one the mutation demonstrated.
#:
#: So the set is DERIVED, not listed. An allowlist can only promise that the
#: documents on it cannot be swapped out; it says nothing about the next one.
#: A new normative document is now frozen the day it lands, or the gate goes
#: red -- fail-closed, in the direction that costs a conscious line.
NORMATIVE_ROOTS = ("docs/spec/", "docs/policy/", "docs/adr/", "docs/architecture/")
NORMATIVE_FILES = (
    "docs/testing/GOAL-0003-FREEZE.md",
    # A tree-wide review found 0004's freeze and criteria outside this set:
    # weakening AC10 ("critical/high" -> "critical") and §5 ("Two consecutive
    # rounds" -> "One round") left this test rc=0, 4 tests OK. MANIFEST
    # catches out-of-band edits, but it is regenerated wholesale by
    # `make hashes`, so it is not the conscious line this table exists to be.
    "docs/testing/GOAL-0004-FREEZE.md",
    "goals/0004-jvm-bytecode-backend-kernel.md",
    # 2026-09-14: Goal 0005's freeze and the goal itself, added with the freeze
    # before activation (GOAL-0005-FREEZE.md section 13), following 0004.
    "docs/testing/GOAL-0005-FREEZE.md",
    "goals/0005-strict-end-to-end-subset.md",
    # 2026-09-18: Goal 0006's freeze and the goal itself, added with the freeze
    # before activation (GOAL-0006-FREEZE.md section 11), following 0005.
    "docs/testing/GOAL-0006-FREEZE.md",
    "goals/0006-lazy-closures-paps-blackholes-cafs.md",
    # 2026-09-19: Goal 0007's freeze and the goal itself, added with the freeze
    # before activation (GOAL-0007-FREEZE.md section 7).
    "docs/testing/GOAL-0007-FREEZE.md",
    "goals/0007-explicit-stack-and-synchronous-exceptions.md",
    # 2026-09-19: Goal 0008's freeze and the goal itself, added with the freeze
    # before activation (GOAL-0008-FREEZE.md section 7).
    "docs/testing/GOAL-0008-FREEZE.md",
    "goals/0008-asynchronous-exceptions-and-stack-observability.md",
    # 2026-09-20: Goal 0009's freeze and the goal itself, added with the freeze
    # before activation (GOAL-0009-FREEZE.md section 6).
    "docs/testing/GOAL-0009-FREEZE.md",
    "goals/0009-scheduler-capabilities-mvars-throwto.md",
    # 2026-09-20: Goal 0010's freeze and the goal itself, added with the freeze
    # before activation (GOAL-0010-FREEZE.md section 6).
    "docs/testing/GOAL-0010-FREEZE.md",
    "goals/0010-stm-sparks-timers-nio-bound-threads.md",
    # 2026-09-20: Goal 0011 freeze and the goal itself, before activation.
    "docs/testing/GOAL-0011-FREEZE.md",
    "goals/0011-primitive-memory-arrays-atomics-addresses.md",
    # 2026-09-22: Goals 0023/0024 freeze and goal files at wave-plan activation (W0.1).
    "docs/testing/GOAL-0023-FREEZE.md",
    "goals/0023-unify-rts-wait-wake-ownership.md",
    "docs/testing/GOAL-0024-FREEZE.md",
    "goals/0024-primop-abi-block-resume-and-families.md",
    # 2026-09-29: Goal 0025 (EV-4: XUNIT linking), pinned the day it lands.
    "goals/0025-xunit-cross-unit-linking.md",
    # 2026-09-29: Goal 0026 (OD-B: rest of XUNIT, draft), pinned the day it lands.
    "goals/0026-xunit-build-abi-roots-prim-routing.md",
)
NORMATIVE_GLOB = "goals/0003-"


def _derived_normative_paths() -> frozenset:
    """Every tracked Markdown document under the normative roots.

    Tracked, not globbed: an untracked scratch file in `docs/` must not be
    able to turn the gate red, and a normative document that is not committed
    is not normative yet.
    """
    out = subprocess.run(
        ["git", "ls-files", "-z"], cwd=str(ROOT),
        capture_output=True, text=True, check=True).stdout
    paths = [q for q in out.split("\0") if q]
    if len(paths) < 100:
        raise AssertionError(
            "git ls-files returned %d paths; the derivation is not seeing the "
            "tree, and an empty derivation would make this freeze vacuous"
            % len(paths))
    return frozenset(
        q for q in paths if q.endswith(".md") and (
            q.startswith(NORMATIVE_ROOTS)
            or q in NORMATIVE_FILES
            or q.startswith(NORMATIVE_GLOB)))


NORMATIVE_DOCS = {
    # Invalidating revision 1, 2026-09-10: §5 clause 1 and its escape sentence
    # scoped to commits changing tracked source under backend/ or patches/.
    # Operator-authorised; the revision states what was learned and shows it
    # changes no verdict (0 source commits since 8b591a81). Was 37d9578e210f600f.
    "docs/testing/GOAL-0004-FREEZE.md": "161deb648ab6762c",
    # 2026-09-10: goal COMPLETE. Only "Status: active"->"complete" and the
    # completion record changed; the ten acceptance criteria are BYTE-IDENTICAL
    # to the frozen text (checked against b7b29777). Filling the completion
    # record is the goal's own procedure, not a retroactive change of the bar.
    "goals/0004-jvm-bytecode-backend-kernel.md": "08dabe63f2bbe425",
    "docs/adr/0001-post-unarise-jstg-seam.md": "3288311b01297ba1",
    "docs/adr/0002-explicit-semantic-stack.md": "5322f5e501496601",
    "docs/adr/0003-host-objects-with-semantic-reachability.md": "b10713a96512b946",
    "docs/adr/0004-runtime-owned-scheduler.md": "8a864463cdf2a16d",
    "docs/adr/0005-native-ffi-profile-through-standard-ffm.md": "0d5dd35725117f56",
    "docs/adr/0006-versioned-compatibility-profiles.md": "e6bf3030d91b0930",
    "docs/adr/0007-stable-haskell-ghc-9.14-origin.md": "5b900109824c3946",
    "docs/adr/0008-clojure-stm-prior-art.md": "a62fbf2f99c7594c",
    "docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md": "978787aef8fb6c75",
    # 2026-09-14: three ADRs for Goal 0022, pinned the day they landed
    # (b4793f6a, proposed at 6ee98452/7f5e350f/f4fde28a). Re-pinned on the
    # operator's acceptance: only each Status line changed, from "proposed"
    # to "accepted (2026-09-14, by the operator)". No decision text moved.
    "docs/adr/0010-jstg-v2-from-oracle-stg-hook.md": "eb20d702786f3c9a",
    "docs/adr/0011-java-jstg-to-classfile-compiler.md": "8a51d847308f20d4",
    "docs/adr/0012-dispatcher-execution-abi.md": "c898a546cd7159e8",
    # 2026-09-18: Goal 0006 INV-RTS-004 ADR, pinned the day it lands as proposed
    # (operator acceptance flips Status and freezes litmus seeds/N, then re-pins).
    # Was 7b53aa2087a164ba (proposed).
    # 2026-10-01: ADR 0019 event (F-B/R-9/D-5, operator-authorised): one-line
    # pointer to the ADR 0019 §5 Weak-LIVE row + blank line. Nothing else moved.
    # Recomputed, never copied. Was 255ecb1cf8060716.
    "docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md": "0abc3abad391640d",
    # 2026-09-22: ADR 0014 parallel module work (operator D9), accepted at W0.1.
    # W0.1 correcting commit: parallel_with + interface_freeze_ref prose. Was d9d0e77e843c99da.
    # 2026-09-23: parallel periodic-review waiver note (operator decision). Was ea06f0a91d9c8faf.
    "docs/adr/0014-parallel-module-work.md": "7f7b73454a19b703",
    # 2026-09-27: ADR 0015 accepted. Versioned foreign-symbol allowlist;
    # an unlisted symbol is a link-time refusal. Allowlist version 1 has
    # no rows. Was unpinned while status was DRAFT.
    # 2026-09-27: version 2. One row: capi unsafe write, JSTG label
    # ghczuwrapperZC0ZCmainZCMainZCwrite (unistd.h). A reader admits that
    # op and refuses every other foreign symbol. Was 7c0f955a5a295091.
    "docs/adr/0015-hello-device-layer.md": "31afcee7f0868adc",
    # 2026-09-28: ADR 0016 accepted (e5bb6921). Amends ADR 0012 §8:
    # link hs-boot cycles per SCC (XS-OD-1/2). Pinned late: the
    # acceptance batch quoted make check before the ADR commit, so
    # master was red from e5bb6921 until this pin. Going forward a
    # batch that adds or changes a normative document re-pins it in
    # the same batch, and make check is quoted after the last commit.
    # 2026-09-29: Erratum 1 (EV-2 XS-OD-3 normative with q9/q12, EV-5
    # ADR 0013 §1 naming, EV-3 CafRegistry decision, EV-6 fill rule).
    # Purely additive section; nothing above it changed. Recomputed,
    # never copied. Was 7d84450bd71c9c58.
    # 2026-09-29: EV-GOVERNANCE-FIX revision (EG-6/EG-7/EG-8/EG-10/EG-12):
    # E1.3 lifetime FACTs, Option 1 test seam, ONLY-while classification,
    # target-defined labels. Still additive above the erratum. Recomputed,
    # never copied. Was 1ddcc6a466b8e68e.
    # 2026-09-29: EG-9 governor §6 header pointer (one line) at
    # integration. Recomputed, never copied. Was f304b2218b0dbe2d.
    "docs/adr/0016-amend-0012-s8-scc-linking.md": "cce6ae8a5df478c3",
    # 2026-09-29: W1.7-R3 thunk-semantics note (verdict
    # coord/verdicts/W1.7-R3-bdef12d9.md; OD-A batch). Accepted-ADR
    # change reviewed by W1.7-R3-189bff0a-REVIEW.md + the verdict's
    # text-delta review. Pinned at integration (R3F-1).
    "docs/adr/0013-note-2026-09-28-w17-r3-thunk-semantics.md": "e19c7fa8b124a7bc",
    # 2026-09-29: ADR 0018 accepted (OD-A batch with the speed-batch
    # tag; verdict VOID-ARG-DELTA-2c64ff97, findings VD-1..VD-5
    # folded). Unpinned while status was Draft. Recomputed, never
    # copied.
    "docs/adr/0018-void-arity-counting.md": "e68086fc25c5026c",
    # 2026-10-01: ADR 0019 accepted (OD-A event; verdicts ADR-0019-aa637a42 +
    # ADR-0019-REV-858ff9b6, R-1..R-10 + D-1..D-7). Goal 0027 reachability
    # contract. Pinned at acceptance with Status flipped. Recomputed, never copied.
    "docs/adr/0019-goal-0027-reachability-contract.md": "e1b76695e2988573",
    # 2026-10-01: ADR 0020 accepted (OF-R3 own ADR-event review; verdict
    # ADR0015-V3-5c5b3b57 + F1..F4 fix). Amends ADR 0015: admits allowlist v3
    # data, stages the Goal-0027-owned performGC rows (v4 join). Recomputed,
    # never copied.
    "docs/adr/0020-amend-0015-v3-admission.md": "a2afeab6536ae07f",
    # 2026-10-12: ADR 0021 accepted (operator BUILD directive, root
    # concurrent ack). Amends ADR 0015: admits allowlist v4 data (3 MD5
    # rows), GC rows stay pending for v5. Recomputed, never copied.
    "docs/adr/0021-amend-0015-v4-md5.md": "d86872b0ba669f9b",
    # 2026-09-29: ADR 0017 (TAGTOENUM-ADR fix tip) pinned the day it lands
    # as a draft (TE-5/R5: the frozen set is derived from docs/adr/, so a
    # new ADR must be pinned at once). Status flips + re-pin at acceptance.
    # TAGTOENUM-CODE TC-5 (L1): D2 parenthetical covers field-less GADT
    # (equality-spec) constructors; recomputed, never copied.
    # Was dab8aa75b0322bcc.
    "docs/adr/0017-tagtoenum-result-tycon.md": "74d9b0f873d63379",
    # 2026-09-23: W1.RO-RTS INTEGRATE (RT-1): out-of-profile row for non-threaded-only
    # native behaviour; differential oracle = GHC threaded RTS. Was ee07156682438690.
    # 2026-09-27: -K is now an allowlisted runtime flag and --check-jvm maps it
    # to --stack-limit. Was 649083e9f8a33cc7.
    # 2026-09-27: target-defined interim. Caught stack overflow and empty
    # retry# deliver rts-placeholder closures. SomeException pattern match
    # diverges (native 7, JVM exit 4). CP-2 is not met. Was 078ace62ac447a5c.
    # 2026-09-30: HELLO-WIDECHAR-RECUT-FIX WHC-3 (verdict
    # coord/verdicts/HELLO-WIDECHAR-RECUT-a9025e2e.md): target-defined
    # static-literal refusal for readWideCharOffAddr# recorded (exit 4 +
    # REFUSED diagnostic; native reads the bytes). Recomputed, never
    # copied. Was 36273a8fe5df09c7.
    "docs/architecture/COMPATIBILITY-CONTRACT.md": "2d4c5f168fd180c2",
    "docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md": "b2261146b2893c39",
    "docs/architecture/GOAL-0003-INTERFACE-MAP.md": "0edffcda18d68937",
    "docs/architecture/GOAL-0004-INTERFACE-MAP.md": "1cea9e12788570a9",
    "docs/architecture/INVARIANTS.md": "544864f638758f1c",
    "docs/architecture/JSTG-V1-DESIGN.md": "fd33f699aceb9979",
    "docs/architecture/REACHABILITY-AND-GC.md": "e40f4a0dbad93929",
    "docs/architecture/RTS-SEMANTICS.md": "fca520f2273a3ac8",
    "docs/architecture/SELECTED-SEMANTICS.md": "d09909c833a49a39",
    "docs/architecture/SPIKE-LANGUAGE-IS-NOT-BACKEND-LANGUAGE.md": "161b75a69b517ef2",
    "docs/architecture/GOAL-0004-NAMING-AND-LINK-MANIFEST.md": "948362c7028bcb34",
    "docs/architecture/GOAL-0004-LAYOUT-DECISIONS.md": "2b3849898c2d7fd6",
    "docs/architecture/GOAL-0004-JVM-IR-AND-BLOCK-ABI.md": "db643e7d5982edc0",
    # 2026-09-14: Goal 0022's interface and path map (reconciliation gate
    # step 5), pinned the day it lands.
    "docs/architecture/GOAL-0022-INTERFACE-MAP.md": "15de3dfe513b68dd",
    # 2026-09-22: W0.7 RTS interface freeze (GOAL-0023), pinned with W0.7-r2
    # tip b0531aca in the same batch step (F7R-6 / F7D). Digest at that tip
    # (foundation _normalise + sha256[:16]): 15ce66a0ddf8befa.
    # 2026-09-24: W1.6 freeze Rev 1 (DO-1 / TT-5 / FR-1..FR-6 revise). Reader
    # impact: throwTo sender BlockedOnMsgThrowTo semantics; LOST-deferred;
    # StubBlocker fixtures; per-row GHC cites. Was 15ce66a0ddf8befa.
    "docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md": "d00a13b0e9ec8c7c",
    # 2026-09-22: W0.8 compiler ABI freeze (GOAL-0024), pinned with W0.8-r3
    # tip e3a33719 in the same batch step (A8R). Digest: 316386546d2dd72d.
    # 2026-09-23: W1.10 integrate (A8-7): SPEC_ABI ghc-jvm-spec-w1.10, 247 rows,
    # saturation rule; tip after X10R3-A 2852d20a. Was 316386546d2dd72d.
    # 2026-09-27: re-pin. ad54d300 already wrote ghc-jvm-spec-w1.4 and 382
    # production rows; the pin was still the W1.17 digest. The text is
    # unchanged by this re-pin. Was 76f3127aa92a949f.
    # 2026-09-30: S3S4-1 Revision R2 (SPEC-S3S4-FIX verdict): inventory
    # rule (§2), stale digest sentence deleted (§7), Revision R2 entry.
    # Recomputed two ways (test _normalise + independent). Was b5537bc19165ea70.
    "docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md": "619e5c3e49588520",
    # 2026-09-14: Goal 0005's interface map, pinned the day it lands.
    "docs/architecture/GOAL-0005-INTERFACE-MAP.md": "22c8c3f6fff01b8d",
    # 2026-09-18: Goal 0006's interface map, pinned the day it lands.
    # Re-pinned at ADR 0013 acceptance (D1 met note). Was 5452c581b9959243.
    "docs/architecture/GOAL-0006-INTERFACE-MAP.md": "498557a22e01d83f",
    "docs/policy/JSTG-VERSION-POLICY.md": "949571395d2c447e",
    "docs/spec/JSTG-V1.md": "cab0f7a73e95b984",
    # 2026-09-14: JSTG v2, the Goal 0022 draft (ADR 0010), pinned the day it
    # lands. A later rule change re-pins it in the same commit. Re-pinned
    # 2026-09-14 for the review-1215 corrections (V1.2, V2.3, V2.6, V5.3, V6.2,
    # V9.1, V9.2, V9.4, section 10).
    # 2026-09-27: Revision 1. V3.2 admits the frontend root-main binder
    # :Main.main in a unit-main document. Authority:
    # OPERATOR-DECISION-HELLO-PATH-2026-09-27 item 2. A reader must accept
    # that one binder and still refuse every other mismatched top-level
    # binder. Was 8e158cedf3d2b55e.
    # 2026-09-29: XB-1 V8.1 + TAGTOENUM Revision 2 (governor merge of
    # master 3270a2e6; XB-1 verdict XB1-1 + ADR 0017 over
    # OPERATOR-DECISION-TAGTOENUM items 1-2 + OD-1/OD-2). V8.1 lifted
    # representative + V6.6 result_tycon on {tagToEnum#}. Merged digest
    # recomputed (matches the reviewer's c0ab13d0d67870dc pre-F2).
    # Was 19286560cd9ea006 (XB-1), c9bb4299c10f4993 (branch text).
    # F2 preamble fix (out-of-range not a refusal); recomputed.
    # Was c0ab13d0d67870dc (merged pre-F2).
    # 2026-10-01: batch-5b Revision 3 (SDRA-2, verdict SHOW-A1-SDR-EXPORT-A-1de895b5):
    # V6.4 empty-alts 2.2-only + dead_end + externals[] rule. Recomputed, never copied.
    # Was c7b3f572159bd43b.
    "docs/spec/JSTG-V2.md": "9545df301b9c9963",
    "docs/testing/GOAL-0003-FREEZE.md": "8a7e1e692bc311d4",
    # 2026-09-14: Goal 0005's freeze, after three review rounds (the third with
    # no critical or high), and the goal as it stands before activation: status
    # `ready`, acceptance criteria as written on 2026-08-20. Re-pinned at
    # activation and completion with the criteria byte-identical.
    # 2026-09-15: invalidating revision 1 (§14), on the operator's decision after
    # review round A finding 3: the P04 predicate names one case expression.
    # No acceptance criterion changes. Was 06128cc8d7592d9f.
    # 2026-09-18: invalidating revision 3 (§14): N01 thunk/CAF negatives move to
    # Goal 0006 oracle/0006 as L01 positives; §7.3 N01 row removed; N02 stays.
    # Was 3e420157026b5b66 (revision 2). Re-pinned again the same day when §7.8
    # dropped updatable/single-entry from the audit list (was 1a80183118fb89fe).
    # 2026-09-19: Revision 4 moves N02 to Goal 0006 L02; re-pin (was feace6abbe331632).
    # 2026-09-23: W1.10 retired N05Catch/N05Masking; negative floor 26→25.
    # Was 91527fbc78717045.
    # 2026-09-23: W1.10-N05 N05Raise refuse-category footnote; was 4ff3c717332ddb01.
    # 2026-09-23: N05Raise CATEGORY N05→N09 (operator); was 6d23eeec12229e0c.
    # 2026-09-23: §14 Revision 5 records floor 26→25 (operator; do not restore 26).
    # Was 25828b8d1769f344.
    # 2026-09-24: §14 Revision 6 floor 25→24 after W1.11 N05MutVar retirement
    # (OPERATOR-DECISION-N05MUTVAR-2026-09-24). Was 70c7374529024bdb.
    # 2026-09-26: §14 Revision 7 N05Atomic→stm positive + N05Compact; floor stays
    # 24 (OPERATOR-DECISION-N05ATOMIC-2026-09-26). Was 8863821c1d445d1f.
    # 2026-09-27: §14 Revision 8 updates only the N06AddrPlus and N06AddrString
    # -O0 EXPECT diagnostics (OPERATOR-DECISION-EXPECT-REASON-STANDING-2026-09-27).
    # Was 0f23e7580a232174.
    # 2026-09-30: §14 Revision 9 updates only the N06AddrPlus EXPECT
    # diagnostic plusAddr# -> minusAddr# at both levels
    # (OPERATOR-DECISION-EXPECT-REASON-STANDING-2026-09-27 via ADDR-RECUTS-2026-09-30).
    # Was 5d6801e938b3bd03.
    # 2026-09-30: §14 Revision 10 only: N05Cycle→positive (XS-OD-2), Q18
    # replaces, 0022 standing total stays 3; 0005 floor stays 24
    # (renumbered from Revision 9 at batch-3 merge: N06 holds 9).
    # Was 2d93fea600ac96b8.
    "docs/testing/GOAL-0005-FREEZE.md": "29e611117a565089",
    # 2026-09-18: Goal 0006's freeze, after two review rounds (the second with
    # no critical or high), pinned before activation. Re-pinned at ADR 0013
    # acceptance (D1). Was a1f205921458e417.
    "docs/testing/GOAL-0006-FREEZE.md": "406525eb14ab371c",
    # 2026-09-18: completion (freeze section 13 re-pin). Only "Status:
    # active"->"complete" and the completion record changed; the "Acceptance
    # criteria" section is byte-identical to activation (sha256 prefix
    # 1f3a2084037dbfdf, heading included, at c25ab89c and here).
    # Was 36fb1f2b9064802b (activation), b565544293551576 before that.
    "goals/0005-strict-end-to-end-subset.md": "97fe278f82e9bbf2",
    # 2026-09-18: Goal 0006 goal file pinned with the freeze (status ready;
    # criteria as written). Re-pinned at activation with criteria byte-identical
    # (sha256 prefix ce044f90678862ad, heading included). Was aa65ff0c5e87fc62.
    # 2026-09-19: completion (freeze section 11 re-pin). Only "Status:
    # active"->"complete" and the completion record changed; the "Acceptance
    # criteria" section is byte-identical to activation (sha256 prefix
    # ce044f90678862ad, heading included, at c57a339d and here).
    # Was 55512b1c4bdebd2b (activation).
    # 2026-09-22: W0.1 evidence-owed annotation (D1); AC section unchanged.
    # Was 80a6e8f902cbbc54 (completion).
    "goals/0006-lazy-closures-paps-blackholes-cafs.md": "3d003d1871d47eb4",
    # 2026-09-19: Goal 0007 freeze and interface map, before activation.
    # Was 14f8e2e4ac338fa3 (status ready). Activation re-pin: status line
    # only. Acceptance criteria byte-identical (sha256 prefix a44221554f79fea4,
    # heading included).
    "docs/testing/GOAL-0007-FREEZE.md": "0ff59cbee749e41c",
    "docs/architecture/GOAL-0007-INTERFACE-MAP.md": "bc0d17daa830e23a",
    # 2026-09-19: completion (freeze section 7 re-pin). Only "Status:
    # active"->"complete" and the completion record changed; the "Acceptance
    # criteria" section is byte-identical to activation (sha256 prefix
    # a44221554f79fea4, heading included, at 12eeb84d and here).
    # Was daf31072d9ab7b8a (activation).
    # 2026-09-22: W0.1 evidence-owed annotation (D1); AC section unchanged.
    # Was be2928e95f7d7d8a (completion).
    # 2026-09-23: W1.10 integrate — Goal 0007 evidence debt paid by W1.10
    # compiled-Haskell exception differential (completion-record note only;
    # AC section unchanged). Was 7214f7b29922df55.
    "goals/0007-explicit-stack-and-synchronous-exceptions.md": "094303a39c7181c7",
    # 2026-09-19: Goal 0008 freeze and interface map, before activation.
    # Goal file status ready; criteria as written.
    "docs/testing/GOAL-0008-FREEZE.md": "23a2e9e0df6e7eec",
    "docs/architecture/GOAL-0008-INTERFACE-MAP.md": "382644d37f57215c",
    # 2026-09-19: activation re-pin: status ready->active only. Acceptance
    # criteria byte-identical (sha256 prefix c0a8b3d470c5d446, heading included).
    # Was 86d6f421359016ac (freeze/ready).
    # 2026-09-20: completion (freeze section 7 re-pin). Only "Status:
    # active"->"complete" and the completion record changed; the "Acceptance
    # criteria" section is byte-identical to activation (sha256 prefix
    # c0a8b3d470c5d446, heading included, at ee862fe8 and here).
    # Was 8242cb3b81d9401b (activation).
    # 2026-09-22: W0.1 evidence-owed annotation (D1); AC section unchanged.
    # Was bfe06bceee4a2aec (completion).
    "goals/0008-asynchronous-exceptions-and-stack-observability.md": "56481177ca5935e4",
    # 2026-09-20: Goal 0009 freeze and interface map, before activation.
    # Goal file status ready; criteria as written.
    "docs/testing/GOAL-0009-FREEZE.md": "6665b76c32570668",
    "docs/architecture/GOAL-0009-INTERFACE-MAP.md": "1f9a2f76d1d7048f",
    # 2026-09-20: activation re-pin: status ready->active only. Acceptance
    # criteria byte-identical (sha256 prefix 718efda269c5f8e4, heading included).
    # Was 11a8452eeda3af98 (freeze/ready).
    # 2026-09-20: completion (freeze section 6 re-pin). Only "Status:
    # active"->"complete" and the completion record changed; the "Acceptance
    # criteria" section is byte-identical to activation (sha256 prefix
    # 718efda269c5f8e4, heading included, at 849db06b and here).
    # Was 82b8f47527ffd397 (activation).
    # 2026-09-22: W0.1 evidence-owed annotation (D1); AC section unchanged.
    # Was fd486b62a8ee2cc9 (completion).
    "goals/0009-scheduler-capabilities-mvars-throwto.md": "d661eefe83141fc0",
    # 2026-09-20: Goal 0010 freeze and interface map, before activation.
    # Goal file status ready; criteria as written.
    "docs/testing/GOAL-0010-FREEZE.md": "905c3b20057c5f04",
    # 2026-09-21: M1 delivered-vs-deferred + NioDevice alias + pruned waitEdges
    # note (adversarial M1/M3 closure). Acceptance criteria unchanged.
    # Was 008666b55b6122d9.
    "docs/architecture/GOAL-0010-INTERFACE-MAP.md": "780596da61eb637f",
    # 2026-09-21: remediating reopen then re-sign completion. Status
    # active→complete and completion record only; AC section byte-identical
    # (sha256 prefix 18686a1b774463dc). Was e16aa6fc2bfcf400 (remediation active).
    # 2026-09-22: W0.1 void signing at 9060cffe (D1); status active; AC unchanged.
    # W0.1 correcting commit: evidence paths + completion record cleanup. Was 719cbb2966ae7375.
    "goals/0010-stm-sparks-timers-nio-bound-threads.md": "03c5275d4a3e32a9",
    # 2026-09-20: Goal 0011 freeze, interface map, memorder inventory, before activation.
    # Goal file status ready; criteria as written.
    "docs/testing/GOAL-0011-FREEZE.md": "112ea4598093c0bc",
    # W0.1 correcting commit: no longer claims 0010 complete at 9060cffe. Was 5600707ffe24493b.
    "docs/architecture/GOAL-0011-INTERFACE-MAP.md": "5d9d80741775de9e",
    "docs/architecture/GOAL-0011-MEMORDER.md": "f872edcdabd28e3d",
    # 2026-09-21: parked ready after 0010 reopen (was active b83f6252c3ba2432).
    # 2026-09-21: activation re-pin after 0010 re-sign (status ready→active).
    # AC section byte-identical. Was f0a71acda2b80c95 (parked ready).
    # 2026-09-22: W0.1 Depends-on line names Goal 0024 (D1/D3); AC unchanged.
    # Was b83f6252c3ba2432 (activation).
    # 2026-10-01: Goal 0027 pull-ahead edge revision (G-5/GR-11, verdicts
    # GOAL-0027-e1011a3e + GOAL0027-REVISIONS-87c56cbb): landing-rule start +
    # vacuity note; pre-result strengthening, no scope removed. Recomputed,
    # never copied. Was b4f35652e588ab01.
    "goals/0011-primitive-memory-arrays-atomics-addresses.md": "0f45d0429fa0a5c6",
    # 2026-09-22: Goals 0023/0024 freeze and goal files at W0.1 activation.
    "docs/testing/GOAL-0023-FREEZE.md": "33ca81d663696d62",
    # 2026-09-22: drop leading SPDX so title-ID check matches other goals.
    # W0.1 correcting commit: finding ledger + Salvage list from DRAFT. Was 9e2300732251e5ec.
    "goals/0023-unify-rts-wait-wake-ownership.md": "e13da437ae5e9314",
    "docs/testing/GOAL-0024-FREEZE.md": "ee1f236af2a8caf1",
    # 2026-09-22: add Implementation sequence / Multi-agent headings; drop SPDX.
    # W0.1 correcting commit: depends_on names Goal 0009 + W0.5/W0.6/W0.8. Was b9bf56b5fcc34f98.
    "goals/0024-primop-abi-block-resume-and-families.md": "3206ae6923181f16",
    # Invalidating revisions 1 (+1a,1b, option-B outcome), 2 and 3,
    # operator-authorised 2026-09-07. Re-pinned deliberately: this line IS
    # the conscious diff the freeze table exists to require.
    "goals/0003-jstg-v1-specification-and-validator.md": "fe032c5308694c4b",
    # 2026-09-29: Goal 0025 (EV-4: XUNIT linking), pinned the day it lands
    # (status active; criteria as written). Recomputed, never copied.
    # 2026-09-29: EV-GOVERNANCE-FIX revision (EG-1/EG-3/EG-4/EG-5/EG-11,
    # OD-A/OD-B): narrowed to linking mechanics, AC8 X-statics tests,
    # Hello milestone AC15, OD-A batch landing. Recomputed, never copied.
    # Was 28bd7aa41c9b17d4.
    # 2026-09-29: EV-FOLLOWUPS F3: AC15 census reports the full closure
    # with every remaining refusal classified in/out of scope; X0 added
    # to Depends on. Recomputed, never copied. Was 9b29042f502edcf1.
    "goals/0025-xunit-cross-unit-linking.md": "7a318c45e3e5828f",
    # 2026-09-29: Goal 0026 (OD-B follow-on draft; status draft), pinned
    # the day it lands. Recomputed, never copied.
    # 2026-09-30: early activation for pre-X0 slices (operator directive;
    # d6fd69db set header active, this commit completes state + re-pin).
    # Recomputed, never copied. Was d91a3c1ab31408aa.
    "goals/0026-xunit-build-abi-roots-prim-routing.md": "e19471cd3ae3efc2",
}


def _normalise(text: str) -> str:
    """Line endings and trailing space only. LEADING space is preserved.

    AC10 round 15, HIGH 3. This used `" ".join(text.split())`, chosen so a
    reflow would not trip the pin. That also made INDENTATION invisible, and
    indentation is semantically load-bearing in Markdown: indenting
    `## Changes that force a version bump` by four spaces turns the heading
    into a code block, so the three version-bump rules render inside the
    preceding "Compatible additions (no version bump)" section -- the opposite
    of what they say. Measured: the digest was byte-identical before and after,
    e31840e39fd0c363 both times.

    A reflow now trips the pin. That cost was accepted for the spec's per-rule
    digests in round 13 for the same reason: editing a normative document
    should cost a conscious line.
    """
    return "\n".join(
        l.rstrip() for l in text.replace("\r\n", "\n").split("\n")).strip()

SECTION_ORDER = (
    "## 1. Document and encoding",
    "## 2. Headers",
    "## 3. Records",
    "## 4. Forms the corpus uses",
    "## 5. The one error condition",
    "## 6. Known unspecified — reserved feature names",
)

RULE_SECTION = {
    "R1.1": SECTION_ORDER[0], "R1.2": SECTION_ORDER[0], "R1.3": SECTION_ORDER[0],
    "R1.4": SECTION_ORDER[0], "R1.5": SECTION_ORDER[0], "R1.6": SECTION_ORDER[0],
    "R2.1": SECTION_ORDER[1], "R2.2": SECTION_ORDER[1], "R2.3": SECTION_ORDER[1],
    "R2.4": SECTION_ORDER[1], "R2.5": SECTION_ORDER[1], "R2.6": SECTION_ORDER[1],
    "R3.1": SECTION_ORDER[2], "R3.2": SECTION_ORDER[2], "R3.3": SECTION_ORDER[2],
    "R3.4": SECTION_ORDER[2], "R3.5": SECTION_ORDER[2],
    "R4.1": SECTION_ORDER[3], "R4.2": SECTION_ORDER[3],
    "R4.4": SECTION_ORDER[3], "R4.3": SECTION_ORDER[3],
    "R5.1": SECTION_ORDER[4], "R5.1a": SECTION_ORDER[4], "R5.2": SECTION_ORDER[4],
}

SPEC = ROOT / "docs/spec/JSTG-V1.md"
RULE = re.compile(r"^\*\*(R\d+\.\d+a?)\b", re.M)
HEAD = re.compile(r"^## .*$", re.M)

#: SPEC-GEN D1/D12 (SG4-2). The Spec baseline inventory is not a normative
#: Markdown document (the derivation only sees tracked ``.md`` files under
#: the normative roots), so it cannot ride NORMATIVE_DOCS: a bare key would
#: trip test_the_frozen_set_IS_the_derived_set. It is pinned here as a
#: dedicated full-sha256 assertion instead, over the raw bytes (the file's
#: bytes are the ``Primops.inventoryDigest()`` preimage, not normalised
#: Markdown). Re-pinned only at review tags, in the same governor commit
#: that revises the baseline.
SPEC_BASELINE_PATH = ROOT / "primops" / "baseline" / "spec-inventory.txt"
SPEC_BASELINE_PIN = (
    "9847949b0d2e0594c86124759e26feff19195175a997cabe0198d5d2fade3ecd"
)


def check_spec_baseline_pinned(path: Path = SPEC_BASELINE_PATH) -> None:
    """Fail unless the Spec baseline bytes match the D12 review-tag pin."""
    got = hashlib.sha256(path.read_bytes()).hexdigest()
    if got != SPEC_BASELINE_PIN:
        raise AssertionError(
            f"Spec baseline {path} drifted from the D12 pin: "
            f"frozen {SPEC_BASELINE_PIN}, now {got} "
            "(re-pin only at review tags, with the baseline revision)")


#: ADR 0015 v3 data (F4, ADR 0020 acceptance). The allowlist JSON is not a
#: normative Markdown document (the derivation only sees tracked ``.md``
#: files), so it cannot ride NORMATIVE_DOCS either: pinned here as a
#: dedicated full-sha256 assertion over the raw bytes (whole-file digest,
#: governor's F4 mechanism choice; the rows[]-canonical alternative was
#: considered and rejected for drift surface). Re-pinned only at review
#: tags, in the same governor commit that revises the allowlist data.
ALLOWLIST_V3_PATH = ROOT / "docs/adr/0015-allowlist-v3.json"
# 2026-10-01: batch-5b SDRA-1 (verdict SHOW-A1-SDR-EXPORT-A-1de895b5; the later F3
# decision wins): jstg_abi re-pointed 2.1→2.2-draft + residual note closed.
# Recomputed, never copied. Was 8036d38ba6fa7c121995c4d992bd53196b0a835e…
ALLOWLIST_V3_PIN = (
    "ad4601eab44537f1a2d88e8ac2aa14ec122c0831e4080b3ea24a395a471d9bb3"
)
#: ADR 0021 acceptance: the v4 DATA file pins the same way (whole-file
#: digest, same mutant shape). v3 pin above stays frozen evidence.
ALLOWLIST_V4_PATH = ROOT / "docs/adr/0015-allowlist-v4.json"
# 2026-10-12: ADR 0021 (MD5 v4 admission). Recomputed, never copied.
ALLOWLIST_V4_PIN = (
    "eead49c408bc9df6493a818c09245b2c404f017d5e2149589bde740ec9c565d1"
)
#: Goal 0024 no-libdw wiring: the v5 DATA file pins the same way
#: (whole-file digest, same mutant shape). v3/v4 pins above stay frozen
#: evidence. A formal ADR 0015 amendment acceptance is owed to the
#: governor/operator; the data versions here per the operator steering.
ALLOWLIST_V5_PATH = ROOT / "docs/adr/0015-allowlist-v5.json"
# 2026-10-13: Goal 0024 (libdw disabled-profile v5 admission). Recomputed, never copied.
ALLOWLIST_V5_PIN = (
    "bf068326a073ebaaed032fdfa50065d84e1546145b01a57a83fc4c4bc2e35993"
)
#: Goal 0024 clock slice: the v6 DATA file pins the same way (whole-file
#: digest, same mutant shape). v3/v4/v5 pins above stay frozen evidence.
#: v6 carries all 18 v5 rows byte-identical and adds the getMonotonicNSec
#: clock row; same formal-amendment acceptance owed as v5.
ALLOWLIST_V6_PATH = ROOT / "docs/adr/0015-allowlist-v6.json"
# 2026-10-16: Goal 0024 (clock-row v6 admission). Recomputed, never copied.
# v6.1 docs-only correction (test-name/errno/TM-arm wording; carried rows untouched).
# v6.2 docs-only status (packaged clock e2e OWED->PASS with evidence refs).
ALLOWLIST_V6_PIN = (
    "061baaa1bfe7fd307ac0a9e8ac36e6f0c44d1941b8817a9694b5775486803f1e"
)
#: Goal 0029 libc stdio slice: the v7 DATA file pins the same way
#: (whole-file digest, same mutant shape). v3/v4/v5/v6 pins above stay
#: frozen evidence. v7 carries all 19 v6 rows data-identical and adds
#: the putchar row; same formal-amendment acceptance owed as v6.
ALLOWLIST_V7_PATH = ROOT / "docs/adr/0015-allowlist-v7.json"
# 2026-10-20: Goal 0029 (putchar-row v7 admission). Recomputed, never copied.
ALLOWLIST_V7_PIN = (
    "d0f4bb8bbf8e331e9e957f730209e8a8c9114645863ca16d0aeac7de29beafb6"
)


def check_allowlist_v3_pinned(path: Path = ALLOWLIST_V3_PATH) -> None:
    """Fail unless the allowlist v3 bytes match the F4 review-tag pin."""
    got = hashlib.sha256(path.read_bytes()).hexdigest()
    if got != ALLOWLIST_V3_PIN:
        raise AssertionError(
            f"Allowlist v3 {path} drifted from the F4 pin: "
            f"frozen {ALLOWLIST_V3_PIN}, now {got} "
            "(re-pin only at review tags, with the allowlist revision)")


def check_allowlist_v4_pinned(path: Path = ALLOWLIST_V4_PATH) -> None:
    """Fail unless the allowlist v4 bytes match the ADR 0021 pin."""
    got = hashlib.sha256(path.read_bytes()).hexdigest()
    if got != ALLOWLIST_V4_PIN:
        raise AssertionError(
            f"Allowlist v4 {path} drifted from the ADR 0021 pin: "
            f"frozen {ALLOWLIST_V4_PIN}, now {got} "
            "(re-pin only at review tags, with the allowlist revision)")


def check_allowlist_v5_pinned(path: Path = ALLOWLIST_V5_PATH) -> None:
    """Fail unless the allowlist v5 bytes match the Goal 0024 pin."""
    got = hashlib.sha256(path.read_bytes()).hexdigest()
    if got != ALLOWLIST_V5_PIN:
        raise AssertionError(
            f"Allowlist v5 {path} drifted from the Goal 0024 pin: "
            f"frozen {ALLOWLIST_V5_PIN}, now {got} "
            "(re-pin only at review tags, with the allowlist revision)")


def check_allowlist_v6_pinned(path: Path = ALLOWLIST_V6_PATH) -> None:
    """Fail unless the allowlist v6 bytes match the Goal 0024 clock pin."""
    got = hashlib.sha256(path.read_bytes()).hexdigest()
    if got != ALLOWLIST_V6_PIN:
        raise AssertionError(
            f"Allowlist v6 {path} drifted from the Goal 0024 clock pin: "
            f"frozen {ALLOWLIST_V6_PIN}, now {got} "
            "(re-pin only at review tags, with the allowlist revision)")


def check_allowlist_v7_pinned(path: Path = ALLOWLIST_V7_PATH) -> None:
    """Fail unless the allowlist v7 bytes match the Goal 0029 stdio pin."""
    got = hashlib.sha256(path.read_bytes()).hexdigest()
    if got != ALLOWLIST_V7_PIN:
        raise AssertionError(
            f"Allowlist v7 {path} drifted from the Goal 0029 stdio pin: "
            f"frozen {ALLOWLIST_V7_PIN}, now {got} "
            "(re-pin only at review tags, with the allowlist revision)")


class NormativeDocumentTests(unittest.TestCase):
    def test_every_normative_document_is_frozen(self) -> None:
        # AC10 round 15, MEDIUM. This was assertGreaterEqual(len(...), 5) --
        # a CARDINALITY guard, so swapping a normative document out for any
        # other file kept the count and passed. RULE_DIGESTS is guarded by
        # identity against RULE_IDS; this was not, and one line reversed round
        # 14's repair. Identity here too.
        # AC10 round 16, HIGH 3. This asserted the set equalled a HARDCODED
        # LIST OF FIVE. That caught a swap among those five and nothing else:
        # it could not notice a sixth normative document arriving unfrozen,
        # and three did -- JSTG-V1-DESIGN.md, adr/0001 and the interface map,
        # each inverted with the whole gate green. The set is derived now, and
        # test_the_frozen_set_IS_the_derived_set asserts the table IS that
        # derivation in both directions, which subsumes the list this replaced.
        stale = []
        for rel, want in sorted(NORMATIVE_DOCS.items()):
            p = ROOT / rel
            self.assertTrue(p.is_file(), f"{rel} is gone; retire or repoint this pin")
            text = _normalise(p.read_text(encoding="utf-8"))
            # Floor, not a measurement: the digest is what pins content, and
            # truncation changes it. This only catches a document emptied
            # while its pin was updated in the same careless motion. The
            # shortest real normative document is ADR 0006 at 400 chars, so
            # 200 is below every genuine document and above an empty one.
            self.assertGreater(len(text), 200, f"{rel} is implausibly short")
            got = hashlib.sha256(text.encode("utf-8")).hexdigest()[:16]
            if got != want:
                stale.append(f"{rel}: frozen {want}, now {got}")
        self.assertEqual(
            stale, [],
            "a normative document changed:\n" + "\n".join(stale) +
            "\n\nIf intended, update NORMATIVE_DOCS here and say in the commit "
            "what a reader must now do differently.")
        check_spec_baseline_pinned()
        # SG4-2 mutant: a one-byte baseline edit must go red.
        raw = bytearray(SPEC_BASELINE_PATH.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        with tempfile.TemporaryDirectory(prefix="baseline-pin-") as td:
            mutant = Path(td) / "spec-inventory.txt"
            mutant.write_bytes(bytes(raw))
            with self.assertRaises(AssertionError):
                check_spec_baseline_pinned(mutant)
        check_allowlist_v3_pinned()
        # F4 mutant: a one-byte allowlist edit must go red.
        raw = bytearray(ALLOWLIST_V3_PATH.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        with tempfile.TemporaryDirectory(prefix="allowlist-pin-") as td:
            mutant = Path(td) / "0015-allowlist-v3.json"
            mutant.write_bytes(bytes(raw))
            with self.assertRaises(AssertionError):
                check_allowlist_v3_pinned(mutant)
        check_allowlist_v4_pinned()
        # ADR 0021 mutant: same shape for v4.
        raw = bytearray(ALLOWLIST_V4_PATH.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        with tempfile.TemporaryDirectory(prefix="allowlist-pin-") as td:
            mutant = Path(td) / "0015-allowlist-v4.json"
            mutant.write_bytes(bytes(raw))
            with self.assertRaises(AssertionError):
                check_allowlist_v4_pinned(mutant)
        check_allowlist_v5_pinned()
        # Goal 0024 mutant: same shape for v5.
        raw = bytearray(ALLOWLIST_V5_PATH.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        with tempfile.TemporaryDirectory(prefix="allowlist-pin-") as td:
            mutant = Path(td) / "0015-allowlist-v5.json"
            mutant.write_bytes(bytes(raw))
            with self.assertRaises(AssertionError):
                check_allowlist_v5_pinned(mutant)
        check_allowlist_v6_pinned()
        # Goal 0024 clock slice mutant: same shape for v6.
        raw = bytearray(ALLOWLIST_V6_PATH.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        with tempfile.TemporaryDirectory(prefix="allowlist-pin-") as td:
            mutant = Path(td) / "0015-allowlist-v6.json"
            mutant.write_bytes(bytes(raw))
            with self.assertRaises(AssertionError):
                check_allowlist_v6_pinned(mutant)
        check_allowlist_v7_pinned()
        # Goal 0029 stdio slice mutant: same shape for v7.
        raw = bytearray(ALLOWLIST_V7_PATH.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        with tempfile.TemporaryDirectory(prefix="allowlist-pin-") as td:
            mutant = Path(td) / "0015-allowlist-v7.json"
            mutant.write_bytes(bytes(raw))
            with self.assertRaises(AssertionError):
                check_allowlist_v7_pinned(mutant)

    def test_the_frozen_set_IS_the_derived_set(self) -> None:
        """AC10 round 16, HIGH 3 -- what makes the derivation load-bearing.

        Freezing a derived set is only worth more than an allowlist if the
        table is asserted to BE the derivation. Without this, adding a
        normative document and forgetting to freeze it costs nothing, and the
        set silently becomes an allowlist again -- which is how it stood at
        five documents while three inversions in the sixth, seventh and eighth
        survived the whole gate.

        Both directions. A document under a normative root and absent from the
        table is unfrozen. A key in the table that no longer derives is a stale
        pin, guarding a path that may not exist.
        """
        derived = _derived_normative_paths()
        pinned = frozenset(NORMATIVE_DOCS)
        self.assertEqual(
            derived - pinned, frozenset(),
            "a normative document is not frozen; add it to NORMATIVE_DOCS "
            "with its digest, or it can be rewritten with the gate green")
        self.assertEqual(
            pinned - derived, frozenset(),
            "NORMATIVE_DOCS pins a path that is no longer a tracked normative "
            "document; a stale pin guards nothing")
        self.assertGreater(
            len(derived), 15,
            "the derivation collapsed to a handful of documents; a freeze over "
            "an accidentally-empty set passes without protecting anything")

    def test_the_spec_SECTION_ARRANGEMENT_is_frozen(self) -> None:
        """Content freezes do not pin where a rule SITS."""
        text = SPEC.read_text(encoding="utf-8")
        heads = tuple(m.group(0).strip() for m in HEAD.finditer(text))
        self.assertEqual(
            list(heads), list(SECTION_ORDER),
            "the spec's section headings changed in name or order; a heading "
            "move relocates rules under prose that may negate them")

    def test_every_rule_is_still_in_its_own_section(self) -> None:
        """The attack round 14 used: move a heading, not a rule."""
        text = SPEC.read_text(encoding="utf-8")
        heads = [(m.start(), m.group(0).strip()) for m in HEAD.finditer(text)]
        self.assertTrue(heads, "no sections found; the scan is broken")
        found = {}
        for m in RULE.finditer(text):
            prior = [h for pos, h in heads if pos < m.start()]
            found[m.group(1)] = prior[-1] if prior else "(preamble)"
        # Control: a scan that matched no rules would compare two empty maps.
        self.assertEqual(len(found), len(RULE_SECTION),
                         f"found {len(found)} rules, pinned {len(RULE_SECTION)}")
        wrong = [f"{r}: pinned under {RULE_SECTION[r]!r}, now under {s!r}"
                 for r, s in sorted(found.items()) if RULE_SECTION.get(r) != s]
        self.assertEqual(
            wrong, [],
            "a rule moved between sections:\n" + "\n".join(wrong) +
            "\n\nRelocating a section heading does this without changing any "
            "rule's own text, which is how all 25 content digests stayed valid "
            "while v1's error condition sat under 'these are NOT v1 rules'.")


if __name__ == "__main__":
    unittest.main()
