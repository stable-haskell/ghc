#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Adapter STG classifier (Goal 0002 AC6).

Accepts the six corpus modules whose STG primop applications are on the
allow-list. Refuses ``unpackClosure#`` with source location + form +
reason. Any other primop application is UNKNOWN and refused (fail-closed).
Empty dump input is non-zero.

Dump headers are checked via ``observe.load_text``. Module names come
from ``identity.MODULES``. Not a fourth dump-inspection tool.
"""
from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

SENTINEL = Path(__file__).resolve().parents[1] / "sentinel"
IDENTITY = Path(__file__).resolve().parents[1] / "identity"
sys.path.insert(0, str(SENTINEL))
sys.path.insert(0, str(IDENTITY))
import identity  # noqa: E402
import observe  # noqa: E402

# STG primop/constructor application: `name# [args]`.
#
# 2026-09-06 AC10 review, F1. This was a single regex,
#     r"([A-Za-z+*-][A-Za-z0-9]*)#[ \t]+\["
# requiring name, `#` and `[` on ONE line with an alphanumeric name. Three
# families of raw-closure access were therefore INVISIBLE, and invisible means
# ACCEPTED: a form the regex never matches is never tested against DENY_FORMS.
#
#   * wrapped applications -- GHC's pretty-printer breaks wide lines by itself,
#     so `unpackClosure#\n    [x]` needs no adversarial input;
#   * underscore names (`atomicModifyMutVar_#`), excluded by `[A-Za-z0-9]*`;
#   * multi-hash forms (`reallyUnsafePtrEquality##`, `+##`), excluded because
#     `[ \t]+` cannot match a second `#`.
#
# Widening the regex alone over-corrects. Letting `\s*` span newlines makes a
# TYPE mention match the next line's binder metadata: `$trModule1 ::
# GHC.Internal.Prim.Addr#` followed by `[GblId, Unf=OtherCon []] =` reported a
# bogus `Addr#` application in all seven modules. Over-refusal is safer than
# under-refusal but it is still wrong, so the scan discriminates explicitly.
#
# Unboxed tuple/sum DataCon APPLICATIONS. GHC's printer spells the
# constructor name separately from the type:
#
#   application:  (##) []     (#,#) [a b]     (#,,#) [a b c]
#                 (# _| #) [i]   (# |_ #) [c]
#   type:         (# #)       (# Int#, Int# #)
#                 (# Addr#, ByteArray#, Array# b #)
#
# Measured on real overlay -ddump-adapter-stg / -ddump-stg-from-core
# (UbxApply, UbxMore, UbxTypeOnly, C5Unar, C7Reject). A blob `\(#..#\)`
# matches BOTH and is the Addr# trap; `\(\#,*#\)` matches only the
# DataCon name. C7Reject's return type yields ZERO matches.
#
# 2026-09-06 eleventh AC10 review, finding 1. The original wording of this
# comment claimed a TYPE always "carries content between the delimiters".
# That is FALSE: an unsaturated unboxed-tuple tycon prints as its bare name,
# `Proxy (#,#)`, measured. The pattern is still correct, for a different
# reason than was claimed -- `_in_type_position` suppresses the token, and
# UNBOXED_CON only ADDS to a list that classify_text scans for the first
# DENY/unlisted entry, so a spurious match can never HIDE a refusal. The
# saturated unit type `(# #)` is missed correctly. Keeping a right answer
# with a wrong rationale is how the next repair goes astray.
UNBOXED_CON = re.compile(
    r"(\(\#,*#\)|\(#(?:\s*_\||\s*\|_|\s*\|)+\s*#\))"
)
PRIMOP_TOKEN = re.compile(r"([A-Za-z_][A-Za-z0-9_']*#+|[-+*/<>=~]+#+)")

#: The bracket after a token is an ARGUMENT list only if it is not GHC's
#: binder-info annotation, which is metadata about the binding, not a call.
#:
#: 2026-09-06 third AC10 review, R3. This was a fixed KEY LIST, and `InlPrag=`
#: was missing -- a real key, present three times in this repo's own
#: C2Data-stg.txt. Once the `::` exemption was removed for H3, any `#`-suffixed
#: binder carrying an unlisted key read as an application and REFUSED. A key
#: list is the same shape of defect as the F4 denylist, so the rule is now
#: structural: STG argument lists are bare atoms, binder info is `key=value`.
BINDER_META = re.compile(r"\[\s*(?:GblId|LclId|[A-Za-z][A-Za-z0-9]*=)")

#: `ccall`/`prim` operation heads. 2026-09-06 third AC10 review, R1.
#: PRIMOP_TOKEN requires a `#`, so an StgOpApp spelled as a foreign or prim
#: call produced NO TOKEN and was accepted in silence.
#: `ccall stg_unpackClosurezh [x]` reaches the same RTS closure-inspection
#: entry as `unpackClosure#`, and is reachable from ordinary Haskell through
#: `foreign import prim`. Review 1 listed this under F1 as "also invisible";
#: F1 was recorded closed without it, which is why the third review found it.
#
# 2026-09-06 fourth AC10 review, finding 1. This was
#     r"(?:^|[\s(])(?:ccall|prim)\s+(\S+)"
# built against an example the THIRD review invented and never measured. GHC
# 9.14 actually prints
#     __primcall main stg_unpackClosurezh [ds_szq]
#     __ffi_static_ccall_unsafe main:strlen :: [ds_szy ...]
# where the keyword is preceded by `_`, so neither `^` nor `[\s(]` could
# match. The R1 repair was a NO-OP against real output: a module using
# `foreign import prim "stg_unpackClosurezh"` classified ACCEPT on
# foreign_heads=[]. The fixture in fixtures/foreign-prim-real.txt is genuine
# compiler output so this cannot drift from reality again.
# Both spellings are matched. `__primcall`/`__ffi_*` is what GHC 9.14 prints
# and is the one that matters; the bare `ccall`/`prim` form is kept so the
# earlier tests still constrain the code and so a printer change cannot
# silently reopen this. Over-matching here is fail-closed: an unlisted label is
# refused, never accepted.
#: The phase the corpus pipeline classifies.
#:
#: 2026-09-06. This was `observe.PRE_HEADER` -- `Initial STG:`, PRE-unarise --
#: while the hook exports POST-unarise STG. The adapter was therefore
#: validating a program the seam does not carry, and it showed: classifying
#: C5Unar's actual exported STG gave REFUSE on `word2Int#`, a form unarise
#: introduces that occurs nowhere in the pre-unarise corpus. See
#: oracle/0002/evidence/2026-09-06-corpus-phase-mismatch/FINDING.md.
#:
#: The pre-unarise dumps are kept as `*-stg-initial.txt` because AC8 needs BOTH
#: phases to compare; deleting them would destroy that evidence.
CORPUS_HEADER = observe.ADAPTER_HEADER

FOREIGN_HEAD = re.compile(
    r"__(?:primcall|ffi_[A-Za-z_]*)\s+([^\[\n]+?)\s*(?=::|\[)"
    r"|(?:^|[\s(])(?:ccall|prim)\s+([^\[\n\s]+)", re.M)

#: Foreign/prim entries reaching raw closure or info-table state.
DENY_FOREIGN = {
    "stg_unpackClosurezh": "info-table-pointer-and-raw-closure-payload",
}

#: Empty on purpose: every entry is a documented exception. An unlisted label
#: is refused as unclassified, matching the fail-closed contract above.
ALLOW_FOREIGN: frozenset[str] = frozenset()

#: An application may wrap across at most one newline; the argument list of a
#: wrapped call is the next non-empty thing after the operator.
#:
#: 2026-09-06 second AC10 review, H1. The leading `!?` was missing. GHC marks a
#: SATURATED constructor or primop application with `!` -- `I#! [1#]` -- so the
#: bracket is not adjacent to the token and the match failed. On the pinned
#: corpus C3Clos, C5Unar and C6Xmod then observed NOTHING and were ACCEPTed on
#: an empty observation, C6Xmod being the designated cross-module module. That
#: is the F1 defect class -- invisible means accepted -- reintroduced by the F1
#: repair itself. A `!`-marked unpackClosure# evaded the deny list entirely.
APPLY_AFTER = re.compile(r"!?[ \t]*\n?[ \t]*\[")


# Known-unsupported (C7Reject). Reason is the slice-2 justification.
DENY_FORMS = {
    "unpackClosure#": "info-table-pointer-and-raw-closure-payload",
}

# Primop/constructor applications observed in C1–C6 Initial STG at -O0.
ALLOW_FORMS = {
    "+#",
    # Double# addition. Unboxed arithmetic; reaches no closure payload and no
    # info table. Present in C1Prim since slice 2 and invisible until F1 was
    # fixed, which is why it was never classified before.
    "+##",
    # Word# -> Int#. Verified against the GHC source in the built overlay,
    # not inferred from the name:
    #   compiler/GHC/StgToCmm/Prim.hs:1159  WordToIntOp -> \args -> opNop args
    #   compiler/GHC/Builtin/primops.txt.pp:953  ... with code_size = 0
    #   compiler/GHC/Stg/Unarise.hs:200  Note [Casting slot arguments], used
    #     at line 839 -- the shared Word# slot of (# Int# | Char# #) is recast
    #     to Int#, which is why unarise introduces this and the pre-unarise
    #     corpus never shows it.
    # It lowers to a NO-OP with zero code size: no closure payload, no info
    # table, no heap object, and no emitted instruction.
    #
    # 2026-09-06. This form does NOT occur anywhere in the pre-unarise corpus.
    # UNARISE INTRODUCES IT, lowering unboxed-sum tag dispatch: C5Unar's
    # post-unarise dump has `case word2Int# [us_gyZ] of cst_sum_gz4`. Because
    # the adapter classified `Initial STG:` while the hook exports post-unarise
    # STG, the allowlist had never been confronted with it, and classifying
    # C5Unar's ACTUAL exported STG gave REFUSE unclassified-stg-form. See
    # oracle/0002/evidence/2026-09-06-corpus-phase-mismatch/FINDING.md.
    "word2Int#",
    #
    # 2026-09-06. The rest of the getCasts class was analysed against the GHC
    # source (report: oracle/0002/evidence/2026-09-06-corpus-phase-mismatch/
    # GETCASTS-REPORT.md, 30 primops, 21 observed in scratch overlay compiles).
    # Two families are ALLOW-able on the same ground as word2Int# -- same-width
    # Int/Word (opNop, code_size = 0) and integer widen/narrow (MO_SS_Conv /
    # MO_UU_Conv) -- and Float/Double casts are never emitted by unarise at all,
    # because FloatSlot and DoubleSlot are deliberately not shared
    # (RepType.hs:344-348, verified).
    #
    # They are NOT added here. None appears in the pinned corpus, so adding
    # them would put entries in this list that no artifact exercises, and an
    # unexercised allowlist entry is how the phase mismatch hid in the first
    # place. They go in when a corpus shape that produces them goes in.
    #
    # int2Addr# and addr2Int# are UNRESOLVED, and deliberately so. Both lower
    # to opNop with code_size = 0 (Prim.hs:1160-1161, primops.txt.pp:2398-2407,
    # verified), which is word2Int#'s exact argument -- but the RESULT TYPE is
    # Addr#, the type unpackClosure# uses for an info-table pointer. That a
    # native backend emits no instruction does not settle whether a JVM backend
    # could turn such an Addr# into a closure reference. Not ALLOW by analogy;
    # not DENY, since the primop itself loads nothing. A null is a result, and
    # fail-closed already REFUSES it as unclassified-stg-form.
    "D#",
    "I#",
    "int2Double#",
    # Unboxed tuple DataCon applications. GHC prints the constructor
    # name then an argument list; after unarise these are return-position
    # only (Unarise.hs Note [Post-unarisation invariants] item 2). They
    # are multi-value products, not heap closures: no info table, no
    # closure payload. Measured: C5Unar-stg.txt `(#,#) [us us]`;
    # UbxApply-adapter `(##) []`, `(#,,#) [us us us]`.
    "(#,#)",
    # REMOVED 2026-09-06 (AC10 round 4, HIGH 4). The 0-, 3- and 4-tuple cons
    # and the five sum cons used to sit here, kept for the pre-unarise
    # `--header 'Initial STG:'` mode. The eleventh review already recorded that
    # no pinned artifact exercises them. AC10 round 4 showed the harder
    # problem: spec R4.1 says v1 admits "exactly these applied forms, and a
    # document applying any other MUST be refused", R4.2 names the 2-sum and
    # 2-tuple as the only unboxed shapes v1 defines, and section 6 reserves
    # `unboxed-shapes` for precisely "sums and tuples beyond the 2-sum and
    # 2-tuple". The classifier ACCEPTED eight forms the spec says to refuse,
    # and `test_every_applied_corpus_form_is_specified` could not see it
    # because it compares the R4.1 table to the measured CORPUS and never
    # reads this set.
    #
    # Measured before removing (agent-scratch/H4-ALLOWLIST-VS-R41.md): all
    # eight are DEAD on the pinned corpus in BOTH phases, so narrowing changes
    # no corpus verdict and invalidates nothing Goal 0002 recorded. A
    # pre-unarise document applying a 3-sum is now REFUSED as
    # unclassified-stg-form, which is what section 6 requires of it: such a
    # producer must declare `requires=unboxed-shapes`, and a v1 reader refuses
    # that. test_allowlist_matches_R4_1_in_both_directions now asserts the
    # partition, so this cannot drift again in either direction.
}

ACCEPT_MODULES = (
    "C1Prim",
    "C2Data",
    "C3Clos",
    "C4Rec",
    "C5Unar",
    "C6Xmod",
)


def dump_path(dumps: Path, module: str) -> Path:
    return dumps / f"{module}-stg.txt"


def display_path(hs: Path) -> str:
    """The source file's BARE NAME, for a canonical diagnostic.

    2026-09-06 AC10 review, F8. This truncated at the hardcoded marker
    'oracle/0002/corpus/' and returned the remainder, so a REFUSE record
    carried 'source=oracle/0002/corpus/C7Reject.hs:15' -- a path -- into the
    bundle, and bundle.LEAK matched only absolute prefixes so NO_LEAK printed
    over it. Worse, the invariance AC4 showed was invariance to the prefix this
    function deletes: a corpus outside the marker fell back to the bare name
    and hashed differently.

    The module is already named in the record, so the basename loses nothing.
    """
    return hs.name


def source_location(hs: Path, form: str) -> str:
    """Prefer the use site (`= … form`) over import/comment lines."""
    shown = display_path(hs)
    if not hs.is_file():
        # AC10 round 5, L6. This used to return `:0` -- the SAME string R4.3
        # reserves for "unarise introduced this form, so it HAS no source
        # line". Two different states in one diagnostic: an honest unknown and
        # a broken corpus read identically. `:missing` is not `<file>:<line>`,
        # so validate.SOURCE_LOC refuses a refusal that cites it, which is the
        # fail-closed direction: a missing source is a defect to surface, not
        # a line number to invent.
        return f"{shown}:missing"
    use: list[int] = []
    mention: list[int] = []
    for i, line in enumerate(hs.read_text(encoding="utf-8").splitlines(), 1):
        if form not in line:
            continue
        mention.append(i)
        if "=" in line and not line.lstrip().startswith("--"):
            use.append(i)
    line = use[0] if use else (mention[0] if mention else 0)
    return f"{shown}:{line}"


#: Expression syntax. If any of it precedes a `::`, that `::` heads an
#: expression annotation, not a binder signature.
#: The SHAPE a binder prefix has: a name, optionally parenthesised and/or
#: module-qualified, optionally followed by an occurrence-info bracket.
#:
#: 2026-09-06 eighth AC10 review, finding 2. This was NOT_SIGNATURE, a denylist
#: of expression syntax (`\`, `case`, `of`, `{`, `}`, `->`) searched over the
#: text before the `::`. GHC prints an operator binder as `(C1Arrow.-->)`, so
#: the NAME matched the denylist, the region was rejected, and the type was
#: scanned as an expression -- `(-->) :: Array# [Int] -> ...` REFUSED with
#: form=Array#. Reproduced on `-->`, `>->`, a class method, and `of'` (the
#: word-boundary `\bof\b` catching a trailing quote).
#:
#: A denylist has now failed three times in this one predicate. An allowlist of
#: the prefix shape says what a signature IS rather than enumerating what it is
#: not, so an unanticipated operator name cannot defeat it.
SIG_PREFIX = re.compile(r"\A\s*\(?[^\s()]+\)?(?:\s*\[[^\n]*\])?\s*\Z")

#: A binder signature: a line whose whole prefix is a binder, then `::`.
#:
#: 2026-09-06 ninth AC10 review, finding 1. Taking the FIRST `::` in the
#: segment meant that for a let-bound local it was the ENCLOSING top-level
#: binder's, whose region had already ended at its `] =`. Local signatures were
#: therefore unprotected and scanned as expressions: a NOINLINE local typed
#: `Array# [Int]` produced forms=['I#','Array#'] and REFUSE on a module that
#: applies no primop.
#:
#: Anchoring to line starts and taking the LAST such `::` before the token
#: picks the innermost enclosing binder. Review 7's regression -- the KIND's
#: `::` in `forall {k} (a :: k)` -- cannot return, because that `::` is not at
#: a line start with a binder-shaped prefix.
BINDER_SIG = re.compile(r"(?:\A|\n)\s*\(?[^\s()]+\)?(?:\s*\[[^\n]*\])?\s*::")

#: A string literal. Blanked (length-preserving) BEFORE any of the rules below
#: run, so its contents cannot look like syntax.
#:
#: 2026-09-06 seventh AC10 review, finding 2. SIG_END's structural claim was
#: that an RHS `=` is whitespace-delimited and other `=`s are not. A type-level
#: Symbol satisfies the same shape: `Proxy "a = b"` ended the region inside the
#: type, and every `#`-type after it was scanned as an application. Blanking
#: literals is a lexer step, not another exception bolted onto the pattern --
#: which is what the previous six repairs each did.
STRING_LIT = re.compile(r'"(?:\\.|[^"\\])*"')

#: What ends a signature region: an RHS `=`, never the `=` of a `=>` context.
#:
#: 2026-09-06 fifth AC10 review, finding 1. The region ended at the first `=`
#: after the `::`, and a class or equality context prints `=>`, so the region
#: ended early and every type mention after it was scanned as an application.
#: Measured on real output: constructors carrying
#: `Show a => ... Array# [GHC.Internal.Types.Int]` REFUSED with form=Array#,
#: though Array# is never applied. `=>` is ordinary Haskell, so this was a
#: false REFUSE on a large class of real modules -- the R3 defect reopened by
#: the review-4 repair.
#
# 2026-09-06 sixth AC10 review, finding 1. `=(?!>)` exempted `=>` and NOTHING
# ELSE. The `=` inside a type operator such as GHC.TypeLits' `<=` is followed
# by a space, so the region still ended early:
#     f :: (n <= 10) => Proxy n -> Array# [Int] -> Int
# REFUSED with form=Array#, though Array# is never applied. A Symbol literal
# containing `=` reproduces it independently.
#
# In STG the RHS `=` is always whitespace-delimited -- `[GblId] =` then the
# body. `<=`, `"a=b"`, `Arity=1` and `Unf=OtherCon` are not: each has a
# non-space character immediately before the `=`. Requiring space (or a
# closing bracket) before AND space after distinguishes them structurally
# rather than by listing operators, which is the denylist shape that has now
# failed here twice.
SIG_END = re.compile(r"(?<=[\s\]])=(?=\s)")


def _in_type_position(text: str, start: int) -> bool:
    """True when the token at `start` sits inside a type signature.

    2026-09-06 third AC10 review, R3. Removing the `::` exemption for H3 made
    `x :: GHC.Internal.Prim.Array# [GHC.Internal.Types.Int]` read as an
    application of `Array#`, a false REFUSE on a plausible real module.

    The exemption is restored over the SIGNATURE REGION only, not the whole
    line: from a `::` to the first `=` or binder-info bracket after it. H3's
    own case, `f :: Int = \r [x] unpackClosure# [x];`, has its deny form after
    the `=` and so remains visible -- which is exactly why the line-granular
    version was wrong and this one is not.
    """
    bound = max(text.rfind(";", 0, start), text.rfind("\n\n", 0, start))
    seg = STRING_LIT.sub(lambda m: " " * len(m.group(0)), text[bound + 1 : start])
    # 2026-09-06 seventh AC10 review, finding 1. This was `rfind`, which picks
    # the LAST `::` in the segment. With a kind signature that is the KIND's
    # `::`, so NOT_SIGNATURE below then inspected the TYPE itself -- which
    # legitimately contains `{`, `}` and `->`. GHC prints `forall {k}` for
    # every inferred kind variable, so ordinary Proxy/PolyKinds code was
    # refused. The binder's own `::` is the FIRST one; the RHS `=` still ends
    # the region.
    ci = -1
    for _m in BINDER_SIG.finditer(seg):
        ci = _m.end() - 2
    if ci < 0:
        return False
    # 2026-09-06 fourth AC10 review, finding 2. GHC prints a `::` INSIDE an
    # expression, as in
    #     case __ffi_static_ccall_unsafe main:strlen :: [p] of { ... }
    # and the region rule then ran from that `::` and swallowed the case body,
    # hiding any deny form in it. R3 replaced a line-granular exemption with a
    # region-granular one and reopened H3's hole.
    #
    # A binder signature is preceded by a name alone. If the text before the
    # `::` contains expression syntax, this `::` is not a signature.
    # BINDER_SIG already encodes the binder-prefix shape that SIG_PREFIX
    # checked, and it is line-anchored, so re-testing the whole segment prefix
    # here would fail on any segment holding more than one line -- which is
    # every nested binder. That mistake made the first version of this repair a
    # no-op: BINDER_SIG matched and SIG_PREFIX then rejected it anyway.
    after = seg[ci + 2 :]
    return SIG_END.search(after) is None and "\n[" not in after


def foreign_heads(text: str) -> list[str]:
    r"""Labels applied through a foreign or prim operation head.

    GHC prints the unit before the label (`main stg_unpackClosurezh`,
    `main:strlen`), so the label is the last `\s`/`:`-separated field.
    """
    out: list[str] = []
    for groups in FOREIGN_HEAD.findall(text):
        raw = next((g for g in groups if g), "")
        parts = [q for q in re.split(r"[\s:]+", raw.strip()) if q]
        if parts:
            out.append(parts[-1])
    return out


def forms_in_dump(text: str) -> list[str]:
    """Primop/constructor forms APPLIED in `text`, in order of occurrence.

    A token is an application when an argument list follows it, possibly over
    one line break. A token on a `::` line is a type mention, and a following
    `[GblId, ...]` is binder metadata; neither is a call.
    """
    # 2026-09-06 second AC10 review, H3. A `::` ANYWHERE on the line used
    # to skip the token. BINDER_META already rejects type-mention + next
    # line's binder metadata, so there is no whole-line `::` exemption.
    hits: list[tuple[int, str]] = []
    for rx in (PRIMOP_TOKEN, UNBOXED_CON):
        for m in rx.finditer(text):
            if _in_type_position(text, m.start()):
                continue
            rest = text[m.end() :]
            applied = APPLY_AFTER.match(rest)
            if applied is None:
                continue
            if BINDER_META.match(rest[applied.end() - 1 :]):
                continue
            hits.append((m.start(), m.group(1)))
    hits.sort(key=lambda h: h[0])
    return [form for _, form in hits]


def classify_text(
    module: str,
    dump_text: str,
    hs: Path,
) -> tuple[str, str]:
    """Return (ACCEPT|REFUSE, diagnostic)."""
    for label in foreign_heads(dump_text):
        if label in DENY_FOREIGN:
            loc = source_location(hs, label)
            msg = (
                f"REFUSE module={module} source={loc} "
                f"form=foreign:{label} reason={DENY_FOREIGN[label]}"
            )
            return "REFUSE", msg
        if label not in ALLOW_FOREIGN:
            loc = source_location(hs, label)
            msg = (
                f"REFUSE module={module} source={loc} "
                f"form=foreign:{label} reason=unclassified-foreign-call"
            )
            return "REFUSE", msg
    forms = forms_in_dump(dump_text)
    for form in forms:
        if form in DENY_FORMS:
            loc = source_location(hs, form)
            reason = DENY_FORMS[form]
            msg = (
                f"REFUSE module={module} source={loc} "
                f"form={form} reason={reason}"
            )
            return "REFUSE", msg
        if form not in ALLOW_FORMS:
            loc = source_location(hs, form)
            msg = (
                f"REFUSE module={module} source={loc} "
                f"form={form} reason=unclassified-stg-form"
                f" (R4.1)"
            )
            return "REFUSE", msg
    return "ACCEPT", f"ACCEPT module={module}"


def classify_module(
    corpus: Path,
    dumps: Path,
    module: str,
    header: str = CORPUS_HEADER,
) -> tuple[str, str]:
    path = dump_path(dumps, module)
    text = observe.load_text(path)
    if text is None:
        raise FileNotFoundError(str(path))
    if header not in text:
        raise ValueError(f"dump {path} missing header {header!r}")
    # 2026-09-06 sixth AC10 review, finding 4. The dump files capture stderr as
    # well as stdout, and a GHC warning echoes the offending SOURCE LINE. That
    # source text was tokenised, so classification depended on unrelated
    # diagnostics: a warning quoting `... Array# [Int] ...` counted as an
    # application. Only the STG that follows the banner is classified.
    hs = corpus / f"{module}.hs"
    return classify_text(module, observe.stg_body(text, header), hs)


def classify_all(
    corpus: Path,
    dumps: Path,
    header: str = CORPUS_HEADER,
) -> list[tuple[str, str, str]]:
    present = [m for m in identity.MODULES if dump_path(dumps, m).is_file()]
    if not present:
        raise ValueError("EMPTY_INPUT: no corpus STG dumps")
    missing = [m for m in identity.MODULES if m not in present]
    if missing:
        raise ValueError(
            f"EMPTY_INPUT: missing dumps for {missing}; expected {list(identity.MODULES)}"
        )
    out: list[tuple[str, str, str]] = []
    for mod in identity.MODULES:
        status, msg = classify_module(corpus, dumps, mod, header)
        out.append((mod, status, msg))
    return propagate_refusal(out, corpus, dumps)


def module_edges(dumps: Path) -> dict[str, set[str]]:
    """module -> the corpus modules its dump references.

    2026-09-06. The first version of propagate_refusal consumed
    identity.extract's refs, which are derived from C6Xmod's dump ALONE --
    C6Xmod is the designated cross-module case, and the bundle documents its
    ref list as exactly that. Propagation built on it was therefore blind to
    every other module: C3Clos calling C7Reject.inspect was ACCEPTED, and the
    original test passed only because it happened to mutate C6Xmod.

    This scans every module's own dump, so the graph covers all callers.
    """
    edges: dict[str, set[str]] = {}
    for mod in identity.MODULES:
        text = observe.load_text(dump_path(dumps, mod))
        if text is None:
            continue
        for other, _occ in identity.CORPUS_MOD.findall(text):
            if other != mod and other in identity.MODULES:
                edges.setdefault(mod, set()).add(other)
    return edges


def propagate_refusal(
    results: list[tuple[str, str, str]],
    corpus: Path,
    dumps: Path,
) -> list[tuple[str, str, str]]:
    """Refuse any module that can REACH a refused module.

    2026-09-06 AC10 review, F3. Modules were classified in isolation. A module
    CALLING a refused one shows an ordinary application -- `C7Reject.inspect
    [x]`, with no `#` anywhere -- so no per-module scan can see it, and it was
    ACCEPTED. The refused capability was then reachable from an accepted
    module, which is what the refusal exists to prevent.

    Closed to a fixpoint, so a chain A -> B -> refused refuses A as well as B.

    SCOPE, 2026-09-06 eleventh AC10 review finding 2, twelfth review finding A.
    The graph is `identity.MODULES` -- the pinned corpus -- and nothing else.
    LIBRARY-mediated reachability is out of scope here and undetected: a module
    calling `GHC.Exts.Heap.getClosureData` reaches the same info-table and raw
    payload state as `unpackClosure#` and classifies ACCEPT with ZERO forms
    (measured). What refuses that import is `boundary.py`'s allowlist under
    `backend/`; this function does not cover it and should not be read as
    claiming to. The paragraph above states the property absolutely because it
    describes the corpus case F3 found, not a general guarantee.

    The eleventh review flagged exactly this. The fix was claimed in a commit
    message, in a filed FINDINGS.md and in an AC-STATUS row, and never applied
    -- the replace anchor did not match and nothing checked. The twelfth review
    caught it. Third no-op repair shipped-as-done in this tree.
    """
    edges = module_edges(dumps)

    status = {mod: st for mod, st, _ in results}
    reason: dict[str, str] = {}
    changed = True
    while changed:
        changed = False
        for mod, dests in edges.items():
            if status.get(mod) != "ACCEPT":
                continue
            bad = sorted(d for d in dests if status.get(d) == "REFUSE")
            if bad:
                status[mod] = "REFUSE"
                reason[mod] = bad[0]
                changed = True

    out: list[tuple[str, str, str]] = []
    for mod, st, msg in results:
        if st == "ACCEPT" and status[mod] == "REFUSE":
            via = reason[mod]
            msg = (
                f"REFUSE module={mod} reason=reaches-refused-module "
                f"via={via}"
            )
            st = "REFUSE"
        out.append((mod, st, msg))
    return out


def write_emit(emit: Path, results: list[tuple[str, str, str]]) -> None:
    emit.mkdir(parents=True, exist_ok=True)
    for mod, status, msg in results:
        if status == "ACCEPT":
            (emit / f"{mod}.txt").write_text(msg + "\n", encoding="utf-8")
        else:
            # Do not emit accepted output for a refused module.
            refused = emit / f"{mod}.refuse"
            refused.write_text(msg + "\n", encoding="utf-8")
            acc = emit / f"{mod}.txt"
            if acc.is_file():
                acc.unlink()


def cmd_classify(args: argparse.Namespace) -> int:
    try:
        if args.module:
            status, msg = classify_module(
                args.corpus, args.dumps, args.module, args.header
            )
            results = [(args.module, status, msg)]
        else:
            results = classify_all(args.corpus, args.dumps, args.header)
    except (ValueError, FileNotFoundError) as exc:
        print(f"FAIL-CLOSED: {exc}", file=sys.stderr)
        return 2
    if args.emit is not None:
        write_emit(args.emit, results)
    refused = False
    for _mod, status, msg in results:
        if status == "REFUSE":
            print(msg, file=sys.stderr)
            refused = True
        else:
            print(msg)
    if args.module:
        return 2 if refused else 0
    # Whole corpus: success only if C7 refused AND the six accepted.
    by = {m: s for m, s, _ in results}
    six_ok = all(by.get(m) == "ACCEPT" for m in ACCEPT_MODULES)
    c7_refused = by.get("C7Reject") == "REFUSE"
    if six_ok and c7_refused:
        print("CORPUS: six accepted, C7Reject refused")
        return 0
    print("FAIL-CLOSED: corpus accept/refuse split not satisfied", file=sys.stderr)
    return 2


def cmd_empty(args: argparse.Namespace) -> int:
    dumps = args.dumps
    if dumps.is_dir() and any(dump_path(dumps, m).is_file() for m in identity.MODULES):
        print("FAIL-CLOSED: empty check invoked on a non-empty dump dir", file=sys.stderr)
        return 2
    print("FAIL-CLOSED: EMPTY_INPUT: no corpus STG dumps", file=sys.stderr)
    return 2


def cmd_unknown(args: argparse.Namespace) -> int:
    text = observe.load_text(args.dump)
    if text is None:
        return 2
    if args.header not in text:
        print(f"FAIL-CLOSED: dump missing header {args.header!r}", file=sys.stderr)
        return 2
    status, msg = classify_text("UnknownForm", text, args.dump)
    if status != "REFUSE" or "unclassified-stg-form" not in msg:
        print(f"FAIL-CLOSED: expected unclassified refuse, got {msg}", file=sys.stderr)
        return 2
    print(msg, file=sys.stderr)
    return 2


def main(argv: list[str]) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest="cmd", required=True)
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--corpus", type=Path, required=True)
    common.add_argument("--dumps", type=Path, required=True)
    common.add_argument("--header", default=CORPUS_HEADER)

    cl = sub.add_parser("classify", parents=[common])
    cl.add_argument("--module", default=None)
    cl.add_argument("--emit", type=Path)
    cl.set_defaults(func=cmd_classify)

    em = sub.add_parser("empty", parents=[common])
    em.set_defaults(func=cmd_empty)

    un = sub.add_parser("unknown")
    un.add_argument("--dump", type=Path, required=True)
    un.add_argument("--header", default=observe.PRE_HEADER)
    un.set_defaults(func=cmd_unknown)

    args = p.parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
