# SPDX-License-Identifier: Apache-2.0
"""Translate adapter-forwarded testsuite argv to the production door.

Input is already validated by ``compile_arguments`` plus
``restore_no_link_make`` in ``ghc_testsuite_compiler_adapter``.  This
module only re-homes that argv onto GhcdMain's ``--make`` production
JVM door (``--target=jvm --rts-abi=production --boot-jar``); it never
re-validates the upstream GHC grammar.  Anything GhcdMain's make
door cannot consume exactly is refused with ``ValueError`` instead
of being dropped, rewritten, or absorbed into a success result.

Driver always-flags (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in
``run_upstream_runtests.py``) pass through verbatim for the Haskell
``frontendFlag`` whitelist; ``--make`` module-name and literal
extensionless stem roots resolve to real ``.hs``/``.lhs`` paths from
the ``-i`` directories then the cwd
(GhcdMain ``resolveMakeImport`` order); ``-odir``/``-hidir``/``-o``
keep their GhcdMain pair, ``=`` and attached spellings, with the
``-o``/``--out-dir``/``-odir`` exclusivity GhcdMain enforces.

The exact ``-fno-code`` token is the one compile-only lane that
does not ride the JVM ``--make`` door: it stays on the production
prefix (so boot-archive validation above still runs and the
emitted argv still names the validated archive, whose contents
GhcdMain re-checks), with no ``--entry`` and no ``-o``, and
GhcdMain's ``noCodeDispatch`` delegates it to the pinned GHC API
in-process (``noBackend``/``NoLink``: typecheck and interface
diagnostics only, no bytecode or object output).  Exact
``-fwrite-interface`` rides only on that lane; every other
``-fno-code`` spelling, and ``-fwrite-interface`` without
``-fno-code``, refuses here.  Exact ``-fobject-code`` is the compiled
production mode selector on the executable link lane and on explicit
``-c``: it rides verbatim, in argv order, to GhcdMain's --make parser
(JVM JAR/classes -- never the pinned session's native backend, never
dropped, never a native object path).  The ``-c`` lane honestly
names that output: GhcdMain's production compile-only door
publishes per-root JVM JAR/classes (never a conventional native
``.o``), so upstream ``-c -fobject-code`` rows (``T12732``) compile
for real and pinned-frontend diagnostics precede codegen exactly as
stock.  Synthesized ``-c`` (no explicit ``-c`` token, off the link
lane) still refuses it here, as do ``--make -no-link`` shapes.
Exact ``-fbyte-code`` / ``-fbyte-code-and-object-code`` ride only
provisionally: a later ``-fobject-code`` restores compiled mode
exactly as upstream last-selector-wins, while a final byte-code
mode refuses here (no JVM bytecode interpreter lane).
Either selector beside ``-fno-code`` refuses, as on the NativeSession
lane.

``-this-unit-id UNIT`` (pair or ``=`` spelling, one surrounding
quote pair canonicalized away) rides verbatim on compile-only argv
and on a sole-unit executable link carrying an explicit ``-o``:
GhcdMain forwards it to the pinned session, which stamps the real
home unit into the produced archive, and the driver's named-root
checks admit ``:Main.main`` only when the selected unit equals the
captured, declaring-document, entry-record and manifest units.
Implicit-output link/entry argv (``--entry``/``-main-is`` with no
``-o``) still refuses it here instead of defaulting the home unit,
and the multi-unit adapter lane refuses it on link shapes before
any per-unit translation runs.  The sole-unit MHU auto-link knob
below is the one no-``-o`` exception, under the same sole-unit
equality checks.

``-this-package-name NAME`` and ``-reexported-module MOD`` (pair
or ``=`` spelling, adapter w274 grammar mirrored exactly: the
unit-id grammar minus the ``@`` lead for the name, dotted
uppercase-led module segments for the reexport; no ``as``
renaming, no quote stripping) ride only on compile-only argv,
verbatim and in argv order, repeats included (pinned
``setPackageName`` last-wins / ``addReexportedModule``
accumulates).  GhcdMain's make parser records the validated
operands in ``ccFrontendFlags`` for the pinned session's
``parseDynamicFlags``; link/entry argv refuses both here, and
the plain ``--make`` lane excludes both from auto-link exactly
like ``-this-unit-id`` (synthesized compile-only instead), apart
from the sole-unit MHU auto-link exception for
``-this-package-name`` below (``-reexported-module`` still
refuses on every link lane).

``-hidden-module MOD`` (pair or ``=`` spelling, the same dotted
uppercase-led module grammar; the pinned flag is ``HasArg
addHiddenModule`` -- ``mkModuleName`` into a set, no ``as``
renaming parser) rides only on compile-only argv, verbatim and
in argv order, repeats included (raw MHU ``unitWarnings`` /
``unitMV`` pair forms).  GhcdMain records the validated operand
in ``ccFrontendFlags`` like ``-reexported-module``; link/entry
argv refuses it here, and the plain ``--make`` lane excludes it
from auto-link (synthesized compile-only instead).  The
``OPTIONS_GHC`` pragma lane is untouched: stock refuses
``-hidden-module=A`` there, and so does the pinned frontend.

``-working-dir DIR`` (pair or ``=`` spelling, adapter grammar
mirrored exactly: nonempty relative components, no traversal,
absolute, dash-led, blank or whitespace values) rides verbatim
in argv order on every ``--make`` lane, repeats included
(pinned ``setWorkingDirectory`` last-wins, never a ``chdir``).
Bare module/stem roots resolve once per effective (last)
working-dir: relative ``-i`` dirs and the implicit ``.`` are
offset for the existence check (absolute dirs are not, pinned
``augmentByWorkingDirectory`` is relative-only), the resolved
root keeps its un-offset spelling for GhcdMain to offset
exactly once, and a resolved root escaping the invocation
directory through a symlink refuses.  The guard covers actual
paths, not only bare roots: under an effective working-dir the
directory itself and every ``-i`` dir (relative-offset or
absolute) must name an existing directory resolving inside
the invocation directory, and every explicit
``.hs``/``.lhs`` root must resolve inside it -- a symlinked
or traversing escape, and any missing/file/dangling/
inaccessible directory, refuse before root resolution.
Absolute paths inside the invocation
directory and the no-working-dir behaviour are unchanged.
Explicit ``.hs`` roots otherwise ride verbatim and are offset
by GhcdMain, never here.  The Backpack door and cross-unit
``-package-id`` stay refused.

``-main-is VALUE`` (pair or ``=`` spelling) rides on the executable
link lane and on explicit ``-c``, verbatim and in argv order:
GhcdMain records the general operand (``validMainIs``/``ccMainIs``)
and forwards the checked value to the pinned session, whose
``mainModuleNameIs``/``mainFunIs`` make GHC generate the synthetic
``:Main.main`` root inside the declaring module -- bare (``foo``,
declared in ``Main``), qualified (``AltMain.alt_main``), or
module-only (``Main``, entry ``main``) alike -- behind the unchanged
``--entry main`` on the link lane.  On ``-c`` the same checked
operand reaches the pinned session with its real semantics and no
link step follows (upstream ``T13704a``: ``-c -main-is
Main.program``), and no ``--entry``/implicit-output trigger is
emitted.  ``-main-is`` alone (no ``-c``) selects link mode (no
``-c`` is synthesized); beside ``-fno-code`` it refuses here,
exactly as GhcdMain's typecheck-only door refuses it.  The operand
is claimed as the flag value, never as a source root.

``-with-rtsopts PAYLOAD`` (pair or ``=`` spelling, emitted
``=``-joined) rides only on the executable link lane, verbatim in
argv order beside the ``-rtsopts`` policy spellings (see Note
[Baked RTS options on the link lane] in ``production_argv``):
GhcdMain's real linked route bakes the last payload with the
last policy into the executable JAR.  Compile-only argv refuses
it here; the outer adapter strips it on those shapes instead.

Implicit executable output on the link lane: GhcdMain's ``--make``
link door routes a lone artifact with neither ``-o`` nor
``--out-dir``/``-odir`` to stdout, so an upstream ``multimod_compile``
link shape carrying no ``-o`` (``T13727g``: ``src-exe/AltMain.hs``
with ``-main-is AltMain.alt_main``) would stream the whole JAR into
the testsuite driver's diagnostic capture.  The output name is the
``dropExtension`` of the main module's *actual* source path in the
pinned frontend's resolved module graph (upstream
``guessOutputFile``, ``GHC.Driver.Make``) -- never a filename guess:
explicit source filenames need not match their declared modules
(``Lib.hs`` declaring ``Lib``, ``App.hs`` declaring ``Main``), and
the main module may be discovered transitively via ``-i``.  This
module therefore synthesizes no ``-o`` and parses no Haskell; on
exactly the no-``-o`` executable link lane (no
``-o``/``-odir``/``--out-dir``) it appends the private trigger
``--testsuite-implicit-output``, which only this adapter may
generate.  GhcdMain's ``--make`` boot-app door consumes the trigger,
captures through the graph-reporting mode, and names (and guards)
the output from the graph's main source path before writing
anything.  Compile-only lanes invent no output and no trigger, an
explicit ``-o`` rides verbatim with no trigger, and the raw
dump/emit and production pipe doors are untouched -- in particular
no ``-o -`` is ever synthesized (an explicit ``-o -`` keeps the
pre-existing flag-like refusal on this adapter door).  A trigger
arriving inside forwarded argv refuses here: it is generated,
never accepted.

Exact ``-no-hs-main`` rides only on the compile-only ``-c`` lane
(explicit or synthesized, never the ``-fno-code`` session lane):
upstream ``multimod_compile{,_fail}`` shapes (``impexp``, ``Over*``,
``THPutDoc*``, ``T6018fail``) carry it with ``-c`` and no ``-o``,
where the pinned session's ``Opt_NoHsMain`` beside ``NoLink``
needs no ``Main`` and creates no link node.  GhcdMain's ``--make``
parser admits it mode-locally (never via the generic
``frontendFlag`` whitelist, so the direct ``--target=jvm``,
``--run`` and Backpack doors keep refusing it) and records it in
``ccFrontendFlags`` for the capture session, which prepends
``-no-link``.  Link/``--entry`` argv, the ``-fno-code`` lane, the
Backpack door and foreign (``.c``/serialized) roots refuse it here;
glued spellings (``--no-hs-main``, ``-no-hs-main=x``) refuse as
unsupported.  The checked-C companion path is unchanged: a ``.c``
root never reaches this lane.

Joined CPP macro tokens (``-DNAME[=value]`` / ``-UNAME``, one argv
token each) ride verbatim and in argv order on the Haskell-source
``--make`` lanes to GhcdMain's ``frontendFlag`` whitelist
(``cppDefineFlag``), whose ``ccFrontendFlags`` reach the pinned
session's Cpp phase (upstream ``driver:T12752pass`` carries
``-DSHOULD_PASS=1`` beside ``-Wcpp-undef``).  Admission mirrors the
intersection of the adapter's ``_CPP_DEFINE_RE`` grammar and
GhcdMain's ``cppDefineFlag``/``validMacroIdent`` exactly: C-identifier
names, a nonempty ``-D`` value with no blank/control/DEL bytes, and
no ``=`` payload on ``-U``.  Bare ``-D``/``-U`` and every pair
spelling refuse here (pinned ``AnySuffix`` consumes no separate
token), as does any such token beside a non-Haskell root; the
Backpack door keeps refusing them unchanged.

Exact ``+RTS`` … ``-RTS`` compiler brackets ride verbatim and in
argv order to the unified native executable, whose own Haskell RTS
consumes them exactly as stock ``ghc`` consumes them before
``main`` -- this translator
never re-parses the payload: payload words are never source roots,
never the ``-c``/``--make``/``-o``/``--backpack`` selectors, and
never silently discarded (see Note [Production RTS bracket
forwarding] in ``production_argv``).  Only the exact marker words
qualify; glued spellings (``+RTS-M1G``, ``-RTSx``) and payload words
carrying NUL/CR/LF (or empty/non-string words) refuse here, and an
unclosed opener claims to end of argv exactly like the consuming
RTS -- refusing only where an adapter-generated trigger appended
after the forwarded flags would be swallowed as payload.  A stray
exact ``-RTS`` rides verbatim (the consuming RTS ignores it).
The terminator words ``--RTS``/``--`` refuse anywhere inside a
bracket (and outside one, below): the consuming RTS checks them
before bracket mode and ends RTS processing, so every following
word would become hidden program argv for GhcdMain instead of
payload here -- there is no faithful forwarding for that shape.
Exact ``-keep-hi-files``/``-no-keep-hi-files`` (and the pinned
singular ``-keep-hi-file``/``-no-keep-hi-file`` spellings) forward
verbatim in argv order, never stripped (see ``_KEEP_HI_EXACT``):
GhcdMain's parsers take the last toggle as the retention decision
for the public ``.hi`` files it writes under ``-hidir`` and the
public ``.hi-boot`` files it publishes on the boot lane, exactly
like pinned GHC's ``Opt_KeepHiFiles`` clean rule.  The toggles
never enter the frontend flags, so the private interface cache
downstream is untouched.  On a bare ``-c`` lane (no user ``--make``)
the synthesized ``--make`` prefix is omitted so the retention toggle
keeps its upstream OneShot meaning (pinned ``ghc/Main.hs``: every
non-``DoMake`` mode is ``OneShot``; the manager-only clean flush in
``GHC.Driver.Make`` never runs) -- except beside ``-fno-code``, whose
door (``noCodeDispatch``) engages only on the exact production
``--make`` prefix, so that lane always keeps it; a bare ``-c``
``.hs-boot`` root likewise omits it even without a toggle, while
``-fno-code`` beside a boot root keeps the prefix and refuses
downstream on the no-code door.  A bare ``-c`` single ``.hs`` root
(no custom output, no ``-fno-code``, no identity flags) likewise
omits it, with or without a published ``.hi-boot`` beside the
source: stock OneShot reads interfaces, never dependency sources
(Roles12/T9204 steps 2-3 with a sibling), and prints failures
with command-line DynFlags only, so file pragmas/extensions
(``-fprint-explicit-kinds``, ``LinearTypes``, ``NoStarIsType``)
never leak into diagnostics (T14887/T19361/T19627) while the
same flags on the command line still apply; every other shape
keeps it.
A bare ``-c`` single ``.lhs`` root (same narrow exclusions, no
sibling required) likewise omits it: stock OneShot prints a
failed literate preprocessor bare, with no location, while the
synthesized ``--make`` lane prints the enveloped ``file:1:1``
form; every other shape keeps it.

Plain explicit ``--make`` with no ``-o`` (superseding the argv303
synthesized-``-c`` contract): when the input named ``--make`` and
carries no ``-c``, no ``-fno-code``, no ``-o``, no ``--entry`` /
``-main-is``, no ``-no-hs-main``, no ``-this-unit-id``, no
``-this-package-name``/``-reexported-module``/``-hidden-module``, no
``-odir``/``--out-dir``, and only Haskell roots, this adapter
instead emits ``--entry main`` plus the private trigger
``--testsuite-auto-link`` -- never a synthesized ``-c``, never a
synthesized ``-v1``, and no ``--testsuite-implicit-output``.
GhcdMain's boot-app door applies the same production
preconditions as the implicit-output lane, runs the one pinned
GHC graph, links the actual executable when the graph's root is
``Main`` and takes the real per-root no-link path when there is
no ``Main``; link progress is GHC's own, emitted only after a
successful publish.  User verbosity is preserved verbatim
(including ``-v0``; last level wins downstream) and no level is
synthesized on this lane.  Explicit ``--make -no-link`` uses the
compile-only graph even for Main.  The one admitted identity
exception is the adapter's sole-unit MHU elaboration (private
``_mhu_sole_auto_link`` knob, set only there): a single frozen
unit carrying ``-this-unit-id`` and/or ``-this-package-name``
and none of the other exclusions takes this same auto-link lane,
so the one pinned graph links its ``Main`` (implicit output from
the main source path) or takes the per-root no-link path, and
packaging admits the synthetic root only when the selected unit
equals the captured, declaring-document, entry-record and
manifest units.  Retained shapes include explicit ``-c``, ``-fno-code``, explicit
``-o``, ``-main-is`` or explicit ``--entry`` (still link, with the
implicit-output trigger when no ``-o``/``-odir``/``--out-dir``),
``-no-hs-main``, ``-this-unit-id``,
``-this-package-name``/``-reexported-module``/``-hidden-module``,
``-odir``/``--out-dir``, a bare
root with no ``--make``, and non-Haskell roots.  A trigger
arriving inside forwarded argv refuses here: it is generated,
never accepted.  The remaining synthesized-``-c`` shapes (bare
root, retained exclusions above) keep the argv303 ``-v1``
insertion: when the input named ``--make``, the lane is not
``-fno-code``, and the user passed no verbosity level, one
``-v1`` follows the synthesized ``-c``.

The one non-``--make`` production shape is the Backpack
typecheck-only door (see ``_production_backpack_argv``): it rides
the same production prefix (boot jar validated above and
re-checked in GhcdMain), with no ``--entry``/``-o``. Compile/run
Backpack shapes refuse here; ``-fno-code`` is never injected.
"""

from __future__ import annotations

import hashlib
import json
import os
import re
import stat
from pathlib import Path

# GhcdMain frontendFlag whitelist beyond -X<Name> (parseMakeOpts).
_FRONTEND_F = frozenset({
    "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
    "-funbox-small-strict-fields",
    "-haddock", "-ddump-parsed",
    "-ddump-types", "-ddump-json",
    "-ddump-deriv", "-ddump-dmdanal", "-ddump-ds",
    "-ddump-exitify", "-ddump-parsed-ast", "-ddump-prep",
    "-ddump-rn", "-ddump-rn-ast", "-ddump-rule-firings",
    "-ddump-rule-rewrites", "-ddump-cmm-from-stg", "-ddump-rules", "-ddump-spec",
    "-ddump-splices", "-ddump-tc", "-ddump-tc-ast",
    "-ddump-to-file", "-ddump-simpl", "-dsuppress-all", "-dsuppress-uniques",
    "-dno-typeable-binds",
    # T23492: GHC writes real .hie files (Opt_WriteHie) in-session.
    "-fwrite-ide-info", "-fno-write-ide-info",
    # Pinned-GHC boolean DynFlags (Session flagSpec, -f/-fno- forms):
    # hie005 validates the .hie Opt_WriteHie just wrote
    # (Opt_ValidateHie); T15592b/T20363_show_co print explicit
    # foralls/coercions; T24625 keeps ASSERTs (-fno-ignore-asserts);
    # T22611 polymorphic specialisation; T14815 -fforce-recomp;
    # multipleHomeUnits -fhide-source-paths.
    "-fvalidate-ide-info", "-fno-validate-ide-info",
    "-fprint-explicit-foralls", "-fno-print-explicit-foralls",
    "-fprint-explicit-coercions", "-fno-print-explicit-coercions",
    "-fignore-asserts", "-fno-ignore-asserts",
    "-fpolymorphic-specialisation", "-fno-polymorphic-specialisation",
    "-fforce-recomp", "-fno-force-recomp",
    "-fhide-source-paths", "-fno-hide-source-paths",
    # The no-argument hole-fit switch removes the display limit.
    # Its numeric counterpart takes an operand and is parsed separately by GHC.
    "-fdiagnostics-show-caret", "-fprint-explicit-kinds",
    "-fprint-typechecker-elaboration", "-fdefer-type-errors",
    "-fno-max-valid-hole-fits", "-fno-show-error-context",
    "-dsuppress-unfoldings",
    # Exact diagnostic and type-printing toggles. Preserve command-line
    # order since later options can override typed-hole deferral.
    "-funclutter-valid-hole-fits", "-fsort-by-subsumption-hole-fits",
    "-fno-max-refinement-hole-fits", "-fabstract-refinement-hole-fits",
    "-fdefer-typed-holes", "-fno-defer-typed-holes",
    "-fdefer-out-of-scope-variables", "-fdefer-diagnostics",
    "-fenable-th-splice-warnings", "-fprint-explicit-runtime-reps",
    "-fprint-expanded-synonyms", "-fprint-equality-relations",
    # Exact prim-bounds toggles (CheckBounds rows): both spellings
    # ride verbatim and in order; GhcdMain's last-wins fold over
    # ccFrontendFlags decides the in-JAR marker (see GhcdMain
    # Note [Prim-bounds marker verdict]). Neither spelling is a
    # code-mode selector: beside -fno-code they stay on the
    # typecheck-only lane and bake no marker there.
    "-fcheck-prim-bounds", "-fno-check-prim-bounds",
    # Front205: exact pinned-frontend no-operand spellings the adapter
    # already forwards (Session.hs flagSpec / make_ord_flag in GHC
    # 9.14.1). -cpp is LangExt.Cpp via the frontend's own Cpp phase;
    # -funoptimized-core-for-interpreter rides beside
    # -fcheck-prim-bounds on CheckBoundsOK. Exact spellings only, in
    # argv order; unevidenced polarities/payloads refuse below.
    "-cpp", "-funoptimized-core-for-interpreter",
    "-dlint", "-dlinear-core-lint", "-dkeep-comments",
    # T24870: Session.hs ``make_ord_flag`` NoArg beside ``-dcmm-lint``
    # (adapter _LINT_FLAGS); sole consumer is the StgToCmm tag-check
    # config, past this door's pre-Cmm handoff, so it rides verbatim
    # inert here and for real on the qualified lane.
    "-dtag-inference-checks",
    "-dsuppress-ticks", "-dsuppress-idinfo",
    "-funbox-strict-fields", "-fspecialise-aggressively",
    "-fno-full-laziness", "-fexpose-all-unfoldings",
    "-fno-worker-wrapper", "-fpedantic-bottoms", "-floopification",
    # diag218: exact pinned-frontend spellings the adapter already
    # forwards in args217 (Session.hs make_ord_flag/flagSpec in GHC
    # 9.14.1).  -dppr-debug/-ddump-hie are dump flags enriching the
    # pinned session's own output; -fomit/-fno-omit-interface-pragmas
    # and -fworker-wrapper-cbv are Core-pipeline flagSpec toggles
    # acting before the JSTG handoff; -fno-version-macros gates the
    # frontend Cpp version macros; -ddebug-output is the positive
    # polarity of the always-flag -dno-debug-output (last wins, in
    # argv order); -fprint-error-index-links=always is the exact
    # sibling of the always-flag =never; -ferror-spans is the
    # Opt_ErrorSpans diagnostic-span toggle (not a -fdiagnostics*
    # spelling).  Unevidenced polarities/payloads refuse below.
    "-dppr-debug", "-ddump-hie", "-fno-version-macros",
    "-fomit-interface-pragmas", "-fno-omit-interface-pragmas",
    "-fworker-wrapper-cbv", "-ddebug-output",
    "-fprint-error-index-links=always", "-ferror-spans",
    # Exact pinned-GHC 9.14.1 flagSpec spellings the
    # adapter forwards (Session.hs; --show-options lists both
    # polarities): Core-pipeline toggles acting before the JSTG
    # handoff, plus the paired diagnostics renderers the pinned
    # frontend itself honors. Ride verbatim in argv order; the
    # bounded -freduction-depth=<n> form sits below.
    "-ffull-laziness",
    "-flocal-float-out-top-level", "-fno-local-float-out-top-level",
    "-fsolve-constant-dicts", "-fno-solve-constant-dicts",
    "-fno-dicts-strict",
    "-fkeep-auto-rules", "-fno-keep-auto-rules",
    "-fignore-interface-pragmas", "-fno-ignore-interface-pragmas",
    "-fno-print-explicit-kinds",
    "-fdiagnostics-color=always",
    "-fdiagnostics-as-json", "-fno-diagnostics-as-json",
    # Flags8 spellings the adapter forwards, exact only.
    # -fomit-yields/-fwrite-if-simplified-core (both polarities)
    # are inert on this backend and stay refused; -ddump-json
    # (deprecated make_dep_flag) rides verbatim in _FRONTEND_F
    # above: its goldens carry the pinned deprecation warning.
    "-ffloat-in", "-fno-float-in",
    "-fliberate-case", "-fno-liberate-case",
    "-fstatic-argument-transformation",
    "-fno-static-argument-transformation",
    "-fno-safe-haskell", "-fcatch-nonexhaustive-cases", "-fno-catch-nonexhaustive-cases",
    "-no-haddock",
    "-ddump-full-laziness", "-ddump-float-in", "-ddump-liberate-case",
    "-ddump-static-argument-transformation",
    "-ddump-rn-trace", "-ddump-if-trace", "-ddump-tc-trace",
})
# -freduction-depth=<n>: pinned Session.hs intSuffix spelling;
# the adapter _REDUCTION_DEPTH_RE grammar (1..9 decimal digits).
# Bare, signed, non-decimal and overlong payloads refuse here.
_REDUCTION_DEPTH_RE = re.compile(r"-freduction-depth=[0-9]{1,9}\Z")
# -fmax-pmcheck-models=<n>: pinned Session.hs intSuffix spelling;
# the adapter _MAX_PMCHECK_MODELS_RE grammar (1..9 decimal
# digits, 0 disables model enumeration). Bare, signed,
# non-decimal and overlong payloads refuse here.
_MAX_PMCHECK_MODELS_RE = re.compile(r"-fmax-pmcheck-models=[0-9]{1,9}\Z")
# -frefinement-level-hole-fits=<decimal> (typecheck refinement rows):
# the adapter _REFINEMENT_LEVEL_RE grammar (GHC intSuffix
# -frefinement-level-hole-fits=2); bare, glued, signed and
# non-decimal forms refuse here.
_REFINEMENT_LEVEL_RE = re.compile(r"-frefinement-level-hole-fits=[0-9]+\Z")
# Note [lflags205 numeric frontend operands]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The pinned Session.hs registers -dppr-cols and -dunique-increment
# as IntSuffix (CmdLine parseInt/reads) and -dinitial-unique as
# Word64Suffix (parseWord64). The production door mirrors the
# adapter dialect for -dppr-cols in = or joined spelling,
# both unique seeds = only, decimal payloads -- and rides each
# admitted token verbatim, in argv order, so GHC's own last-wins
# parse applies it. Sign follows the downstream type: signed
# decimal for the two Int operands, unsigned decimal only for the
# Word64 seed (a sign there is not a Word64 reads spelling GHC can
# own). Payloads must also fit the type: GHC's reads wraps on
# overflow, so an out-of-range or very-long-digit payload refuses
# here fail-closed instead of riding to a wrapped DynFlags value.
# Bound comparison is on the zero-stripped magnitude, so leading
# zeros never decide it and no huge int is ever constructed.
_INT64_MAX_DIGITS = "9223372036854775807"
_INT64_MIN_MAGNITUDE_DIGITS = "9223372036854775808"
_WORD64_MAX_DIGITS = "18446744073709551615"
_SIGNED_DECIMAL_RE = re.compile(r"[+-]?[0-9]+\Z")
_UNSIGNED_DECIMAL_RE = re.compile(r"[0-9]+\Z")


def _magnitude_in_range(digits: str, bound_digits: str) -> bool:
    magnitude = digits.lstrip("0")
    if not magnitude:
        return True
    return len(magnitude) < len(bound_digits) or (
        len(magnitude) == len(bound_digits) and magnitude <= bound_digits)


def _signed_int64_payload(payload: str) -> bool:
    if _SIGNED_DECIMAL_RE.fullmatch(payload) is None:
        return False
    if payload.startswith("-"):
        return _magnitude_in_range(payload[1:], _INT64_MIN_MAGNITUDE_DIGITS)
    return _magnitude_in_range(payload.lstrip("+"), _INT64_MAX_DIGITS)


def _word64_payload(payload: str) -> bool:
    return (not payload.startswith(("+", "-"))
            and _UNSIGNED_DECIMAL_RE.fullmatch(payload) is not None
            and _magnitude_in_range(payload, _WORD64_MAX_DIGITS))


def _full_period_increment(payload: str) -> bool:
    # GHC genSym masks the counter to a power-of-two range. An odd
    # step preserves the full period, including reverse traversal.
    return _signed_int64_payload(payload) and payload[-1] in "13579"


_NUMERIC_OPERAND_PREFIXES = (
    ("-dppr-cols=", _signed_int64_payload),
    ("-dppr-cols", _signed_int64_payload),
    ("-dppr-user-length=", _signed_int64_payload),
    ("-dppr-user-length", _signed_int64_payload),
    ("-dunique-increment=", _full_period_increment),
    ("-dinitial-unique=", _word64_payload),
)


def _numeric_operand_flag(token: str) -> bool:
    for prefix, payload_ok in _NUMERIC_OPERAND_PREFIXES:
        if token.startswith(prefix):
            return payload_ok(token[len(prefix):])
    return False


# Note [diag218 SepArg check operands]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned Session.hs registers -dinline-check and -drule-check as
# SepArg (CmdLine.hs processOneArg/arg_ok): only the exact bare
# token matches, and it consumes the NEXT argv token unconditionally
# as its operand string (a glued -dinline-check=foo/-dinline-checkfoo
# spelling is not this flag at all; a trailing bare token is GHC's
# "missing argument" error, pinned by driver T9776).  The adapter
# forwards the bare token without consuming the operand, so the
# operand word (foo in driver:inline-check, m in simplCore T22317)
# arrives here as the following token and must be claimed as the
# operand -- never as a source root.  Admission is the proven-safe
# envelope only: an ASCII identifier-prefix word (the downstream
# consumers are prefix/pattern matches over occurrence and rule
# names), never dash-led (a following flag is never eaten as the
# operand), never a dotted/dashed source-shaped word, never empty
# or whitespace-carrying.  Both tokens ride verbatim, in argv order,
# on every lane; GhcdMain's make parser claims the same pair.
_CHECK_PAIR_FLAGS = ("-dinline-check", "-drule-check")
_CHECK_OPERAND_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_']*\Z")


def _check_pair_operand(value: object, token: str) -> str:
    if not isinstance(value, str):
        raise _fail(value, f"{token} needs a string operand")
    _check_word(value)
    if _CHECK_OPERAND_RE.fullmatch(value) is None:
        raise _fail(value, f"{token} needs an identifier-prefix operand "
                           "(never missing, flag-led, or source-shaped)")
    return value


_PACKAGE_RE = re.compile(r"[A-Za-z0-9][A-Za-z0-9._+-]*\Z")
# Adapter package-renaming grammar (_PACKAGE_SUFFIX_RE in
# ghc_testsuite_compiler_adapter.py), mirrored exactly for the
# production --make door only: optional exact lowercase ``with``,
# balanced parens, comma-separated dotted uppercase-led module
# items (primes included) with optional exact lowercase ``as``
# aliases, no trailing comma.  The bare head of a renaming value
# must name a boot unit of the adapter's -package lane universe
# (_W266_BOOT_PACKAGES / GhcdMain trustBootPackages); arbitrary or
# versioned heads refuse at this door, never reach the pinned
# frontend.  Semantic validation (unknown modules, duplicate
# aliases) stays with pinned GHC's parseDynamicFlags, which
# receives the full spelling as one -package argument.
_PACKAGE_UNIT_PREFIX_RE = re.compile(r"[^ ()]+")
_PACKAGE_MOD = r"[A-Z][A-Za-z0-9_']*(\.[A-Z][A-Za-z0-9_']*)*"
_PACKAGE_ITEM = _PACKAGE_MOD + "( +as +" + _PACKAGE_MOD + ")?"
_PACKAGE_SUFFIX_RE = re.compile(
    r" *(with *)?\( *(" + _PACKAGE_ITEM + r"( *, *" + _PACKAGE_ITEM
    + r")*)? *\)")
_BOOT_PACKAGES = frozenset({
    "jvm-boot", "template-haskell", "bytestring", "ghc-prim", "ghc",
    "ghc-bignum", "stm", "containers", "array", "binary", "deepseq",
    "directory", "exceptions", "filepath", "ghc-boot", "ghc-boot-th",
    "ghc-heap", "ghc-internal", "mtl", "parsec", "pretty", "process",
    "text", "time", "transformers", "unix", "base",
})
# Home-unit identity grammar shared with GhcdMain validThisUnitId:
# the adapter unit-id grammar minus the @-file lead (see Note
# [Goal 0037 -this-unit-id home unit identity] in GhcdMain.hs).
_UNIT_ID_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.+-]*\Z")
# -main-is operand segments, mirroring GhcdMain validMainIsModSeg /
# validMainIsFunSeg (ASCII envelope of the adapter's _MAIN_IS_RE):
# module segments are upper-led alphanumerics/underscore; the final
# segment is a lower/underscore-led variable (primes allowed) or an
# upper-led module (whose entry function defaults to ``main``).
_MAIN_IS_MOD_SEG_RE = re.compile(r"[A-Z][A-Za-z0-9_]*\Z")
_MAIN_IS_FUN_SEG_RE = re.compile(r"[a-z_][A-Za-z0-9_']*\Z")
_EXTENSION_RE = re.compile(r"-X(No)?[A-Z][A-Za-z0-9_]*\Z")
# Joined CPP define/undef tokens, the intersection of the adapter's
# _CPP_DEFINE_RE grammar and GhcdMain's cppDefineFlag/validMacroIdent:
# ``-D<name>`` / ``-D<name>=<value>`` (nonempty value, every byte
# past space except DEL, exactly GhcdMain's ``c > ' ' && c /= '\127'``)
# and ``-U<name>`` (no ``=`` payload, which GhcdMain rejects even
# though the adapter grammar alone admits it).  Names are C macro
# identifiers.  Bare/pair spellings (``-D`` / ``-D NAME``) consume no
# separate token in pinned Session.hs (``AnySuffix``) and refuse.
_CPP_NAME_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_]*\Z")


def _cpp_define_token(token: str) -> bool:
    if token.startswith("-D"):
        name, sep, val = token[2:].partition("=")
        if _CPP_NAME_RE.fullmatch(name) is None:
            return False
        return not sep or (bool(val) and all(
            ord(c) > 32 and ord(c) != 127 for c in val))
    if token.startswith("-U"):
        return _CPP_NAME_RE.fullmatch(token[2:]) is not None
    return False


_JOBS_RE = re.compile(r"-j([0-9]+)?\Z")
_MODULE_RE = re.compile(r"[A-Z][A-Za-z0-9_]*(\.[A-Z][A-Za-z0-9_]*)*\Z")
# Literal extensionless source stem (e.g. rn017): one safe path
# component only -- no dot, slash, or leading hyphen/dot -- so the
# candidate stays literally under a cwd/-i directory.
_STEM_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_-]*\Z")
_BAD_CHARS = "\0\r\n"
# DEFAULT_COMPILER_ALWAYS_FLAGS (run_upstream_runtests.py), verbatim:
# lint/output-stability driver flags the frontend owns, never dropped.
_ALWAYS_FLAGS = frozenset({
    "-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways",
    "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations",
    "-fshow-warning-groups", "-fdiagnostics-color=never",
    "-fno-diagnostics-show-caret", "-fprint-error-index-links=never",
    "-Werror=compat", "-dno-debug-output",
})


# Note [Native switches on a JVM make invocation]
# The graph-colouring switch selects the register allocator in CmmToAsm.
# Object retention controls deletion of native link inputs. This JVM
# path stops before Cmm and links from module archives, so both
# polarities of the keep-o toggle are inert at this door, exactly as
# the adapter already forwards them. Neither option consumes an
# operand. Match them exactly so malformed options still fail closed.
_JVM_INERT_EXACT = frozenset({
    "-fregs-graph", "-keep-o-files", "-no-keep-o-files",
})


# Pinned ``-i``-led registrations that are not the ``-i`` OptPrefix
# import path (Session.hs: ``"i"`` OptPrefix ``addImportPath``;
# ``"interactive-print"``/``"ignore-package"`` HasArg;
# ``"include-pkg-deps"``/``"include-cpp-deps"`` NoArg ghc flags;
# ``"ignore-dot-ghci"`` NoArg ghci flag).  CmdLine ``findArg``
# prefers the longest ``arg_ok`` match, so those spellings are
# those flags -- never glued ``-i<path>`` -- and this door does
# not admit them: refuse strictly instead of swallowing their
# operand (or a following bare ``-i`` reset) as an include
# directory.  Exact NoArg spellings only: a glued suffix fails
# ``arg_ok`` for NoArg and falls back to the genuine ``-i``
# OptPrefix path, exactly as pinned.  The exact
# ``-ignore-package`` space pair is admitted only on the regular
# compile-only lane in ``production_argv`` below (explicit ``-c``
# or ``-fno-code``, checked boot-unit gate, verbatim real
# spelling); link/auto-link shapes and glued/``=`` forms reach
# this refusal.
_I_LED_NOARG_EXACT = frozenset({
    "-ignore-dot-ghci", "-include-pkg-deps", "-include-cpp-deps",
})
_I_LED_HASARG_PREFIXES = ("-interactive-print", "-ignore-package")


# Note [Keep-hi retention is not inert at this door]
# Pinned GHC defaults ``Opt_KeepHiFiles`` on and puts ``ml_hi_file``
# on the clean list when ``-no-keep-hi-files`` unsets it
# (Pipeline.hs, ``compileOne``), so the public interface file is
# deleted after compilation.  GhcdMain writes public ``.hi`` files
# under ``-hidir`` and publishes genuine ``.hi-boot`` files on the
# explicit boot lane, so stripping the toggle here would leave a
# public file stock deletes.  Forward every exact spelling
# (plural plus the pinned singular ``make_ord_flag`` aliases)
# verbatim and let GhcdMain apply last-wins retention; glued
# ``=x``/suffix spellings still refuse as unsupported below.
_KEEP_HI_EXACT = frozenset({
    "-keep-hi-files", "-keep-hi-file",
    "-no-keep-hi-files", "-no-keep-hi-file",
})


def _fail(token: object, why: str) -> ValueError:
    return ValueError(f"production_argv: {why}: {token!r}")


# Note [Shared strict exe-ghc layout validator]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The Python runner/wrapper boundaries accept exactly two unified
# exe locations: the development ``<root>/stage1/ghc`` and a real
# installed ``PREFIX/bin/ghc`` whose adjacent
# ``PREFIX/libexec/ghc-jvm`` tree is complete (mirroring
# ``GHC.Driver.InstalledLayout`` + ``scripts/install_unified.sh``).
# Any other ``.../bin/ghc`` (``/bin/ghc``, a custom tree) is an
# unverified executable and refuses.  The only permitted symlink
# below the prefix is ``lib`` itself (the pinned libdir link);
# every other checked component must be a real file/directory, so
# a symlinked ``libexec``/``boot.jar``/``rts-classes``/``deps``/
# ``nativedir``/``licenses`` escaping the prefix refuses.  Pinned
# digests are enforced as available: bcprov against the frozen
# 1.83 SHA-256 and every native asset against ``native.json``.
BCPROV_PINNED_SHA256 = (
    "82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb")
INSTALLED_ENV_KEYS = (
    "GHC_JVM_GHC_LIBDIR", "GHC_JVM_PRODUCTION_BOOT_JAR",
    "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
    "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")
_NATIVE_PLATFORMS = frozenset({"darwin64", "linux-aarch64", "linux-x86_64"})


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _lstat(path: Path, label: str) -> os.stat_result:
    try:
        return path.lstat()
    except OSError as exc:
        raise ValueError(
            f"installed-layout: {label} cannot inspect {path}: {exc}") from exc


def _require_real_dir(path: Path, label: str) -> None:
    info = _lstat(path, label)
    if stat.S_ISLNK(info.st_mode):
        raise ValueError(f"installed-layout: {label} is a symbolic "
                         f"link: {path}")
    if not stat.S_ISDIR(info.st_mode):
        raise ValueError(f"installed-layout: {label} is not a "
                         f"directory: {path}")


def _require_real_nonempty_file(path: Path, label: str) -> None:
    info = _lstat(path, label)
    if stat.S_ISLNK(info.st_mode) or not stat.S_ISREG(info.st_mode) \
            or info.st_size <= 0:
        raise ValueError(f"installed-layout: {label} missing, not a "
                         f"non-empty regular file, or a symbolic "
                         f"link: {path}")


def _walk_files(root: Path, label: str) -> list[str]:
    """Relative regular files below ``root``; any symlink refuses."""
    _require_real_dir(root, label)
    found: list[str] = []

    def visit(directory: Path, rel: str) -> None:
        try:
            entries = sorted(os.scandir(directory), key=lambda e: e.name)
        except OSError as exc:
            raise ValueError(f"installed-layout: {label} cannot list "
                             f"{directory}: {exc}") from exc
        for entry in entries:
            child_rel = f"{rel}/{entry.name}" if rel else entry.name
            try:
                if entry.is_symlink():
                    raise ValueError(
                        f"installed-layout: {label} contains a symbolic "
                        f"link: {entry.path}")
                if entry.is_dir(follow_symlinks=False):
                    visit(Path(entry.path), child_rel)
                elif entry.is_file(follow_symlinks=False):
                    found.append(child_rel)
                else:
                    raise ValueError(
                        f"installed-layout: {label} contains a "
                        f"non-regular file: {entry.path}")
            except OSError as exc:
                raise ValueError(f"installed-layout: {label} cannot "
                                 f"inspect {entry.path}: {exc}") from exc

    visit(root, "")
    return found


def _check_native_dir(root: Path) -> None:
    rows = _walk_files(root, "GHC_JVM_NATIVE_DIR")
    try:
        parsed = json.loads((root / "native.json").read_text(
            encoding="utf-8"))
    except (OSError, UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise ValueError(f"installed-layout: native.json unreadable: "
                         f"{exc}") from exc
    if not isinstance(parsed, dict) or set(parsed) != {"schema", "assets"} \
            or parsed.get("schema") != 1 \
            or not isinstance(parsed.get("assets"), list) \
            or not parsed["assets"]:
        raise ValueError("installed-layout: native.json must be schema "
                         "1 with a non-empty assets array")
    paths: list[str] = []
    platforms: set[str] = set()
    for asset in parsed["assets"]:
        if not isinstance(asset, dict) \
                or set(asset) != {"path", "role", "sha256"} \
                or asset.get("role") != "signal" \
                or not isinstance(asset.get("sha256"), str) \
                or re.fullmatch(r"[0-9a-f]{64}", asset["sha256"]) is None \
                or not isinstance(asset.get("path"), str):
            raise ValueError(f"installed-layout: invalid native asset "
                             f"row: {asset!r}")
        parts = asset["path"].split("/")
        if len(parts) != 3 or parts[0] != "native" \
                or parts[1] not in _NATIVE_PLATFORMS \
                or parts[2] in ("", ".", "..") \
                or ".." in parts[2] \
                or re.fullmatch(r"[A-Za-z0-9._-]+", parts[2]) is None:
            raise ValueError(f"installed-layout: invalid native asset "
                             f"path: {asset['path']!r}")
        if parts[1] in platforms or asset["path"] in paths:
            raise ValueError("installed-layout: duplicate native asset "
                             "for platform/path")
        platforms.add(parts[1])
        paths.append(asset["path"])
        target = root / asset["path"]
        _require_real_nonempty_file(target, "native asset")
        if _sha256(target) != asset["sha256"]:
            raise ValueError(f"installed-layout: native asset sha256 "
                             f"mismatch: {asset['path']}")
    if sorted(rows) != sorted(["native.json", *paths]):
        raise ValueError("installed-layout: GHC_JVM_NATIVE_DIR contains "
                         "files outside native.json")


def installed_prefix_layout(resolved_exe: Path) -> dict[str, Path]:
    """Validate a resolved ``PREFIX/bin/ghc``; return its env paths.

    ``resolved_exe`` must already be canonical (symlinks resolved):
    the prefix is judged at the real executable, never through a
    link.  Raises ``ValueError`` on any incomplete/mismatched pin.
    """
    exe = Path(resolved_exe)
    if exe.name != "ghc" or exe.parent.name != "bin" or exe.parent.parent == exe.parent:
        raise ValueError(f"installed-layout: not PREFIX/bin/ghc: {exe}")
    prefix = exe.parent.parent
    if str(prefix) in ("", ".") or prefix == Path(prefix.anchor):
        raise ValueError(f"installed-layout: unverified executable "
                         f"at filesystem root: {exe}")
    _require_real_nonempty_file(exe, "installed-ghc")
    if not os.access(exe, os.X_OK):
        raise ValueError(f"installed-layout: installed-ghc is not "
                         f"executable: {exe}")
    _require_real_dir(prefix / "bin", "bin")
    _require_real_dir(prefix / "libexec", "libexec")
    root = prefix / "libexec" / "ghc-jvm"
    _require_real_dir(root, "installation root")
    _require_real_dir(root / "deps", "deps")
    # lib is the one permitted link (pinned libdir); its target must
    # carry a non-empty settings file and a real package database.
    lib = root / "lib"
    lib_info = _lstat(lib, "GHC_JVM_GHC_LIBDIR")
    if not stat.S_ISLNK(lib_info.st_mode) and not stat.S_ISDIR(lib_info.st_mode):
        raise ValueError(f"installed-layout: GHC_JVM_GHC_LIBDIR is not "
                         f"a directory: {lib}")
    if not lib.is_dir():
        raise ValueError(f"installed-layout: GHC_JVM_GHC_LIBDIR does "
                         f"not resolve to a directory: {lib}")
    _require_real_nonempty_file(lib / "settings", "GHC_JVM_GHC_LIBDIR")
    pkgdb = lib / "package.conf.d"
    if not pkgdb.is_dir():
        raise ValueError(f"installed-layout: package.conf.d missing: "
                         f"{pkgdb}")
    if not any(p.is_file() for p in pkgdb.rglob("*")):
        raise ValueError(f"installed-layout: package.conf.d is empty: "
                         f"{pkgdb}")
    boot = root / "boot.jar"
    _require_real_nonempty_file(boot, "GHC_JVM_PRODUCTION_BOOT_JAR")
    rts_files = _walk_files(root / "rts-classes", "GHC_JVM_RTS_CLASSES")
    if not rts_files:
        raise ValueError("installed-layout: GHC_JVM_RTS_CLASSES is empty")
    for rel in rts_files:
        path = root / "rts-classes" / rel
        _require_real_nonempty_file(path, "RTS class")
        with path.open("rb") as stream:
            if stream.read(4) != b"\xca\xfe\xba\xbe":
                raise ValueError(f"installed-layout: GHC_JVM_RTS_CLASSES "
                                 f"missing class header in {rel}")
    if "ghcjvm/rts/JarMain.class" not in rts_files:
        raise ValueError("installed-layout: GHC_JVM_RTS_CLASSES lacks "
                         "JarMain.class")
    bcprov = root / "deps" / "bcprov-jdk18on-1.83.jar"
    _require_real_nonempty_file(bcprov, "GHC_JVM_BCPROV_JAR")
    if _sha256(bcprov) != BCPROV_PINNED_SHA256:
        raise ValueError("installed-layout: GHC_JVM_BCPROV_JAR SHA-256 "
                         "does not match pinned bcprov 1.83")
    _check_native_dir(root / "nativedir")
    if not _walk_files(root / "licenses", "GHC_JVM_LICENSES_DIR"):
        raise ValueError("installed-layout: GHC_JVM_LICENSES_DIR "
                         "contributes no files")
    return {
        "GHC_JVM_GHC_LIBDIR": lib,
        "GHC_JVM_PRODUCTION_BOOT_JAR": boot,
        "GHC_JVM_RTS_CLASSES": root / "rts-classes",
        "GHC_JVM_BCPROV_JAR": bcprov,
        "GHC_JVM_NATIVE_DIR": root / "nativedir",
        "GHC_JVM_LICENSES_DIR": root / "licenses",
    }


def _validate_merged_boot(prefix_boot: Path, merged_raw: object,
                          closure_raw: object) -> None:
    """Exact merged-boot exception for the installed prefix (fail closed).

    Accepts ``merged_raw`` alongside a validated installed prefix only
    when ``GHC_JVM_EXTRA_CLOSURE_JAR`` (``closure_raw``) is set and the
    merged archive's entries are byte-for-byte the exact nonoverlapping
    union of the prefix ``boot.jar`` and that closure archive.  Both
    inputs are read with ``production_boot_closure._read_archive`` and
    checked with ``validate_link_manifests`` (each input and the union);
    the merged candidate itself must pass ``_verify_candidate`` against
    the union, so entry names, STORED shape and bytes all match the
    deterministic combined archive pixel's closure lane produces.
    Raises ``ValueError`` on every refusal.
    """
    import zipfile
    if not isinstance(closure_raw, str) or not closure_raw.strip() \
            or any(c in closure_raw for c in "\0\r\n") \
            or not Path(closure_raw).is_absolute():
        raise ValueError("GHC_JVM_EXTRA_CLOSURE_JAR is not set to an "
                         "absolute jar path")
    if not isinstance(merged_raw, str) or not merged_raw.strip() \
            or any(c in merged_raw for c in "\0\r\n") \
            or not Path(merged_raw).is_absolute():
        raise ValueError(f"merged boot jar is not an absolute path: "
                         f"{merged_raw!r}")
    try:
        import production_boot_closure as pbc
    except ImportError:
        import sys
        sibling = str(Path(__file__).resolve().parent)
        if sibling not in sys.path:
            sys.path.insert(0, sibling)
        import production_boot_closure as pbc
    boot_path, merged_path = Path(prefix_boot), Path(merged_raw)
    closure_path = Path(closure_raw)
    keys = (boot_path.resolve(), closure_path.resolve(),
            merged_path.resolve())
    if len(set(keys)) != 3:
        raise ValueError("boot, closure and merged archives must be "
                         "three distinct files")
    boot_entries = pbc._read_archive("boot", boot_path)
    closure_entries = pbc._read_archive("closure", closure_path)
    overlap = sorted(set(boot_entries) & set(closure_entries))
    if overlap:
        raise ValueError(f"boot/closure entries overlap at "
                         f"{overlap[0]!r} ({len(overlap)} paths)")
    pbc.validate_link_manifests(boot_entries, "installed boot archive", allow_distinct_unit_modules=True)
    pbc.validate_link_manifests(closure_entries, "extra closure archive", allow_distinct_unit_modules=True)
    union = {**boot_entries, **closure_entries}
    pbc.validate_link_manifests(union, "merged boot/closure archive", allow_distinct_unit_modules=True)
    merged_entries = pbc._read_archive("merged boot", merged_path)
    if merged_entries != union:
        raise ValueError("merged boot entries are not the exact "
                         "byte-for-byte union of installed boot.jar "
                         "and the extra closure jar")
    try:
        pbc._verify_candidate(merged_path, union)
    except (ValueError, OSError, zipfile.BadZipFile,
            zipfile.LargeZipFile, RuntimeError) as exc:
        raise ValueError(f"merged boot candidate does not verify "
                         f"against the exact union: {exc}") from exc


def classify_exe_ghc(resolved_exe: Path) -> str:
    """``stage1``/``installed`` for a resolved exe, else ``ValueError``."""
    exe = Path(resolved_exe)
    if exe.name != "ghc":
        raise ValueError(f"exe-ghc: executable must be named ghc: {exe}")
    if exe.parent.name == "stage1":
        return "stage1"
    if exe.parent.name == "bin":
        installed_prefix_layout(exe)
        return "installed"
    raise ValueError(f"exe-ghc: unverified executable location "
                     f"(want <root>/stage1/ghc or PREFIX/bin/ghc): {exe}")


def validated_exe_ghc(resolved_exe: Path, lexical_kind: str,
                      env) -> tuple[str, dict[str, Path] | None]:
    """One strict exe-ghc validation: classify + layout + env match.

    ``resolved_exe`` must already be canonical; ``lexical_kind`` is the
    caller's spelling (``stage1``/``installed``) the resolved location
    must agree with.  An installed exe's layout (and its pinned
    digests) is hashed exactly once.  Any set companion in ``env``
    must canonicalize to the validated prefix asset, except the sole
    merged-boot lane in ``_validate_merged_boot`` (boot jar only,
    closure env set, exact nonoverlapping union verified).  Returns
    ``(kind, assets)`` with ``assets`` ``None`` on the stage1 route;
    raises ``ValueError`` on every refusal.  Callers that may run
    without this module keep only their stage1-only missing-module
    guard and must never call this for an installed exe.
    """
    exe = Path(resolved_exe)
    if exe.name != "ghc":
        raise ValueError(f"exe-ghc: executable must be named ghc: {exe}")
    if exe.parent.name == "stage1":
        kind, assets = "stage1", None
    elif exe.parent.name == "bin":
        kind, assets = "installed", installed_prefix_layout(exe)
    else:
        raise ValueError(f"exe-ghc: unverified executable location "
                         f"(want <root>/stage1/ghc or PREFIX/bin/ghc): {exe}")
    if kind != lexical_kind:
        raise ValueError(f"{exe} resolves to a {kind} exe; symlink "
                         f"escape from the {lexical_kind} spelling refuses")
    if assets is not None:
        for key in INSTALLED_ENV_KEYS:
            raw_value = env.get(key, "")
            if raw_value is None or (isinstance(raw_value, str)
                                     and not raw_value.strip()):
                continue
            try:
                matches = isinstance(raw_value, str) \
                    and "\0" not in raw_value and "\r" not in raw_value \
                    and "\n" not in raw_value \
                    and Path(raw_value).is_absolute() \
                    and Path(raw_value).resolve() == assets[key].resolve()
            except (OSError, RuntimeError):
                matches = False
            if not matches:
                # Sole exception: the production boot jar may name the
                # exact merged (installed boot + extra closure) archive
                # pixel's closure lane publishes, iff the closure env
                # is set and the union verifies byte-for-byte.  Every
                # other key, and every unverified merged jar, keeps the
                # mixed-roots refusal below.
                if key == "GHC_JVM_PRODUCTION_BOOT_JAR":
                    try:
                        _validate_merged_boot(
                            assets[key], raw_value,
                            env.get("GHC_JVM_EXTRA_CLOSURE_JAR", ""))
                    except ValueError:
                        pass
                    else:
                        continue
                raise ValueError(f"{key}={raw_value!r} must match the "
                                 f"installed prefix asset {assets[key]} "
                                 "(mixed roots refuse)")
    return kind, assets


def _check_word(token: str) -> None:
    if not isinstance(token, str) or not token \
            or any(c in token for c in _BAD_CHARS):
        raise _fail(token, "empty or control-carrying token")


def _check_dir_value(value: str, token: str) -> None:
    if not isinstance(value, str):
        raise _fail(value, "non-string directory value")
    _check_word(value)
    if value.startswith("-"):
        raise _fail(value, "directory value must not be flag-like")


def _resolve_module_root(name: str, include_dirs: list[str],
                         working_dir: str | None = None, *,
                         cwd_first: bool = False) -> str | None:
    """First ``<dir>/<Mod/Path>.hs`` (then ``.lhs``) over ``-i`` dirs
    in argv order, then the cwd -- GhcdMain ``resolveMakeImport``.
    A literal stem has no dot, so it passes through unchanged.

    With ``cwd_first`` (MHU unit-file bare-``-i`` reset only), probe
    the pinned ``guessTargetId`` order first: the un-offset literal
    ``<name>.hs``/``.lhs`` in the process cwd -- never offset by
    ``-working-dir`` and never a process chdir -- returning the
    literal spelling; on a miss fall through to the order below.
    The probe spelling is literal (``Sub.A.hs`` for module
    ``Sub.A``), exactly as pinned ``guessTargetId`` probes the
    target id as given; the dot-to-slash conversion is Finder-only
    and applies solely to the include-dir search below.  The flag
    is private to this translator: no synthetic ``-i.`` token is
    emitted, so GhcdMain's dependency search is untouched.

    With an effective ``-working-dir`` (last wins, collected over
    the whole argv exactly as the pinned session's final
    ``DynFlags`` are), relative search dirs -- the implicit ``.``
    included -- are offset once for the existence check, absolute
    dirs are not (pinned ``augmentByWorkingDirectory`` offsets
    relative paths only; ``Finder`` ``augmentImports`` mirrors
    it).  The returned spelling stays un-offset so GhcdMain
    offsets the root exactly once; a candidate resolving outside
    the invocation directory (symlink escape) refuses."""
    rel = name.replace(".", "/")
    if cwd_first:
        for ext in (".hs", ".lhs"):
            cand = Path(f"{name}{ext}")
            if cand.is_file():
                if working_dir is not None:
                    try:
                        resolved = cand.resolve(strict=True)
                        cwd = Path.cwd().resolve(strict=True)
                    except (OSError, RuntimeError) as exc:
                        raise _fail(name, "cannot resolve root under "
                                    "-working-dir: " + str(exc)) from exc
                    if resolved != cwd and cwd not in resolved.parents:
                        raise _fail(name, "root resolves outside the "
                                    "invocation directory (symlink "
                                    "escape through -working-dir)")
                return str(cand)
    dirs: list[str] = []
    for d in [*include_dirs, "."]:
        if d not in dirs:
            dirs.append(d)
    for d in dirs:
        search = Path(d)
        if working_dir is not None and not search.is_absolute():
            search = Path(working_dir) / search
        for ext in (".hs", ".lhs"):
            cand = search / f"{rel}{ext}"
            if cand.is_file():
                if working_dir is not None:
                    try:
                        resolved = cand.resolve(strict=True)
                        cwd = Path.cwd().resolve(strict=True)
                    except (OSError, RuntimeError) as exc:
                        raise _fail(name, "cannot resolve root under "
                                    "-working-dir: " + str(exc)) from exc
                    if resolved != cwd and cwd not in resolved.parents:
                        raise _fail(name, "root resolves outside the "
                                    "invocation directory (symlink "
                                    "escape through -working-dir)")
                return str(Path(d) / f"{rel}{ext}")
    return None


# -working-dir operand grammar, mirroring the adapter's
# _is_working_dir_value exactly: nonempty relative path, each
# component [A-Za-z0-9_][A-Za-z0-9_.-]* (so "."/".."/empty/dash-led/
# absolute/whitespace/NUL/backslash/tilde/colon shapes all refuse).
_WORKDIR_COMPONENT_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.\-]*\Z")


def _working_dir_value(value: object, token: str) -> str:
    if not isinstance(value, str):
        raise _fail(value, "-working-dir needs a string value")
    _check_word(value)
    if value.startswith("-") or value.startswith("/") \
            or any(c.isspace() for c in value) \
            or any(_WORKDIR_COMPONENT_RE.fullmatch(part) is None
                   for part in value.split("/")):
        raise _fail(token, "unsupported -working-dir value (need a "
                           "relative directory like src or a/b)")
    return value


def _wd_actual(working_dir: str, path: str) -> Path:
    p = Path(path)
    return p if p.is_absolute() else Path(working_dir) / p


def _check_inside_cwd(cwd: Path, resolved: Path, token: object,
                      what: str) -> None:
    if resolved != cwd and cwd not in resolved.parents:
        raise _fail(token, what + " resolves outside the invocation "
                    "directory (symlink escape through -working-dir)")


def _guard_dir_under_wd(cwd: Path, actual: Path, token: object,
                        what: str) -> None:
    try:
        is_dir = actual.is_dir()
    except OSError as exc:
        raise _fail(token, what + " is inaccessible under "
                    "-working-dir: " + str(exc)) from exc
    if not is_dir:
        raise _fail(token, what + " does not name an existing "
                    "directory under -working-dir: " + str(actual))
    try:
        resolved = actual.resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise _fail(token, "cannot resolve " + what + " under "
                    "-working-dir: " + str(exc)) from exc
    _check_inside_cwd(cwd, resolved, token, what)


def _guard_file_under_wd(cwd: Path, actual: Path, token: object,
                         what: str) -> None:
    # Escape check only: a non-strict resolve still follows every
    # existing symlink component (working-dir, subdirs, the root
    # file itself) and normalises traversal, so an escape refuses
    # here; a merely missing root keeps the downstream capture
    # refusal exactly as before.
    try:
        resolved = actual.resolve(strict=False)
    except (OSError, RuntimeError) as exc:
        raise _fail(token, "cannot resolve " + what + " under "
                    "-working-dir: " + str(exc)) from exc
    _check_inside_cwd(cwd, resolved, token, what)


def _guard_working_dirs(working_dir: str,
                        include_dirs: list[str]) -> Path:
    """Validate the effective working-dir and every ``-i`` dir by
    their actual (offset-once) paths: each must name an existing
    directory resolving inside the invocation directory.  Invalid,
    dangling, inaccessible, or escaping directories refuse here,
    deterministically, before any root resolution or access."""
    try:
        cwd = Path.cwd().resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise _fail(working_dir, "cannot resolve the invocation "
                    "directory: " + str(exc)) from exc
    _guard_dir_under_wd(cwd, Path(working_dir), working_dir,
                        "-working-dir")
    for d in include_dirs:
        _guard_dir_under_wd(cwd, _wd_actual(working_dir, d), d,
                            "include directory")
    return cwd


def _guard_working_dir_sources(cwd: Path, working_dir: str,
                               sources: list[str]) -> None:
    """Validate every explicit (and bare-resolved) root by its
    actual path under the effective working-dir."""
    for s in sources:
        _guard_file_under_wd(cwd, _wd_actual(working_dir, s), s, "root")


def _unit_id_value(value: object, token: str) -> str:
    # Exactly one surrounding quote pair (the literal upstream
    # T22424 spelling ``-this-unit-id="me"`` reaching argv without
    # shell expansion) is stripped; every other quoting, and any
    # payload outside the ASCII unit-id grammar, refuses
    # fail-closed.  The canonical bare value is re-emitted, never
    # the quoted form.
    if not isinstance(value, str):
        raise _fail(value, "-this-unit-id needs a string value")
    _check_word(value)
    if len(value) >= 2 and value.startswith('"') and value.endswith('"'):
        value = value[1:-1]
    if _UNIT_ID_RE.fullmatch(value) is None:
        raise _fail(token, "unsupported -this-unit-id value "
                           "(need a unit id like main, me, or unit-1.0)")
    return value


# -reexported-module operand grammar, mirroring the adapter's
# _REEXPORTED_MODULE_RE (_PACKAGE_MOD): dotted uppercase-led
# module segments, primes allowed in every segment.  The pinned
# parser also accepts ``Mod as Alias`` (Session.hs
# parseReexportedModule); the adapter refuses that spelling, so
# this door refuses it too -- never a partial ride.
_REEXPORTED_MODULE_RE = re.compile(
    r"[A-Z][A-Za-z0-9_']*(\.[A-Z][A-Za-z0-9_']*)*\Z")


def _this_package_name_value(value: object, token: str) -> str:
    # Home-unit package name (MHU unit files): the _UNIT_ID_RE
    # grammar exactly as the adapter validates it (no @ lead, no
    # quote stripping -- that canonicalization is T22424's
    # -this-unit-id spelling only).  Missing/empty/flag-led/
    # whitespace-carrying/@-led values refuse fail-closed.
    if not isinstance(value, str):
        raise _fail(value, "-this-package-name needs a string value")
    _check_word(value)
    if value.startswith("-") or any(c.isspace() for c in value):
        raise _fail(value, "-this-package-name value must not be "
                           "flag-like or whitespace-carrying")
    if _UNIT_ID_RE.fullmatch(value) is None:
        raise _fail(token, "unsupported -this-package-name value "
                           "(need a package name like p1 or unit-1)")
    return value


def _reexported_module_value(value: object, token: str) -> str:
    # One reexported module (adapter _REEXPORTED_MODULE_RE):
    # dotted uppercase-led segments only.  Lowercase-led paths,
    # empty segments, ``as`` renamings and whitespace refuse.
    if not isinstance(value, str):
        raise _fail(value, "-reexported-module needs a string value")
    _check_word(value)
    if value.startswith("-") or any(c.isspace() for c in value):
        raise _fail(value, "-reexported-module value must not be "
                           "flag-like or whitespace-carrying")
    if _REEXPORTED_MODULE_RE.fullmatch(value) is None:
        raise _fail(token, "unsupported -reexported-module value "
                           "(need a dotted module like Data.Text)")
    return value


# -hidden-module operand grammar: exactly _REEXPORTED_MODULE_RE.
# Pinned addHiddenModule is mkModuleName only (Session.hs), with
# no Mod-as-Alias renaming parser, so the adapter grammar refuses
# that spelling here too -- never a partial ride.
_HIDDEN_MODULE_RE = _REEXPORTED_MODULE_RE


def _hidden_module_value(value: object, token: str) -> str:
    # One hidden module: dotted uppercase-led segments only.
    # Missing/empty/flag-led/whitespace/lowercase/renaming values
    # refuse fail-closed, mirroring _reexported_module_value.
    if not isinstance(value, str):
        raise _fail(value, "-hidden-module needs a string value")
    _check_word(value)
    if value.startswith("-") or any(c.isspace() for c in value):
        raise _fail(value, "-hidden-module value must not be "
                           "flag-like or whitespace-carrying")
    if _HIDDEN_MODULE_RE.fullmatch(value) is None:
        raise _fail(token, "unsupported -hidden-module value "
                           "(need a dotted module like Data.Text)")
    return value


def _main_is_value(value: object, token: str) -> str:
    # General -main-is operand (see module docstring): dotted
    # segments, every parent an upper-led module segment, the final
    # segment a variable or a module -- exactly GhcdMain's
    # validMainIs shape, so nothing refused here could be accepted
    # downstream and nothing admitted here is re-shaped.  Missing,
    # empty, flag-led and whitespace-carrying values refuse
    # explicitly; the value is claimed by the flag and is never a
    # source/path root.
    if not isinstance(value, str):
        raise _fail(value, "-main-is needs a string value")
    _check_word(value)
    if value.startswith("-") or any(c.isspace() for c in value):
        raise _fail(value, "-main-is value must not be flag-like or "
                           "whitespace-carrying")
    segments = value.split(".")
    if not all(_MAIN_IS_MOD_SEG_RE.fullmatch(seg) for seg in segments[:-1]) \
            or not (_MAIN_IS_FUN_SEG_RE.fullmatch(segments[-1])
                    or _MAIN_IS_MOD_SEG_RE.fullmatch(segments[-1])):
        raise _fail(value, "invalid -main-is value (need a module, "
                           "a bare function, or Module.function)")
    return value


def _package_name(value: str, token: str) -> str:
    # GhcdMain validPkgName bare grammar, shared by the doors that
    # stay bare-only: Backpack, -trust/-distrust.
    _check_word(value)
    if _PACKAGE_RE.fullmatch(value) is None:
        raise _fail(token, "unsupported package value (renaming suffixes "
                           "are unsupported on this lane)")
    return value


def _renaming_package_name(value: str, token: str) -> str:
    # Production --make door only: a bare unit (existing grammar,
    # any head) or a boot-unit head with the adapter's exact
    # renaming suffix.  The full spelling is preserved verbatim as
    # one argument for the pinned frontend; a malformed suffix or
    # an unverified/versioned head refuses here, and NUL/CR/LF/TAB
    # smuggling refuses exactly as in the adapter.
    _check_word(value)
    if "\t" in value:
        raise _fail(token, "unsupported package value")
    prefix = _PACKAGE_UNIT_PREFIX_RE.match(value)
    if prefix is None:
        raise _fail(token, "unsupported package value")
    head, tail = prefix.group(0), value[prefix.end():]
    if not tail:
        return _package_name(value, token)
    if head not in _BOOT_PACKAGES \
            or _PACKAGE_SUFFIX_RE.fullmatch(tail) is None:
        raise _fail(token, "unsupported package value")
    return value


# Joined -rtsopts modes (adapter Note [rtsopt150 malformed joined
# -rtsopts mode diagnostic]): the supported make-lane payloads and
# the misspelt payloads ride verbatim so GhcdMain's make door (and
# the pinned session behind it) owns the mode -- a misspelling can
# never compile, it only reaches GHC's own diagnostic. The valid
# but unsupported `all` mode and every unsafe payload (empty,
# digit/`=`/whitespace-carrying) keep refusing here.
_RTSOPTS_MODE_RE = re.compile(r"[A-Za-z]+\Z")
_RTSOPTS_UNSUPPORTED = "all"


def _rtsopts_mode_token(token: str) -> bool:
    if not token.startswith("-rtsopts="):
        return False
    payload = token[len("-rtsopts="):]
    return payload != _RTSOPTS_UNSUPPORTED \
        and _RTSOPTS_MODE_RE.fullmatch(payload) is not None


# Note [Baked RTS options on the link lane]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``-with-rtsopts`` (pinned ``HasArg setRtsOpts``, last-wins) names
# the defaults baked into the produced executable; the matching
# ``-rtsopts`` policy spellings above (bare means ``all``, joined
# modes as admitted) ride in argv order beside it, also last-wins,
# with ``some`` the pinned default when only a payload is named.
# GhcdMain's real linked route encodes the pair as the GHCRTS1 row;
# this door only forwards, ``=``-joined, on that lane and refuses
# it on compile-only argv.  Payload grammar mirrors the wire row:
# at most 16384 bytes of HT / ASCII 32..126, spaces preserved, a
# nonempty payload never blank (empty alone is policy-only).
_WITH_RTSOPTS_MAX = 16384


def _with_rtsopts_payload(payload: object, token: str) -> str:
    if not isinstance(payload, str):
        raise _fail(payload, "-with-rtsopts value must be a string")
    if len(payload) > _WITH_RTSOPTS_MAX:
        raise _fail(token, "-with-rtsopts payload exceeds 16384 bytes")
    if any(c != "\t" and not " " <= c <= "~" for c in payload):
        raise _fail(token, "-with-rtsopts payload must be HT or ASCII "
                    "32..126 (no control/non-ASCII smuggling)")
    if payload and not payload.strip(" \t"):
        raise _fail(token, "-with-rtsopts payload must not be blank")
    return payload


def _outside_rts_brackets(argv: list[object], needle: str) -> bool:
    """True when ``needle`` occurs outside any ``+RTS`` bracket.

    Mirrors the bracket claim in ``production_argv`` and the
    consuming RTS (``setupRtsFlags``): an exact ``+RTS`` opener
    claims every following word (nested openers included) to the
    next exact ``-RTS`` or to end of argv, and the terminator
    words ``--RTS``/``--`` are checked before bracket mode, so
    once either appears every remaining word is program argv --
    never a door selector here.
    """
    inside = False
    done = False
    for tok in argv:
        if done:
            continue
        if tok in ("--RTS", "--"):
            done = True
            inside = False
            continue
        if inside:
            if tok == "-RTS":
                inside = False
            continue
        if tok == "+RTS":
            inside = True
        elif tok == needle:
            return True
    return False


def _production_backpack_argv(argv: list[str], boot: Path) -> list[str]:
    """Production argv for the typecheck-only Backpack door.

    Note [Back121 Backpack typecheck-only production argv]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    Only backpack shape with a production lane: head
    ``--backpack``, bare ``<stem>.bkp``, one space-form
    ``-outputdir <stem>.out``, one ``-fno-code``, no ``-o``/
    ``--make``/``-c``/second positional. Emits the validated
    production prefix GhcdMain strips and re-validates
    (``loadBootJarIndex``) before the bare door -- no bare-door
    bypass. Every remaining token must be an approved spelling
    (``_FRONTEND_F``/``_ALWAYS_FLAGS``/``-X``/warning grammar, exact
    ``-O`` levels, ``-fwrite-interface``, ``-hide-all-packages``,
    bounded ``-package`` operands) -- the same grammar GhcdMain's
    ``backpackDispatch`` re-checks directly, so a direct production
    argv cannot smuggle tool/program/mode flags (``-fplugin``,
    ``-pgmF``, ``-F``, ``-optP``, ``-ghci-script``, ``-package-env``,
    ``-package-db``, ``-i``, ``-unit``/``-main-is``, ``-x``) either.
    """
    # Note [Backpack concrete production argv]: three shapes ride --
    # typecheck (-fno-code, no -o), concrete compile (neither), and
    # run (-o <stem>, no -fno-code; upstream emits ``-o`` ahead of
    # ``--backpack``). Compile/run shapes carry no -fno-code: the
    # pinned doBackpack graph compiles concrete units for real and
    # GhcdMain lowers the captured STG to JVM jars. -fno-code with
    # -o, duplicate -o, and non-bare -o values refuse fail-closed.
    leading_out = None
    work = list(argv)
    _lead_opt: list[str] = []
    while work and work[0] in ("-O", "-O0", "-O1", "-O2"):
        _lead_opt.append(work.pop(0))
    if len(work) >= 2 and work[0] == "-o":
        leading_out = work[1]
        if not isinstance(leading_out, str) or not leading_out or "/" in leading_out \
                or leading_out.startswith("-"):
            raise _fail(leading_out, "-o needs one bare output name")
        work = work[2:]
    if work.count("--backpack") != 1 or not work or work[0] != "--backpack":
        raise _fail("--backpack", "must head the Backpack lane")
    if len(work) < 2:
        raise _fail(work, "--backpack needs one <stem>.bkp recipe")
    recipe = work[1]
    argv = work
    _check_word(recipe)
    if not recipe.endswith(".bkp"):
        raise _fail(recipe, "Backpack recipe must be a bare <stem>.bkp")
    stem = recipe[:-4]
    preserved: list[str] = []
    fno_code_seen = outputdir_seen = False
    output_seen = leading_out
    index = 2
    while index < len(argv):
        token = argv[index]
        if not isinstance(token, str):
            raise _fail(token, "non-string argv token")
        _check_word(token)
        if token == "-outputdir":
            index += 1
            if outputdir_seen or index >= len(argv) \
                    or argv[index] != stem + ".out":
                raise _fail(token, "-outputdir needs exactly one <stem>.out value")
            outputdir_seen = True
        elif token == "-fno-code":
            if fno_code_seen:
                raise _fail(token, "duplicate -fno-code")
            fno_code_seen = True
        elif token == "-o":
            index += 1
            if output_seen is not None or index >= len(argv):
                raise _fail(token, "duplicate -o on the Backpack lane")
            _out = argv[index]
            if not _out or "/" in _out or _out.startswith("-"):
                raise _fail(_out, "-o needs one bare output name")
            output_seen = _out
        elif token in ("-O", "-O0", "-O1", "-O2", "-fwrite-interface",
                       "-hide-all-packages", "-v0", "-w"):
            preserved.append(token)
        elif token in _CHECK_PAIR_FLAGS:
            # See Note [diag218 SepArg check operands]: claim the
            # next token as the SepArg operand, verbatim pair.
            index += 1
            if index >= len(argv):
                raise _fail(token, f"{token} needs an operand value")
            preserved.extend([token, _check_pair_operand(argv[index], token)])
        elif token in _FRONTEND_F or token in _ALWAYS_FLAGS \
                or _EXTENSION_RE.fullmatch(token) \
                or _REFINEMENT_LEVEL_RE.fullmatch(token) \
                or _REDUCTION_DEPTH_RE.fullmatch(token) \
                or _MAX_PMCHECK_MODELS_RE.fullmatch(token) \
                or _numeric_operand_flag(token):
            preserved.append(token)
        elif token.startswith(("-W", "-fwarn-", "-fno-warn-")):
            # Same shared warning grammar as the --make door below.
            from ghc_testsuite_compiler_adapter import is_frontend_warning
            if not is_frontend_warning(token):
                raise _fail(token, "unsupported flag for the production --backpack door")
            preserved.append(token)
        elif token == "-package":
            index += 1
            if index >= len(argv):
                raise _fail(token, "-package needs a value")
            preserved.extend([token, _package_name(argv[index], token)])
        elif token.startswith("-package="):
            preserved.append(token[:9] + _package_name(token[9:], token))
        elif token.startswith("-"):
            raise _fail(token, "unsupported flag for the production --backpack door")
        else:
            raise _fail(token, "second positional on the --backpack door")
        index += 1
    if "/" in stem or _STEM_RE.fullmatch(stem) is None:
        raise _fail(recipe, "Backpack recipe must be a bare <stem>.bkp in the invocation directory")
    if not outputdir_seen:
        raise _fail(argv, "Backpack lane needs -outputdir <stem>.out")
    if fno_code_seen and output_seen is not None:
        raise _fail("-o", "-fno-code cannot ride a Backpack -o link shape")
    if output_seen is not None and (output_seen in (".", "..", recipe, stem + ".out")
                                    or output_seen.endswith(".bkp")
                                    or "\\" in output_seen):
        raise _fail(output_seen, "-o needs one safe bare output name")
    emitted: list[str] = []
    if fno_code_seen:
        emitted.append("-fno-code")
    if output_seen is not None:
        emitted.extend(["-o", output_seen])
    return ["--backpack", "--target=jvm", "--rts-abi=production", "--boot-jar", str(boot),
            recipe, "-outputdir", stem + ".out", *emitted, *_lead_opt, *preserved]


# Note [MHU compile-only same-session graph argv]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Private ``_mhu_units`` knob (adapter only): the adapter has
# already read each ``-unit @<file>``, expanded nested response
# files and validated duplicate ids / cycles with GHC's exact
# diagnostics.  This door re-validates every frozen token at the
# point of translation -- tools, plugins, output paths, response
# files and private package databases never ride -- and emits ONE
# compile-only production argv carrying each unit's tokens verbatim
# between private begin/end markers.  GhcdMain collects the groups
# and GHC.Driver.MstgCapture freezes them again into its private
# scratch before calling pinned ``initMulti``: no user unit file is
# ever opened by the production compiler, and no per-unit
# invocation (hence no renumbered progress) exists on this lane.
# ``-package-id`` operands must name a sibling home unit of this
# lane or a boot package under the renaming grammar above.
_MHU_BEGIN = "--ghc-jvm-mhu-unit-begin"
_MHU_END = "--ghc-jvm-mhu-unit-end"
_MHU_OUTER_PAIR_FLAGS = frozenset({
    "--target", "--backend", "--boot-jar", "--rts-abi"})
_MHU_REFUSE_EXACT = frozenset({
    "-fno-code", "-main-is", "-x", "-package-db", "--package-db",
    "-clear-package-db", "-package-conf", "-package-env",
    "-global-package-db", "-no-global-package-db", "-user-package-db",
    "-no-user-package-db", "--global-package-db", "--user-package-db",
    "--no-global-package-db", "--no-user-package-db",
    "-outputdir", "-odir", "--odir", "--out-dir", "--stem",
    "-hidir", "-stubdir", "-dumpdir", "-tmpdir", "-hiedir",
    "--entry", "-unit", "-I", "-optP"})
_MHU_REFUSE_PREFIXES = (
    "-plugin-package", "-clear-package-db", "-package-conf",
    "-package-env", "-global-package-db", "-no-global-package-db",
    "-user-package-db", "-no-user-package-db", "--global-package-db",
    "--user-package-db", "--no-global-package-db",
    "--no-user-package-db", "-package-db", "--package-db", "-pgm",
    "-fplugin", "--plugin", "-unit", "-base-unit-id")
_MHU_REEXPORT_RE = re.compile(
    _PACKAGE_MOD + r"( +as +" + _PACKAGE_MOD + r")?\Z")
_MHU_VERBOSITY_RE = re.compile(r"-v[0-9]+\Z")
# Conservative bounded unit grammar (see Note [MHU compile-only
# same-session graph argv]): the ONLY flag spellings a frozen unit
# may carry into initMulti.  Pair flags take a separate operand or
# the exact ``flag=value`` form with identical validation; glued
# no-``=`` pair spellings refuse.  ``-I``/``-optP`` are attached-only
# (pinned Prefix); bare ``-i`` is the pinned reset (no operand).
# ``-package-name``/``-base-unit-id``/``-ignore-package``/
# ``-haddock-opts`` are absent by design: no maintained upstream
# MHU compile test needs them, and ``-package-name`` would alias
# home-unit identity outside sibling detection.
_MHU_UNIT_PAIR_FLAGS = frozenset({
    "-this-unit-id", "-this-package-name", "-package", "-package-id",
    "-hide-package", "-trust", "-distrust", "-reexported-module",
    "-hidden-module", "-working-dir"})
_MHU_UNIT_NOARG_FLAGS = frozenset({
    "-i", "-fhide-source-paths", "-hide-all-packages", "-Wall",
    "-Werror", "-Wmissing-home-modules"})
_MHU_UNIT_I_REFUSE_PREFIXES = (
    "-interactive-print", "-ignore-package", "-include-pkg-deps",
    "-include-cpp-deps", "-ignore-dot-ghci")
_MHU_MODULE_RE = re.compile(_PACKAGE_MOD + r"\Z")
# Pinned parsePackageFlag suffixes: ``(with Mod as Mod, ...)`` and
# the adapter's ``with (Mod as Mod, ...)`` spelling, both exact.
_MHU_SUFFIX_RE = re.compile(
    r" *(with +)?\( *(" + _PACKAGE_ITEM + r"( *, *" + _PACKAGE_ITEM
    + r")*) *\)\Z| *\( *(with +)(" + _PACKAGE_ITEM
    + r"( *, *" + _PACKAGE_ITEM + r")*) *\)\Z")


def _mhu_sibling_ids(units) -> set:
    # Explicit -this-unit-id spellings (pair or = form); a unit with
    # none defaults to pinned GHC's "main".  A malformed value is
    # skipped here only because _mhu_scan refuses that same token
    # before anything is forwarded -- never a silent ride.
    ids = set()
    for toks in units:
        found = None
        index = 0
        while index < len(toks):
            tok = toks[index]
            value = None
            if tok == "-this-unit-id" and index + 1 < len(toks):
                value = toks[index + 1]; index += 1
            elif isinstance(tok, str) and tok.startswith("-this-unit-id="):
                value = tok[len("-this-unit-id="):]
            if value is not None:
                try:
                    found = _unit_id_value(value, tok)
                except ValueError:
                    found = None
            index += 1
        ids.add(found if found is not None else "main")
    return ids


def _mhu_check_head(value, token, heads, what) -> None:
    _check_word(value)
    if "\t" in value or value in heads:
        if value in heads:
            return
        raise _fail(value, what + " value refused")
    prefix = _PACKAGE_UNIT_PREFIX_RE.match(value)
    if prefix is not None and prefix.group(0) in heads \
            and prefix.end() < len(value) \
            and _MHU_SUFFIX_RE.fullmatch(value[prefix.end():]) is not None:
        return
    raise _fail(value, what + " must name a sibling home unit "
                "or a boot package on the MHU lane")


def _mhu_check_package_id(value, token, sibling_ids) -> None:
    _mhu_check_head(value, token,
                    set(sibling_ids) | set(_BOOT_PACKAGES), "-package-id")


def _mhu_check_package(value, token) -> None:
    _mhu_check_head(value, token, set(_BOOT_PACKAGES), "-package")


def _mhu_unit_operand(flag, value, token, sibling_ids) -> None:
    if flag == "-this-unit-id":
        _unit_id_value(value, token)
    elif flag == "-this-package-name":
        _this_package_name_value(value, token)
    elif flag == "-package-id":
        _mhu_check_package_id(value, token, sibling_ids)
    elif flag == "-package":
        _mhu_check_package(value, token)
    elif flag in ("-hide-package", "-trust", "-distrust"):
        if _package_name(value, token) not in _BOOT_PACKAGES:
            raise _fail(value, flag + " value must name a boot package")
    elif flag == "-reexported-module":
        if _MHU_REEXPORT_RE.fullmatch(value) is None:
            raise _fail(value, "unsupported -reexported-module "
                        "value (need a module or 'Mod as Mod')")
    elif flag == "-hidden-module":
        _hidden_module_value(value, token)
    elif flag == "-working-dir":
        _working_dir_value(value, token)


def _mhu_target_ok(token: str) -> bool:
    for ext in (".hs-boot", ".lhs", ".hs"):
        if token.endswith(ext):
            if token.startswith(("-", "@", "/")) or len(token) <= len(ext):
                return False
            parts = token.split("/")
            return all(p not in ("", "..") for p in parts)
    return _MHU_MODULE_RE.fullmatch(token) is not None


def _mhu_scan_unit(tokens, *, sibling_ids):
    """Strict bounded grammar for one frozen unit; see constants."""
    preserved = []
    targets = 0
    index = 0
    while index < len(tokens):
        token = tokens[index]
        if not isinstance(token, str):
            raise _fail(token, "non-string argv token")
        _check_word(token)
        if token in _MHU_UNIT_NOARG_FLAGS \
                or _MHU_VERBOSITY_RE.fullmatch(token):
            preserved.append(token); index += 1; continue
        if token in _MHU_UNIT_PAIR_FLAGS:
            index += 1
            if index >= len(tokens):
                raise _fail(token, token + " needs a value")
            value = tokens[index]
            _check_word(value)
            if value.startswith("@"):
                raise _fail(value, "MHU frozen tokens take no "
                            "response files")
            _mhu_unit_operand(token, value, token, sibling_ids)
            preserved.extend([token, value]); index += 1; continue
        matched_eq = False
        for flag in _MHU_UNIT_PAIR_FLAGS:
            if token.startswith(flag + "="):
                _mhu_unit_operand(flag, token[len(flag) + 1:],
                                  token, sibling_ids)
                matched_eq = True
                break
        if matched_eq:
            preserved.append(token); index += 1; continue
        if token.startswith(_MHU_UNIT_I_REFUSE_PREFIXES):
            raise _fail(token, "unsupported MHU token (outside the "
                        "bounded unit grammar)")
        if len(token) > 5 and token.startswith("-optP") \
                and token[5] not in ("=", "@"):
            preserved.append(token); index += 1; continue
        if len(token) > 2 and token.startswith("-I") \
                and token[2] != "=" and not token[2:].startswith("@"):
            preserved.append(token); index += 1; continue
        if len(token) > 2 and token.startswith("-i") \
                and token[2] != "=":
            preserved.append(token); index += 1; continue
        if token.startswith(("-", "+", "@")):
            raise _fail(token, "unsupported MHU token (outside the "
                        "bounded unit grammar; unknown flag spells "
                        "never reach initMulti)")
        if not _mhu_target_ok(token):
            raise _fail(token, "MHU unit target must be a Haskell "
                        "source (.hs/.lhs/.hs-boot) or module name")
        targets += 1
        preserved.append(token); index += 1
    if targets == 0:
        raise _fail(tokens, "MHU unit needs at least one Haskell target")
    return preserved


def _mhu_scan(tokens, *, sibling_ids, allow_positional, outer=False):
    """Validate tokens; return (preserved, saw_verbosity_at_flag_pos).

    Outer tokens ride to the GhcdMain make door (its own parser is
    the backstop) apart from the dangerous families refused here;
    unit tokens take the strict grammar above and nothing else
    reaches initMulti.  Verbosity is counted only at flag position
    (never inside a pair operand or a +RTS bracket).
    """
    if not outer:
        return _mhu_scan_unit(tokens, sibling_ids=sibling_ids), False
    preserved = []
    saw_verbosity = False
    index = 0
    while index < len(tokens):
        token = tokens[index]
        if not isinstance(token, str):
            raise _fail(token, "non-string argv token")
        _check_word(token)
        if token == "+RTS":
            preserved.append(token); index += 1
            closed = False
            while index < len(tokens):
                word = tokens[index]
                _check_word(word)
                if word in ("--RTS", "--"):
                    raise _fail(word, "RTS terminator inside a +RTS "
                                "bracket would swallow MHU markers")
                preserved.append(word); index += 1
                if word == "-RTS":
                    closed = True; break
            if not closed:
                raise _fail(token, "unclosed +RTS bracket would swallow "
                            "the MHU unit markers")
            continue
        if token == "-RTS":
            raise _fail(token, "stray -RTS outside a bracket")
        if token.startswith("@"):
            raise _fail(token, "MHU frozen tokens take no response files")
        # Pixel passes this exact flag to the outer session. It disables
        # the user DB and takes no operand. Keep every DB selector and
        # every suffixed spelling out of the frozen unit grammar.
        if token == "-no-user-package-db":
            preserved.append(token)
            index += 1
            continue
        if token.startswith(_MHU_REFUSE_PREFIXES) \
                or token in _MHU_REFUSE_EXACT \
                or any(token.startswith(p + "=")
                       for p in _MHU_REFUSE_EXACT) \
                or (len(token) > 2 and token.startswith("-o")
                    and not token.startswith("-opt")):
            raise _fail(token, "unsupported MHU token (output paths, "
                        "tools, plugins, entry selection and package "
                        "databases refuse)")
        if _MHU_VERBOSITY_RE.fullmatch(token):
            saw_verbosity = True
        if token in _MHU_UNIT_PAIR_FLAGS:
            index += 1
            if index >= len(tokens):
                raise _fail(token, token + " needs a value")
            value = tokens[index]
            _check_word(value)
            if value.startswith("@"):
                raise _fail(value, "MHU frozen tokens take no "
                            "response files")
            _mhu_unit_operand(token, value, token, sibling_ids)
            preserved.extend([token, value]); index += 1; continue
        eq_flag = next((f for f in _MHU_UNIT_PAIR_FLAGS
                        if token.startswith(f + "=")), None)
        if eq_flag is not None:
            _mhu_unit_operand(eq_flag, token[len(eq_flag) + 1:],
                              token, sibling_ids)
            preserved.append(token); index += 1; continue
        if len(token) > 2 and token.startswith("-I") \
                and token[2] != "=":
            preserved.append(token); index += 1; continue
        if not token.startswith("-") and not allow_positional:
            raise _fail(token, "MHU outer argv takes no positional "
                        "sources (units define their own roots)")
        preserved.append(token); index += 1
    return preserved, saw_verbosity



def _production_mhu_argv(outer, boot, units) -> list[str]:
    """One compile-only production argv for a validated MHU lane."""
    if not isinstance(units, (list, tuple)) or not units:
        raise _fail(units, "MHU lane needs at least one unit")
    frozen = []
    for toks in units:
        if not isinstance(toks, (list, tuple)) or not toks:
            raise _fail(toks, "MHU unit needs at least one frozen token")
        frozen.append(list(toks))
    sibling_ids = _mhu_sibling_ids(frozen)
    # Outer door tokens this lane re-emits itself never ride twice.
    stripped = []
    index = 0
    while index < len(outer):
        tok = outer[index]
        if tok in _MHU_OUTER_PAIR_FLAGS:
            index += 2; continue
        if tok.startswith(("--target=", "--backend=", "--boot-jar=",
                           "--rts-abi=")):
            index += 1; continue
        if tok in ("--make", "-c"):
            index += 1; continue
        stripped.append(tok); index += 1
    preserved, saw_verbosity = _mhu_scan(
        stripped, sibling_ids=sibling_ids,
        allow_positional=False, outer=True)
    result = ["--make", "-c", "--target=jvm", "--rts-abi=production",
              "--boot-jar", str(boot)]
    if not saw_verbosity:
        result.append("-v1")
    result += preserved
    for toks in frozen:
        checked, _ = _mhu_scan(toks, sibling_ids=sibling_ids,
                               allow_positional=True)
        result += [_MHU_BEGIN, *checked, _MHU_END]
    return result


def production_argv(forwarded: list[str], boot_jar: Path, *,
                    _mhug_cwd_first: bool = False,
                    _mhu_units=None,
                    _mhu_sole_auto_link: bool = False) -> list[str]:
    """Return production-door argv (no executable) for ``forwarded``.

    Link mode (an explicit ``-o``, ``--entry`` or ``-main-is``
    outside ``-c``) gets ``--entry main``; compile-only gets ``-c``
    and no entry, so GhcdMain stays in library mode.  Plain
    explicit ``--make`` with no ``-o`` and none of the retained
    exclusions (see the module docstring) takes the auto-link
    lane instead: ``--entry main`` plus the private
    ``--testsuite-auto-link`` trigger, no synthesized ``-c`` or
    ``-v1``, and no implicit-output trigger -- GhcdMain's one
    pinned graph links when its root is ``Main`` and otherwise
    takes the real per-root no-link path.  Remaining synthesized
    ``-c`` shapes (no user ``-c``, no ``-fno-code``, no user
    verbosity) also get one ``-v1`` ahead of the forwarded flags.
    ``_mhug_cwd_first`` is the private MHU unit-file knob: set only
    by the adapter when that unit contained a bare ``-i`` reset, it
    gives module roots pinned ``guessTargetId`` cwd-first priority
    inside ``_resolve_module_root``; default ``False`` keeps every
    other caller's root order byte-identical, and nothing synthetic
    is added to the preserved argv.  ``_mhu_sole_auto_link`` is the
    private sole-unit MHU knob (see the module docstring): set only
    by the adapter's MHU elaboration for one frozen unit, it admits
    ``-this-unit-id``/``-this-package-name`` onto the auto-link lane
    (every other retained exclusion still applies); default
    ``False`` keeps the plain lane's exclusions byte-identical.  An explicit ``-o`` is re-emitted verbatim as the
    exact upstream executable path.  A non-auto link lane with no
    ``-o`` and no ``-odir``/``--out-dir`` instead gets the private
    ``--testsuite-implicit-output`` trigger (see the module
    docstring), so GhcdMain names the output from the resolved
    module graph and writes it to that file rather than streaming
    the JAR to stdout.
    """
    boot = Path(boot_jar)
    if not boot.is_absolute() or str(boot) in ("", "."):
        raise _fail(boot_jar, "--boot-jar needs an absolute path")
    if not boot.is_file():
        raise _fail(boot, "missing production boot archive")
    # An installed-prefix boot jar (lexically or after resolution,
    # ``PREFIX/libexec/ghc-jvm/boot.jar``) must ride with the full
    # validated installed layout beside its ``PREFIX/bin/ghc``; a
    # lexical installed spelling resolving elsewhere is a symlink
    # escape.  Any other boot path keeps the historical existence
    # gate (the exe snapshot re-validates its manifest downstream).
    lexical_installed = boot.parent.name == "ghc-jvm" \
        and boot.parent.parent.name == "libexec" and boot.name == "boot.jar"
    try:
        resolved_boot = boot.resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise _fail(boot, f"cannot resolve boot archive: {exc}") from exc
    resolved_installed = resolved_boot.parent.name == "ghc-jvm" \
        and resolved_boot.parent.parent.name == "libexec" \
        and resolved_boot.name == "boot.jar"
    if lexical_installed and not resolved_installed:
        raise _fail(boot, "installed boot.jar spelling resolves "
                    "outside its prefix (symlink escape)")
    if resolved_installed:
        prefix = resolved_boot.parent.parent.parent
        try:
            assets = installed_prefix_layout(prefix / "bin" / "ghc")
        except ValueError as exc:
            raise _fail(boot, str(exc)) from exc
        if assets["GHC_JVM_PRODUCTION_BOOT_JAR"].resolve() != resolved_boot:
            raise _fail(boot, "installed boot.jar does not match the "
                        "validated prefix layout")
    argv = list(forwarded)
    if _mhu_units is not None:
        # See Note [MHU compile-only same-session graph argv] above:
        # the boot archive was validated exactly as on every other
        # production lane; the frozen units ride as marker groups.
        return _production_mhu_argv(argv, boot, _mhu_units)
    # See Note [Back121 Backpack typecheck-only production argv]: the
    # backpack lane re-homes onto its own door, never --make.  A
    # ``--backpack`` word inside an RTS bracket is payload for the
    # consuming RTS, never this door selector (see the bracket note
    # in the scan below).
    if _outside_rts_brackets(argv, "--backpack"):
        return _production_backpack_argv(argv, boot)
    preserved: list[str] = []
    sources: list[str] = []
    boot_sources: list[str] = []
    deferred_trust_error = None
    output = None
    compile_only = False
    asm_seen = cmm_dump_seen = False
    no_code = False
    code_mode = None  # last of "-fobject-code" / byte-code selectors
    byte_token = None
    seen_make = False
    no_link = False
    explicit_hi_retention = False
    seen_verbosity = False
    seen_main_is = False
    main_is_value = None
    seen_this_unit_id = False
    seen_this_package_name = False
    seen_reexported_module = False
    seen_hidden_module = False
    seen_working_dir = False
    working_dir = None
    seen_no_hs_main = False
    seen_ignore_package = False
    seen_cpp_define_token = None
    seen_with_rtsopts = False
    with_rtsopts_token = None
    explicit_main = False
    odir_seen = False
    hidir_seen = False
    outdir_seen = False
    include_dirs: list[str] = []
    module_roots: list[tuple[int, str]] = []
    rts_unclosed = False
    index = 0

    def claim_dir(kind: str, token: str) -> None:
        # GhcdMain refuses -o with --out-dir/-odir (and --out-dir with
        # -odir) on both doors; duplicates fail closed here rather
        # than silently taking GhcdMain's last-wins value.
        nonlocal odir_seen, hidir_seen, outdir_seen
        if kind == "odir":
            if odir_seen:
                raise _fail(token, "duplicate -odir")
            if output is not None or outdir_seen:
                raise _fail(token, "-odir collides with -o/--out-dir")
            odir_seen = True
        elif kind == "outdir":
            if outdir_seen:
                raise _fail(token, "duplicate --out-dir")
            if output is not None or odir_seen:
                raise _fail(token, "--out-dir collides with -o/-odir")
            outdir_seen = True
        else:
            if hidir_seen:
                raise _fail(token, "duplicate -hidir")
            hidir_seen = True

    while index < len(argv):
        token = argv[index]
        if not isinstance(token, str):
            raise _fail(token, "non-string argv token")
        _check_word(token)
        if token == "+RTS":
            # Note [Production RTS bracket forwarding]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Exact opener only: claim verbatim, in argv order,
            # every following word to the next exact ``-RTS`` (an
            # unclosed opener claims to end of argv, exactly like
            # the consuming RTS; nested openers stay payload, an
            # empty bracket rides).  Payload words are appended
            # untouched and never scanned below -- never roots,
            # never ``-c``/``-o``/``--make``/``--backpack`` claims,
            # never dropped -- so the unified native executable's
            # own Haskell RTS consumes the bracket before ``main``
            # exactly as stock ``ghc`` does, caps and the unsafe
            # ``-K`` compiler-stack limit included.  (The pixel
            # warm pool cannot consume a per-request bracket -- its
            # workers' RTS predates the request -- so
            # ``pixel_daemon`` keeps bracketed argv on this cold
            # route; see Note [Compile-time RTS brackets take the
            # cold route] there.)  The refusals are
            # the transport hazards ``_check_word`` already gates
            # (empty/non-string/NUL/CR/LF words) and the terminator
            # words ``--RTS``/``--``: ``setupRtsFlags`` checks them
            # before bracket mode and ends RTS processing, so the
            # words after them would reach GhcdMain as hidden
            # program argv (a smuggled ``-c``/``--make``/root) while
            # this translator still believes they are payload --
            # no faithful forwarding exists, so fail closed.  Glued
            # marker spellings never reach here and refuse as
            # roots/unsupported below.  ``rts_unclosed`` gates the
            # appended-trigger lanes after the scan.
            preserved.append(token)
            index += 1
            closed = False
            while index < len(argv):
                word = argv[index]
                if not isinstance(word, str):
                    raise _fail(word, "non-string RTS bracket word")
                _check_word(word)
                if word in ("--RTS", "--"):
                    raise _fail(word, "RTS terminator inside a +RTS "
                                "bracket would end RTS processing at "
                                "the consuming RTS and turn the "
                                "following words into hidden program "
                                "argv")
                preserved.append(word)
                index += 1
                if word == "-RTS":
                    closed = True
                    break
            rts_unclosed = rts_unclosed or not closed
            continue
        elif token == "-RTS":
            # Stray exact closer with no opener: rides verbatim;
            # the consuming RTS silently ignores it, so refusing
            # here would diverge from stock.
            preserved.append(token)
        elif token in ("--RTS", "--"):
            # Outside any bracket the consuming RTS still checks
            # these first and ends RTS processing, turning every
            # following word into program argv this translator
            # cannot model as compiler flags/roots.  Refuse here
            # (see the bracket note above) instead of falling
            # through to the generic unsupported-flag refusal.
            raise _fail(token, "RTS terminator would end RTS "
                        "processing at the consuming RTS and turn "
                        "the following words into hidden program argv")
        elif token == "--make":
            if seen_make:
                raise _fail(token, "duplicate --make")
            seen_make = True
        elif token == "-c":
            if not compile_only:
                preserved.append(token)
            compile_only = True
        elif token == "-fno-code":
            # Exact spelling only (see module docstring): the
            # typecheck-only lane.  Deduped like -c; the link/entry
            # refusals below treat it as compile-only even without
            # an explicit -c/--make selector surviving translation.
            if not no_code:
                preserved.append(token)
            no_code = True
        elif token == "-fobject-code":
            # Exact compiled-mode selector (see module docstring):
            # preserved verbatim and in order for GhcdMain's make
            # parser; never forwarded as a frontend flag, never
            # dropped.  Post-scan gates refuse it beside ``-fno-code``
            # (any order, as in NativeSession) and off both the
            # executable link lane and explicit ``-c`` (synthesized
            # compile-only / no-link shapes).
            code_mode = "object"
            preserved.append(token)
        elif token in ("-fbyte-code", "-fbyte-code-and-object-code"):
            # Provisional, gated post-scan on the final mode being
            # object (a later -fobject-code), exactly as upstream
            # last-selector-wins; a final byte-code mode refuses.
            # GhcdMain's parser re-checks the same order installed.
            if byte_token is None:
                byte_token = token
            code_mode = "byte"
            preserved.append(token)
        elif token == "-fwrite-interface":
            # Provisional: gated after the scan on -fno-code having
            # been seen anywhere (it may precede -fno-code, as in
            # the multimod -fwrite-interface -fno-code lanes).
            preserved.append(token)
        elif token == "--entry" or token.startswith("--entry="):
            if token == "--entry":
                index += 1
                value = argv[index] if index < len(argv) else None
            else:
                value = token[len("--entry="):]
            if explicit_main or value != "main":
                raise _fail(token, "only one --entry main is supported")
            explicit_main = True
        elif token == "-o":
            index += 1
            if index >= len(argv):
                raise _fail(token, "-o needs a value")
            value = argv[index]
            if not isinstance(value, str):
                raise _fail(value, "non-string -o value")
            _check_word(value)
            if value.startswith("-"):
                raise _fail(value, "-o value must not be flag-like")
            if output is not None:
                raise _fail(token, "duplicate -o")
            if odir_seen or outdir_seen:
                raise _fail(token, "-o collides with -odir/--out-dir")
            output = value
            preserved.extend(["-o", value])
        elif token in ("-odir", "--odir", "-hidir", "--hidir", "--out-dir"):
            index += 1
            if index >= len(argv):
                raise _fail(token, f"{token} needs a value")
            _check_dir_value(argv[index], token)
            kind = ("odir" if token in ("-odir", "--odir")
                    else "outdir" if token == "--out-dir" else "hidir")
            claim_dir(kind, token)
            preserved.extend([token, argv[index]])
        elif token.startswith(("-odir=", "--odir=", "-hidir=",
                                "--hidir=", "--out-dir=")):
            flag, value = token.split("=", 1)
            _check_dir_value(value, token)
            kind = ("odir" if flag in ("-odir", "--odir")
                    else "outdir" if flag == "--out-dir" else "hidir")
            claim_dir(kind, token)
            preserved.append(token)
        elif token.startswith("-odir") and len(token) > 5:
            _check_dir_value(token[5:], token)
            claim_dir("odir", token)
            preserved.append(token)
        elif token.startswith("-hidir") and len(token) > 6:
            _check_dir_value(token[6:], token)
            claim_dir("hidir", token)
            preserved.append(token)
        elif token.startswith("-opt"):
            raise _fail(token, "tool option cannot name an output")
        elif token.startswith("-o") and len(token) > 2:
            if token[2] == "=":
                raise _fail(token, "attached -o= spelling unsupported")
            value = token[2:]
            _check_word(value)
            if value.startswith("-"):
                raise _fail(value, "-o value must not be flag-like")
            if output is not None:
                raise _fail(token, "duplicate -o")
            if odir_seen or outdir_seen:
                raise _fail(token, "-o collides with -odir/--out-dir")
            output = value
            preserved.append(token)
        elif token in ("--target", "--backend", "--entry", "--boot-jar",
                       "--boot-archive") or token.startswith(
                ("--target=", "--backend=", "--entry=", "--boot-jar=",
                 "--boot-archive=", "--rts-abi=")):
            raise _fail(token, "collides with the production door flags")
        elif token == "-main-is" or token.startswith("-main-is="):
            # General named entry (see module docstring): the
            # validated operand rides verbatim, in argv order, for
            # GhcdMain's ccMainIs forward into the pinned session;
            # the post-scan gate below refuses it beside -fno-code
            # only, and off -c it promotes argv to the executable
            # link lane.  The pair form claims the next token as
            # the value -- never a root.
            if seen_main_is:
                raise _fail(token, "duplicate -main-is")
            seen_main_is = True
            if token == "-main-is":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-main-is needs a value")
                main_is_value = _main_is_value(argv[index], token)
                preserved.extend([token, main_is_value])
            else:
                main_is_value = _main_is_value(
                    token[len("-main-is="):], token)
                preserved.append(token)
        elif token == "-this-unit-id" or token.startswith("-this-unit-id="):
            # Home-unit identity (T22424): preserved verbatim (one
            # surrounding quote pair canonicalized away); the
            # post-scan gate below admits it on compile-only argv and
            # on explicit-``-o`` sole-unit links only.
            if seen_this_unit_id:
                raise _fail(token, "duplicate -this-unit-id")
            seen_this_unit_id = True
            if token == "-this-unit-id":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-this-unit-id needs a value")
                preserved.extend(
                    [token, _unit_id_value(argv[index], token)])
            else:
                value = _unit_id_value(token[len("-this-unit-id="):], token)
                preserved.append("-this-unit-id=" + value)
        elif token == "-this-package-name" \
                or token.startswith("-this-package-name="):
            # MHU home-unit package identity (w274 adapter lane):
            # validated operand rides verbatim, in argv order --
            # repeats included, pinned setPackageName last-wins
            # downstream.  GhcdMain records the pair/= token in
            # ccFrontendFlags; the post-scan gate below refuses
            # it on the link/entry lane like -this-unit-id.  The
            # pair form claims the next token as the value --
            # never a root.  Glued spellings refuse below.
            seen_this_package_name = True
            if token == "-this-package-name":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-this-package-name needs a value")
                preserved.extend(
                    [token, _this_package_name_value(argv[index], token)])
            else:
                _flag, _, _payload = token.partition("=")
                preserved.append(
                    _flag + "=" + _this_package_name_value(_payload, token))
        elif token == "-reexported-module" \
                or token.startswith("-reexported-module="):
            # MHU reexported dependency module (w274): same
            # checked ride as -this-package-name; pinned
            # addReexportedModule accumulates repeats downstream.
            seen_reexported_module = True
            if token == "-reexported-module":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-reexported-module needs a value")
                preserved.extend(
                    [token, _reexported_module_value(argv[index], token)])
            else:
                _flag, _, _payload = token.partition("=")
                preserved.append(
                    _flag + "=" + _reexported_module_value(_payload, token))
        elif token == "-hidden-module" \
                or token.startswith("-hidden-module="):
            # MHU hidden module (unitWarnings/unitMV): same
            # checked ride as -reexported-module; pinned
            # addHiddenModule accumulates repeats downstream.
            # The post-scan gate below refuses it on the
            # link/entry lane.  Glued spellings refuse below.
            seen_hidden_module = True
            if token == "-hidden-module":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-hidden-module needs a value")
                preserved.extend(
                    [token, _hidden_module_value(argv[index], token)])
            else:
                _flag, _, _payload = token.partition("=")
                preserved.append(
                    _flag + "=" + _hidden_module_value(_payload, token))
        elif token == "-working-dir" \
                or token.startswith("-working-dir="):
            # Pinned hasArg setWorkingDirectory (Session.hs): the
            # pair and =-joined spellings ride verbatim, in argv
            # order, repeats included -- the pinned session applies
            # last-wins, and bare-root resolution below resolves
            # once per that effective (last) value, wherever the
            # flag sits relative to roots/-i (final DynFlags, no
            # chdir).  Glued spellings refuse as unsupported below.
            seen_working_dir = True
            if token == "-working-dir":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-working-dir needs a value")
                working_dir = _working_dir_value(argv[index], token)
                preserved.extend([token, working_dir])
            else:
                working_dir = _working_dir_value(
                    token[len("-working-dir="):], token)
                preserved.append(token)
        elif token == "-package":
            index += 1
            if index >= len(argv):
                raise _fail(token, "-package needs a value")
            preserved.extend(
                [token, _renaming_package_name(argv[index], token)])
        elif token.startswith("-package="):
            preserved.append(
                token[:9] + _renaming_package_name(token[9:], token))
        elif token in ("-trust", "-distrust"):
            # Bare boot-unit value only (adapter is_riding_trust_value),
            # verbatim and in order. Refusals defer alike: the
            # no-source check below fires first for empty roots.
            index += 1
            from ghc_testsuite_compiler_adapter import is_riding_trust_value
            try:
                if index >= len(argv):
                    raise _fail(token, token + " needs a value")
                value = _package_name(argv[index], token)
                if not is_riding_trust_value(value):
                    raise _fail(token, "trust value must name a boot "
                                       "package on the -package lane")
            except ValueError as exc:
                if deferred_trust_error is None:
                    deferred_trust_error = str(exc)
            else:
                preserved.extend([token, value])
        elif token.startswith(("-trust=", "-distrust=")):
            flag, _, payload = token.partition("=")
            from ghc_testsuite_compiler_adapter import is_riding_trust_value
            try:
                value = _package_name(payload, token)
                if not is_riding_trust_value(value):
                    raise _fail(token, "trust value must name a boot "
                                       "package on the -package lane")
            except ValueError as exc:
                if deferred_trust_error is None:
                    deferred_trust_error = str(exc)
            else:
                preserved.append(flag + "=" + value)
        elif token in ("-fpackage-trust", "-distrust-all-packages"):
            # Exact pinned toggles only; fake spellings refuse below.
            preserved.append(token)
        elif token == "-no-link":
            # Keep the explicit --make graph, including its ordinary
            # progress level. The synthetic -c is added after scanning
            # so an explicit -c or -v0 can still request a quiet build.
            no_link = True
        elif token == "-no-hs-main":
            # Exact spelling only (see module docstring): recorded
            # verbatim and in order for GhcdMain's --make parser;
            # the post-scan gate below refuses it off the
            # compile-only -c lane (link/entry, -fno-code).  Every
            # glued or payload spelling falls through to the
            # generic unsupported-flag refusal.
            seen_no_hs_main = True
            preserved.append(token)
        elif token == "-hide-package":
            # Checked pass-through (adapter Note [Adapter
            # hide-package flag]): the space pair rides verbatim
            # and in argv order only for a bare boot unit, beside
            # -package / -hide-all-packages; glued/= forms, unknown
            # or versioned names, and missing/flag-led operands
            # refuse here and never reach GhcdMain.
            index += 1
            if index >= len(argv):
                raise _fail(token, "-hide-package needs a value")
            value = _package_name(argv[index], token)
            if value not in _BOOT_PACKAGES:
                raise _fail(token, "-hide-package value must name a "
                                   "bare boot package on the "
                                   "-package lane")
            preserved.extend([token, value])
        elif token == "-ignore-package":
            # Checked pass-through (adapter Note [Adapter
            # ignore-package flag]): the space pair rides verbatim
            # as the real -ignore-package spelling, in argv order,
            # only for a bare boot unit, beside -package /
            # -hide-package; glued/= forms, unknown or versioned
            # names, and missing/flag-led operands refuse here and
            # never reach GhcdMain. Never reinterpreted as
            # -hide-package: the pinned ignoreUnits lane owns the
            # direct/transitive unusable diagnostics.  Lane gate
            # (post-scan below): only the regular compile-only
            # lane (explicit -c, or -fno-code) admits it -- the
            # upstream T4806/T4806a compile_fail shapes -- while
            # link/auto-link shapes (incl. MHU unit elaboration,
            # which never carries -c/-fno-code of its own) keep
            # the strict -i-led refusal.
            index += 1
            if index >= len(argv):
                raise _fail(token, "-ignore-package needs a value")
            value = _package_name(argv[index], token)
            if value not in _BOOT_PACKAGES:
                raise _fail(token, "-ignore-package value must name a "
                                   "bare boot package on the "
                                   "-package lane")
            seen_ignore_package = True
            preserved.extend([token, value])
        elif token == "-hide-all-packages":
            preserved.append(token)
        elif token in ("-O", "-O0", "-O1", "-O2"):
            preserved.append(token)
        elif token in ("-v0", "-v", "-v1", "-v2", "-v3"):
            # Exact spellings only: forwarded verbatim to GhcdMain's
            # frontendFlag whitelist, whose ccFrontendFlags reach the
            # pinned session's parseDynamicFlags in argv order after
            # capture's own -v0 default, so the last level wins exactly
            # as GHC parses it (bare -v is level 3).  Levels 0-3 are
            # the pinned Session.hs Note [Verbosity levels] frontend
            # levels; -v1 is evidenced by T20030_test6's Compiling
            # golden.  -v4/-v5 mean -ddump-most/-ddump-all (Cmm/asm
            # dumps with no capture phase here) and stay refused, as
            # do glued forms (-v00, -v=1, -v1x).  Any user level
            # suppresses the synthesized default -v1 below.
            seen_verbosity = True
            preserved.append(token)
        elif token == "-w":
            # Exact spelling only: forwarded verbatim in argv order
            # to GhcdMain's frontendFlag whitelist, whose
            # ccFrontendFlags reach the pinned session's
            # parseDynamicFlags, where GHC itself suppresses all
            # warnings from that point in the flag sequence (later
            # -W/-Werror spellings re-enable theirs, exactly as
            # upstream WarningCategory4/7 record).  Never filtered
            # or reordered locally; every other -w spelling refuses.
            preserved.append(token)
        elif token.startswith(("-W", "-fwarn-", "-fno-warn-")):
            # Keep the allowed GHC warning names in one place. Forward
            # only the adapter's grammar, never linker options like -Wl,.
            from ghc_testsuite_compiler_adapter import is_frontend_warning
            if not is_frontend_warning(token):
                raise _fail(token, "unsupported warning flag")
            preserved.append(token)
        elif token in _CHECK_PAIR_FLAGS:
            # See Note [diag218 SepArg check operands]: exact bare
            # token only (glued spellings refuse below); the next
            # token is claimed as the operand verbatim and is never
            # a source root.  Missing/flag-led/source-shaped
            # operands refuse fail-closed on every lane.
            index += 1
            if index >= len(argv):
                raise _fail(token, f"{token} needs an operand value")
            preserved.extend([token, _check_pair_operand(argv[index], token)])
        elif token in ("-fasm", "-ddump-cmm-from-stg"):
            # See Note [Native Cmm diagnostics on JVM no-link builds].
            asm_seen |= token == "-fasm"
            cmm_dump_seen |= token == "-ddump-cmm-from-stg"
            preserved.append(token)
        elif token in ("-ddump-hi", "-ddump-mstg", "-ddump-stg-final"):
            preserved.append(token)
        elif token in _FRONTEND_F or _EXTENSION_RE.fullmatch(token) \
                or _REFINEMENT_LEVEL_RE.fullmatch(token) \
                or _REDUCTION_DEPTH_RE.fullmatch(token) \
                or _MAX_PMCHECK_MODELS_RE.fullmatch(token) \
                or _numeric_operand_flag(token):
            preserved.append(token)
        elif token in _KEEP_HI_EXACT:
            explicit_hi_retention = True
            # See Note [Keep-hi retention is not inert at this door]:
            # forward verbatim in argv order; GhcdMain's last-wins
            # parser owns public .hi/.hi-boot retention.
            preserved.append(token)
        elif token in _JVM_INERT_EXACT:
            # See Note [Native switches on a JVM make invocation].
            pass
        elif token in _ALWAYS_FLAGS:
            preserved.append(token)
        elif _rtsopts_mode_token(token):
            # See the _rtsopts_mode_token note above: supported and
            # misspelt joined modes preserve verbatim (the adapter
            # already lane-gated the valid ones); `all`/unsafe refuse.
            preserved.append(token)
        elif token == "-with-rtsopts" \
                or token.startswith("-with-rtsopts="):
            # See Note [Baked RTS options on the link lane]: pair
            # and =-joined spellings both emit joined, in argv
            # order, repeats included (last-wins downstream); the
            # pair claims the next token literally, flag-led or
            # not, exactly like pinned HasArg.  The post-scan gate
            # below refuses the flag off the executable link lane.
            if with_rtsopts_token is None:
                with_rtsopts_token = token
            seen_with_rtsopts = True
            if token == "-with-rtsopts":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-with-rtsopts needs a value")
                payload = _with_rtsopts_payload(argv[index], token)
            else:
                payload = _with_rtsopts_payload(
                    token[len("-with-rtsopts="):], token)
            preserved.append("-with-rtsopts=" + payload)
        elif _JOBS_RE.fullmatch(token) and token[2:] != "0":
            preserved.append(token)
        elif token == "-i":
            # Driver-private paired ``-i DIR`` door, unchanged.
            # Upstream MHU bare ``-i`` (GHC ``OptPrefix`` reset)
            # never reaches here: ``_expand_unit_tokens`` in the
            # adapter owns it at the unit-file boundary, so no
            # filesystem or prior-root guessing happens on this
            # door -- ``-i`` outside unit files always claims its
            # paired value, with the ordered guards below.
            index += 1
            if index >= len(argv):
                raise _fail(token, "-i needs a value")
            _check_word(argv[index])
            include_dirs.append(argv[index])
            preserved.extend([token, argv[index]])
        elif token in _I_LED_NOARG_EXACT \
                or token.startswith(_I_LED_HASARG_PREFIXES):
            # Pinned -i-led registrations that are not import paths
            # (see _I_LED_NOARG_EXACT): longest-match makes them
            # those flags, never glued -i<path>, in bare, glued and
            # =-joined spellings alike.  This door does not admit
            # them, so refuse strictly here -- ahead of the glued
            # -i branch -- instead of swallowing their operand (or
            # a following bare -i reset) as an include directory
            # and silently dropping roots.
            raise _fail(token, "unsupported flag for the production --make door")
        elif token.startswith("-i") and len(token) > 2:
            include_dirs.append(token[2:])
            preserved.append(token)
        elif token == "--testsuite-implicit-output" \
                or token.startswith("--testsuite-implicit-output="):
            # Private trigger (see module docstring): generated by
            # this adapter on the no-``-o`` link lane only, never
            # accepted from forwarded argv in any lane or spelling.
            raise _fail(token, "--testsuite-implicit-output is "
                               "adapter-generated only")
        elif token == "--testsuite-auto-link" \
                or token.startswith("--testsuite-auto-link="):
            # Private trigger (see module docstring): generated by
            # this adapter on the plain explicit --make lane only,
            # never accepted from forwarded argv in any spelling.
            raise _fail(token, "--testsuite-auto-link is "
                               "adapter-generated only")
        elif token.startswith(("-D", "-U")):
            # Joined CPP defines only (see _cpp_define_token): the
            # token rides verbatim, in argv order, to GhcdMain's
            # frontendFlag whitelist for the pinned session's Cpp
            # phase (driver T12752pass ``-DSHOULD_PASS=1``).  Bare,
            # pair and malformed spellings refuse here fail-closed;
            # the post-scan gate below confines the lane to Haskell
            # sources.  The Backpack door never reaches this branch.
            if not _cpp_define_token(token):
                raise _fail(token, "unsupported joined -D/-U macro "
                                   "(need -DNAME[=value] or -UNAME "
                                   "with a C-identifier name)")
            if seen_cpp_define_token is None:
                seen_cpp_define_token = token
            preserved.append(token)
        elif token == "-" or token.startswith("-"):
            raise _fail(token, "unsupported flag for the production --make door")
        elif token.endswith(".hs-boot"):
            # Note [production explicit .hs-boot compile-only lane]:
            # explicit boot roots ride verbatim only beside -c
            # (deferred check below, position-independent); the
            # pinned frontend compiles them and GhcdMain publishes
            # the genuine .hi-boot bytes -- never a linkable JAR.
            # Off that lane the .hs-boot refusal is unchanged.
            boot_sources.append(token)
            sources.append(token)
            preserved.append(token)
        elif token.endswith((".hs", ".lhs")):
            sources.append(token)
            preserved.append(token)
        elif _MODULE_RE.fullmatch(token) or _STEM_RE.fullmatch(token):
            # Deferred: -i dirs may follow the root in argv.  Valid
            # module names keep their dotted path mapping; a literal
            # stem (rn017) resolves only if <stem>.hs/.lhs exists.
            module_roots.append((len(preserved), token))
            preserved.append(token)
        else:
            raise _fail(token, "roots must be .hs/.lhs sources or "
                               "module names resolvable under cwd/-i")
        index += 1
    wd_cwd = None
    if working_dir is not None:
        wd_cwd = _guard_working_dirs(working_dir, include_dirs)
    for pos, name in module_roots:
        resolved = _resolve_module_root(name, include_dirs, working_dir,
                                        cwd_first=_mhug_cwd_first)
        if resolved is None:
            raise _fail(name, "root not found under cwd/-i "
                              "directories as .hs/.lhs")
        preserved[pos] = resolved
        sources.append(resolved)
    if working_dir is not None and wd_cwd is not None:
        _guard_working_dir_sources(wd_cwd, working_dir, sources)
    if boot_sources and not compile_only:
        # See Note [production explicit .hs-boot compile-only lane].
        raise _fail(boot_sources[0], ".hs-boot roots need compile-only (-c)")
    if not sources:
        raise _fail(forwarded, "needs at least one .hs/.lhs source")
    if seen_cpp_define_token is not None and not all(
            s.endswith((".hs", ".lhs", ".hs-boot")) for s in sources):
        # Joined -D/-U macros feed the Haskell frontend's Cpp phase
        # only (see _cpp_define_token); foreign/serialized roots
        # never carry them on this door.
        raise _fail(seen_cpp_define_token, "joined -D/-U macros need "
                                           "Haskell .hs/.lhs sources only")
    if deferred_trust_error is not None:
        raise ValueError(deferred_trust_error)
    # SourceDriver: the output must never overwrite a Haskell source.
    if output is not None and Path(output).resolve() in {Path(s).resolve() for s in sources}:
        raise _fail(output, "-o names a source file")
    if "-fwrite-interface" in preserved and not no_code:
        raise _fail("-fwrite-interface",
                    "-fwrite-interface needs the -fno-code lane")
    if asm_seen and (not compile_only or not cmm_dump_seen or no_code or output == "-"):
        raise _fail("-fasm", "requires -c -ddump-cmm-from-stg on the JVM lane")
    if no_code and "-fobject-code" in preserved:
        raise _fail("-fobject-code", "-fno-code lane refuses "
                    "-fobject-code (typecheck-only lane)")
    if byte_token is not None and code_mode != "object":
        raise _fail(byte_token, "final byte-code mode has no JVM "
                    "bytecode interpreter lane (a later -fobject-code "
                    "selects production JAR/classes)")
    if no_code and output is not None:
        raise _fail(output, "-fno-code compile-only lane refuses "
                    "-o link output")
    if (compile_only or no_code) and explicit_main:
        raise _fail(forwarded, "-c/-fno-code cannot select an "
                    "executable entry")
    if seen_main_is and no_code:
        # Link lane or explicit -c only (see module docstring): the
        # checked operand forwards to the pinned session on both
        # lanes, but GhcdMain's -fno-code typecheck-only door
        # refuses -main-is, and no synthetic root is packaged there.
        raise _fail("-main-is", "-main-is needs the executable link "
                    "lane or explicit compile-only -c (the "
                    "-fno-code typecheck lane takes no -main-is)")
    # Auto-link lane (see module docstring): plain explicit
    # --make, no -o, only Haskell roots (``sources`` holds nothing
    # else by construction), and none of the retained exclusions.
    if no_link and (not seen_make or output is not None or explicit_main
                    or seen_main_is or no_code):
        raise _fail("-no-link", "needs --make without an executable request or -fno-code")
    auto_link = seen_make and not no_link and not compile_only and not no_code \
        and output is None and not explicit_main \
        and not seen_main_is and not seen_no_hs_main \
        and not seen_reexported_module and not seen_hidden_module \
        and (_mhu_sole_auto_link
             or not (seen_this_unit_id or seen_this_package_name)) \
        and not odir_seen \
        and not outdir_seen
    link = (output is not None or explicit_main or seen_main_is
            or auto_link) \
        and not compile_only and not no_code
    if "-fobject-code" in preserved and (no_link or (not link and not compile_only)):
        # Executable link lane or explicit -c only (see module
        # docstring): the -c lane publishes per-root JVM JAR/classes
        # through GhcdMain's production compile-only door, honestly
        # naming the JVM product (never a native .o).  Synthesized
        # -c below (no explicit token) and --make -no-link shapes
        # keep the refusal.  A preceding byte-code selector is
        # overridden here exactly as upstream last-selector-wins;
        # a final byte-code mode already refused above.
        raise _fail("-fobject-code", "-fobject-code needs the "
                    "executable link lane or explicit compile-only "
                    "-c (synthesized -c/no-link lanes take no "
                    "-fobject-code)")
    if seen_this_unit_id and link and output is None \
            and not (_mhu_sole_auto_link and auto_link):
        # Sole-unit explicit-output links admit the identity (see the
        # module docstring): one invocation here carries at most one
        # validated ``-this-unit-id`` (duplicates refuse in the scan),
        # the multi-unit lane refuses link shapes before translation,
        # and the driver re-checks selected == captured == declaring
        # document == entry-record == manifest unit.  The implicit-
        # output lane (``--entry``/``-main-is``, no ``-o``) keeps its
        # refusal: its generated trigger admits no home-unit identity.
        # The sole-unit MHU auto-link knob is the same sole-unit
        # identity under the graph-selected trigger, admitted only
        # there (``auto_link`` itself excludes the identity on every
        # other caller); packaging re-checks the same equalities.
        raise _fail(forwarded, "-this-unit-id needs compile-only -c or "
                    "an explicit -o sole-unit link (implicit-output "
                    "link/entry argv takes no home-unit identity)")
    if seen_reexported_module and link:
        raise _fail(forwarded, "-this-package-name/-reexported-module "
                    "need compile-only -c (link/entry argv takes no "
                    "home-unit package identity)")
    if seen_this_package_name and link \
            and not (_mhu_sole_auto_link and auto_link):
        raise _fail(forwarded, "-this-package-name/-reexported-module "
                    "need compile-only -c (link/entry argv takes no "
                    "home-unit package identity)")
    if seen_ignore_package and not (compile_only or no_code):
        # Regular compile lane only (see the scan branch): the
        # evidenced T4806/T4806a shapes are compile_fail rows
        # (-c compile-only, plus the -fno-code typecheck lane);
        # link/auto-link argv keeps the refusal, so MHU unit
        # elaboration through this door refuses it too.
        raise _fail("-ignore-package", "-ignore-package needs the "
                    "regular compile-only lane (-c/-fno-code)")
    if seen_hidden_module and link:
        raise _fail(forwarded, "-hidden-module needs compile-only -c "
                    "(link/entry argv takes no hidden-module "
                    "visibility)")
    if seen_no_hs_main and (link or no_code):
        # Mode-local gate (see module docstring): compile-only -c
        # only, explicit or synthesized below.  ``link`` already
        # covers -o/--entry final-executable shapes; the -fno-code
        # lane is a separate pinned session that takes no
        # -no-hs-main admission.  A -c --entry shape refuses at
        # the explicit-main gate above.
        raise _fail("-no-hs-main", "-no-hs-main needs compile-only "
                    "-c (link/entry and -fno-code argv take no "
                    "-no-hs-main)")
    if seen_with_rtsopts and not link:
        # See Note [Baked RTS options on the link lane]: baked
        # defaults exist only inside a produced executable JAR, so
        # compile-only argv (explicit or synthesized -c, -fno-code)
        # refuses instead of silently losing the payload; the
        # outer adapter strips the flag on those shapes first.
        raise _fail(with_rtsopts_token, "-with-rtsopts needs the "
                    "executable link lane (compile-only -c/-fno-code "
                    "argv take no baked RTS defaults)")
    if compile_only and output is not None and len(sources) != 1:
        raise _fail(output, "-c -o needs exactly one source root")
    if rts_unclosed and (auto_link or (link and output is None
                                       and not odir_seen
                                       and not outdir_seen)):
        # The private triggers below are appended after every
        # forwarded word; an unclosed bracket claims to end of
        # argv at the consuming RTS, so the trigger would be
        # swallowed as payload and never reach GhcdMain.  Refuse
        # the shape here instead of emitting a dead trigger.
        raise _fail("+RTS", "unclosed RTS bracket claims to end of "
                    "argv and would swallow the adapter-generated "
                    "trigger")
    if auto_link:
        # Private auto-link trigger (see module docstring): with
        # --entry main ahead of the forwarded flags, GhcdMain's
        # boot-app door lets the one pinned graph select the
        # actual executable or the per-root no-link path.  No
        # implicit-output trigger rides this lane.
        preserved.append("--testsuite-auto-link")
    elif link and output is None and not odir_seen and not outdir_seen:
        # Implicit executable output (see module docstring): with
        # no -o/-odir/--out-dir GhcdMain's link door would stream
        # the JAR to stdout.  Emit only the private trigger here;
        # GhcdMain derives the upstream default file from the
        # pinned graph's actual main source path.  Explicit -o and
        # -odir/--out-dir lanes already route to files downstream
        # and keep their exact spelling, with no trigger.
        preserved.append("--testsuite-implicit-output")
    # A bare -c already selects the compile-only driver. Synthesizing
    # --make here would switch on the compilation manager's cleanup
    # policy for -no-keep-hi-files. See Note [Keep-hi retention last-wins].
    # Two lanes must keep the synthesized --make prefix anyway:
    # (1) -fno-code, whose only door is GhcdMain's noCodeDispatch,
    #     gated on the exact "--make" : "--target=jvm" : ... prefix
    #     (omitting it misroutes to makeMain, where -fno-code is an
    #     ordinary frontend flag, never noCodeSession); and
    # (2) that same lane beside a .hs-boot root, which the no-code
    #     door refuses downstream -- fail closed there, never routed
    #     to the boot capture lane.  Conversely a bare -c .hs-boot
    #     root needs no keep-hi toggle to earn the omission: -c
    #     alone selects the make door (bootLibMode needs no --make
    #     token), and upstream every non-DoMake mode is OneShot, so
    #     bare -c is genuinely distinguished from explicit --make -c.
    # Bare -c single-source lane (Roles12/T9204 steps 2-3 with a
    # boot sibling; T14887/T19361/T19627 without): a plain ``-c``
    # single .hs/.lhs root is stock OneShot (read interfaces, never
    # chase dependency sources; failures print with command-line
    # DynFlags only), so it omits the synthesized --make exactly
    # like the keep-hi/boot lanes above.  Only the narrow shape
    # qualifies: one root, no custom output, no -fno-code (kept
    # above), no working-dir/unit/main-is identity flags -- every
    # other shape keeps --make and the graph lane unchanged, and
    # explicit --make stays distinct (seen_make above).
    bare_source_shot = compile_only and not seen_make and not no_code \
        and len(sources) == 1 and not boot_sources \
        and sources[0].endswith((".hs", ".lhs")) \
        and output is None and not odir_seen and not hidir_seen \
        and not outdir_seen and not seen_working_dir \
        and not seen_this_unit_id and not seen_this_package_name \
        and not seen_reexported_module and "-unit" not in argv \
        and not seen_main_is
    single_shot = compile_only and not seen_make and not no_code \
        and (explicit_hi_retention or bool(boot_sources)
             or bare_source_shot)
    result = [] if single_shot else ["--make"]
    result += ["--target=jvm", "--rts-abi=production", "--boot-jar", str(boot)]
    if link:
        result += ["--entry", "main"]
    elif not compile_only:
        # Retained synthesized --make shapes stay compile-only
        # (the plain lane above takes auto-link instead). Stock
        # ghc --make is verbosity 1; capture's leading -v0 would
        # hide the Compiling herald. One -v1, only when the user
        # named --make, passed no -c and no -v level, and this is
        # not -fno-code. It sits ahead of forwarded flags, so it
        # cannot override a user level (none is present) and it
        # is not a second copy of a level the user already gave.
        # Direct -c and the link lane add nothing.
        result.append("-c")
        if seen_make and not no_code and not seen_verbosity:
            result.append("-v1")
    return result + preserved
