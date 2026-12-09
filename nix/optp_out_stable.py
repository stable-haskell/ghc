#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-OUT-STABLE proposed transform. Not wired into the live wrap.

Revision 14 (710000Z proposal only): P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE.
When `is_cabal_library_make_optp_probe` matches but process cwd is not
writable, shadow under first writable `-outputdir`/`-odir` under roots and
rewrite `-optP` relative to cwd. Not wired.

Revision 15 (740000Z diagnostic proposal only): combine 9fab9f39 semantic
with 680000Z v2 capture (OptPCaptureExc / OptPArgvCapture v2 / OptPRspCapture)
for one supervised host multi-invocation recording slice. Not wired.

Revision 16 (770000Z diagnostic proposal only): P-DET-OPTP-PATH-TRACE layered
on v2 capture (`GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1`). Emits deterministic
`OptPPathTrace v1` lines for cwd/dir-flag candidates, shadow-root selection,
materialize_one dest roots, and rejection branch. Not wired.

Revision 17 (810000Z semantic proposal only): P-DET-OPTP-STAGE2-CABAL-SYNTAX-
HASKELL2010. Separate `is_cabal_library_make_haskell2010_optp_probe` for
790000Z-verified `-XHaskell2010` (no `-XNoImplicitPrelude`) Cabal library
`--make` rsp class; routes to `library_make_shadow_root` instead of
`identify_source_dirs`. Not wired.

Revision 18 (840000Z diagnostic proposal only): P-DET-OPTP-H2010-PROBE-TRACE
layered on a95fd399 semantic + v2/path-trace (`GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE=1`).
Emits deterministic `OptPH2010ProbeTrace v1` predicate booleans, transform
branch order, and shadow/materialize correlation for host Cabal-syntax ord=1.
Not wired.

Revision 19 (870000Z semantic proposal only): P-DET-OPTP-STAGE2-CABAL-SYNTAX-
HASKELL2010-SHADOW-RELATIVE. 860000Z FACT: h2010_probe=1, writable shadow
root selected, failure `shadow relative path escapes cwd` when cwd (read-only
src tree) and shadow_root (outputdir/build) are siblings. Permit `..` in GHC
cwd-relative -optP only when resolved dest is under approved shadow subtree of
source_dirs and writable roots. Not wired.

Revision 20 (900000Z semantic proposal only): P-DET-OPTP-STAGE2-CABAL-SYNTAX-
HASKELL2010-SHADOW-RSP. 890000Z FACT: shadow header materialized under
writable shadow_root/.p-det-optp-out-stable/ but no ghc.*.rsp; offline repro
on kv818 sibling topology shows transform succeeds then unique_rsp_path fails
mkdir on read-only cwd/.p-det-optp-out-stable (PermissionError). Place per-
invocation rewritten @rsp under writable source_dirs shadow root; emit cwd-
relative @ token via approved_shadow_relative_optp. Not wired.

Revision 21 (920000Z semantic proposal only): P-DET-OPTP-STAGE2-CABAL-SYNTAX-
HASKELL2010-SHADOW-RSP-AT. 910000Z REVIEW GAP: main() rejected sibling-shadow
@../../…/.p-det-optp-out-stable/ghc.*.rsp because it only accepted
@.p-det-optp-out-stable prefix. Shared approved_shadow_relative_at_token binds
the exact created ghc.*.rsp from this invocation under approved source_dirs
shadow subtree via canonical identity; main() uses assert_no_foreign_rsp_forward.
Not wired.

Revision 22 (950000Z diagnostic proposal only): P-DET-OPTP-STAGE2-LIBFFI-CLIB-
TRACE. 940000Z FACT: stage2 host libffi-clib OptPOutStableError aborts before
stage2 host Cabal-syntax falsifier point. Capture-only `OptPLibffiTrace v1`
under `GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE=1` records every libffi-clib cwd
invocation (enter/branch/exit) plus v2 argv/rsp/exception on all libffi paths.
No semantic change when flags off. Not wired.

Revision 23 (980000Z diagnostic proposal only): P-DET-OPTP-SHADOW-REL-TRACE.
970000Z FACT: stage2 host libffi `-c`/no_out_optp with rsp=1 fails
`approved_shadow_relative_optp` at `ghc_argv_after_transform` with empty
`source_dirs`. Emit `OptPShadowRelTrace v1` gate/site/source_dirs_n on failure.
Not wired.

Revision 24 (101000Z semantic proposal only): P-DET-OPTP-NO-OUT-OPTP-RSP.
100000Z FACT: `no_out_optp` with rsp=1 and `source_dirs_n=0` fails
`dest_not_under_approved_shadow` because rsp rewrite has no `-optP` shadow
materialization under source_dirs. Route empty-`source_dirs` rsp `@` tokens via
`cwd_local_rsp_relative_optp` (dest under cwd/.p-det-optp-out-stable/, roots,
store-hash-free rel, bind). Non-empty `source_dirs` unchanged
(`approved_shadow_relative_optp`). Not wired.

Revision 25 (060700Z semantic): P-DET-OPTP-STAGE2-CABAL-SYNTAX-H2010-
CROSS-STORE-SHADOW-REL. 044400Z FACT: cwd under cabal-src store
(`capwlpx…-source/Cabal-syntax`) and dest under `$out` makes
`relpath(dest,cwd)` embed `$out` store-hash → gate `rel_has_store_hash`.
When that gate alone would fire, reuse the same five-gate checker with
`rel_base` = the approved shadow `source_dir` containing dest (rel under
`.p-det-optp-out-stable/` is store-hash-free) and exec GHC with
`cwd=rel_base`. Does not drop the store-hash ban; sibling same-store
topology unchanged. Not a capture wire.

Revision 26 (070800Z semantic): P-DET-OPTP-UNIQUE-RSP-SHADOW-MKDIR-RACE.
063400Z FACT: host:rts FileExistsError at unique_rsp_path.mkdir; sandbox
inode not preserved. VERIFIED: cleanup_created rmdirs empty SHADOW_DIRNAME
and races concurrent unique_rsp_path (FileExistsError / FileNotFoundError /
OSError on mkstemp). Stop rmdir of shared shadow root; retry mkdir/mkstemp
when shadow is absent; fail closed if SHADOW_DIRNAME exists as non-directory.

Revision 27 (081200Z semantic): P-DET-OPTP-PACKAGE-ENV-SENTINEL.
073400Z FACT: stage2-host Cabal-syntax failed with GHC package environment
`…/Cabal-syntax/=-` not found (4-line log; no OptP traces). VERIFIED:
`absolutize_non_optp_path_args` attached `-package-env=-` suffix `=-` is
joined to exec_cwd. Preserve GHC `-package-env` sentinels `-` and `=-`
without absolutization.

Revision 28 (092800Z semantic): P-DET-OPTP-INCLUDE-DASH-RELATIVE.
082400Z FACT: stage2-host Cabal-syntax failed with GHC target
`…/Cabal-syntax/-isrc` not a module (4-line log; no OptP traces). VERIFIED:
separate `-i` `-isrc` and attached `-i-isrc` join a leading-dash remainder
to exec_cwd. Preserve relative path values starting with `-`; attached
`-isrc` (`src` remainder) still absolutizes.

Revision 29 (094800Z semantic): P-DET-OPTP-GHCVERSION-FILE-EQUALS-ABS.
090500Z FACT: stage2-host Cabal-syntax failed with GHC
`ghcversion.h not found in: …/Cabal-syntax/=/nix/…/ghcversion.h` (4-line
log; no OptP traces). VERIFIED: attached `-ghcversion-file=/abs` remainder
`=/abs` is joined to exec_cwd. Strip one leading `=` before an absolute
path in abs_val.

Revision 49 (042000Z/043000Z semantic): P-DET-OPTP-F1-ATTACHED-EQUALS-RESTORE.
041 F1: 094800Z strip left reconstruction as ``prefix + abs_val(rem)`` =
``-ghcversion-file/abs``. O3 wrap-path then injects relative
``-ghcversion-file`` and leaves the mangled ``$out`` token. Peel one
leading ``=`` from attached remainder, ``abs_val(payload)``, emit
``prefix + sep + resolved``. Sentinel ``=-`` peels to ``-``. No O3
mangled-token parser.

Revision 30 (101500Z semantic): P-DET-OPTP-INCLUDE-ISRC-SHORTHAND.
100800Z FACT: stage2-host Cabal-syntax configure failed with GHC-82272
`module … cannot be found locally` (420-line log; no OptP traces). Prior
path fixes verified. VERIFIED: 092800Z preserved `-isrc` as a literal
include path under exec_cwd shadow; `-isrc` is Cabal `-i`+`src` shorthand
and must absolutize to `src`.

Revision 31 (103000Z semantic, superseded): P-DET-OPTP-INCLUDE-ISRC-SEPARATE.
103000Z split was wrong offline inference; see revision 32.

Revision 32 (120900Z semantic): P-DET-OPTP-INCLUDE-ISRC-ATTACHED.
113200Z FACT: helper `2208328d…` unchanged 4-line `src is not a module`.
Offline GHC 9.8.4: separate `-i /abs/src` in @rsp treats `/abs/src` as a
compile target; attached `-i/abs/src` is include-path. VERIFIED: production
cross-store exec_cwd runs absolutize; `-isrc`/`src` must become one attached
`-i{abs}` token, not separate `-i` + path. Absolutize before @rsp when
shadow exec_cwd is selected via source_dirs.

Revision 33 (085500Z semantic): P-DET-OPTP-H2010-ABI-HASH-INSTALL-SHADOW.
122900Z FACT: wire 8 helper `8e49b028…` cleared include-isrc; Cabal-syntax
install `--abi-hash` reached H2010 ord=1 falsifier with
`identify_source_dirs` → `materialize_one` `dest_root_not_writable` on
read-only nix store source dir (`w_ok=0`). VERIFIED: H2010 install argv
(`--abi-hash` not `--make`, `-XHaskell2010`, module leftovers) must use
`library_make_shadow_root` like `h2010_library_make`, not `identify_source_dirs`.

Revision 35 (103500Z semantic): P-DET-OPTP-HPC-BIN-RELATIVE-MAIN-ABS.
101800Z FACT: wire 10 helper `2ac2acc0…` (101500Z) held Cabal-syntax
140/140; host:hpc-bin still failed configure with identical GHC-49196
`Can't find app/Main.hs`. VERIFIED: production shadow under
`hpc-tmp/.p-det-optp-out-stable/…`; offline GHC 9.8.4 from `hpc-tmp`
with bare `app/Main.hs` reproduces the exact error; absolutizing to
`$source/app/Main.hs` finds Main. 101500Z only runs under `$out` -optP
shadow (`absolutize_non_optp_path_args`); the failing configure check is
`no_out_optp` (no `$out` -optP) with cwd=`hpc-tmp` and a relative
main-is path token. Resolve `app`/`src` shorthands and relative
`hs-source-dirs/main-is` filenames against the component source root
inferred from absolute `-i` paths.

Revision 36 (123900Z semantic): P-DET-OPTP-LIBFFI-C-SRC-KEEP-RELATIVE.
120500Z FACT: valid-supervised wire 12 failed host:libffi-clib with
`ar: …/build/src/prep_cif.o: No such file` while Mach-O objects existed under
`stage2/src/libffi-clib-3.5.2/src/*.o` (including `java_raw_api.o`). Package log
shows the same `ffi_java_*` deprecated warnings as successful 104000Z/wire-10
libffi logs (`2 warnings generated.`) — incidental, not causal. VERIFIED offline
GHC 9.8.4: relative `src/prep_cif.c` + `-odir build/src` places objects under
`-odir`; absolute `.c` path causes GHC to ignore `-odir` and write beside the
source. 103500Z `resolve_relative_source_filename` used full `SOURCE_SUFFIXES`
(including `.c`) on every `no_out_optp` argv. Restrict to `HASKELL_SRC_SUFFIXES`
so hpc-bin `app/Main.hs` still absolutizes; leave relative C/asm tokens alone.

Revision 39 (162700Z diagnostic only): P-DET-OPTP-HSC2HS-DIAG.
161600Z adversarial review: Rev37/38 were semantic no-ops on Cabal-rendered
source-backed `-i` shape; exact production OptP trace still uncaptured;
package-only Cabal replay unavailable. Opt-in `GHC_JVM_OPTP_HSC2HS_DIAG=1`
records hsc2hs-only invocation traces (cwd, expanded in/out, branch/order,
source_dirs, exec_cwd, rsp hashes, ordered `-i` classification, GHC rc;
preserve rewritten rsp on failure). Off by default. No discover / bare-`-i`
semantic change.

Revision 40 (174500Z semantic): P-DET-OPTP-BARE-I-RESET.
162700Z/170000Z FACT: production hsc2hs argv is bare `-i` then attached
`-isrc/` under `h2010_library_make` with `exec_cwd=hsc2hs-tmp`. Prior
`absolutize_non_optp_path_args` treated bare `-i` as separate and consumed
`-isrc/`, leaving a relative import path → GHC-82272. Bare `-i` is GHC
import-path reset when alone or followed by a flag; attached `-iPATH`
unchanged; separate `-i` DIR only when the next token is not dash-prefixed.
No discover heuristic change.

Revision 45 (100000Z semantic): P-DET-OPTP-STAGE2-SRC-LIB-INCLUDE-MATERIALIZE.
090000Z FACT: time-1.15 CTimespec C Compiler failed with HsTime.h not found after
Rev44 redirected ``-I$out/stage2/src/<pkg>/lib/include`` to an empty SHADOW tree
(static package header present under real source lib/include; Rev44
build/lib/include materialization succeeded). Bounded fix: for ``include_dir``
paths whose $out suffix is ``stage2/src/<package>/lib/include``, invoke
``materialize_include_tree`` (same non-object filter). Still no broad
``**/lib/include`` or arbitrary $out tree copy.

Revision 46 (120000Z semantic): P-DET-OPTP-STAGE2-PACKAGE-DIST-BUILD-CONFIGURE.
110000Z FACT: host:directory-1.3.10.0 HsCpp failed with HsDirectoryConfig.h not
found after Rev45 redirected ``-I$out/stage2/build/<role>/<platform>/<pkg>/build``
to an empty SHADOW tree (configure header at real package dist ``build/`` root;
Rev43 ``build/include`` class distinct). Bounded fix: for ``include_dir`` paths
whose $out suffix is exactly six parts
``stage2/build/<host|build>/<platform>/<package>/build``, invoke
``materialize_package_dist_build_configure_headers`` (top-level regular ``.h``
only). Still no arbitrary $out tree copy.

Revision 47 (141500Z semantic): P-DET-OPTP-STAGE2-PACKAGE-DIST-BUILD-HS-INCL.
140000Z FACT: host:ghc-9.14 HsCpp failed with primop ``*.hs-incl`` not found
after Rev46 materialized only top-level ``.h`` on the same six-part package dist
``build/`` topology (20 regular ``*.hs-incl`` at real ``build/`` root). Bounded
fix: extend ``materialize_package_dist_build_configure_headers`` to also copy
top-level regular ``*.hs-incl`` (``name.endswith('.hs-incl')``); still no
``.hs``, bare ``.incl``, objects, nested trees, or arbitrary suffixes.

Revision 49 (039000Z/040000Z semantic): P-DET-OPTP-RTS-LIB-INCLUDE-GHCVERSION.
037/038 named the 199 remap UsageFile channel as absolute
``rts-1.0.3/include`` plus forced ``-include`` ghcversion. 039/040 O3:
materialize ``$out`` ``rts-[0-9]*`` include (not ``rts-headers-`` / ``rts-fs-``)
into SHADOW, inject relative ``-I``, and rebase/inject relative
``-ghcversion-file``. Package.conf read-only. Does not cover 34 minorities
or 88 stage1 non-hi. Not AC6.

Revision 49 (210000Z semantic): P-DET-OPTP-SIMPLE-OUT-INCLUDE-MATERIALIZE.
210000Z F2: stabilize rewrote ``-I$out/include`` to relative SHADOW without
copying headers (CPP UsageFile could not use the relative path until a
fixture-side materialize). Bounded fix: for ``include_dir`` whose $out suffix
is exact ``include``, invoke existing ``materialize_include_tree``. Still no
broad ``**/include`` / ``foo/include`` expansion (Rev44 bound).

Revision 49 (019000Z semantic): P-DET-OPTP-FS1-SOURCE-ARGV-OPTION-A.
018000Z implementation_permitted: for realization-$out absolute Haskell
source argv (``.hs``/``.lhs``/``.hsig``) only, rewrite to relative basename and
set ``exec_cwd`` to the module directory so SrcLoc/CallStack fingerprints do
not embed distinct $out hashes. Applied after FS2 stabilize in ``transform``
and again after shadow re-absolutize in ``ghc_argv_after_transform`` (bare
basename survives ``resolve_relative_source_filename`` early-return; second
absolutize keeps package ``cwd``). Non-SHADOW relatives are rebased when
``exec_cwd`` switches; FS2 ``SHADOW_DIRNAME/...`` tokens stay SHADOW-prefixed
and ``ensure_shadow_link_at`` makes the module dir resolve them. Non-$out
absolute sources, bare filenames, ``-package-db``, and FS2 relative SHADOW
``-I`` semantics preserved. Option (b) stable abs prefix not authorized.

Revision 49 (024000Z semantic): P-DET-OPTP-FS1-PACKAGE-ENV-REBASE-SENTINEL.
023000Z harvest: FS1 ``rebase_relative_path_args`` corrupted attached
``-package-env=-`` (and separate ``-``) by joining the sentinel to cwd.
``_rebase_rel_path`` now preserves ``-`` / ``=-`` before join (mirror
``absolutize`` ``abs_val``). Relative package-env paths still rebase.

Revision 49 (028000Z semantic): P-DET-OPTP-FS1-LEADING-DASH-REBASE.
027000Z harvest: FS1 rebase rewrote attached ``-optP-include`` to
``-optP../-include``. ``_rebase_rel_path`` now also preserves any
``value.startswith("-")`` before join (mirror ``absolutize``), keeping
``("-", "=-")`` explicit. Ordinary relative rem values still rebase.

Revision 49 (073000Z semantic): P-DET-OPTP-STAGE1-PACKAGE-DIST-BUILD-CONFIGURE.
064000Z FACT: after Rev48 bootstrap optp reuse, stage1 ``build:directory``
HsCpp failed with HsDirectoryConfig.h not found while ``host:directory``
completed and configure wrote the header under real
``stage1/build/build/<platform>/<package>/build``. Bounded fix: extend
``_is_stage2_package_dist_build_suffix`` to accept ``stage1`` as well as
``stage2`` (same six-part role/platform/package/build topology). Reuses
existing ``materialize_package_dist_build_configure_headers``. No new
materializer, logger, or flag family.

Revision 44 (080000Z semantic): P-DET-OPTP-BUILD-LIB-INCLUDE-MATERIALIZE.
070000Z FACT: time-1.15 HsCpp failed with HsTimeConfig.h not found after Rev43
redirected ``-I$out/.../build/lib/include`` to an empty SHADOW tree (configure-
generated header present under real build/lib/include). Bounded fix: for
``include_dir`` paths whose $out suffix is ``.../build/lib/include``, invoke
``materialize_include_tree`` (same non-object filter as build/include). Still
no broad ``**/include`` or arbitrary $out tree copy.

Revision 43 (060000Z semantic): P-DET-OPTP-BUILD-INCLUDE-MATERIALIZE.
032000Z FACT: ghc-internal HsCpp failed with HsBaseConfig.h/EventConfig.h not
found after Rev42 redirected ``-I$out/.../build/include`` to an empty SHADOW
tree (configure-generated headers present under real build/include). Bounded
fix: for ``include_dir`` paths whose $out suffix is ``.../build/include``,
invoke ``materialize_include_tree`` (same non-object filter as autogen).
Autogen/global-autogen and outdir copy-back unchanged; no broad $out copy.

Revision 42 (020000Z semantic): P-DET-OPTP-OUT-INCLUDES-STABLE.
Historical label retained: P-DET-OPTP-STAGE2-CONFIGURE (configure_optp_only
branch unchanged; string kept for LiveRecipeWiredTests identity pin).
Bounded rewrite of realization-$out Cabal -I and -outputdir/-odir/-hidir/-stubdir
/-hiedir into relative SHADOW_DIRNAME paths (with autogen/global-autogen
materialize + outdir copy-back) so fingerprintDynFlags includes are
realization-independent. Ordinary Haskell library --make with $out -optP only;
no_out_optp / hsc2hs Cc unchanged. No -I. / -iquote .

Revision 41 (175100Z semantic): P-DET-OPTP-NO-OUT-RSP-OUTPUTDIR.
174600Z/175000Z FACT: wire 17 cleared GHC-82272 then failed Cabal Cc of
`cbits/utils.c` (`no_out_optp`, `@rsp`, empty `source_dirs`, read-only
package cwd) at `writable_rsp_root` → `response file shadow root not
writable`. Prefer writable cwd (libffi); else first writable absolute
`-outputdir`/`-odir` under roots (same candidates as
`library_make_shadow_root`). When the chosen rsp root is not process cwd,
emit a confined absolute `@` token so GHC keeps package cwd (relative
`.c` + `-odir` placement). Do not write into the Nix source store.

Revision 38 (138000Z semantic): P-DET-OPTP-HSC2HS-ISRC-REL-SRC — production-
falsified on wire 15; see 161600Z. Prior 143500Z argv narrative superseded.

Revision 37 (131500Z semantic): P-DET-OPTP-HSC2HS-ISRC-PKGROOT — production-
falsified on wire 14; 131500Z production claims superseded by 161600Z.

Revision 34 (101500Z semantic): P-DET-OPTP-INCLUDE-IAPP-ATTACHED.
090600Z FACT: wire 9 helper `ef2a80fb…` cleared Cabal-syntax 140/140;
host:hpc-bin failed configure with GHC-49196 `Can't find app/Main.hs`
(4-line log; no OptP traces). VERIFIED: production source
`an5jpyih…-source` has `app/Main.hs`; offline GHC 9.8.4 separate
`-i /abs/app` in @rsp is compile-target not include-path; attached
`-i/abs/app` finds Main. Cabal `-i`+`app` / `-iapp` must become one
attached `-i{abs}` token like 120900Z `src`/`-isrc`.

Revision 12: P-DET-OPTP-STAGE2-BASE-INSTALL-ABI-HASH. Bounded library install
--abi-hash cwd-only shadow for captured base install argv class (--abi-hash
-fbuilding-cabal-package -XNoImplicitPrelude, no --make, no -no-hs-main, $out
-optP). Not wired. Pure --abi-hash leftover=0 passthrough unchanged.

Revision 11: P-DET-OPTP-STAGE2-BASE. Bounded library --make cwd-only shadow for
captured base argv class (--make -fbuilding-cabal-package -XNoImplicitPrelude,
no -no-hs-main, $out -optP). Not wired. Not broadening exe
is_cabal_make_optp_probe (-no-hs-main / no-primary-source class).

Revision 8: P-DET-OPTP-STAGE2-DIAG capture complete; still fail-closed; no query
broaden; no -I.; lifecycle cleanup_shadow still not in finally. Shape returned
False after wrap-probe err=no-primary-source.

Revision 7 (0rmxc88s): P-DET-OPTP-SHADOW-LIFECYCLE. Stop calling
cleanup_shadow after every wrap-ghc invocation. That rmtree of shared
.p-det-optp-out-stable unlinks sibling in-flight unique @rsp files and
surfaces as GHC 2c2ebfa8 processArgs: no arg yet (addErr without setArg
when parseResponseFile misses). cleanup_created now unlinks only this
invocation's unique ghc.*.rsp files; shared immutable shadow headers
remain for the build phase / sandbox discard. Preserve stable hashed
-optP relative strings and CPP semantics. No -I. / -iquote . .

Revision 6 (jrm84gk0): add --abi-hash to the pure-query skip allowlist
after 2c2ebfa8 DoAbiHash source+probe proof. Set ARGV_SHAPE_ON_ERROR
False for the eventual AC6 helper. Mixed leftover still fail-closed.

Revision 5 (a1k70jpn): Revision 4 query-skip plus a fail-closed redacted
argv-shape diagnostic on OptPOutStableError.

Revision 4 (gp8dpa9f): Revision 3 shadows plus a narrow query-mode skip.
Keep the stable relative -include string, copy the verified shadow under
every primary source directory (plus cwd). No -I. / -iquote . .

For an explicit allowlist of GHC 2c2ebfa8 modes that exit before any
compile or preprocess (--numeric-version PreStartup ShowNumVersion;
--print-libdir PreLoad PrintWithDynFlags LibDir; --abi-hash PostLoad
DoAbiHash with empty leftover), forward the original user argv
including -optP and @rsp byte-for-byte and create no shadows. Mixed
query+compile, --info, -E/-M, other --print-*, unknown modes, or any
source-like leftover still take the normal transform or fail closed.

GHC 2c2ebfa8 response-file semantics (GHC.Internal.ResponseFile unescape/
escape, GHC.Driver.CmdLine recursive @ expansion). Source identification
follows parseModeFlags + parseDynamicFlags leftovers, partition_args,
guessTargetId, and Finder source_exts. Fail closed when ambiguous.
"""
from __future__ import annotations

import hashlib
import json
import os
import secrets
import stat
import sys
import tempfile
import time
from pathlib import Path

SHADOW_DIRNAME = ".p-det-optp-out-stable"
MAX_RSP_DEPTH = 32
MAX_RSP_BYTES = 8 * 1024 * 1024
OPT_P = "-optP"
OBJDET = "-fobject-determinism"
BOOTSTRAP_SERIAL_JOBS = "-j1"
FWRITE = "-fwrite-if-self-recomp-flags"


def is_ghc_jobs_flag(arg: str) -> bool:
    """True for GHC --make job-count flags: -j, -jN, -j=N."""
    if arg == "-j":
        return True
    if arg.startswith("-j") and len(arg) > 2 and arg[2:].isdigit():
        return True
    if arg.startswith("-j=") and arg[3:].isdigit():
        return True
    return False


def coerce_bootstrap_serial_jobs(argv: list[str]) -> list[str]:
    """Strip GHC -j* flags and append -j1 (bootstrap Unique/SRT determinism).

    Reviewed C3 surface: only call when inject_object_determinism is False,
    or (host-link extension, see is_host_make_link_invocation) when the
    host argv will itself link an executable.
    """
    out = [a for a in argv if not is_ghc_jobs_flag(a)]
    out.append(BOOTSTRAP_SERIAL_JOBS)
    return out


_HOST_LINK_ALWAYS_EXCLUDE = frozenset({"-no-link", "-shared"})


def is_host_make_invocation(argv: list[str]) -> bool:
    """True for a make-mode GHC argv, whether or not it links.

    Mode test only -- the same one is_host_make_link_invocation applies,
    without its -o clause. Parallelism is a --make concept: -j selects
    ParMakeNumProcessors for the upsweep, and one-shot (-c), -E, -S, -M and
    the query modes have no upsweep to parallelise. Coercing -j1 there would
    append a flag the invocation cannot use, so C3-HOST-ALL coerces exactly
    the invocations where -j has an effect.

    KNOWN LATENT OVER-EXCLUSION, DOCUMENTED NOT FIXED (adversarial
    review; pinned by
    tests/provenance/test_optp_unit_backpack_host_make_exclusion.py):
    `other_primary_mode_tokens` below is `mode_token_set() - {"--make"}`,
    which includes `-unit` and `--backpack`. Per GHC's own
    GHC/Driver/Session/Mode.hs (pinned rev 2c2ebfa8), BOTH really do
    drive an upsweep GHC's compilation manager handles the same way
    --make does: `--backpack` selects `DoBackpack`, which `Main.hs:221`
    classifies `CompManager` (the same manager `--make`/`DoMake` uses);
    `-unit`'s handler (`SepArg (\\s -> addUnit s "-unit")`) never calls
    `setMode` at all -- an argv with `-unit` tokens and no other
    primary-mode flag still defaults to `doMakeMode`
    (`parseModeFlags`: `Nothing -> doMakeMode`), i.e. `-unit` is not
    really a GHC "primary mode" in the sense the other excluded tokens
    are. So in principle an argv using either for a real multi-home-unit
    `--make` build or a Backpack build would wrongly escape `-j1`
    coercion here.

    VERIFIED NO EXPOSURE TODAY, against the pinned Cabal source
    (github:stable-haskell/cabal@01d053ac98e93b24f2f93234f0dbf185c63f1a88,
    realized at /nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source at
    verification time -- re-verify against the CURRENT pin if it has
    moved, do not trust this comment blindly):
      - `-unit` (`ghcOptUnitFiles`, rendered by
        Distribution.Simple.Program.GHC.renderGhcOptions as
        `["-unit", "@" ++ unit]`) is set in exactly ONE place in the
        whole tree: cabal-install's `Distribution.Client.CmdRepl`
        (`cabal repl`/multi-repl), and that same record literal ALSO
        sets `ghcOptMode = Flag GhcModeInteractive`, which renders as
        the literal `--interactive` token. `--interactive` is a genuine
        `setMode`-driven primary mode and is already (correctly) in
        `mode_token_set()`, so every argv Cabal actually emits carrying
        `-unit` is excluded here by `--interactive` alone -- `-unit`'s
        own membership in the exclusion set changes nothing observable
        for any argv this recipe's Cabal can produce.
      - `--backpack` can never be emitted by Cabal's GHC-invocation
        renderer at all: `Distribution.Simple.Program.GHC.GhcMode` is a
        closed 5-constructor sum type (`GhcModeCompile | GhcModeLink |
        GhcModeMake | GhcModeInteractive | GhcModeAbiHash`), and
        `renderGhcOptions`'s match over `ghcOptMode` (~lines 756-764) is
        total over exactly those five -- there is no Backpack
        constructor to add a `["--backpack"]` case for.

    DECISION: document, not remove. Removing `-unit`/`--backpack` from
    the exclusion here would be behaviorally inert today (per the above)
    but widens what a review of this predicate has to reason about, and
    this file's own rule is "no behaviour change without a failing-first
    test"; there is no failing test to justify one, since nothing
    reachable through this recipe's pinned Cabal is affected either way.
    If a future Cabal bump starts setting `ghcOptUnitFiles` outside
    `CmdRepl`, drops the `GhcModeInteractive` co-occurrence, or adds a
    Backpack `GhcMode` constructor,
    test_optp_unit_backpack_host_make_exclusion.py's
    `PinnedCabalSourceEvidenceTests` trips against the new pinned source
    and this decision needs a fresh look.
    """
    # Deliberately does NOT exclude -no-link or -shared. Those are link
    # toggles, not primary modes: `--make -no-link -j <modules>` is Cabal's
    # executable COMPILE pass, the largest parallel upsweep in the build, and
    # excluding it would leave the main source of schedule-dependent Unique
    # consumption uncoerced. Only non-make primary modes are excluded.
    other_primary_mode_tokens = mode_token_set() - {"--make"}
    return not any(tok in other_primary_mode_tokens for tok in argv)


def is_host_make_link_invocation(argv: list[str]) -> bool:
    """True for a host (inject_object_determinism=True, GHC 9.14) argv that
    both compiles and links an executable in one process -- the surface
    that races on GHC's compile-completion HPT link order under -j
    (Pipeline.hs:413 hptCollectObjects unsorted; PackageTable.hs:245-249
    bare foldr in HPT insertion order; demonstrated experimentally in
    agent-scratch/2026-09-02-linkorder-experiment/CONCLUSION.json).

    Predicate (deliberately narrow; argv is already response-file-expanded,
    the same argv finalize_ghc_argv receives -- expand_response runs in
    transform() before this is ever called):

      1. make-mode: either the literal "--make" token is present, OR no
         primary-mode flag at all is present. GHC 2c2ebfa8
         GHC/Driver/Session/Mode.hs parseModeFlags (verified directly
         against the pinned source at
         /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/ghc/GHC/Driver/Session/Mode.hs,
         lines ~183-188):

             let mode = case mModeFlag of
                        Nothing     -> doMakeMode
                        Just (m, _) -> m

         -- an argv with no primary-mode flag defaults to doMakeMode, and
         Mode.hs's isCompManagerMode/isLinkMode both include DoMake, so a
         mode-less invocation goes through the same HPT-based
         compile-and-link path an explicit --make does; it is squarely
         inside the defect surface, not outside it. "No primary-mode flag
         present" is tested via mode_token_set() (the full mode_flags CLI
         vocabulary already used elsewhere in this file:
         --make/-c/-M/-E/-C/-S/--run/-unit/--backpack/--interactive/
         --abi-hash/-e/--frontend plus the help/version/--print-*/query
         family) with "--make" itself excluded from the "other flag"
         check. Any OTHER explicit primary-mode flag (including -c, which
         Mode.hs's setMode merge documents as "-c/--make are allowed
         together, and mean --make -no-link" -- so -c never actually
         links, whether or not --make also appears) still excludes.
      2. a separate "-o <path>" final-link output is present (Session.hs:
         "o" is SepArg, i.e. always a following token, never attached).
         Requiring -o is what bounds the fix to executable components
         (ghc-bin, hpc, hsc2hs, ...): boot-library --make invocations
         build many modules but name no single -o executable, so they are
         excluded and keep -j (they dominate build wall-clock and Phase 1
         evidence already shows their .o/.a outputs byte-identical).
      3. none of "-no-link", "-shared" is present (checked unconditionally;
         neither is a Mode.hs primary-mode flag, both are ordinary
         DynFlags-level flags mode_token_set() does not cover). Cabal's
         Distribution.Simple.Program.GHC.renderGhcOptions emits a
         standalone "-no-link" token for a GhcModeMake compile-only
         component; "-shared" links a dynamic library, not an executable.
         Deliberately not inspecting the -o value's file extension: GHC
         decides link-vs-no-link purely from these flags, never from the
         -o spelling, so guessing from the extension would be both
         unnecessary and wrong.
    """
    if any(tok in _HOST_LINK_ALWAYS_EXCLUDE for tok in argv):
        return False
    other_primary_mode_tokens = mode_token_set() - {"--make"}
    if any(tok in other_primary_mode_tokens for tok in argv):
        return False
    return any(argv[i] == "-o" and i + 1 < len(argv) for i in range(len(argv)))


def host_link_serial_jobs_trace_emit(before: list[str], after: list[str]) -> None:
    """Deterministic proof that a host --make link invocation matched by
    is_host_make_link_invocation actually received -j1, printed once at
    the point of coercion. -j1 is deterministic by construction only if
    the link pass actually received it; a matching output hash alone does
    not prove that (a lucky -j run can coincidentally match), so a real
    build's log must be independently greppable for this line for every
    executable link pass. Off by default (no-op, zero cost) unless
    (formerly env-gated; that gate is removed) unlike the other
    OptP*Trace mechanisms in this file this is not buffered/flushed (one
    line per matching invocation; printed immediately, not gated behind
    the v2 argv-capture subsystem those are part of). Emitted
    unconditionally: an env-gated proof the recipe never enables is no
    proof at all.
    """
    # 2026-09-02T090000Z: emitted UNCONDITIONALLY. This line is the proof
    # obligation for the C3-HOST-LINK class: -j1 is deterministic by
    # construction, but only if the link pass actually received it, and a
    # lucky -j run is byte-identical to a correct -j1 run. Gating the proof
    # behind an env var the recipe never sets made a matching hash
    # unfalsifiable. Content is deterministic (o=<$out path>, jobs_before,
    # jobs_after), so it cannot perturb reproducibility; cabal captures it
    # into $out/stage*/logs/**, where the harvest reads it.
    o_index = next((i for i in range(len(before)) if before[i] == "-o"), None)
    o_value = (
        before[o_index + 1] if o_index is not None and o_index + 1 < len(before) else "?"
    )
    # 2026-09-02T090000Z: jobs_after is read from the argv actually returned to
    # the caller, never from the BOOTSTRAP_SERIAL_JOBS constant. An adversarial
    # review found the constant form made this line a *claim* rather than an
    # *observation*: it would print jobs_after=-j1 whether or not the coercion
    # had run, which is exactly the unfalsifiability this trace exists to
    # prevent. The harvest treats this line as evidence, so it must report
    # observed state.
    jobs_before = [a for a in before if is_ghc_jobs_flag(a)]
    jobs_after = [a for a in after if is_ghc_jobs_flag(a)]
    print(
        " ".join(
            [
                HOST_LINK_SERIAL_JOBS_TRACE_PREFIX,
                "o=" + redact_diag_token(o_value),
                "jobs_before=" + (",".join(jobs_before) if jobs_before else "-"),
                "jobs_after=" + (",".join(jobs_after) if jobs_after else "-"),
            ]
        ),
        file=sys.stderr,
    )

# Phases.hs isSourceSuffix (drop 1 $ takeExtension).
SOURCE_SUFFIXES = frozenset(
    {
        "hs",
        "lhs",
        "hs-boot",
        "lhs-boot",
        "hsig",
        "lhsig",
        "hspp",
        "hscpp",
        "hc",
        "cmm",
        "cmmcpp",
        "c",
        "cpp",
        "C",
        "cc",
        "cxx",
        "s",
        "S",
        "ll",
        "bc",
        "lm_s",
        "m",
        "M",
        "mm",
        "js",
        "bkp",
    }
)
HASKELL_SRC_SUFFIXES = frozenset(
    {
        "hs",
        "lhs",
        "hs-boot",
        "lhs-boot",
        "hsig",
        "lhsig",
        "hspp",
        "hscpp",
    }
)
FINDER_SOURCE_EXTS = ("hs", "lhs", "hsig", "lhsig")
OBJECT_SUFFIXES = frozenset({"o", "O", "obj", "OBJ", "hi", "dyn_o", "p_o", "a"})

# 2c2ebfa8 Session.hs HasArg / hasArg (longest match). Frozen.
HAS_ARG_FLAGS = frozenset(
    {
        "H",
        "base-unit-id",
        "ddump-file-prefix",
        "dep-makefile",
        "dep-suffix",
        "distrust",
        "dumpdir",
        "dylib-install-name",
        "dynhisuf",
        "dynload",
        "dynohi",
        "dynosuf",
        "exclude-module",
        "fblock-layout-weights",
        "ffrontend-opt",
        "fplugin",
        "fplugin-library",
        "fplugin-opt",
        "fprof-callers",
        "framework",
        "framework-path",
        "ghcversion-file",
        "haddock-opts",
        "hcsuf",
        "hidden-module",
        "hide-package",
        "hidir",
        "hiedir",
        "hiesuf",
        "hisuf",
        "ignore-package",
        "jsem",
        "l",
        "odir",
        "ohi",
        "optCmmP",
        "optF",
        "optJSP",
        "optL",
        "optP",
        "opta",
        "optc",
        "optcxx",
        "opti",
        "optl",
        "optlas",
        "optlc",
        "optlm",
        "optlo",
        "optwindres",
        "osuf",
        "outputdir",
        "package",
        "package-conf",
        "package-db",
        "package-env",
        "package-id",
        "package-name",
        "pgmCmmP",
        "pgmF",
        "pgmJSP",
        "pgmL",
        "pgmP",
        "pgma",
        "pgmar",
        "pgmc",
        "pgmcxx",
        "pgmi",
        "pgminstall_name_tool",
        "pgml",
        "pgmlas",
        "pgmlc",
        "pgmlm",
        "pgmlo",
        "pgmotool",
        "pgmranlib",
        "pgms",
        "pgmwindres",
        "plugin-package",
        "plugin-package-id",
        "prelink-cache",
        "reexported-module",
        "stubdir",
        "syslib",
        "this-package-name",
        "this-unit-id",
        "tmpdir",
        "trust",
        "with-rtsopts",
        "working-dir",
        "-show-iface",
    }
)
# Session.hs SepArg / sepArg plus Mode.hs SepArg.
SEP_ARG_FLAGS = frozenset(
    {
        "dinline-check",
        "drule-check",
        "dyno",
        "hpcdir",
        "instantiated-with",
        "main-is",
        "o",
        "prelink-archives",
        "this-component-id",
        "e",
        "-frontend",
        "unit",
    }
)
PREFIX_FLAGS = frozenset({"I", "L"})
OPTPREFIX_FLAGS = frozenset({"i", "exclude-static-external"})
ANYSUFFIX_FLAGS = frozenset({"D", "U"})
# Mode.hs PassFlag / NoArg. body after stripping one leading '-'.
MODE_NOARG_FLAGS = frozenset(
    {
        "c",
        "M",
        "E",
        "C",
        "S",
        "-make",
        "-run",
        "-backpack",
        "-interactive",
        "-abi-hash",
        "-help",
        "-version",
        "-numeric-version",
        "-info",
        "-supported-extensions",
        "-show-options",
    }
)

# Explicit skip allowlist. CLI tokens as Cabal/GHC pass them.
# FACT 2c2ebfa8 Main.hs: ShowNumVersion prints cProjectVersion with no
# session. printSetting "LibDir" prints compilerInfo after runGhc and
# does not call main'. DoAbiHash enters main' but only fingerprints
# hiVersion plus existing .hi mi_mod_hash; empty leftover hashes
# hiVersion only and never preprocesses or emits .hi/.o (proved).
# Do not add --info, -E, -M, --version, --help, or other --print-*
# without a new source-backed review.
_I_INCLUDE_SHORTHAND_DIRS = {
    "src": "src",
    "-isrc": "src",
    "app": "app",
    "-iapp": "app",
}
_COMPONENT_SOURCE_DIR_NAMES = frozenset({"app", "src"})

QUERY_PASSTHROUGH_TOKENS = frozenset(
    {
        "--numeric-version",
        "--print-libdir",
        "--abi-hash",
    }
)

# Mode.hs printSetting keys (2c2ebfa8). LibDir is the only allowlisted
# --print-* token; the rest block skip.
PRINT_SETTING_KEYS = (
    "Project version",
    "Project Git commit id",
    "Booter version",
    "Stage",
    "Build platform",
    "Host platform",
    "Target platform",
    "Have interpreter",
    "Object splitting supported",
    "Have native code generator",
    "Support SMP",
    "Unregisterised",
    "Tables next to code",
    "RTS ways",
    "Leading underscore",
    "Debug on",
    "LibDir",
    "Global Package DB",
    "C compiler flags",
    "C compiler link flags",
)

# Mode.hs mode_flags CLI tokens. --abi-hash is also in QUERY;
# is_pure_query_passthrough checks QUERY first, so empty leftover
# --abi-hash still skips. Mixed --abi-hash plus another mode flag
# still hits this set and does not skip.
OTHER_MODE_TOKENS = frozenset(
    {
        "-?",
        "--help",
        "-V",
        "--version",
        "--info",
        "--show-options",
        "--print-prim-module",
        "--print-prim-wrappers-module",
        "--supported-languages",
        "--supported-extensions",
        "--show-packages",
        "--show-iface",
        "-c",
        "-M",
        "-E",
        "-C",
        "-S",
        "--run",
        "--make",
        "-unit",
        "--backpack",
        "--interactive",
        "--abi-hash",
        "-e",
        "--frontend",
    }
)

# Fail-closed stderr diagnostic. Never log raw argv or env.
# Set False before any AC6 run.
ARGV_SHAPE_ON_ERROR = False
MAX_SHAPE_BYTES = 768
MAX_SHAPE_TOKENS = 40
SHAPE_PREFIX = "OptPArgvShape v1"
CAPTURE_PREFIX = "OptPArgvCapture v1"
CAPTURE_V2_PREFIX = "OptPArgvCapture v2"
EXC_CAPTURE_PREFIX = "OptPCaptureExc v1"
RSP_CAPTURE_PREFIX = "OptPRspCapture v1"
PATH_TRACE_PREFIX = "OptPPathTrace v1"
H2010_PROBE_TRACE_PREFIX = "OptPH2010ProbeTrace v1"
LIBFFI_TRACE_PREFIX = "OptPLibffiTrace v1"
SHADOW_REL_TRACE_PREFIX = "OptPShadowRelTrace v1"
HOST_LINK_SERIAL_JOBS_TRACE_PREFIX = "OptPHostLinkSerialJobsTrace v1"
HSC2HS_DIAG_PREFIX = "OptPHsc2hsDiag v1"
HSC2HS_DIAG_SCHEMA = "OptPHsc2hsDiag v1"
HSC2HS_DIAG_ENV = "GHC_JVM_OPTP_HSC2HS_DIAG"
HSC2HS_DIAG_DIR_ENV = "GHC_JVM_OPTP_HSC2HS_DIAG_DIR"
HSC2HS_PATH_MARKER = "hsc2hs"
HSC2HS_CABAL_NAME = "hsc2hs.cabal"
MAX_HSC2HS_DIAG_ARGV_TOKENS = 512
MAX_HSC2HS_DIAG_ARGV_BYTES = 65536
MAX_HSC2HS_DIAG_RECORD_BYTES = 262144
# 111000Z: one-module stage1 Cabal ComponentsGraph post-rewrite argv/rsp
# capture (closes evidence_gap_live_stage1_componentsgraph_argv). Opt-in only.
# Not a generic logger; no daemon PID attribution; no DynFlags flag family.
CG_ARGV_CAPTURE_PREFIX = "OptPCgArgvCapture v1"
CG_ARGV_CAPTURE_SCHEMA = "OptPCgArgvCapture v1"
CG_ARGV_CAPTURE_ENV = "GHC_JVM_OPTP_CG_ARGV_CAPTURE"
CG_ARGV_CAPTURE_DIR_ENV = "GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR"
CG_ARGV_CAPTURE_MODULE = "Distribution.Backpack.ComponentsGraph"
CG_ARGV_CAPTURE_MARKERS = (
    "ComponentsGraph.hs",
    "Distribution/Backpack/ComponentsGraph",
    "Distribution\\Backpack\\ComponentsGraph",
    "Distribution.Backpack.ComponentsGraph",
)
MAX_CG_ARGV_CAPTURE_ARGV_TOKENS = 512
MAX_CG_ARGV_CAPTURE_ARGV_BYTES = 65536
MAX_CG_ARGV_CAPTURE_RECORD_BYTES = 262144
MAX_CG_ARGV_CAPTURE_RSP_BYTES = 262144
LIBFFI_CWD_MARKER = "/libffi-clib"
DIR_TRACE_FLAGS = ("outputdir", "odir", "hidir", "hiedir", "stubdir")
MAX_V2_SHAPE_BYTES = 4096
MAX_V2_SHAPE_TOKENS = 256
MAX_PATH_TRACE_LINES = 64
MAX_H2010_PROBE_TRACE_LINES = 64
MAX_LIBFFI_TRACE_LINES = 128
TOPO_SUFFIX_PARTS = 8
_INVOCATION_ORDINAL = 0
_PATH_TRACE_BUFFER: list[str] = []
_H2010_PROBE_TRACE_BUFFER: list[str] = []
_LIBFFI_TRACE_BUFFER: list[str] = []
SECRET_SUBSTR = (
    "password",
    "secret",
    "token",
    "api_key",
    "apikey",
    "authorization",
    "bearer",
    "private_key",
    "aws_secret",
    "-----begin",
    "ghp_",
    "gho_",
    "ghu_",
    "ghs_",
    "github_pat",
    "sk_live",
    "sk_test",
    "akia",
    "xoxb-",
    "xoxp-",
)
ERROR_CODES = {
    "no primary source directory": "no-primary-source",
    "original response file would be forwarded": "orig-rsp",
    "flag missing argument": "missing-arg",
    "missing source": "missing-source",
    "not a module name or a source file": "not-source",
    "empty source token": "empty-source",
    "source dir escapes writable tree": "source-escape",
    "optP path traversal": "optp-traversal",
    "optP path is a symlink": "optp-symlink",
    "response-file nesting exceeds limit": "rsp-depth",
    "empty response-file path": "rsp-empty",
    "response file is a symlink": "rsp-symlink",
    "response file is not a regular file": "rsp-not-file",
    "response file too large": "rsp-too-large",
}
ID_FLAG_NAMES = frozenset(
    {
        "this-unit-id",
        "this-package-name",
        "this-component-id",
        "package-id",
        "package-name",
        "package",
        "plugin-package",
        "plugin-package-id",
        "hide-package",
        "distrust",
        "ignore-package",
        "unit",
        "base-unit-id",
    }
)
PATH_FLAG_NAMES = frozenset(
    {
        "odir",
        "hidir",
        "hiedir",
        "dumpdir",
        "outputdir",
        "stubdir",
        "tmpdir",
        "working-dir",
        "ghcversion-file",
        "package-db",
        "package-conf",
        "package-env",
        "dep-makefile",
        "dyno",
        "hpcdir",
        "o",
        "ohi",
        "dynohi",
        "-show-iface",
        "framework-path",
        "I",
        "i",
        "L",
    }
)

KIND_HAS = "has"
KIND_SEP = "sep"
KIND_PREFIX = "prefix"
KIND_OPTPREFIX = "optprefix"
KIND_ANY = "any"
KIND_NOARG = "noarg"

FLAG_KIND: dict[str, str] = {}
for _n in HAS_ARG_FLAGS:
    FLAG_KIND[_n] = KIND_HAS
for _n in SEP_ARG_FLAGS:
    FLAG_KIND[_n] = KIND_SEP
for _n in PREFIX_FLAGS:
    FLAG_KIND[_n] = KIND_PREFIX
for _n in OPTPREFIX_FLAGS:
    FLAG_KIND[_n] = KIND_OPTPREFIX
for _n in ANYSUFFIX_FLAGS:
    FLAG_KIND[_n] = KIND_ANY
for _n in MODE_NOARG_FLAGS:
    FLAG_KIND[_n] = KIND_NOARG
FLAG_NAMES_LONGEST = tuple(sorted(FLAG_KIND, key=len, reverse=True))


class OptPOutStableError(Exception):
    """Fail closed. Messages must not include secrets or env dumps."""


OUTDIR_FAMILY_FLAGS = frozenset(
    {"-outputdir", "-odir", "-hidir", "-stubdir", "-hiedir"}
)
COPYBACK_ARTIFACT_SUFFIXES = (
    ".hi",
    ".o",
    ".dyn_hi",
    ".dyn_o",
    ".p_hi",
    ".p_o",
    ".hie",
    ".hc",
    ".c",
)


class TransformResult:
    def __init__(
        self,
        argv: list[str],
        created: list[str] | None = None,
        source_dirs: list[str] | None = None,
        cwd_lookup: bool = False,
        passthrough: bool = False,
        exec_cwd: str | None = None,
        copyback: list[tuple[str, str]] | None = None,
    ) -> None:
        self.argv = argv
        self.created = created if created is not None else []
        self.source_dirs = source_dirs if source_dirs is not None else []
        self.cwd_lookup = cwd_lookup
        self.passthrough = passthrough
        # When set, GHC must run with this cwd so approved-shadow relative
        # strings (cross-store fallback) resolve. None => process cwd.
        self.exec_cwd = exec_cwd
        # (shadow_outdir, real_outdir) pairs for post-GHC artifact delivery.
        self.copyback = copyback if copyback is not None else []


def posix(p: str) -> str:
    return p.replace("\\", "/")


def unescape_args(text: str) -> list[str]:
    """GHC.Internal.ResponseFile.unescapeArgs (gcc-like)."""
    args: list[str] = []
    cur: list[str] = []
    quoting = "none"
    backslash = False
    for c in text:
        if backslash:
            cur.append(c)
            backslash = False
            continue
        if c == "\\":
            backslash = True
            continue
        if quoting == "sng":
            if c == "'":
                quoting = "none"
            else:
                cur.append(c)
            continue
        if quoting == "dbl":
            if c == '"':
                quoting = "none"
            else:
                cur.append(c)
            continue
        if c.isspace():
            args.append("".join(cur))
            cur = []
            continue
        if c == "'":
            quoting = "sng"
            continue
        if c == '"':
            quoting = "dbl"
            continue
        cur.append(c)
    args.append("".join(cur))
    return [a for a in args if a]


def escape_arg(arg: str) -> str:
    """GHC.Internal.ResponseFile.escapeArg."""
    out: list[str] = []
    for c in arg:
        if c.isspace() or c in "\\'\"":
            out.append("\\")
        out.append(c)
    return "".join(out)


def escape_args(args: list[str]) -> str:
    """GHC.Internal.ResponseFile.escapeArgs (unlines)."""
    return "".join(escape_arg(a) + "\n" for a in args)


def expand_response(argv: list[str], *, depth: int = 0) -> list[str]:
    """Recursive @ expansion like GHC.Driver.CmdLine.processArgs."""
    if depth > MAX_RSP_DEPTH:
        raise OptPOutStableError("response-file nesting exceeds limit")
    out: list[str] = []
    for arg in argv:
        if arg.startswith("@") and not arg.startswith("@@"):
            path = arg[1:]
            if path == "":
                raise OptPOutStableError("empty response-file path")
            if "\x00" in path:
                raise OptPOutStableError("NUL in response-file path")
            p = Path(path)
            try:
                st = p.lstat()
            except OSError as exc:
                raise OptPOutStableError("cannot stat response file") from exc
            if stat.S_ISLNK(st.st_mode):
                raise OptPOutStableError("response file is a symlink")
            if not stat.S_ISREG(st.st_mode):
                raise OptPOutStableError("response file is not a regular file")
            if st.st_size > MAX_RSP_BYTES:
                raise OptPOutStableError("response file too large")
            try:
                text = p.read_text(encoding="utf-8")
            except (OSError, UnicodeError) as exc:
                raise OptPOutStableError("cannot read response file") from exc
            nested = unescape_args(text)
            out.extend(expand_response(nested, depth=depth + 1))
        else:
            if "\x00" in arg:
                raise OptPOutStableError("NUL in argument")
            out.append(arg)
    return out


def file_name(path: str) -> str:
    return posix(path).rsplit("/", 1)[-1]


def take_extension_no_dot(path: str) -> str:
    name = file_name(path)
    i = name.rfind(".")
    if i < 0:
        return ""
    return name[i + 1 :]


def has_extension(path: str) -> bool:
    name = file_name(path)
    return "." in name


def is_source_filename(path: str) -> bool:
    return take_extension_no_dot(path) in SOURCE_SUFFIXES


def is_haskell_src_filename(path: str) -> bool:
    return take_extension_no_dot(path) in HASKELL_SRC_SUFFIXES


def looks_like_module_name(name: str) -> bool:
    """GHC.Utils.Misc.looksLikeModuleName."""
    if not name:
        return False
    if not name[0].isupper():
        return False

    def go(cs: str) -> bool:
        if cs == "":
            return True
        if cs[0] == ".":
            return looks_like_module_name(cs[1:])
        c = cs[0]
        if c.isalnum() or c in "_'":
            return go(cs[1:])
        return False

    return go(name[1:])


def looks_like_an_input(m: str) -> bool:
    """GHC.hs looks_like_an_input on parseDynamicFlags leftovers."""
    return (
        is_source_filename(m)
        or looks_like_module_name(m)
        or m.startswith("-")
        or not has_extension(m)
    )


def drop_eq(rest: str) -> str:
    if rest.startswith("="):
        return rest[1:]
    return rest


def match_flag(body: str) -> tuple[str, str, str] | None:
    """Longest flagName prefix like GHC.Driver.CmdLine.findArg."""
    for name in FLAG_NAMES_LONGEST:
        if body.startswith(name):
            rest = body[len(name) :]
            kind = FLAG_KIND[name]
            if kind == KIND_NOARG and rest != "":
                continue
            if kind == KIND_SEP and rest != "":
                continue
            if kind == KIND_PREFIX and rest == "":
                continue
            return name, rest, kind
    return None


def split_path_list(p: str) -> list[str]:
    if p == "":
        return []
    return [x for x in p.split(":") if x != ""]


def consume_dyn_flags(argv: list[str]) -> tuple[list[str], list[str]]:
    """parseModeFlags + parseDynamicFlags: leftovers and -i import paths.

    Default importPaths is ["."] until bare -i clears (OptPrefix).
    Unknown dash tokens become leftovers (GHC spare). Fail closed when a
    known HasArg/SepArg is missing its argument.
    """
    leftovers: list[str] = []
    import_paths: list[str] = ["."]
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--":
            leftovers.extend(argv[i + 1 :])
            break
        if arg == "-" or not arg.startswith("-"):
            leftovers.append(arg)
            i += 1
            continue
        if arg == "-x" or arg.startswith("-x") and len(arg) > 2:
            leftovers.append(arg)
            i += 1
            continue
        body = arg[1:]
        matched = match_flag(body)
        if matched is None:
            leftovers.append(arg)
            i += 1
            continue
        _name, rest, kind = matched
        rest_no_eq = drop_eq(rest)
        if kind == KIND_NOARG:
            i += 1
            continue
        if kind in (KIND_PREFIX, KIND_ANY, KIND_OPTPREFIX) or (
            kind == KIND_HAS and rest_no_eq != ""
        ):
            if kind == KIND_OPTPREFIX and _name == "i":
                if rest_no_eq == "":
                    import_paths = []
                else:
                    import_paths.extend(split_path_list(rest_no_eq))
            i += 1
            continue
        if kind in (KIND_HAS, KIND_SEP):
            if i + 1 >= len(argv):
                raise OptPOutStableError("flag missing argument")
            i += 2
            continue
        i += 1
    return leftovers, import_paths


def start_phase_is_object(suff: str) -> bool:
    return take_extension_no_dot("x." + suff) in OBJECT_SUFFIXES or suff in OBJECT_SUFFIXES


def partition_args(fileish: list[str]) -> list[str]:
    """GHC.hs partition_args: return source strings (not objects)."""
    srcs: list[str] = []
    i = 0
    x_suff: str | None = None
    while i < len(fileish):
        arg = fileish[i]
        if arg == "-x":
            if i + 1 >= len(fileish):
                raise OptPOutStableError("-x missing suffix")
            suff = fileish[i + 1]
            i += 2
            if suff == "none":
                x_suff = None
                continue
            if start_phase_is_object(suff):
                while i < len(fileish) and fileish[i] != "-x":
                    i += 1
                continue
            x_suff = suff
            continue
        if x_suff is not None:
            srcs.append(arg)
            i += 1
            continue
        if looks_like_an_input(arg):
            srcs.append(arg)
        i += 1
    return srcs


def join_cwd(cwd: str, path: str) -> str:
    if os.path.isabs(path):
        return path
    return os.path.join(cwd, path)


def lstat_regular_not_link(path: str) -> os.stat_result:
    try:
        st = os.lstat(path)
    except OSError as exc:
        raise OptPOutStableError("source path not a readable file") from exc
    if stat.S_ISLNK(st.st_mode):
        raise OptPOutStableError("source path is a symlink")
    if not stat.S_ISREG(st.st_mode):
        raise OptPOutStableError("source path is not a regular file")
    return st


def module_rel_path(mod: str) -> str:
    if not looks_like_module_name(mod):
        raise OptPOutStableError("not a module name")
    return mod.replace(".", "/")


def existing_regular(path: str) -> bool:
    try:
        st = os.lstat(path)
    except OSError:
        return False
    return stat.S_ISREG(st.st_mode) and not stat.S_ISLNK(st.st_mode)


def existing_directory(path: str) -> bool:
    try:
        return os.path.isdir(path)
    except OSError:
        return False


def resolve_via_finder(mod: str, import_paths: list[str], cwd: str) -> str:
    """Unique home-package source hit (Finder source_exts). Fail closed if 0 or >1 dirs."""
    rel = module_rel_path(mod)
    hits: list[str] = []
    for ip in import_paths:
        base = join_cwd(cwd, ip)
        found_here: list[str] = []
        for ext in FINDER_SOURCE_EXTS:
            cand = os.path.join(base, rel + "." + ext)
            if existing_regular(cand):
                found_here.append(cand)
        if len(found_here) > 1:
            raise OptPOutStableError("ambiguous module source in one import dir")
        if found_here:
            hits.append(found_here[0])
    if len(hits) == 0:
        raise OptPOutStableError("missing source")
    if len(hits) > 1:
        raise OptPOutStableError("ambiguous module source")
    lstat_regular_not_link(hits[0])
    return hits[0]


def guess_target_file(token: str, import_paths: list[str], cwd: str) -> str:
    """guessTargetId then Finder for TargetModule. Fail closed on stdin elsewhere."""
    if token == "" or "\x00" in token:
        raise OptPOutStableError("empty source token")
    if token.startswith("*"):
        token = token[1:]
    if is_haskell_src_filename(token) or is_source_filename(token):
        path = join_cwd(cwd, token)
        if not existing_regular(path):
            raise OptPOutStableError("missing source")
        lstat_regular_not_link(path)
        return path
    hs = join_cwd(cwd, token + ".hs")
    lhs = join_cwd(cwd, token + ".lhs")
    hs_ok = existing_regular(hs)
    lhs_ok = existing_regular(lhs)
    if hs_ok and lhs_ok:
        raise OptPOutStableError("ambiguous source")
    if hs_ok:
        lstat_regular_not_link(hs)
        return hs
    if lhs_ok:
        lstat_regular_not_link(lhs)
        return lhs
    if looks_like_module_name(token):
        return resolve_via_finder(token, import_paths, cwd)
    raise OptPOutStableError("not a module name or a source file")


def writable_roots(cwd: str, out: str) -> list[str]:
    roots = [os.path.realpath(cwd)]
    if out:
        roots.append(os.path.realpath(out))
    return roots


def is_under_root(path: str, root: str) -> bool:
    p = os.path.realpath(path)
    r = os.path.realpath(root)
    if p == r:
        return True
    return p.startswith(r.rstrip("/") + os.sep)


def is_under_any(path: str, roots: list[str]) -> bool:
    return any(is_under_root(path, r) for r in roots)


def path_trace_enabled() -> bool:
    if libffi_trace_enabled() and os.environ.get("GHC_JVM_OPTP_CAPTURE_PATH_TRACE") == "1":
        return capture_on_error_enabled() and capture_v2_enabled()
    return (
        capture_on_error_enabled()
        and os.environ.get("GHC_JVM_OPTP_CAPTURE_V2") == "1"
        and os.environ.get("GHC_JVM_OPTP_CAPTURE_PATH_TRACE") == "1"
    )


def path_trace_reset() -> None:
    global _INVOCATION_ORDINAL, _PATH_TRACE_BUFFER, _H2010_PROBE_TRACE_BUFFER
    _INVOCATION_ORDINAL = 0
    _PATH_TRACE_BUFFER = []
    _H2010_PROBE_TRACE_BUFFER = []


def path_trace_begin_invocation() -> int:
    global _INVOCATION_ORDINAL
    _INVOCATION_ORDINAL += 1
    return _INVOCATION_ORDINAL


def topo_anonymize_part(part: str) -> str:
    if part == "":
        return ""
    if part == "store":
        return "<store>"
    if looks_secret(part):
        return "<redacted>"
    if "-" in part:
        tail = part.split("-", 1)[-1]
        if tail and tail[0].isalpha() and not tail.startswith("."):
            return "<store>/" + tail
    return part


def topo_suffix(path: str) -> str:
    if looks_secret(path):
        return "<redacted>"
    p = posix(os.path.normpath(path))
    parts = [x for x in p.split("/") if x != ""]
    anon = [topo_anonymize_part(x) for x in parts]
    if len(anon) > TOPO_SUFFIX_PARTS:
        anon = anon[-TOPO_SUFFIX_PARTS:]
    return "/".join(anon) if anon else "."


def topo_hash(path: str) -> str:
    if looks_secret(path):
        return "redacted"
    return hashlib.sha256(topo_suffix(path).encode("ascii", "replace")).hexdigest()[:16]


def resolve_path_for_trace(raw: str, cwd: str) -> str:
    if raw == "" or looks_secret(raw):
        return raw
    if os.path.isabs(raw):
        return raw
    return join_cwd(cwd, raw)


def path_stat_fields(raw: str, cwd: str, roots: list[str]) -> dict[str, str]:
    """Sanitized path fields for OptPPathTrace. Never emits raw store paths."""
    if looks_secret(raw):
        return {
            "topo": "<redacted>",
            "topo_h": "redacted",
            "raw_eq_real": "?",
            "symlink": "?",
            "exists": "?",
            "is_dir": "?",
            "w_ok": "?",
            "under_root": "?",
        }
    joined = resolve_path_for_trace(raw, cwd)
    try:
        real = os.path.realpath(joined)
    except OSError:
        real = joined
    topo = topo_suffix(real)
    fields: dict[str, str] = {
        "topo": topo,
        "topo_h": topo_hash(real),
        "raw_eq_real": "1" if posix(os.path.normpath(joined)) == posix(real) else "0",
        "symlink": "0",
        "exists": "0",
        "is_dir": "0",
        "w_ok": "0",
        "under_root": "1" if is_under_any(real, roots) else "0",
    }
    try:
        st = os.lstat(joined)
        fields["exists"] = "1"
        fields["symlink"] = "1" if stat.S_ISLNK(st.st_mode) else "0"
        fields["is_dir"] = "1" if stat.S_ISDIR(st.st_mode) else "0"
        if stat.S_ISDIR(st.st_mode):
            fields["w_ok"] = "1" if os.access(real, os.W_OK) else "0"
    except OSError:
        pass
    return fields


def path_trace_emit(
    *,
    evt: str,
    role: str,
    flag: str = "-",
    branch: str = "-",
    raw: str = "",
    cwd: str = ".",
    roots: list[str] | None = None,
    ord_override: int | None = None,
) -> None:
    if not path_trace_enabled():
        return
    if len(_PATH_TRACE_BUFFER) >= MAX_PATH_TRACE_LINES:
        return
    roots = roots if roots is not None else []
    ord_n = ord_override if ord_override is not None else _INVOCATION_ORDINAL
    st = path_stat_fields(raw if raw else cwd, cwd, roots)
    parts = [
        PATH_TRACE_PREFIX,
        "ord=" + str(ord_n),
        "evt=" + evt,
        "role=" + role,
        "flag=" + flag,
        "branch=" + branch,
        "topo=" + st["topo"],
        "topo_h=" + st["topo_h"],
        "raw_eq_real=" + st["raw_eq_real"],
        "symlink=" + st["symlink"],
        "exists=" + st["exists"],
        "is_dir=" + st["is_dir"],
        "w_ok=" + st["w_ok"],
        "under_root=" + st["under_root"],
    ]
    _PATH_TRACE_BUFFER.append(" ".join(parts))


def path_trace_flush() -> None:
    if not path_trace_enabled():
        return
    for line in _PATH_TRACE_BUFFER:
        print(line, file=sys.stderr)
    _PATH_TRACE_BUFFER.clear()


def h2010_probe_trace_enabled() -> bool:
    return (
        capture_on_error_enabled()
        and capture_v2_enabled()
        and os.environ.get("GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE") == "1"
    )


def h2010_probe_trace_reset() -> None:
    global _H2010_PROBE_TRACE_BUFFER
    _H2010_PROBE_TRACE_BUFFER = []


def h2010_probe_trace_emit(line: str) -> None:
    if not h2010_probe_trace_enabled():
        return
    if len(_H2010_PROBE_TRACE_BUFFER) >= MAX_H2010_PROBE_TRACE_LINES:
        return
    _H2010_PROBE_TRACE_BUFFER.append(line)


def h2010_probe_trace_flush() -> None:
    if not h2010_probe_trace_enabled():
        return
    for line in _H2010_PROBE_TRACE_BUFFER:
        print(line, file=sys.stderr)
    _H2010_PROBE_TRACE_BUFFER.clear()


def libffi_trace_enabled() -> bool:
    return (
        capture_on_error_enabled()
        and capture_v2_enabled()
        and os.environ.get("GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE") == "1"
    )


def is_libffi_invocation_cwd(cwd: str) -> bool:
    p = posix(os.path.normpath(cwd))
    return LIBFFI_CWD_MARKER in p


def libffi_stage_from_cwd(cwd: str) -> str:
    p = posix(os.path.normpath(cwd))
    if "/stage2/" in p:
        return "stage2"
    if "/stage1/" in p:
        return "stage1"
    return "other"


def libffi_trace_reset() -> None:
    global _LIBFFI_TRACE_BUFFER
    _LIBFFI_TRACE_BUFFER = []


def libffi_trace_emit(line: str) -> None:
    if not libffi_trace_enabled():
        return
    if len(_LIBFFI_TRACE_BUFFER) >= MAX_LIBFFI_TRACE_LINES:
        return
    _LIBFFI_TRACE_BUFFER.append(LIBFFI_TRACE_PREFIX + " " + line)


def libffi_trace_flush() -> None:
    if not libffi_trace_enabled():
        return
    for line in _LIBFFI_TRACE_BUFFER:
        print(line, file=sys.stderr)
    _LIBFFI_TRACE_BUFFER.clear()


def libffi_trace_record_enter(user: list[str], cwd: str, out: str) -> None:
    ord_n = _INVOCATION_ORDINAL
    stage = libffi_stage_from_cwd(cwd)
    had_rsp = 1 if argv_had_response_file(user) else 0
    libffi_trace_emit(
        "ord="
        + str(ord_n)
        + " phase=enter stage="
        + stage
        + " rsp="
        + str(had_rsp)
        + " topo="
        + topo_suffix(cwd)
        + " topo_h="
        + topo_hash(cwd)
    )
    try:
        expanded = expand_response(user)
        branch, order = resolve_transform_branch(expanded, out)
        libffi_trace_emit(
            "ord="
            + str(ord_n)
            + " phase=branch name="
            + branch
            + " order="
            + str(order)
            + " n="
            + str(len(expanded))
        )
    except OptPOutStableError as exc:
        libffi_trace_emit(
            "ord="
            + str(ord_n)
            + " phase=expand err="
            + error_code(exc)
        )


def libffi_trace_emit_argv_capture(user: list[str], exc: BaseException | None = None) -> None:
    if not libffi_trace_enabled():
        return
    print(
        argv_shape_line(
            user,
            exc,
            prefix=CAPTURE_V2_PREFIX,
            max_tokens=MAX_V2_SHAPE_TOKENS,
            max_bytes=MAX_V2_SHAPE_BYTES,
        ),
        file=sys.stderr,
    )
    rsp_line = rsp_capture_line(user)
    if rsp_line is not None:
        print(rsp_line, file=sys.stderr)
    if exc is not None:
        print(exc_capture_line(exc), file=sys.stderr)


def libffi_trace_record_exit(rc: int, exc: BaseException | None = None) -> None:
    ord_n = _INVOCATION_ORDINAL
    if exc is not None:
        libffi_trace_emit(
            "ord="
            + str(ord_n)
            + " phase=error rc="
            + str(rc)
            + " err="
            + error_code(exc)
        )
    else:
        libffi_trace_emit("ord=" + str(ord_n) + " phase=exit rc=" + str(rc))


H2010_CLAUSE_ORDER = (
    "make",
    "building_cabal",
    "haskell2010",
    "nip_absent",
    "no_hs_main_absent",
    "hide_all",
    "optp_include",
    "out_macro",
    "outputdir_or_odir",
    "mod_ge_1",
    "forbidden_absent",
    "query_absent",
)


def h2010_probe_clause_snapshot(
    expanded: list[str], out: str, user_argv: list[str]
) -> dict[str, int]:
    """Sanitized predicate clause booleans mirroring is_cabal_library_make_haskell2010_optp_probe."""
    mod_cnt = cabal_library_module_leftover_count(expanded)
    forbidden_absent = not any(
        f in expanded for f in ("-c", "-E", "-M", "-S", "-C", "--interactive", "--info")
    )
    query_absent = not any(tok in QUERY_PASSTHROUGH_TOKENS for tok in expanded)
    has_outdir = (
        expanded_flag_path(expanded, "outputdir") is not None
        or expanded_flag_path(expanded, "odir") is not None
    )
    return {
        "make": 1 if "--make" in expanded else 0,
        "building_cabal": 1 if "-fbuilding-cabal-package" in expanded else 0,
        "haskell2010": 1 if "-XHaskell2010" in expanded else 0,
        "nip_absent": 1 if "-XNoImplicitPrelude" not in expanded else 0,
        "no_hs_main_absent": 1 if "-no-hs-main" not in expanded else 0,
        "hide_all": 1 if "-hide-all-packages" in expanded else 0,
        "optp_include": 1 if "-optP-include" in expanded else 0,
        "out_macro": 1 if bool(collect_out_optp_files(expanded, out)) else 0,
        "outputdir_or_odir": 1 if has_outdir else 0,
        "mod_ge_1": 1 if mod_cnt >= 1 else 0,
        "mod": mod_cnt,
        "forbidden_absent": 1 if forbidden_absent else 0,
        "query_absent": 1 if query_absent else 0,
        "rsp": 1 if argv_had_response_file(user_argv) else 0,
        "n": len(expanded),
    }


def h2010_probe_first_fail_clause(clauses: dict[str, int]) -> str:
    for name in H2010_CLAUSE_ORDER:
        if clauses.get(name, 0) != 1:
            if name == "nip_absent":
                return "nip_present"
            if name == "no_hs_main_absent":
                return "no_hs_main"
            if name == "mod_ge_1":
                return "mod_zero"
            return name
    return "none"


def h2010_probe_trace_record_predicate(
    expanded: list[str], out: str, user_argv: list[str]
) -> dict[str, int]:
    if not h2010_probe_trace_enabled():
        return {}
    clauses = h2010_probe_clause_snapshot(expanded, out, user_argv)
    probe = is_cabal_library_make_haskell2010_optp_probe(expanded, out)
    fail_clause = h2010_probe_first_fail_clause(clauses) if not probe else "none"
    parts = [
        H2010_PROBE_TRACE_PREFIX,
        "ord=" + str(_INVOCATION_ORDINAL),
        "phase=predicate",
        "make=" + str(clauses["make"]),
        "building_cabal=" + str(clauses["building_cabal"]),
        "haskell2010=" + str(clauses["haskell2010"]),
        "nip_absent=" + str(clauses["nip_absent"]),
        "no_hs_main_absent=" + str(clauses["no_hs_main_absent"]),
        "hide_all=" + str(clauses["hide_all"]),
        "optp_include=" + str(clauses["optp_include"]),
        "out_macro=" + str(clauses["out_macro"]),
        "outputdir_or_odir=" + str(clauses["outputdir_or_odir"]),
        "mod=" + str(clauses["mod"]),
        "forbidden_absent=" + str(clauses["forbidden_absent"]),
        "query_absent=" + str(clauses["query_absent"]),
        "rsp=" + str(clauses["rsp"]),
        "n=" + str(clauses["n"]),
        "h2010_probe=" + ("1" if probe else "0"),
        "fail_clause=" + fail_clause,
    ]
    h2010_probe_trace_emit(" ".join(parts))
    return clauses


def h2010_probe_trace_record_branch(branch: str, order: int) -> None:
    if not h2010_probe_trace_enabled():
        return
    h2010_probe_trace_emit(
        " ".join(
            [
                H2010_PROBE_TRACE_PREFIX,
                "ord=" + str(_INVOCATION_ORDINAL),
                "phase=branch",
                "name=" + branch,
                "order=" + str(order),
            ]
        )
    )


def h2010_probe_trace_record_shadow(
    *,
    role: str,
    branch: str,
    raw: str,
    cwd: str,
    roots: list[str],
) -> None:
    if not h2010_probe_trace_enabled():
        return
    st = path_stat_fields(raw, cwd, roots)
    h2010_probe_trace_emit(
        " ".join(
            [
                H2010_PROBE_TRACE_PREFIX,
                "ord=" + str(_INVOCATION_ORDINAL),
                "phase=shadow",
                "role=" + role,
                "branch=" + branch,
                "topo=" + st["topo"],
                "topo_h=" + st["topo_h"],
                "w_ok=" + st["w_ok"],
            ]
        )
    )


def resolve_transform_branch(expanded: list[str], out: str) -> tuple[str, int]:
    """Mirror transform() probe order without side effects."""
    if is_pure_query_passthrough(expanded):
        return "query_passthrough", 0
    if not collect_out_optp_files(expanded, out):
        return "no_out_optp", 0
    if is_configure_optp_only_probe(expanded, out):
        return "configure_optp_only", 1
    if is_cabal_make_optp_probe(expanded, out):
        return "cabal_make", 2
    if is_cabal_library_make_optp_probe(expanded, out):
        return "nip_library_make", 3
    if is_cabal_library_make_haskell2010_optp_probe(expanded, out):
        return "h2010_library_make", 4
    if is_cabal_library_abi_hash_install_optp_probe(expanded, out):
        return "abi_hash_install", 5
    if is_cabal_library_abi_hash_haskell2010_install_optp_probe(expanded, out):
        return "h2010_abi_hash_install", 6
    return "identify_source_dirs", 7


def collect_dir_flag_candidates(
    expanded: list[str], cwd: str
) -> list[tuple[str, str]]:
    """Every parsed dir-flag absolute path in argv order."""
    found: list[tuple[str, str]] = []
    i = 0
    n = len(expanded)
    while i < n:
        arg = expanded[i]
        if not arg.startswith("-") or arg == "-":
            i += 1
            continue
        body = arg[1:]
        matched = match_flag(body)
        if matched is None:
            i += 1
            continue
        name, rest, kind = matched
        if name not in DIR_TRACE_FLAGS:
            i += 1
            continue
        rest_no_eq = drop_eq(rest)
        val: str | None = None
        if kind in (KIND_PREFIX, KIND_ANY, KIND_OPTPREFIX) or (
            kind == KIND_HAS and rest_no_eq != ""
        ):
            val = rest_no_eq if rest_no_eq != "" else rest
        elif kind in (KIND_HAS, KIND_SEP):
            if i + 1 < n:
                val = expanded[i + 1]
                if not os.path.isabs(val):
                    val = join_cwd(cwd, val)
                found.append((name, val))
                i += 2
                continue
        if val is not None:
            if not os.path.isabs(val):
                val = join_cwd(cwd, val)
            found.append((name, val))
        i += 1
    return found


def expanded_flag_path(expanded: list[str], flag_name: str) -> str | None:
    """First absolute path argument for a HasArg/SepArg/PREFIX flag in expanded argv."""
    i = 0
    n = len(expanded)
    while i < n:
        arg = expanded[i]
        if not arg.startswith("-") or arg == "-":
            i += 1
            continue
        body = arg[1:]
        matched = match_flag(body)
        if matched is None:
            i += 1
            continue
        name, rest, kind = matched
        if name != flag_name:
            i += 1
            continue
        rest_no_eq = drop_eq(rest)
        if kind in (KIND_PREFIX, KIND_ANY, KIND_OPTPREFIX) or (
            kind == KIND_HAS and rest_no_eq != ""
        ):
            val = rest_no_eq if rest_no_eq != "" else rest
            if val.startswith("/"):
                return val
            i += 1
            continue
        if kind in (KIND_HAS, KIND_SEP):
            if i + 1 >= n:
                raise OptPOutStableError("flag missing argument")
            val = expanded[i + 1]
            if val.startswith("/"):
                return val
            i += 2
            continue
        i += 1
    return None


def library_make_shadow_root(
    cwd: str, expanded: list[str], out: str, roots: list[str]
) -> str:
    """Writable directory for library --make -optP shadow materialization.

    FACT (700000Z v2 capture): Cabal-syntax host configure `--make` with
    `is_cabal_library_make_optp_probe` true fails `materialize_one` at
    `os.access(dest_root, W_OK)` when dest_root is read-only process cwd.
    Prefer cwd when writable; else first writable `-outputdir` or `-odir`
    under roots (captured argv sets both to package `build/`).
    """
    ord_n = _INVOCATION_ORDINAL
    if path_trace_enabled():
        path_trace_emit(
            evt="cwd_role",
            role="process_cwd",
            flag="-",
            raw=cwd,
            cwd=cwd,
            roots=roots,
            ord_override=ord_n,
        )
        for flag_name, val in collect_dir_flag_candidates(expanded, cwd):
            path_trace_emit(
                evt="dir_flag",
                role="parsed",
                flag=flag_name,
                raw=val,
                cwd=cwd,
                roots=roots,
                ord_override=ord_n,
            )
    cwd_real = os.path.realpath(cwd)
    candidates: list[str] = []
    if os.path.isdir(cwd_real) and is_under_any(cwd_real, roots):
        candidates.append(cwd_real)
    for flag_name in ("outputdir", "odir"):
        val = expanded_flag_path(expanded, flag_name)
        if val is None:
            continue
        p = os.path.realpath(val)
        if os.path.isdir(p) and is_under_any(p, roots) and p not in candidates:
            candidates.append(p)
    for idx, candidate in enumerate(candidates):
        role = "cwd" if idx == 0 and candidate == cwd_real else "dir_flag"
        flag = "-" if role == "cwd" else "outputdir|odir"
        if path_trace_enabled():
            path_trace_emit(
                evt="candidate",
                role=role,
                flag=flag,
                raw=candidate,
                cwd=cwd,
                roots=roots,
                ord_override=ord_n,
            )
        if os.access(candidate, os.W_OK):
            if path_trace_enabled():
                path_trace_emit(
                    evt="selected",
                    role="library_make_shadow",
                    flag=flag,
                    branch="writable",
                    raw=candidate,
                    cwd=cwd,
                    roots=roots,
                    ord_override=ord_n,
                )
            h2010_probe_trace_record_shadow(
                role="library_make_shadow",
                branch="writable",
                raw=candidate,
                cwd=cwd,
                roots=roots,
            )
            return candidate
    if path_trace_enabled():
        path_trace_emit(
            evt="reject",
            role="library_make_shadow",
            flag="-",
            branch="no_writable_candidate",
            raw=cwd,
            cwd=cwd,
            roots=roots,
            ord_override=ord_n,
        )
    h2010_probe_trace_record_shadow(
        role="library_make_shadow",
        branch="no_writable_candidate",
        raw=cwd,
        cwd=cwd,
        roots=roots,
    )
    raise OptPOutStableError("source dir is not writable")


def source_dir_of(path: str) -> str:
    d = os.path.dirname(path)
    if d == "":
        return "."
    return d


def identify_source_dirs(argv: list[str], cwd: str, out: str) -> tuple[list[str], bool]:
    """Primary source directories for this GHC invocation. Fail closed."""
    leftovers, import_paths = consume_dyn_flags(argv)
    src_tokens = partition_args(leftovers)
    cwd_real = os.path.realpath(cwd)
    roots = writable_roots(cwd, out)
    dirs: list[str] = []
    cwd_lookup = False
    seen: set[str] = set()
    stdin = False
    had_named = False
    for tok in src_tokens:
        if tok.startswith("-") and tok not in ("-",):
            continue
        if tok == "-":
            stdin = True
            cwd_lookup = True
            continue
        had_named = True
        path = guess_target_file(tok, import_paths, cwd)
        parent = source_dir_of(path)
        parent_abs = parent if os.path.isabs(parent) else os.path.join(cwd, parent)
        parent_real = os.path.realpath(parent_abs)
        if not is_under_any(parent_real, roots):
            raise OptPOutStableError("source dir escapes writable tree")
        if parent_real == cwd_real:
            cwd_lookup = True
        if parent_real not in seen:
            seen.add(parent_real)
            dirs.append(parent_real)
    if stdin:
        cwd_lookup = True
    # FACT (cheap Darwin clang probe): `-include REL` opens REL relative
    # to process cwd, not dirname(source). Nested `#include "REL"` and
    # documented GCC -include still use dirname(source). Copy cwd always
    # for -include lookup, and every primary source dir for quote-include.
    cwd_lookup = True
    if cwd_real not in seen:
        dirs.append(cwd_real)
        seen.add(cwd_real)
    if not dirs:
        raise OptPOutStableError("no primary source directory")
    if had_named is False and not stdin:
        raise OptPOutStableError("no primary source directory")
    return dirs, cwd_lookup


def out_relative_suffix(abs_path: str, out: str) -> str | None:
    """Return $out-relative posix suffix, or None if not under $out."""
    p = posix(os.path.normpath(abs_path))
    o = posix(os.path.normpath(out)).rstrip("/")
    if not p.startswith("/") or not o.startswith("/"):
        return None
    if p == o:
        return None
    prefix = o + "/"
    if not p.startswith(prefix):
        return None
    rel = p[len(prefix) :]
    parts = [x for x in rel.split("/") if x]
    if not parts or any(x == ".." for x in parts):
        raise OptPOutStableError("optP path traversal")
    if rel.startswith("/") or rel.startswith("../"):
        raise OptPOutStableError("optP path traversal")
    if SHADOW_DIRNAME in parts:
        raise OptPOutStableError("malicious optP suffix")
    return "/".join(parts)


def verify_regular_file_under_out(abs_path: str, out: str) -> None:
    p = Path(abs_path)
    try:
        st = p.lstat()
    except OSError as exc:
        raise OptPOutStableError("optP path not a readable file") from exc
    if stat.S_ISLNK(st.st_mode):
        raise OptPOutStableError("optP path is a symlink")
    if not stat.S_ISREG(st.st_mode):
        raise OptPOutStableError("optP path is not a regular file")
    real_p = os.path.realpath(abs_path)
    real_o = os.path.realpath(out)
    if not (
        real_p == real_o or real_p.startswith(real_o.rstrip("/") + os.sep)
    ):
        raise OptPOutStableError("optP realpath escapes $out")
    if posix(real_p) == posix(real_o):
        raise OptPOutStableError("optP path is $out itself")


def atomic_copy(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists():
        if dest.is_symlink():
            raise OptPOutStableError("shadow dest is a symlink")
        if dest.read_bytes() == src.read_bytes():
            return
        raise OptPOutStableError("shadow dest exists with different bytes")
    fd, tmp = tempfile.mkstemp(
        prefix=".tmp.",
        suffix="." + dest.name,
        dir=str(dest.parent),
    )
    os.close(fd)
    tmp_path = Path(tmp)
    try:
        data = src.read_bytes()
        tmp_path.write_bytes(data)
        os.replace(tmp_path, dest)
    except Exception:
        try:
            tmp_path.unlink()
        except OSError:
            pass
        raise
    if dest.read_bytes() != src.read_bytes():
        raise OptPOutStableError("shadow copy is not byte-identical")


def hashed_rel(suffix: str) -> str:
    return SHADOW_DIRNAME + "/" + suffix


def materialize_one(
    abs_path: str,
    out: str,
    dest_root: str,
    roots: list[str],
    *,
    cwd: str = ".",
) -> str:
    """Copy abs_path to dest_root/SHADOW/suffix. Return dest path."""
    ord_n = _INVOCATION_ORDINAL
    if path_trace_enabled():
        path_trace_emit(
            evt="materialize",
            role="dest_root",
            flag="-",
            raw=dest_root,
            cwd=cwd,
            roots=roots,
            ord_override=ord_n,
        )
    suffix = out_relative_suffix(abs_path, out)
    if suffix is None:
        raise OptPOutStableError("internal: not under $out")
    verify_regular_file_under_out(abs_path, out)
    if not os.path.isdir(dest_root):
        if path_trace_enabled():
            path_trace_emit(
                evt="reject",
                role="materialize_one",
                flag="-",
                branch="not_a_directory",
                raw=dest_root,
                cwd=cwd,
                roots=roots,
                ord_override=ord_n,
            )
        h2010_probe_trace_record_shadow(
            role="materialize_one",
            branch="not_a_directory",
            raw=dest_root,
            cwd=cwd,
            roots=roots,
        )
        raise OptPOutStableError("source dir is not a directory")
    if not os.access(dest_root, os.W_OK):
        if path_trace_enabled():
            path_trace_emit(
                evt="reject",
                role="materialize_one",
                flag="-",
                branch="dest_root_not_writable",
                raw=dest_root,
                cwd=cwd,
                roots=roots,
                ord_override=ord_n,
            )
        h2010_probe_trace_record_shadow(
            role="materialize_one",
            branch="dest_root_not_writable",
            raw=dest_root,
            cwd=cwd,
            roots=roots,
        )
        raise OptPOutStableError("source dir is not writable")
    dest = Path(dest_root) / SHADOW_DIRNAME / Path(*suffix.split("/"))
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest_parent_real = os.path.realpath(str(dest.parent))
    if not is_under_any(dest_parent_real, roots):
        raise OptPOutStableError("shadow dest escapes writable tree")
    if SHADOW_DIRNAME not in dest_parent_real.split(os.sep):
        raise OptPOutStableError("shadow dest not under shadow dirname")
    atomic_copy(Path(abs_path), dest)
    dest_real = os.path.realpath(str(dest))
    if not is_under_any(dest_real, roots):
        raise OptPOutStableError("shadow dest escapes writable tree")
    if dest.read_bytes() != Path(abs_path).read_bytes():
        raise OptPOutStableError("shadow copy is not byte-identical")
    return dest_real


def maybe_out_file(value: str, out: str) -> str | None:
    if not value.startswith("/") or "\x00" in value:
        return None
    o = posix(os.path.normpath(out)).rstrip("/")
    raw = posix(value)
    if raw == o or raw.startswith(o + "/"):
        suffix = out_relative_suffix(value, out)
        if suffix is None:
            raise OptPOutStableError("optP path traversal")
        return suffix
    return None


_STORE_HASH_COMPONENT = __import__("re").compile(r"^[0-9a-z]{32}-[A-Za-z0-9._+-]+$")


def rel_has_store_hash_component(rel: str) -> bool:
    """True if any relative path component embeds a nix store hash prefix."""
    for part in rel.split("/"):
        if part in ("", ".", ".."):
            continue
        if _STORE_HASH_COMPONENT.match(part):
            return True
    return False


def dest_under_approved_shadow(dest_real: str, source_dirs: list[str]) -> bool:
    dest_norm = os.path.realpath(dest_real)
    for sd in source_dirs:
        shadow_base = os.path.realpath(os.path.join(sd, SHADOW_DIRNAME))
        if dest_norm == shadow_base or is_under_root(dest_norm, shadow_base):
            return True
    return False


def dest_under_cwd_local_shadow(dest_real: str, cwd_real: str) -> bool:
    """True when dest is under cwd/.p-det-optp-out-stable/ (no_out_optp rsp)."""
    dest_norm = os.path.realpath(dest_real)
    shadow_base = os.path.realpath(os.path.join(cwd_real, SHADOW_DIRNAME))
    if dest_norm == shadow_base:
        return True
    return is_under_root(dest_norm, shadow_base)


def cwd_local_rsp_relative_fail_gate(
    dest_real: str,
    cwd_real: str,
    roots: list[str],
) -> str:
    """Gate classifier for no_out_optp rsp rewrite (empty source_dirs)."""
    dest_norm = os.path.realpath(dest_real)
    if not is_unique_rsp_path(dest_real):
        return "dest_not_unique_rsp"
    if not dest_under_cwd_local_shadow(dest_norm, cwd_real):
        return "dest_not_under_cwd_local_shadow"
    if not is_under_any(dest_norm, roots):
        return "dest_not_under_roots"
    rel = posix(os.path.relpath(dest_norm, cwd_real))
    if os.path.isabs(rel) or rel == "" or "\x00" in rel:
        return "rel_invalid"
    if rel_has_store_hash_component(rel):
        return "rel_has_store_hash"
    joined = os.path.normpath(os.path.join(cwd_real, rel))
    if os.path.realpath(joined) != dest_norm:
        return "relpath_bind_mismatch"
    return "ok"


def cwd_local_rsp_absolute_fail_gate(
    dest_real: str,
    shadow_parent_real: str,
    roots: list[str],
) -> str:
    """Gate for no_out_optp absolute @rsp under an output-derived shadow root.

    Used when process cwd is not writable and rsp materializes under a
    confined writable `-outputdir`/`-odir` (Revision 41). Absolute tokens
    keep GHC's process cwd on the package source so relative `.c` inputs
    still honor `-odir`.
    """
    dest_norm = os.path.realpath(dest_real)
    parent_norm = os.path.realpath(shadow_parent_real)
    if not is_unique_rsp_path(dest_real):
        return "dest_not_unique_rsp"
    if not dest_under_cwd_local_shadow(dest_norm, parent_norm):
        return "dest_not_under_cwd_local_shadow"
    if not is_under_any(parent_norm, roots):
        return "shadow_parent_not_under_roots"
    if not is_under_any(dest_norm, roots):
        return "dest_not_under_roots"
    return "ok"


def cwd_local_rsp_relative_optp(
    dest_real: str,
    cwd_real: str,
    roots: list[str],
) -> str:
    """GHC cwd-relative @rsp for no_out_optp rewrite under cwd local shadow."""
    dest_norm = os.path.realpath(dest_real)
    gate = cwd_local_rsp_relative_fail_gate(dest_norm, cwd_real, roots)
    if gate != "ok":
        shadow_rel_trace_emit(
            site="cwd_local_rsp_relative_optp",
            gate=gate,
            source_dirs_n=0,
            branch="no_out_optp",
        )
        raise OptPOutStableError("shadow relative path escapes cwd")
    return posix(os.path.relpath(dest_norm, cwd_real))


def rsp_relative_optp(
    dest_real: str,
    cwd_real: str,
    source_dirs: list[str],
    roots: list[str],
) -> str:
    """Dispatch rsp/@ rel: approved shadow when source_dirs non-empty else cwd-local."""
    if source_dirs:
        return approved_shadow_relative_optp(dest_real, cwd_real, source_dirs, roots)
    return cwd_local_rsp_relative_optp(dest_real, cwd_real, roots)


def approved_shadow_relative_fail_gate(
    dest_real: str,
    cwd_real: str,
    source_dirs: list[str],
    roots: list[str],
) -> str:
    """Which approved_shadow_relative_optp gate would reject (or ok)."""
    dest_norm = os.path.realpath(dest_real)
    if not dest_under_approved_shadow(dest_norm, source_dirs):
        return "dest_not_under_approved_shadow"
    if not is_under_any(dest_norm, roots):
        return "dest_not_under_roots"
    rel = posix(os.path.relpath(dest_norm, cwd_real))
    if os.path.isabs(rel) or rel == "" or "\x00" in rel:
        return "rel_invalid"
    if rel_has_store_hash_component(rel):
        return "rel_has_store_hash"
    joined = os.path.normpath(os.path.join(cwd_real, rel))
    if os.path.realpath(joined) != dest_norm:
        return "relpath_bind_mismatch"
    return "ok"


_SHADOW_REL_TRACE_BUFFER: list[str] = []


def shadow_rel_trace_enabled() -> bool:
    return (
        capture_on_error_enabled()
        and capture_v2_enabled()
        and os.environ.get("GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE") == "1"
    )


def shadow_rel_trace_reset() -> None:
    global _SHADOW_REL_TRACE_BUFFER
    _SHADOW_REL_TRACE_BUFFER = []


def shadow_rel_trace_emit(
    *,
    site: str,
    gate: str,
    source_dirs_n: int,
    branch: str = "-",
) -> None:
    if not shadow_rel_trace_enabled():
        return
    if len(_SHADOW_REL_TRACE_BUFFER) >= MAX_PATH_TRACE_LINES:
        return
    _SHADOW_REL_TRACE_BUFFER.append(
        " ".join(
            [
                SHADOW_REL_TRACE_PREFIX,
                "site=" + site,
                "gate=" + gate,
                "source_dirs_n=" + str(source_dirs_n),
                "branch=" + branch,
            ]
        )
    )


def shadow_rel_trace_flush() -> None:
    if not shadow_rel_trace_enabled():
        return
    for line in _SHADOW_REL_TRACE_BUFFER:
        print(line, file=sys.stderr)
    _SHADOW_REL_TRACE_BUFFER.clear()


def choose_approved_shadow_rel_base(
    dest_real: str,
    cwd_real: str,
    source_dirs: list[str],
    roots: list[str],
) -> str:
    """Pick cwd or approved shadow root as the relative-path base.

    Prefer process cwd when the five-gate checker accepts it. On the sole
    044400Z class `rel_has_store_hash` (cross-store cwd vs `$out` shadow),
    retry each approved shadow source_dir as rel_base. Caller must exec GHC
    with cwd equal to the returned base when it differs from process cwd.
    """
    gate = approved_shadow_relative_fail_gate(
        dest_real, cwd_real, source_dirs, roots
    )
    if gate == "ok":
        return cwd_real
    if gate != "rel_has_store_hash":
        return cwd_real
    dest_norm = os.path.realpath(dest_real)
    for sd in source_dirs:
        sd_real = os.path.realpath(sd)
        if not dest_under_approved_shadow(dest_norm, [sd_real]):
            continue
        if (
            approved_shadow_relative_fail_gate(
                dest_norm, sd_real, source_dirs, roots
            )
            == "ok"
        ):
            return sd_real
    return cwd_real


def approved_shadow_relative_optp(
    dest_real: str,
    cwd_real: str,
    source_dirs: list[str],
    roots: list[str],
) -> str:
    """GHC cwd-relative -optP string for materialized shadow dest.

    FACT (860000Z): Cabal-syntax host cwd is read-only src/; shadow_root is
    sibling outputdir/build/. relpath(cwd, dest) may require `..` when dest is
    under shadow_root/.p-det-optp-out-stable/. Permit `..` only when:
    - dest resolves under an approved shadow subtree of source_dirs;
    - join(cwd, rel) realpath equals dest realpath (no symlink/canonical drift);
    - dest stays within writable roots;
    - rel has no store-hash components (topology-stable string).

    FACT (044400Z): when cwd is a foreign nix store (cabal-src) and dest is
    under `$out`, cwd-relative strings embed `$out` store-hash. Callers that
    select `rel_base` via choose_approved_shadow_rel_base may pass the approved
    shadow source_dir as cwd_real so the same five gates pass on a
    store-hash-free `.p-det-optp-out-stable/...` string.
    """
    dest_norm = os.path.realpath(dest_real)
    gate = approved_shadow_relative_fail_gate(dest_norm, cwd_real, source_dirs, roots)
    if gate != "ok":
        shadow_rel_trace_emit(
            site="approved_shadow_relative_optp",
            gate=gate,
            source_dirs_n=len(source_dirs),
        )
        raise OptPOutStableError("shadow relative path escapes cwd")
    rel = posix(os.path.relpath(dest_norm, cwd_real))
    return rel


def argv_import_paths(argv: list[str]) -> list[str]:
    """Collect `-i` DIR values from argv without GHC importPaths reset semantics."""
    paths: list[str] = []
    i = 0
    n = len(argv)
    while i < n:
        arg = argv[i]
        if arg == "-i":
            if i + 1 < n and not argv[i + 1].startswith("-"):
                paths.append(argv[i + 1])
                i += 2
                continue
            i += 1
            continue
        if arg.startswith("-i") and len(arg) > 2:
            rem = arg[2:]
            if rem.startswith("nteractive") or rem.startswith("nclude"):
                i += 1
                continue
            if rem.startswith("="):
                rem = rem[1:]
            if rem:
                paths.append(rem)
            i += 1
            continue
        i += 1
    return paths


def infer_component_source_root(import_paths: list[str]) -> str | None:
    """Parent of absolute Cabal hs-source-dirs (-i …/app, …/src). Fail closed."""
    parents: list[str] = []
    for ip in import_paths:
        if not ip or ip == ".":
            continue
        if not os.path.isabs(ip):
            continue
        base = os.path.basename(os.path.normpath(ip))
        if base not in _COMPONENT_SOURCE_DIR_NAMES:
            continue
        parents.append(os.path.realpath(os.path.dirname(ip)))
    if not parents:
        return None
    unique = set(parents)
    if len(unique) != 1:
        return None
    return next(iter(unique))


def discover_hs_source_dir(
    import_paths: list[str],
    argv: list[str],
    cwd_real: str,
    sub: str,
) -> str | None:
    """Absolute hs-source-dirs path for Cabal ``src``/``app`` shorthands.

    138000Z: host:hsc2hs configure passes ``-isrc`` with cwd ``hsc2hs-tmp`` and
    separate ``-i`` + relative ``…/nix/store/*-source/src`` (not bare
    ``*-source`` root). Resolve relative import paths from cwd as well as
    absolute ``-i`` tokens.
    """
    if sub not in _COMPONENT_SOURCE_DIR_NAMES:
        return None
    local = os.path.realpath(os.path.join(cwd_real, sub))
    if existing_directory(local):
        return local
    hits: list[str] = []

    def consider_base(base: str) -> None:
        cand = os.path.realpath(os.path.join(base, sub))
        if existing_directory(cand):
            hits.append(cand)

    def consider_import_path(ip: str) -> None:
        if not ip or ip in _I_INCLUDE_SHORTHAND_DIRS:
            return
        if os.path.isabs(ip):
            base = os.path.basename(os.path.normpath(ip))
            if base == sub:
                hits.append(os.path.realpath(ip))
                return
            if base.endswith("-source"):
                consider_base(ip)
            return
        cand = os.path.realpath(os.path.join(cwd_real, ip))
        if not existing_directory(cand):
            return
        base = os.path.basename(os.path.normpath(cand))
        if base == sub:
            hits.append(cand)
        elif base.endswith("-source"):
            consider_base(cand)

    for ip in import_paths:
        consider_import_path(ip)
    for arg in argv:
        if not arg.startswith("-i") or len(arg) <= 2:
            continue
        rem = arg[2:]
        if rem.startswith("="):
            rem = rem[1:]
        if not rem or not os.path.isabs(rem):
            continue
        if os.path.basename(os.path.normpath(rem)) == sub:
            hits.append(os.path.realpath(rem))
        elif os.path.basename(rem).endswith("-source"):
            consider_base(rem)
    unique = set(hits)
    if len(unique) == 1:
        return next(iter(unique))
    return None


def attached_i_include(abs_dir: str) -> str:
    """GHC @rsp include path: one attached ``-i{abs}`` token (120900Z)."""
    return "-i" + abs_dir


def resolve_relative_source_filename(
    token: str,
    import_paths: list[str],
    cwd_real: str,
    component_root: str | None,
) -> str:
    """Absolutize bare relative Haskell main-is / hs-source paths when missing under cwd.

    C/asm tokens stay relative: GHC 9.8.4 ignores `-odir` for absolute `.c` inputs
    and writes `.o` beside the source (120500Z libffi-clib prep_cif.o).
    """
    if (
        not is_haskell_src_filename(token)
        or os.path.isabs(token)
        or token.startswith("-")
    ):
        return token
    if "/" not in token and os.sep not in token:
        return token
    local = os.path.realpath(os.path.join(cwd_real, token))
    if existing_regular(local):
        return local
    roots: list[str] = []
    if component_root is not None:
        roots.append(component_root)
    for ip in import_paths:
        if not ip or ip == ".":
            continue
        if os.path.isabs(ip):
            roots.append(os.path.realpath(os.path.dirname(ip)))
    seen: set[str] = set()
    hits: list[str] = []
    for root in roots:
        if root in seen:
            continue
        seen.add(root)
        cand = os.path.realpath(os.path.join(root, token))
        if existing_regular(cand):
            hits.append(cand)
    unique = set(hits)
    if len(unique) == 1:
        return next(iter(unique))
    return token


def absolutize_non_optp_path_args(argv: list[str], cwd: str) -> list[str]:
    """Absolutize relative path-valued flags against cwd; leave -optP alone.

    Used when exec_cwd switches to an approved shadow root so Cabal's relative
    -i/-I/-odir-style values still resolve from the original package cwd.

    Bare ``-i`` is GHC import-path reset when alone or followed by a flag
    (wire 16: must not consume ``-isrc/``). Separate ``-i`` DIR only when the
    next token is present and not dash-prefixed. Attached ``-iPATH`` unchanged.
    """
    cwd_real = os.path.realpath(cwd)
    import_paths = argv_import_paths(argv)
    component_root = infer_component_source_root(import_paths)
    attached = (
        "-i",
        "-I",
        "-L",
        "-odir",
        "-hidir",
        "-hiedir",
        "-stubdir",
        "-outputdir",
        "-dumpdir",
        "-package-db",
        "-package-env",
        "-ghcversion-file",
    )
    # Bare ``-i`` is GHC import-path reset when alone or followed by a flag
    # (Cabal ``ghcOptSourcePathClear``). It is NOT in ``separate``: consuming
    # the next token ate production ``-isrc/`` (wire 16). Separate ``-i`` DIR
    # (next token not dash-prefixed) is handled explicitly below. Attached
    # ``-iPATH`` stays in ``attached``.
    separate = {
        "-package-db",
        "-package-env",
        "-odir",
        "-hidir",
        "-hiedir",
        "-stubdir",
        "-outputdir",
        "-dumpdir",
        "-I",
        "-L",
    }

    def abs_val(val: str) -> str:
        if val == "" or val.startswith("/") or "\x00" in val:
            return val
        # Realization-stable relative shadow tokens must stay relative for
        # fingerprintDynFlags (Revision 42); do not re-join against cwd/$out.
        if val == SHADOW_DIRNAME or val.startswith(SHADOW_DIRNAME + "/"):
            return val
        # GHC -package-env=- / separate -package-env - mean empty env, not cwd paths.
        if val in ("-", "=-"):
            return val
        # Attached/separate -isrc/-iapp are -i + dir shorthands, not leading-dash paths.
        if val in _I_INCLUDE_SHORTHAND_DIRS:
            sub = _I_INCLUDE_SHORTHAND_DIRS[val]
            discovered = discover_hs_source_dir(import_paths, argv, cwd_real, sub)
            if discovered is not None:
                return discovered
            base = component_root if component_root is not None else cwd_real
            return os.path.realpath(os.path.join(base, sub))
        # Leading-dash relatives (e.g. other dash-prefixed paths) are not cwd joins.
        if val.startswith("-"):
            return val
        # Attached -ghcversion-file=/abs → remainder =/abs must not join cwd.
        if val.startswith("=/"):
            return val[1:]
        return os.path.realpath(os.path.join(cwd_real, val))

    def reattach(prefix: str, rem: str, resolved: str) -> str:
        """Restore attached '=' after abs_val (042/043 O1).

        Peel happens at the call site so sentinel rem ``=-`` becomes payload
        ``-`` (abs_val preserves it) rather than ``prefix + '=' + abs_val(rem)``
        which would emit ``==-``.
        """
        if rem.startswith("="):
            return prefix + "=" + resolved
        return prefix + resolved

    out: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == OPT_P and i + 1 < len(argv):
            out.append(arg)
            out.append(argv[i + 1])
            i += 2
            continue
        if arg.startswith(OPT_P) and len(arg) > len(OPT_P):
            out.append(arg)
            i += 1
            continue
        if arg == "-i":
            # GHC/Cabal: bare ``-i`` resets import paths and does not take the
            # following flag as a value. Separate ``-i`` DIR only when DIR is
            # present and not dash-prefixed (matches argv_import_paths).
            if i + 1 < len(argv) and not argv[i + 1].startswith("-"):
                nxt = argv[i + 1]
                resolved = abs_val(nxt)
                if nxt in _I_INCLUDE_SHORTHAND_DIRS:
                    out.append(attached_i_include(resolved))
                elif (
                    os.path.isabs(resolved)
                    and os.path.basename(os.path.normpath(resolved))
                    in _COMPONENT_SOURCE_DIR_NAMES
                ):
                    out.append(attached_i_include(resolved))
                else:
                    out.append(arg)
                    out.append(resolved)
                i += 2
            else:
                out.append(arg)
                i += 1
            continue
        matched_sep = False
        for flag in separate:
            if arg == flag and i + 1 < len(argv):
                nxt = argv[i + 1]
                resolved = abs_val(nxt)
                out.append(arg)
                out.append(resolved)
                i += 2
                matched_sep = True
                break
        if matched_sep:
            continue
        matched_att = False
        for prefix in attached:
            if arg.startswith(prefix) and len(arg) > len(prefix):
                rem = arg[len(prefix) :]
                if prefix == "-i" and rem in _I_INCLUDE_SHORTHAND_DIRS:
                    out.append(attached_i_include(abs_val(rem)))
                else:
                    payload = rem[1:] if rem.startswith("=") else rem
                    out.append(reattach(prefix, rem, abs_val(payload)))
                i += 1
                matched_att = True
                break
        if matched_att:
            continue
        if arg.startswith("@") and not arg.startswith("@@"):
            body = arg[1:]
            if body and not body.startswith("/"):
                out.append("@" + abs_val(body))
            else:
                out.append(arg)
            i += 1
            continue
        out.append(
            resolve_relative_source_filename(
                arg, import_paths, cwd_real, component_root
            )
        )
        i += 1
    return out


def rewrite_optp_argv(
    argv: list[str],
    out: str,
    source_dirs: list[str],
    roots: list[str],
    created: list[str],
    *,
    cwd: str,
) -> tuple[list[str], str | None]:
    """Rewrite -optP $out files. Relative -optP string is from rel_base.

    Returns (new_argv, exec_cwd). exec_cwd is set when cross-store fallback
    selects an approved shadow source_dir as rel_base.
    """

    cwd_real = os.path.realpath(cwd)
    rel_bases: set[str] = set()

    def rewrite_value(value: str) -> str:
        suffix = maybe_out_file(value, out)
        if suffix is None:
            return value
        dest_real: str | None = None
        for dest_root in source_dirs:
            dest_real = materialize_one(value, out, dest_root, roots, cwd=cwd)
            created.append(dest_real)
        if dest_real is None:
            raise OptPOutStableError("internal: no shadow dest")
        rel_base = choose_approved_shadow_rel_base(
            dest_real, cwd_real, source_dirs, roots
        )
        rel_bases.add(rel_base)
        if rel_base != cwd_real:
            shadow_rel_trace_emit(
                site="approved_shadow_relative_optp",
                gate="ok_rel_base_shadow",
                source_dirs_n=len(source_dirs),
                branch="cross_store_exec_cwd",
            )
        return approved_shadow_relative_optp(
            dest_real, rel_base, source_dirs, roots
        )

    new: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == OPT_P and i + 1 < len(argv):
            new.append(OPT_P)
            new.append(rewrite_value(argv[i + 1]))
            i += 2
            continue
        if arg.startswith(OPT_P) and len(arg) > len(OPT_P):
            rest = arg[len(OPT_P) :]
            new.append(OPT_P + rewrite_value(rest))
            i += 1
            continue
        new.append(arg)
        i += 1
    if any(a == "-I." or a.startswith("-iquote") for a in new if a not in argv):
        raise OptPOutStableError("refusing to add include search path")
    for a in new:
        if a == "-I." or a == "-iquote" or a.startswith("-iquote."):
            if a not in argv:
                raise OptPOutStableError("refusing to add include search path")
    exec_cwd: str | None = None
    non_cwd = {b for b in rel_bases if b != cwd_real}
    if non_cwd:
        if len(non_cwd) != 1:
            raise OptPOutStableError("conflicting shadow exec cwd")
        exec_cwd = next(iter(non_cwd))
    return new, exec_cwd


def iter_optp_values(argv: list[str]) -> list[str]:
    values: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == OPT_P and i + 1 < len(argv):
            values.append(argv[i + 1])
            i += 2
            continue
        if arg.startswith(OPT_P) and len(arg) > len(OPT_P):
            values.append(arg[len(OPT_P) :])
        i += 1
    return values


def collect_out_optp_files(argv: list[str], out: str) -> list[str]:
    """Verify $out -optP files before source identification."""
    files: list[str] = []
    for value in iter_optp_values(argv):
        suffix = maybe_out_file(value, out)
        if suffix is None:
            continue
        verify_regular_file_under_out(value, out)
        files.append(value)
    return files


def print_setting_cli_token(key: str) -> str:
    """Mode.hs printSetting: '-' + '-print-' + lowercased key with spaces as '-'."""
    kprime = "-print-" + "".join("-" if c == " " else c.lower() for c in key)
    return "-" + kprime


def is_other_print_token(arg: str) -> bool:
    if arg in QUERY_PASSTHROUGH_TOKENS:
        return False
    return arg.startswith("--print-") or arg.startswith("-print-")


def is_configure_optp_only_probe(expanded: list[str], out: str) -> bool:
    """True for Cabal configure-class argv: only -optP tokens, $out macros.

    FACT (340000Z wrap-probe): hp2ps/unlit configure passes
    ``-optP-include -optP$OUT/.../cabal_macros.h`` with modes=none
    leftover=0 and no source tokens. Mixed --info+optP and -c+source still
    fail-closed via identify_source_dirs or mode checks elsewhere.
    """
    if not collect_out_optp_files(expanded, out):
        return False
    i = 0
    n = len(expanded)
    while i < n:
        arg = expanded[i]
        if arg == OPT_P:
            if i + 1 >= n:
                return False
            i += 2
            continue
        if arg.startswith(OPT_P) and len(arg) > len(OPT_P):
            i += 1
            continue
        return False
    return True


def is_cabal_make_optp_probe(expanded: list[str], out: str) -> bool:
    """True for captured Cabal --make -no-hs-main argv with $out -optP macros.

    FACT (440000Z OptPArgvCapture): hp2ps modes=--make leftover=18 rsp=1
    n=40 err=no-primary-source; unlit modes=--make leftover=1 rsp=1 n=40.
    Not optP-only (configure probe false). identify_source_dirs fails because
    partition_args treats -flags as inputs but identify skips dash tokens
    (had_named=False when configure-time argv has no bare source files).
    """
    if "--make" not in expanded:
        return False
    if "-no-hs-main" not in expanded:
        return False
    if not collect_out_optp_files(expanded, out):
        return False
    for forbidden in ("-c", "-E", "-M", "-S", "-C", "--interactive", "--info"):
        if forbidden in expanded:
            return False
    if any(tok in QUERY_PASSTHROUGH_TOKENS for tok in expanded):
        return False
    return True


def is_cabal_library_make_optp_probe(expanded: list[str], out: str) -> bool:
    """True for captured Cabal library --make argv with $out -optP macros.

    FACT (500000Z OptPArgvCapture): base modes=--make leftover=241 rsp=1
    n=40 err=missing-source; -fbuilding-cabal-package -XNoImplicitPrelude,
    module leftovers, no -no-hs-main. Exe class (-no-hs-main) stays on
    is_cabal_make_optp_probe (no-primary-source). identify_source_dirs fails
    when resolve_via_finder cannot locate module targets for shadow selection;
    cwd-only shadow suffices for -optP-include macro lookup.
    """
    if "--make" not in expanded:
        return False
    if "-fbuilding-cabal-package" not in expanded:
        return False
    if "-XNoImplicitPrelude" not in expanded:
        return False
    if "-no-hs-main" in expanded:
        return False
    if not collect_out_optp_files(expanded, out):
        return False
    for forbidden in ("-c", "-E", "-M", "-S", "-C", "--interactive", "--info"):
        if forbidden in expanded:
            return False
    if any(tok in QUERY_PASSTHROUGH_TOKENS for tok in expanded):
        return False
    return True


def cabal_library_module_leftover_count(expanded: list[str]) -> int:
    """Count module-name leftovers after mode/dyn flag consumption."""
    leftovers, _ = consume_dyn_flags(expanded)
    src_tokens = partition_args(leftovers)
    return sum(1 for t in src_tokens if looks_like_module_name(t))


def is_cabal_library_make_haskell2010_optp_probe(expanded: list[str], out: str) -> bool:
    """True for 790000Z-verified Cabal-syntax host library --make argv class.

    FACT (790000Z path trace): modes=--make leftover=140 rsp=1 n=215;
    -fbuilding-cabal-package -XHaskell2010 (no -XNoImplicitPrelude);
    -hide-all-packages -optP-include $out macros; -outputdir/-odir;
    materialize_one dest_root_not_writable on identify_source_dirs path.
    Distinct from is_cabal_library_make_optp_probe (-XNoImplicitPrelude).
    """
    if "--make" not in expanded:
        return False
    if "-fbuilding-cabal-package" not in expanded:
        return False
    if "-XHaskell2010" not in expanded:
        return False
    if "-XNoImplicitPrelude" in expanded:
        return False
    if "-no-hs-main" in expanded:
        return False
    if "-hide-all-packages" not in expanded:
        return False
    if "-optP-include" not in expanded:
        return False
    if not collect_out_optp_files(expanded, out):
        return False
    if (
        expanded_flag_path(expanded, "outputdir") is None
        and expanded_flag_path(expanded, "odir") is None
    ):
        return False
    if cabal_library_module_leftover_count(expanded) < 1:
        return False
    for forbidden in ("-c", "-E", "-M", "-S", "-C", "--interactive", "--info"):
        if forbidden in expanded:
            return False
    if any(tok in QUERY_PASSTHROUGH_TOKENS for tok in expanded):
        return False
    return True


def is_cabal_library_abi_hash_haskell2010_install_optp_probe(
    expanded: list[str], out: str
) -> bool:
    """True for 122900Z-verified Cabal-syntax host library install --abi-hash class.

    FACT (122900Z wire 8): modes=--abi-hash leftover=140 rsp=0 n=215;
    -fbuilding-cabal-package -XHaskell2010 (no -XNoImplicitPrelude);
    -hide-all-packages -optP-include $out macros; -outputdir/-odir;
    identify_source_dirs → materialize_one dest_root_not_writable on read-only
    nix store source dir. Distinct from abi_hash_install (-XNoImplicitPrelude).
    """
    if "--abi-hash" not in expanded:
        return False
    if "--make" in expanded:
        return False
    if "-fbuilding-cabal-package" not in expanded:
        return False
    if "-XHaskell2010" not in expanded:
        return False
    if "-XNoImplicitPrelude" in expanded:
        return False
    if "-no-hs-main" in expanded:
        return False
    if "-hide-all-packages" not in expanded:
        return False
    if "-optP-include" not in expanded:
        return False
    if not collect_out_optp_files(expanded, out):
        return False
    if (
        expanded_flag_path(expanded, "outputdir") is None
        and expanded_flag_path(expanded, "odir") is None
    ):
        return False
    if cabal_library_module_leftover_count(expanded) < 1:
        return False
    for forbidden in ("-c", "-E", "-M", "-S", "-C", "--interactive", "--info"):
        if forbidden in expanded:
            return False
    other_query = [
        tok for tok in expanded if tok in QUERY_PASSTHROUGH_TOKENS and tok != "--abi-hash"
    ]
    if other_query:
        return False
    return True


def is_cabal_library_abi_hash_install_optp_probe(expanded: list[str], out: str) -> bool:
    """True for captured Cabal library install --abi-hash argv with $out -optP.

    FACT (600000Z OptPArgvCapture): base install modes=--abi-hash leftover=236
    rsp=0 n=40 err=missing-source; -fbuilding-cabal-package -O -outputdir;
    nix-build.log tail shows -XNoImplicitPrelude <mod>; no --make, no -no-hs-main.
    DoAbiHash with module leftovers is not pure-query passthrough; cwd-only
    shadow suffices for -optP-include macro lookup. Distinct from library
    --make probe (510000Z) and pure --abi-hash leftover=0 passthrough.
    """
    if "--abi-hash" not in expanded:
        return False
    if "--make" in expanded:
        return False
    if "-fbuilding-cabal-package" not in expanded:
        return False
    if "-XNoImplicitPrelude" not in expanded:
        return False
    if "-no-hs-main" in expanded:
        return False
    if not collect_out_optp_files(expanded, out):
        return False
    for forbidden in ("-c", "-E", "-M", "-S", "-C", "--interactive", "--info"):
        if forbidden in expanded:
            return False
    other_query = [
        tok for tok in expanded if tok in QUERY_PASSTHROUGH_TOKENS and tok != "--abi-hash"
    ]
    if other_query:
        return False
    return True


def is_pure_query_passthrough(expanded: list[str]) -> bool:
    """True iff argv is only allowlisted pre-compile queries plus flags.

    FACT (2c2ebfa8 Main.hs): ShowNumVersion and PrintWithDynFlags LibDir
    exit before main'. DoAbiHash enters main' but with empty leftovers
    hashes hiVersion only; it does not preprocess, compile, or emit
    .hi/.o, and does not open -optP files (proved). Leftover sources
    still block skip. --info, -E, -M, other --print-*, mixed modes:
    not skip.
    """
    seen_query = False
    i = 0
    n = len(expanded)
    while i < n:
        arg = expanded[i]
        if arg == "--":
            rest = expanded[i + 1 :]
            for tok in rest:
                if tok in QUERY_PASSTHROUGH_TOKENS:
                    seen_query = True
                    continue
                if tok in OTHER_MODE_TOKENS or is_other_print_token(tok):
                    return False
                if tok == "-" or not tok.startswith("-"):
                    return False
            break
        if arg == "-" or not arg.startswith("-"):
            return False
        if arg in QUERY_PASSTHROUGH_TOKENS:
            seen_query = True
            i += 1
            continue
        if arg in OTHER_MODE_TOKENS or is_other_print_token(arg):
            return False
        if arg == "-x" or (arg.startswith("-x") and len(arg) > 2):
            return False
        body = arg[1:]
        matched = match_flag(body)
        if matched is None:
            i += 1
            continue
        _name, rest, kind = matched
        rest_no_eq = drop_eq(rest)
        if kind == KIND_NOARG:
            i += 1
            continue
        if kind in (KIND_PREFIX, KIND_ANY, KIND_OPTPREFIX) or (
            kind == KIND_HAS and rest_no_eq != ""
        ):
            i += 1
            continue
        if kind in (KIND_HAS, KIND_SEP):
            if i + 1 >= n:
                raise OptPOutStableError("flag missing argument")
            i += 2
            continue
        i += 1
    return seen_query



def _is_autogen_include_suffix(suffix: str) -> bool:
    parts = [p for p in suffix.split("/") if p]
    return bool(parts) and parts[-1] in ("autogen", "global-autogen")


def _is_build_include_suffix(suffix: str) -> bool:
    parts = [p for p in suffix.split("/") if p]
    return len(parts) >= 2 and parts[-2] == "build" and parts[-1] == "include"


def _is_build_lib_include_suffix(suffix: str) -> bool:
    parts = [p for p in suffix.split("/") if p]
    return (
        len(parts) >= 3
        and parts[-3] == "build"
        and parts[-2] == "lib"
        and parts[-1] == "include"
    )


def _is_stage2_src_lib_include_suffix(suffix: str) -> bool:
    parts = [p for p in suffix.split("/") if p]
    return (
        len(parts) == 5
        and parts[0] == "stage2"
        and parts[1] == "src"
        and parts[-2] == "lib"
        and parts[-1] == "include"
    )


_PACKAGE_DIST_BUILD_STAGES = frozenset({"stage1", "stage2"})
_STAGE2_PACKAGE_DIST_BUILD_ROLES = frozenset({"host", "build"})


def _is_stage2_package_dist_build_suffix(suffix: str) -> bool:
    """Exact ``stage{1|2}/build/<role>/<platform>/<package>/build`` (six parts).

    Name retained for call-site stability. Rev49: stage1 accepted as well as
    stage2 after bootstrap optp reuse emptied stage1 package-dist shadows.
    """
    parts = [p for p in suffix.split("/") if p]
    return (
        len(parts) == 6
        and parts[0] in _PACKAGE_DIST_BUILD_STAGES
        and parts[1] == "build"
        and parts[2] in _STAGE2_PACKAGE_DIST_BUILD_ROLES
        and parts[-1] == "build"
    )


def _is_materialize_include_suffix(suffix: str) -> bool:
    return (
        _is_build_include_suffix(suffix)
        or _is_build_lib_include_suffix(suffix)
        or _is_stage2_src_lib_include_suffix(suffix)
    )


def _is_simple_out_include_suffix(suffix: str) -> bool:
    """Exact ``include`` under $out (``$out/include`` only).

    210000Z F2: stabilize rewrote ``-I$out/include`` to SHADOW without copying
    headers. Not a broad ``**/include`` expansion (Rev44 bound preserved).
    """
    parts = [p for p in suffix.split("/") if p]
    return parts == ["include"]


def _should_materialize_include_dir(suffix: str) -> bool:
    return _is_materialize_include_suffix(suffix) or _is_simple_out_include_suffix(
        suffix
    )


_INCLUDE_TREE_SKIP_SUFFIXES = frozenset(
    {".hi", ".o", ".dyn_hi", ".dyn_o", ".p_hi", ".p_o", ".a"}
)


def materialize_include_tree(
    abs_dir: str,
    out: str,
    dest_root: str,
    roots: list[str],
    created: list[str],
) -> str:
    """Copy regular non-object files from an $out include dir into SHADOW.

    134500Z L1: recurse with os.walk so nested headers (``stg/``,
    ``rts/storage/``) are materialized; flat ``iterdir`` left those empty.
    Symlinks and ``.hi``/``.o``/``.a`` are skipped at every depth. Flat
    autogen trees remain equivalent under recursive walk.
    """
    suffix = out_relative_suffix(abs_dir, out)
    if suffix is None:
        raise OptPOutStableError("include path escapes $out")
    if not is_under_any(os.path.realpath(dest_root), roots):
        raise OptPOutStableError("include shadow dest_root not writable")
    dest = Path(dest_root) / SHADOW_DIRNAME / Path(*suffix.split("/"))
    dest.mkdir(parents=True, exist_ok=True)
    created.append(str(dest))
    src_root = Path(abs_dir)
    if src_root.is_dir():
        for dirpath, _dirnames, filenames in os.walk(src_root, followlinks=False):
            rel_dir = os.path.relpath(dirpath, src_root)
            dest_dir = dest if rel_dir == "." else dest / rel_dir
            dest_dir.mkdir(parents=True, exist_ok=True)
            if rel_dir != ".":
                created.append(str(dest_dir))
            for name in sorted(filenames):
                src = Path(dirpath) / name
                if src.is_symlink() or not src.is_file():
                    continue
                if src.suffix in _INCLUDE_TREE_SKIP_SUFFIXES:
                    continue
                atomic_copy(src, dest_dir / name)
                created.append(str(dest_dir / name))
    return hashed_rel(suffix)


def parse_package_conf_include_dirs(conf_path: str) -> list[str]:
    """Read ``include-dirs:`` paths from a GHC package.conf text file.

    Bounded parser for the InstalledPackageInfo text format used by stage1
    ``rts-headers-*.conf`` (134500Z). Returns [] on missing field or I/O
    errors (fail closed / no-op). Does not write package.conf files.
    """
    try:
        text = Path(conf_path).read_text(encoding="utf-8")
    except OSError:
        return []
    lines = text.splitlines()
    out: list[str] = []
    i = 0
    while i < len(lines):
        line = lines[i]
        if line.startswith("include-dirs:"):
            rest = line[len("include-dirs:") :].strip()
            if rest:
                out.append(rest)
            i += 1
            while i < len(lines):
                cont = lines[i]
                if cont[:1] in (" ", "\t") and cont.strip():
                    out.append(cont.strip())
                    i += 1
                    continue
                break
            return out
        i += 1
    return []


def find_rts_headers_out_include_dirs(argv: list[str], out: str) -> list[str]:
    """Return $out-rooted include-dirs for ``-package-id rts-headers-*``.

    Discovers ``-package-db`` and matching package-id on argv, reads the
    corresponding ``.conf``, and keeps only include-dirs under ``out``.
    """
    pkg_dbs: list[str] = []
    rts_ids: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-package-db" and i + 1 < len(argv):
            pkg_dbs.append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-package-db=") and len(a) > len("-package-db="):
            pkg_dbs.append(a[len("-package-db=") :])
            i += 1
            continue
        if a == "-package-id" and i + 1 < len(argv):
            pid = argv[i + 1]
            if pid.startswith("rts-headers-"):
                rts_ids.append(pid)
            i += 2
            continue
        if a.startswith("-package-id=") and len(a) > len("-package-id="):
            pid = a[len("-package-id=") :]
            if pid.startswith("rts-headers-"):
                rts_ids.append(pid)
            i += 1
            continue
        i += 1
    if not rts_ids or not pkg_dbs:
        return []
    found: list[str] = []
    seen: set[str] = set()
    for pid in rts_ids:
        for db in pkg_dbs:
            conf = Path(db) / f"{pid}.conf"
            for inc in parse_package_conf_include_dirs(str(conf)):
                if out_relative_suffix(inc, out) is None:
                    continue
                key = posix(os.path.normpath(inc))
                if key in seen:
                    continue
                seen.add(key)
                found.append(inc)
    return found


def inject_rts_headers_shadow_include(
    argv: list[str],
    out: str,
    rel_base: str,
    roots: list[str],
    created: list[str],
) -> list[str]:
    """Inject ``-I<SHADOW/…/rts-headers-*/include>`` when package-id is present.

    134500Z L1: cmdline ``-I`` beats package include-dirs on GHC 9.8.4, so a
    materialized relative shadow path becomes the UsageFile metadata without
    changing header bytes. No-op when no rts-headers package-id or no
    $out-rooted include-dirs.
    """
    incs = find_rts_headers_out_include_dirs(argv, out)
    if not incs:
        return list(argv)
    inject_flags: list[str] = []
    for abs_inc in incs:
        rel = materialize_include_tree(abs_inc, out, rel_base, roots, created)
        flag = "-I" + rel
        if flag not in argv and flag not in inject_flags:
            inject_flags.append(flag)
    if not inject_flags:
        return list(argv)
    new = list(argv)
    insert_at = len(new)
    for idx, tok in enumerate(new):
        if tok == "-package-db" or tok.startswith("-package-db="):
            insert_at = idx
            break
    return new[:insert_at] + inject_flags + new[insert_at:]


def is_rts_lib_unit(pid: str) -> bool:
    """True for ``rts-[0-9]*`` package ids, excluding headers/fs families."""
    if not pid.startswith("rts-"):
        return False
    if pid.startswith("rts-headers-") or pid.startswith("rts-fs-"):
        return False
    return True


def find_rts_out_include_dirs(argv: list[str], out: str) -> list[str]:
    """Return $out-rooted rts-lib include-dirs that contain ghcversion.h.

    Discovers ``-package-db`` and ``-package-id`` matching ``is_rts_lib_unit``.
    Also scans each db for ``rts-*.conf`` whose stem is an rts-lib unit so
    wired-in/transitive compiles without ``-package-id rts-…`` still match
    this 199-seed channel. Never writes package.conf. Fail closed on I/O.
    """
    pkg_dbs: list[str] = []
    rts_ids: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-package-db" and i + 1 < len(argv):
            pkg_dbs.append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-package-db=") and len(a) > len("-package-db="):
            pkg_dbs.append(a[len("-package-db=") :])
            i += 1
            continue
        if a == "-package-id" and i + 1 < len(argv):
            pid = argv[i + 1]
            if is_rts_lib_unit(pid):
                rts_ids.append(pid)
            i += 2
            continue
        if a.startswith("-package-id=") and len(a) > len("-package-id="):
            pid = a[len("-package-id=") :]
            if is_rts_lib_unit(pid):
                rts_ids.append(pid)
            i += 1
            continue
        i += 1
    if not pkg_dbs:
        return []
    conf_pids: list[str] = []
    seen_pid: set[str] = set()
    for pid in rts_ids:
        if pid not in seen_pid:
            seen_pid.add(pid)
            conf_pids.append(pid)
    for db in pkg_dbs:
        dbp = Path(db)
        try:
            if not dbp.is_dir():
                continue
            names = sorted(
                p.name
                for p in dbp.iterdir()
                if p.is_file() and not p.is_symlink() and p.name.endswith(".conf")
            )
        except OSError:
            continue
        for name in names:
            stem = name[: -len(".conf")]
            if not is_rts_lib_unit(stem):
                continue
            if stem not in seen_pid:
                seen_pid.add(stem)
                conf_pids.append(stem)
    if not conf_pids:
        return []
    found: list[str] = []
    seen: set[str] = set()
    for pid in conf_pids:
        for db in pkg_dbs:
            conf = Path(db) / f"{pid}.conf"
            for inc in parse_package_conf_include_dirs(str(conf)):
                if out_relative_suffix(inc, out) is None:
                    continue
                try:
                    if not (Path(inc) / "ghcversion.h").is_file():
                        continue
                    if (Path(inc) / "ghcversion.h").is_symlink():
                        continue
                except OSError:
                    continue
                key = posix(os.path.normpath(inc))
                if key in seen:
                    continue
                seen.add(key)
                found.append(inc)
    return found


def _maybe_rebase_ghcversion_file_value(val: str, rel_gv: str, out: str) -> str:
    """Rebase $out-rooted ghcversion-file values to SHADOW; leave others."""
    if not val:
        return val
    if val == SHADOW_DIRNAME or val.startswith(SHADOW_DIRNAME + "/"):
        return val
    raw = val[1:] if val.startswith("=/") else val
    if not raw.startswith("/"):
        return val
    if out_relative_suffix(raw, out) is None:
        return val
    return rel_gv


def _rebase_or_inject_ghcversion_file(
    argv: list[str], rel_gv: str, out: str
) -> list[str]:
    """Rebase abs $out -ghcversion-file to split relative; inject if missing.

    Primary path is rebase of split or attached ``-ghcversion-file=``.
    Inject-when-absent is discovery-gated by the caller (rel_gv exists).
    Non-$out values are left unchanged. Attached $out forms become split
    relative so remainder ``=/abs`` cannot join cwd (FS1 lesson).
    """
    new: list[str] = []
    i = 0
    seen_slot = False
    while i < len(argv):
        a = argv[i]
        if a == "-ghcversion-file" and i + 1 < len(argv):
            val = argv[i + 1]
            new.extend(
                ["-ghcversion-file", _maybe_rebase_ghcversion_file_value(val, rel_gv, out)]
            )
            seen_slot = True
            i += 2
            continue
        if a.startswith("-ghcversion-file=") and len(a) > len("-ghcversion-file="):
            val = a[len("-ghcversion-file=") :]
            new_val = _maybe_rebase_ghcversion_file_value(val, rel_gv, out)
            if new_val != val and (
                new_val == SHADOW_DIRNAME or new_val.startswith(SHADOW_DIRNAME + "/")
            ):
                new.extend(["-ghcversion-file", new_val])
            else:
                new.append("-ghcversion-file=" + new_val)
            seen_slot = True
            i += 1
            continue
        new.append(a)
        i += 1
    if seen_slot:
        return new
    insert_at = len(new)
    for idx, tok in enumerate(new):
        if tok == "-package-db" or tok.startswith("-package-db="):
            insert_at = idx
            break
    return new[:insert_at] + ["-ghcversion-file", rel_gv] + new[insert_at:]


def inject_rts_shadow_include_and_ghcversion_file(
    argv: list[str],
    out: str,
    rel_base: str,
    roots: list[str],
    created: list[str],
) -> list[str]:
    """Inject SHADOW ``-I`` + relative ``-ghcversion-file`` for rts-lib units.

    039/040 O3: cmdline ``-I`` covers MachDeps/autoconf/nested UsageFiles;
    relative ``-ghcversion-file`` covers forced ``-include`` ghcversion.
    No-op when no $out-rooted rts-lib include-dir with ghcversion.h.
    """
    incs = find_rts_out_include_dirs(argv, out)
    if not incs:
        return list(argv)
    inject_flags: list[str] = []
    rel_gv: str | None = None
    for abs_inc in incs:
        rel = materialize_include_tree(abs_inc, out, rel_base, roots, created)
        flag = "-I" + rel
        if flag not in argv and flag not in inject_flags:
            inject_flags.append(flag)
        gv_rel = posix(rel + "/ghcversion.h")
        gv_path = Path(rel_base) / Path(*gv_rel.split("/"))
        try:
            if rel_gv is None and gv_path.is_file() and not gv_path.is_symlink():
                rel_gv = gv_rel
        except OSError:
            pass
    new = list(argv)
    if inject_flags:
        insert_at = len(new)
        for idx, tok in enumerate(new):
            if tok == "-package-db" or tok.startswith("-package-db="):
                insert_at = idx
                break
        new = new[:insert_at] + inject_flags + new[insert_at:]
    if rel_gv is not None:
        new = _rebase_or_inject_ghcversion_file(new, rel_gv, out)
    return new


def _package_dist_build_top_level_materialize_name(name: str) -> bool:
    """Top-level regular configure ``.h`` or generated ``*.hs-incl`` only."""
    if name.endswith(".hs-incl"):
        return True
    return name.endswith(".h")


def materialize_package_dist_build_configure_headers(
    abs_dir: str,
    out: str,
    dest_root: str,
    roots: list[str],
    created: list[str],
) -> str:
    """Copy top-level regular ``.h`` and ``*.hs-incl`` from package dist build/."""
    suffix = out_relative_suffix(abs_dir, out)
    if suffix is None:
        raise OptPOutStableError("include path escapes $out")
    if not is_under_any(os.path.realpath(dest_root), roots):
        raise OptPOutStableError("include shadow dest_root not writable")
    dest = Path(dest_root) / SHADOW_DIRNAME / Path(*suffix.split("/"))
    dest.mkdir(parents=True, exist_ok=True)
    created.append(str(dest))
    src_root = Path(abs_dir)
    if src_root.is_dir():
        for src in sorted(src_root.iterdir()):
            if not src.is_file() or src.is_symlink():
                continue
            if not _package_dist_build_top_level_materialize_name(src.name):
                continue
            atomic_copy(src, dest / src.name)
            created.append(str(dest / src.name))
    return hashed_rel(suffix)


def overwrite_copy(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(
        prefix=".tmp.",
        suffix="." + dest.name,
        dir=str(dest.parent),
    )
    os.close(fd)
    tmp_path = Path(tmp)
    try:
        tmp_path.write_bytes(src.read_bytes())
        os.replace(tmp_path, dest)
    except Exception:
        try:
            tmp_path.unlink()
        except OSError:
            pass
        raise


def copy_back_output_artifacts(copyback: list[tuple[str, str]]) -> None:
    """Deliver compiler artifacts from shadow outdirs to requested real trees."""
    for shadow, real in copyback:
        if not shadow or not real:
            continue
        if os.path.realpath(shadow) == os.path.realpath(real):
            continue
        if not os.path.isdir(shadow):
            continue
        Path(real).mkdir(parents=True, exist_ok=True)
        for dirpath, _dirnames, filenames in os.walk(shadow):
            rel = os.path.relpath(dirpath, shadow)
            if SHADOW_DIRNAME in Path(rel).parts:
                continue
            for name in filenames:
                if not (
                    name.endswith(COPYBACK_ARTIFACT_SUFFIXES)
                    or name.endswith("_stub.h")
                    or name.endswith("_stub.c")
                ):
                    continue
                src = Path(dirpath) / name
                dest = Path(real) / name if rel == "." else Path(real) / rel / name
                overwrite_copy(src, dest)


def stabilize_out_rooted_includes_and_outdirs(
    argv: list[str],
    out: str,
    cwd: str,
    source_dirs: list[str],
    roots: list[str],
    created: list[str],
) -> tuple[list[str], list[tuple[str, str]], str | None]:
    """Rewrite $out-rooted -I and outdir-family to relative SHADOW paths.

    Returns (new_argv, copyback_pairs, exec_cwd_override). Non-$out paths
    stay unchanged.     Autogen/global-autogen, ``.../build/include``, ``.../build/lib/include``,
    ``stage2/src/<package>/lib/include``, exact ``include`` (``$out/include``),
    and exact six-part
    ``stage{1|2}/build/<role>/<platform>/<package>/build`` include dirs are
    materialized (top-level regular ``.h`` and ``*.hs-incl`` on package dist
    ``build/``); other build-tree -I maps onto the shadow outdir without copying
    store .hi/.o.
    """
    cwd_real = os.path.realpath(cwd)

    def under_out(path: str) -> str | None:
        if not path or not path.startswith("/"):
            return None
        return out_relative_suffix(path, out)

    has_target = False
    i = 0
    while i < len(argv):
        a = argv[i]
        if a in OUTDIR_FAMILY_FLAGS and i + 1 < len(argv):
            if under_out(argv[i + 1]) is not None:
                has_target = True
                break
            i += 2
            continue
        if a == "-I" and i + 1 < len(argv):
            if under_out(argv[i + 1]) is not None:
                has_target = True
                break
            i += 2
            continue
        if a.startswith("-I") and len(a) > 2 and under_out(a[2:]) is not None:
            has_target = True
            break
        i += 1
    if not has_target:
        # 134500Z L1: still inject rts-headers shadow -I when package-id is
        # present even if no $out -I/outdir rewrite targets exist.
        # 039/040 O3: same for rts-lib include + relative -ghcversion-file.
        if find_rts_headers_out_include_dirs(argv, out) or find_rts_out_include_dirs(
            argv, out
        ):
            cwd_real = os.path.realpath(cwd)
            rel_base = cwd_real
            if not (
                os.path.isdir(cwd_real)
                and is_under_any(cwd_real, roots)
                and os.access(cwd_real, os.W_OK)
            ):
                rel_base_opt: str | None = None
                for sd in source_dirs:
                    sd_real = os.path.realpath(sd)
                    if (
                        os.path.isdir(sd_real)
                        and is_under_any(sd_real, roots)
                        and os.access(sd_real, os.W_OK)
                    ):
                        rel_base_opt = sd_real
                        break
                if rel_base_opt is None:
                    for root in roots:
                        if os.path.isdir(root) and os.access(root, os.W_OK):
                            rel_base_opt = os.path.realpath(root)
                            break
                if rel_base_opt is None:
                    return list(argv), [], None
                rel_base = rel_base_opt
            injected = inject_rts_headers_shadow_include(
                list(argv), out, rel_base, roots, created
            )
            injected = inject_rts_shadow_include_and_ghcversion_file(
                injected, out, rel_base, roots, created
            )
            exec_cwd: str | None = None
            if os.path.realpath(rel_base) != cwd_real:
                exec_cwd = rel_base
            return injected, [], exec_cwd
        return list(argv), [], None

    rel_base = cwd_real
    if not (
        os.path.isdir(cwd_real)
        and is_under_any(cwd_real, roots)
        and os.access(cwd_real, os.W_OK)
    ):
        rel_base_opt: str | None = None
        for sd in source_dirs:
            sd_real = os.path.realpath(sd)
            if (
                os.path.isdir(sd_real)
                and is_under_any(sd_real, roots)
                and os.access(sd_real, os.W_OK)
            ):
                rel_base_opt = sd_real
                break
        if rel_base_opt is None:
            for root in roots:
                if os.path.isdir(root) and os.access(root, os.W_OK):
                    rel_base_opt = os.path.realpath(root)
                    break
        if rel_base_opt is None:
            raise OptPOutStableError("no writable shadow base for out includes")
        rel_base = rel_base_opt

    path_map: dict[str, str] = {}
    copyback: list[tuple[str, str]] = []
    seen_copy: set[tuple[str, str]] = set()

    def map_path(abs_path: str, *, role: str) -> str:
        """role: outdir | autogen | include_dir"""
        key = posix(os.path.normpath(abs_path))
        suffix = under_out(abs_path)
        if suffix is None:
            raise OptPOutStableError("stabilize path escapes $out")
        if key in path_map:
            if role == "include_dir" and _is_stage2_package_dist_build_suffix(suffix):
                materialize_package_dist_build_configure_headers(
                    abs_path, out, rel_base, roots, created
                )
            elif role == "include_dir" and _should_materialize_include_dir(suffix):
                materialize_include_tree(abs_path, out, rel_base, roots, created)
            return path_map[key]
        rel = hashed_rel(suffix)
        shadow_abs = str(Path(rel_base) / Path(*rel.split("/")))
        Path(shadow_abs).mkdir(parents=True, exist_ok=True)
        created.append(shadow_abs)
        if role == "outdir":
            pair = (shadow_abs, abs_path)
            if pair not in seen_copy:
                seen_copy.add(pair)
                copyback.append(pair)
        elif role == "autogen":
            materialize_include_tree(abs_path, out, rel_base, roots, created)
        elif role == "include_dir" and _is_stage2_package_dist_build_suffix(suffix):
            materialize_package_dist_build_configure_headers(
                abs_path, out, rel_base, roots, created
            )
        elif role == "include_dir" and _should_materialize_include_dir(suffix):
            materialize_include_tree(abs_path, out, rel_base, roots, created)
        path_map[key] = rel
        return rel

    # Register outdir-family first so -I$out/.../build can alias the same shadow.
    i = 0
    while i < len(argv):
        a = argv[i]
        if a in OUTDIR_FAMILY_FLAGS and i + 1 < len(argv):
            v = argv[i + 1]
            if under_out(v) is not None:
                map_path(v, role="outdir")
            i += 2
            continue
        i += 1

    def rewrite_include_path(v: str) -> str:
        suf = under_out(v)
        if suf is None:
            return v
        if _is_autogen_include_suffix(suf):
            return map_path(v, role="autogen")
        # Build-tree / other $out include: map onto shadow (often outdir).
        return map_path(v, role="include_dir")

    new: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a in OUTDIR_FAMILY_FLAGS and i + 1 < len(argv):
            v = argv[i + 1]
            if under_out(v) is not None:
                new.extend([a, map_path(v, role="outdir")])
            else:
                new.extend([a, v])
            i += 2
            continue
        if a == "-I" and i + 1 < len(argv):
            new.extend(["-I", rewrite_include_path(argv[i + 1])])
            i += 2
            continue
        if a.startswith("-I") and len(a) > 2:
            new.append("-I" + rewrite_include_path(a[2:]))
            i += 1
            continue
        new.append(a)
        i += 1

    if any(a == "-I." or a.startswith("-iquote") for a in new if a not in argv):
        raise OptPOutStableError("refusing to add include search path")

    # 134500Z L1: inject materialized rts-headers -I (UsageFile metadata only).
    new = inject_rts_headers_shadow_include(new, out, rel_base, roots, created)
    # 039/040 O3: rts-lib SHADOW -I + relative -ghcversion-file (199 channel).
    new = inject_rts_shadow_include_and_ghcversion_file(
        new, out, rel_base, roots, created
    )

    if any(a == "-I." or a.startswith("-iquote") for a in new if a not in argv):
        raise OptPOutStableError("refusing to add include search path")

    exec_cwd: str | None = None
    if os.path.realpath(rel_base) != cwd_real:
        exec_cwd = rel_base
    return new, copyback, exec_cwd


def _path_under_out(abs_path: str, out: str) -> bool:
    """True when abs_path is a real path strictly under realization $out."""
    try:
        return (
            out_relative_suffix(os.path.realpath(abs_path), os.path.realpath(out))
            is not None
        )
    except OptPOutStableError:
        return False


def _is_shadow_relative(value: str) -> bool:
    """True for FS2 fingerprint-stable relative SHADOW tokens."""
    if not value or os.path.isabs(value):
        return False
    return value == SHADOW_DIRNAME or value.startswith(SHADOW_DIRNAME + "/")


def ensure_shadow_link_at(
    old_cwd: str,
    new_cwd: str,
    created: list[str] | None = None,
) -> bool:
    """Make ``new_cwd/SHADOW_DIRNAME`` resolve to ``old_cwd``'s shadow.

    FS1 may set ``exec_cwd`` to the module directory while FS2 leaves
    relative ``SHADOW_DIRNAME/...`` tokens that must keep resolving. When the
    module directory differs from the package cwd that owns the shadow, place
    a relative symlink so those tokens stay SHADOW-prefixed (not rebased into
    ``../`` forms that second absolutize would turn absolute).
    """
    if os.path.realpath(old_cwd) == os.path.realpath(new_cwd):
        return True
    src = Path(old_cwd) / SHADOW_DIRNAME
    if not src.is_dir():
        return True
    dst = Path(new_cwd) / SHADOW_DIRNAME
    if dst.is_symlink() or dst.exists():
        return True
    try:
        dst.symlink_to(posix(os.path.relpath(str(src), str(dst.parent))))
    except OSError:
        return False
    if created is not None:
        created.append(str(dst))
    return True


def _rebase_rel_path(value: str, old_cwd: str, new_cwd: str) -> str:
    if not value or os.path.isabs(value):
        return value
    # GHC -package-env=- / separate -package-env - mean empty env, not paths.
    # Keep explicit before the broader leading-dash preserve below.
    if value in ("-", "=-"):
        return value
    # Keep FS2 SHADOW-relative tokens intact; pair with ensure_shadow_link_at.
    if _is_shadow_relative(value):
        return value
    # Mirror absolutize abs_val: attached option payloads such as -include
    # (from -optP-include) are not cwd-relative paths. Joining them yielded
    # ../-include and broke stage1 happy (027000Z).
    if value.startswith("-"):
        return value
    abs_v = os.path.realpath(os.path.join(old_cwd, value))
    return posix(os.path.relpath(abs_v, new_cwd))


def rebase_relative_path_args(argv: list[str], old_cwd: str, new_cwd: str) -> list[str]:
    """Retarget relative path-valued flags from old_cwd to new_cwd.

    Absolute values, bare Haskell basenames (no separators), and FS2
    SHADOW-relative tokens are unchanged. Used when FS1 switches exec_cwd to
    the module directory so non-SHADOW relatives keep resolving.
    """
    if os.path.realpath(old_cwd) == os.path.realpath(new_cwd):
        return list(argv)
    attached = (
        "-i",
        "-I",
        "-L",
        "-odir",
        "-hidir",
        "-hiedir",
        "-stubdir",
        "-outputdir",
        "-dumpdir",
        "-package-db",
        "-package-env",
        "-ghcversion-file",
        "-optP",
        "-optc",
        "-opta",
        "-optl",
    )
    separate = {
        "-package-db",
        "-package-env",
        "-odir",
        "-hidir",
        "-hiedir",
        "-stubdir",
        "-outputdir",
        "-dumpdir",
        "-ghcversion-file",
        "-I",
        "-L",
    }
    out: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "-i":
            if i + 1 < len(argv) and not argv[i + 1].startswith("-"):
                out.append(arg)
                out.append(_rebase_rel_path(argv[i + 1], old_cwd, new_cwd))
                i += 2
                continue
            out.append(arg)
            i += 1
            continue
        if arg in separate and i + 1 < len(argv):
            out.append(arg)
            out.append(_rebase_rel_path(argv[i + 1], old_cwd, new_cwd))
            i += 2
            continue
        matched_att = False
        for prefix in attached:
            if arg.startswith(prefix) and len(arg) > len(prefix):
                rem = arg[len(prefix) :]
                out.append(prefix + _rebase_rel_path(rem, old_cwd, new_cwd))
                i += 1
                matched_att = True
                break
        if matched_att:
            continue
        if (
            not arg.startswith("-")
            and is_haskell_src_filename(arg)
            and not os.path.isabs(arg)
            and ("/" in arg or os.sep in arg)
        ):
            out.append(_rebase_rel_path(arg, old_cwd, new_cwd))
            i += 1
            continue
        if arg.startswith("@") and not arg.startswith("@@"):
            body = arg[1:]
            if body and not body.startswith("/"):
                out.append("@" + _rebase_rel_path(body, old_cwd, new_cwd))
            else:
                out.append(arg)
            i += 1
            continue
        out.append(arg)
        i += 1
    return out


def stabilize_out_rooted_haskell_sources(
    argv: list[str],
    out: str,
    cwd: str,
    exec_cwd: str | None,
    created: list[str] | None = None,
) -> tuple[list[str], str | None]:
    """FS1 option (a): $out-rooted abs .hs/.lhs/.hsig → basename; exec_cwd=module dir.

    Survives dual absolutize because bare basenames early-return in
    ``resolve_relative_source_filename``. Non-$out absolute sources unchanged.
    When exec_cwd switches, non-SHADOW relatives are rebased and
    ``SHADOW_DIRNAME`` is linked under the module dir so FS2 relative SHADOW
    ``-I``/``-optP`` tokens keep resolving. Ambiguous multi-dir $out sources
    are left unchanged. If the shadow link cannot be created, skip FS1 for
    this argv (preserve FS2) rather than destroying SHADOW-relative tokens.
    """
    hits: list[tuple[int, str, str]] = []
    for i, a in enumerate(argv):
        if a.startswith("-") or not is_haskell_src_filename(a) or not os.path.isabs(a):
            continue
        if not _path_under_out(a, out):
            continue
        hits.append((i, os.path.basename(a), os.path.dirname(os.path.realpath(a))))
    if not hits:
        return list(argv), exec_cwd
    module_dirs = {d for _i, _b, d in hits}
    if len(module_dirs) != 1:
        return list(argv), exec_cwd
    module_dir = next(iter(module_dirs))
    prev = exec_cwd if exec_cwd is not None else cwd
    if os.path.realpath(module_dir) != os.path.realpath(prev):
        if not ensure_shadow_link_at(prev, module_dir, created):
            return list(argv), exec_cwd
    new = list(argv)
    for i, base, _d in hits:
        new[i] = base
    if os.path.realpath(module_dir) != os.path.realpath(prev):
        new = rebase_relative_path_args(new, prev, module_dir)
    return new, module_dir


def transform(argv: list[str], out: str, cwd: str) -> TransformResult:
    expanded = expand_response(argv)
    h2010_probe_trace_record_predicate(expanded, out, argv)
    if is_pure_query_passthrough(expanded):
        branch, order = "query_passthrough", 0
        h2010_probe_trace_record_branch(branch, order)
        return TransformResult(
            argv=list(argv),
            created=[],
            source_dirs=[],
            cwd_lookup=False,
            passthrough=True,
        )
    created: list[str] = []
    source_dirs: list[str] = []
    cwd_lookup = False
    out_files = collect_out_optp_files(expanded, out)
    if out_files:
        roots = writable_roots(cwd, out)
        if is_configure_optp_only_probe(expanded, out):
            branch, order = "configure_optp_only", 1
            h2010_probe_trace_record_branch(branch, order)
            cwd_real = os.path.realpath(cwd)
            source_dirs = [cwd_real]
            cwd_lookup = True
        elif is_cabal_make_optp_probe(expanded, out):
            branch, order = "cabal_make", 2
            h2010_probe_trace_record_branch(branch, order)
            cwd_real = os.path.realpath(cwd)
            source_dirs = [cwd_real]
            cwd_lookup = True
        elif is_cabal_library_make_optp_probe(expanded, out):
            branch, order = "nip_library_make", 3
            h2010_probe_trace_record_branch(branch, order)
            shadow_root = library_make_shadow_root(cwd, expanded, out, roots)
            source_dirs = [shadow_root]
            cwd_lookup = True
        elif is_cabal_library_make_haskell2010_optp_probe(expanded, out):
            branch, order = "h2010_library_make", 4
            h2010_probe_trace_record_branch(branch, order)
            shadow_root = library_make_shadow_root(cwd, expanded, out, roots)
            source_dirs = [shadow_root]
            cwd_lookup = True
        elif is_cabal_library_abi_hash_install_optp_probe(expanded, out):
            branch, order = "abi_hash_install", 5
            h2010_probe_trace_record_branch(branch, order)
            cwd_real = os.path.realpath(cwd)
            source_dirs = [cwd_real]
            cwd_lookup = True
        elif is_cabal_library_abi_hash_haskell2010_install_optp_probe(expanded, out):
            branch, order = "h2010_abi_hash_install", 6
            h2010_probe_trace_record_branch(branch, order)
            shadow_root = library_make_shadow_root(cwd, expanded, out, roots)
            source_dirs = [shadow_root]
            cwd_lookup = True
        else:
            branch, order = "identify_source_dirs", 7
            h2010_probe_trace_record_branch(branch, order)
            source_dirs, cwd_lookup = identify_source_dirs(expanded, cwd, out)
        rewritten, exec_cwd = rewrite_optp_argv(
            expanded, out, source_dirs, roots, created, cwd=cwd
        )
        cwd_real = os.path.realpath(cwd)
        shadow_exec = exec_cwd is not None or (
            source_dirs
            and os.path.realpath(source_dirs[0]) != cwd_real
        )
        if shadow_exec or branch == "cabal_make":
            rewritten = absolutize_non_optp_path_args(rewritten, cwd)
        # After absolutize: keep includes/outdir as relative SHADOW tokens so
        # fingerprintDynFlags never sees realization-$out absolute strings.
        rewritten, copyback, exec_cwd2 = stabilize_out_rooted_includes_and_outdirs(
            rewritten, out, cwd, source_dirs, roots, created
        )
        if exec_cwd2 is not None:
            exec_cwd = exec_cwd2
        rewritten, exec_cwd = stabilize_out_rooted_haskell_sources(
            rewritten, out, cwd, exec_cwd, created
        )
    else:
        branch, order = "no_out_optp", 0
        h2010_probe_trace_record_branch(branch, order)
        rewritten = absolutize_non_optp_path_args(expanded, cwd)
        exec_cwd = None
        copyback = []
        rewritten, exec_cwd = stabilize_out_rooted_haskell_sources(
            rewritten, out, cwd, exec_cwd, created
        )
    added = [a for a in rewritten if a not in expanded]
    if any(a == "-I." or a.startswith("-iquote") for a in added):
        raise OptPOutStableError("refusing to add include search path")
    return TransformResult(
        argv=rewritten,
        created=created,
        source_dirs=source_dirs,
        cwd_lookup=cwd_lookup,
        passthrough=False,
        exec_cwd=exec_cwd,
        copyback=copyback,
    )


def transform_user_argv(
    argv: list[str],
    out: str,
    cwd: str,
    created: list[str] | None = None,
) -> list[str]:
    result = transform(argv, out, cwd)
    if created is not None:
        created.extend(result.created)
    return result.argv


def proposed_wrapper_script(
    real_ghc: str, helper: str, out: str, python: str
) -> str:
    """Wrap after MAY: absolute python helper, objdet, no fwrite."""
    for part in (real_ghc, helper, out, python):
        if FWRITE in part:
            raise OptPOutStableError("fwrite leaked into wrapper identity")
        if "\x00" in part or "\n" in part:
            raise OptPOutStableError("unsafe character in wrapper path")
    if not python.startswith("/") or not helper.startswith("/") or not real_ghc.startswith("/"):
        raise OptPOutStableError("wrapper paths must be absolute")
    if not out.startswith("/"):
        raise OptPOutStableError("wrapper out must be absolute")
    return (
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{python}" "{helper}" --real-ghc "{real_ghc}" --out "{out}" -- "$@"\n'
    )


def argv_had_response_file(argv: list[str]) -> bool:
    return any(a.startswith("@") and not a.startswith("@@") for a in argv)


def writable_rsp_root(
    source_dirs: list[str],
    cwd: str,
    roots: list[str],
    expanded: list[str] | None = None,
) -> str:
    """Writable directory for per-invocation ghc.*.rsp under SHADOW_DIRNAME.

    FACT (890000Z): library_make_shadow_root selects writable shadow_root while
    process cwd may be read-only; unique_rsp_path(cwd) fails closed.

    FACT (174600Z wire 17): empty source_dirs + read-only package cwd + `@rsp`
    Cabal Cc of `cbits/utils.c` raised here. Prefer writable approved
    source_dirs, then writable cwd (libffi), else first writable absolute
    `-outputdir`/`-odir` under roots — same dir-flag candidates as
    library_make_shadow_root. Never write into a read-only Nix source store.
    """
    cwd_real = os.path.realpath(cwd)
    for sd in source_dirs:
        sd_real = os.path.realpath(sd)
        if (
            os.path.isdir(sd_real)
            and is_under_any(sd_real, roots)
            and os.access(sd_real, os.W_OK)
        ):
            return sd_real
    if (
        os.path.isdir(cwd_real)
        and is_under_any(cwd_real, roots)
        and os.access(cwd_real, os.W_OK)
    ):
        return cwd_real
    if expanded is not None:
        for flag_name in ("outputdir", "odir"):
            val = expanded_flag_path(expanded, flag_name)
            if val is None:
                continue
            p = os.path.realpath(val)
            if (
                os.path.isdir(p)
                and is_under_any(p, roots)
                and os.access(p, os.W_OK)
            ):
                return p
    raise OptPOutStableError("response file shadow root not writable")


def unique_rsp_path(writable_root: str) -> Path:
    """Create a unique ghc.*.rsp under writable_root/SHADOW_DIRNAME.

    Concurrent cleanup may remove an empty shared shadow between mkdir and
    mkstemp. pathlib mkdir(exist_ok=True) can also raise FileExistsError when
    os.mkdir sees EEXIST and a later is_dir() is False (path absent after
    sibling rmdir). Retry a bounded number of times. If SHADOW_DIRNAME exists
    and is not a directory, fail closed with OptPOutStableError.
    """
    shadow = Path(writable_root) / SHADOW_DIRNAME
    last_exc: BaseException | None = None
    for _ in range(32):
        try:
            shadow.mkdir(parents=True, exist_ok=True)
        except FileExistsError as exc:
            if shadow.is_dir():
                last_exc = exc
                continue
            if os.path.lexists(str(shadow)):
                raise OptPOutStableError(
                    "shadow path exists and is not a directory"
                ) from exc
            last_exc = exc
            continue
        try:
            fd, name = tempfile.mkstemp(
                prefix="ghc.",
                suffix=".rsp",
                dir=str(shadow),
            )
            os.close(fd)
            return Path(name)
        except FileNotFoundError as exc:
            last_exc = exc
            continue
        except OSError as exc:
            # Darwin may surface errno 22 when the dir vanishes mid-create.
            if shadow.is_dir():
                raise
            last_exc = exc
            continue
    raise OptPOutStableError(
        "response file shadow root not creatable"
    ) from last_exc


def atomic_write_text(path: Path, text: str) -> None:
    """Write rsp bytes via temp file + replace in the shadow dir."""
    tmp = path.with_name(path.name + ".tmp")
    tmp.write_text(text, encoding="utf-8")
    os.replace(tmp, path)


def is_rsp_at_token(arg: str) -> bool:
    return arg.startswith("@") and not arg.startswith("@@")


def created_rsp_paths(created: list[str]) -> list[str]:
    return [p for p in created if is_unique_rsp_path(p)]


def approved_shadow_relative_at_token(
    at_token: str,
    expected_dest_real: str,
    cwd_real: str,
    source_dirs: list[str],
    roots: list[str],
) -> str:
    """Validate rewritten @ token for the exact ghc.*.rsp created this invocation.

    Shares approved_shadow_relative_optp confinement (shadow subtree, roots,
    store-hash-free rel, realpath join bind) and requires byte identity with the
    expected_dest_real path from unique_rsp_path + atomic_write_text.

    Empty source_dirs may also accept a confined absolute `@` token when the
    rsp lives under an output-derived shadow root (Revision 41).
    """
    if not is_rsp_at_token(at_token):
        raise OptPOutStableError("rewritten response file would be forwarded")
    dest_norm = os.path.realpath(expected_dest_real)
    if not is_unique_rsp_path(expected_dest_real):
        raise OptPOutStableError("rewritten response file would be forwarded")
    try:
        st = os.lstat(expected_dest_real)
    except OSError as exc:
        raise OptPOutStableError("rewritten response file would be forwarded") from exc
    if stat.S_ISLNK(st.st_mode) or not stat.S_ISREG(st.st_mode):
        raise OptPOutStableError("rewritten response file would be forwarded")
    body = at_token[1:]
    if os.path.isabs(body):
        if source_dirs:
            raise OptPOutStableError("rewritten response file would be forwarded")
        if os.path.realpath(body) != dest_norm:
            raise OptPOutStableError("rewritten response file would be forwarded")
        if at_token != "@" + posix(dest_norm):
            raise OptPOutStableError("rewritten response file would be forwarded")
        shadow_dir = os.path.dirname(dest_norm)
        if os.path.basename(shadow_dir) != SHADOW_DIRNAME:
            raise OptPOutStableError("rewritten response file would be forwarded")
        shadow_parent = os.path.dirname(shadow_dir)
        if cwd_local_rsp_absolute_fail_gate(dest_norm, shadow_parent, roots) != "ok":
            raise OptPOutStableError("rewritten response file would be forwarded")
        return posix(dest_norm)
    rel = rsp_relative_optp(dest_norm, cwd_real, source_dirs, roots)
    if at_token != "@" + rel:
        raise OptPOutStableError("rewritten response file would be forwarded")
    return rel


def rsp_relative_at_token(
    at_token: str,
    expected_dest_real: str,
    cwd_real: str,
    source_dirs: list[str],
    roots: list[str],
) -> str:
    """Alias for approved_shadow_relative_at_token (Revision 24 dispatch)."""
    return approved_shadow_relative_at_token(
        at_token, expected_dest_real, cwd_real, source_dirs, roots
    )


def assert_no_foreign_rsp_forward(
    ghc_args: list[str],
    cwd: str,
    out: str,
    source_dirs: list[str],
    created: list[str],
    *,
    exec_cwd: str | None = None,
) -> None:
    """Reject original or stale @rsp tokens; accept only this invocation's rewrite."""
    at_tokens = [a for a in ghc_args if is_rsp_at_token(a)]
    rsp_created = created_rsp_paths(created)
    if not at_tokens:
        if any(is_rsp_at_token(a) for a in ghc_args):
            raise OptPOutStableError("original response file would be forwarded")
        return
    if len(at_tokens) != 1 or len(rsp_created) != 1:
        raise OptPOutStableError("rewritten response file would be forwarded")
    roots = writable_roots(cwd, out)
    rel_base = os.path.realpath(exec_cwd) if exec_cwd else os.path.realpath(cwd)
    approved_shadow_relative_at_token(
        at_tokens[0],
        rsp_created[0],
        rel_base,
        source_dirs,
        roots,
    )


def ghc_argv_after_transform(
    user_argv: list[str],
    out: str,
    cwd: str,
    *,
    had_response_file: bool,
    created: list[str] | None = None,
    inject_object_determinism: bool = True,
) -> tuple[list[str], list[str], str | None]:
    result = transform(user_argv, out, cwd)
    ghc_argv_after_transform.last_copyback = list(result.copyback)  # type: ignore[attr-defined]
    if created is not None:
        created.extend(result.created)
    prefix = [OBJDET] if inject_object_determinism else []

    def finalize_ghc_argv(args: list[str]) -> list[str]:
        # 2026-09-02T160000Z C3-HOST-ALL: every GHC invocation, bootstrap and
        # host alike, is coerced to -j1.
        #
        # The earlier host-link-only bound (is_host_make_link_invocation, kept
        # below for the trace predicate) fixed a real defect -- GHC --make links
        # executables in compile-completion order, so link order raced under -j
        # -- and the traces prove it fired. It was not sufficient: a
        # preserve/delete/rebuild at an identical $out still gave bin/ghc
        # d1dfe946... -> feb755257... and a differing lib/, because
        # GHC/Cmm/Info/Build.o itself differed (193,656 -> 193,336 B). See
        # oracle/0001/evidence/2026-09-02T140000Z-...-delete-rebuild-NEGATIVE/.
        #
        # Two Unique-order-dependent roots underlie that. Root 1 is confirmed:
        # Export.hs:662 sorts export warnings via Ord Name -> nonDetCmpUnique,
        # and warnings are in the ABI fingerprint. Root 2's phenomenon is FACT
        # but its mechanism is open -- opposed seeds and unique strides both
        # came back null, ruling out unique_values while leaving
        # shared_state_order untested.
        #
        # -j1 is the bounded response: runPipelines dispatches runSeqPipelines
        # at n <= 1, one worker in plan order, which removes EVERY
        # schedule-dependent input a --make compile has -- interleaved
        # UniqSupply consumption, NameCache/FastString allocation order, and
        # which home modules happen to be finished when a given module
        # compiles. It therefore covers shared_state_order whether or not that
        # is Root 2's mechanism.
        #
        # This is reproducible, not principled: it pins the unique sequence
        # without fixing GHC's sensitivity to it. That is what AC6 needs and no
        # more. Per H9 a clean realization pair BOUNDS the flip rate; it does
        # not establish zero. Root 1's stableNameCmp fix belongs upstream.
        #
        # OBJDET is still injected for host (prefix above) and the trace still
        # marks link passes, so the harvest proof is unchanged.
        if not inject_object_determinism:
            return coerce_bootstrap_serial_jobs(args)
        if not is_host_make_invocation(args):
            return args
        coerced = coerce_bootstrap_serial_jobs(args)
        if is_host_make_link_invocation(args):
            host_link_serial_jobs_trace_emit(args, coerced)
        return coerced

    if result.passthrough:
        return [*prefix, *finalize_ghc_argv(user_argv)], result.source_dirs, None
    exec_cwd = result.exec_cwd
    cwd_real = os.path.realpath(cwd)
    argv_out = list(result.argv)
    shadow_exec = exec_cwd is not None or (
        result.source_dirs
        and os.path.realpath(result.source_dirs[0]) != cwd_real
    )
    # Re-absolutize against the original package cwd (not exec_cwd): relatives
    # still resolve from the Cabal package root; SHADOW_DIRNAME tokens stay
    # relative. FS1 then rewrites $out-rooted sources and may set exec_cwd to
    # the module dir while linking SHADOW into that dir.
    if shadow_exec:
        argv_out = absolutize_non_optp_path_args(argv_out, cwd)
    argv_out, exec_cwd = stabilize_out_rooted_haskell_sources(
        argv_out, out, cwd, exec_cwd, created
    )
    argv_out = finalize_ghc_argv(argv_out)
    if had_response_file:
        roots = writable_roots(cwd, out)
        rsp_root = writable_rsp_root(
            result.source_dirs, cwd, roots, expanded=argv_out
        )
        rsp = unique_rsp_path(rsp_root)
        atomic_write_text(rsp, escape_args(argv_out))
        if created is not None:
            created.append(str(rsp))
        cwd_real = os.path.realpath(cwd)
        rsp_root_real = os.path.realpath(rsp_root)
        rel_base = os.path.realpath(exec_cwd) if exec_cwd else cwd_real
        if exec_cwd is None and result.source_dirs:
            # Cross-store may appear only on the rsp path (no $out -optP).
            rel_base = choose_approved_shadow_rel_base(
                str(rsp), cwd_real, result.source_dirs, roots
            )
            if rel_base != cwd_real:
                exec_cwd = rel_base
                shadow_rel_trace_emit(
                    site="ghc_argv_after_transform_rsp",
                    gate="ok_rel_base_shadow",
                    source_dirs_n=len(result.source_dirs),
                    branch="cross_store_exec_cwd",
                )
        branch, _order = resolve_transform_branch(expand_response(user_argv), out)
        # Output-derived rsp root with empty source_dirs: absolute @ keeps
        # process cwd on the package source (relative .c + -odir).
        use_abs_at = (
            not result.source_dirs
            and rsp_root_real != cwd_real
            and exec_cwd is None
        )
        if use_abs_at:
            gate = cwd_local_rsp_absolute_fail_gate(
                str(rsp), rsp_root_real, roots
            )
        elif result.source_dirs:
            gate = approved_shadow_relative_fail_gate(
                str(rsp), rel_base, result.source_dirs, roots
            )
        else:
            gate = cwd_local_rsp_relative_fail_gate(str(rsp), rel_base, roots)
        shadow_rel_trace_emit(
            site="ghc_argv_after_transform_rsp",
            gate=gate,
            source_dirs_n=len(result.source_dirs),
            branch=("no_out_optp_abs_rsp" if use_abs_at else branch),
        )
        if use_abs_at:
            if gate != "ok":
                raise OptPOutStableError("shadow relative path escapes cwd")
            at_token = "@" + posix(os.path.realpath(str(rsp)))
        else:
            rel = rsp_relative_optp(
                str(rsp), rel_base, result.source_dirs, roots
            )
            at_token = "@" + rel
        approved_shadow_relative_at_token(
            at_token, str(rsp), rel_base, result.source_dirs, roots
        )
        return [*prefix, at_token], result.source_dirs, exec_cwd
    return [*prefix, *argv_out], result.source_dirs, exec_cwd


def parse_helper_argv(
    argv: list[str],
) -> tuple[str, str, list[str], bool]:
    real_ghc: str | None = None
    out: str | None = None
    no_object_determinism = False
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--":
            user = argv[i + 1 :]
            break
        if arg == "--real-ghc" and i + 1 < len(argv):
            real_ghc = argv[i + 1]
            i += 2
            continue
        if arg == "--out" and i + 1 < len(argv):
            out = argv[i + 1]
            i += 2
            continue
        if arg == "--no-object-determinism":
            no_object_determinism = True
            i += 1
            continue
        raise OptPOutStableError("unknown helper flag")
    else:
        user = []
    if not real_ghc or not out:
        raise OptPOutStableError("missing --real-ghc or --out")
    if not real_ghc.startswith("/") or not out.startswith("/"):
        raise OptPOutStableError("real-ghc and out must be absolute")
    return real_ghc, out, user, no_object_determinism


def is_unique_rsp_path(path: str) -> bool:
    """True for this helper's mkstemp ghc.*.rsp under the shadow dir."""
    base = os.path.basename(path)
    return (
        base.startswith("ghc.")
        and base.endswith(".rsp")
        and SHADOW_DIRNAME in path.replace("\\", "/").split("/")
    )


def cleanup_created(created: list[str], cwd: str, out: str) -> None:
    """Unlink only this invocation's unique response files.

    Shared immutable shadow headers under SHADOW_DIRNAME must remain so
    concurrent wrap-ghc siblings can still -include them. Full-tree
    cleanup_shadow is not safe during concurrent Cabal configures.

    Do not rmdir SHADOW_DIRNAME (or parents under it): removing an empty
    shared shadow races concurrent unique_rsp_path.mkdir/mkstemp (063400Z
    FileExistsError / FileNotFoundError). Empty shadow dirs are harmless
    under the build sandbox.
    """
    roots = writable_roots(cwd, out)
    for path in created:
        if not is_unique_rsp_path(path):
            continue
        try:
            real = os.path.realpath(path)
        except OSError:
            continue
        if not is_under_any(real, roots):
            continue
        if SHADOW_DIRNAME not in real.split(os.sep):
            continue
        try:
            os.unlink(real)
        except OSError:
            pass


def cleanup_shadow(cwd: str) -> None:
    """Remove the entire shadow tree under cwd.

    Unsafe while concurrent wrap-ghc invocations share cwd. Kept for
    explicit non-concurrent / post-build cleanup only; main() must not
    call this after each GHC.
    """
    d = Path(cwd) / SHADOW_DIRNAME
    if not d.is_dir():
        return
    cwd_real = os.path.realpath(cwd)
    dest_real = os.path.realpath(str(d))
    if dest_real == cwd_real or not dest_real.startswith(cwd_real + os.sep):
        raise OptPOutStableError("refuse to cleanup outside cwd")
    for root, dirs, files in os.walk(str(d), topdown=False):
        for name in files:
            Path(root, name).unlink()
        for name in dirs:
            Path(root, name).rmdir()
    d.rmdir()


def looks_secret(s: str) -> bool:
    low = s.lower()
    return any(p in low for p in SECRET_SUBSTR)


def is_option_name_token(tok: str) -> bool:
    if tok in OTHER_MODE_TOKENS or tok in QUERY_PASSTHROUGH_TOKENS:
        return True
    if not tok.startswith("-") or tok == "-":
        return False
    if "=" in tok or "/" in tok or "\\" in tok or "\x00" in tok:
        return False
    body = tok.lstrip("-")
    if body == "?":
        return True
    if not body or not body[0].isalpha():
        return False
    for c in body:
        if not (c.isalnum() or c in "_-"):
            return False
    return True


def looks_path_value(s: str) -> bool:
    if s.startswith("/") or s.startswith("./") or s.startswith("../"):
        return True
    return "/" in s or "\\" in s


def is_macros_value(s: str) -> bool:
    p = posix(s.rstrip("/"))
    if p.endswith("/cabal_macros.h") or p == "cabal_macros.h":
        return True
    return False


def placeholder_for_value(flag_name: str, value: str) -> str:
    if looks_secret(value):
        return "<redacted>"
    if flag_name == "optP":
        if is_macros_value(value):
            return "<macros>"
        if looks_path_value(value):
            return "<path>"
        if is_option_name_token(value):
            return value
        return "<cpp>"
    if flag_name in ID_FLAG_NAMES:
        return "<id>"
    if flag_name in PATH_FLAG_NAMES or looks_path_value(value):
        return "<path>"
    return "<str>"


def leftover_placeholder(tok: str) -> str:
    if looks_secret(tok):
        return "<redacted>"
    if tok == "-":
        return "-"
    if looks_path_value(tok) or is_source_filename(tok) or is_haskell_src_filename(tok):
        return "<src>"
    if looks_like_module_name(tok):
        return "<mod>"
    return "<file>"


def mode_token_set() -> frozenset[str]:
    s = set(QUERY_PASSTHROUGH_TOKENS)
    s.update(OTHER_MODE_TOKENS)
    for k in PRINT_SETTING_KEYS:
        s.add(print_setting_cli_token(k))
    return frozenset(s)


def redact_expanded_argv(expanded: list[str]) -> tuple[list[str], list[str], int]:
    """Return (redacted tokens, mode tokens in order, leftover count)."""
    modes: list[str] = []
    out_toks: list[str] = []
    leftover = 0
    known_modes = mode_token_set()
    i = 0
    n = len(expanded)
    while i < n:
        arg = expanded[i]
        if arg == "--":
            out_toks.append("--")
            i += 1
            while i < n:
                out_toks.append(leftover_placeholder(expanded[i]))
                leftover += 1
                i += 1
            break
        if arg.startswith("@") and not arg.startswith("@@"):
            out_toks.append("@<rsp>")
            i += 1
            continue
        if arg == "-" or not arg.startswith("-"):
            out_toks.append(leftover_placeholder(arg))
            leftover += 1
            i += 1
            continue
        if arg in known_modes or (
            arg.startswith("--print-") and is_option_name_token(arg)
        ):
            if looks_secret(arg):
                out_toks.append("<redacted>")
            else:
                out_toks.append(arg)
                if arg not in modes:
                    modes.append(arg)
            i += 1
            continue
        if arg == "-x" or (arg.startswith("-x") and len(arg) > 2 and not arg.startswith("-x=")):
            if arg == "-x":
                out_toks.append("-x")
                if i + 1 < n:
                    out_toks.append("<str>")
                    i += 2
                    continue
                i += 1
                continue
            out_toks.append("-x<str>")
            i += 1
            continue
        body = arg[1:]
        matched = match_flag(body)
        if matched is None:
            if looks_secret(arg):
                out_toks.append("<redacted>")
            elif is_option_name_token(arg):
                out_toks.append(arg)
            else:
                out_toks.append("<flag>")
            i += 1
            continue
        name, rest, kind = matched
        rest_no_eq = drop_eq(rest)
        if kind == KIND_NOARG:
            emit = "-" + body if rest == "" else "<flag>"
            if looks_secret(arg):
                out_toks.append("<redacted>")
            elif is_option_name_token(arg):
                out_toks.append(arg)
            else:
                out_toks.append(emit)
            i += 1
            continue
        if kind in (KIND_PREFIX, KIND_ANY, KIND_OPTPREFIX) or (
            kind == KIND_HAS and rest_no_eq != ""
        ):
            ph = placeholder_for_value(name, rest_no_eq)
            if kind == KIND_HAS:
                out_toks.append("-" + name + ph)
            elif kind == KIND_ANY:
                out_toks.append("-" + name + "<str>")
            else:
                out_toks.append("-" + name + ph)
            i += 1
            continue
        if kind in (KIND_HAS, KIND_SEP):
            out_toks.append("-" + name)
            if i + 1 >= n:
                out_toks.append("<missing>")
                i += 1
                continue
            out_toks.append(placeholder_for_value(name, expanded[i + 1]))
            i += 2
            continue
        out_toks.append("<flag>")
        i += 1
    return out_toks, modes, leftover


def error_code(exc: BaseException) -> str:
    msg = str(exc)
    if msg in ERROR_CODES:
        return ERROR_CODES[msg]
    return "other"


def hsc2hs_diag_enabled() -> bool:
    """Opt-in diagnostic only. Off unless exactly \"1\". No semantic effect."""
    return os.environ.get(HSC2HS_DIAG_ENV) == "1"


def is_hsc2hs_invocation(cwd: str, expanded: list[str]) -> bool:
    """Narrow gate: hsc2hs package tree or argv paths, not all GHC calls."""
    cwd_n = posix(os.path.normpath(cwd)).lower()
    if HSC2HS_PATH_MARKER in cwd_n:
        return True
    if os.path.isfile(os.path.join(cwd, HSC2HS_CABAL_NAME)):
        return True
    for arg in expanded:
        if HSC2HS_PATH_MARKER in posix(arg).lower():
            return True
    return False


def redact_diag_token(tok: str) -> str:
    if looks_secret(tok):
        return "<redacted>"
    return tok


def classify_i_tokens(argv: list[str]) -> list[dict[str, str]]:
    """Ordered bare-reset vs attached/separate ``-i`` classification (Cabal sense).

    Bare ``-i`` followed by a dash-prefixed token is a reset (does not consume
    the next flag). Diagnostic only — does not change absolutize_non_optp_path_args.
    """
    out: list[dict[str, str]] = []
    i = 0
    n = len(argv)
    while i < n:
        arg = argv[i]
        if arg == "-i":
            if i + 1 < n and not argv[i + 1].startswith("-"):
                out.append(
                    {
                        "kind": "separate_value",
                        "token": "-i",
                        "value": redact_diag_token(argv[i + 1]),
                    }
                )
                i += 2
            else:
                out.append({"kind": "bare_reset", "token": "-i"})
                i += 1
            continue
        if arg.startswith("-i") and len(arg) > 2:
            out.append({"kind": "attached", "token": redact_diag_token(arg)})
            i += 1
            continue
        i += 1
    return out


def sanitize_diag_argv(argv: list[str]) -> list[str]:
    toks = [redact_diag_token(a) for a in argv]
    if len(toks) > MAX_HSC2HS_DIAG_ARGV_TOKENS:
        toks = toks[:MAX_HSC2HS_DIAG_ARGV_TOKENS] + ["<truncated-tokens>"]
    if (
        len(json.dumps(toks, ensure_ascii=True, separators=(",", ":")).encode("utf-8"))
        > MAX_HSC2HS_DIAG_ARGV_BYTES
    ):
        kept: list[str] = []
        for t in toks:
            trial = kept + [t]
            encoded = json.dumps(
                trial + ["<truncated-bytes>"], ensure_ascii=True, separators=(",", ":")
            ).encode("utf-8")
            if len(encoded) > MAX_HSC2HS_DIAG_ARGV_BYTES:
                break
            kept.append(t)
        toks = kept + ["<truncated-bytes>"]
    return toks


def sha256_file(path: str) -> str | None:
    try:
        h = hashlib.sha256()
        with open(path, "rb") as fh:
            while True:
                chunk = fh.read(1024 * 1024)
                if not chunk:
                    break
                h.update(chunk)
        return h.hexdigest()
    except OSError:
        return None


def hsc2hs_diag_dir(cwd: str, out: str) -> str:
    env = os.environ.get(HSC2HS_DIAG_DIR_ENV, "").strip()
    if env:
        return env
    if out:
        return os.path.join(out, "hsc2hs-diag")
    return os.path.join(cwd, SHADOW_DIRNAME, "hsc2hs-diag")


def hsc2hs_diag_unique_stem() -> str:
    return (
        "hsc2hs-diag-"
        + str(os.getpid())
        + "-"
        + str(time.time_ns())
        + "-"
        + secrets.token_hex(4)
    )


def orig_rsp_paths(user: list[str]) -> list[str]:
    paths: list[str] = []
    for arg in user:
        if arg.startswith("@") and not arg.startswith("@@") and len(arg) > 1:
            paths.append(arg[1:])
    return paths


def rewritten_rsp_paths(created: list[str]) -> list[str]:
    return [p for p in created if is_unique_rsp_path(p)]


def write_hsc2hs_diag_record(record: dict, dest_dir: str) -> str | None:
    try:
        os.makedirs(dest_dir, exist_ok=True)
    except OSError:
        return None
    stem = hsc2hs_diag_unique_stem()
    path = os.path.join(dest_dir, stem + ".json")
    body = json.dumps(record, ensure_ascii=True, indent=2, sort_keys=True) + "\n"
    raw = body.encode("utf-8")
    if len(raw) > MAX_HSC2HS_DIAG_RECORD_BYTES:
        record = dict(record)
        record["truncated"] = True
        record["expanded_input_argv"] = sanitize_diag_argv(
            list(record.get("expanded_input_argv") or [])
        )[:32]
        record["transformed_output_argv"] = sanitize_diag_argv(
            list(record.get("transformed_output_argv") or [])
        )[:32]
        body = json.dumps(record, ensure_ascii=True, indent=2, sort_keys=True) + "\n"
        raw = body.encode("utf-8")[:MAX_HSC2HS_DIAG_RECORD_BYTES]
    try:
        fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o644)
        try:
            os.write(fd, raw)
        finally:
            os.close(fd)
    except FileExistsError:
        path = os.path.join(dest_dir, hsc2hs_diag_unique_stem() + ".json")
        try:
            fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o644)
            try:
                os.write(fd, raw)
            finally:
                os.close(fd)
        except OSError:
            return None
    except OSError:
        return None
    return path


def preserve_rewritten_rsp_on_failure(
    created: list[str], dest_dir: str, ghc_rc: int
) -> str | None:
    if ghc_rc == 0:
        return None
    rsps = rewritten_rsp_paths(created)
    if not rsps:
        return None
    src = rsps[-1]
    try:
        os.makedirs(dest_dir, exist_ok=True)
    except OSError:
        return None
    dest = os.path.join(dest_dir, hsc2hs_diag_unique_stem() + ".rsp.fail")
    try:
        with open(src, "rb") as rf, open(dest, "xb") as wf:
            while True:
                chunk = rf.read(1024 * 1024)
                if not chunk:
                    break
                wf.write(chunk)
        return dest
    except OSError:
        return None


def emit_hsc2hs_diag(
    *,
    initial_cwd: str,
    out: str,
    user: list[str],
    expanded: list[str],
    branch: str,
    order: int,
    source_dirs: list[str],
    transformed: list[str],
    exec_cwd: str | None,
    created: list[str],
    ghc_rc: int,
) -> None:
    if not hsc2hs_diag_enabled():
        return
    if not is_hsc2hs_invocation(initial_cwd, expanded):
        return
    dest_dir = hsc2hs_diag_dir(initial_cwd, out)
    preserved = preserve_rewritten_rsp_on_failure(created, dest_dir, ghc_rc)
    orig_hashes = [sha256_file(p) for p in orig_rsp_paths(user)]
    rew_hashes = [sha256_file(p) for p in rewritten_rsp_paths(created)]
    record = {
        "schema": HSC2HS_DIAG_SCHEMA,
        "initial_cwd": initial_cwd,
        "expanded_input_argv": sanitize_diag_argv(expanded),
        "branch": branch,
        "order": order,
        "source_dirs": [redact_diag_token(s) for s in source_dirs],
        "transformed_output_argv": sanitize_diag_argv(transformed),
        "exec_cwd": exec_cwd,
        "orig_rsp_sha256": orig_hashes[0] if orig_hashes else None,
        "rewritten_rsp_sha256": rew_hashes[-1] if rew_hashes else None,
        "i_classification": classify_i_tokens(expanded),
        "ghc_returncode": ghc_rc,
        "rewritten_rsp_preserved": preserved,
    }
    path = write_hsc2hs_diag_record(record, dest_dir)
    if path is not None:
        print(HSC2HS_DIAG_PREFIX + " path=" + path, file=sys.stderr)


def cg_argv_capture_enabled() -> bool:
    """Opt-in one-module capture. Off unless exactly \"1\". No semantic effect."""
    return os.environ.get(CG_ARGV_CAPTURE_ENV) == "1"


def _blob_mentions_components_graph(blob: str) -> bool:
    return any(marker in blob for marker in CG_ARGV_CAPTURE_MARKERS)


def _tokens_mention_stage1(tokens: list[str], cwd: str) -> bool:
    paths = [cwd, *tokens]
    for p in paths:
        n = posix(p)
        if "/stage1/" in n or n.endswith("/stage1") or "/stage1\\" in p.replace("/", "\\"):
            return True
        # path segment match without requiring trailing slash alone
        parts = n.replace("\\", "/").split("/")
        if "stage1" in parts:
            return True
    return False


def is_stage1_cabal_componentsgraph_invocation(
    cwd: str,
    expanded: list[str],
    transformed: list[str],
    created: list[str],
) -> bool:
    """Narrow gate: stage1 Cabal ComponentsGraph compile only."""
    blobs: list[str] = [cwd, *expanded, *transformed]
    for path in rewritten_rsp_paths(created):
        try:
            with open(path, "r", encoding="utf-8", errors="replace") as fh:
                blobs.append(fh.read(MAX_CG_ARGV_CAPTURE_RSP_BYTES + 1))
        except OSError:
            continue
    joined = "\n".join(blobs)
    if not _blob_mentions_components_graph(joined):
        return False
    if not _tokens_mention_stage1(expanded + transformed + [cwd], cwd):
        return False
    return True


def cg_argv_capture_dir(cwd: str, out: str) -> str:
    env = os.environ.get(CG_ARGV_CAPTURE_DIR_ENV, "").strip()
    if env:
        return env
    if out:
        return os.path.join(out, "cg-argv-capture")
    return os.path.join(cwd, SHADOW_DIRNAME, "cg-argv-capture")


def cg_argv_capture_unique_stem() -> str:
    return (
        "cg-argv-"
        + str(os.getpid())
        + "-"
        + str(time.time_ns())
        + "-"
        + secrets.token_hex(4)
    )


def sanitize_cg_argv(argv: list[str]) -> list[str]:
    toks = [redact_diag_token(a) for a in argv]
    if len(toks) > MAX_CG_ARGV_CAPTURE_ARGV_TOKENS:
        toks = toks[:MAX_CG_ARGV_CAPTURE_ARGV_TOKENS] + ["<truncated-tokens>"]
    encoded_len = len(
        json.dumps(toks, ensure_ascii=True, separators=(",", ":")).encode("utf-8")
    )
    if encoded_len > MAX_CG_ARGV_CAPTURE_ARGV_BYTES:
        kept: list[str] = []
        for t in toks:
            trial = kept + [t]
            enc = json.dumps(
                trial + ["<truncated-bytes>"], ensure_ascii=True, separators=(",", ":")
            ).encode("utf-8")
            if len(enc) > MAX_CG_ARGV_CAPTURE_ARGV_BYTES:
                break
            kept.append(t)
        toks = kept + ["<truncated-bytes>"]
    return toks


def read_rsp_capture_contents(created: list[str]) -> list[dict[str, str | None]]:
    out: list[dict[str, str | None]] = []
    for path in rewritten_rsp_paths(created):
        entry: dict[str, str | None] = {
            "path": redact_diag_token(path),
            "sha256": sha256_file(path),
            "text": None,
        }
        try:
            with open(path, "rb") as fh:
                raw = fh.read(MAX_CG_ARGV_CAPTURE_RSP_BYTES + 1)
            truncated = len(raw) > MAX_CG_ARGV_CAPTURE_RSP_BYTES
            if truncated:
                raw = raw[:MAX_CG_ARGV_CAPTURE_RSP_BYTES]
            text = raw.decode("utf-8", errors="replace")
            if looks_secret(text):
                text = "<redacted>"
            if truncated:
                text = text + "\n<truncated-rsp-bytes>"
            entry["text"] = text
        except OSError:
            entry["text"] = None
        out.append(entry)
    return out


def write_cg_argv_capture_record(record: dict, dest_dir: str) -> str | None:
    try:
        os.makedirs(dest_dir, exist_ok=True)
    except OSError:
        return None
    stem = cg_argv_capture_unique_stem()
    path = os.path.join(dest_dir, stem + ".json")
    body = json.dumps(record, ensure_ascii=True, indent=2, sort_keys=True) + "\n"
    raw = body.encode("utf-8")
    if len(raw) > MAX_CG_ARGV_CAPTURE_RECORD_BYTES:
        record = dict(record)
        record["truncated"] = True
        record["post_rewrite_argv"] = sanitize_cg_argv(
            list(record.get("post_rewrite_argv") or [])
        )[:32]
        contents = list(record.get("rewritten_rsp_contents") or [])
        for item in contents:
            if isinstance(item, dict) and isinstance(item.get("text"), str):
                item["text"] = item["text"][:4096] + "\n<truncated>"
        record["rewritten_rsp_contents"] = contents
        body = json.dumps(record, ensure_ascii=True, indent=2, sort_keys=True) + "\n"
        raw = body.encode("utf-8")[:MAX_CG_ARGV_CAPTURE_RECORD_BYTES]
    try:
        fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o644)
        try:
            os.write(fd, raw)
        finally:
            os.close(fd)
    except FileExistsError:
        path = os.path.join(dest_dir, cg_argv_capture_unique_stem() + ".json")
        try:
            fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o644)
            try:
                os.write(fd, raw)
            finally:
                os.close(fd)
        except OSError:
            return None
    except OSError:
        return None
    return path


def emit_cg_argv_capture(
    *,
    initial_cwd: str,
    out: str,
    expanded: list[str],
    transformed: list[str],
    exec_cwd: str | None,
    created: list[str],
    ghc_rc: int,
) -> None:
    if not cg_argv_capture_enabled():
        return
    if not is_stage1_cabal_componentsgraph_invocation(
        initial_cwd, expanded, transformed, created
    ):
        return
    dest_dir = cg_argv_capture_dir(initial_cwd, out)
    rsp_contents = read_rsp_capture_contents(created)
    record = {
        "schema": CG_ARGV_CAPTURE_SCHEMA,
        "module": CG_ARGV_CAPTURE_MODULE,
        "initial_cwd": redact_diag_token(initial_cwd),
        "exec_cwd": redact_diag_token(exec_cwd) if exec_cwd else None,
        "post_rewrite_argv": sanitize_cg_argv(transformed),
        "rewritten_rsp_contents": rsp_contents,
        "rewritten_rsp_sha256": [c.get("sha256") for c in rsp_contents],
        "ghc_returncode": ghc_rc,
    }
    path = write_cg_argv_capture_record(record, dest_dir)
    if path is not None:
        print(CG_ARGV_CAPTURE_PREFIX + " path=" + path, file=sys.stderr)


def capture_on_error_enabled() -> bool:
    return os.environ.get("GHC_JVM_OPTP_CAPTURE") == "1"


def capture_v2_enabled() -> bool:
    return capture_on_error_enabled() and os.environ.get("GHC_JVM_OPTP_CAPTURE_V2") == "1"


def sanitize_exc_message(exc: BaseException) -> str:
    msg = str(exc).replace("\n", " ").strip()
    if looks_secret(msg):
        return "<redacted>"
    if len(msg) > 160:
        return msg[:160] + "…"
    return msg


def rsp_capture_line(user: list[str]) -> str | None:
    for arg in user:
        if not arg.startswith("@") or arg.startswith("@@"):
            continue
        path = arg[1:]
        try:
            expanded = expand_response([arg])
        except OptPOutStableError:
            return RSP_CAPTURE_PREFIX + " err=expand-failed"
        tokens, _, leftover = redact_expanded_argv(expanded)
        body = " ".join(tokens)
        return (
            RSP_CAPTURE_PREFIX
            + " leftover="
            + str(leftover)
            + " n="
            + str(len(tokens))
            + " : "
            + body
        )
    return None


def exc_capture_line(exc: BaseException) -> str:
    return EXC_CAPTURE_PREFIX + " err=" + error_code(exc) + " msg=" + sanitize_exc_message(exc)


def argv_shape_line(
    user: list[str],
    exc: BaseException | None = None,
    *,
    prefix: str = SHAPE_PREFIX,
    max_tokens: int = MAX_SHAPE_TOKENS,
    max_bytes: int = MAX_SHAPE_BYTES,
) -> str:
    """Deterministic redacted argv shape. Never contains raw values."""
    rsp = 1 if argv_had_response_file(user) else 0
    try:
        expanded = expand_response(user)
    except OptPOutStableError:
        expanded = []
        for a in user:
            if a.startswith("@") and not a.startswith("@@"):
                expanded.append("@<rsp>")
            elif looks_secret(a):
                expanded.append("<redacted>")
            elif is_option_name_token(a) and a in mode_token_set():
                expanded.append(a)
            elif a.startswith("-") and is_option_name_token(a):
                expanded.append(a)
            else:
                expanded.append("<file>")
    tokens, modes, leftover = redact_expanded_argv(expanded)
    if len(tokens) > max_tokens:
        tokens = tokens[:max_tokens] + ["<truncated>"]
    mode_s = ",".join(modes) if modes else "none"
    err = error_code(exc) if exc is not None else "ok"
    head = (
        prefix
        + " modes="
        + mode_s
        + " leftover="
        + str(leftover)
        + " rsp="
        + str(rsp)
        + " n="
        + str(min(len(tokens), max_tokens))
        + " err="
        + err
        + " :"
    )
    body = " ".join(tokens)
    line = head + ((" " + body) if body else "")
    if len(line.encode("ascii", "replace")) > max_bytes:
        raw = line.encode("ascii", "replace")[: max_bytes - 12] + b" <truncated>"
        line = raw.decode("ascii", "replace")
    return line


def main(argv: list[str] | None = None) -> int:
    import subprocess

    created: list[str] = []
    cwd = os.getcwd()
    out = ""
    user: list[str] = []
    parsed = False
    try:
        real_ghc, out, user, no_object_determinism = parse_helper_argv(
            list(sys.argv[1:] if argv is None else argv)
        )
        parsed = True
        libffi_active = libffi_trace_enabled() and is_libffi_invocation_cwd(cwd)
        if libffi_active:
            libffi_trace_reset()
            libffi_trace_record_enter(user, cwd, out)
        if path_trace_enabled() or h2010_probe_trace_enabled() or libffi_active:
            path_trace_begin_invocation()
        if h2010_probe_trace_enabled():
            h2010_probe_trace_reset()
        had = argv_had_response_file(user)
        expanded_for_diag: list[str] = []
        branch_name = "unknown"
        branch_order = -1
        try:
            expanded_for_diag = expand_response(user)
            branch_name, branch_order = resolve_transform_branch(expanded_for_diag, out)
        except OptPOutStableError:
            expanded_for_diag = list(user)
        # w258-09: pure-query probes (e.g. Cabal's `ghc --numeric-version`
        # version check) exit before any compile and never read Paths_*.hs
        # inputs. Skip both file-mutating steps for them: there is nothing
        # to placeholderize or normalize, and drv discovery (store .drv
        # glob) cannot resolve inside the Linux Nix sandbox, where an
        # uncaught ValueError killed the probe with empty stdout
        # (Cabal-1008). transform() below applies the same predicate, so
        # the skip stays consistent with the passthrough branch.
        try:
            query_only_probe = is_pure_query_passthrough(expanded_for_diag)
        except OptPOutStableError:
            query_only_probe = False
        # Option A (043000Z AUTHORIZED; 045000Z FAIL closed): placeholderize
        # original Paths_*.hs BEFORE optp shadowing. Applying the placeholder
        # to the post-transform shadow breaks the byte-identity invariant on
        # the next ghc call (Cabal-syntax OptPOutStableError / shadow dest
        # exists with different bytes). Touch user argv + initial cwd only.
        apply_paths_out_placeholder = None
        _ph_env = os.environ.get("GHC_JVM_PATHS_OUT_PLACEHOLDER")
        if _ph_env and os.path.isfile(_ph_env):
            import importlib.util
            from pathlib import Path as _Path

            _spec = importlib.util.spec_from_file_location(
                "paths_out_placeholder", _ph_env
            )
            _mod = importlib.util.module_from_spec(_spec)
            assert _spec.loader is not None
            _spec.loader.exec_module(_mod)
            apply_paths_out_placeholder = _mod.apply_paths_out_placeholder
        else:
            try:
                from paths_out_placeholder import apply_paths_out_placeholder
            except ImportError:
                import importlib.util
                from pathlib import Path as _Path

                _pp = _Path(__file__).resolve().parent / "paths_out_placeholder.py"
                if _pp.is_file():
                    _spec = importlib.util.spec_from_file_location(
                        "paths_out_placeholder", _pp
                    )
                    _mod = importlib.util.module_from_spec(_spec)
                    assert _spec.loader is not None
                    _spec.loader.exec_module(_mod)
                    apply_paths_out_placeholder = _mod.apply_paths_out_placeholder
        if apply_paths_out_placeholder is not None and not query_only_probe:
            apply_paths_out_placeholder(list(expanded_for_diag), cwd)
        # T1 (162500Z ACCEPT): tool Paths pre-compile normalize to drv-declared
        # out BEFORE shadowing. Separate from Option A; never eeee; never L1.
        apply_tool_paths_normalize = None
        _tn_env = os.environ.get("GHC_JVM_TOOL_PATHS_NORMALIZE")
        if _tn_env and os.path.isfile(_tn_env):
            import importlib.util

            _tspec = importlib.util.spec_from_file_location(
                "tool_paths_out_normalize", _tn_env
            )
            _tmod = importlib.util.module_from_spec(_tspec)
            assert _tspec.loader is not None
            _tspec.loader.exec_module(_tmod)
            apply_tool_paths_normalize = _tmod.normalize_tool_paths_hs_to_declared_out
        else:
            try:
                from tool_paths_out_normalize import (  # type: ignore
                    normalize_tool_paths_hs_to_declared_out as apply_tool_paths_normalize,
                )
            except ImportError:
                import importlib.util
                from pathlib import Path as _Path

                _tp = _Path(__file__).resolve().parent / "tool_paths_out_normalize.py"
                if _tp.is_file():
                    _tspec = importlib.util.spec_from_file_location(
                        "tool_paths_out_normalize", _tp
                    )
                    _tmod = importlib.util.module_from_spec(_tspec)
                    assert _tspec.loader is not None
                    _tspec.loader.exec_module(_tmod)
                    apply_tool_paths_normalize = (
                        _tmod.normalize_tool_paths_hs_to_declared_out
                    )
        if (
            apply_tool_paths_normalize is not None
            and not query_only_probe
            and (os.environ.get("GHC_JVM_ORACLE_DRV") or os.environ.get("out"))
        ):
            # Resolve via optional ORACLE_DRV or live $out → .drv / scratch match.
            apply_tool_paths_normalize(list(expanded_for_diag), cwd)
        ghc_args, source_dirs, exec_cwd = ghc_argv_after_transform(
            user,
            out,
            cwd,
            had_response_file=had,
            created=created,
            inject_object_determinism=not no_object_determinism,
        )
        allow_orig_rsp = is_pure_query_passthrough(expand_response(user))
        if not allow_orig_rsp:
            assert_no_foreign_rsp_forward(
                ghc_args, cwd, out, source_dirs, created, exec_cwd=exec_cwd
            )
        run_cwd = exec_cwd if exec_cwd is not None else cwd
        proc = subprocess.run([real_ghc, *ghc_args], cwd=run_cwd)
        rc = proc.returncode
        try:
            copy_back_output_artifacts(
                getattr(ghc_argv_after_transform, "last_copyback", [])
            )
        except OptPOutStableError:
            raise
        except OSError as exc:
            raise OptPOutStableError("output copy-back failed") from exc
        try:
            emit_hsc2hs_diag(
                initial_cwd=cwd,
                out=out,
                user=user,
                expanded=expanded_for_diag,
                branch=branch_name,
                order=branch_order,
                source_dirs=source_dirs,
                transformed=ghc_args,
                exec_cwd=exec_cwd,
                created=created,
                ghc_rc=rc,
            )
        except Exception:
            if hsc2hs_diag_enabled():
                print(HSC2HS_DIAG_PREFIX + " err=diag-failed", file=sys.stderr)
        try:
            emit_cg_argv_capture(
                initial_cwd=cwd,
                out=out,
                expanded=expanded_for_diag,
                transformed=ghc_args,
                exec_cwd=exec_cwd,
                created=created,
                ghc_rc=rc,
            )
        except Exception:
            if cg_argv_capture_enabled():
                print(CG_ARGV_CAPTURE_PREFIX + " err=capture-failed", file=sys.stderr)
        if libffi_active:
            libffi_trace_record_exit(rc)
            libffi_trace_emit_argv_capture(user)
            path_trace_flush()
            libffi_trace_flush()
    except OptPOutStableError as exc:
        print(f"OptPOutStableError {exc}", file=sys.stderr)
        if hsc2hs_diag_enabled() and parsed:
            try:
                expanded_err = list(user)
                branch_err, order_err = "error", -1
                try:
                    expanded_err = expand_response(user)
                    branch_err, order_err = resolve_transform_branch(expanded_err, out)
                except OptPOutStableError:
                    pass
                emit_hsc2hs_diag(
                    initial_cwd=cwd,
                    out=out or "",
                    user=user,
                    expanded=expanded_err,
                    branch=branch_err,
                    order=order_err,
                    source_dirs=[],
                    transformed=[],
                    exec_cwd=None,
                    created=created,
                    ghc_rc=2,
                )
            except Exception:
                print(HSC2HS_DIAG_PREFIX + " err=diag-failed", file=sys.stderr)
        if cg_argv_capture_enabled() and parsed:
            try:
                expanded_cg = list(user)
                try:
                    expanded_cg = expand_response(user)
                except OptPOutStableError:
                    pass
                emit_cg_argv_capture(
                    initial_cwd=cwd,
                    out=out or "",
                    expanded=expanded_cg,
                    transformed=[],
                    exec_cwd=None,
                    created=created,
                    ghc_rc=2,
                )
            except Exception:
                print(CG_ARGV_CAPTURE_PREFIX + " err=capture-failed", file=sys.stderr)
        if libffi_trace_enabled() and parsed and is_libffi_invocation_cwd(cwd):
            libffi_trace_record_exit(2, exc)
            libffi_trace_emit_argv_capture(user, exc)
            path_trace_flush()
            shadow_rel_trace_flush()
            libffi_trace_flush()
        elif capture_on_error_enabled() and parsed:
            try:
                print(
                    argv_shape_line(user, exc, prefix=CAPTURE_PREFIX),
                    file=sys.stderr,
                )
                if capture_v2_enabled():
                    print(exc_capture_line(exc), file=sys.stderr)
                    print(
                        argv_shape_line(
                            user,
                            exc,
                            prefix=CAPTURE_V2_PREFIX,
                            max_tokens=MAX_V2_SHAPE_TOKENS,
                            max_bytes=MAX_V2_SHAPE_BYTES,
                        ),
                        file=sys.stderr,
                    )
                    rsp_line = rsp_capture_line(user)
                    if rsp_line is not None:
                        print(rsp_line, file=sys.stderr)
                    path_trace_flush()
                    h2010_probe_trace_flush()
                    shadow_rel_trace_flush()
            except Exception:
                print(CAPTURE_PREFIX + " err=capture-failed", file=sys.stderr)
        if ARGV_SHAPE_ON_ERROR and parsed:
            try:
                print(argv_shape_line(user, exc), file=sys.stderr)
            except Exception:
                print(SHAPE_PREFIX + " err=shape-failed", file=sys.stderr)
        rc = 2
    finally:
        try:
            cleanup_created(created, cwd, out or cwd)
        except OptPOutStableError:
            pass
        # Do not cleanup_shadow here: shared .p-det-optp-out-stable holds
        # sibling in-flight unique @rsp files and immutable headers.
    return rc


if __name__ == "__main__":
    raise SystemExit(main())
