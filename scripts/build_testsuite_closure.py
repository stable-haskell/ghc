#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic builder for `.build/testsuite-closure/*.jstg.json` (Goal 0035).

Ensures the extra boot/base/deepseq/array/ghc-experimental/containers/
bytestring/binary/text/transformers/mtl/ghc-boot/ghc-boot-th/ghc-internal/
os-string/ghc-heap (w297 burn-down units) plus template-haskell/parsec/
ghc-platform base leaves (wave30 units)
JSTG closure modules used by `UpstreamTestsuiteBatchDriver` during the
stock GHC 9.14 testsuite campaign exist under `<build>/testsuite-closure/`.

The only backend driver is `exe-ghc`: the stage1 `exe:ghc` is both the
document producer (``--ghc-libdir <pinned> --jstg-out <stage>``) and the
downstream jar backend, with no `jvm/compiler/` Java subprocess and no
fallback lane. `ensure_testsuite_closure` semantics: when every expected
document is present, manifest-verified and covered by a matching unified
producer stamp, it returns the closure directory without invoking the
producer. Any missing, stale or unmanifested document (e.g., on a clean
`.build/` tree) forces a deterministic rebuild from the pinned GHC 9.14
source tree (plus fixed-output out-of-tree package sources) by that same
`exe:ghc`; a rebuild whose producer, pinned libdir or pinned sources are
unavailable fails closed instead of returning a stale tree as ready.
When an out-of-tree store source is absent, the pinned offline hackage
tarball backs the unit instead; a spec with no source anywhere is
reported on stderr, never silently skipped.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path
from typing import NamedTuple

# Note [B3 Python Tooling Perf]
# Linearized hot paths (no CLI, schema, checksum, or refusal change):
# ``check_closure_agrees`` reads each ``*.jstg.json`` document once and
# reuses the cached parse for both the hash index and the import-agreement
# pass (was: two full directory walks with two JSON parses per file);
# ``ensure_testsuite_closure`` filters ``missing`` against a ``set`` of
# rebuild specs (was: ``spec not in <list>`` quadratic scan); the
# out-of-tree batch include-dir dedup tracks a ``set`` alongside the
# ordered list (was: ``inc not in <list>`` scan per candidate).
# See Note [B3 Python Tooling Perf].
ROOT = Path(__file__).resolve().parents[1]

# Note [w298 backend driver]: ``--backend-driver`` (env
# ``GHC_JVM_BACKEND_DRIVER``, legacy ``GHC_JVM_USE_EXE_GHC=1``) resolves
# to the sole driver, ``exe-ghc``; it never routes closure documents to
# a Java compiler lane.
#
# Note [closeboot88 jvm/compiler retirement]: the legacy Java compiler
# lane is retired. There is no auto fallback to Java: the default is
# ``exe-ghc`` even when the stage1 binary does not (yet) resolve, and
# absence fails closed only at the real compiler need
# (:func:`require_exe_ghc` / the rebuild preflight), so a warm,
# stamp-matching tree still skips without invoking any producer.
# Explicitly requesting ``java-compiler`` -- via flag, via
# ``GHC_JVM_BACKEND_DRIVER``, via a legacy-prefixed spelling such as
# ``legacy-java-compiler``, or via the legacy
# ``GHC_JVM_USE_EXE_GHC=0`` opt-out -- is refused clearly
# (``ValueError`` naming the retirement) instead of silently reviving
# a ``jvm/compiler/`` Java subprocess. Unknown values also fail closed.
#
# Note [closure68 unified producer]: on the ``exe-ghc`` route the stage1
# ``exe:ghc`` is now BOTH the document producer and the jar backend:
# every recipe invokes ``exe:ghc --ghc-libdir <pinned libdir>
# --jstg-out <stage> ...`` and never requires or invokes the legacy
# bootstrap ``ghc-jvm-frontend``. Its stamp is a fresh cryptographic
# version (``closure-frontend-exe-unified-4``) hashing the exe bytes,
# the pinned oracle identity, the pinned libdir path AND its
# ``settings``/``package.conf.d`` contents, the argv recipe tag and
# this file's bytes, so an old dual-provider
# (``closure-frontend-exe-1``), path-only unified-2 or missing stamp
# never matches. The legacy ``frontend_fingerprint`` two-provider helper
# is preserved verbatim for its existing independent unit-test callers;
# no production path uses it as the stamp identity (that is
# :func:`unified_producer_fingerprint`).
# Kept as the historically recognised driver names; ``java-compiler``
# is recognised only to refuse it clearly (see
# :func:`resolve_backend_driver`).
BACKEND_DRIVERS = ("exe-ghc", "java-compiler")
RETIRED_JAVA_COMPILER = (
    "backend driver {!r} is retired: the legacy jvm/compiler Java "
    "compiler lane was deleted (Goal 0037 closeboot88); use "
    "'exe-ghc' (stage1 exe:ghc in-process, no Java subprocess)")


def _refuse_retired_java_driver(driver: str) -> None:
    raise ValueError(RETIRED_JAVA_COMPILER.format(driver))


def _is_retired_java_driver(driver: str) -> bool:
    norm = driver.strip().lower()
    return "java" in norm or norm.startswith("legacy")


DEFAULT_EXE_GHC = ROOT / ".build" / "goal0037" / "stage1" / "ghc"


def resolve_exe_ghc(explicit=None, env=None) -> Path | None:
    """Stage1 ``exe:ghc`` from flag > ``$GHC_JVM_EXE`` > default, else None."""
    env = os.environ if env is None else env
    raw = explicit or env.get("GHC_JVM_EXE", "")
    cand = Path(raw) if raw else DEFAULT_EXE_GHC
    return cand if cand.is_file() else None


def resolve_backend_driver(explicit=None, env=None, exe=None) -> str:
    """Resolve the backend driver (see Note [closeboot88 jvm/compiler retirement]).

    Precedence: flag > ``GHC_JVM_BACKEND_DRIVER`` > legacy
    ``GHC_JVM_USE_EXE_GHC=1`` > default ``exe-ghc``. The default is
    ``exe-ghc`` even when no stage1 binary resolves (``exe`` is kept
    for call-site compatibility and no longer selects a fallback):
    a missing exe fails closed only at the real compiler need
    (:func:`require_exe_ghc`), never by reviving the Java lane, and
    a warm stamp-matching tree still skips. Any explicit Java
    selection -- flag/env value naming ``java`` (including
    legacy-prefixed spellings) or the legacy
    ``GHC_JVM_USE_EXE_GHC=0/false/no/off`` opt-out -- is refused.
    """
    env = os.environ if env is None else env
    driver = str(explicit).strip() if explicit else str(
        env.get("GHC_JVM_BACKEND_DRIVER", "")).strip()
    if not driver:
        legacy = str(env.get("GHC_JVM_USE_EXE_GHC", "")).strip()
        if legacy:
            norm = legacy.lower()
            if norm in ("1", "true", "yes", "on"):
                driver = "exe-ghc"
            elif norm in ("0", "false", "no", "off") or "java" in norm:
                _refuse_retired_java_driver(
                    f"GHC_JVM_USE_EXE_GHC={legacy} (java-compiler opt-out)")
            # Any other legacy value is ignored: default exe-ghc.
    if driver:
        if _is_retired_java_driver(driver):
            _refuse_retired_java_driver(driver)
        if driver.strip().lower() != "exe-ghc":
            raise ValueError(
                f"unknown backend driver {driver!r} (want 'exe-ghc'; "
                "the legacy 'java-compiler' lane is retired)")
        return "exe-ghc"
    return "exe-ghc"


def require_exe_ghc(driver, explicit=None, env=None) -> Path:
    """The stage1 binary for ``exe-ghc``; fail closed when absent."""
    exe = resolve_exe_ghc(explicit, env=env)
    if driver == "exe-ghc" and exe is None:
        raise ValueError(
            "backend-driver=exe-ghc but no stage1 exe:ghc resolves "
            "(set GHC_JVM_EXE or build .build/goal0037/stage1/ghc)")
    return exe


PINNED_SOURCE = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
PINNED_GHC = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")

# Out-of-tree package sources: `array` and `deepseq` ship outside the
# pinned GHC source tree (`PINNED_SOURCE/libraries` has no `array/` or
# `deepseq/`). These fixed-output nix sources provide their `.hs` files;
# every module is compiled by the stage1 `exe:ghc`
# (`--ghc-libdir <pinned> --jstg-out <stage>`) at its unit's
# `OOT_OPT_FLAGS` level against the installed `.hi` interfaces, exactly
# like in-tree specs.
OOT_SOURCES: dict[str, list[Path]] = {
    "array-0.5.8.0": [
        Path("/nix/store/6kp6wnibg19m5z1wmqyapcf9zsrj8ws9-array-0.5.8.0-src"),
    ],
    "deepseq-1.5.1.0": [
        Path("/nix/store/an4hgjryclnab4d8w6a0v8las7h7dydi-deepseq-1.5.1.0-src"),
    ],
    "binary-0.8.9.3": [
        Path("/nix/store/447lk79hm0b9adxdd78zkjf6anrmhrxa-binary-0.8.9.3-src"),
    ],
    "bytestring-0.12.2.0": [
        Path("/nix/store/2lgg9sp9bl259s7whh5mx3f17ipvp9w4-bytestring-0.12.2.0-src"),
    ],
    "containers-0.8": [
        Path("/nix/store/0v4gk5szwk9sh6l0pjn4qakjmr83pf33-containers-0.8-src"),
    ],
    "mtl-2.3.1": [
        Path("/nix/store/l9zp7c4rfj4s4spm20dqbd2q7f437cdf-mtl-2.3.1-src"),
    ],
    "text-2.1.3": [
        Path("/nix/store/7lq93a2b6caqdwaqz37wynhqcdmdmf3m-text-2.1.3-src"),
    ],
    "transformers-0.6.1.2": [
        Path("/nix/store/7jpcn8xlg7m4hdh1isca7pnd4m8408jf-transformers-0.6.1.2-src"),
    ],
}

# Offline hackage tarballs backing the same out-of-tree units. When the
# ambient `OOT_SOURCES` store paths are absent (fresh or partial nix
# closures carry no `*-src` outputs), the builder extracts these pinned,
# fixed-output tarballs instead of silently skipping the unit's specs --
# a silent skip used to leave bytestring/binary/container references
# refused as "not in the program" (pixel-matrix jvm-temurin FAIL where
# stock-ghc-oracle passes). Tarballs are store bytes, never a download.
def _resolve_hackage_tarball_dir(pinned: Path, sentinel: str) -> Path:
    """Resolve the offline tarball directory without hardcoding one host.

    The pinned store path is the derivation output for the current
    `nix/hackage-tarballs.nix` (same hash on every host once built); an
    explicit `HACKAGE_TARBALL_DIR` override or any realized
    `*-ghc-hackage-offline-tarballs` closure holding the required
    tarball is accepted first, so a host that has not (re)built the
    pinned derivation yet still resolves instead of failing closed on a
    machine-local path.
    """
    override = os.environ.get("HACKAGE_TARBALL_DIR", "")
    if override and Path(override).is_dir():
        return Path(override)
    try:
        if (pinned / sentinel).is_file():
            return pinned
    except OSError:
        pass
    try:
        fallbacks = sorted(
            Path("/nix/store").glob("*-ghc-hackage-offline-tarballs"))
    except OSError:
        fallbacks = []
    for candidate in fallbacks:
        try:
            if (candidate / sentinel).is_file():
                return candidate
        except OSError:
            continue
    return pinned


HACKAGE_TARBALL_DIR = _resolve_hackage_tarball_dir(
    Path("/nix/store/68i012dd53n7gl9i90fcwvx9hhj7pd3c-ghc-hackage-offline-tarballs"),
    "array-0.5.8.0.tar.gz")
OOT_TARBALLS: dict[str, str] = {
    "array-0.5.8.0": "array-0.5.8.0.tar.gz",
    "binary-0.8.9.3": "binary-0.8.9.3.tar.gz",
    "bytestring-0.12.2.0": "bytestring-0.12.2.0.tar.gz",
    "containers-0.8": "containers-0.8.tar.gz",
    "deepseq-1.5.1.0": "deepseq-1.5.1.0.tar.gz",
    "exceptions-0.10.11": "exceptions-0.10.11.tar.gz",
    "directory-1.3.10.0": "directory-1.3.10.0.tar.gz",
    # file-io-0.1.5 (g37-fileio45): pinned offline tarball backs
    # System.File.OsPath.* / System.File.Platform*, which directory's
    # Common/Posix modules import at runtime (missing45:
    # System.File.OsPath.Internal.openFileWithCloseOnExec1 refusals).
    "file-io-0.1.5": "file-io-0.1.5.tar.gz",
    "filepath-1.5.4.0": "filepath-1.5.4.0.tar.gz",
    "mtl-2.3.1": "mtl-2.3.1.tar.gz",
    # os-string-2.0.8 (w297): pinned offline tarball backs System.OsString.*;
    # without it the batch recipe never ran and directory/filepath OsPath
    # importers refused as "not in the program" (15-72x per darwin-5 logs).
    "os-string-2.0.8": "os-string-2.0.8.tar.gz",
    "process-1.6.29.0": "process-1.6.29.0.tar.gz",
    "time-1.15": "time-1.15.tar.gz",
    "unix-2.8.8.0": "unix-2.8.8.0.tar.gz",
    "stm-2.5.3.1": "stm-2.5.3.1.tar.gz",
    "pretty-1.1.3.6": "pretty-1.1.3.6.tar.gz",
    "text-2.1.3": "text-2.1.3.tar.gz",
    "transformers-0.6.1.2": "transformers-0.6.1.2.tar.gz",
    # parsec-3.1.18.0 (wave30): pinned offline tarball backs the
    # Text.Parsec.* / Text.ParserCombinators.Parsec.* batch; without it
    # parser importers refused as "not in the program" (baseline:
    # Text.Parsec.Combinator.choice, Text.Parsec.Prim.$fStreamListmtok).
    "parsec-3.1.18.0": "parsec-3.1.18.0.tar.gz",
}

# Units whose Haskell module tree lives under a `src/` subdirectory of the
# package root (their `include/` directory, when present, stays at the root).
OOT_SRC_SUBDIR: dict[str, str] = {
    "binary-0.8.9.3": "src",
    "exceptions-0.10.11": "src",
    "containers-0.8": "src",
    "pretty-1.1.3.6": "src",
    "text-2.1.3": "src",
    # time keeps its library under `lib/` (cabal `hs-source-dirs: lib`).
    "time-1.15": "lib",
    # parsec keeps its library under `src/` (wave30; cabal
    # `hs-source-dirs: src`).
    "parsec-3.1.18.0": "src",
}

# Units whose cabal `hs-source-dirs` lists the package root *plus* a
# platform subdirectory (file-io: `.` for System.File.OsPath[.Internal]
# and System.File.PlatformPath[.Internal], `posix/` for the other-module
# System.File.Platform on this platform). Such units probe/cache every
# listed base and the batch passes one `-i` per holding directory, so
# same-unit imports across the split resolve in one frontend batch.
OOT_EXTRA_SRC_SUBDIRS: dict[str, list[str]] = {
    "file-io-0.1.5": ["posix"],
}

# Units whose `.hs` sources are CPP over `MIN_VERSION_<dep>` macros from
# the package's own generated `cabal_macros.h` (file-io gates its
# os-string import on `MIN_VERSION_filepath(1,5,0)`). Their batches
# force-include that header (`-optP-include`, as the ghc-internal recipe
# does) and fail closed when the pinned oracle does not provide it.
OOT_CABAL_MACROS_UNITS: frozenset[str] = frozenset({
    "file-io-0.1.5",
    # parsec (wave30): Text.Parsec.Prim guards a compatibility branch
    # behind `#if !MIN_VERSION_base(4,13,0)`, so its batch force-includes
    # the pinned oracle's generated cabal_macros.h like file-io above.
    "parsec-3.1.18.0",
})

# In-tree units whose closure modules share same-unit imports: they compile
# as one frontend batch per unit (self-consistent interface hashes), not
# via the one-module `_build_plain` path used for the standalone base docs.
IN_TREE_BATCH_UNITS: frozenset[str] = frozenset({
    "ghc-boot-9.14",
    # ghc-compact's two exposed modules share same-unit imports
    # (Serialized imports Compact); as a batch their recorded hashes are
    # self-consistent and a stale Compact document rebuilds whole-unit
    # via the OOT_REQUIRED_CONTENT canaries below (w266-08).
    "ghc-compact-0.1.0.0",
    # w297: ghc-heap (GHC.Exts.Heap.* modules import each other same-unit;
    # one batch keeps recorded interface hashes self-consistent) and
    # ghc-boot-th (GHC.Boot.TH.* universe, incl. Ppr; same-unit imports).
    "ghc-heap-9.14",
    "ghc-boot-th-9.14",
    # wave30: template-haskell (Language.Haskell.TH.* universe plus its
    # vendored System.FilePath other-modules; TH.Syntax imports
    # System.FilePath same-unit, so one batch keeps hashes consistent).
    "template-haskell-2.24.0.0",
    # wave98: ghci (GHCi.ResolvedBCO imports RemoteTypes/BreakArray
    # same-unit; GHCi.BinaryArray batches with the trio).
    "ghci-9.14",
    # The 22-module ghc-9.14 compiler subset (GHC_COMPILER_UNIT,
    # GHC_COMPILER_CLOSURE_MODULES below): FastString imports the
    # FastMutInt/Misc/Panic.Plain rows, StringBuffer and Ppr import
    # FastString/Panic.Plain, BufHandle imports FastMutInt/FastString,
    # Ppr imports BufHandle, SrcLoc imports Strict/Misc/FastString,
    # and Parser.String imports StringBuffer (spec'd), CharClass and
    # Parser.Errors.Types (spec'd here; `panic` resolves to
    # Panic.Plain's defining row through GHC.Utils.Panic's re-export),
    # so the subset compiles as one batch for self-consistent
    # same-unit interface hashes.
    "ghc-9.14",
})

# Per-unit optimization flags, mirroring the package's own library build
# (its `.cabal` `ghc-options`). The installed `.hi` files expose the
# workers and specializations that optimization level creates (bytestring's
# `packChars_$spackChunks`, containers' `fromList1`), and `-O1` clients
# reference them; a closure built at a lower level misses those bindings
# (`shootout/fasta` at `-O1`, `spectral/dom-lt` at `-O1`). Units absent
# here build at `-O1`, matching the boot-archive profile. A whole unit
# always (re)builds as one batch, so the recorded same-unit interface
# hashes stay self-consistent by construction; cross-unit imports resolve
# to the installed `.hi` files either way.
OOT_OPT_FLAGS: dict[str, list[str]] = {
    "bytestring-0.12.2.0": [
        "-O2",
        "-fmax-simplifier-iterations=10",
        "-fdicts-cheap",
        "-fspec-constr-count=6",
    ],
    "containers-0.8": ["-O2"],
    # exceptions' `.cabal` library stanza carries `ghc-options: -O2`.
    "exceptions-0.10.11": ["-O2"],
}


# Note [9.14.1 profile -O2]: under the 9.14.1 profile only (see
# :func:`resolve_producer_profile`) the docs mirror native GHC's -O2
# for ghc-internal, base and pretty. GHC.Boot.TH.PprLib references
# cat_$s$wsep1 in Text.PrettyPrint.Annotated.HughesPJ, which the -O1
# producer omits. Packages already built at -O2
# via ``OOT_OPT_FLAGS`` (bytestring/containers/exceptions) stay -O2 in
# both profiles and every other unit stays at the historical -O1.
NATIVE_9141_O2_UNITS: frozenset[str] = frozenset({
    "ghc-internal",
    "base-4.22.0.0",
    "pretty-1.1.3.6",
})


def _oot_opt_flags(unit_id: str, *, is_9141: bool = False) -> list[str]:
    """Optimization flags for `unit_id` (default `-O1`)."""
    if is_9141 and unit_id in NATIVE_9141_O2_UNITS:
        return ["-O2"]
    return list(OOT_OPT_FLAGS.get(unit_id, ["-O1"]))


# Required content markers: (filename, substring) pairs proving a unit's
# closure documents were built with `OOT_OPT_FLAGS`. An older `-O1`
# closure lacks these `-O2`-only workers; when any marker is absent the
# whole unit rebuilds as one batch (self-consistent hashes, see above).
OOT_REQUIRED_CONTENT: dict[str, list[tuple[str, str]]] = {
    "bytestring-0.12.2.0": [
        (
            "bytestring-0.12.2.0_Data.ByteString.Lazy.Internal.jstg.json",
            "packChars_$spackChunks",
        ),
    ],
    "containers-0.8": [
        ("containers-0.8_Data.IntMap.Strict.Internal.jstg.json", "fromList1"),
        # w271-s1b live ``tcrun021`` refusal: ``call of
        # Data.Map.Internal.fromList from unit containers-0.8, which
        # is not in the program``. A stale-but-present Internal
        # document predating the current ``-O2`` full batch may lack
        # the wrapper binders below (only workers present) while the
        # IntMap canary above passes, suppressing rebuild forever.
        # Quoted-binder markers name the wrappers the pinned sources
        # define (`Data.Map.Internal.fromList`,
        # `Data.Set.Internal.fromList`, `Data.Sequence.Internal.
        # fromList`); fresh full-batch documents define them
        # (measured in existing closure trees), so healthy trees
        # stay a zero-cost no-op.
        ("containers-0.8_Data.Map.Internal.jstg.json", '"name":"fromList"'),
        ("containers-0.8_Data.Set.Internal.jstg.json", '"name":"fromList"'),
        ("containers-0.8_Data.Sequence.Internal.jstg.json", '"name":"fromList"'),
    ],
    # Link-critical binding canaries (live `arr014` / `ado001` gaps): a
    # stale-but-present document is invisible to the `missing` check, so
    # without a content marker it lingers forever and the reachable Main
    # binding keeps refusing as "not in the program". Each marker names
    # the exact refused binding, so any document predating the current
    # full-batch recipe (older batch composition, older flags, or a
    # truncated emission) trips a whole-unit rebuild that re-emits it.
    # `array-0.5.8.0`: `arr014` needs the `MArray (STArray s) e (ST s)`
    # instance DFun `Data.Array.Base.$fMArraySTArrayeST0`; a stale
    # `Data.Array.Base` document without it refuses `Main.main_sat#1`.
    "array-0.5.8.0": [
        ("Data.Array.Base.jstg.json", "$fMArraySTArrayeST0"),
        # `dynamic002(normal)`: `Data.Array.Base.$tcUArray from unit
        # array-0.5.8.0 is not in the program`. The `UArray` TyCon
        # representation lives in this same document; a stale Base
        # document carrying the MArray DFun but no `$tcUArray` passes
        # the marker above yet still refuses every Typeable-generating
        # client reference. Same whole-unit rebuild trigger.
        ("Data.Array.Base.jstg.json", "$tcUArray"),
    ],
    # `pretty-1.1.3.6`: `ado001`/`ado-optimal` need the `Eq Doc`
    # instance DFun `Text.PrettyPrint.HughesPJ.$fEqDoc1` (suffixed: the
    # sibling `Annotated.HughesPJ` `Eq` DFun already claims `$fEqDoc`);
    # a stale HughesPJ document without it refuses `Main.main96`.
    # `Main.run` (`print d` over `PP.Doc`) additionally needs the
    # `Show Doc` DFun `$fShowDoc` (live w252 `ado001` refusal: `value
    # Text.PrettyPrint.HughesPJ.$fShowDoc from unit pretty-1.1.3.6 is
    # not in the program` from a HughesPJ document that still carries
    # `$fEqDoc1`); a Show-less document must trip the same whole-unit
    # rebuild. Fresh full-batch documents define both (measured), so
    # healthy trees stay a zero-cost no-op.
    # `ghc-compact-0.1.0.0`: live w266 darwin-5 shard refused
    # `GHC.Compact.compactAdd`/`compactSize` (`T17044`, `compact_share`)
    # although a Compact document was present: a stale document built
    # by an older recipe lacks those exported binders yet passes the
    # mere-existence check forever (no canary existed for this unit).
    # Fresh `-O1` documents define both (measured with the pinned
    # frontend). The quoted-binder markers cannot be satisfied by
    # primop references (`compactAdd#`) or sibling names
    # (`compactAddWithSharing`), so a binder-less document trips the
    # whole-unit batch rebuild. `importCompact` guards Serialized.
    "ghc-compact-0.1.0.0": [
        ("GHC.Compact.jstg.json", '"name":"compactAdd"'),
        ("GHC.Compact.jstg.json", '"name":"compactSize"'),
        ("GHC.Compact.Serialized.jstg.json", '"name":"importCompact"'),
    ],
    # `base-4.22.0.0`: live w267 pixel rc=3 refusals (`CompareLength`,
    # `First-Semigroup-sconcat`) name binders a stale-but-present base
    # document may lack: `Data.List.compareLength` (and its NonEmpty
    # twin, `CompareLength`) and `Data.Semigroup.$fSemigroupFirst_$csconcat`
    # (`First-Semigroup-sconcat`). Neither unit is a batch unit with a
    # canary, so mere document presence suppressed rebuild forever (the
    # ghc-compact pattern above). Quoted-binder markers cannot be met
    # by primop/worker references (`$wcompareLength` alone); fresh `-O1`
    # documents define both wrappers (measured in the fleet closure).
    "base-4.22.0.0": [
        # W275-s2a: `Data.Fixed` documents reference
        # `GHC.Internal.TH.Syntax.$p1Quote`; a stale document lacking
        # that reference (or built without the TH ref-doc staged) must
        # trip the whole-unit rebuild instead of refusing at link.
        ("Data.Fixed.jstg.json", "$p1Quote"),
        ("base-4.22.0.0_Data.List.jstg.json", '"name":"compareLength"'),
        ("Data.List.NonEmpty.jstg.json", '"name":"compareLength"'),
        ("base-4.22.0.0_Data.Semigroup.jstg.json", "$fSemigroupFirst_$csconcat"),
        # SystemInfoTest: the refused `fullCompilerVersion`
        # binder itself (`System/Info.hs`); the quoted-binder marker
        # cannot be met by `$wfullCompilerVersion` or the
        # `__GLASGOW_HASKELL_FULL_VERSION__` macro text alone, so a
        # stale/partial System.Info document trips the base rebuild.
        ("System.Info.jstg.json", '"name":"fullCompilerVersion"'),
    ],
    # `ghc-internal`: `CgStaticPointers`/`DsStaticPointers`/
    # `GcStaticPointers`/`ListStaticPointers` reach
    # `GHC.Internal.StaticPtr.deRefStaticPtr`/`unsafeLookupStaticPtr`/
    # `staticPtrKeys` through the `GHC.StaticPtr` re-export (references
    # resolve to the defining module). A stale StaticPtr document
    # lacking the wrapper binders (only `$wunsafeLookupStaticPtr`
    # workers present) refuses every such Main at link. Fresh `-O1`
    # recipe documents define all three (measured); the canary forces
    # the whole unit through the generated-first internal recipe
    # (see the `ghc-internal` routing in `ensure_testsuite_closure`).
    "ghc-internal": [
        ("GHC.Internal.StaticPtr.jstg.json", '"name":"deRefStaticPtr"'),
        ("GHC.Internal.StaticPtr.jstg.json", '"name":"unsafeLookupStaticPtr"'),
        ("GHC.Internal.StaticPtr.jstg.json", '"name":"staticPtrKeys"'),
        # w297: TH programs reference GHC.Internal.TH.Syntax.mkName*;
        # a stale Syntax document without it must trip the internal
        # whole-unit rebuild instead of refusing at link (rc=3, ~71x).
        ("GHC.Internal.TH.Syntax.jstg.json", "mkName"),
        # StableName (stable43): `makeStableName` importers reach
        # `GHC.Internal.StableName.{makeStableName,hashStableName,
        # eqStableName}` through the GHC.StableName /
        # System.Mem.StableName re-exports (references resolve to the
        # defining module). A stale defining document lacking the
        # wrapper binders (only `makeStableName#` primop references
        # present) passes mere existence forever and refuses every
        # such Main at link as "not in the program". Fresh documents
        # define all three wrappers (pinned source); quoted-binder
        # markers cannot be met by primop references.
        ("GHC.Internal.StableName.jstg.json", '"name":"makeStableName"'),
        ("GHC.Internal.StableName.jstg.json", '"name":"hashStableName"'),
        ("GHC.Internal.StableName.jstg.json", '"name":"eqStableName"'),
        # wave30 leaves: baseline refused GHC.Internal.InfoProv.whereFrom
        # and GHC.Internal.System.Environment.Blank.getEnv.
        # Quoted-binder markers name wrappers defined in the pinned
        # sources (InfoProv.hs whereFrom, Blank.hsc getEnv); a stale
        # document lacking them trips the whole-unit internal rebuild.
        # GHC.Internal.RTS.Flags (T12870g/h, stack004): `getGCFlags`
        # is the wrapper the samples reach through the GHC.RTS.Flags
        # facade. The quoted-binder marker cannot be met by primop
        # references alone, so a stale defining document lacking the
        # wrapper trips the whole-unit internal rebuild instead of
        # refusing importers at link. Only getGCFlags is backed by
        # the symbolic GCFlags production-lowering lane; the remaining RTSFlags getters stay
        # refused bindings in that lane. GHC.Internal.Stats
        # deliberately carries no marker and no spec
        # (closure53delta): production JVM lowering refuses it
        # (unsupported ccall getRTSStatsEnabled), so it stays on the
        # previous scratch branch with no result credit.
        ("GHC.Internal.RTS.Flags.jstg.json", '"name":"getGCFlags"'),
        ("GHC.Internal.InfoProv.jstg.json", '"name":"whereFrom"'),
        ("GHC.Internal.System.Environment.Blank.jstg.json", '"name":"getEnv"'),
        # tc213: `modifySTRef` is defined only in
        # GHC.Internal.Data.STRef (pinned source); the Strict
        # re-export and GHC.Internal.STRef documents carry no such
        # binder. The quoted-binder marker cannot be met by the
        # `$wmodifySTRef` worker alone, so a stale-but-present
        # defining document trips the whole-unit internal rebuild
        # instead of refusing tc213-class importers at link.
        ("GHC.Internal.Data.STRef.jstg.json", '"name":"modifySTRef"'),
    ],
    # `template-haskell-2.24.0.0` (wave30): baseline refused
    # Language.Haskell.TH.Syntax.liftData (defined in TH.Syntax) and
    # TH.Lib.dataD/conP/mkBytes (Boot.TH.Lib defining rows already
    # spec'd). The Syntax marker proves a fresh full TH batch.
    "template-haskell-2.24.0.0": [
        ("template-haskell-2.24.0.0_Language.Haskell.TH.Syntax.jstg.json",
         '"name":"liftData"'),
    ],
    # `parsec-3.1.18.0` (wave30): baseline refused
    # Text.Parsec.Combinator.choice and Text.Parsec.Prim.$fStreamListmtok
    # (the Stream [tok] instance DFun). Both markers name binders only a
    # fresh full tarball batch defines.
    "parsec-3.1.18.0": [
        ("parsec-3.1.18.0_Text.Parsec.Combinator.jstg.json",
         '"name":"choice"'),
        ("parsec-3.1.18.0_Text.Parsec.Prim.jstg.json",
         "$fStreamListmtok"),
    ],
    # `ghc-platform-0.1.0.0` (wave30): baseline refused
    # GHC.Platform.ArchOS.stringEncodeArch (defined in ArchOS.hs).
    "ghc-platform-0.1.0.0": [
        ("ghc-platform-0.1.0.0_GHC.Platform.ArchOS.jstg.json",
         '"name":"stringEncodeArch"'),
    ],
    "pretty-1.1.3.6": [
        (
            "pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json",
            "$fEqDoc1",
        ),
        (
            "pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json",
            "$fShowDoc",
        ),
    ],
    # W269-03: `-package stm/containers/unix/directory/process` tests
    # resolve only when these units' documents are the current full
    # batch; containers already carries its `-O2` canary above. The
    # remaining four had no canary, so a stale-but-present document
    # (partial/older batch lacking the defining wrappers below)
    # suppressed rebuild forever and refused at link as "not in the
    # program". Quoted-binder markers name wrappers defined in the
    # pinned sources (TVar `modifyTVar`/`stateTVar`, Posix.Files
    # `getFileStatus`, Files.Common `fileSize`, System.Directory
    # `createDirectory`/`getDirectoryContents`, System.Process
    # `readProcess`/`createProcess`, Posix `createProcess_Internal`); fresh
    # full-batch documents define them, so healthy trees stay a no-op.
    "stm-2.5.3.1": [
        ("stm-2.5.3.1_Control.Concurrent.STM.TVar.jstg.json", '"name":"modifyTVar"'),
        ("stm-2.5.3.1_Control.Concurrent.STM.TVar.jstg.json", '"name":"stateTVar"'),
    ],
    "unix-2.8.8.0": [
        ("unix-2.8.8.0_System.Posix.Files.jstg.json", '"name":"getFileStatus"'),
        ("unix-2.8.8.0_System.Posix.Files.Common.jstg.json", '"name":"fileSize"'),
    ],
    "directory-1.3.10.0": [
        ("directory-1.3.10.0_System.Directory.jstg.json", '"name":"createDirectory"'),
        ("directory-1.3.10.0_System.Directory.jstg.json", '"name":"getDirectoryContents"'),
    ],
    # `file-io-0.1.5`: directory's Common references the `-O1` worker
    # `System.File.OsPath.Internal.openFileWithCloseOnExec1` (missing45);
    # the source-defined wrapper below proves a fresh full batch (a stale
    # document predating the batch lacks it and would refuse at link).
    "file-io-0.1.5": [
        ("file-io-0.1.5_System.File.OsPath.Internal.jstg.json", '"name":"openFileWithCloseOnExec"'),
        ("file-io-0.1.5_System.File.OsPath.Internal.jstg.json", '"name":"openBinaryFile"'),
    ],
    "process-1.6.29.0": [
        ("process-1.6.29.0_System.Process.jstg.json", '"name":"readProcess"'),
        ("process-1.6.29.0_System.Process.jstg.json", '"name":"createProcess"'),
        ("process-1.6.29.0_System.Process.Posix.jstg.json", '"name":"createProcess_Internal"'),
    ],
    # `text-2.1.3` IO modules (471-doc preflight refusal): the parsec
    # closure documents `Text.Parsec.Text` / `Text.Parsec.Text.Lazy`
    # import `Data.Text.IO.readFile1` / `Data.Text.Lazy.IO.readFile1`
    # as externals, but the recipe registered neither module (nor
    # their shared same-unit import `Data.Text.Internal.IO`), so the
    # production compile refused the unknown import. Markers name the
    # source-defined `readFile` wrappers in the two IO documents and
    # `hGetLineWith` in Internal.IO; a present-but-legacy text tree
    # lacking the IO documents trips the whole-unit rebuild instead
    # of lingering as a partial batch. Fresh full-batch documents
    # define all three (pinned sources).
    "text-2.1.3": [
        ("text-2.1.3_Data.Text.IO.jstg.json", '"name":"readFile"'),
        ("text-2.1.3_Data.Text.Lazy.IO.jstg.json", '"name":"readFile"'),
        ("text-2.1.3_Data.Text.Internal.IO.jstg.json", '"name":"hGetLineWith"'),
    ],
    # `filepath-1.5.4.0` / `os-string-2.0.8` (ospath45): directory's
    # `System.Directory.Internal.Common`/`System.OsPath` importers
    # refused `System.OsPath.*`/`System.OsString.*` as "not in the
    # program" (missing45: `System.OsPath.joinPath`,
    # `System.OsPath.Posix.Internal.$waddTrailingPathSeparator`,
    # `System.OsString.Posix.decodeUtf`, Encoding.Internal, …). The
    # legacy-only filepath batch predates the os-string specs below it
    # in `CLOSURE_SPECS` and carried no canary, so present-but-legacy
    # documents suppressed the whole-unit rebuild forever. Quoted-
    # binder markers name wrappers defined in the pinned templates
    # (`OsPath/Common.hs` `joinPath`, `FilePath/Internal.hs`
    # `addTrailingPathSeparator` via `OsPath/Posix/Internal.hs`,
    # `OsString/Common.hs` `encodeUtf`, `OsString/Internal.hs` `pack`);
    # fresh full-batch documents define them, healthy trees stay no-op.
    "filepath-1.5.4.0": [
        ("filepath-1.5.4.0_System.OsPath.jstg.json", '"name":"joinPath"'),
        (
            "filepath-1.5.4.0_System.OsPath.Posix.Internal.jstg.json",
            '"name":"addTrailingPathSeparator"',
        ),
    ],
    "os-string-2.0.8": [
        ("os-string-2.0.8_System.OsString.Posix.jstg.json", '"name":"encodeUtf"'),
        ("os-string-2.0.8_System.OsString.Internal.jstg.json", '"name":"pack"'),
    ],
    # `ghc-heap-9.14` (heap51): cold48 refused Heap/Stack/PeekProfInfo
    # because the batch omitted their five generated siblings (Utils,
    # FFIClosures_*, PeekProfInfo_*) plus FFIClosures.hs. Markers name
    # binders only a full 18-module batch defines in these documents
    # (pinned sources: Heap.getClosureDataFromHeapRep,
    # Stack.stackFrameSize, PeekProfInfo_ProfilingEnabled.
    # peekStgTSOProfInfo); a stale partial batch trips whole-unit
    # rebuild and the stamp gate withholds the stamp while any spec
    # is skipped/missing, so a partial batch never stamps valid.
    "ghc-heap-9.14": [
        ("ghc-heap-9.14_GHC.Exts.Heap.jstg.json", '"name":"getClosureDataFromHeapRep"'),
        ("ghc-heap-9.14_GHC.Exts.Stack.jstg.json", '"name":"stackFrameSize"'),
        ("ghc-heap-9.14_GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingEnabled.jstg.json", '"name":"peekStgTSOProfInfo"'),
    ],
    # `ghc-9.14` (parser_unit_tests): Main's `shouldBe` over
    # `Either StringLexError String` refused
    # `unknown callee $fShowStringLexError` because the
    # Parser.String document was absent. `shouldBe` needs both
    # Show (failure message) and Eq (`==` on the Either), so the
    # markers name the two DFuns in Parser.String (`$fShowStringLexError`/
    # `$fEqStringLexError`, deriving (Show,Eq) for StringLexError at
    # String.hs:39) and the Errors.Types worker the derived Show
    # delegates to (`$w$cshowsPrec`, see SLICED_CLOSURE_SEEDS: the
    # sliced Errors.Types document defines that worker, not the
    # whole-module `$fShowLexErr`/`$fEqLexErr` dictionaries -- no
    # closure document references those). Anchored `"name":"…"`
    # markers keep bare substring mentions from satisfying the
    # canary; a stale-but-present document lacking any DFun trips
    # the whole-unit in-tree rebuild instead of passing mere
    # existence forever. Fresh full-batch documents define all three.
    "ghc-9.14": [
        ("ghc-9.14_GHC.Parser.String.jstg.json", '"name":"$fShowStringLexError"'),
        ("ghc-9.14_GHC.Parser.String.jstg.json", '"name":"$fEqStringLexError"'),
        ("ghc-9.14_GHC.Parser.Errors.Types.jstg.json", '"name":"$w$cshowsPrec"'),
        ("ghc-9.14_GHC.Settings.Config.jstg.json", '"name":"cProjectName"'),
        # Reject stale slices that omitted a dictionary or an empty
        # constructor worker. See Note [Dataflow.Label binding slice].
        ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", '"name":"mkHooplLabel"'),
        ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", '"name":"$fEqLabel"'),
        ("ghc-9.14_GHC.Cmm.Dataflow.Graph.jstg.json", '"name":"revPostorderFrom"'),
        # See Note [Dataflow analysis slice].
        ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", '"name":"mkFactBase"'),
        ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", '"name":"analyzeCmmFwd"'),
        ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", '"name":"mapInsert"'),
        ("ghc-9.14_GHC.Data.Word64Map.Strict.Internal.jstg.json", '"name":"insert"'),
        ("ghc-9.14_GHC.Data.Word64Map.Internal.jstg.json", '"name":"foldlWithKey"'),
        ("ghc-9.14_GHC.Data.Word64Map.Internal.jstg.json", '"name":"Nil","ns":"v"'),
        ("ghc-9.14_GHC.Data.Word64Set.Internal.jstg.json", '"name":"Nil","ns":"v"'),
    ],
    # `time-1.15`: `ThreadDelay001` refused `unknown callee
    # $fShowUTCTime` -- the orphan `Show UTCTime` instance DFun lives
    # in `Data.Time.LocalTime.Internal.ZonedTime` (pinned tarball),
    # not in `...Clock.Internal.UTCTime` (which derives no Show), and
    # ZonedTime was in the excluded LocalTime-completion set. Markers
    # name the refused DFun and the source-defined wrappers its chain
    # needs (`utcToLocalTime` in LocalTime, `getTimeZone` in Foreign);
    # a stale partial LocalTime batch trips the whole-unit rebuild.
    "time-1.15": [
        ("time-1.15_Data.Time.LocalTime.Internal.ZonedTime.jstg.json", '"name":"$fShowUTCTime"'),
        ("time-1.15_Data.Time.LocalTime.Internal.CalendarDiffTime.jstg.json", '"name":"$fEqCalendarDiffTime"'),
        ("time-1.15_Data.Time.LocalTime.Internal.LocalTime.jstg.json", '"name":"utcToLocalTime"'),
        ("time-1.15_Data.Time.LocalTime.Internal.Foreign.jstg.json", '"name":"getTimeZone"'),
    ],
}

# Bare `-package <name>` (testsuite flag) -> closure unit id, for the
# five units this wiring guarantees (W269-03). Resolution is by exact
# spec presence: every module of these units is in `CLOSURE_SPECS`
# (containers/stm/unix exact cabal sets; directory/process POSIX-only
# sets excluding Windows/JavaScript siblings), so a `-package` test's
# imports link against the ensured documents instead of refusing.
PACKAGE_UNIT_IDS: dict[str, str] = {
    "stm": "stm-2.5.3.1",
    "containers": "containers-0.8",
    "unix": "unix-2.8.8.0",
    "directory": "directory-1.3.10.0",
    "process": "process-1.6.29.0",
}

# Extra frontend flags per out-of-tree unit, mirroring the package's own
# build: bytestring's `common language` default-extensions plus the
# non-JS `-DPURE_HASKELL=0` branch; text's only default-extension
# (NondecreasingIndentation). Intra-batch interface hashes stay
# self-consistent regardless; cross-unit imports resolve to the
# installed `.hi` files either way.
OOT_EXTRA_FLAGS: dict[str, list[str]] = {
    "bytestring-0.12.2.0": [
        "-DPURE_HASKELL=0",
        "-XBangPatterns",
        "-XDeriveDataTypeable",
        "-XDeriveGeneric",
        "-XDeriveLift",
        "-XFlexibleContexts",
        "-XFlexibleInstances",
        "-XLambdaCase",
        "-XMagicHash",
        "-XMultiWayIf",
        "-XNamedFieldPuns",
        "-XPatternSynonyms",
        "-XRankNTypes",
        "-XScopedTypeVariables",
        "-XStandaloneDeriving",
        "-XTupleSections",
        "-XTypeApplications",
        "-XTypeOperators",
        "-XUnboxedTuples",
    ],
    "text-2.1.3": ["-XNondecreasingIndentation"],
    # pretty's `Text.PrettyPrint.HughesPJ` guards its `Safe`/`DeriveGeneric`
    # pragmas behind `#if __GLASGOW_HASKELL__`, so the frontend must run the
    # C preprocessor (measured: without `-cpp` it refuses with a parse
    # error on `#`). The remaining package extensions (`BangPatterns`,
    # `DeriveGeneric`) ride per-file `LANGUAGE` pragmas in the sources.
    "pretty-1.1.3.6": ["-cpp"],
    # filepath's Posix/Windows modules are `#include "Internal.hs"`
    # templates (legacy String path: pure base imports only, no
    # os-string); they need the C preprocessor, like pretty above.
    "filepath-1.5.4.0": ["-cpp"],
    # os-string's Posix/Windows modules are `#include "Common.hs"`
    # CPP templates (like filepath above); ghc-heap's Heap.hs carries
    # `#include "ghcconfig.h"` + PROFILING/WORDS_BIGENDIAN CPP (w297).
    "os-string-2.0.8": ["-cpp"],
    # file-io's OsPath.Internal/Platform carry `MIN_VERSION_filepath`
    # CPP (see OOT_CABAL_MACROS_UNITS); without `-cpp` the frontend
    # refuses on the `#if` lines.
    "file-io-0.1.5": ["-cpp"],
    "ghc-heap-9.14": ["-cpp"],
    # time's cabal uses `default-language: GHC2021` plus PatternSynonyms/
    # LambdaCase/ViewPatterns default-extensions. The builder's
    # `-XHaskell2010` (via `_plain_flags`, applied before these) makes
    # the pinned frontend reject postpositive `qualified` imports and
    # `pattern` exports; restating the package language after it
    # (measured) restores the package's own parse.
    "time-1.15": ["-XGHC2021", "-XPatternSynonyms", "-XLambdaCase", "-XViewPatterns"],
    # parsec (wave30): Text.Parsec.Prim carries `#if !MIN_VERSION_base`
    # (see OOT_CABAL_MACROS_UNITS); the remaining cabal other-extensions
    # ride per-file LANGUAGE pragmas in the tarball sources.
    "parsec-3.1.18.0": ["-cpp"],
}


FRONTEND_STAMP_NAME = ".frontend-fingerprint"
# Per-document SHA-256 manifest bound beside the producer stamp at
# stamp-write time (see `_read_documents_manifest`): the stamp alone
# binds producer inputs, never the emitted document bytes.
FRONTEND_DOCUMENTS_NAME = ".frontend-documents"


def _sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def frontend_fingerprint(frontend: Path, exe: Path | None = None) -> str | None:
    """Frontend(+exe)+recipe identity for the closure documents (INV-COMP-008).

    Hashes the frontend bytes plus this builder's own bytes (specs,
    flags, recipes live here), so a frontend ABI bump or a recipe
    change invalidates every present-but-stale document instead of
    letting mere presence suppress the rebuild forever. Returns
    ``None`` when no frontend file exists (legacy no-op path).

    When ``exe`` is given, this historical helper binds BOTH providers
    (the former bootstrap ``ghc-jvm-frontend`` emitter and the stage1
    ``exe:ghc``): stamping either binary alone let documents emitted by
    a stale provider survive the other provider's fix
    (duplicate-OsPath-binder documents outlived the frontend fix that
    removed them). It is preserved verbatim for its existing independent
    unit-test callers; production stamping uses
    :func:`unified_producer_fingerprint` on the ``exe-ghc`` route, where
    ``exe:ghc`` alone is both producer and jar backend. Returns
    ``None`` when either provider named by this helper is absent --
    never a single-provider fallback digest in that case.
    """
    path = Path(frontend)
    if not path.is_file():
        return None
    recipe = _sha256_file(Path(__file__).resolve()).encode("ascii")
    digest = hashlib.sha256()
    if exe is None:
        digest.update(b"closure-frontend-1\0")
        digest.update(_sha256_file(path).encode("ascii"))
        digest.update(b"\0")
        digest.update(recipe)
        return digest.hexdigest()
    exe_path = Path(exe)
    if not exe_path.is_file():
        return None
    digest.update(b"closure-frontend-exe-1\0")
    digest.update(b"frontend\0")
    digest.update(_sha256_file(path).encode("ascii"))
    digest.update(b"\0")
    digest.update(b"exe\0")
    digest.update(_sha256_file(exe_path).encode("ascii"))
    digest.update(b"\0")
    digest.update(b"recipe\0")
    digest.update(recipe)
    return digest.hexdigest()


def frontend_stamp_matches(closure_dir: Path, fingerprint: str | None) -> bool:
    """True only when the stamped frontend identity equals ``fingerprint``."""
    if not fingerprint:
        return False
    try:
        stamped = (Path(closure_dir) / FRONTEND_STAMP_NAME).read_text(
            encoding="utf-8").strip()
    except (OSError, UnicodeError):
        return False
    return stamped == fingerprint


def _read_documents_manifest(closure_dir: Path) -> dict[str, str] | None:
    """Read a unique SHA-256 for each filename, or refuse the manifest."""
    try:
        lines = (Path(closure_dir) / FRONTEND_DOCUMENTS_NAME).read_text(
            encoding="utf-8").splitlines()
    except (OSError, UnicodeError):
        return None
    manifest: dict[str, str] = {}
    for line in lines:
        parts = line.split()
        if len(parts) != 2 or not re.fullmatch("[0-9a-f]{64}", parts[0]) or parts[1] in manifest:
            return None
        manifest[parts[1]] = parts[0]
    return manifest or None


def _documents_manifest_text(closure_dir: Path, names: set[str]) -> str:
    """Manifest text binding ``names`` to their current file bytes."""
    return "".join("%s  %s\n" % (_sha256_file(Path(closure_dir) / name), name)
                   for name in sorted(names))


def _file_digest_or_none(path: Path) -> str | None:
    try:
        return _sha256_file(path)
    except OSError:
        return None


def _pinned_ghc_libdir() -> Path:
    """Pinned oracle libdir passed as ``--ghc-libdir`` on the unified route.

    Same directory the ghc-internal recipe has always used
    (``<oracle>/lib`` for ``PINNED_GHC``); resolved through the module
    global so tests can point ``PINNED_GHC`` at a fixture oracle.
    """
    return PINNED_GHC.parent.parent / "lib"


# Note [9.14.1 exact unit IDs]: the pinned oracle is GHC 9.14.0 (bare
# registrations, e.g. ``base-4.22.0.0``), but a stage1 ``exe:ghc`` built
# with GHC 9.14.1 cannot decode the 9.14.0 ``package.cache``. Mirroring
# ``scripts/production_boot_docs.sh``: an explicit
# ``GHC_JVM_CAPTURE_LIBDIR`` wins; otherwise, only when the real exe's
# ``--numeric-version`` is exactly ``9.14.1``, the matching 9.14.1
# libdir is selected from a PATH ``ghc`` of the same version via
# ``--print-libdir``; anything else fails closed -- no guessing, no
# hardcoded store libdir. A selected .1 libdir must hold ``settings``
# and ``package.conf.d/package.cache``. Under that profile every known
# package's producer unit id is the exact ``id:`` of its single
# registration in the selected libdir's ``package.conf.d`` (e.g.
# ``base-4.22.0.0`` -> ``base-4.22.0.0-1a0f``); the wired-in
# ``ghc-internal`` stays bare as producer unit, but its registration
# must be exactly ``ghc-internal`` version ``9.1401.0`` with ``id:`` ==
# filename stem. Source-recipe unit identifiers in ``CLOSURE_SPECS``
# are untouched (they key CPP/source lookups and on-disk filenames);
# only ``-this-unit-id``, emitted document ``module.unit`` acceptance
# and the producer stamp (which hashes the selected libdir, settings
# and package.cache) follow the exact map.
#
# Note [9.14.1 process source]: the .0 recipe's spec unit stays
# ``process-1.6.29.0`` (tarball-backed), but GHC 9.14.1 registers
# ``process-1.6.26.1``. The .1 profile therefore builds process from
# the pinned 9.14.1 raw source tree below -- never by pretending the
# unchanged 1.6.29.0 sources are 1.6.26.1 -- and only when that tree's
# ``process.cabal`` version is exactly ``1.6.26.1`` and every spec
# module resolves under it; otherwise the profile fails closed.
PINNED_ORACLE_VERSION = "9.14.0"
PROCESS_SPEC_UNIT = "process-1.6.29.0"
PROCESS_9141_VERSION = "1.6.26.1"
PINNED_9141_PROCESS_SOURCE = Path(
    "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src"
    "/libraries/process")
# Packages whose version tracks the GHC release: in the 9.14.1
# profile their acceptable registration version is the .1 bump.
_GHC_VERSIONED_PACKAGES: frozenset[str] = frozenset({
    "ghc-boot", "ghc-boot-th", "ghc-heap", "ghc-experimental", "ghci",
    # The ghc-9.14 compiler-library subset tracks the release version
    # exactly like ghci-9.14 above (9.14 -> 9.14.1 profile).
    "ghc",
})
_GHC_VERSION_BUMP_9141 = {"9.14": "9.14.1", "9.1400.0": "9.1401.0"}
_CAPTURE_LIBDIR_ENV = "GHC_JVM_CAPTURE_LIBDIR"


def exe_numeric_version(exe) -> str | None:
    """Dotted ``--numeric-version`` of a real exe, else None for no exe.

    Bounded and fail-closed for a supplied exe: a missing,
    unexecutable, nonzero-exit, malformed-output or timed-out probe
    raises ``ValueError`` instead of silently yielding the legacy
    pinned 9.14 profile. Only ``exe is None`` (pure legacy callers
    with no producer at all) yields None. The two-part ``9.14``
    spelling is a real oracle version alongside the three-part
    ``9.14.0``.
    """
    if exe is None:
        return None
    try:
        proc = subprocess.run(
            [str(exe), "--numeric-version"], capture_output=True,
            text=True, timeout=10)
    except (OSError, subprocess.TimeoutExpired) as exc:
        raise ValueError(
            f"producer {exe} gave no --numeric-version answer "
            f"({exc}); refusing to guess the 9.14 oracle profile") from exc
    if proc.returncode != 0:
        raise ValueError(
            f"producer {exe} --numeric-version exited {proc.returncode} "
            f"({(proc.stderr or '').strip()[:200]}); refusing to guess "
            "the 9.14 oracle profile")
    version = (proc.stdout or "").strip()
    if not re.fullmatch(r"\d+\.\d+(?:\.\d+)?", version):
        raise ValueError(
            f"producer {exe} --numeric-version gave malformed version "
            f"{version!r}; refusing to guess the 9.14 oracle profile")
    return version


def _valid_capture_libdir(libdir: Path) -> bool:
    return libdir.is_dir() and (libdir / "package.conf.d").is_dir()


def _valid_9141_libdir(libdir: Path) -> bool:
    """A .1 libdir: db dir plus ``settings`` and ``package.cache``."""
    return (_valid_capture_libdir(libdir)
            and (libdir / "settings").is_file()
            and (libdir / "package.conf.d" / "package.cache").is_file())


_SUPPORTED_PRODUCER_VERSIONS = frozenset({"9.14", "9.14.0", "9.14.1"})


def resolve_producer_profile(exe=None, env=None) -> tuple[Path, bool]:
    """``(producer --ghc-libdir, is_9141_profile)``; fail closed on .1.

    An explicit nonempty ``$GHC_JVM_CAPTURE_LIBDIR`` wins and must be a
    directory holding ``package.conf.d`` (plus ``settings`` and
    ``package.cache`` when the exe is 9.14.1). Absent that, a real exe
    reporting exactly ``9.14.1`` selects the matching 9.14.1 libdir
    from a same-version PATH ghc. Reject unsupported reported versions
    regardless of whether the executable is a launcher or a native binary.
    A supplied exe that gives no proper ``--numeric-version`` answer
    refuses here (see :func:`exe_numeric_version`); only no exe at all
    keeps the legacy pinned profile.
    """
    env = os.environ if env is None else env
    override = str(env.get(_CAPTURE_LIBDIR_ENV, "")).strip()
    version = exe_numeric_version(exe)
    if version is not None and version not in _SUPPORTED_PRODUCER_VERSIONS:
        raise ValueError(
            f"unsupported producer GHC version {version} from "
            f"{exe}: supported producer versions are 9.14 (oracle), "
            "9.14.0 and 9.14.1; refusing legacy fallback")
    if override:
        libdir = Path(override)
        if version == "9.14.1":
            if not _valid_9141_libdir(libdir):
                raise ValueError(
                    f"{_CAPTURE_LIBDIR_ENV}={override} is not a matching "
                    "9.14.1 GHC libdir (package.conf.d, settings and "
                    "package.cache required); refusing")
            return libdir, True
        if not _valid_capture_libdir(libdir):
            raise ValueError(
                f"{_CAPTURE_LIBDIR_ENV}={override} is not a GHC libdir "
                "(directory with package.conf.d required); refusing")
        if any((libdir / "package.conf.d").glob("ghc-internal-9.1401.0*.conf")):
            raise ValueError("9.14 oracle cannot use the 9.14.1 package database")
        return libdir, False
    if version != "9.14.1":
        return _pinned_ghc_libdir(), False
    ghc = shutil.which("ghc")
    try:
        path_version = exe_numeric_version(ghc) if ghc is not None else None
    except ValueError:
        path_version = None
    if ghc is not None and path_version == "9.14.1":
        try:
            proc = subprocess.run(
                [ghc, "--print-libdir"], capture_output=True, text=True,
                timeout=10)
        except (OSError, subprocess.TimeoutExpired):
            proc = None
        cand = ((proc.stdout or "").strip() if proc else "")
        if cand and proc.returncode == 0:
            cand_libdir = Path(cand.splitlines()[0].strip())
            if _valid_9141_libdir(cand_libdir):
                return cand_libdir, True
    raise ValueError(
        "stage1 exe:ghc reports GHC 9.14.1 but no matching 9.14.1 "
        f"libdir resolves (no {_CAPTURE_LIBDIR_ENV} and no "
        "same-version ghc on PATH whose --print-libdir holds "
        "settings + package.cache); refusing to pair a 9.14.1 exe "
        "with the 9.14.0 oracle libdir")


def resolve_producer_libdir(exe=None, env=None) -> Path:
    """Producer ``--ghc-libdir`` for ``exe`` (see profile note)."""
    return resolve_producer_profile(exe, env=env)[0]


def _conf_registrations(libdir: Path) -> dict[str, list[tuple[str, str, str]]]:
    """``name -> [(version, id, conf stem)]`` from ``package.conf.d``."""
    registrations: dict[str, list[tuple[str, str, str]]] = {}
    pkgdb = Path(libdir) / "package.conf.d"
    if not pkgdb.is_dir():
        return registrations
    for conf in sorted(pkgdb.glob("*.conf")):
        fields: dict[str, str] = {}
        try:
            text = conf.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        for line in text.splitlines():
            for key in ("name", "version", "id"):
                if line.startswith(key + ":"):
                    if key in fields:
                        raise ValueError(f"duplicate {key} field in {conf}")
                    fields[key] = line.split(":", 1)[1].strip()
        if fields.get("name") and fields.get("version") and fields.get("id"):
            registrations.setdefault(fields["name"], []).append(
                (fields["version"], fields["id"], conf.stem))
    return registrations


def _split_spec_unit(unit: str) -> tuple[str, str]:
    name, sep, ver = unit.rpartition("-")
    if not sep or not ver[:1].isdigit():
        return unit, ""
    return name, ver


def _validate_pinned_9141_process_source(
        root: Path | None = None) -> Path:
    """Pinned 9.14.1 ``process`` source root; fail closed when unmatched.

    Requires ``process.cabal`` whose ``version:`` is exactly
    ``1.6.26.1`` and a resolvable source for every ``process`` spec
    module under the root. This -- not a unit-id rename -- is what
    licenses mapping the retained spec spelling ``process-1.6.29.0``
    onto the 9.14.1 registration: the .1 profile builds those pinned
    sources, while the .0 profile keeps its 1.6.29.0 tarball recipe.
    """
    pkg = PINNED_9141_PROCESS_SOURCE if root is None else Path(root)
    cabal = pkg / "process.cabal"
    if not cabal.is_file():
        raise ValueError(
            f"{PROCESS_SPEC_UNIT}: 9.14.1 profile needs pinned process "
            f"{PROCESS_9141_VERSION} source at {pkg} (process.cabal "
            "absent); refusing to map the 1.6.29.0 recipe onto "
            "unchanged sources")
    try:
        text = cabal.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        raise ValueError(
            f"{PROCESS_SPEC_UNIT}: cannot read pinned process source "
            f"{cabal} ({exc}); refusing") from exc
    match = re.search(r"^version:\s*(\S+)", text, re.MULTILINE)
    found = match.group(1) if match else "none"
    if found != PROCESS_9141_VERSION:
        raise ValueError(
            f"{PROCESS_SPEC_UNIT}: pinned process source at {pkg} has "
            f"version {found}, want {PROCESS_9141_VERSION}; refusing")
    missing = [spec[3] for spec in CLOSURE_SPECS
               if spec[1] == PROCESS_SPEC_UNIT
               and _oot_module_source(pkg, PROCESS_SPEC_UNIT,
                                      spec[3]) is None]
    if missing:
        raise ValueError(
            f"{PROCESS_SPEC_UNIT}: pinned process {PROCESS_9141_VERSION} "
            f"source at {pkg} lacks spec modules {missing}; refusing")
    return pkg


def exact_unit_map(libdir,
                   known_units: list[str] | None = None,
                   *, is_9141: bool = False) -> dict[str, str]:
    """Spec unit -> exact registration ``id`` in ``libdir``; fail closed.

    Every known spec unit (from ``CLOSURE_SPECS`` unless given) must
    have exactly one registration whose name matches and whose version
    is the spec version -- or, for GHC-versioned packages
    (``ghc-boot``/``ghc-boot-th``/``ghc-heap``/``ghc-experimental``),
    its 9.14.1 bump -- and whose ``id``/filename stem agree. The
    wired-in ``ghc-internal`` maps to itself bare (its registration
    must still exist exactly once). Any missing, duplicate or
    mismatched registration raises ``ValueError`` naming every
    offender with the registrations found; nothing is guessed or
    forgiven.

    Under ``is_9141`` two checks tighten: ``ghc-internal`` must be
    registered at version ``9.1401.0`` with ``id:`` == filename stem,
    and ``process`` must be registered at ``1.6.26.1`` *and* backed by
    the validated pinned 9.14.1 source (see
    :func:`_validate_pinned_9141_process_source`); the retained spec
    spelling ``process-1.6.29.0`` then maps to that exact id.
    """
    lib = Path(libdir)
    known = (known_units if known_units is not None
             else sorted({spec[1] for spec in CLOSURE_SPECS}))
    registrations = _conf_registrations(lib)
    unit_map: dict[str, str] = {}
    problems: list[str] = []
    if is_9141 and PROCESS_SPEC_UNIT in known:
        try:
            _validate_pinned_9141_process_source()
        except ValueError as exc:
            problems.append(str(exc))
    for unit in known:
        name, ver = _split_spec_unit(unit)
        found = registrations.get(name, [])
        if unit == "ghc-internal":
            if len(found) != 1:
                problems.append(
                    f"{unit}: want exactly one {name} registration in "
                    f"{lib}, found {sorted(f[1] for f in found) or 'none'}")
            elif is_9141:
                _ver, exact_id, stem = found[0]
                if (_ver != "9.1401.0" or stem != exact_id
                        or not (exact_id == "ghc-internal-9.1401.0"
                                or exact_id.startswith(
                                    "ghc-internal-9.1401.0-"))):
                    problems.append(
                        f"{unit}: 9.14.1 profile wants ghc-internal "
                        f"registration version 9.1401.0 with id==stem "
                        f"in {lib}, found version {_ver} id {exact_id} "
                        f"(conf {stem})")
                else:
                    unit_map[unit] = unit
            else:
                unit_map[unit] = unit
            continue
        acceptable = ({PROCESS_9141_VERSION}
                      if is_9141 and unit == PROCESS_SPEC_UNIT else {ver})
        if name in _GHC_VERSIONED_PACKAGES and ver in _GHC_VERSION_BUMP_9141:
            if is_9141:
                acceptable = {_GHC_VERSION_BUMP_9141[ver]}
            else:
                acceptable.add(_GHC_VERSION_BUMP_9141[ver])
        matches = [f for f in found if f[0] in acceptable]
        if len(matches) != 1:
            problems.append(
                f"{unit}: want one {name} registration with version "
                f"{'/'.join(sorted(acceptable))} in {lib}, found "
                f"{sorted(f'{f[0]}:{f[1]}' for f in found) or 'none'}")
            continue
        _ver, exact_id, stem = matches[0]
        if stem != exact_id or not (
                exact_id == f"{name}-{_ver}"
                or exact_id.startswith(f"{name}-{_ver}-")):
            problems.append(
                f"{unit}: registration id {exact_id} (conf {stem}) does "
                f"not match {name}-{_ver} in {lib}")
            continue
        unit_map[unit] = exact_id
    if problems:
        raise ValueError(
            f"exact unit registrations mismatch in {lib}: "
            + "; ".join(problems))
    return unit_map


def unified_producer_fingerprint(exe: Path | None,
                                 libdir: Path | None = None,
                                 hsc2hs_bin: Path | None = None,
                                 hsc_template: Path | None = None) -> str | None:
    """Fresh stamp identity for the ``exe:ghc``-as-producer route.

    Hashes the stage1 exe bytes, the pinned oracle (``PINNED_GHC``)
    path and bytes, the ``--ghc-libdir`` value plus the contents of
    its ``settings`` file and ``package.conf.d/*.conf`` entries, the
    ``--ghc-libdir ... --jstg-out`` argv recipe tag, the resolved
    `hsc2hs` executable and `template-hsc.h` path/bytes (whose
    spelling behaviour is load-bearing for generated `.hs`
    locations), and this builder's own bytes under the fresh
    ``closure-frontend-exe-unified-4`` domain (bumped when hsc2hs
    staging moved to the normative relative ``libraries/...``
    spelling, invalidating absolute-path stamps), so a legacy
    dual-provider stamp (``closure-frontend-exe-1``), a path-only
    unified-2 stamp, a single-provider stamp or a missing stamp can
    never match, and mutated libdir contents at the same path change
    the identity. Returns ``None`` when the exe is absent or the
    libdir is not a directory -- never a fallback digest.
    """
    if exe is None:
        return None
    exe_path = Path(exe)
    if not exe_path.is_file():
        return None
    if libdir is None:
        # Same selection as the producer argv (Note [9.14.1 exact unit
        # IDs]) so a 9.14.1 exe stamps against its matching libdir,
        # never the 9.14.0 pinned one; an unresolvable .1 selection
        # yields no fingerprint (fail closed), never a fallback.
        try:
            lib = resolve_producer_libdir(exe_path)
        except ValueError:
            return None
    else:
        lib = Path(libdir)
    if not lib.is_dir():
        return None
    digest = hashlib.sha256()
    digest.update(b"closure-frontend-exe-unified-4\0")
    digest.update(b"exe\0")
    digest.update(_sha256_file(exe_path).encode("ascii"))
    digest.update(b"\0")
    digest.update(b"pinned-ghc\0")
    digest.update(str(PINNED_GHC).encode("utf-8"))
    digest.update(b"\0")
    digest.update(_sha256_file(PINNED_GHC).encode("ascii")
                  if PINNED_GHC.is_file() else b"absent")
    digest.update(b"\0")
    # These Haskell sources live outside the oracle libdir. Hash the
    # same paths the producer uses, including absence, so changing or
    # losing either input invalidates an otherwise reusable full stamp.
    for root, modules in (
        (_ghc_compiler_global_autogen_dir(), GHC_COMPILER_GENERATED_DEPENDENCIES),
        (_ghc_boot_generated_build_dir(), GHC_BOOT_GENERATED_MODULES),
    ):
        for module in sorted(modules):
            src = root / (module.replace(".", "/") + ".hs")
            digest.update(b"generated-source\0")
            digest.update(os.fsencode(src))
            digest.update(b"\0")
            digest.update(_sha256_file(src).encode("ascii")
                          if src.is_file() else b"absent")
            digest.update(b"\0")
    digest.update(b"ghc-libdir\0")
    digest.update(str(lib).encode("utf-8"))
    digest.update(b"\0")
    digest.update(b"settings\0")
    settings = lib / "settings"
    digest.update(_sha256_file(settings).encode("ascii")
                  if settings.is_file() else b"absent")
    digest.update(b"\0")
    digest.update(b"package-cache\0")
    cache = lib / "package.conf.d" / "package.cache"
    digest.update(_sha256_file(cache).encode("ascii")
                  if cache.is_file() else b"absent")
    digest.update(b"\0")
    digest.update(b"package-conf-d\0")
    pkgdb = lib / "package.conf.d"
    if pkgdb.is_dir():
        for conf in sorted(pkgdb.glob("*.conf")):
            digest.update(conf.name.encode("utf-8"))
            digest.update(b"\0")
            digest.update(_sha256_file(conf).encode("ascii"))
            digest.update(b"\0")
    else:
        digest.update(b"absent\0")
    digest.update(b"producer\0--ghc-libdir\0--jstg-out\0")
    digest.update(b"hsc2hs\0")
    tool = hsc2hs_bin if hsc2hs_bin is not None else _find_hsc2hs()
    if tool is not None and Path(tool).is_file():
        digest.update(str(Path(tool).resolve()).encode("utf-8"))
        digest.update(b"\0")
        digest.update(_sha256_file(Path(tool)).encode("ascii"))
    else:
        digest.update(b"absent")
    digest.update(b"\0hsc2hs-template\0")
    template = hsc_template if hsc_template is not None else _hsc_template()
    if template is not None and Path(template).is_file():
        digest.update(str(Path(template).resolve()).encode("utf-8"))
        digest.update(b"\0")
        digest.update(_sha256_file(Path(template)).encode("ascii"))
    else:
        digest.update(b"absent")
    digest.update(b"\0recipe\0")
    digest.update(_sha256_file(Path(__file__).resolve()).encode("ascii"))
    return digest.hexdigest()


def _resolve_bootstrap_frontend(build_dir: Path) -> Path:
    """Bootstrap ``ghc-jvm-frontend`` for ``build_dir`` (first present wins).

    The fingerprint and the rebuild invocation resolve through this one
    helper so the stamped provider is always the provider that emits.
    Returns the canonical boot-archive path (absent) when no candidate
    exists so callers can fail closed on ``is_file()``. Preserved for
    existing independent unit-test callers; the production exe-ghc
    route never resolves a bootstrap frontend.
    """
    candidates = [
        build_dir / "boot-archive/frontend/bin/ghc-jvm-frontend",
        build_dir / "frontend/bin/ghc-jvm-frontend",
    ]
    for cand in candidates:
        if cand.is_file():
            return cand
    return candidates[0]


def _is_batch_unit(unit_id: str) -> bool:
    """Units compiled as one frontend batch (out-of-tree or in-tree batch).

    Every out-of-tree unit rides the tarball-backed batch recipe, whether
    or not the ambient nix closure also provisions its fixed-output
    `*-src` store path: `pretty-1.1.3.6` has no `OOT_SOURCES` entry (no
    nix `*-src` output exists for it) and used to fall through here, so a
    partially-missing pretty unit rebuilt one module at a time instead of
    as the single self-consistent batch its comment in `CLOSURE_SPECS`
    promises (live `ado001` gap: `HughesPJ.$fEqDoc1 not in the program`).
    """
    return unit_id in OOT_TARBALLS or unit_id in IN_TREE_BATCH_UNITS


def _batch_rebuild_units(
    missing: list[tuple[str, str, str, str]], stale: set[str]
) -> set[str]:
    """Batch units needing a whole-unit rebuild.

    A stale unit rebuilds whole (its documents are only self-consistent
    as one batch), and so does any batch unit with a missing document: a
    partial batch would record same-unit interface hashes against the
    installed `.hi` files, disagreeing with the sibling documents already
    on disk (refused by `Main.agree` at driver startup).
    """
    return set(stale) | {
        spec[1] for spec in missing if _is_batch_unit(spec[1])
    }


# Note [Parser.Errors.Types binding slice]: archive lowering plans a
# spec'd document whole-module (`planProgramWith` resolves imports
# from the free idents of *every* bind), so spec'ing
# GHC.Parser.Errors.Types whole-module (443dbdc31) refused the
# closure archive on `$fEqRdrName_$c==` -- the derived `Eq
# ParseContext` (`Maybe RdrName` field, Types.hs:561) -- although
# nothing in the closure consumes it. Measured over the closures164
# documents: the sole consumer of Errors.Types binds is
# GHC.Parser.String, whose document references exactly three
# Errors.Types binds (`$tcLexErr`, `$w$cshowsPrec`,
# `LexNumEscapeRange` -- its derived StringLexError Show delegates to
# the LexErr showsPrec worker; its Eq compares LexErr constructors
# by tag and references no Errors.Types bind). The reachable slice
# from those seeds (17 producer binds incl. `string` groups) has
# zero foreign ghc-9.14 references. `_slice_reachable_bindings`
# below prunes the producer document to that genuine reachability
# closure -- bind objects verbatim, constructors/tycons/interface
# untouched -- at acceptance time; a malformed document or a
# missing seed fails closed (spec skipped, stamp withheld), never
# a guessed or invented bind.
#
# Note [GCFlags binding slice]
# The base facade converts the internal record to its own GCFlags.
# Keep both readers and all 28 selectors. Capturing either full
# module would retain $wgetTraceFlags, whose readInt32OffAddr#
# has no corresponding symbolic RTS field. An importer of any
# omitted getter must still fail at link time.
_GC_FLAGS_API = frozenset({
    "getGCFlags", "statsFile", "giveStats", "maxStkSize", "initialStkSize",
    "stkChunkSize", "stkChunkBufferSize", "maxHeapSize", "minAllocAreaSize",
    "largeAllocLim", "nurseryChunkSize", "minOldGenSize", "heapSizeSuggestion",
    "heapSizeSuggestionAuto", "oldGenFactor", "returnDecayFactor", "pcFreeHeap",
    "generations", "squeezeUpdFrames", "compact", "compactThreshold", "sweep",
    "ringBell", "idleGCDelayTime", "doIdleGC", "heapBase", "allocLimitGrace",
    "numa", "numaMask"})

SLICED_CLOSURE_SEEDS: dict[str, frozenset[str]] = {
    "GHC.Internal.RTS.Flags": _GC_FLAGS_API,
    "GHC.RTS.Flags": _GC_FLAGS_API,
    "GHC.Parser.Errors.Types": frozenset({
        "$tcLexErr", "$w$cshowsPrec", "LexNumEscapeRange"}),
    # Config defines cProjectName itself. Its Version re-exports
    # already have defining modules in ghc-boot.
    "GHC.Settings.Config": frozenset({"cProjectName"}),
    # Note [Dataflow.Label binding slice]
    # HooplPostorder needs the Eq and Show dictionaries as well as
    # mkHooplLabel and the graph traversal. The map and set facades
    # re-export their operations from the Internal modules below.
    # Keep the defining bindings, including the Patricia tree helpers,
    # without pulling in Outputable and its compiler dependencies.
    "GHC.Cmm.Dataflow.Label": frozenset({
        "mkHooplLabel", "mapFromList", "mapLookup", "setEmpty",
        "setMember", "setInsert", "$fEqLabel", "$fShowLabel",
        # Note [Dataflow analysis slice]: mkFactBase/fixpointAnalysis
        # also reach these Label map operations (pinned Label.hs:
        # mapEmpty/mapInsert/mapInsertWith/mapFindWithDefault/
        # mapFoldlWithKey, and lookupFact = mapLookup). Still no
        # Outputable bind: $fOutputableLabel stays unseeded.
        "mapEmpty", "mapInsert", "mapInsertWith", "mapFindWithDefault",
        "mapFoldlWithKey", "lookupFact"}),
    "GHC.Cmm.Dataflow.Graph": frozenset({
        "revPostorderFrom", "$fNonLocalBlock"}),
    # Note [Dataflow analysis slice]
    # T20725 imports GHC.Cmm.Dataflow and uses mkFactBase and
    # analyzeCmmFwd (pinned Dataflow.hs). Seeding only those two
    # reaches analyzeCmm -> fixpointAnalysis -> sortBlocks/
    # mkDepBlocks/updateFact (Graph.revPostorderFrom, Graph
    # entryLabel/successors via $fNonLocalBlock, the Label map ops
    # above, Data.Array and Data.IntSet from their whole-module
    # specs) and mkFactBase -> getJoined. The rewrite entry points
    # (rewriteCmmBwd/fixpointRewrite/foldRewriteNodesBwdOO) are not
    # reachable from these seeds, so GHC.Types.Unique.DSM is never
    # pulled in; constructors (Changed/NotChanged, OldFact/NewFact,
    # DataflowLattice, Direction) pass through unchanged for the
    # client's own constructor references. GHC.Cmm is compile-time
    # only here (GenCmmGraph/g_entry/g_graph in the pinned source);
    # its selectors lower to constructor cases, not archive binds.
    "GHC.Cmm.Dataflow": frozenset({"analyzeCmmFwd", "mkFactBase"}),
    # Strict map ops the new Label seeds reach (pinned
    # Word64Map/Strict/Internal.hs defines insert/insertWith/
    # findWithDefault itself; insertWith reaches insertWithKey and
    # singleton in the same module). empty/foldlWithKey re-export
    # from Word64Map.Internal below.
    "GHC.Data.Word64Map.Strict.Internal": frozenset({
        "fromList", "insert", "insertWith", "findWithDefault"}),
    # The optimized clients refer directly to the constructor workers
    # for the empty map and set. Keeping the empty wrappers alone leaves
    # their separate value bindings unresolved in local functions.
    "GHC.Data.Word64Map.Internal": frozenset({
        "Nil", "lookup", "empty", "link", "nomatch", "zero", "mask",
        "branchMask", "natFromInt", "intFromNat",
        # Label.mapFoldlWithKey re-exports this defining bind
        # (Note [Dataflow analysis slice]).
        "foldlWithKey"}),
    "GHC.Data.Word64Set.Internal": frozenset({
        "Nil", "empty", "member", "insert"}),
    "GHC.Utils.Containers.Internal.BitUtil": frozenset({
        "highestBitMask", "shiftLL"}),
}


# Note [Binder identity in closure slices]: a printed binder name is not an
# identity. Producer documents define distinct top-level binds under
# one printed name -- ``occNameFS`` as the ``ns=f``/``parent=OccName``
# field and as the ``ns=v`` function (GHC.Types.Name.Occurrence), and
# ``$lp``/``$l$wloop`` at ``ord`` 0/1/2 (GHC.Utils.Binary).
# Slicing by name alone aliased those binds and refused both
# documents. Identity is therefore the full
# ``(unit, module, entity, name, ns, parent, ord)`` tuple; a field
# absent on either side is a wildcard so legacy documents carrying
# only ``(entity, module, name)`` keep resolving exactly as before.
class _Ident(NamedTuple):
    unit: str | None
    module: str | None
    entity: str
    name: str
    ns: str | None
    parent: str | None
    ord: int | None


def _ident_key(ident: object) -> _Ident | None:
    """Full identity tuple of an ident dict, or ``None`` if malformed.

    ``entity``/``name`` must be non-empty strings; ``unit``/``module``/
    ``ns``/``parent``, when present, must be strings and ``ord``, when
    present, a non-bool ``int``. Absent fields stay ``None`` (legacy
    wildcard, see Note [Binder identity in closure slices]).
    """
    if not isinstance(ident, dict):
        return None
    entity = ident.get("entity")
    name = ident.get("name")
    if not isinstance(entity, str) or not entity \
            or not isinstance(name, str) or not name:
        return None
    for field in ("unit", "module", "ns", "parent"):
        value = ident.get(field)
        if value is not None and not isinstance(value, str):
            return None
    ord_value = ident.get("ord")
    if ord_value is not None \
            and (not isinstance(ord_value, int)
                 or isinstance(ord_value, bool)):
        return None
    return _Ident(*(ident.get(field) for field in _Ident._fields))


def _ident_compatible(ref_key: _Ident, node_key: _Ident) -> bool:
    """True iff every field present on both sides agrees."""
    return all(ref is None or node is None or ref == node
               for ref, node in zip(ref_key, node_key))


def _collect_ref_idents(obj: object, out: set) -> None:
    """Collect full identity keys occurring in JSON.

    A dict carrying an ``entity`` key is an ident reference: it
    contributes its ``_ident_key``, or ``None`` when malformed
    (non-string/empty ``entity`` or ``name``, a mistyped optional
    field), so callers that must fail closed can refuse on its
    presence instead of silently ignoring the reference. Dicts
    without ``entity`` are ordinary data, never references.
    """
    if isinstance(obj, dict):
        if "entity" in obj:
            out.add(_ident_key(obj))
        for value in obj.values():
            _collect_ref_idents(value, out)
    elif isinstance(obj, list):
        for value in obj:
            _collect_ref_idents(value, out)


def _binder_key(binder: object) -> _Ident | None:
    """Full identity key of a top-level binder, else ``None``."""
    if not isinstance(binder, dict):
        return None
    return _ident_key(binder.get("id"))


def _slice_reachable_bindings(doc: object,
                              seeds: frozenset[str]) -> dict | None:
    """Prune a producer document to binds reachable from ``seeds``.

    Bind and ``string`` groups are the nodes, keyed by full identity
    (Note [Binder identity in closure slices]); a bind's outgoing edges are
    the same-module ``binding`` idents in its RHS that resolve to
    exactly one node. Kept bind objects are the producer's own,
    verbatim and in document order; ``constructors``/``tycons``/
    ``interface`` pass through unchanged (kept case splits need the
    constructor rows), and ``externals`` is pruned to foreign idents
    the kept binds actually reference. Returns ``None`` (fail
    closed) on a malformed document or ident, a duplicate full
    top-level identity, a seed name the document does not define
    exactly once, or a same-module reference compatible with more
    than one node.
    """
    if not isinstance(doc, dict):
        return None
    mod = doc.get("module")
    if not isinstance(mod, dict):
        return None
    mod_name = mod.get("name")
    mod_unit = mod.get("unit")
    if mod_unit is not None and not isinstance(mod_unit, str):
        return None
    bindings = doc.get("bindings")
    if not isinstance(mod_name, str) or not mod_name \
            or not isinstance(bindings, list):
        return None
    # String groups have a binder and no outgoing edges.
    nodes: dict[_Ident, dict | None] = {}
    by_name: dict[str, list[_Ident]] = {}
    for group in bindings:
        if not isinstance(group, dict):
            return None
        kind = group.get("kind")
        if kind == "bind":
            binds = group.get("binds")
            if not isinstance(binds, list):
                return None
            for bind in binds:
                if not isinstance(bind, dict):
                    return None
                key = _binder_key(bind.get("binder"))
                if key is None or key in nodes:
                    return None
                nodes[key] = bind
                by_name.setdefault(key.name, []).append(key)
        elif kind == "string":
            key = _binder_key(group.get("binder"))
            if key is None or key in nodes:
                return None
            nodes[key] = None
            by_name.setdefault(key.name, []).append(key)
        else:
            return None
    if not seeds:
        return None
    kept: set[_Ident] = set()
    for seed in seeds:
        candidates = by_name.get(seed) if isinstance(seed, str) else None
        if not candidates or len(candidates) != 1:
            return None
        kept.add(candidates[0])
    work = list(kept)
    foreign: dict[tuple[str, str], set[_Ident]] = {}
    while work:
        bind = nodes[work.pop()]
        if bind is None:
            continue
        refs: set = set()
        _collect_ref_idents(bind.get("rhs"), refs)
        if None in refs:
            return None
        for ref_key in refs:
            if ref_key.module is None:
                continue
            if ref_key.module != mod_name or (
                    ref_key.unit is not None and mod_unit is not None
                    and ref_key.unit != mod_unit):
                foreign.setdefault((ref_key.entity, ref_key.name), set()).add(ref_key)
                # A data constructor (namespace d) can import its worker
                # as a value (namespace v). Retain this external too,
                # without treating the two as the same local binder.
                if ref_key.entity == "constructor" and ref_key.ns == "d":
                    worker = ref_key._replace(entity="binding", ns="v")
                    foreign.setdefault((worker.entity, worker.name), set()).add(worker)
            elif ref_key.entity == "binding":
                candidates = [k for k in by_name.get(ref_key.name, ())
                              if _ident_compatible(ref_key, k)]
                if len(candidates) > 1:
                    return None
                if candidates and candidates[0] not in kept:
                    kept.add(candidates[0])
                    work.append(candidates[0])
    new_bindings: list = []
    for group in bindings:
        if group.get("kind") == "bind":
            kept_binds = [b for b in group["binds"]
                          if _binder_key(b.get("binder")) in kept]
            if kept_binds:
                new_group = dict(group)
                new_group["binds"] = kept_binds
                new_bindings.append(new_group)
        elif _binder_key(group.get("binder")) in kept:
            new_bindings.append(group)
    sliced = dict(doc)
    sliced["bindings"] = new_bindings
    externals = doc.get("externals")
    if isinstance(externals, list):
        kept_externals = []
        for row in externals:
            if not isinstance(row, dict):
                return None
            key = _ident_key(row.get("id"))
            if key is None:
                return None
            if any(_ident_compatible(ref_key, key)
                   for ref_key in foreign.get((key.entity, key.name), ())):
                kept_externals.append(row)
        sliced["externals"] = kept_externals
    elif externals is not None:
        return None
    return sliced


def _check_sync_definitions(doc: object) -> None:
    """STM reexports the primitive TVar wrappers from the pinned boot library."""
    owner = "GHC.Internal.Conc.Sync"
    missing = {"newTVar", "readTVar"}
    try:
        for group in doc["bindings"]:
            if group["kind"] != "bind":
                continue
            for bind in group["binds"]:
                ident = bind["binder"]["id"]
                if ident["module"] == owner and ident["entity"] == "binding":
                    missing.discard(ident["name"])
    except (TypeError, KeyError) as exc:
        raise ValueError(f"invalid boot bindings in {owner}") from exc
    if missing:
        raise ValueError(f"missing boot bindings in {owner}: {sorted(missing)}")


def _stale_batch_units(closure_dir: Path) -> set[str]:
    """Batch units whose required-content markers are absent (need rebuild)."""
    stale: set[str] = set()
    for unit_id, markers in OOT_REQUIRED_CONTENT.items():
        for filename, substring in markers:
            try:
                text = (closure_dir / filename).read_text(encoding="utf-8")
            except (OSError, UnicodeError):
                stale.add(unit_id)
                break
            if substring not in text:
                stale.add(unit_id)
                break
    return stale


def _oot_tarball_root(unit_id: str, cache_dir: Path) -> Path | None:
    """Extract (once) and return the tarball source root for `unit_id`.

    Backs an out-of-tree unit from its pinned offline hackage tarball
    when the ambient `OOT_SOURCES` store paths are absent. Returns
    `None` when the unit has no pinned tarball or the tarball directory
    itself is absent; callers skip loudly, never inventing sources.
    Extraction reuses a marker-guarded cache directory, so repeated
    runs are a no-cost no-op like the document check above.
    """
    name = OOT_TARBALLS.get(unit_id, "")
    if not name:
        return None
    archive = HACKAGE_TARBALL_DIR / name
    if not archive.is_file():
        return None
    dest = cache_dir / unit_id
    marker = dest / ".jvm-ghc-tarball-ok"
    if not marker.is_file() or not dest.is_dir():
        shutil.rmtree(dest, ignore_errors=True)
        dest.mkdir(parents=True, exist_ok=True)
        with tarfile.open(archive, "r:gz") as tf:
            if sys.version_info >= (3, 12):
                tf.extractall(dest, filter="data")
            else:
                tf.extractall(dest)
        marker.write_text(name + "\n", encoding="utf-8")
    top = dest / unit_id
    if top.is_dir():
        return top
    if (dest / "Setup.hs").is_file() or (dest / "Setup.lhs").is_file():
        return dest
    return None


def _oot_bases(pkg_root: Path, unit_id: str) -> list[Path]:
    """Candidate source bases for `unit_id` under `pkg_root`, in order.

    The single `OOT_SRC_SUBDIR` (if any) first, then any
    `OOT_EXTRA_SRC_SUBDIRS` platform dirs, then the package root itself
    (file-io keeps most modules at the root, its platform module under
    `posix/`). Units with neither mapping keep the historical
    single-root behaviour exactly.
    """
    subs: list[str] = []
    sub = OOT_SRC_SUBDIR.get(unit_id, "")
    if sub:
        subs.append(sub)
    subs.extend(OOT_EXTRA_SRC_SUBDIRS.get(unit_id, []))
    return [pkg_root / s for s in subs] + [pkg_root]


def _oot_module_source(pkg_root: Path, unit_id: str, mod_name: str) -> Path | None:
    """Source file for `mod_name` under `pkg_root`, `.hs` preferred.

    W268-03: `.hsc` sources are resolved too (unix/directory/process are
    mostly `.hsc`); the frontend's GHC driver preprocesses them via
    hsc2hs when the target is passed as the `.hsc` file. Returns `None`
    when neither spelling exists under the package root (or its `src/`
    subdir, where one applies).
    """
    stem = mod_name.replace(".", "/")
    for base in _oot_bases(pkg_root, unit_id):
        for ext in (".hs", ".hsc"):
            cand = base / (stem + ext)
            if cand.is_file():
                return cand
    return None


def _root_holds_module(root: Path, unit_id: str, mod_name: str) -> bool:
    return _oot_module_source(root, unit_id, mod_name) is not None


def _oot_src_root(
    unit_id: str, src_rel: str, mod_name: str,
    fallback_roots: dict[str, Path] | None = None,
    preferred_root: Path | None = None,
) -> Path | None:
    """Resolve the source root holding `mod_name` for an out-of-tree spec.

    A validated `preferred_root` (the 9.14.1 pinned process source)
    wins when it holds the module; otherwise prefers
    `PINNED_SOURCE/<src_rel>` (future-proof if the pinned tree ever
    vendors the package), then the `OOT_SOURCES` roots, then the
    caller-supplied tarball `fallback_roots` (same layout probing).
    Returns `None` when no root holds the module source.
    """
    if (preferred_root is not None
            and _root_holds_module(preferred_root, unit_id, mod_name)):
        return preferred_root
    pinned = PINNED_SOURCE / src_rel
    if _root_holds_module(pinned, unit_id, mod_name):
        return pinned
    for root in OOT_SOURCES.get(unit_id, []):
        if _root_holds_module(root, unit_id, mod_name):
            return root
    if fallback_roots:
        root = fallback_roots.get(unit_id)
        if root is not None and _root_holds_module(root, unit_id, mod_name):
            return root
    return None


def _oot_module_dir(pkg_root: Path, unit_id: str, mod_name: str) -> Path:
    """Directory holding `mod_name`'s source tree under `pkg_root`.

    Most out-of-tree packages keep modules at the root; containers, binary
    and text nest them under `src/` (checked by `_oot_src_root` first).
    """
    stem = mod_name.replace(".", "/")
    for base in _oot_bases(pkg_root, unit_id)[:-1]:
        if any((base / (stem + ext)).is_file() for ext in (".hs", ".hsc")):
            return base
    return pkg_root


#: Out-of-tree units whose modules are (mostly) `.hsc` and need the
#: generated-config headers hsc2hs/GHC preprocessing requires
#: (`HsUnixConfig.h`, `HsDirectoryConfig.h`, `HsProcessConfig.h`).
#: Their batches get the generated-include dirs from
#: `_oot_generated_includes` and a fail-soft per-module retry (loudly
#: reported) so one unpreprocessable module cannot crash the whole
#: closure build; every other unit keeps the raise-on-failure batch.
#: `time-1.15` joins for its `Clock.POSIX` chain only: `CTimespec.hsc`
#: needs hsc2hs plus the configure-generated `HsTimeConfig.h` (oracle
#: installed `include/`), and `SystemTime.hs` `#include`s that header.
OOT_HSC_UNITS: frozenset[str] = frozenset({
    "base-4.22.0.0",  # System.CPUTime and the platform-specific clock
    "unix-2.8.8.0",
    "directory-1.3.10.0",
    "process-1.6.29.0",
    "time-1.15",
})


# Out-of-tree units whose `.hs` sources `#include <ghcautoconf.h>`
# (angle-bracket CPP, not a package-local header): os-string's
# `System.OsString.Data.ByteString.Short.Internal` does (`WORDS_BIGENDIAN`
# probe), and filepath's `System.OsPath.Posix.Internal` reaches the same
# Short/ByteString stack through `System/FilePath/Internal.hs`. Their
# batches ride the same `_oot_generated_includes` dirs as the `.hsc`
# units above, whose `rts-*/include` glob holds `ghcautoconf.h`; without
# one those `-I` dirs the `-cpp` batch refuses on the missing header.
OOT_CPP_INCLUDE_UNITS: frozenset[str] = frozenset({
    "filepath-1.5.4.0",
    "os-string-2.0.8",
})

def _oot_generated_includes(unit_id: str) -> list[str]:
    """Generated-config include dirs for `unit_id` under the pinned oracle.

    Mirrors the ghc-internal recipe's stage-dir layout: the oracle's
    installed `lib/<triple>/<unit>/include` (e.g. process `runProcess.h`,
    unix `HsUnix.h`) and its stage2 generated build dir
    (`HsUnixConfig.h`, `HsDirectoryConfig.h`, `HsProcessConfig.h`) are
    the only two places those headers exist. Missing dirs are omitted;
    the batch then fails loudly for that unit alone (see dispatch).
    """
    if (unit_id not in OOT_HSC_UNITS and unit_id not in IN_TREE_BATCH_UNITS
            and unit_id not in OOT_CABAL_MACROS_UNITS
            and unit_id not in OOT_CPP_INCLUDE_UNITS):
        return []
    oracle = PINNED_GHC.parent.parent
    out: list[str] = []
    seen: set[str] = set()

    def _add(cand: Path) -> None:
        if cand.is_dir() and str(cand) not in seen:
            seen.add(str(cand)); out.append(str(cand))

    if unit_id == GHC_COMPILER_UNIT:
        # compiler/ghc.cabal.in uses Include-Dirs: . for Unique.h.
        # Keep this search root local to the compiler library.
        _add(PINNED_SOURCE / "compiler")
    for lib in sorted((oracle / "lib").glob("*")):
        for cand in sorted(lib.glob(unit_id + "*")):
            _add(cand / "include")
        # CPUTime.hsc is in base, but since the ghc-internal split
        # HsBaseConfig.h is installed with ghc-internal.
        if unit_id == "base-4.22.0.0":
            for cand in sorted(lib.glob("ghc-internal-*")):
                if (cand / "include" / "HsBaseConfig.h").is_file():
                    _add(cand / "include")
        # HsFFI.h (rts include) is required by HsUnix.h/HsDirectoryConfig.h
        # consumers under hsc2hs; without it preprocessing dies outright.
        for cand in sorted(lib.glob("rts-*")):
            _add(cand / "include")
    for stage in sorted(oracle.glob("stage*/build/host/*")):
        for cand in sorted(stage.glob(unit_id + "*")):
            _add(cand / "build" / "include")
            _add(cand / "build")
            # cabal_macros.h (MIN_VERSION_* for the package's deps).
            _add(cand / "build" / "autogen")
    return out


def _find_hsc2hs() -> Path | None:
    """Locate an `hsc2hs` binary for `.hsc` preprocessing (W268-03).

    The frontend rejects `.hsc` targets directly ("not a module name
    or a source file", measured), so the builder preprocesses each
    `.hsc` to a generated `.hs`. Preference: `$HSC2HS_BIN`, the pinned
    oracle's libdir bin, PATH, then a stock ghc-9.14 store closure.
    """
    def _resolved(cand: Path) -> Path | None:
        # Validate a resolved executable: a regular, executable file
        # made absolute now (against the builder cwd), never a
        # relative spelling that breaks under the isolated hsc cwd.
        try:
            if cand.is_file() and os.access(cand, os.X_OK):
                return cand.resolve()
        except OSError:
            pass
        return None

    override = os.environ.get("HSC2HS_BIN", "")
    if override:
        found = _resolved(Path(override))
        if found is not None:
            return found
    oracle = PINNED_GHC.parent.parent
    for cand in sorted(oracle.glob("lib/*/bin/hsc2hs")) + sorted(
            oracle.glob("lib/ghc-*/bin/hsc2hs")):
        found = _resolved(cand)
        if found is not None:
            return found
    on_path = shutil.which("hsc2hs")
    if on_path:
        found = _resolved(Path(on_path))
        if found is not None:
            return found
    try:
        for cand in sorted(Path("/nix/store").glob("*-ghc-9.14.1/bin/hsc2hs")):
            found = _resolved(cand)
            if found is not None:
                return found
    except OSError:
        pass
    return None


def _hsc_template() -> Path | None:
    cand = PINNED_GHC.parent.parent / "lib" / "template-hsc.h"
    return cand if cand.is_file() else None


def _invoke_hsc2hs(hargv: list[str], gen: Path, cwd: str) -> None:
    """A failed preprocessing attempt must leave no usable Haskell target."""
    try:
        gen.unlink(missing_ok=True)
        subprocess.run(hargv, check=True, capture_output=True,
                       text=True, timeout=300, cwd=cwd)
        if gen.is_symlink() or not gen.is_file() or not gen.stat().st_size:
            raise ValueError(f"hsc2hs emitted no regular output at {gen}")
    except (subprocess.SubprocessError, OSError, ValueError) as exc:
        try:
            gen.unlink(missing_ok=True)
        except OSError as cleanup:
            raise ValueError(f"cannot discard hsc2hs output {gen}: {cleanup}") from exc
        # TimeoutExpired may carry bytes even with text=True.
        detail = (getattr(exc, "stderr", None) or "")[-400:]
        if isinstance(detail, bytes):
            detail = detail.decode("utf-8", errors="replace")
        raise ValueError(f"hsc2hs failed for {gen}: {exc} {detail}".rstrip()) from exc


def _preprocess_hsc_modules(
    gen_specs: list[tuple[str, str, Path, str]], *,
    unit_id: str, gen_root: Path, hsc2hs: Path | None,
    template: Path | None, inc_dirs: list[str],
    required_mods: set[str],
) -> None:
    """Preprocess every `.hsc` in `gen_specs` into fresh `gen_root`.

    Note [hsc retry salvage]: a full-unit batch requires every module
    (`required_mods` is the whole batch), so the first generation
    failure fails the batch closed and the caller retries per module.
    A per-module retry passes the full unit as `gen_specs` (so same-unit
    imports resolve via the generated `-i` root) but requires only its
    target module: a different, optional sibling whose generation
    fails is discarded and skipped loudly, letting the retry generate
    and compile its independent target instead of being poisoned by
    the sibling (regression: the fail-fast batch path aborted every
    retry at the first bad sibling before the frontend ever ran).
    A target failure always raises. Failed output is discarded in
    both cases, so no stale or partial generated `.hs` can be picked
    up through the fresh per-attempt `gen_root`.
    """
    for _out_name, _unit, pkg_root, mod_name in gen_specs:
        src = _oot_module_source(pkg_root, unit_id, mod_name)
        if src is None or src.suffix != ".hsc":
            continue
        gen = gen_root / (mod_name.replace(".", "/") + ".hs")
        try:
            hsc_cwd, hsc_rel = _prepare_hsc_relative_source(
                src, pkg_root, unit_id, mod_name, gen_root / "hsc-cwd")
            macros = _unit_cabal_macros(unit_id)
            paths = [hsc2hs, gen, template, macros, *inc_dirs]
            if hsc2hs is None or any(path is not None and not Path(path).is_absolute()
                                     for path in paths):
                raise ValueError(f"missing hsc2hs or relative tool/header/output for {src}")
            try:
                gen.parent.mkdir(parents=True, exist_ok=True)
            except OSError as exc:
                raise ValueError(f"cannot prepare hsc2hs target {gen}: {exc}") from exc
            hargv = [str(hsc2hs)]
            if template is not None:
                hargv.append("--template=%s" % template)
            if macros is not None:
                hargv.append(f"--include={macros}")
            hargv += [f"-I{inc}" for inc in inc_dirs]
            hargv += [str(hsc_rel), "-o", str(gen)]
            _invoke_hsc2hs(hargv, gen, cwd=str(hsc_cwd))
        except (ValueError, OSError) as exc:
            # Discard any partial/stale output first (a sibling's
            # leftover could otherwise be picked up via `-i{gen_root}`);
            # failing to discard fails closed either way.
            try:
                gen.unlink(missing_ok=True)
            except OSError as cleanup:
                raise ValueError(
                    f"cannot discard hsc2hs output {gen}: {cleanup}") from exc
            if mod_name in required_mods:
                if isinstance(exc, ValueError):
                    raise
                raise ValueError(f"hsc2hs failed for {gen}: {exc}") from exc
            print("build_testsuite_closure: hsc2hs refused %s (%s): %s; "
                  "skipping optional sibling for %s"
                  % (src, unit_id, exc, ", ".join(sorted(required_mods))),
                  file=sys.stderr)


def _prepare_hsc_relative_source(
    src: Path, pkg_root: Path, unit_id: str, mod_name: str, cwd_root: Path,
) -> tuple[Path, Path]:
    """Give hsc2hs the source spelling used by GHC in HasCallStack.

    Note [Source locations in preprocessed library modules]
    hsc2hs records its input path in LINE pragmas. The package can live
    under a checkout, store path or extracted tarball. Use the registered
    library root plus the actual package source subdirectory, e.g.
    libraries/time/lib. Keep that spelling independent of the cache path.
    Only stage the input. Headers still come from the original package.
    """
    roots = {Path(root) for _, unit, root, mod in CLOSURE_SPECS
             if (unit, mod) == (unit_id, mod_name)}
    if len(roots) != 1:
        raise ValueError(f"expected one source root for {unit_id}:{mod_name}")
    root = roots.pop()
    if root.parts[:1] != ("libraries",) or ".." in root.parts:
        raise ValueError(f"invalid library source root {root}")
    try:
        if src.is_symlink() or not src.is_file():
            raise ValueError(f"expected a regular .hsc input at {src}")
        pkg = pkg_root.resolve(strict=True)
        rel = src.resolve(strict=True).relative_to(pkg)
        stem = Path(mod_name.replace(".", "/") + ".hsc")
        if rel not in {(base / stem).relative_to(pkg)
                       for base in _oot_bases(pkg, unit_id)}:
            raise ValueError(f"{src} does not match {unit_id}:{mod_name}")
        spelling = root / rel
        dest = cwd_root / spelling
        # The builder owns the fresh temporary directory. Never follow
        # links inside it or replace a different input on a retry.
        parent = cwd_root
        for part in (".", *spelling.parts[:-1]):
            parent /= part
            if parent.is_symlink():
                raise ValueError(f"symlink in hsc2hs staging path {parent}")
            parent.mkdir(exist_ok=True)
        if dest.is_symlink() or (dest.exists() and not dest.is_file()):
            raise ValueError(f"invalid hsc2hs input destination {dest}")
        digest = _sha256_file(src)
        if not dest.exists():
            with src.open("rb") as source, dest.open("xb") as target:
                shutil.copyfileobj(source, target)
        if _sha256_file(dest) != digest:
            raise ValueError(f"conflicting hsc2hs inputs at {spelling}")
        return cwd_root, spelling
    except OSError as exc:
        raise ValueError(f"cannot stage {src} for hsc2hs: {exc}") from exc


def _unit_cabal_macros(unit_id: str) -> Path | None:
    """Per-package `cabal_macros.h` under the oracle stage autogen dirs.

    Cabal builds force-include it (`-optP-include`), which is what
    defines `MIN_VERSION_<dep>` for the `#if` lines in unix/directory/
    process `.hsc` sources; without the forced include hsc2hs dies on
    those lines (measured). Returns the first existing candidate.
    """
    for inc in _oot_generated_includes(unit_id):
        cand = Path(inc) / "cabal_macros.h"
        if cand.is_file():
            return cand
    return None


def _oot_include_dirs(pkg_root: Path, unit_id: str, mod_name: str) -> list[str]:
    """Candidate `-I` roots: package `include/` plus module-tree `include/`."""
    out: list[str] = []
    for cand in (pkg_root / "include",
                 _oot_module_dir(pkg_root, unit_id, mod_name) / "include"):
        if cand.is_dir() and str(cand) not in out:
            out.append(str(cand))
    return out


def _ghc_internal_recipe() -> dict[str, str] | None:
    """Locate the fd1 oracle dirs for building `ghc-internal` sources.

    Mirrors the retained `RUN-closure-fd1.sh` recipe in
    `scripts/jarhello_case_export.py`: generated-first `-i` dirs, pinned
    language/warning flags, `BIGNUM_NATIVE`, pinned `-I` headers and forced
    `cabal_macros.h`. Returns `None` when the pinned oracle is absent, in
    which case callers fall back to the plain invocation.
    """
    oracle = PINNED_GHC.parent.parent
    gen_build = (
        oracle / "stage2" / "build" / "host" / "aarch64-apple-darwin"
        / "ghc-internal-9.1400.0" / "build"
    )
    src_dir = PINNED_SOURCE / "libraries" / "ghc-internal" / "src"
    gen_include = gen_build / "include"
    cabal_macros = gen_build / "autogen" / "cabal_macros.h"
    src_include = src_dir.parent / "include"
    rts_include = oracle / "lib" / "aarch64-apple-darwin" / "rts-1.0.3" / "include"
    ghc_libdir = oracle / "lib"
    if not (
        gen_build.is_dir()
        and (gen_build / "GHC" / "Internal" / "Prim.hs").is_file()
        and gen_include.is_dir()
        and cabal_macros.is_file()
        and src_include.is_dir()
        and rts_include.is_dir()
        and ghc_libdir.is_dir()
    ):
        return None
    return {
        "gen_build": os.path.abspath(gen_build),
        "src_dir": os.path.abspath(src_dir),
        "gen_include": os.path.abspath(gen_include),
        "cabal_macros": os.path.abspath(cabal_macros),
        "src_include": os.path.abspath(src_include),
        "rts_include": os.path.abspath(rts_include),
        "ghc_libdir": os.path.abspath(ghc_libdir),
    }

GHC_HEAP_UNIT = "ghc-heap-9.14"

# The compiler subset contains pinned compiler sources and one generated
# source from the oracle. Other same-unit imports may be needed while
# compiling them, but must not enter the archive. Config is needed both
# by Panic.Plain at compile time and by clients which use cProjectName.
# The latter gets a binding slice, never the entire configuration module.
GHC_COMPILER_UNIT = "ghc-9.14"
GHC_COMPILER_CLOSURE_MODULES: frozenset[str] = frozenset({
    "GHC.SysTools.Ar",
    "GHC.Data.FastMutInt",
    "GHC.Data.FastString",
    "GHC.Data.StringBuffer",
    "GHC.Utils.Misc",
    "GHC.Utils.Panic.Plain",
    "GHC.Utils.BufHandle",
    "GHC.Utils.Ppr",
    "GHC.Data.Strict",
    "GHC.Types.SrcLoc",
    "GHC.Parser.CharClass",
    "GHC.Parser.Errors.Types",
    "GHC.Parser.String",
    "GHC.Settings.Config",
    # Dataflow slice for HooplPostorder (see SLICED_CLOSURE_SEEDS):
    # Label/Graph/Block plus their defining Word64Map/Word64Set
    # Internal modules and BitUtil. Block is emitted whole-module
    # (Prelude-only); the other six are sliced at acceptance.
    "GHC.Cmm.Dataflow.Label",
    "GHC.Cmm.Dataflow.Graph",
    "GHC.Cmm.Dataflow.Block",
    # T20725 analysis slice (Note [Dataflow analysis slice]):
    # emitted from the pinned compiler tree and pruned to the
    # mkFactBase/analyzeCmmFwd reachable binds at acceptance.
    "GHC.Cmm.Dataflow",
    "GHC.Data.Word64Map.Internal",
    "GHC.Data.Word64Map.Strict.Internal",
    "GHC.Data.Word64Set.Internal",
    "GHC.Utils.Containers.Internal.BitUtil",
})

# Generated sources required by the compiler subset:
# modules with no pinned-tree `.hs` that the subset's transitive
# same-unit imports actually reach (measured from the pinned sources:
# Panic.Plain -> GHC.Settings.Config; no other global-autogen module
# is reached). Admission is by name here and by source-root flag in
# `_compiler_autogen_flags`; listing a module here never specs it.
GHC_COMPILER_GENERATED_DEPENDENCIES: frozenset[str] = frozenset({
    "GHC.Settings.Config",
})


def _ghc_compiler_global_autogen_dir(
    oracle_root: Path | None = None,
) -> Path:
    """Oracle Hadrian `global-autogen` dir holding Settings.Config.hs."""
    root = PINNED_GHC.parent.parent if oracle_root is None else Path(oracle_root)
    return (root / "stage2/build/host/aarch64-apple-darwin"
            / "ghc-9.14/build/global-autogen")


def _ghc_compiler_missing_generated(
    modules, oracle_root: Path | None = None,
) -> list[str]:
    """Admitted generated dependencies whose derived `.hs` is absent."""
    gen = _ghc_compiler_global_autogen_dir(oracle_root)
    return sorted(
        m for m in modules if m in GHC_COMPILER_GENERATED_DEPENDENCIES
        and not (gen / (m.replace(".", "/") + ".hs")).is_file())


def _compiler_autogen_flags(
    unit_id: str, oracle_root: Path | None = None,
) -> list[str]:
    """`-i` flag for the compiler unit's generated source root.

    Only `ghc-9.14` gets the flag, and only when every admitted
    generated dependency is present under the oracle's global-autogen
    dir; a missing generated source raises ``ValueError`` (a producer
    refusal for the batch caller) so no partial spec set is stamped.
    Every other unit returns no flags.
    """
    if unit_id != GHC_COMPILER_UNIT:
        return []
    missing = _ghc_compiler_missing_generated(
        GHC_COMPILER_GENERATED_DEPENDENCIES, oracle_root)
    if missing:
        raise ValueError(
            "build_testsuite_closure: %s needs generated source for %s "
            "under %s (Hadrian-generated, no pinned-tree `.hs`); "
            "refusing to compile the subset without it"
            % (unit_id, ", ".join(missing),
               _ghc_compiler_global_autogen_dir(oracle_root)))
    return [f"-i{_ghc_compiler_global_autogen_dir(oracle_root)}"]


# ghc-boot-9.14 providers for GHC.Settings.Config's re-exported
# GHC.Version: the pinned-tree `libraries/ghc-boot/GHC/Version.hs`
# defines cProjectVersion etc. over `PackageInfo_ghc_boot.version`.
# PackageInfo_ghc_boot is the hidden Cabal-autogen module of the
# pinned ghc-boot-9.14.conf (no pinned-tree `.hs`); its derived
# `.hs` is read verbatim from the pinned oracle's autogen dir,
# never synthesized, exactly like Settings.Config above.
GHC_BOOT_UNIT = "ghc-boot-9.14"
GHC_BOOT_GENERATED_MODULES: frozenset[str] = frozenset({
    "PackageInfo_ghc_boot",
})


def _ghc_boot_generated_build_dir(
    oracle_root: Path | None = None,
) -> Path:
    """Derived oracle autogen dir holding PackageInfo_ghc_boot.hs."""
    root = PINNED_GHC.parent.parent if oracle_root is None else Path(oracle_root)
    return (root / "stage2/build/host/aarch64-apple-darwin"
            / "ghc-boot-9.14/build/autogen")


def _ghc_boot_missing_generated(
    modules, oracle_root: Path | None = None,
) -> list[str]:
    """Generated ghc-boot modules whose derived `.hs` is absent."""
    gen = _ghc_boot_generated_build_dir(oracle_root)
    return sorted(
        m for m in modules if m in GHC_BOOT_GENERATED_MODULES
        and not (gen / (m.replace(".", "/") + ".hs")).is_file())


def _batch_autogen_flags(unit_id: str, modules: set[str]) -> list[str]:
    """Use generated roots only for targets whose import closure needs them.

    In the pinned compiler subset only Ar, FastMutInt and Strict are
    independent of Panic.Plain and its Config import (Strict imports
    only base modules in the pinned source). SrcLoc reaches Config
    transitively (Misc/Panic -> Panic.Plain), so it -- like every other
    admitted target beyond the independent three -- requires Config.
    Per-module retries can still produce the independent targets if
    generation is incomplete.
    """
    if (unit_id == GHC_COMPILER_UNIT
            and modules - {"GHC.SysTools.Ar", "GHC.Data.FastMutInt",
                           "GHC.Data.Strict"}):
        return _compiler_autogen_flags(unit_id)
    if (unit_id == GHC_BOOT_UNIT
            and ("GHC.Version" in modules or modules & GHC_BOOT_GENERATED_MODULES)):
        return _ghc_boot_autogen_flags(unit_id)
    return []


def _ghc_boot_autogen_flags(
    unit_id: str, oracle_root: Path | None = None,
) -> list[str]:
    """`-i` flag for the ghc-boot unit's generated source root.

    Only `ghc-boot-9.14` gets the flag, and only when the admitted
    generated PackageInfo source is present; a missing generated
    source raises ``ValueError`` (a producer refusal for the batch
    caller) so no partial spec set is stamped. Every other unit
    returns no flags.
    """
    if unit_id != GHC_BOOT_UNIT:
        return []
    missing = _ghc_boot_missing_generated(
        GHC_BOOT_GENERATED_MODULES, oracle_root)
    if missing:
        raise ValueError(
            "build_testsuite_closure: %s needs generated source for %s "
            "under %s (Cabal-autogen, no pinned-tree `.hs`); "
            "refusing to compile GHC.Version without it"
            % (unit_id, ", ".join(missing),
               _ghc_boot_generated_build_dir(oracle_root)))
    return [f"-i{_ghc_boot_generated_build_dir(oracle_root)}"]


TH_UNIT = "template-haskell-2.24.0.0"

# template-haskell's cabal `other-modules` are the vendored filepath
# copy (hs-source-dirs: ./vendored-filepath .): TH.Syntax imports
# System.FilePath same-unit, so the vendored tree rides the TH in-tree
# batch like ghc-heap's generated modules ride theirs (wave30).
TH_VENDORED_MODULES: frozenset[str] = frozenset({
    "System.FilePath",
    "System.FilePath.Posix",
    "System.FilePath.Windows",
})


def _th_pkg_root(src_root) -> Path:
    """Package root for a TH batch root (vendored dir maps to parent)."""
    root = Path(src_root)
    return root.parent if root.name == "vendored-filepath" else root

# ghc-heap-9.14 exposed modules (pinned `ghc-heap.cabal.in`, cabal order).
# The five GENERATED_MODULES are `.hsc` in the pinned source tree; their
# hsc2hs output `.hs` files exist only under the pinned oracle's derived
# stage2 build dir (see `_ghc_heap_generated_build_dir`). `FFIClosures`
# is a plain `.hs` in the pinned tree (the sixth module cold48 omitted).
GHC_HEAP_MODULES: tuple[str, ...] = (
    "GHC.Exts.Heap",
    "GHC.Exts.Heap.Closures",
    "GHC.Exts.Heap.ClosureTypes",
    "GHC.Exts.Heap.Constants",
    "GHC.Exts.Heap.InfoTable",
    "GHC.Exts.Heap.InfoTable.Types",
    "GHC.Exts.Heap.InfoTableProf",
    "GHC.Exts.Heap.Utils",
    "GHC.Exts.Heap.FFIClosures",
    "GHC.Exts.Heap.FFIClosures_ProfilingDisabled",
    "GHC.Exts.Heap.FFIClosures_ProfilingEnabled",
    "GHC.Exts.Heap.ProfInfo.Types",
    "GHC.Exts.Heap.ProfInfo.PeekProfInfo",
    "GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingDisabled",
    "GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingEnabled",
    "GHC.Exts.Stack.Constants",
    "GHC.Exts.Stack",
    "GHC.Exts.Stack.Decode",
)
GHC_HEAP_GENERATED_MODULES: frozenset[str] = frozenset({
    "GHC.Exts.Heap.Utils",
    "GHC.Exts.Heap.FFIClosures_ProfilingDisabled",
    "GHC.Exts.Heap.FFIClosures_ProfilingEnabled",
    "GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingDisabled",
    "GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingEnabled",
})


def _ghc_heap_generated_build_dir(oracle_root: Path | None = None) -> Path:
    """Derived oracle build dir holding the five hsc2hs-generated `.hs`."""
    root = PINNED_GHC.parent.parent if oracle_root is None else Path(oracle_root)
    return (root / "stage2/build/host/aarch64-apple-darwin"
            / "ghc-heap-9.14/build")


def _ghc_heap_missing_generated(
    modules, oracle_root: Path | None = None,
) -> list[str]:
    """Generated-family modules whose derived `.hs` is absent (fail closed)."""
    gen = _ghc_heap_generated_build_dir(oracle_root)
    return sorted(
        m for m in modules if m in GHC_HEAP_GENERATED_MODULES
        and not (gen / (m.replace(".", "/") + ".hs")).is_file())


def _in_tree_module_source(
    unit_id: str, src_root: Path, mod_name: str,
    oracle_root: Path | None = None,
) -> Path | None:
    """Frontend source for an in-tree batch module.

    ghc-heap's five generated modules resolve to the pinned oracle's
    derived `.hs` (never the pinned-tree `.hsc`, which the frontend
    cannot read); a missing generated source returns ``None`` so the
    caller fails closed instead of stamping a partial batch. The
    same routing admits ghc-boot's Cabal-autogen
    PackageInfo_ghc_boot (GHC.Version's `version` dep) and the
    compiler unit's Hadrian-generated GHC.Settings.Config (its one
    sliced spec; the oracle global-autogen `.hs` is read verbatim,
    never synthesized). All other modules (incl. heap's plain `.hs`
    set) resolve under `src_root`.
    """
    if unit_id == GHC_COMPILER_UNIT \
            and mod_name in GHC_COMPILER_GENERATED_DEPENDENCIES:
        cand = (_ghc_compiler_global_autogen_dir(oracle_root)
                / (mod_name.replace(".", "/") + ".hs"))
        return cand if cand.is_file() else None
    if unit_id == GHC_HEAP_UNIT and mod_name in GHC_HEAP_GENERATED_MODULES:
        cand = (_ghc_heap_generated_build_dir(oracle_root)
                / (mod_name.replace(".", "/") + ".hs"))
        return cand if cand.is_file() else None
    if unit_id == GHC_BOOT_UNIT and mod_name in GHC_BOOT_GENERATED_MODULES:
        cand = (_ghc_boot_generated_build_dir(oracle_root)
                / (mod_name.replace(".", "/") + ".hs"))
        return cand if cand.is_file() else None
    if unit_id == TH_UNIT and mod_name in TH_VENDORED_MODULES:
        # Vendored filepath other-modules live under `vendored-filepath/`
        # in the pinned tree, not at the package root (wave30).
        return (_th_pkg_root(src_root) / "vendored-filepath"
                / (mod_name.replace(".", "/") + ".hs"))
    return Path(src_root) / (mod_name.replace(".", "/") + ".hs")


def _heap_cpp_flags(unit_id: str) -> list[str]:
    """Use the compiler version tests generated by Cabal for GHC.Exts.Stack."""
    if unit_id != GHC_HEAP_UNIT:
        return []
    macros = _unit_cabal_macros(unit_id)
    if macros is None:
        raise RuntimeError(f"{unit_id} needs the pinned autogen/cabal_macros.h")
    return ["-optP-include", f"-optP{macros}"]


def _plain_flags(unit_id: str) -> list[str]:
    """Per-unit default flags from the pinned `.cabal` files.

    The compiler sources rely on compiler/ghc.cabal.in's language
    edition and implicit extensions (Default-Language: GHC2021 plus
    NoImplicitPrelude/MonoLocalBinds default-extensions). Keep those
    settings local to that unit; every other package defaults to
    Haskell2010, with base and ghc-heap additionally getting
    NoImplicitPrelude (their cabal `default-extensions`).
    """
    if unit_id == GHC_COMPILER_UNIT:
        return ["-XGHC2021", "-XNoImplicitPrelude", "-XMonoLocalBinds"]
    flags = ["-XHaskell2010"]
    if unit_id in ("base-4.22.0.0", GHC_HEAP_UNIT):
        flags.append("-XNoImplicitPrelude")
    return flags


# (filename, unit_id, src_root_rel, module_name)
CLOSURE_SPECS: list[tuple[str, str, str, str]] = [
    # ghc-internal
    ("GHC.Internal.Conc.Bound.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Conc.Bound"),
    ("GHC.Internal.Control.Arrow.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Arrow"),
    ("GHC.Internal.Control.Category.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Category"),
    ("GHC.Internal.Control.Monad.ST.Lazy.Imp.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.ST.Lazy.Imp"),
    ("GHC.Internal.Control.Monad.ST.Lazy.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.ST.Lazy"),
    ("GHC.Internal.Control.Monad.Zip.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.Zip"),
    ("GHC.Internal.Data.List.NonEmpty.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.List.NonEmpty"),
    # GHC.Internal.Data.STRef defines modifySTRef/modifySTRef'
    # (tc213 via Data.STRef): the low-level GHC.Internal.STRef
    # defines only new/read/writeSTRef and the Strict row below is
    # a pure re-export, so neither document carries the binder the
    # compiled reference names. Defining row first (Strict imports
    # it same-unit); rides the generated-first internal recipe.
    ("GHC.Internal.Data.STRef.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.STRef"),
    ("GHC.Internal.Data.STRef.Strict.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.STRef.Strict"),
    ("GHC.Internal.Data.Unique.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Data.Unique"),
    ("GHC.Internal.Desugar.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Desugar"),
    ("GHC.Internal.Foreign.Concurrent.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Foreign.Concurrent"),
    # GHC.Boot.TH.Ppr calls isVarSymChar and okSymChar in this defining module.
    ("GHC.Internal.Lexeme.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Lexeme"),
    ("GHC.Internal.OverloadedLabels.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.OverloadedLabels"),
    ("GHC.Internal.Records.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Records"),
    ("GHC.Internal.StaticPtr.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.StaticPtr"),
    # GHC.Internal.Types defines GHC's wired-in shared KindReps
    # (krep$*, krep$*Arr*, krep$Constraint, krep$*->*->*) and the boot
    # TyCon representations ($tcInt, $tcDouble, ...). GHC generates the
    # shared bindings while compiling exactly this module
    # (GHC.Tc.Instance.Typeable builtInKindReps/mkExportedKindReps), so
    # every module whose STG mentions a TyCon or KindRep -- any
    # Typeable-generating module, including all `type data` modules --
    # references values defined here. Without this document Admission
    # refuses those references as "not in the program" and the compiler
    # silently drops the $tc/$krep statics.
    ("GHC.Internal.Types.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Types"),
    # GHC.Internal.CString defines the desugarer-emitted string-literal
    # workers (unpackCString#, unpackAppendCString#,
    # unpackFoldrCString#, and the Utf8/NBytes siblings). GHC.HsToCore
    # desugars every Haskell string literal "foo" into Core
    # GHC.Internal.CString.unpackCString# "foo"# (see Note [String
    # literals in GHC] in libraries/ghc-internal/src/GHC/Internal/
    # CString.hs), so every module mentioning a string literal -- putStrLn
    # "Yes", error "foo", literal format strings -- references values
    # defined here. Without this document Admission refuses those
    # references as "not in the program" and the compiler silently drops
    # the literal-unpacking statics.
    ("GHC.Internal.CString.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.CString"),
    # GHC.Internal.System.Mem defines the GC entry points (performGC,
    # performMajorGC, performBlockingMajorGC, performMinorGC): the
    # `System.Mem` re-export resolves to these defining bindings, so
    # every test program importing System.Mem (codeGen/should_run/T21141
    # calls performGC) references values defined here. At -O0 the
    # `performGC = performMajorGC` wrapper is not inlined, so the
    # reference names this module exactly. Without this document
    # Admission refuses the reachable Main binding as "value
    # GHC.Internal.System.Mem.performGC from unit ghc-internal is not
    # in the program". Compiles on the internal (generated-first,
    # -DBIGNUM_NATIVE) recipe path like the other ghc-internal specs.
    ("GHC.Internal.System.Mem.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.System.Mem"),
    # StableName chain (stable43), dependency order: the defining
    # module `GHC.Internal.StableName` (data StableName;
    # makeStableName/hashStableName/eqStableName over makeStableName#,
    # stableNameToInt#, eqStableName# from GHC.Internal.Base) had no
    # spec at all, so every `System.Mem.StableName`/`GHC.StableName`
    # importer refused at link as "not in the program" (the defining
    # module is boot-excluded: the 207-document boot archive carries
    # GHC.Internal.Stable/StablePtr but no StableName document).
    # Compiled references resolve to the defining module, exactly like
    # System.Mem above; the three re-export facades are kept beside
    # it as the imported modules themselves: GHC.Internal.System.Mem.
    # StableName -> GHC.Internal.StableName, GHC.StableName ->
    # GHC.Internal.StableName, System.Mem.StableName ->
    # GHC.Internal.System.Mem.StableName (pinned sources, in that
    # order). ghc-internal rows ride the generated-first internal
    # recipe; base facades ride the plain base recipe.
    ("GHC.Internal.StableName.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.StableName"),
    ("GHC.Internal.System.Mem.StableName.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.System.Mem.StableName"),
    ("GHC.StableName.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.StableName"),
    ("System.Mem.StableName.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Mem.StableName"),
    # wave30 base leaves (baseline unknown-import refusals): the defining
    # internal modules and their base facades. GHC.Internal.InfoProv.hs
    # is plain; its Types dependency is boot-covered and resolves via
    # the internal recipe's generated-first -i. The .hsc-origin
    # internal module System.Environment.Blank resolves to its
    # hsc2hs-generated .hs under the oracle build dir on the
    # generated-first internal recipe, exactly like the generated-only
    # PrimopWrappers row; no pinned .hsc is ever fed to the frontend
    # and no facade is spec'd without its defining module.
    # GHC.RTS.Flags (T12870g/h, stack004): the defining
    # GHC.Internal.RTS.Flags module is an .hsc source whose
    # getGCFlags peeks the C GC_FLAGS struct; those peeks are backed
    # by the symbolic GCFlags lane in production lowering, so the pair is spec'd like InfoProv/Blank above:
    # the defining module rides the generated-first internal recipe
    # and the facade rides the plain base recipe. Only getGCFlags
    # is backed; the other RTSFlags getters stay refused bindings.
    # GHC.Stats stays excluded (closure53delta): JVM production
    # lowering refuses its defining module, so it is left on the
    # previous scratch branch, unsupported, no credit.
    # See Note [w303 deferred closure identities] and
    # deferred_closure_offenders below.
    ("GHC.Internal.RTS.Flags.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.RTS.Flags"),
    ("GHC.RTS.Flags.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.RTS.Flags"),
    ("GHC.Internal.InfoProv.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.InfoProv"),
    ("GHC.Internal.System.Environment.Blank.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.System.Environment.Blank"),
    ("GHC.InfoProv.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.InfoProv"),
    ("System.Environment.Blank.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Environment.Blank"),
    # ghc-platform-0.1.0.0 (wave30): ArchOS is Prelude-only pure .hs in
    # the pinned tree; no other ghc-platform module is refused.
    ("ghc-platform-0.1.0.0_GHC.Platform.ArchOS.jstg.json", "ghc-platform-0.1.0.0", "libraries/ghc-platform/src", "GHC.Platform.ArchOS"),
    # System.File.Platform references the clock selected by the pinned
    # base build. Supply its matching .hsc implementation and shared utils.
    ("base-4.22.0.0_System.CPUTime.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.CPUTime"),
    ("base-4.22.0.0_System.CPUTime.Utils.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.CPUTime.Utils"),
    ("base-4.22.0.0_System.CPUTime.Posix.RUsage.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.CPUTime.Posix.RUsage"),
    ("base-4.22.0.0_System.CPUTime.Posix.ClockGetTime.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.CPUTime.Posix.ClockGetTime"),
    # base-4.22.0.0 (prefixed filenames)
    ("base-4.22.0.0_Control.Applicative.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Applicative"),
    ("base-4.22.0.0_Data.Array.Byte.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Array.Byte"),
    ("base-4.22.0.0_Data.Bifoldable.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bifoldable"),
    ("base-4.22.0.0_Data.Bifunctor.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bifunctor"),
    ("base-4.22.0.0_Data.Bitraversable.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bitraversable"),
    ("base-4.22.0.0_Data.Char.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Char"),
    ("base-4.22.0.0_Data.List.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.List"),
    ("base-4.22.0.0_Data.Ratio.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Ratio"),
    ("base-4.22.0.0_Data.Semigroup.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Semigroup"),
    ("base-4.22.0.0_System.IO.Unsafe.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.IO.Unsafe"),
    ("base-4.22.0.0_System.Mem.Weak.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Mem.Weak"),
    # base-4.22.0.0 (unprefixed filenames)
    ("Control.Arrow.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Arrow"),
    ("Control.Category.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Category"),
    ("Control.Concurrent.Chan.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.Chan"),
    ("Control.Concurrent.QSem.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.QSem"),
    ("Control.Concurrent.QSemN.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent.QSemN"),
    ("Control.Concurrent.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Concurrent"),
    ("Control.Monad.ST.Lazy.Safe.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Lazy.Safe"),
    ("Control.Monad.ST.Lazy.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Lazy"),
    ("Control.Monad.ST.Safe.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Safe"),
    ("Control.Monad.ST.Strict.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST.Strict"),
    ("Control.Monad.ST.jstg.json", "base-4.22.0.0", "libraries/base/src", "Control.Monad.ST"),
    ("Data.Bifoldable1.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Bifoldable1"),
    ("Data.Complex.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Complex"),
    ("Data.Fixed.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Fixed"),
    ("Data.Foldable1.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Foldable1"),
    ("Data.Functor.Classes.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Classes"),
    ("Data.Functor.Compose.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Compose"),
    ("Data.Functor.Contravariant.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Contravariant"),
    ("Data.Functor.Product.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Product"),
    ("Data.Functor.Sum.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.Functor.Sum"),
    ("Data.List.NonEmpty.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.List.NonEmpty"),
    ("Data.STRef.Lazy.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.STRef.Lazy"),
    ("Data.STRef.Strict.jstg.json", "base-4.22.0.0", "libraries/base/src", "Data.STRef.Strict"),
    ("Foreign.Concurrent.jstg.json", "base-4.22.0.0", "libraries/base/src", "Foreign.Concurrent"),
    ("GHC.OverloadedLabels.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.OverloadedLabels"),
    ("GHC.Records.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.Records"),
    ("GHC.StaticPtr.jstg.json", "base-4.22.0.0", "libraries/base/src", "GHC.StaticPtr"),
    # System.Mem is the base re-export wrapper over
    # GHC.Internal.System.Mem (Safe Haskell, no own bindings: its
    # document carries only $trModule tracers). Compiled references
    # resolve to the defining module (the -O0 T21141 Main unit names
    # GHC.Internal.System.Mem.performGC, never System.Mem.*), so the
    # defining document above is the link-critical one; this wrapper
    # is kept beside it as the imported module itself.
    ("System.Mem.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Mem"),
    ("System.Console.GetOpt.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Console.GetOpt"),
    ("System.Timeout.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Timeout"),
    # System.Info: `SystemInfoTest` refused `unknown callee
    # fullCompilerVersion` -- no closure document defined the base
    # `fullCompilerVersion` CAF (`libraries/base/src/System/Info.hs`,
    # CPP over `__GLASGOW_HASKELL_FULL_VERSION__` + `ghcplatform.h`,
    # both expanded by the pinned frontend from its LANGUAGE CPP
    # pragma against the pinned libdir, measured with the oracle).
    ("System.Info.jstg.json", "base-4.22.0.0", "libraries/base/src", "System.Info"),
    ("Text.Printf.jstg.json", "base-4.22.0.0", "libraries/base/src", "Text.Printf"),
    # deepseq-1.5.1.0
    ("Control.DeepSeq.jstg.json", "deepseq-1.5.1.0", "libraries/deepseq", "Control.DeepSeq"),
    # array-0.5.8.0
    ("Data.Array.Base.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Base"),
    ("Data.Array.IArray.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IArray"),
    ("Data.Array.IO.Internals.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IO.Internals"),
    ("Data.Array.IO.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IO.Safe"),
    ("Data.Array.IO.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.IO"),
    ("Data.Array.MArray.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.MArray.Safe"),
    ("Data.Array.MArray.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.MArray"),
    ("Data.Array.ST.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.ST.Safe"),
    ("Data.Array.ST.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.ST"),
    # Storable trio: exposed by array's `.cabal` but previously absent
    # from the specs, so any `Data.Array.Storable` importer refused as
    # "not in the program" exactly like the pre-tarball bytestring gap.
    ("Data.Array.Storable.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Storable"),
    ("Data.Array.Storable.Internals.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Storable.Internals"),
    ("Data.Array.Storable.Safe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Storable.Safe"),
    ("Data.Array.Unboxed.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Unboxed"),
    ("Data.Array.Unsafe.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array.Unsafe"),
    ("Data.Array.jstg.json", "array-0.5.8.0", "libraries/array", "Data.Array"),
    # ghc-experimental-9.1400.0
    ("GHC.TypeLits.Experimental.jstg.json", "ghc-experimental-9.1400.0", "libraries/ghc-experimental/src", "GHC.TypeLits.Experimental"),
    ("GHC.TypeNats.Experimental.jstg.json", "ghc-experimental-9.1400.0", "libraries/ghc-experimental/src", "GHC.TypeNats.Experimental"),
    # GHC.Stack.Annotation.Experimental (w299): ann_frame001..004
    # refused `unknown import (ghc-experimental-9.1400.0,
    # GHC.Stack.Annotation.Experimental, ...) in precompiled archive`.
    # Imports GHC.Internal.Stack.Annotation (boot 207) + base facades.
    ("GHC.Stack.Annotation.Experimental.jstg.json", "ghc-experimental-9.1400.0", "libraries/ghc-experimental/src", "GHC.Stack.Annotation.Experimental"),
    # ghc-compact-0.1.0.0 (extra stock-testsuite bindings): the 207-document
    # boot snapshot is Hello-closure derived and ships no Compact support, so
    # rts/ compact programs (compact + isByteArrayPinned# observers) fail link
    # with "GHC.Compact.compact is not in the program" without this document.
    # Imports (MVar, GHC.Exts, GHC.IO) are boot-covered; compactNew#/compactAdd#
    # primops are already admitted by the compiler with RTS graph support.
    ("GHC.Compact.jstg.json", "ghc-compact-0.1.0.0", "libraries/ghc-compact", "GHC.Compact"),
    # The package's second exposed module: `compact_serialize` imports
    # GHC.Compact.Serialized, which had no spec at all (w266-08). It
    # imports GHC.Compact same-unit, so both ride the in-tree batch.
    ("GHC.Compact.Serialized.jstg.json", "ghc-compact-0.1.0.0", "libraries/ghc-compact", "GHC.Compact.Serialized"),
    # ghc-internal (extra stock-testsuite bindings). w297 supersedes the
    # earlier Syntax exclusion for the *closure* archive only: TH test
    # programs reference GHC.Internal.TH.Syntax.{mkName*,...} ($fQuoteQ,
    # Lift/Quote classes) ~71x and refused rc=3 for want of a provider.
    # The 207-document boot archive is untouched (boot isolation: Syntax
    # stays out of bootlib.index.json; closure emission is opt-in here).
    ("GHC.Internal.Control.Monad.IO.Class.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad.IO.Class"),
    ("GHC.Internal.PrimopWrappers.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.PrimopWrappers"),
    # GHC.Internal.Control.Monad.{unless,forever,replicateM_,...} (15x):
    # row pinned like System.Mem above; emission is skipped because the
    # driver loads its vendored document (DRIVER_VENDORED_CLOSURE_MODULES,
    # s0-prep/managed-span/closure/). The jar builder ships that vendored
    # document into closure-archive.jar (w297), closing the archive gap.
    ("GHC.Internal.Control.Monad.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.Control.Monad"),
    ("GHC.Internal.TH.Syntax.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.TH.Syntax"),
    ("GHC.Internal.TH.Lift.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.TH.Lift"),
    ("GHC.Internal.TH.Quote.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.TH.Quote"),
    ("GHC.Internal.TH.Lib.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.TH.Lib"),
    # T13896 and T24265 import response-file parsing from ghc-internal.
    ("GHC.Internal.ResponseFile.jstg.json", "ghc-internal", "libraries/ghc-internal/src", "GHC.Internal.ResponseFile"),
    # ghc-boot-9.14 (in-tree batch)
    ("ghc-boot-9.14_GHC.Utils.Encoding.jstg.json", "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Utils.Encoding"),
    ("ghc-boot-9.14_GHC.Utils.Encoding.UTF8.jstg.json", "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Utils.Encoding.UTF8"),
    # GHC.Serialized (`deserializeWithData`): annrun01 refused with
    # "unknown import (ghc-boot-9.14, GHC.Serialized, deserializeWithData)
    # in precompiled archive" because the batch carried only Encoding.
    # The pinned source imports only Prelude/Data.Bits/Data.Word/Data.Data
    # (base) and Control.DeepSeq (deepseq), all already provided, so this
    # real library module spec closes the gap with no further deps.
    ("ghc-boot-9.14_GHC.Serialized.jstg.json", "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Serialized"),
    # GHC.Data.SizedSeq: GHCi.ResolvedBCO's ghc-boot import (wave98).
    # Pinned source imports only Prelude/Control.DeepSeq/Data.Binary/
    # GHC.Generics/Data.List, all already provided.
    ("ghc-boot-9.14_GHC.Data.SizedSeq.jstg.json", "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Data.SizedSeq"),
    # GHC.Version + its autogen dep: GHC.Settings.Config re-exports GHC.Version
    # wholly, so Panic.Plain records an external
    # GHC.Version.cProjectVersion (ghc-boot-9.14) that no spec defined
    # and closure-archive lowering refused it as unknown. The
    # pinned-tree Version.hs defines cProjectVersion over
    # PackageInfo_ghc_boot.version; the Cabal-autogen PackageInfo
    # source rides the oracle autogen dir via `_in_tree_module_source`
    # (hidden module, pinned ghc-boot-9.14.conf), never synthesized.
    # Version.hs imports only PackageInfo_ghc_boot (same batch) and
    # base Data.List/Data.Maybe/Data.Version; PackageInfo imports
    # only Data.Version/Prelude. Ordinary ghc-boot rows above stay.
    ("ghc-boot-9.14_GHC.Version.jstg.json", "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Version"),
    ("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json", "ghc-boot-9.14", "libraries/ghc-boot", "PackageInfo_ghc_boot"),
    # ghc-boot-th-9.14 (in-tree batch, w297): the exposed TH universe the
    # jar builder already names as ref-docs (BOOT_TH_STEMS/PEER), now with
    # closure specs so documents materialize (GHC.Boot.TH.Ppr etc. ~71x
    # with the ghc-internal TH rows above). Boot index unchanged.
    ("ghc-boot-th-9.14_GHC.Boot.TH.Syntax.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Syntax"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.Quote.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Quote"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.Lib.Map.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Lib.Map"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.Lib.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Lib"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.Lift.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Lift"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.PprLib.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.PprLib"),
    ("ghc-boot-th-9.14_GHC.Boot.TH.Ppr.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Boot.TH.Ppr"),
    ("ghc-boot-th-9.14_GHC.LanguageExtensions.Type.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.LanguageExtensions.Type"),
    ("ghc-boot-th-9.14_GHC.ForeignSrcLang.Type.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.ForeignSrcLang.Type"),
    ("ghc-boot-th-9.14_GHC.Lexeme.jstg.json", "ghc-boot-th-9.14", "libraries/ghc-boot-th", "GHC.Lexeme"),
    # template-haskell-2.24.0.0 (in-tree batch, wave30): the exact
    # pinned cabal exposed set plus its three vendored-filepath
    # other-modules (TH.Syntax imports System.FilePath same-unit).
    # Real deps only: base, ghc-internal (hadrian workaround dep, no
    # direct imports) and ghc-boot-th (spec'd above); no foreign
    # imports in any pinned source. Baseline refused TH.Lib.dataD/
    # conP/mkBytes and TH.Syntax.liftData as unknown imports.
    ("template-haskell-2.24.0.0_Language.Haskell.TH.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.Lib.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.Lib"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.Ppr.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.Ppr"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.PprLib.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.PprLib"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.Quote.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.Quote"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.Syntax.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.Syntax"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.LanguageExtensions.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.LanguageExtensions"),
    ("template-haskell-2.24.0.0_Language.Haskell.TH.CodeDo.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell", "Language.Haskell.TH.CodeDo"),
    ("template-haskell-2.24.0.0_System.FilePath.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell/vendored-filepath", "System.FilePath"),
    ("template-haskell-2.24.0.0_System.FilePath.Posix.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell/vendored-filepath", "System.FilePath.Posix"),
    ("template-haskell-2.24.0.0_System.FilePath.Windows.jstg.json", "template-haskell-2.24.0.0", "libraries/template-haskell/vendored-filepath", "System.FilePath.Windows"),
    # ghc-heap-9.14 (in-tree batch, w297; `-cpp` in OOT_EXTRA_FLAGS;
    # heap51 completes the set): all 18 cabal exposed modules.
    # GHC.Exts.Heap imports Utils/FFIClosures/PeekProfInfo and the
    # wrappers import both Profiling variants, so the earlier 12-spec
    # batch refused Heap/Stack/PeekProfInfo (cold48, 3 of 12). The five
    # generated modules source from the pinned oracle's derived `.hs`
    # (see `_in_tree_module_source`); FFIClosures is a pinned-tree `.hs`.
    ("ghc-heap-9.14_GHC.Exts.Heap.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap"),
    ("ghc-heap-9.14_GHC.Exts.Heap.Closures.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.Closures"),
    ("ghc-heap-9.14_GHC.Exts.Heap.ClosureTypes.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.ClosureTypes"),
    ("ghc-heap-9.14_GHC.Exts.Heap.Constants.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.Constants"),
    ("ghc-heap-9.14_GHC.Exts.Heap.InfoTable.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.InfoTable"),
    ("ghc-heap-9.14_GHC.Exts.Heap.InfoTable.Types.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.InfoTable.Types"),
    ("ghc-heap-9.14_GHC.Exts.Heap.InfoTableProf.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.InfoTableProf"),
    ("ghc-heap-9.14_GHC.Exts.Heap.Utils.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.Utils"),
    ("ghc-heap-9.14_GHC.Exts.Heap.FFIClosures.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.FFIClosures"),
    ("ghc-heap-9.14_GHC.Exts.Heap.FFIClosures_ProfilingDisabled.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.FFIClosures_ProfilingDisabled"),
    ("ghc-heap-9.14_GHC.Exts.Heap.FFIClosures_ProfilingEnabled.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.FFIClosures_ProfilingEnabled"),
    ("ghc-heap-9.14_GHC.Exts.Heap.ProfInfo.PeekProfInfo.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.ProfInfo.PeekProfInfo"),
    ("ghc-heap-9.14_GHC.Exts.Heap.ProfInfo.Types.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.ProfInfo.Types"),
    ("ghc-heap-9.14_GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingDisabled.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingDisabled"),
    ("ghc-heap-9.14_GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingEnabled.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Heap.ProfInfo.PeekProfInfo_ProfilingEnabled"),
    ("ghc-heap-9.14_GHC.Exts.Stack.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Stack"),
    ("ghc-heap-9.14_GHC.Exts.Stack.Constants.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Stack.Constants"),
    ("ghc-heap-9.14_GHC.Exts.Stack.Decode.jstg.json", "ghc-heap-9.14", "libraries/ghc-heap", "GHC.Exts.Stack.Decode"),
    # ghci-9.14 (in-tree batch, wave98): the BinaryArray/ResolvedBCO
    # graph. ResolvedBCO imports RemoteTypes/BreakArray same-unit and
    # GHC.Data.SizedSeq (ghc-boot, above); BinaryArray's imports are
    # binary/bytestring/array/base, all already spec'd or boot-shipped.
    ("ghci-9.14_GHCi.RemoteTypes.jstg.json", "ghci-9.14", "libraries/ghci", "GHCi.RemoteTypes"),
    ("ghci-9.14_GHCi.BreakArray.jstg.json", "ghci-9.14", "libraries/ghci", "GHCi.BreakArray"),
    ("ghci-9.14_GHCi.ResolvedBCO.jstg.json", "ghci-9.14", "libraries/ghci", "GHCi.ResolvedBCO"),
    ("ghci-9.14_GHCi.BinaryArray.jstg.json", "ghci-9.14", "libraries/ghci", "GHCi.BinaryArray"),
    # ghc-9.14 compiler-library subset (in-tree batch, exactly
    # GHC_COMPILER_CLOSURE_MODULES): plain pinned-tree `.hs` modules,
    # NOT import-closed -- same-unit imports outside the set resolve
    # compile-time only (pinned `-i compiler/` sources / installed
    # `.hi`), and Panic.Plain's generated GHC.Settings.Config import
    # resolves from the oracle global-autogen root
    # (`_compiler_autogen_flags`, fail-closed when absent).
    # They carry CPP only behind LANGUAGE CPP
    # pragmas, so no blanket `-cpp` rides here -- forcing it
    # interprets `#include` examples in comments of other compiler
    # modules; the compiler include dir (Unique.h, per ghc.cabal.in
    # Include-Dirs: .) resolves via `_oot_generated_includes`. Every
    # other ghc-9.14 module stays deferred fail-closed by
    # DEFERRED_CLOSURE_UNITS (w303); the three Parser rows below
    # are the measured exception, not a reopening of the unit.
    ("ghc-9.14_GHC.Data.FastMutInt.jstg.json", "ghc-9.14", "compiler", "GHC.Data.FastMutInt"),
    ("ghc-9.14_GHC.Utils.Panic.Plain.jstg.json", "ghc-9.14", "compiler", "GHC.Utils.Panic.Plain"),
    ("ghc-9.14_GHC.Utils.Misc.jstg.json", "ghc-9.14", "compiler", "GHC.Utils.Misc"),
    ("ghc-9.14_GHC.Data.FastString.jstg.json", "ghc-9.14", "compiler", "GHC.Data.FastString"),
    ("ghc-9.14_GHC.Data.StringBuffer.jstg.json", "ghc-9.14", "compiler", "GHC.Data.StringBuffer"),
    ("ghc-9.14_GHC.Utils.BufHandle.jstg.json", "ghc-9.14", "compiler", "GHC.Utils.BufHandle"),
    ("ghc-9.14_GHC.Utils.Ppr.jstg.json", "ghc-9.14", "compiler", "GHC.Utils.Ppr"),
    ("ghc-9.14_GHC.SysTools.Ar.jstg.json", "ghc-9.14", "compiler", "GHC.SysTools.Ar"),
    # GHC.Data.Strict/GHC.Types.SrcLoc: T19156 imports mkRealSrcLoc/
    # combineSrcSpans/srcLocSpan/RealSrcLoc from SrcLoc and Strict.Just;
    # pre-fix both were absent from the archive, so lowering refused
    # the `unknown import ... GHC.Types.SrcLoc mkRealSrcLoc`. Both are
    # plain pinned-tree `.hs` under compiler/ with no SOURCE/CPP knot:
    # Strict imports only base, SrcLoc's ghc-9.14 imports land in
    # Misc/FastString (spec'd), Panic/Outputable/Json (compile-time
    # only via pinned `-i compiler/`), and Strict (spec'd here, first).
    ("ghc-9.14_GHC.Data.Strict.jstg.json", "ghc-9.14", "compiler", "GHC.Data.Strict"),
    ("ghc-9.14_GHC.Types.SrcLoc.jstg.json", "ghc-9.14", "compiler", "GHC.Types.SrcLoc"),
    # GHC.Parser.String/CharClass/Errors.Types: parser_unit_tests
    # imports lexString/lexMultilineString from GHC.Parser.String
    # and `show`s/`==`s the `Either StringLexError String` result;
    # pre-fix the String document was absent, so lowering refused
    # `unknown callee $fShowStringLexError` in Main.main_sat.
    # True dependency, measured from the pinned sources: String
    # defines StringLexError deriving (Show, Eq) and reaches
    # StringBuffer's lexemeToString/nextChar/cur/byteDiff (spec'd
    # above), CharClass's hexDigit/is_decdigit/is_hexdigit/
    # is_octdigit/is_space/octDecDigit, and `panic` -- which
    # resolves to Panic.Plain's defining row through
    # GHC.Utils.Panic's whole-module re-export of Panic.Plain
    # (spec'd above). CharClass's reachable slice likewise only
    # reaches that same Panic.Plain `panic`. String's derived
    # StringLexError Show delegates to the LexErr showsPrec worker
    # in GHC.Parser.Errors.Types (`$w$cshowsPrec`); that module is
    # NOT import-closed (it imports GHC.Hs, Types.Error/Hint, ...
    # for its other diagnostic types), but exactly like SrcLoc
    # above those imports are compile-time only via the pinned
    # `-i compiler/` tree. Unlike 443dbdc31, Errors.Types is NOT
    # emitted whole-module: its document is pruned at acceptance
    # to the reachable-bind slice in SLICED_CLOSURE_SEEDS (the
    # three binds Parser.String references), so the irrelevant
    # derived `Eq ParseContext` -> `$fEqRdrName_$c==` edge never
    # reaches archive lowering. None of the three sources carries
    # CPP/#include/primop-*.hs-incl (plain pinned-tree `.hs`, no
    # SOURCE knot); their compile-time import of Panic.hs's
    # <ghcautoconf.h> resolves through the existing ghc-9.14
    # `_oot_generated_includes` dirs, and all three reach
    # GHC.Settings.Config transitively (via Panic.Plain), so the
    # existing fail-closed generated-source branch applies
    # unchanged. Order: CharClass and Errors.Types before String
    # (same-unit edges String -> CharClass/Errors.Types).
    ("ghc-9.14_GHC.Parser.CharClass.jstg.json", "ghc-9.14", "compiler", "GHC.Parser.CharClass"),
    ("ghc-9.14_GHC.Parser.Errors.Types.jstg.json", "ghc-9.14", "compiler", "GHC.Parser.Errors.Types"),
    ("ghc-9.14_GHC.Parser.String.jstg.json", "ghc-9.14", "compiler", "GHC.Parser.String"),
    ("ghc-9.14_GHC.Settings.Config.jstg.json", "ghc-9.14", "compiler", "GHC.Settings.Config"),
    # See Note [Dataflow.Label binding slice]. Emit in dependency order.
    # Block only needs the prelude. Slice the other six modules.
    ("ghc-9.14_GHC.Utils.Containers.Internal.BitUtil.jstg.json", "ghc-9.14", "compiler", "GHC.Utils.Containers.Internal.BitUtil"),
    ("ghc-9.14_GHC.Data.Word64Set.Internal.jstg.json", "ghc-9.14", "compiler", "GHC.Data.Word64Set.Internal"),
    ("ghc-9.14_GHC.Data.Word64Map.Internal.jstg.json", "ghc-9.14", "compiler", "GHC.Data.Word64Map.Internal"),
    ("ghc-9.14_GHC.Data.Word64Map.Strict.Internal.jstg.json", "ghc-9.14", "compiler", "GHC.Data.Word64Map.Strict.Internal"),
    ("ghc-9.14_GHC.Cmm.Dataflow.Block.jstg.json", "ghc-9.14", "compiler", "GHC.Cmm.Dataflow.Block"),
    ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", "ghc-9.14", "compiler", "GHC.Cmm.Dataflow.Label"),
    ("ghc-9.14_GHC.Cmm.Dataflow.Graph.jstg.json", "ghc-9.14", "compiler", "GHC.Cmm.Dataflow.Graph"),
    # Note [Dataflow analysis slice]. Emit after Graph/Label/Block.
    ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", "ghc-9.14", "compiler", "GHC.Cmm.Dataflow"),
    # containers-0.8 (out-of-tree batch, src/ layout)
    ("containers-0.8_Data.Map.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Internal"),
    ("containers-0.8_Data.Set.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.Set.Internal"),
    # NOTE (T15696_3): no public Data.Set/Data.Map/... wrapper spec is
    # needed here. Re-exports resolve to the defining module at rename
    # time: the -O0 Main unit references Data.Set.Internal.fromList and
    # Data.Set.Internal.$fShowSet, never Data.Set.* (measured with the
    # pinned frontend), and the wrapper sources define no bindings, so
    # their documents would carry only $trModule tracers. The Internal
    # documents above are the complete provider set; the failure was
    # their absence on clean checkouts (no pixel-lane materialization),
    # fixed in scripts/pixel.sh.
    # `-O1` clients (spectral/dom-lt) reference these Internal workers
    # (fromList1, $sinsertWithKey, levels_$spoly_go, ...) cross-module;
    # they only exist when the batch builds at the package's own `-O2`.
    ("containers-0.8_Data.IntMap.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Internal"),
    ("containers-0.8_Data.IntMap.Strict.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Strict.Internal"),
    ("containers-0.8_Data.IntSet.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.IntSet.Internal"),
    ("containers-0.8_Data.Tree.jstg.json", "containers-0.8", "libraries/containers", "Data.Tree"),
    ("containers-0.8_Utils.Containers.Internal.BitQueue.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.BitQueue"),
    ("containers-0.8_Utils.Containers.Internal.BitUtil.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.BitUtil"),
    ("containers-0.8_Utils.Containers.Internal.EqOrdUtil.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.EqOrdUtil"),
    ("containers-0.8_Utils.Containers.Internal.Prelude.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.Prelude"),
    ("containers-0.8_Utils.Containers.Internal.PtrEquality.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.PtrEquality"),
    ("containers-0.8_Utils.Containers.Internal.StrictMaybe.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.StrictMaybe"),
    ("containers-0.8_Utils.Containers.Internal.StrictPair.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.StrictPair"),
    # W268-03: the remaining exposed modules plus the one other-module
    # (`Utils.Containers.Internal.State`, imported by Data.Sequence.*)
    # that the pre-existing spec set left out. The NOTE above stands for
    # the Internal-resolved references it measured; this completes the
    # spec set to exactly the containers-0.8 `.cabal` exposed-modules
    # (measured from the pinned tarball) so wrapper-referencing programs
    # link too. The set is now exactly the
    # containers-0.8 `.cabal` exposed-modules + other-modules, all pure
    # `.hs` under `src/` (measured from the pinned tarball); they ride
    # the same `-O2` batch above.
    ("containers-0.8_Data.Containers.ListUtils.jstg.json", "containers-0.8", "libraries/containers", "Data.Containers.ListUtils"),
    ("containers-0.8_Data.Graph.jstg.json", "containers-0.8", "libraries/containers", "Data.Graph"),
    ("containers-0.8_Data.IntMap.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap"),
    ("containers-0.8_Data.IntMap.Internal.Debug.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Internal.Debug"),
    ("containers-0.8_Data.IntMap.Lazy.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Lazy"),
    ("containers-0.8_Data.IntMap.Merge.Lazy.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Merge.Lazy"),
    ("containers-0.8_Data.IntMap.Merge.Strict.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Merge.Strict"),
    ("containers-0.8_Data.IntMap.Strict.jstg.json", "containers-0.8", "libraries/containers", "Data.IntMap.Strict"),
    ("containers-0.8_Data.IntSet.jstg.json", "containers-0.8", "libraries/containers", "Data.IntSet"),
    ("containers-0.8_Data.IntSet.Internal.IntTreeCommons.jstg.json", "containers-0.8", "libraries/containers", "Data.IntSet.Internal.IntTreeCommons"),
    ("containers-0.8_Data.Map.jstg.json", "containers-0.8", "libraries/containers", "Data.Map"),
    ("containers-0.8_Data.Map.Internal.Debug.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Internal.Debug"),
    ("containers-0.8_Data.Map.Lazy.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Lazy"),
    ("containers-0.8_Data.Map.Merge.Lazy.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Merge.Lazy"),
    ("containers-0.8_Data.Map.Merge.Strict.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Merge.Strict"),
    ("containers-0.8_Data.Map.Strict.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Strict"),
    ("containers-0.8_Data.Map.Strict.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.Map.Strict.Internal"),
    ("containers-0.8_Data.Set.jstg.json", "containers-0.8", "libraries/containers", "Data.Set"),
    ("containers-0.8_Data.Sequence.jstg.json", "containers-0.8", "libraries/containers", "Data.Sequence"),
    ("containers-0.8_Data.Sequence.Internal.jstg.json", "containers-0.8", "libraries/containers", "Data.Sequence.Internal"),
    ("containers-0.8_Data.Sequence.Internal.Sorting.jstg.json", "containers-0.8", "libraries/containers", "Data.Sequence.Internal.Sorting"),
    ("containers-0.8_Utils.Containers.Internal.State.jstg.json", "containers-0.8", "libraries/containers", "Utils.Containers.Internal.State"),
    # bytestring-0.12.2.0 (out-of-tree batch)
    ("bytestring-0.12.2.0_Data.ByteString.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString"),
    ("bytestring-0.12.2.0_Data.ByteString.Char8.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Char8"),
    ("bytestring-0.12.2.0_Data.ByteString.Internal.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Internal"),
    ("bytestring-0.12.2.0_Data.ByteString.Internal.Pure.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Internal.Pure"),
    ("bytestring-0.12.2.0_Data.ByteString.Internal.Type.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Internal.Type"),
    ("bytestring-0.12.2.0_Data.ByteString.Lazy.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Lazy"),
    ("bytestring-0.12.2.0_Data.ByteString.Lazy.Char8.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Lazy.Char8"),
    ("bytestring-0.12.2.0_Data.ByteString.Lazy.Internal.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Lazy.Internal"),
    ("bytestring-0.12.2.0_Data.ByteString.Lazy.ReadInt.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Lazy.ReadInt"),
    ("bytestring-0.12.2.0_Data.ByteString.Lazy.ReadNat.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Lazy.ReadNat"),
    ("bytestring-0.12.2.0_Data.ByteString.ReadInt.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.ReadInt"),
    ("bytestring-0.12.2.0_Data.ByteString.ReadNat.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.ReadNat"),
    ("bytestring-0.12.2.0_Data.ByteString.Short.Internal.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Short.Internal"),
    ("bytestring-0.12.2.0_Data.ByteString.Unsafe.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Unsafe"),
    ("bytestring-0.12.2.0_Data.ByteString.Utils.ByteOrder.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Utils.ByteOrder"),
    ("bytestring-0.12.2.0_Data.ByteString.Utils.UnalignedAccess.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Utils.UnalignedAccess"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.ASCII.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.ASCII"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Internal.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Internal"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Prim.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Prim"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Prim.ASCII.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Prim.ASCII"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Prim.Binary.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Prim.Binary"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Prim.Internal.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Prim.Internal"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Prim.Internal.Base16.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Prim.Internal.Base16"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.Prim.Internal.Floating.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.Prim.Internal.Floating"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.RealFloat.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.RealFloat"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.RealFloat.D2S.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.RealFloat.D2S"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.RealFloat.F2S.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.RealFloat.F2S"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.RealFloat.Internal.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.RealFloat.Internal"),
    ("bytestring-0.12.2.0_Data.ByteString.Builder.RealFloat.TableGenerator.jstg.json", "bytestring-0.12.2.0", "libraries/bytestring", "Data.ByteString.Builder.RealFloat.TableGenerator"),
    # binary-0.8.9.3 (out-of-tree batch, src/ layout)
    ("binary-0.8.9.3_Data.Binary.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary"),
    ("binary-0.8.9.3_Data.Binary.Builder.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Builder"),
    ("binary-0.8.9.3_Data.Binary.Class.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Class"),
    ("binary-0.8.9.3_Data.Binary.FloatCast.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.FloatCast"),
    ("binary-0.8.9.3_Data.Binary.Generic.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Generic"),
    ("binary-0.8.9.3_Data.Binary.Get.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Get"),
    ("binary-0.8.9.3_Data.Binary.Get.Internal.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Get.Internal"),
    ("binary-0.8.9.3_Data.Binary.Internal.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Internal"),
    ("binary-0.8.9.3_Data.Binary.Put.jstg.json", "binary-0.8.9.3", "libraries/binary", "Data.Binary.Put"),
    # text-2.1.3 (out-of-tree batch, src/ layout)
    ("text-2.1.3_Data.Text.jstg.json", "text-2.1.3", "libraries/text", "Data.Text"),
    ("text-2.1.3_Data.Text.Array.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Array"),
    ("text-2.1.3_Data.Text.Encoding.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Encoding"),
    ("text-2.1.3_Data.Text.Encoding.Error.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Encoding.Error"),
    ("text-2.1.3_Data.Text.Foreign.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Foreign"),
    ("text-2.1.3_Data.Text.IO.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.IO"),
    ("text-2.1.3_Data.Text.Internal.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal"),
    ("text-2.1.3_Data.Text.Internal.ArrayUtils.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.ArrayUtils"),
    ("text-2.1.3_Data.Text.Internal.ByteStringCompat.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.ByteStringCompat"),
    ("text-2.1.3_Data.Text.Internal.Encoding.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Encoding"),
    ("text-2.1.3_Data.Text.Internal.Encoding.Fusion.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Encoding.Fusion"),
    ("text-2.1.3_Data.Text.Internal.Encoding.Fusion.Common.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Encoding.Fusion.Common"),
    ("text-2.1.3_Data.Text.Internal.Encoding.Utf16.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Encoding.Utf16"),
    ("text-2.1.3_Data.Text.Internal.Encoding.Utf32.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Encoding.Utf32"),
    ("text-2.1.3_Data.Text.Internal.Encoding.Utf8.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Encoding.Utf8"),
    ("text-2.1.3_Data.Text.Internal.Fusion.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Fusion"),
    ("text-2.1.3_Data.Text.Internal.Fusion.CaseMapping.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Fusion.CaseMapping"),
    ("text-2.1.3_Data.Text.Internal.Fusion.Common.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Fusion.Common"),
    ("text-2.1.3_Data.Text.Internal.Fusion.Size.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Fusion.Size"),
    ("text-2.1.3_Data.Text.Internal.Fusion.Types.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Fusion.Types"),
    ("text-2.1.3_Data.Text.Internal.IO.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.IO"),
    ("text-2.1.3_Data.Text.Internal.IsAscii.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.IsAscii"),
    ("text-2.1.3_Data.Text.Internal.Lazy.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Lazy"),
    ("text-2.1.3_Data.Text.Internal.Lazy.Encoding.Fusion.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Lazy.Encoding.Fusion"),
    ("text-2.1.3_Data.Text.Internal.Lazy.Fusion.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Lazy.Fusion"),
    ("text-2.1.3_Data.Text.Internal.Lazy.Search.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Lazy.Search"),
    ("text-2.1.3_Data.Text.Internal.Measure.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Measure"),
    ("text-2.1.3_Data.Text.Internal.PrimCompat.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.PrimCompat"),
    ("text-2.1.3_Data.Text.Internal.Private.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Private"),
    ("text-2.1.3_Data.Text.Internal.Reverse.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Reverse"),
    ("text-2.1.3_Data.Text.Internal.Search.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Search"),
    ("text-2.1.3_Data.Text.Internal.StrictBuilder.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.StrictBuilder"),
    ("text-2.1.3_Data.Text.Internal.Transformation.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Transformation"),
    ("text-2.1.3_Data.Text.Internal.Unsafe.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Unsafe"),
    ("text-2.1.3_Data.Text.Internal.Unsafe.Char.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Internal.Unsafe.Char"),
    ("text-2.1.3_Data.Text.Lazy.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Lazy"),
    ("text-2.1.3_Data.Text.Lazy.Encoding.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Lazy.Encoding"),
    ("text-2.1.3_Data.Text.Lazy.IO.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Lazy.IO"),
    ("text-2.1.3_Data.Text.Show.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Show"),
    ("text-2.1.3_Data.Text.Unsafe.jstg.json", "text-2.1.3", "libraries/text", "Data.Text.Unsafe"),
    # transformers-0.6.1.2 (out-of-tree batch)
    ("transformers-0.6.1.2_Control.Monad.Signatures.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Signatures"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Class.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Class"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Reader.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Reader"),
    # w297: the remaining transformers-0.6.1.2 `.cabal` exposed modules
    # (measured from the pinned tarball). Only Signatures/Class/Reader
    # were spec'd, so every other Control.Monad.Trans.* importer
    # (State/Writer/Except/Cont/Accum/Select/RWS/Maybe/Identity, ~90x)
    # refused rc=3. Same single batch as the rows above.
    ("transformers-0.6.1.2_Control.Applicative.Backwards.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Applicative.Backwards"),
    ("transformers-0.6.1.2_Control.Applicative.Lift.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Applicative.Lift"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Accum.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Accum"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Cont.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Cont"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Except.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Except"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Identity.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Identity"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Maybe.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Maybe"),
    ("transformers-0.6.1.2_Control.Monad.Trans.RWS.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.RWS"),
    ("transformers-0.6.1.2_Control.Monad.Trans.RWS.CPS.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.RWS.CPS"),
    ("transformers-0.6.1.2_Control.Monad.Trans.RWS.Lazy.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.RWS.Lazy"),
    ("transformers-0.6.1.2_Control.Monad.Trans.RWS.Strict.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.RWS.Strict"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Select.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Select"),
    ("transformers-0.6.1.2_Control.Monad.Trans.State.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.State"),
    ("transformers-0.6.1.2_Control.Monad.Trans.State.Lazy.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.State.Lazy"),
    ("transformers-0.6.1.2_Control.Monad.Trans.State.Strict.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.State.Strict"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Writer.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Writer"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Writer.CPS.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Writer.CPS"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Writer.Lazy.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Writer.Lazy"),
    ("transformers-0.6.1.2_Control.Monad.Trans.Writer.Strict.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Control.Monad.Trans.Writer.Strict"),
    ("transformers-0.6.1.2_Data.Functor.Constant.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Data.Functor.Constant"),
    ("transformers-0.6.1.2_Data.Functor.Reverse.jstg.json", "transformers-0.6.1.2", "libraries/transformers", "Data.Functor.Reverse"),
    # mtl-2.3.1 (out-of-tree batch)
    ("mtl-2.3.1_Control.Monad.Cont.Class.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Cont.Class"),
    ("mtl-2.3.1_Control.Monad.Error.Class.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Error.Class"),
    ("mtl-2.3.1_Control.Monad.Reader.Class.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Reader.Class"),
    ("mtl-2.3.1_Control.Monad.State.Class.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.State.Class"),
    ("mtl-2.3.1_Control.Monad.Writer.Class.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Writer.Class"),
    # trans45: the remaining mtl-2.3.1 `.cabal` exposed modules (measured
    # from the pinned tarball). Only the five `*Class` modules above were
    # spec'd, so `Control.Monad.RWS.Class` (`$p1MonadRWS`, imported by
    # `Control.Monad.Catch.Pure` clients via the RWS umbrellas) and every
    # other `Control.Monad.{RWS,State,Writer,Reader,Except,Cont,Identity,
    # Trans,Accum,Select}` importer refused rc=3 ("not in the program").
    # Same single tarball-backed batch as the rows above (root layout, no
    # `src/` subdir), so same-unit interface hashes stay self-consistent:
    # `RWS.{Lazy,Strict,CPS}` import `RWS.Class` + `Control.Monad.Trans`,
    # the umbrellas import their `Lazy`/Class siblings, and `RWS.Class`
    # itself imports the `Reader`/`State`/`Writer` classes above.
    ("mtl-2.3.1_Control.Monad.Cont.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Cont"),
    ("mtl-2.3.1_Control.Monad.Except.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Except"),
    ("mtl-2.3.1_Control.Monad.Identity.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Identity"),
    ("mtl-2.3.1_Control.Monad.RWS.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.RWS"),
    ("mtl-2.3.1_Control.Monad.RWS.Class.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.RWS.Class"),
    ("mtl-2.3.1_Control.Monad.RWS.CPS.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.RWS.CPS"),
    ("mtl-2.3.1_Control.Monad.RWS.Lazy.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.RWS.Lazy"),
    ("mtl-2.3.1_Control.Monad.RWS.Strict.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.RWS.Strict"),
    ("mtl-2.3.1_Control.Monad.Reader.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Reader"),
    ("mtl-2.3.1_Control.Monad.State.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.State"),
    ("mtl-2.3.1_Control.Monad.State.Lazy.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.State.Lazy"),
    ("mtl-2.3.1_Control.Monad.State.Strict.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.State.Strict"),
    ("mtl-2.3.1_Control.Monad.Trans.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Trans"),
    ("mtl-2.3.1_Control.Monad.Writer.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Writer"),
    ("mtl-2.3.1_Control.Monad.Writer.CPS.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Writer.CPS"),
    ("mtl-2.3.1_Control.Monad.Writer.Lazy.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Writer.Lazy"),
    ("mtl-2.3.1_Control.Monad.Writer.Strict.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Writer.Strict"),
    ("mtl-2.3.1_Control.Monad.Accum.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Accum"),
    ("mtl-2.3.1_Control.Monad.Select.jstg.json", "mtl-2.3.1", "libraries/mtl", "Control.Monad.Select"),
    # pretty-1.1.3.6 (out-of-tree batch, src/ layout): the 207-document
    # boot snapshot is Hello-closure derived and ships no pretty support,
    # so any test program importing Text.PrettyPrint (ado:ado001 and
    # ado:ado-optimal print ApplicativeDo structures with it) fails link
    # with "value Text.PrettyPrint.HughesPJ.$fShowDoc from unit
    # pretty-1.1.3.6 is not in the program", refusing the reachable Main
    # bindings (Main.run, then Main.main via "use of refused binding
    # Main.run as a value"). Compiled references resolve to the defining
    # HughesPJ module at rename time; the HughesPJ API itself forwards to
    # Text.PrettyPrint.Annotated.HughesPJ, so that document is
    # link-critical too. The remaining exposed modules ride the same
    # single batch so every pretty importer links, not just ado*.
    ("pretty-1.1.3.6_Text.PrettyPrint.jstg.json", "pretty-1.1.3.6", "libraries/pretty", "Text.PrettyPrint"),
    ("pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json", "pretty-1.1.3.6", "libraries/pretty", "Text.PrettyPrint.HughesPJ"),
    ("pretty-1.1.3.6_Text.PrettyPrint.HughesPJClass.jstg.json", "pretty-1.1.3.6", "libraries/pretty", "Text.PrettyPrint.HughesPJClass"),
    ("pretty-1.1.3.6_Text.PrettyPrint.Annotated.jstg.json", "pretty-1.1.3.6", "libraries/pretty", "Text.PrettyPrint.Annotated"),
    ("pretty-1.1.3.6_Text.PrettyPrint.Annotated.HughesPJ.jstg.json", "pretty-1.1.3.6", "libraries/pretty", "Text.PrettyPrint.Annotated.HughesPJ"),
    ("pretty-1.1.3.6_Text.PrettyPrint.Annotated.HughesPJClass.jstg.json", "pretty-1.1.3.6", "libraries/pretty", "Text.PrettyPrint.Annotated.HughesPJClass"),
    # stm-2.5.3.1 (out-of-tree batch, tarball-backed): the 207-document
    # boot snapshot ships no STM support, so every testsuite program
    # importing Control.Concurrent.STM.* (stm/, primops UnliftedTVar*,
    # concurrent/*) failed link admission with "value
    # Control.Concurrent.STM.TVar.… from unit stm-2.5.3.1 is not in
    # the program". Module set is exactly stm's `.cabal` exposed
    # modules plus its one other-module, Control.Sequential.STM,
    # which TVar.hs and Control.Monad.STM import same-unit (so it rides
    # the single batch; a partial batch would record `.hi` hashes).
    # No module name collides with a boot or driver-vendored document.
    ("stm-2.5.3.1_Control.Concurrent.STM.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TArray.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TArray"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TBQueue.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TBQueue"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TChan.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TChan"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TMVar.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TMVar"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TQueue.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TQueue"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TSem.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TSem"),
    ("stm-2.5.3.1_Control.Concurrent.STM.TVar.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Concurrent.STM.TVar"),
    ("stm-2.5.3.1_Control.Monad.STM.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Monad.STM"),
    ("stm-2.5.3.1_Control.Sequential.STM.jstg.json", "stm-2.5.3.1", "libraries/stm", "Control.Sequential.STM"),
    # exceptions-0.10.11 (out-of-tree batch, src/ layout, `-O2` per its
    # `.cabal`): Control.Monad.Catch.* importers (exceptions tests,
    # stm retry/catchSTM clients) refused identically for want of a
    # closure document. Exactly the two exposed modules; sources live
    # under `src/` (OOT_SRC_SUBDIR) in the pinned hackage tarball.
    ("exceptions-0.10.11_Control.Monad.Catch.jstg.json", "exceptions-0.10.11", "libraries/exceptions", "Control.Monad.Catch"),
    ("exceptions-0.10.11_Control.Monad.Catch.Pure.jstg.json", "exceptions-0.10.11", "libraries/exceptions", "Control.Monad.Catch.Pure"),
    # parsec-3.1.18.0 (out-of-tree batch, src/ layout, tarball-backed,
    # wave30): exactly the pinned tarball cabal exposed set (15
    # Text.Parsec.* + 10 legacy Text.ParserCombinators.Parsec.*).
    # Real deps only: base/bytestring/mtl/text, all spec'd above; no
    # foreign imports in any tarball source. Same-unit imports
    # (Text.Parsec.* over Prim/Pos/Error, legacy shims over Text.*)
    # ride the single batch. Baseline refused Text.Parsec.Combinator.
    # choice and Text.Parsec.Prim.$fStreamListmtok. Not added to
    # PACKAGE_UNIT_IDS: that guarantee set is adapter-mirrored
    # (W269-03) and stays the five units there.
    ("parsec-3.1.18.0_Text.Parsec.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec"),
    ("parsec-3.1.18.0_Text.Parsec.ByteString.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.ByteString"),
    ("parsec-3.1.18.0_Text.Parsec.ByteString.Lazy.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.ByteString.Lazy"),
    ("parsec-3.1.18.0_Text.Parsec.Char.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Char"),
    ("parsec-3.1.18.0_Text.Parsec.Combinator.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Combinator"),
    ("parsec-3.1.18.0_Text.Parsec.Error.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Error"),
    ("parsec-3.1.18.0_Text.Parsec.Expr.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Expr"),
    ("parsec-3.1.18.0_Text.Parsec.Language.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Language"),
    ("parsec-3.1.18.0_Text.Parsec.Perm.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Perm"),
    ("parsec-3.1.18.0_Text.Parsec.Pos.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Pos"),
    ("parsec-3.1.18.0_Text.Parsec.Prim.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Prim"),
    ("parsec-3.1.18.0_Text.Parsec.String.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.String"),
    ("parsec-3.1.18.0_Text.Parsec.Text.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Text"),
    ("parsec-3.1.18.0_Text.Parsec.Text.Lazy.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Text.Lazy"),
    ("parsec-3.1.18.0_Text.Parsec.Token.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Token"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Char.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Char"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Combinator.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Combinator"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Error.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Error"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Expr.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Expr"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Language.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Language"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Perm.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Perm"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Pos.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Pos"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Prim.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Prim"),
    ("parsec-3.1.18.0_Text.ParserCombinators.Parsec.Token.jstg.json", "parsec-3.1.18.0", "libraries/parsec", "Text.ParserCombinators.Parsec.Token"),
    # filepath-1.5.4.0 (out-of-tree batch, `-cpp`): legacy String modules
    # plus the POSIX OsPath set from the pinned tarball's `.cabal`
    # (ospath45). `System.FilePath` re-exports Posix on this platform
    # and compiled references resolve to the defining Posix/Windows
    # binders. The OsPath modules were originally excluded for want of
    # an `os-string` spec; that unit is registered directly below, and
    # directory's Common/OsPath importers reach `System.OsPath.*` and
    # `System.OsPath.Posix.Internal` through it (missing45). Same-unit
    # closure, traced in the pinned sources: `System.OsPath` is
    # `OsPath/Common.hs` (platform branch `System.OsPath.Internal` +
    # `System.OsPath.Posix`, the latter `OsPath/Common.hs` POSIX branch
    # over `System.OsPath.Posix.Internal`, i.e.
    # `../../FilePath/Internal.hs` with `OS_PATH`), plus
    # `System.OsPath.Types`/`System.OsPath.Encoding` (the latter over
    # `System.OsString.Encoding.Internal`); `System.OsPath.Internal`
    # SOURCE-imports `System.OsPath` (`isValid`, `OsPath.hs-boot` beside
    # it) and imports the Posix/types/encoding siblings above, all in
    # this one batch. Cross-unit os-string imports resolve inside the
    # os-string batch below / installed `.hi` files.
    # `System.OsPath.Windows`/`System.OsPath.Windows.Internal` are the
    # mingw-conditional siblings (Common.hs WINDOWS branch over
    # `System.OsString.Windows`, excluded from the os-string POSIX set
    # below) and are excluded on this platform, like directory's.
    ("filepath-1.5.4.0_System.FilePath.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.FilePath"),
    ("filepath-1.5.4.0_System.FilePath.Posix.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.FilePath.Posix"),
    ("filepath-1.5.4.0_System.FilePath.Windows.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.FilePath.Windows"),
    ("filepath-1.5.4.0_System.OsPath.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.OsPath"),
    ("filepath-1.5.4.0_System.OsPath.Encoding.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.OsPath.Encoding"),
    ("filepath-1.5.4.0_System.OsPath.Internal.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.OsPath.Internal"),
    ("filepath-1.5.4.0_System.OsPath.Posix.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.OsPath.Posix"),
    ("filepath-1.5.4.0_System.OsPath.Posix.Internal.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.OsPath.Posix.Internal"),
    ("filepath-1.5.4.0_System.OsPath.Types.jstg.json", "filepath-1.5.4.0", "libraries/filepath", "System.OsPath.Types"),
    # os-string-2.0.8 (out-of-tree batch, tarball-backed, `-cpp`; w297):
    # the POSIX exposed modules from the pinned tarball's `.cabal`.
    # System.OsString.Windows is the platform-conditional sibling of
    # Posix (IS_WINDOWS template) and is excluded on this platform, like
    # directory's Windows module; Posix/Internal carry the live refs.
    # Common.hs is an included template, not an exposed module.
    # `Data.ByteString.Short.Internal` `#include <ghcautoconf.h>` rides
    # `OOT_CPP_INCLUDE_UNITS` (ospath45), so the batch's `-I` dirs hold
    # the oracle RTS include that header lives in.
    ("os-string-2.0.8_System.OsString.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString"),
    ("os-string-2.0.8_System.OsString.Posix.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Posix"),
    ("os-string-2.0.8_System.OsString.Internal.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Internal"),
    ("os-string-2.0.8_System.OsString.Internal.Exception.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Internal.Exception"),
    ("os-string-2.0.8_System.OsString.Internal.Types.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Internal.Types"),
    ("os-string-2.0.8_System.OsString.Encoding.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Encoding"),
    ("os-string-2.0.8_System.OsString.Encoding.Internal.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Encoding.Internal"),
    ("os-string-2.0.8_System.OsString.Data.ByteString.Short.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Data.ByteString.Short"),
    ("os-string-2.0.8_System.OsString.Data.ByteString.Short.Internal.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Data.ByteString.Short.Internal"),
    ("os-string-2.0.8_System.OsString.Data.ByteString.Short.Word16.jstg.json", "os-string-2.0.8", "libraries/os-string", "System.OsString.Data.ByteString.Short.Word16"),
    # time-1.15 (out-of-tree batch, `lib/` layout): the pure core --
    # Calendar/Day, Clock.Internal UTCTime/DiffTime, Format class and
    # LocalTime internals -- plus the Clock.POSIX chain
    # (Clock.System -> Internal.SystemTime -> Internal.CTimespec/
    # CTimeval) that `System.Directory.OsPath` references via
    # `utcTimeToPOSIXSeconds`. The POSIX chain rides the HSC recipe
    # (`OOT_HSC_UNITS`): `CTimespec.hsc` preprocesses via hsc2hs with
    # the oracle's generated `HsTimeConfig.h`, exactly as the pinned
    # tarball's cabal `other-modules` list it; no C stub is faked --
    # the `clock_gettime`/`clock_getres` foreign imports stay foreign
    # calls in the emitted JSTG. `CTimeval` is SystemTime's
    # no-`clock_gettime` CPP sibling, specced for the full unit
    # closure. Still excluded: the Format/umbrella/TAI modules and
    # the LocalTime umbrella modules (see UTCDiff note below); the
    # ZonedTime chain below is in (it defines `$fShowUTCTime`).
    ("time-1.15_Data.Format.jstg.json", "time-1.15", "libraries/time", "Data.Format"),
    ("time-1.15_Data.Time.Calendar.CalendarDiffDays.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.CalendarDiffDays"),
    ("time-1.15_Data.Time.Calendar.Days.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Days"),
    ("time-1.15_Data.Time.Calendar.Gregorian.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Gregorian"),
    ("time-1.15_Data.Time.Calendar.Julian.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Julian"),
    ("time-1.15_Data.Time.Calendar.JulianYearDay.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.JulianYearDay"),
    ("time-1.15_Data.Time.Calendar.Month.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Month"),
    ("time-1.15_Data.Time.Calendar.MonthDay.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.MonthDay"),
    ("time-1.15_Data.Time.Calendar.OrdinalDate.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.OrdinalDate"),
    ("time-1.15_Data.Time.Calendar.Private.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Private"),
    ("time-1.15_Data.Time.Calendar.Quarter.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Quarter"),
    ("time-1.15_Data.Time.Calendar.Types.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Types"),
    ("time-1.15_Data.Time.Calendar.Week.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.Week"),
    ("time-1.15_Data.Time.Calendar.WeekDate.jstg.json", "time-1.15", "libraries/time", "Data.Time.Calendar.WeekDate"),
    ("time-1.15_Data.Time.Clock.Internal.AbsoluteTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.AbsoluteTime"),
    ("time-1.15_Data.Time.Clock.Internal.CTimeval.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.CTimeval"),
    ("time-1.15_Data.Time.Clock.Internal.CTimespec.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.CTimespec"),
    ("time-1.15_Data.Time.Clock.Internal.DiffTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.DiffTime"),
    ("time-1.15_Data.Time.Clock.Internal.NominalDiffTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.NominalDiffTime"),
    ("time-1.15_Data.Time.Clock.Internal.POSIXTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.POSIXTime"),
    ("time-1.15_Data.Time.Clock.Internal.SystemTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.SystemTime"),
    ("time-1.15_Data.Time.Clock.Internal.UTCTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.UTCTime"),
    ("time-1.15_Data.Time.Clock.POSIX.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.POSIX"),
    ("time-1.15_Data.Time.Clock.System.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.System"),
    ("time-1.15_Data.Time.Clock.Internal.UniversalTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.UniversalTime"),
    ("time-1.15_Data.Time.Format.Format.Class.jstg.json", "time-1.15", "libraries/time", "Data.Time.Format.Format.Class"),
    ("time-1.15_Data.Time.Format.Internal.jstg.json", "time-1.15", "libraries/time", "Data.Time.Format.Internal"),
    ("time-1.15_Data.Time.Format.Locale.jstg.json", "time-1.15", "libraries/time", "Data.Time.Format.Locale"),
    ("time-1.15_Data.Time.Format.Parse.Class.jstg.json", "time-1.15", "libraries/time", "Data.Time.Format.Parse.Class"),
    ("time-1.15_Data.Time.LocalTime.Internal.TimeOfDay.jstg.json", "time-1.15", "libraries/time", "Data.Time.LocalTime.Internal.TimeOfDay"),
    ("time-1.15_Data.Time.LocalTime.Internal.TimeZone.jstg.json", "time-1.15", "libraries/time", "Data.Time.LocalTime.Internal.TimeZone"),
    # `ThreadDelay001`: `$fShowUTCTime` (the orphan
    # `instance Show UTCTime`) is defined in ZonedTime, whose
    # same-unit chain is Foreign (`getTimeZone`, used by
    # `getZonedTime`), LocalTime (`utcToLocalTime`, `$fShowLocalTime`)
    # and CalendarDiffTime (LocalTime's import). All four ride this
    # batch; their remaining imports are already spec'd above.
    ("time-1.15_Data.Time.LocalTime.Internal.ZonedTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.LocalTime.Internal.ZonedTime"),
    ("time-1.15_Data.Time.LocalTime.Internal.LocalTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.LocalTime.Internal.LocalTime"),
    ("time-1.15_Data.Time.LocalTime.Internal.Foreign.jstg.json", "time-1.15", "libraries/time", "Data.Time.LocalTime.Internal.Foreign"),
    ("time-1.15_Data.Time.LocalTime.Internal.CalendarDiffTime.jstg.json", "time-1.15", "libraries/time", "Data.Time.LocalTime.Internal.CalendarDiffTime"),
    # ThreadDelay001 and fileStatus import diffUTCTime.
    ("time-1.15_Data.Time.Clock.Internal.UTCDiff.jstg.json", "time-1.15", "libraries/time", "Data.Time.Clock.Internal.UTCDiff"),
    # directory-1.3.10.0 (out-of-tree batch, W268-03 completed): every
    # POSIX library module in the pinned tarball. `.hsc` modules
    # (Posix, C_utimensat) resolve via `_oot_module_source` and their
    # generated HsDirectoryConfig.h via `_oot_generated_includes`;
    # System.Directory.Internal.Windows is the mingw-conditional
    # sibling of Posix and is excluded on this platform. Cross-unit
    # imports (unix, filepath/os-string, time, file-io) resolve to the
    # oracle's installed `.hi` files.
    ("directory-1.3.10.0_System.Directory.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory"),
    ("directory-1.3.10.0_System.Directory.OsPath.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.OsPath"),
    ("directory-1.3.10.0_System.Directory.Internal.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.Internal"),
    ("directory-1.3.10.0_System.Directory.Internal.C_utimensat.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.Internal.C_utimensat"),
    ("directory-1.3.10.0_System.Directory.Internal.Common.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.Internal.Common"),
    ("directory-1.3.10.0_System.Directory.Internal.Config.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.Internal.Config"),
    ("directory-1.3.10.0_System.Directory.Internal.Posix.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.Internal.Posix"),
    ("directory-1.3.10.0_System.Directory.Internal.Prelude.jstg.json", "directory-1.3.10.0", "libraries/directory", "System.Directory.Internal.Prelude"),
    # file-io-0.1.5 (out-of-tree batch, tarball-backed, `-cpp` +
    # cabal_macros.h; g37-fileio45): exactly the pinned tarball's cabal
    # module set on this platform — the four exposed modules plus the
    # other-module System.File.Platform (posix/ source dir; its windows/
    # sibling is excluded here). directory's Common/Posix runtime-import
    # System.File.OsPath.Internal (missing45: `openFileWithCloseOnExec1`
    # refusals), PlatformPath.Internal same-unit-imports OsPath.Internal
    # and OsPath.Internal imports System.File.Platform, so all five ride
    # the single batch (root + posix/ `-i` dirs, OOT_EXTRA_SRC_SUBDIRS).
    # Cross-unit deps (unix, filepath/os-string>=1.5/2.0 per the oracle's
    # cabal_macros, bytestring, deepseq, base) resolve to installed `.hi`s.
    ("file-io-0.1.5_System.File.OsPath.jstg.json", "file-io-0.1.5", "libraries/file-io", "System.File.OsPath"),
    ("file-io-0.1.5_System.File.OsPath.Internal.jstg.json", "file-io-0.1.5", "libraries/file-io", "System.File.OsPath.Internal"),
    ("file-io-0.1.5_System.File.PlatformPath.jstg.json", "file-io-0.1.5", "libraries/file-io", "System.File.PlatformPath"),
    ("file-io-0.1.5_System.File.PlatformPath.Internal.jstg.json", "file-io-0.1.5", "libraries/file-io", "System.File.PlatformPath.Internal"),
    ("file-io-0.1.5_System.File.Platform.jstg.json", "file-io-0.1.5", "libraries/file-io", "System.File.Platform"),
    # unix-2.8.8.0 (out-of-tree batch, W268-03 completed): every library
    # module in the pinned tarball (53, mostly `.hsc`). Generated
    # HsUnixConfig.h/HsUnix.h resolve via `_oot_generated_includes`
    # plus the tarball `include/` dir; the batch is fail-soft
    # per-module (loudly reported) as for directory/process.
    ("unix-2.8.8.0_System.Posix.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix"),
    ("unix-2.8.8.0_System.Posix.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.ByteString"),
    ("unix-2.8.8.0_System.Posix.ByteString.FilePath.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.ByteString.FilePath"),
    ("unix-2.8.8.0_System.Posix.Directory.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Directory"),
    ("unix-2.8.8.0_System.Posix.Directory.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Directory.ByteString"),
    ("unix-2.8.8.0_System.Posix.Directory.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Directory.Common"),
    ("unix-2.8.8.0_System.Posix.Directory.Fd.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Directory.Fd"),
    ("unix-2.8.8.0_System.Posix.Directory.Internals.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Directory.Internals"),
    ("unix-2.8.8.0_System.Posix.Directory.PosixPath.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Directory.PosixPath"),
    ("unix-2.8.8.0_System.Posix.DynamicLinker.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.DynamicLinker"),
    ("unix-2.8.8.0_System.Posix.DynamicLinker.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.DynamicLinker.ByteString"),
    ("unix-2.8.8.0_System.Posix.DynamicLinker.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.DynamicLinker.Common"),
    ("unix-2.8.8.0_System.Posix.DynamicLinker.Module.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.DynamicLinker.Module"),
    ("unix-2.8.8.0_System.Posix.DynamicLinker.Module.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.DynamicLinker.Module.ByteString"),
    ("unix-2.8.8.0_System.Posix.DynamicLinker.Prim.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.DynamicLinker.Prim"),
    ("unix-2.8.8.0_System.Posix.Env.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Env"),
    ("unix-2.8.8.0_System.Posix.Env.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Env.ByteString"),
    ("unix-2.8.8.0_System.Posix.Env.Internal.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Env.Internal"),
    ("unix-2.8.8.0_System.Posix.Env.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Env.PosixString"),
    ("unix-2.8.8.0_System.Posix.Error.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Error"),
    ("unix-2.8.8.0_System.Posix.Fcntl.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Fcntl"),
    ("unix-2.8.8.0_System.Posix.Files.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Files"),
    ("unix-2.8.8.0_System.Posix.Files.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Files.ByteString"),
    ("unix-2.8.8.0_System.Posix.Files.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Files.Common"),
    ("unix-2.8.8.0_System.Posix.Files.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Files.PosixString"),
    ("unix-2.8.8.0_System.Posix.IO.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.IO"),
    ("unix-2.8.8.0_System.Posix.IO.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.IO.ByteString"),
    ("unix-2.8.8.0_System.Posix.IO.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.IO.Common"),
    ("unix-2.8.8.0_System.Posix.IO.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.IO.PosixString"),
    ("unix-2.8.8.0_System.Posix.PosixPath.FilePath.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.PosixPath.FilePath"),
    ("unix-2.8.8.0_System.Posix.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.PosixString"),
    ("unix-2.8.8.0_System.Posix.Process.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Process"),
    ("unix-2.8.8.0_System.Posix.Process.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Process.ByteString"),
    ("unix-2.8.8.0_System.Posix.Process.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Process.Common"),
    ("unix-2.8.8.0_System.Posix.Process.Internals.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Process.Internals"),
    ("unix-2.8.8.0_System.Posix.Process.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Process.PosixString"),
    ("unix-2.8.8.0_System.Posix.Resource.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Resource"),
    ("unix-2.8.8.0_System.Posix.Semaphore.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Semaphore"),
    ("unix-2.8.8.0_System.Posix.SharedMem.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.SharedMem"),
    ("unix-2.8.8.0_System.Posix.Signals.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Signals"),
    ("unix-2.8.8.0_System.Posix.Signals.Exts.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Signals.Exts"),
    ("unix-2.8.8.0_System.Posix.Temp.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Temp"),
    ("unix-2.8.8.0_System.Posix.Temp.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Temp.ByteString"),
    ("unix-2.8.8.0_System.Posix.Temp.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Temp.PosixString"),
    ("unix-2.8.8.0_System.Posix.Terminal.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Terminal"),
    ("unix-2.8.8.0_System.Posix.Terminal.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Terminal.ByteString"),
    ("unix-2.8.8.0_System.Posix.Terminal.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Terminal.Common"),
    ("unix-2.8.8.0_System.Posix.Terminal.PosixString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Terminal.PosixString"),
    ("unix-2.8.8.0_System.Posix.Time.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Time"),
    ("unix-2.8.8.0_System.Posix.Unistd.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.Unistd"),
    ("unix-2.8.8.0_System.Posix.User.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.User"),
    ("unix-2.8.8.0_System.Posix.User.ByteString.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.User.ByteString"),
    ("unix-2.8.8.0_System.Posix.User.Common.jstg.json", "unix-2.8.8.0", "libraries/unix", "System.Posix.User.Common"),
    # process-1.6.29.0 (out-of-tree batch, W268-03 completed; pinned
    # 9.14.1 boot version): every POSIX library module in the pinned
    # tarball. CommunicationHandle.Internal is `.hsc`; HsProcessConfig.h
    # resolves via `_oot_generated_includes`. Windows/JavaScript
    # siblings are platform/arch-conditional and excluded.
    ("process-1.6.29.0_System.Cmd.jstg.json", "process-1.6.29.0", "libraries/process", "System.Cmd"),
    ("process-1.6.29.0_System.Process.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process"),
    ("process-1.6.29.0_System.Process.Common.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process.Common"),
    ("process-1.6.29.0_System.Process.CommunicationHandle.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process.CommunicationHandle"),
    ("process-1.6.29.0_System.Process.CommunicationHandle.Internal.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process.CommunicationHandle.Internal"),
    ("process-1.6.29.0_System.Process.Environment.OsString.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process.Environment.OsString"),
    ("process-1.6.29.0_System.Process.Internals.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process.Internals"),
    ("process-1.6.29.0_System.Process.Posix.jstg.json", "process-1.6.29.0", "libraries/process", "System.Process.Posix"),
]


#: Modules already provided by `UpstreamTestsuiteBatchDriver`'s committed
#: default closure documents (one file each; see each directory's
#: PROVENANCE.md). The driver loads these three files explicitly before
#: scanning `<build>/testsuite-closure/`, and keys its frozen boot program
#: by module name, so a testsuite-closure document declaring any of these
#: modules appears twice and trips the driver's fail-closed `duplicate
#: boot module` refusal at startup (run_nofib P0:
#: `GHC.Internal.System.Mem` minted from CLOSURE_SPECS vs the vendored
#: `tests/weak-qual-src/closure/` document, same filename and module).
#: `ensure_testsuite_closure` therefore never emits documents for these
#: modules: specs naming them are skipped and any stale file declaring
#: them is unlinked, exactly like boot-shipped duplicates below. The
#: vendored documents stay the single provider (their T21141/performGC
#: link coverage is unchanged: the driver always loads them). The spec
#: rows themselves stay in CLOSURE_SPECS (pinned by
#: test_pixel_temurin_closure_units_triad); only emission is skipped.
#: Genuinely conflicting duplicates are still refused by the driver's
#: module check (INV-TEST-003).
DRIVER_VENDORED_CLOSURE_MODULES: frozenset[str] = frozenset({
    "GHC.Internal.Prim.Panic",
    "GHC.Internal.System.Mem",
    "GHC.Internal.Control.Monad",
})


# Note [w303 deferred closure identities]: two refused groups stay
# out of CLOSURE_SPECS until their real blockers land, and the gate
# below refuses any spec row naming them (fail closed, no stubs):
# (1) the compiler library unit ``ghc-9.14`` outside the exact
# 22-module subset in GHC_COMPILER_CLOSURE_MODULES -- the HIE/API
# tests (HieQueries, T11579, unboxedsums_unit_tests, ...) import
# ``compiler/`` modules (GHC.Types.Name, GHC.Iface.Ext.Types,
# GHC.Types.Unique, ...) whose sources need build-generated CPP
# includes (primop-*.hs-incl) absent in out-of-tree compiles, plus
# the whole compiler import graph; no pure ghc-boot subset provides
# them (ghc-boot's only refused leaf, GHC.Data.SizedSeq, is already
# spec'd above). The 22 subset modules are exempted by name only;
# any other ghc-9.14 spec row offends.
# (2) the GHC.Stats facade/defining pair -- its defining module is
# an .hsc source whose stats ccalls (getRTSStatsEnabled,
# getRTSStats) production JVM lowering refuses (closure53delta), so
# a spec would only move the refusal from "unknown import" to a
# downstream linker/lowering refusal. The GHC.RTS.Flags pair is
# *not* deferred: its getGCFlags peeks are backed by the symbolic
# GCFlags production-lowering lane, its pair is spec'd and canary'd above, and
# the remaining RTSFlags getters stay refused bindings there.
# GHC.Internal.InfoProv is *not* deferred: its pair is spec'd and
# canary'd above and its Types dependency is boot-covered.
DEFERRED_CLOSURE_UNITS: frozenset[str] = frozenset({"ghc-9.14"})
DEFERRED_CLOSURE_MODULES: frozenset[tuple[str, str]] = frozenset({
    ("base-4.22.0.0", "GHC.Stats"),
    ("ghc-internal", "GHC.Internal.Stats"),
})


def deferred_closure_offenders(specs=None) -> list:
    """Spec rows naming a deferred unit/module identity (fail-closed).

    Defaults to the real ``CLOSURE_SPECS`` (must stay empty); tests
    pass synthetic rows to prove the gate fires. A lone Stats facade
    or defining module offends on its own -- pairing cannot launder
    an unsupported ccall lowering. A ghc-9.14 row offends unless its
    module is in ``GHC_COMPILER_CLOSURE_MODULES`` (the exact subset).
    """
    rows = CLOSURE_SPECS if specs is None else specs
    return [s for s in rows
            if (s[1] in DEFERRED_CLOSURE_UNITS
                and not (s[1] == GHC_COMPILER_UNIT
                         and s[3] in GHC_COMPILER_CLOSURE_MODULES))
            or (s[3] in GHC_COMPILER_GENERATED_DEPENDENCIES
                and not (s[1] == GHC_COMPILER_UNIT
                         and s[3] in GHC_COMPILER_CLOSURE_MODULES
                         and s[3] in SLICED_CLOSURE_SEEDS))
            or (s[3] in GHC_BOOT_GENERATED_MODULES and s[1] != GHC_BOOT_UNIT)
            or (s[1], s[3]) in DEFERRED_CLOSURE_MODULES]


def expected_unified_docs(boot_names: set[str]) -> set[str]:
    """Actual closure file names the unified (``exe-ghc``) route must produce.

    ``boot_names`` are raw bootstrap module names (e.g.
    ``GHC.Internal.Types``), not file names. Returns the
    ``CLOSURE_SPECS`` file names whose module is neither in
    ``boot_names`` (already shipped by the bootstrap documents) nor
    in ``DRIVER_VENDORED_CLOSURE_MODULES`` (loaded by the driver from
    its committed vendored documents, never emitted here).
    """
    excluded = set(boot_names) | set(DRIVER_VENDORED_CLOSURE_MODULES)
    return {spec[0] for spec in CLOSURE_SPECS if spec[3] not in excluded}


# Capture and archive admission must agree on the unified reader's ABI.
EXE_ACCEPTED_JSTG_VERSIONS = ("2.2-draft", "2.3-draft")

_SPEC_MODULE_BY_FILE: dict[str, str] = {spec[0]: spec[3] for spec in CLOSURE_SPECS}
_SPEC_UNIT_BY_FILE: dict[str, str] = {spec[0]: spec[1] for spec in CLOSURE_SPECS}


def _boot_doc_dirs(build_dir: Path) -> tuple[Path, ...]:
    """Every directory that may hold bootstrap ``.jstg.json`` documents.

    Single source for both ``ensure_testsuite_closure`` (which excludes
    boot-shipped modules from the closure) and ``check_closure_agrees``
    (which indexes boot documents for the hash-agreement pass), so a
    boot tree under ``demo-bootlib`` is never invisible to either.

    An explicitly nonempty ``$GHC_JVM_BOOT_DOCS_DIR`` (the production
    boot capture exported by the bootstrap) is the ONLY boot-docs
    directory, exactly as ``resolve_boot_docs_exe`` in
    ``build_testsuite_closure_jar.py`` treats it: stale legacy trees
    and indexes under ``build_dir`` are never borrowed. A set-but-
    missing/empty override raises ``ValueError`` naming it instead of
    silently borrowing another tree's documents. Unset/empty keeps
    the legacy ``build_dir`` search unchanged.
    """
    override = os.environ.get("GHC_JVM_BOOT_DOCS_DIR", "")
    if override:
        docs_dir = Path(override)
        try:
            has_docs = docs_dir.is_dir() and any(
                docs_dir.glob("*.jstg.json"))
        except OSError:
            has_docs = False
        if not has_docs:
            raise ValueError(
                f"GHC_JVM_BOOT_DOCS_DIR={override} holds no *.jstg.json "
                "documents; refusing to borrow boot documents from "
                "another tree")
        return (docs_dir,)
    return (
        build_dir / "boot-archive" / "docs",
        build_dir / "demo-bootlib" / "docs",
        build_dir / "boot-receipt-prefix" / "share" / "ghc-jvm" / "docs",
    )


def _unified_doc_header_error(doc: object,
                              expected_name: str | None = None,
                              expected_unit: str | None = None) -> str | None:
    """Validate a unified-lane document header; ``None`` when admissible.

    Real ``exe:ghc`` documents carry ``version``/``format`` at the top,
    ``module`` as ``{"name": M, "unit": U}``, a ``bindings`` list and
    ``interface.hash``. ``expected_name`` (the spec module) must match
    ``module.name`` exactly when given; ``module.unit`` need only be a
    nonempty string (no unit-prefix requirement).
    """
    if not isinstance(doc, dict):
        return "document is not a JSON object"
    version = doc.get("version")
    if not isinstance(version, str) or version not in EXE_ACCEPTED_JSTG_VERSIONS:
        return "unsupported version %r" % (version,)
    if doc.get("format") != "jstg":
        return "format is not 'jstg'"
    mod = doc.get("module")
    if not isinstance(mod, dict):
        return "module is not an object"
    name = mod.get("name")
    if not isinstance(name, str) or not name:
        return "module.name is missing"
    if expected_name is not None and name != expected_name:
        return "module.name %s != expected %s" % (name, expected_name)
    unit = mod.get("unit")
    if not isinstance(unit, str) or not unit:
        return "module.unit is missing"
    # Note [9.14.1 exact unit IDs]: when an exact expected unit is
    # given (the 9.14.1 profile map), the declared unit must equal it
    # exactly -- a bare 9.14.0 unit in a .1 tree is stale, not close.
    if expected_unit is not None and unit != expected_unit:
        return "module.unit %s != expected %s" % (unit, expected_unit)
    if not isinstance(doc.get("bindings"), list):
        return "bindings is not a list"
    iface = doc.get("interface")
    if not isinstance(iface, dict):
        return "interface is not an object"
    digest = iface.get("hash")
    if not isinstance(digest, str) or not digest:
        return "interface.hash is missing"
    return None


def _valid_unified_doc(path: Path, expected_name: str | None = None,
                       expected_unit: str | None = None) -> bool:
    """True when ``path`` parses to a document with an admissible header."""
    try:
        doc = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return False
    return _unified_doc_header_error(
        doc, expected_name, expected_unit) is None


def _missing_closure_docs(closure_dir: Path, names: set[str],
                          unit_map: dict[str, str] | None = None) -> list[str]:
    """Sorted expected documents absent or header-invalid in ``closure_dir``.

    Presence alone is not enough on the unified lane: a truncated or
    wrong-module document must count as missing so it can never hide
    behind a matching stamp or pass the pre-stamp gate. Under the
    9.14.1 profile (``unit_map`` given) a document whose declared
    ``module.unit`` is not the exact mapped registration id likewise
    counts as missing, so a bare-unit .0 document can never satisfy a
    .1 tree (and vice versa via the selected-libdir stamp).
    """
    def _expected_unit(name: str) -> str | None:
        if unit_map is None:
            return None
        spec_unit = _SPEC_UNIT_BY_FILE.get(name)
        return unit_map.get(spec_unit) if spec_unit else None

    return sorted(name for name in names
                  if not _valid_unified_doc(
                      closure_dir / name, _SPEC_MODULE_BY_FILE.get(name),
                      _expected_unit(name)))


def _doc_module_name(doc: object) -> str | None:
    """Extract the module name from a `.jstg.json` document.

    Frontend-emitted documents nest it as ``{"module": {"name": M, ...}}``.
    """
    if not isinstance(doc, dict):
        return None
    mod = doc.get("module")
    if isinstance(mod, dict):
        name = mod.get("name")
        return name if isinstance(name, str) else None
    return mod if isinstance(mod, str) else None


def check_closure_agrees(build: Path | None = None) -> list[str]:
    """Mirror `Main.agree` over boot + testsuite-closure documents.

    Indexes `interface.hash` by module name across every boot-docs
    directory in `_boot_doc_dirs(build)` and `<build>/testsuite-closure`, then
    reports every same-unit `interface.imports` entry whose recorded hash
    disagrees with the referenced module's document (the compiler's
    deliberate "compiled against another version" refusal). Read-only:
    documents are never rewritten — a stale closure document is rebuilt
    from source, never hash-edited. Returns the mismatch descriptions
    (empty when the program agrees). A refused explicit
    ``$GHC_JVM_BOOT_DOCS_DIR`` (see :func:`_boot_doc_dirs`) is returned
    as the single mismatch description naming it, not raised.
    """
    build_dir = (build if build is not None else (ROOT / ".build")).resolve()
    closure = build_dir / "testsuite-closure"
    try:
        boot_dirs = _boot_doc_dirs(build_dir)
    except ValueError as exc:
        # This seam returns mismatch descriptions, never raises: a
        # refused explicit boot-docs dir is reported as its one
        # explicit mismatch so callers keep the list contract.
        return [str(exc)]
    # See Note [B3 Python Tooling Perf]: single pass over both document
    # trees. Each file is read and parsed once; the parsed
    # (name, unit, digest, imports) rows feed the hash index and then the
    # agreement check, instead of walking and re-parsing every file twice.
    parsed: list[tuple[str | None, str | None, str | None, object]] = []
    hashes: dict[str, tuple[str | None, str]] = {}
    for directory in (*boot_dirs, closure):
        if not directory.is_dir():
            continue
        for path in sorted(directory.glob("*.jstg.json")):
            try:
                doc = json.loads(path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                continue
            if not isinstance(doc, dict):
                continue
            name = _doc_module_name(doc)
            mod = doc.get("module")
            unit = None
            if isinstance(mod, dict):
                mod_unit = mod.get("unit")
                unit = mod_unit if isinstance(mod_unit, str) else None
            if unit is None and isinstance(doc.get("unit"), str):
                unit = doc["unit"]
            iface = doc.get("interface")
            digest = iface.get("hash") if isinstance(iface, dict) else None
            imports = iface.get("imports") if isinstance(iface, dict) else None
            if isinstance(name, str) and isinstance(digest, str):
                hashes[name] = (unit, digest)
            parsed.append((name, unit, digest, imports))
    mismatches: list[str] = []
    for name, unit, _digest, imports in parsed:
        if not isinstance(imports, list):
            continue
        for imp in imports:
            if not isinstance(imp, dict):
                continue
            dep = imp.get("module")
            recorded = imp.get("hash")
            if not isinstance(dep, str) or not isinstance(recorded, str):
                continue
            target = hashes.get(dep)
            if target is None:
                continue
            dep_unit, dep_hash = target
            if dep_unit == unit and dep_hash != recorded:
                mismatches.append(
                    f"{name}: compiled against another version of module"
                    f" {dep} (records {recorded}, document has {dep_hash})"
                )
    return mismatches


def ensure_testsuite_closure(build: Path | None = None,
                             backend_driver: str | None = None,
                             exe_ghc: Path | None = None) -> Path:
    """Ensure all closure `.jstg.json` files exist in `<build>/testsuite-closure`.

    ``backend_driver`` (see Note [w298 backend driver]) binds the
    INV-COMP-008 stamp under ``exe-ghc`` to the stage1 ``exe:ghc``
    alone, which is both the document producer
    (``--ghc-libdir <pinned> --jstg-out <stage>``, see
    Note [closure68 unified producer]) and the downstream jar backend;
    the legacy bootstrap ``ghc-jvm-frontend`` is never required or
    invoked on this route. A rebuild whose unified producer, pinned
    libdir or pinned source is unavailable fails closed under
    ``exe-ghc``; a valid prebuilt tree (fresh unified stamp matches,
    nothing to rebuild) stays a no-op without the producer being
    invoked. ``java-compiler`` never reaches this body:
    :func:`resolve_backend_driver` refuses it (retired) and otherwise
    returns only ``exe-ghc``, defaulting to ``exe-ghc`` even when no
    stage1 binary resolves -- a missing exe then fails closed only at
    the rebuild preflight below, never by falling back to a Java lane.
    """
    driver = resolve_backend_driver(backend_driver, exe=exe_ghc)
    build_dir = (build if build is not None else (ROOT / ".build")).resolve()
    closure_dir = build_dir / "testsuite-closure"
    closure_dir.mkdir(parents=True, exist_ok=True)
    # See Note [B3 Python Tooling Perf]: one directory walk collects
    # both the boot-doc file names and their declared modules, instead
    # of walking (and re-parsing) the boot-docs tree twice.
    boot_doc_names: set[str] = set()
    boot_modules: set[str] = set()
    # Resolved once: a bad explicit override raises ValueError here
    # (this seam's refusal contract), and the legacy indexes below are
    # consulted only on the no-override lane.
    boot_dirs = _boot_doc_dirs(build_dir)
    _explicit_boot_docs = bool(os.environ.get("GHC_JVM_BOOT_DOCS_DIR", ""))
    for docs_cand in boot_dirs:
        if docs_cand.is_dir():
            for p in docs_cand.iterdir():
                if not p.name.endswith(".jstg.json"):
                    continue
                boot_doc_names.add(p.name)
                try:
                    doc = json.loads(p.read_text(encoding="utf-8"))
                except (OSError, ValueError):
                    doc = None
                name = _doc_module_name(doc) if doc is not None else None
                if driver == "exe-ghc" and (
                        name == "GHC.Internal.Conc.Sync" or
                        p.name == "GHC.Internal.Conc.Sync.jstg.json"):
                    _check_sync_definitions(doc)
                # An unparseable/unreadable boot document still names its
                # module by file stem (true for every real boot doc):
                # excluding the spec here keeps it rebuildable instead
                # of permanently missing from `expected_unified_docs`.
                boot_modules.add(name if isinstance(name, str) and name
                                 else p.name[:-len(".jstg.json")])
    # Stale legacy indexes name boot modules the explicit capture may
    # not ship; honouring them here would exclude (and unlink) modules
    # the explicit docs never provided, so they are ignored entirely
    # whenever GHC_JVM_BOOT_DOCS_DIR is explicitly set.
    _legacy_boot_indexes = () if _explicit_boot_docs else (
        build_dir / "boot-archive" / "bootlib.index.json",
        build_dir / "demo-bootlib" / "bootlib.index.json",
        build_dir / "boot-receipt-prefix" / "share" / "ghc-jvm" / "bootlib.index.json",
    )
    for idx_cand in _legacy_boot_indexes:
        if not idx_cand.is_file():
            continue
        try:
            idx_data = json.loads(idx_cand.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        for row in idx_data.get("docs", []) if isinstance(idx_data, dict) else []:
            if not isinstance(row, dict):
                continue
            rel = row.get("path")
            if not isinstance(rel, str) or not rel.endswith(".jstg.json"):
                continue
            fname = rel.rsplit("/", 1)[-1]
            boot_doc_names.add(fname)
            boot_modules.add(fname[:-len(".jstg.json")])
    for dup_name in boot_doc_names:
        dup = closure_dir / dup_name
        if dup.is_file():
            try:
                dup.unlink()
            except OSError:
                pass
    # Module-level duplicates: the closure carries some documents under
    # versioned file names (e.g. base-4.22.0.0_Data.Char.jstg.json) whose
    # module is also shipped in the boot docs (Data.Char.jstg.json). The
    # batch driver keys the frozen boot program by module and fatals on
    # duplicates, so these must be unlinked and never rebuilt, exactly
    # like the same-filename duplicates above.
    # Modules the batch driver already loads from its committed vendored
    # documents must never be emitted here either (same duplicate-module
    # startup refusal as boot-shipped modules; see
    # DRIVER_VENDORED_CLOSURE_MODULES). Stale files are matched by
    # declared module, not just spec filename, so a renamed leftover
    # cannot linger either.
    reserved_modules = set(boot_modules) | set(DRIVER_VENDORED_CLOSURE_MODULES)
    for spec in CLOSURE_SPECS:
        if spec[3] in reserved_modules and spec[0] not in boot_doc_names:
            dup = closure_dir / spec[0]
            if dup.is_file():
                try:
                    dup.unlink()
                except OSError:
                    pass
    if closure_dir.is_dir():
        for path in sorted(closure_dir.glob("*.jstg.json")):
            if path.name in boot_doc_names:
                continue
            try:
                doc = json.loads(path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                continue
            if _doc_module_name(doc) in reserved_modules:
                try:
                    path.unlink()
                except OSError:
                    pass
    # A matching producer fingerprint alone cannot detect an edited body.
    # Treat changed bytes like a missing document so the normal batch-unit
    # rebuild also regenerates its companions. A missing manifest invalidates
    # the whole set, even during a partial retry.
    manifest = _read_documents_manifest(closure_dir) if driver == "exe-ghc" else None
    # Note [9.14.1 exact unit IDs]: resolve the producer profile once,
    # before any acceptance/stamp decision, so --ghc-libdir, the exact
    # unit map, emitted-document acceptance and the producer stamp all
    # agree on one selected libdir. A 9.14.1 exe with no matching
    # libdir, or any exact-registration mismatch, fails closed here
    # (ValueError) before the stamp is touched; the legacy profile
    # (9.14.0/absent exe) keeps the pinned libdir and no map; a supplied
    # exe with no proper --numeric-version answer refuses above.
    _profile_exe = resolve_exe_ghc(explicit=str(exe_ghc) if exe_ghc else None) \
        if driver == "exe-ghc" else None
    if driver == "exe-ghc":
        _unified_libdir, _is_9141 = resolve_producer_profile(_profile_exe)
        _unit_map: dict[str, str] | None = (
            exact_unit_map(_unified_libdir, is_9141=True)
            if _is_9141 else None)
    else:
        _unified_libdir, _is_9141, _unit_map = _pinned_ghc_libdir(), False, None
    # Note [9.14.1 process source]: under the .1 profile process is
    # built from the validated pinned 1.6.26.1 raw source (fail closed
    # here when unmatched), never from the .0 1.6.29.0 tarball/pinned
    # tree; the .0 profile keeps its recipe and root unchanged.
    _process_9141_root: Path | None = (
        _validate_pinned_9141_process_source() if _is_9141 else None)

    def _this_unit(unit_id: str) -> str:
        """Exact producer unit id for a spec unit (legacy: itself)."""
        return _unit_map.get(unit_id, unit_id) if _unit_map else unit_id

    def _spec_doc_ok(spec: tuple[str, str, str, str]) -> bool:
        path = closure_dir / spec[0]
        if driver != "exe-ghc":
            return path.is_file()
        expected_unit = _this_unit(spec[1]) if _unit_map else None
        return (manifest is not None and spec[0] in manifest
                and manifest[spec[0]] == _file_digest_or_none(path)
                and _valid_unified_doc(path, spec[3], expected_unit))

    missing = [
        spec for spec in CLOSURE_SPECS
        if spec[0] not in boot_doc_names
        and spec[3] not in reserved_modules
        and not _spec_doc_ok(spec)
    ]
    # Batched units rebuild as a WHOLE unit when any spec is missing or
    # any required-content marker is absent: a partial batch would record
    # same-unit interface hashes against the installed `.hi` files,
    # disagreeing with the sibling documents already on disk (refused by
    # Main.agree at driver startup). Non-batch units still build per
    # module, exactly as before.
    rebuild_units = _batch_rebuild_units(
        missing, _stale_batch_units(closure_dir)
    )
    rebuild_specs = [
        spec for spec in CLOSURE_SPECS
        if spec[1] in rebuild_units and spec[0] not in boot_doc_names
        and spec[3] not in reserved_modules
    ]
    # See Note [B3 Python Tooling Perf]: O(1) set membership for the
    # missing-vs-rebuild partition (was a quadratic ``in <list>`` scan).
    rebuild_spec_set = set(rebuild_specs)
    work = [spec for spec in missing if spec not in rebuild_spec_set]
    # INV-COMP-008: a frontend ABI bump (or recipe change in this file)
    # invalidates present-but-stale documents; mere presence must not
    # suppress the rebuild. Unstamped legacy trees rebuild once and
    # are stamped after the build below.
    # _unified_libdir resolved once with the profile above.
    # Defer the missing-exe refusal to the real compiler need below
    # (closeboot88): resolve without requiring, so a warm
    # stamp-matching tree (exe present, fingerprint computable) or a
    # tree needing no rebuild still skips here -- while a missing exe
    # yields no computable fingerprint, never matches the stamp, and
    # fails closed in the rebuild preflight, never on a Java fallback.
    _exe_fp = _profile_exe
    # INV-COMP-008 stamp gate. exe-ghc: the fresh unified-producer
    # fingerprint (exe bytes + libdir + recipe) is the ONLY accepted
    # identity -- an old dual-provider/single-provider stamp, a missing
    # stamp, or an uncomputable fingerprint (absent exe/libdir) never
    # matches and forces a whole-tree rebuild, which then fails closed
    # in the preflight below when the producer is unavailable.
    # The non-exe-ghc branch below is unreachable from production
    # (resolve_backend_driver returns only ``exe-ghc`` or refuses);
    # it is preserved verbatim for existing independent test callers.
    if driver == "exe-ghc":
        built_fingerprint = unified_producer_fingerprint(
            _exe_fp, _unified_libdir)
        _stamp_ok = manifest is not None and frontend_stamp_matches(closure_dir, built_fingerprint)
    else:
        frontend = _resolve_bootstrap_frontend(build_dir)
        built_fingerprint = frontend_fingerprint(frontend)
        _stamp_ok = built_fingerprint is None or frontend_stamp_matches(
            closure_dir, built_fingerprint)
    if not _stamp_ok:
        rebuild_specs = [
            spec for spec in CLOSURE_SPECS
            if spec[0] not in boot_doc_names
            and spec[3] not in reserved_modules
        ]
        work = []
    if not work and not rebuild_specs:
        if driver == "exe-ghc":
            _missing_now = _missing_closure_docs(
                closure_dir, expected_unified_docs(boot_modules), _unit_map)
            if _missing_now:
                raise ValueError(
                    "incomplete unified generation in testsuite closure: "
                    "%d expected document(s) missing (%s); frontend stamp "
                    "withheld, partial documents retained"
                    % (len(_missing_now), ", ".join(_missing_now[:10])))
        return closure_dir

    # Document producer: exe:ghc itself on the unified route (never
    # the legacy bootstrap frontend). The non-exe-ghc branch below is
    # unreachable from production (see the stamp gate above).
    if driver == "exe-ghc":
        frontend = _exe_fp
        # Missing/stale preflight: a rebuild is required (the stamp
        # gate above forces one for any non-unified tree) but the
        # unified producer, its pinned libdir or the pinned sources
        # are unavailable. Fail closed instead of silently returning
        # a stale/missing tree as ready.
        _unavail = []
        if frontend is None or not Path(frontend).is_file():
            _unavail.append(
                "stage1 exe:ghc unified producer (looked at %s)" % frontend)
        if not _unified_libdir.is_dir():
            _unavail.append(
                "pinned GHC libdir for --ghc-libdir (%s)" % _unified_libdir)
        if not PINNED_SOURCE.is_dir():
            _unavail.append("pinned GHC source tree (%s)" % PINNED_SOURCE)
        if _unavail:
            raise ValueError(
                "backend-driver=exe-ghc rebuild required but unified "
                "document producer unavailable: " + "; ".join(_unavail))
    elif not frontend.is_file() or not PINNED_SOURCE.is_dir():
        # Unreachable from production (driver is always exe-ghc, whose
        # unavailable-producer preflight above fails closed instead);
        # preserved verbatim for existing independent test callers.
        return closure_dir

    if driver == "exe-ghc":
        # Remove the stale stamp before rebuilding so a failed or
        # partial rebuild never leaves a valid-looking stamp over
        # partial documents. Partial documents/evidence already on
        # disk are preserved untouched. Never start writing if an old
        # receipt cannot be invalidated.
        try:
            (closure_dir / FRONTEND_STAMP_NAME).unlink(missing_ok=True)
            (closure_dir / FRONTEND_DOCUMENTS_NAME).unlink(missing_ok=True)
        except OSError as exc:
            raise ValueError(f"cannot invalidate testsuite closure stamp: {exc}") from exc

    with tempfile.TemporaryDirectory(prefix="ghc-jvm-closure-") as tmp:
        tmp_path = Path(tmp)
        # Fresh staging directory per producer invocation: a leftover
        # document from a failed invocation must never be mistaken
        # for output of a later (retry) invocation that emitted none.
        _stage_seq = [0]

        def _new_stage() -> Path:
            _stage_seq[0] += 1
            stage_dir = tmp_path / ("out-%d" % _stage_seq[0])
            stage_dir.mkdir(parents=True, exist_ok=True)
            return stage_dir

        obj_dir = tmp_path / "obj"
        obj_dir.mkdir(parents=True, exist_ok=True)

        # Unified producer argv prefix (Note [closure68 unified
        # producer]): ``exe:ghc --ghc-libdir <pinned> --jstg-out
        # <stage>`` for every recipe on the exe-ghc route (the only
        # production route; a non-exe-ghc driver is refused above, so
        # the empty prefix here is unreachable in production).
        _producer_libdir = (["--ghc-libdir", str(_unified_libdir.absolute())]
                            if driver == "exe-ghc" else [])

        def _run_producer(argv: list[str], timeout: int, *,
                          cwd: Path | None = None) -> None:
            # Unified lane: a producer refusal is an incomplete
            # generation and fails closed as ValueError (partial
            # documents retained, stamp already removed above). The
            # non-exe-ghc propagation below is unreachable in
            # production (driver is always exe-ghc).
            try:
                subprocess.run(argv, check=True, capture_output=True,
                               text=True, timeout=timeout, cwd=cwd)
            except subprocess.CalledProcessError as exc:
                if driver == "exe-ghc":
                    detail = ((exc.stderr or "") + (exc.stdout or ""))[-2000:]
                    raise ValueError(
                        "incomplete unified generation in testsuite "
                        "closure: unified producer refused (%s, exit %s); "
                        "partial documents retained, frontend stamp "
                        "withheld%s" % (argv[0], exc.returncode,
                                       ("; producer output: " + detail)
                                       if detail else "")) from exc
                raise
            except subprocess.TimeoutExpired as exc:
                if driver == "exe-ghc":
                    raise ValueError(
                        "incomplete unified generation in testsuite "
                        "closure: unified producer timed out (%s, after "
                        "%ss); partial documents retained, frontend stamp "
                        "withheld" % (argv[0], exc.timeout)) from exc
                raise

        # Batch-retry refusal types: unified refusals arrive as
        # ValueError from _run_producer (the non-exe-ghc tuple below
        # is unreachable in production: driver is always exe-ghc).
        _producer_refusals = ((subprocess.CalledProcessError, ValueError,
                                subprocess.TimeoutExpired)
                              if driver == "exe-ghc"
                              else (subprocess.CalledProcessError,))
        # Refusals converted to per-spec `skipped` diagnostics (never
        # aborting the remaining recipes) on the unified lane (the
        # only production lane).
        _skip_refusals = _producer_refusals if driver == "exe-ghc" else ()

        # A whole-unit rebuild may leave valid siblings on disk from a
        # previous invocation. Only fresh output can satisfy this batch.
        accepted: set[str] = set()

        def _accept_emitted(emitted: Path, out_name: str, unit_id: str,
                            mod_name: str) -> None:
            # Missing output is a skipped spec, never a crash; invalid
            # unified output is likewise skipped and never moved over
            # an existing closure document.
            if not emitted.is_file():
                skipped.append(
                    "%s (%s): frontend emitted no document"
                    % (out_name, unit_id))
                return
            if driver == "exe-ghc":
                try:
                    doc = json.loads(emitted.read_text(encoding="utf-8"))
                except (OSError, ValueError):
                    err = "unparseable JSON"
                else:
                    err = _unified_doc_header_error(
                        doc, mod_name,
                        _this_unit(unit_id) if _unit_map else None)
                if err is not None:
                    skipped.append(
                        "%s (%s): frontend emitted invalid document (%s)"
                        % (out_name, unit_id, err))
                    return
                # Sliced specs (SLICED_CLOSURE_SEEDS): prune the
                # producer document to its genuine reachable-bind
                # closure before it moves; a refusal here skips the
                # spec fail-closed instead of emitting a document
                # archive lowering would refuse whole-module.
                seeds = SLICED_CLOSURE_SEEDS.get(mod_name)
                if seeds is not None:
                    sliced = _slice_reachable_bindings(doc, seeds)
                    if sliced is None:
                        skipped.append(
                            "%s (%s): sliced document refused "
                            "(missing seed or malformed bindings)"
                            % (out_name, unit_id))
                        return
                    emitted.write_text(
                        json.dumps(sliced, separators=(",", ":"),
                                   sort_keys=True),
                        encoding="utf-8")
            shutil.move(str(emitted), str(closure_dir / out_name))
            accepted.add(out_name)

        def _retry_still_missing(items, build_one) -> None:
            # Exit-0-partial batches: retry each still-missing/invalid
            # spec once per module (unified lane). A successful retry
            # clears that spec's earlier skipped entries; a refusal
            # records an honest per-spec diagnostic.
            if driver != "exe-ghc":
                return
            for out_name, unit_id, mod_name, spec in items:
                if out_name in accepted:
                    continue
                try:
                    build_one(spec)
                except _producer_refusals:
                    skipped.append(
                        "%s (%s): frontend refused %s"
                        % (out_name, unit_id, mod_name))
                    print("build_testsuite_closure: skipped %s (%s): "
                          "frontend refused %s"
                          % (out_name, unit_id, mod_name), file=sys.stderr)
                    continue
                if out_name in accepted:
                    skipped[:] = [s for s in skipped
                                  if s.split(" ", 1)[0] != out_name]

        # Per-package default flags: module-level `_plain_flags` (base
        # and ghc-heap default to NoImplicitPrelude).
        def _build_plain(out_name: str, unit_id: str, src_root: Path, hs_path: Path, mod_name: str) -> None:
            # -O1 matches the .build/boot-archive/docs profile (and the
            # upstream .hi files test Mains are compiled against): -O0
            # documents lack the specializations (-O1 workers such as
            # GHC.TypeNats.Experimental.$s^_$spowImpl) that test programs
            # reference, failing admission with "program binding not found".
            stage_dir = _new_stage()
            argv = [
                str(frontend),
                *_producer_libdir,
                "--jstg-out", str(stage_dir),
                *_oot_opt_flags(unit_id, is_9141=_is_9141),
                "-no-link",
                "-this-unit-id", _this_unit(unit_id),
                *_plain_flags(unit_id),
                f"-i{src_root}",
                f"-I{src_root}/include",
                "-outputdir", str(obj_dir),
                str(hs_path),
            ]
            _run_producer(argv, timeout=300)
            _accept_emitted(stage_dir / f"{mod_name}.jstg.json",
                            out_name, unit_id, mod_name)

        def _build_oot_batch(
            unit_id: str, batch: list[tuple[str, str, Path, str]],
            gen_specs: list[tuple[str, str, Path, str]] | None = None,
        ) -> None:
            # One frontend invocation for a whole out-of-tree unit: GHC
            # orders the batch's same-unit dependencies internally, so the
            # recorded same-unit interface hashes are the freshly built
            # documents' own hashes by construction. Cross-unit imports
            # resolve to the installed `.hi` files, as for in-tree specs.
            # The optimization level mirrors the package's own library
            # build (OOT_OPT_FLAGS), so the documents contain the same
            # workers and specializations `-O1` clients reference.
            # Batch tuples carry the package root; the module tree may live
            # under `src/` (see OOT_SRC_SUBDIR).
            # One `-i` per distinct holding directory: split-layout units
            # (file-io root + `posix/`) need every base on the search path
            # or same-unit imports across the split refuse; single-dir
            # units dedup to exactly the historical one `-i`.
            mod_dirs: list[str] = []
            seen_dirs: set[str] = set()
            for _o, _u, _root, _mod in batch:
                _d = str(_oot_module_dir(_root, unit_id, _mod))
                if _d not in seen_dirs:
                    seen_dirs.add(_d); mod_dirs.append(_d)
            # `MIN_VERSION_<dep>` CPP units (OOT_CABAL_MACROS_UNITS):
            # force-include the package's generated cabal_macros.h.
            macros_flags: list[str] = []
            if unit_id in OOT_CABAL_MACROS_UNITS:
                _macros = _unit_cabal_macros(unit_id)
                if _macros is None:
                    raise ValueError(
                        "build_testsuite_closure: %s needs cabal_macros.h "
                        "from the pinned oracle (MIN_VERSION CPP); none "
                        "resolves under _oot_generated_includes" % unit_id)
                macros_flags = ["-optP-include", "-optP" + str(_macros)]
            # See Note [B3 Python Tooling Perf]: O(1) ``seen`` set backs
            # the ordered dedup (was ``inc not in <list>`` per candidate).
            inc_dirs: list[str] = []
            seen_incs: set[str] = set()
            for _out_name, _unit, pkg_root, mod_name in batch:
                for inc in _oot_include_dirs(pkg_root, unit_id, mod_name):
                    if inc not in seen_incs:
                        seen_incs.add(inc)
                        inc_dirs.append(inc)
            for inc in _oot_generated_includes(unit_id):
                if inc not in seen_incs:
                    seen_incs.add(inc); inc_dirs.append(inc)
            targets = []
            # See Note [Source locations in preprocessed library modules].
            # Each batch and per-module retry gets a fresh generation
            # directory. A refused sibling cannot be picked up by -i.
            try:
                gen_root = Path(tempfile.mkdtemp(prefix="hsc-gen-", dir=tmp_path))
            except OSError as exc:
                raise ValueError(f"cannot create hsc2hs staging directory: {exc}") from exc
            hsc2hs = _find_hsc2hs() if unit_id in OOT_HSC_UNITS else None
            template = _hsc_template()
            # See Note [hsc retry salvage]: this invocation requires
            # exactly its `batch` targets. A full batch therefore
            # fails closed on any sibling, while a per-module retry
            # (`batch=[spec]`, `gen_specs=batch`) skips a different
            # optional sibling so its independent target can generate.
            _preprocess_hsc_modules(
                gen_specs or batch, unit_id=unit_id, gen_root=gen_root,
                hsc2hs=hsc2hs, template=template, inc_dirs=inc_dirs,
                required_mods={mod for _o, _u, _r, mod in batch})
            for _out_name, _unit, pkg_root, mod_name in batch:
                src = _oot_module_source(pkg_root, unit_id, mod_name)
                if src is not None and src.suffix == ".hsc":
                    gen = gen_root / (mod_name.replace(".", "/") + ".hs")
                    if gen.is_file():
                        targets.append(str(gen))
                else:
                    targets.append(str(src) if src is not None else str(
                        _oot_module_dir(pkg_root, unit_id, mod_name)
                        / (mod_name.replace(".", "/") + ".hs")))
            stage_dir = _new_stage()
            argv = [
                str(frontend),
                *_producer_libdir,
                "--jstg-out", str(stage_dir),
                *_oot_opt_flags(unit_id, is_9141=_is_9141),
                "-no-link",
                "-this-unit-id", _this_unit(unit_id),
                *_plain_flags(unit_id),
                *OOT_EXTRA_FLAGS.get(unit_id, []),
                f"-i{gen_root}",
                *[f"-i{d}" for d in mod_dirs],
                *macros_flags,
                *[f"-I{inc}" for inc in inc_dirs],
                "-outputdir", str(obj_dir),
                *targets,
            ]
            try:
                _run_producer(argv, timeout=600)
            except (subprocess.CalledProcessError, ValueError) as exc:
                detail = ((getattr(exc, "stderr", None) or "")
                          + (getattr(exc, "stdout", None) or ""))[-2000:]
                if detail:
                    print("build_testsuite_closure: %s frontend refusal:\n%s"
                          % (unit_id, detail), file=sys.stderr)
                raise
            for out_name, _unit, _src_root, mod_name in batch:
                _accept_emitted(stage_dir / f"{mod_name}.jstg.json",
                                out_name, _unit, mod_name)

        def _build_in_tree_batch(
            unit_id: str, batch: list[tuple[str, str, Path, str]]
        ) -> None:
            # One frontend invocation for a whole in-tree unit (ghc-boot /
            # ghc-boot-th): same-unit interface hashes are self-consistent
            # by construction. Cross-unit imports resolve to the installed
            # -O1 `.hi` files. -O1 matches the boot profile throughout.
            src_dir = batch[0][2]
            if unit_id == TH_UNIT:
                # A vendored spec may head the batch; normalize to the
                # package root so every target resolves from one root.
                src_dir = _th_pkg_root(src_dir)
            targets = []
            for _out_name, _unit, _src, mod_name in batch:
                src = _in_tree_module_source(unit_id, src_dir, mod_name)
                if src is None:
                    # heap51 fail-closed: a missing derived `.hs` must
                    # refuse loudly (per-module retry records it as
                    # skipped and the stamp gate withholds the stamp),
                    # never fall back to the unreadable `.hsc` or stamp
                    # a partial batch as valid.
                    gen_dir = (
                        _ghc_heap_generated_build_dir()
                        if unit_id == GHC_HEAP_UNIT else
                        _ghc_boot_generated_build_dir()
                        if unit_id == GHC_BOOT_UNIT else
                        _ghc_compiler_global_autogen_dir()
                        if unit_id == GHC_COMPILER_UNIT else src_dir)
                    detail = (
                        "%s generated source missing for %s under %s"
                        % (unit_id, mod_name, gen_dir))
                    print("build_testsuite_closure: %s" % detail,
                          file=sys.stderr)
                    raise subprocess.CalledProcessError(127, detail)
                targets.append(str(src))
            # heap51: both `-i` paths -- derived generated dir first (the
            # five generated `.hs`), then pinned src (plain `.hs` set).
            heap_i = ([f"-i{_ghc_heap_generated_build_dir()}"]
                      if unit_id == GHC_HEAP_UNIT else [])
            # wave30: TH's vendored filepath tree is the second source
            # root (cabal hs-source-dirs), like heap's generated dir.
            th_i = ([f"-i{Path(src_dir) / 'vendored-filepath'}"]
                    if unit_id == TH_UNIT else [])
            autogen = _batch_autogen_flags(unit_id, {spec[3] for spec in batch})
            stage_dir = _new_stage()
            batch_argv = [
                str(frontend),
                *_producer_libdir,
                "--jstg-out", str(stage_dir),
                *_oot_opt_flags(unit_id, is_9141=_is_9141),
                "-no-link",
                "-this-unit-id", _this_unit(unit_id),
                *_plain_flags(unit_id),
                # w297: per-unit extras (ghc-heap `-cpp` for ghcconfig.h)
                # plus oracle generated-include dirs, as on the OOT path.
                *OOT_EXTRA_FLAGS.get(unit_id, []),
                *_heap_cpp_flags(unit_id),
                *heap_i,
                *th_i,
                *autogen,
                f"-i{src_dir}",
                *[f"-I{inc}" for inc in _oot_generated_includes(unit_id)],
                "-outputdir", str(obj_dir),
                *targets,
            ]
            _run_producer(batch_argv, timeout=600)
            for out_name, _unit, _src, mod_name in batch:
                _accept_emitted(stage_dir / f"{mod_name}.jstg.json",
                                out_name, _unit, mod_name)

        # In-tree units whose modules share same-unit imports must compile
        # as one batch (recorded same-unit hashes are then self-consistent
        # by construction, like the out-of-tree batches below).
        in_tree_batches: dict[str, list[tuple[str, str, Path, str]]] = {}
        # Whole-unit `ghc-internal` rebuilds (canary-stale, w267-04) ride
        # the generated-first internal recipe below, never the plain
        # out-of-tree batch (no `BIGNUM_NATIVE`/generated headers there);
        # missing specs keep the same recipe. The two lists are disjoint
        # (`work` already excludes rebuild specs).
        internal = [s for s in work + rebuild_specs if s[1] == "ghc-internal"]
        others = [s for s in work if s[1] != "ghc-internal"]
        oot_batches: dict[str, list[tuple[str, str, Path, str]]] = {}
        # Tarball-backed source roots for the out-of-tree units this run
        # needs: ambient `OOT_SOURCES` store paths win inside
        # `_oot_src_root`; these fill the gap only when they are absent.
        # Resolved once per unit (extraction is marker-guarded), keyed by
        # unit so both dispatch loops below share one root per unit.
        # Stamp-mismatch rebuilds put every spec in rebuild_specs, so
        # their units need tarball roots too -- otherwise a present-but-
        # stale out-of-tree unit is skipped here and (pre-stamp-gate)
        # stamped valid without ever regenerating.
        need_units = ({spec[1] for spec in missing} | set(rebuild_units)
                      | {spec[1] for spec in rebuild_specs})
        fallback_roots: dict[str, Path] = {}
        tarball_cache = build_dir / "testsuite-closure-sources"
        for unit_id in sorted(need_units):
            if unit_id not in OOT_TARBALLS:
                continue
            if _is_9141 and unit_id == PROCESS_SPEC_UNIT:
                continue  # .1 process rides the pinned 1.6.26.1 source
            root = _oot_tarball_root(unit_id, tarball_cache)
            if root is not None:
                fallback_roots[unit_id] = root
        skipped: list[str] = []
        # Whole-unit rebuilds first: every spec of a rebuilt unit (old
        # and new alike) joins one batch, so the unit's recorded
        # same-unit hashes are the batch's own by construction.
        for out_name, unit_id, src_rel, mod_name in rebuild_specs:
            if unit_id == "ghc-internal":
                continue  # internal recipe below (see partition comment)
            if unit_id in IN_TREE_BATCH_UNITS:
                src_root = PINNED_SOURCE / src_rel
                in_tree_batches.setdefault(unit_id, []).append(
                    (out_name, unit_id, src_root, mod_name)
                )
                continue
            oot_root = _oot_src_root(
                unit_id, src_rel, mod_name, fallback_roots,
                preferred_root=(_process_9141_root
                                if unit_id == PROCESS_SPEC_UNIT else None))
            if oot_root is None:
                skipped.append(
                    "%s (%s): no source root for %s"
                    % (out_name, unit_id, mod_name))
                continue
            oot_batches.setdefault(unit_id, []).append(
                (out_name, unit_id, oot_root, mod_name)
            )
        for out_name, unit_id, src_rel, mod_name in others:
            src_root = PINNED_SOURCE / src_rel
            if unit_id == PROCESS_SPEC_UNIT and _process_9141_root is not None:
                src_root = _process_9141_root
            # heap51: generated modules have no pinned-tree `.hs`; route
            # them to the in-tree batch via their derived oracle `.hs`,
            # or fail closed (skipped -> stamp withheld) when missing.
            if (unit_id == GHC_HEAP_UNIT
                    and mod_name in GHC_HEAP_GENERATED_MODULES):
                if _in_tree_module_source(unit_id, src_root, mod_name) is not None:
                    in_tree_batches.setdefault(unit_id, []).append(
                        (out_name, unit_id, src_root, mod_name)
                    )
                else:
                    skipped.append(
                        "%s (%s): generated source missing for %s under %s"
                        % (out_name, unit_id, mod_name,
                           _ghc_heap_generated_build_dir()))
                continue
            # Same fail-closed routing for ghc-boot's autogen
            # PackageInfo_ghc_boot (GHC.Version's `version` dep; no
            # pinned-tree `.hs` exists).
            if (unit_id == GHC_BOOT_UNIT
                    and mod_name in GHC_BOOT_GENERATED_MODULES):
                if _in_tree_module_source(unit_id, src_root, mod_name) is not None:
                    in_tree_batches.setdefault(unit_id, []).append(
                        (out_name, unit_id, src_root, mod_name)
                    )
                else:
                    skipped.append(
                        "%s (%s): generated source missing for %s under %s"
                        % (out_name, unit_id, mod_name,
                           _ghc_boot_generated_build_dir()))
                continue
            hs_path = src_root / (mod_name.replace(".", "/") + ".hs")
            if hs_path.is_file():
                if unit_id in IN_TREE_BATCH_UNITS:
                    in_tree_batches.setdefault(unit_id, []).append(
                        (out_name, unit_id, src_root, mod_name)
                    )
                    continue
                try:
                    _build_plain(out_name, unit_id, src_root, hs_path, mod_name)
                except _skip_refusals:
                    skipped.append(
                        "%s (%s): frontend refused %s"
                        % (out_name, unit_id, mod_name))
                    print("build_testsuite_closure: skipped %s (%s): "
                          "frontend refused %s"
                          % (out_name, unit_id, mod_name), file=sys.stderr)
                continue
            # Out-of-tree package (array/deepseq): batch per unit below.
            oot_root = _oot_src_root(
                unit_id, src_rel, mod_name, fallback_roots,
                preferred_root=(_process_9141_root
                                if unit_id == PROCESS_SPEC_UNIT else None))
            if oot_root is None:
                skipped.append(
                    "%s (%s): no source root for %s"
                    % (out_name, unit_id, mod_name))
                continue
            oot_batches.setdefault(unit_id, []).append(
                (out_name, unit_id, oot_root, mod_name)
            )
        if skipped:
            # Loud, deterministic, crash-free: a skipped spec leaves a
            # real coverage hole downstream (references refused as "not
            # in the program"), so it is reported, never silent.
            for line in sorted(skipped):
                print("build_testsuite_closure: skipped %s" % line,
                      file=sys.stderr)
        for unit_id, batch in oot_batches.items():
            if unit_id not in OOT_HSC_UNITS and driver != "exe-ghc":
                _build_oot_batch(unit_id, batch)
                continue
            # `.hsc` units (unix/directory/process): one batch failure
            # (missing hsc2hs/generated header on this host) must not
            # crash the whole closure build. Retry per module, report
            # every failure loudly on stderr, keep what emitted.
            try:
                _build_oot_batch(unit_id, batch)
            except _producer_refusals:
                print("build_testsuite_closure: %s batch failed; "
                      "retrying per module" % unit_id, file=sys.stderr)
                for spec in batch:
                    try:
                        _build_oot_batch(unit_id, [spec], gen_specs=batch)
                    except _producer_refusals:
                        skipped.append(
                            "%s (%s): frontend refused %s"
                            % (spec[0], unit_id, spec[3]))
                        print("build_testsuite_closure: skipped %s (%s): "
                              "frontend refused %s"
                              % (spec[0], unit_id, spec[3]),
                              file=sys.stderr)
            else:
                _retry_still_missing(
                    [(s[0], unit_id, s[3], s) for s in batch],
                    lambda spec, _u=unit_id, _b=batch:
                        _build_oot_batch(_u, [spec], gen_specs=_b))
        for unit_id, batch in in_tree_batches.items():
            try:
                _build_in_tree_batch(unit_id, batch)
            except _producer_refusals:
                # w297 (ghc-heap): one unpreprocessable module must not
                # crash the whole closure build nor lose its siblings;
                # retry per module, report every refusal loudly.
                print("build_testsuite_closure: %s batch failed; "
                      "retrying per module" % unit_id, file=sys.stderr)
                for spec in batch:
                    try:
                        _build_in_tree_batch(unit_id, [spec])
                    except _producer_refusals:
                        skipped.append(
                            "%s (%s): frontend refused %s"
                            % (spec[0], unit_id, spec[3]))
                        print("build_testsuite_closure: skipped %s (%s): "
                              "frontend refused %s"
                              % (spec[0], unit_id, spec[3]),
                              file=sys.stderr)
            else:
                _retry_still_missing(
                    [(s[0], unit_id, s[3], s) for s in batch],
                    lambda spec, _u=unit_id: _build_in_tree_batch(_u, [spec]))

        internal_targets: list[tuple[str, str, Path, Path | None]] = []
        gen_build_dir: Path | None = None
        _recipe_probe = _ghc_internal_recipe()
        if _recipe_probe is not None:
            gen_build_dir = Path(_recipe_probe["gen_build"])
        for out_name, unit_id, src_rel, mod_name in internal:
            src_root = PINNED_SOURCE / src_rel
            hs_path = src_root / (mod_name.replace(".", "/") + ".hs")
            if hs_path.is_file():
                internal_targets.append((out_name, mod_name, src_root, hs_path))
                continue
            # Generated-only module (e.g. PrimopWrappers): present only
            # under the oracle's generated build dir; the recipe below
            # prefers that copy. Without a recipe there is no source.
            if gen_build_dir is not None and (
                gen_build_dir / (mod_name.replace(".", "/") + ".hs")
            ).is_file():
                internal_targets.append((out_name, mod_name, src_root, None))
            else:
                skipped.append(
                    "%s (ghc-internal): no source for %s"
                    % (out_name, mod_name))
        if internal_targets:
            recipe = _ghc_internal_recipe()
            if recipe is None:
                for out_name, mod_name, src_root, hs_path in internal_targets:
                    if hs_path is None:
                        # Generated-only module with no recipe: no source.
                        skipped.append(
                            "%s (ghc-internal): generated-only module "
                            "%s has no source" % (out_name, mod_name))
                        continue
                    try:
                        _build_plain(out_name, "ghc-internal", src_root, hs_path, mod_name)
                    except _skip_refusals:
                        skipped.append(
                            "%s (ghc-internal): frontend refused %s"
                            % (out_name, mod_name))
                        print("build_testsuite_closure: skipped %s "
                              "(ghc-internal): frontend refused %s"
                              % (out_name, mod_name), file=sys.stderr)
            else:
                # Generated-first sources (a .hsc module would only exist
                # preprocessed under the generated build dir).
                # Note [Shared ghc-internal source names]
                # GHC hashes source spans in interface unfoldings. For example,
                # Conc.Bound imports Conc.Sync from the boot set. Match the
                # pinned cwd and relative source names of production_boot_docs.sh
                # or this batch records a different hash for that same module.
                # Generated targets, headers and output paths stay absolute.
                src = Path(recipe["src_dir"]).relative_to(PINNED_SOURCE)
                targets: list[str] = []
                for _out_name, mod_name, _src_root, hs_path in internal_targets:
                    rel = mod_name.replace(".", "/") + ".hs"
                    gen_hs = Path(recipe["gen_build"]) / rel
                    if gen_hs.is_file():
                        targets.append(str(gen_hs))
                    elif hs_path is not None:
                        targets.append(str(hs_path.relative_to(PINNED_SOURCE)))
                    else:  # pragma: no cover -- filtered at collection
                        raise RuntimeError(f"no source for {mod_name}")
                stage_dir = _new_stage()
                argv = [
                    str(Path(frontend).absolute()),
                    # Unified route: the single --ghc-libdir from
                    # _producer_libdir (the only production route;
                    # the recipe-libdir branch is unreachable).
                    *(_producer_libdir if driver == "exe-ghc"
                      else ["--ghc-libdir", recipe["ghc_libdir"]]),
                    "--jstg-out", str(stage_dir),
                    # -O1 matches the .build/boot-archive/docs profile so
                    # interface hashes agree with the boot documents;
                    # the 9.14.1 profile mirrors native -O2 instead
                    # (Note [9.14.1 profile -O2]).
                    *_oot_opt_flags("ghc-internal", is_9141=_is_9141),
                    "-no-link",
                    "-this-unit-id", _this_unit("ghc-internal"),
                    "-i" + recipe["gen_build"],
                    "-i" + str(src),
                    "-i" + recipe["gen_build"] + "/autogen",
                    "-XHaskell2010", "-XNoImplicitPrelude",
                    "-Wcompat", "-Wnoncanonical-monad-instances",
                    "-DBIGNUM_NATIVE",
                    "-I" + recipe["src_include"],
                    "-I" + recipe["gen_include"],
                    "-I" + recipe["rts_include"],
                    "-optP-include", "-optP" + recipe["cabal_macros"],
                    "-outputdir", str(obj_dir),
                    *targets,
                ]
                try:
                    _run_producer(argv, timeout=600, cwd=PINNED_SOURCE)
                except _skip_refusals:
                    for out_name, mod_name, _src_root, _hs_path in internal_targets:
                        skipped.append(
                            "%s (ghc-internal): frontend refused %s"
                            % (out_name, mod_name))
                        print("build_testsuite_closure: skipped %s "
                              "(ghc-internal): frontend refused %s"
                              % (out_name, mod_name), file=sys.stderr)
                else:
                    for out_name, mod_name, _src_root, _hs_path in internal_targets:
                        _accept_emitted(
                            stage_dir / f"{mod_name}.jstg.json",
                            out_name, "ghc-internal", mod_name)
    # Newly compiled documents stand as emitted: every module is compiled
    # at -O1 against the installed -O1 `.hi` interfaces, so the recorded
    # dependency hashes already agree with the boot documents (Main.agree).
    # Stale documents are rebuilt from source, never hash-edited.
    # Partial generation is never a valid stamp: any skipped/refused/
    # unemitted spec (or still-missing expected document) withholds the
    # stamp so the next run rebuilds, while emitted partial documents
    # are retained on disk untouched.
    if driver == "exe-ghc":
        # Fail closed on incomplete unified generation: a recipe
        # fingerprint mismatch after build (exe, pinned oracle,
        # libdir/settings contents or this builder changed under the
        # build), any skipped/refused/unemitted spec, or any missing
        # expected document raises ValueError. Partial documents and
        # producer evidence on disk are preserved; no stamp is written.
        _fp_after = unified_producer_fingerprint(_exe_fp, _unified_libdir)
        if built_fingerprint is None or _fp_after != built_fingerprint:
            raise ValueError(
                "incomplete unified generation in testsuite closure: "
                "recipe fingerprint mismatch after build (before=%s, "
                "after=%s); partial documents retained, frontend stamp "
                "withheld" % (built_fingerprint, _fp_after))
        _missing_after = _missing_closure_docs(
            closure_dir, expected_unified_docs(boot_modules), _unit_map)
        if skipped or _missing_after:
            raise ValueError(
                "incomplete unified generation in testsuite closure: "
                "%d skipped/refused/unemitted spec(s), %d missing "
                "document(s) (%s); frontend stamp withheld, partial "
                "documents retained"
                % (len(skipped), len(_missing_after),
                   ", ".join(_missing_after[:10])))
        stale_units = _stale_batch_units(closure_dir)
        if stale_units:
            raise ValueError("incomplete unified generation in testsuite closure: "
                             "missing required bindings in " + ", ".join(sorted(stale_units)))
        disagreements = check_closure_agrees(build_dir)
        if disagreements:
            raise ValueError("incomplete unified generation in testsuite closure: "
                             "interface mismatch: " + disagreements[0])
        # Publish the producer stamp last. An interrupted manifest write
        # leaves no valid stamp and forces a clean rebuild on retry.
        try:
            (closure_dir / FRONTEND_DOCUMENTS_NAME).write_text(
                _documents_manifest_text(closure_dir, expected_unified_docs(boot_modules)),
                encoding="utf-8")
        except OSError as exc:
            raise ValueError(
                "incomplete unified generation in testsuite closure: "
                "frontend documents manifest write failed: %s; partial "
                "documents retained" % exc) from exc
        try:
            (closure_dir / FRONTEND_STAMP_NAME).write_text(
                built_fingerprint + "\n", encoding="utf-8")
        except OSError as exc:
            raise ValueError(
                "incomplete unified generation in testsuite closure: "
                "frontend stamp write failed: %s; partial documents "
                "retained" % exc) from exc
        return closure_dir
    _expected = [spec[0] for spec in work + rebuild_specs]
    _complete = not skipped and all(
        (closure_dir / name).is_file() for name in _expected)
    if built_fingerprint is not None and not _complete:
        print("build_testsuite_closure: incomplete generation "
              "(%d skipped/refused/unemitted); frontend stamp withheld, "
              "partial documents retained" % len(skipped),
              file=sys.stderr)
    if built_fingerprint is not None and _complete:
        try:
            (closure_dir / FRONTEND_STAMP_NAME).write_text(
                built_fingerprint + "\n", encoding="utf-8")
        except OSError as exc:
            print(f"build_testsuite_closure: frontend stamp write failed: {exc}",
                  file=sys.stderr)
    return closure_dir


if __name__ == "__main__":
    import argparse
    _p = argparse.ArgumentParser(description=__doc__)
    _p.add_argument("--backend-driver", default=None,
                    help="closure backend driver (only 'exe-ghc'; default: "
                         "$GHC_JVM_BACKEND_DRIVER, $GHC_JVM_USE_EXE_GHC=1, "
                         "else exe-ghc even when stage1 is absent; "
                         "'java-compiler' is retired and refused)")
    _p.add_argument("--exe", dest="exe_ghc", default=None,
                    help="stage1 exe:ghc path (default: $GHC_JVM_EXE or "
                         ".build/goal0037/stage1/ghc)")
    _a = _p.parse_args()
    try:
        out = ensure_testsuite_closure(backend_driver=_a.backend_driver,
                                       exe_ghc=Path(_a.exe_ghc) if _a.exe_ghc else None)
    except ValueError as exc:
        print(f"build_testsuite_closure: {exc}", file=sys.stderr)
        raise SystemExit(2) from exc
    mismatches = check_closure_agrees()
    print(f"testsuite-closure ready: {len(list(out.glob('*.jstg.json')))} modules in {out} ({len(mismatches)} interface mismatches)")
    for mismatch in mismatches:
        print(f"mismatch: {mismatch}")
    raise SystemExit(1 if mismatches else 0)
