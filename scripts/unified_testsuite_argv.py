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
``frontendFlag`` whitelist; ``--make`` module-name roots resolve to
real ``.hs``/``.lhs`` paths from the ``-i`` directories then the cwd
(GhcdMain ``resolveMakeImport`` order); ``-odir``/``-hidir``/``-o``
keep their GhcdMain pair, ``=`` and attached spellings, with the
``-o``/``--out-dir``/``-odir`` exclusivity GhcdMain enforces.
"""

from __future__ import annotations

import re
from pathlib import Path

# GhcdMain frontendFlag whitelist beyond -X<Name> (parseMakeOpts).
_FRONTEND_F = frozenset({
    "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
    "-funbox-small-strict-fields",
})
_PACKAGE_RE = re.compile(r"[A-Za-z0-9][A-Za-z0-9._+-]*\Z")
_EXTENSION_RE = re.compile(r"-X(No)?[A-Z][A-Za-z0-9_]*\Z")
_JOBS_RE = re.compile(r"-j([0-9]+)?\Z")
_MODULE_RE = re.compile(r"[A-Z][A-Za-z0-9_]*(\.[A-Z][A-Za-z0-9_]*)*\Z")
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


def _fail(token: object, why: str) -> ValueError:
    return ValueError(f"production_argv: {why}: {token!r}")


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


def _resolve_module_root(name: str, include_dirs: list[str]) -> str | None:
    """First ``<dir>/<Mod/Path>.hs`` (then ``.lhs``) over ``-i`` dirs
    in argv order, then the cwd -- GhcdMain ``resolveMakeImport``."""
    rel = name.replace(".", "/")
    dirs: list[str] = []
    for d in [*include_dirs, "."]:
        if d not in dirs:
            dirs.append(d)
    for d in dirs:
        for ext in (".hs", ".lhs"):
            cand = Path(d) / f"{rel}{ext}"
            if cand.is_file():
                return str(cand)
    return None


def _package_name(value: str, token: str) -> str:
    # GhcdMain validPkgName grammar; renaming suffixes refuse here
    # instead of being silently stripped to the bare unit.
    _check_word(value)
    if _PACKAGE_RE.fullmatch(value) is None:
        raise _fail(token, "unsupported package value (renaming suffixes "
                           "have no production lane)")
    return value


def production_argv(forwarded: list[str], boot_jar: Path) -> list[str]:
    """Return production-door argv (no executable) for ``forwarded``.

    Link mode (an explicit ``-o`` outside ``-c``, mirroring the old
    SourceDriver rule that ``--make`` without ``-o`` is compile-only)
    gets ``--entry main``; compile-only gets ``-c`` and no entry, so
    GhcdMain stays in library mode.  An explicit ``-o`` is re-emitted
    verbatim as the exact upstream executable path; no output name
    is invented when none was requested.
    """
    boot = Path(boot_jar)
    if not boot.is_absolute() or str(boot) in ("", "."):
        raise _fail(boot_jar, "--boot-jar needs an absolute path")
    if not boot.is_file():
        raise _fail(boot, "missing production boot archive")
    argv = list(forwarded)
    preserved: list[str] = []
    sources: list[str] = []
    output = None
    compile_only = False
    seen_make = False
    seen_main_is = False
    explicit_main = False
    odir_seen = False
    hidir_seen = False
    outdir_seen = False
    include_dirs: list[str] = []
    module_roots: list[tuple[int, str]] = []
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
        if token == "--make":
            if seen_make:
                raise _fail(token, "duplicate --make")
            seen_make = True
        elif token == "-c":
            if not compile_only:
                preserved.append(token)
            compile_only = True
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
            if seen_main_is:
                raise _fail(token, "duplicate -main-is")
            seen_main_is = True
            if token == "-main-is":
                index += 1
                if index >= len(argv):
                    raise _fail(token, "-main-is needs a value")
                value = argv[index]
            else:
                value = token[len("-main-is="):]
            if value not in ("Main", "Main.main"):
                raise _fail(value, "only -main-is Main[.main] has a "
                                   "production lane (--entry main)")
        elif token == "-package":
            index += 1
            if index >= len(argv):
                raise _fail(token, "-package needs a value")
            preserved.extend([token, _package_name(argv[index], token)])
        elif token.startswith("-package="):
            preserved.append(token[:9] + _package_name(token[9:], token))
        elif token == "-hide-all-packages":
            preserved.append(token)
        elif token in ("-O", "-O0", "-O1", "-O2"):
            preserved.append(token)
        elif token in ("-ddump-hi", "-ddump-mstg", "-ddump-stg-final"):
            preserved.append(token)
        elif token in _FRONTEND_F or _EXTENSION_RE.fullmatch(token):
            preserved.append(token)
        elif token in _ALWAYS_FLAGS:
            preserved.append(token)
        elif _JOBS_RE.fullmatch(token) and token[2:] != "0":
            preserved.append(token)
        elif token == "-i":
            index += 1
            if index >= len(argv):
                raise _fail(token, "-i needs a value")
            _check_word(argv[index])
            include_dirs.append(argv[index])
            preserved.extend([token, argv[index]])
        elif token.startswith("-i") and len(token) > 2:
            include_dirs.append(token[2:])
            preserved.append(token)
        elif token == "-" or token.startswith("-"):
            raise _fail(token, "unsupported flag for the production --make door")
        elif token.endswith((".hs", ".lhs")):
            sources.append(token)
            preserved.append(token)
        elif _MODULE_RE.fullmatch(token):
            # Deferred: -i dirs may follow the root in argv.
            module_roots.append((len(preserved), token))
            preserved.append(token)
        else:
            raise _fail(token, "roots must be .hs/.lhs sources or "
                               "module names resolvable under cwd/-i")
        index += 1
    for pos, name in module_roots:
        resolved = _resolve_module_root(name, include_dirs)
        if resolved is None:
            raise _fail(name, "module root not found under cwd/-i "
                              "directories as .hs/.lhs")
        preserved[pos] = resolved
        sources.append(resolved)
    if not sources:
        raise _fail(forwarded, "needs at least one .hs/.lhs source")
    # SourceDriver: the output must never overwrite a Haskell source.
    if output is not None and Path(output).resolve() in {Path(s).resolve() for s in sources}:
        raise _fail(output, "-o names a source file")
    if compile_only and explicit_main:
        raise _fail(forwarded, "-c cannot select an executable entry")
    link = (output is not None or explicit_main) and not compile_only
    if compile_only and output is not None and len(sources) != 1:
        raise _fail(output, "-c -o needs exactly one source root")
    result = ["--make", "--target=jvm", "--rts-abi=production",
              "--boot-jar", str(boot)]
    if link:
        result += ["--entry", "main"]
    elif not compile_only:
        result.append("-c")
    return result + preserved
