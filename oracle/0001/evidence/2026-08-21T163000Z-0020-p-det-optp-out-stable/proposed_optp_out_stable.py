#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-OUT-STABLE proposed transform. Not wired into the live wrap.

GHC 2c2ebfa8 response-file semantics (GHC.Internal.ResponseFile unescape/
escape, GHC.Driver.CmdLine recursive @ expansion). Fail closed.

For each -optP value that is a regular file under $out, copy it to a
deterministic relative shadow under cwd and replace the -optP string
with that relative path so CPP still opens the same bytes.
"""
from __future__ import annotations

import os
import stat
import sys
import tempfile
from pathlib import Path

SHADOW_DIRNAME = ".p-det-optp-out-stable"
MAX_RSP_DEPTH = 32
MAX_RSP_BYTES = 8 * 1024 * 1024
OPT_P = "-optP"
OBJDET = "-fobject-determinism"
FWRITE = "-fwrite-if-self-recomp-flags"


class OptPOutStableError(Exception):
    """Fail closed. Messages must not include secrets or env dumps."""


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
    """Recursive @ expansion like GHC.Driver.CmdLine.processArgs.

    GHC.ResponseFile.expandResponse is one-level; the driver re-walks
    unescaped args, so nested @ is expanded. Missing file: fail closed
    (unlike CmdLine parseResponseFile which yields []).
    """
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
        real_p == real_o
        or real_p.startswith(real_o.rstrip("/") + os.sep)
    ):
        raise OptPOutStableError("optP realpath escapes $out")
    if posix(real_p) == posix(real_o):
        raise OptPOutStableError("optP path is $out itself")


def atomic_copy(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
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


def shadow_relative(abs_path: str, out: str, cwd: str) -> str:
    """Copy abs_path into cwd/SHADOW/suffix; return relative posix path."""
    suffix = out_relative_suffix(abs_path, out)
    if suffix is None:
        raise OptPOutStableError("internal: not under $out")
    verify_regular_file_under_out(abs_path, out)
    cwd_p = Path(cwd)
    if not os.access(cwd, os.W_OK):
        raise OptPOutStableError("build cwd is not writable")
    dest = cwd_p / SHADOW_DIRNAME / Path(*suffix.split("/"))
    dest_posix = posix(str(dest))
    cwd_posix = posix(str(cwd_p.resolve()))
    try:
        dest_real_parent = os.path.realpath(str(dest.parent)) if dest.parent.exists() else None
    except OSError:
        dest_real_parent = None
    if dest_real_parent is not None and not (
        dest_real_parent == cwd_posix
        or dest_real_parent.startswith(cwd_posix + os.sep)
    ):
        raise OptPOutStableError("shadow dest escapes cwd")
    atomic_copy(Path(abs_path), dest)
    rel = posix(os.path.relpath(str(dest), cwd))
    if rel.startswith("..") or os.path.isabs(rel):
        raise OptPOutStableError("shadow relative path is not under cwd")
    return rel


def maybe_rewrite_optp_value(value: str, out: str, cwd: str) -> str:
    if not value.startswith("/") or "\x00" in value:
        return value
    o = posix(os.path.normpath(out)).rstrip("/")
    raw = posix(value)
    if raw == o or raw.startswith(o + "/"):
        suffix = out_relative_suffix(value, out)
        if suffix is None:
            raise OptPOutStableError("optP path traversal")
        return shadow_relative(value, out, cwd)
    return value


def rewrite_optp_argv(argv: list[str], out: str, cwd: str) -> list[str]:
    """Rewrite -optP file paths under $out. Other args byte-for-byte same."""
    new: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == OPT_P and i + 1 < len(argv):
            new.append(OPT_P)
            new.append(maybe_rewrite_optp_value(argv[i + 1], out, cwd))
            i += 2
            continue
        if arg.startswith(OPT_P) and len(arg) > len(OPT_P):
            rest = arg[len(OPT_P) :]
            new.append(OPT_P + maybe_rewrite_optp_value(rest, out, cwd))
            i += 1
            continue
        new.append(arg)
        i += 1
    return new


def transform_user_argv(argv: list[str], out: str, cwd: str) -> list[str]:
    expanded = expand_response(argv)
    return rewrite_optp_argv(expanded, out, cwd)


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
    return (
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{python}" "{helper}" --real-ghc "{real_ghc}" --out "{out}" -- "$@"\n'
    )


def argv_had_response_file(argv: list[str]) -> bool:
    return any(a.startswith("@") and not a.startswith("@@") for a in argv)


def unique_rsp_path(cwd: str) -> Path:
    fd, name = tempfile.mkstemp(
        prefix="ghc.",
        suffix=".rsp",
        dir=str(Path(cwd) / SHADOW_DIRNAME),
    )
    os.close(fd)
    return Path(name)


def ghc_argv_after_transform(
    user_argv: list[str],
    out: str,
    cwd: str,
    *,
    had_response_file: bool,
) -> list[str]:
    rewritten = transform_user_argv(user_argv, out, cwd)
    if had_response_file:
        (Path(cwd) / SHADOW_DIRNAME).mkdir(parents=True, exist_ok=True)
        rsp = unique_rsp_path(cwd)
        rsp.write_text(escape_args(rewritten), encoding="utf-8")
        return [OBJDET, "@" + posix(os.path.relpath(str(rsp), cwd))]
    return [OBJDET, *rewritten]


def parse_helper_argv(argv: list[str]) -> tuple[str, str, list[str]]:
    real_ghc: str | None = None
    out: str | None = None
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
        raise OptPOutStableError("unknown helper flag")
    else:
        user = []
    if not real_ghc or not out:
        raise OptPOutStableError("missing --real-ghc or --out")
    if not real_ghc.startswith("/") or not out.startswith("/"):
        raise OptPOutStableError("real-ghc and out must be absolute")
    return real_ghc, out, user


def cleanup_shadow(cwd: str) -> None:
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


def main(argv: list[str] | None = None) -> int:
    import subprocess

    try:
        real_ghc, out, user = parse_helper_argv(
            list(sys.argv[1:] if argv is None else argv)
        )
        cwd = os.getcwd()
        had = argv_had_response_file(user)
        ghc_args = ghc_argv_after_transform(
            user, out, cwd, had_response_file=had
        )
        if any(
            a.startswith("@")
            and not a.startswith("@" + SHADOW_DIRNAME)
            for a in ghc_args
        ):
            raise OptPOutStableError("original response file would be forwarded")
        proc = subprocess.run([real_ghc, *ghc_args], cwd=cwd)
        rc = proc.returncode
    except OptPOutStableError:
        print("OptPOutStableError", file=sys.stderr)
        rc = 2
    finally:
        try:
            cleanup_shadow(os.getcwd())
        except OptPOutStableError:
            pass
    return rc


if __name__ == "__main__":
    raise SystemExit(main())
