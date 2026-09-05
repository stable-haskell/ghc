#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic corpus symbol identities (Goal 0002 AC5).

Scheme: identity = ``{module}.{occ}`` with unit ``main``. No checkout path,
timestamp, pid, or unique is part of the identity. Dump presence of each
export is checked through ``observe.load_text`` / substring count (reuse of
the sentinel observer, not a third dump-inspection tool).

Exit 0 on success. Exit 2 fail-closed (empty input, missing module, dangling
ref, collision, missing dump header). Exit 1 usage.
"""
from __future__ import annotations

import argparse
import hashlib
import re
import sys
from dataclasses import dataclass
from pathlib import Path

SENTINEL = Path(__file__).resolve().parents[1] / "sentinel"
sys.path.insert(0, str(SENTINEL))
import observe  # noqa: E402

MODULES = (
    "C1Prim",
    "C2Data",
    "C3Clos",
    "C4Rec",
    "C5Unar",
    "C6Xmod",
    "C7Reject",
)
#: Module-qualified occurrence ``Mod.occ``. The corpus SET is ``MODULES``,
#: not this regex. Review 3 R8: encoding the C1-C7 name range here made
#: ``propagate_refusal`` a silent no-op for any other module name --
#: ``C8Widths.wordPair`` produced zero ``findall`` hits, so no edges, so
#: nothing was refused. Consumers already filter ``mod in MODULES``
#: (``extract``, ``module_edges``). A general matcher plus that filter
#: keeps a ``findall``-compatible surface without baking the set in.
CORPUS_MOD = re.compile(r"\b([A-Z][A-Za-z0-9]*)\.([A-Za-z][A-Za-z0-9']*)")
SCHEME = "module.occ"
UNIT = "main"


def identity(module: str, occ: str) -> str:
    if not module or not occ or "." in module or occ.startswith("$"):
        raise ValueError(f"invalid binder {module!r}.{occ!r}")
    return f"{module}.{occ}"


@dataclass(frozen=True)
class Binder:
    """One exported binder with a provenance origin."""

    module: str
    occ: str
    origin: str

    @property
    def ident(self) -> str:
        return identity(self.module, self.occ)


def index_binders(binders: list[Binder]) -> dict[str, list[str]]:
    """Map identity → origins in registration order. Duplicates are kept."""
    id_map: dict[str, list[str]] = {}
    for b in binders:
        id_map.setdefault(b.ident, []).append(b.origin)
    return id_map


def collision_diagnostics(id_map: dict[str, list[str]]) -> list[str]:
    """Reject when one identity was registered from two or more origins."""
    out: list[str] = []
    for ident, origins in sorted(id_map.items()):
        if len(origins) < 2:
            continue
        out.append(
            f"COLLISION identity={ident} origins={','.join(origins)} "
            f"scheme={SCHEME} two distinct binders mapped to one identity"
        )
    return out


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def parse_exports(hs_text: str, module: str) -> list[str]:
    """Parse a simple ``module M (a, T (..), b)`` export list.

    Duplicates are preserved so a repeated occ is a collision at index time,
    not silently dropped.
    """
    m = re.search(
        rf"module\s+{re.escape(module)}\s*\((.*?)\)\s*where",
        hs_text,
        re.S,
    )
    if not m:
        raise ValueError(f"no export list in module {module}")
    raw = m.group(1)
    names: list[str] = []
    for part in raw.split(","):
        tok = part.strip()
        if not tok or tok.startswith("--"):
            continue
        tok = re.sub(r"\s+", " ", tok)
        if tok.endswith("(..)"):
            ty = tok[: -len("(..)")].strip()
            names.append(ty)
            names.extend(_data_constructors(hs_text, ty))
        else:
            names.append(tok.split()[0])
    if not names:
        raise ValueError(f"empty export list in module {module}")
    return names


def _data_constructors(hs_text: str, ty: str) -> list[str]:
    m = re.search(
        rf"data\s+{re.escape(ty)}\s*=(.*?)(?=\n\S|\Z)",
        hs_text,
        re.S,
    )
    if not m:
        raise ValueError(f"data {ty} not found for (..) export")
    body = m.group(1)
    cons: list[str] = []
    for alt in body.split("|"):
        name = alt.strip().split()[0]
        name = name.lstrip("!")
        if name:
            cons.append(name)
    if len(cons) < 1:
        raise ValueError(f"no constructors for data {ty}")
    return cons


def dump_path(dumps: Path, module: str) -> Path:
    return dumps / f"{module}-stg.txt"


def require_dump_header(path: Path, header: str) -> str:
    """The dump body, from its banner line onward.

    2026-09-06 eighth AC10 review, finding 5. This returned the WHOLE FILE
    while `refuse` and `bundle` sliced at the banner, so the three consumers
    disagreed about where a dump begins: a binding prepended before the banner
    was invisible to the classifier and the digest yet still satisfied
    export-presence here.

    The first repair of that finding changed refuse and bundle and left this
    one, which is why the same file kept accepting prepended content. All
    three now share `observe.stg_body`, which locates the banner as a LINE and
    refuses any non-whitespace before it.
    """
    text = observe.load_text(path)
    if text is None:
        raise FileNotFoundError(str(path))
    if header not in text:
        raise ValueError(f"dump {path} missing header {header!r}")
    return observe.stg_body(text, header)


#: A top-level binding in an STG dump: a name at column 0, optionally carrying
#: `[Occ=...]` binder info, whose type follows on the same or the next line.
TOPLEVEL_BINDER = re.compile(
    r"^([A-Za-z$][A-Za-z0-9_.$']*)(?:\s*\[[^\]]*\])?\s*(?:::|\n\s*::)", re.M)


def duplicate_dump_binders(dump: str, mod: str) -> dict[str, int]:
    """Module-qualified top-level binders appearing more than once.

    2026-09-06 AC10 review, F5. Identities were taken from the source EXPORT
    LIST alone. Each export was checked to APPEAR in its dump, but the dump's
    own top-level bindings were never enumerated, so two distinct top-level
    bindings sharing a name were not a collision -- the case the identity
    scheme exists to rule out. The shipped `identity-collide` control passes
    only because it INJECTS the duplicate origin it then detects, which proves
    the detector runs, not that it can see a real collision.

    Only module-qualified names are counted. Unqualified locals (`ones1`) and
    generated bindings (`$trModule1`) are internal and share no identity space.
    """
    counts: dict[str, int] = {}
    for name in TOPLEVEL_BINDER.findall(dump):
        if name.startswith(mod + "."):
            counts[name] = counts.get(name, 0) + 1
    return {n: c for n, c in counts.items() if c > 1}


def collect_binders(
    corpus: Path,
    dumps: Path,
    header: str = observe.ADAPTER_HEADER,
) -> list[Binder]:
    """One Binder per export listing, origin ``export:{module}.hs``."""
    present = [m for m in MODULES if dump_path(dumps, m).is_file()]
    if not present:
        raise ValueError("EMPTY_INPUT: no corpus STG dumps")
    missing = [m for m in MODULES if m not in present]
    if missing:
        raise ValueError(
            f"EMPTY_INPUT: missing dumps for {missing}; expected {list(MODULES)}"
        )
    binders: list[Binder] = []
    for mod in MODULES:
        hs = corpus / f"{mod}.hs"
        if not hs.is_file():
            raise ValueError(f"missing source {hs}")
        occs = parse_exports(hs.read_text(encoding="utf-8"), mod)
        dump = require_dump_header(dump_path(dumps, mod), header)
        dups = duplicate_dump_binders(dump, mod)
        if dups:
            worst = sorted(dups)[0]
            raise ValueError(
                f"COLLISION identity={worst} origins="
                f"{','.join(f'dump:{mod}-stg.txt#{i + 1}' for i in range(dups[worst]))} "
                f"reason=duplicate-top-level-binder"
            )
        origin = f"export:{mod}.hs"
        for occ in occs:
            ident = identity(mod, occ)
            if dump.count(ident) < 1:
                raise ValueError(
                    f"export {ident} not present in {dump_path(dumps, mod).name}"
                )
            binders.append(Binder(mod, occ, origin))
    return binders


def extract(
    corpus: Path,
    dumps: Path,
    header: str = observe.ADAPTER_HEADER,
    extra_binders: list[Binder] | None = None,
) -> tuple[list[str], list[tuple[str, str]]]:
    """Return (sorted export identities, sorted (from, to) refs).

    extra_binders are real Binder values merged into the same
    identity→origins map. Two origins for one identity is COLLISION.
    """
    binders = collect_binders(corpus, dumps, header)
    if extra_binders:
        binders.extend(extra_binders)
    id_map = index_binders(binders)
    diags = collision_diagnostics(id_map)
    if diags:
        raise ValueError(diags[0])
    exports = sorted(id_map)
    c6 = require_dump_header(dump_path(dumps, "C6Xmod"), header)
    refs: list[tuple[str, str]] = []
    seen: set[tuple[str, str]] = set()
    for mod, occ in CORPUS_MOD.findall(c6):
        if mod == "C6Xmod" or occ.startswith("$"):
            continue
        if mod not in MODULES:
            continue
        ident = identity(mod, occ)
        key = ("C6Xmod", ident)
        if key not in seen:
            seen.add(key)
            refs.append(key)
    refs.sort()
    return exports, refs


def render(exports: list[str], refs: list[tuple[str, str]]) -> str:
    lines = [
        f"scheme={SCHEME}",
        f"unit={UNIT}",
        f"modules={','.join(MODULES)}",
    ]
    for ident in exports:
        lines.append(f"export\t{ident}")
    for src, dest in refs:
        lines.append(f"ref\t{src}\t{dest}")
    return "\n".join(lines) + "\n"


def check_complete(exports: list[str], refs: list[tuple[str, str]]) -> list[str]:
    export_set = set(exports)
    dangling: list[str] = []
    for src, dest in refs:
        if dest not in export_set:
            dangling.append(dest)
    return dangling


def parse_ident(ident: str) -> tuple[str, str]:
    if "." not in ident:
        raise ValueError(f"identity must be Module.occ, got {ident!r}")
    module, occ = ident.split(".", 1)
    return module, occ


def injected_binder(ident: str, origin: str = "injected") -> Binder:
    """Second binder that claims an existing identity from a distinct origin."""
    module, occ = parse_ident(ident)
    return Binder(module, occ, origin)


def cmd_extract(args: argparse.Namespace) -> int:
    try:
        exports, refs = extract(args.corpus, args.dumps, args.header)
    except (ValueError, FileNotFoundError) as exc:
        print(f"FAIL-CLOSED: {exc}", file=sys.stderr)
        return 2
    text = render(exports, refs)
    if args.out is not None:
        args.out.write_text(text, encoding="utf-8")
    sys.stdout.write(text)
    print(f"export_count={len(exports)} ref_count={len(refs)}")
    print(f"sha256={sha256_bytes(text.encode('utf-8'))}")
    return 0


def cmd_complete(args: argparse.Namespace) -> int:
    try:
        exports, refs = extract(args.corpus, args.dumps, args.header)
        if args.dangle:
            refs = list(refs) + [("C6Xmod", args.dangle)]
        dangling = check_complete(exports, refs)
    except (ValueError, FileNotFoundError) as exc:
        print(f"FAIL-CLOSED: {exc}", file=sys.stderr)
        return 2
    if dangling:
        for d in dangling:
            print(
                f"DANGLING identity={d} referenced-from=C6Xmod "
                "not present in export set",
                file=sys.stderr,
            )
        return 2
    print("COMPLETE: every C6Xmod corpus reference resolves to an export")
    for _, dest in refs:
        print(f"resolved\t{dest}")
    return 0


def cmd_collide(args: argparse.Namespace) -> int:
    """Insert a second binder with the same identity and a distinct origin.

    Detection is extract()'s identity→origins map, not a canned string.
    """
    try:
        extra = [injected_binder(args.ident, origin="injected")]
        extract(
            args.corpus,
            args.dumps,
            args.header,
            extra_binders=extra,
        )
    except (ValueError, FileNotFoundError) as exc:
        print(f"FAIL-CLOSED: {exc}", file=sys.stderr)
        return 2
    print(
        "FAIL-CLOSED: collision was not detected after injecting a second origin",
        file=sys.stderr,
    )
    return 2


def cmd_empty(args: argparse.Namespace) -> int:
    dumps = args.dumps
    if dumps.is_dir() and any(dump_path(dumps, m).is_file() for m in MODULES):
        print("FAIL-CLOSED: empty check invoked on a non-empty dump dir", file=sys.stderr)
        return 2
    print("FAIL-CLOSED: EMPTY_INPUT: no corpus STG dumps", file=sys.stderr)
    return 2


def main(argv: list[str]) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest="cmd", required=True)
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--corpus", type=Path, required=True)
    common.add_argument("--dumps", type=Path, required=True)
    common.add_argument("--header", default=observe.ADAPTER_HEADER)

    ex = sub.add_parser("extract", parents=[common])
    ex.add_argument("--out", type=Path)
    ex.set_defaults(func=cmd_extract)

    co = sub.add_parser("complete", parents=[common])
    co.add_argument("--dangle", default=None, help="inject a dangling identity")
    co.set_defaults(func=cmd_complete)

    cl = sub.add_parser("collide", parents=[common])
    cl.add_argument("--ident", required=True, help="existing identity to duplicate")
    cl.set_defaults(func=cmd_collide)

    em = sub.add_parser("empty", parents=[common])
    em.set_defaults(func=cmd_empty)

    args = p.parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
