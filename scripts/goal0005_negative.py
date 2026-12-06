#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.3: the negative corpus's mutations, placeholders and verdict.

A negative case's `EXPECT` names at most one mutation. `prepare` returns the
values the case's argv placeholders expand to:

  {driver}  python3 and scripts/ghc_jvm.py
  {java}    the java launcher (JAVA_HOME, else PATH)
  {out}     a fresh output directory for the case's tool
  {modules} the case's program modules (not Main.hs)
  {level}   -O0 or -O1
  {jar}     a JAR built cleanly from the case (then mutated, if a mutation is named)
  {rts}     .build/jvm/ghc-jvm-rts.jar
  {compiler_cp} the compiler and RTS JARs, as a class path
  {docs}    the JSTG documents a document mutation produced
  {out_jar} a JAR path in the work directory for the compiler to write

Mutations (governor-owned; freeze §7.7):

  none                      no mutation
  manifest-drop-identity    remove bindings named `args.names` from the
                            manifest of module `args.module`
  manifest-other-rts-abi    set every manifest's rts_abi to `args.rts_abi`
  stale-document            export the case's modules and, from its `stale/`
                            directory, the modules named `args.take`; {docs}
                            holds the current documents with those replaced by
                            their stale versions
  deepen-document           export the case's modules; wrap the body of
                            binding `args.binding` in module `args.module` in
                            `args.depth` nested cases of a literal

A clean build that a mutation or a `{jar}` placeholder needs must succeed, or
`prepare` raises.

Uncovered dimensions (freeze §2): listed in tests/goal0005/test_corpus_negative.py.
"""
from __future__ import annotations

import json
import os
import subprocess
import sys
import zipfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

ROOT = Path(__file__).resolve().parents[1]
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
TIMEOUT = 900


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


# Note [B3 case modules cache]
# `prepare` and `clean_build` each globbed the case directory; a mutated
# case therefore walked the same directory twice per level. Cases are frozen
# inputs within a run, so the first sorted listing is memoized and copies
# are handed out (no caller may alias and mutate the cached list).
_MODULES_CACHE: dict[str, list[str]] = {}


def modules(case: Path) -> list[str]:
    key = str(case)
    hit = _MODULES_CACHE.get(key)
    if hit is None:
        hit = sorted(str(p) for p in case.glob("*.hs") if p.name != "Main.hs")
        _MODULES_CACHE[key] = hit
    return list(hit)


def clean_build(case: Path, level: str, out: Path) -> Path:
    r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{case.name}.entry", level,
                       *modules(case)], timeout=TIMEOUT)
    if r.returncode != 0:
        raise RuntimeError(f"{case.name} {level}: the clean build a mutation needs failed:\n{r.stderr[-2000:]}")
    return out / "program.jar"


def rewrite_manifests(jar: Path, target: Path, edit) -> None:
    """Copy `jar` to `target`, passing each `*.link.json` manifest (name, object) through `edit`."""
    with zipfile.ZipFile(jar) as z:
        entries = {n: z.read(n) for n in z.namelist()}
    for name in sorted(entries):
        if name.endswith(".link.json"):
            manifest = json.loads(entries[name])
            edit(name, manifest)
            entries[name] = json.dumps(manifest, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode()
    with zipfile.ZipFile(target, "w") as z:
        for n in sorted(entries):
            z.writestr(n, entries[n])


def drop_identity(args: dict):
    def edit(name: str, manifest: dict) -> None:
        if name.endswith(f"/{args['module']}.link.json"):
            before = len(manifest["bindings"])
            manifest["bindings"] = [b for b in manifest["bindings"] if b["id"].get("name") not in args["names"]]
            if len(manifest["bindings"]) == before:
                raise RuntimeError(f"manifest-drop-identity: no binding named {args['names']} in {name}")
    return edit


def other_rts_abi(args: dict):
    def edit(name: str, manifest: dict) -> None:
        manifest["rts_abi"] = args["rts_abi"]
    return edit


MUTATIONS = {"manifest-drop-identity": drop_identity, "manifest-other-rts-abi": other_rts_abi}


def export(sources: list[Path], level: str, work: Path) -> dict[str, Path]:
    """JSTG documents of `sources`, by module name, from the frontend at `level`."""
    src = work / "src"
    src.mkdir(parents=True)
    for s in sources:
        (src / s.name).write_bytes(s.read_bytes())
    out = work / "jstg"
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(out), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[s.name for s in sources]], cwd=src, timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise RuntimeError(f"frontend failed at {level}:\n{r.stderr[-2000:]}")
    return {d.name.removesuffix(".jstg.json"): d for d in sorted(out.glob("*.jstg.json"))}


def stale_documents(case: Path, level: str, work: Path, args: dict) -> list[str]:
    current = export([Path(m) for m in modules(case)], level, work / "current")
    stale = export(sorted((case / "stale").glob("*.hs")), level, work / "stale")
    missing = [m for m in args["take"] if m not in stale or m not in current]
    if missing:
        raise RuntimeError(f"stale-document: no current and stale document for {missing}")
    return [str(stale[m] if m in args["take"] else d) for m, d in sorted(current.items())]


def deep_text(body: dict, depth: int) -> str:
    """`body` inside `depth` nested cases of a literal, each with one default alternative.

    Built as text: the nesting is deeper than json.dumps can recurse. Keys are
    in sorted order, as the rest of the document is rendered.
    """
    lit = '{"e":"lit","lit":{"l":"number","type":"int","value":"0"}}'
    opening = '{"alt_type":{"rep":"int","t":"prim"},"alts":[{"binders":[],"con":{"c":"default"},"rhs":'
    closing = '}],"binder":{"id":{"entity":"binding","name":"deep","ns":"v","ord":%d},"reps":["int"]},"e":"case","scrut":%s}'
    inner = json.dumps(body, sort_keys=True, separators=(",", ":"), ensure_ascii=False)
    return opening * depth + inner + "".join(closing % (i, lit) for i in reversed(range(depth)))


def deep_documents(case: Path, level: str, work: Path, args: dict) -> list[str]:
    docs = export([Path(m) for m in modules(case)], level, work / "current")
    doc = json.loads(docs[args["module"]].read_bytes())
    sentinel = "__deepen_document_body__"
    body = None
    for item in doc["bindings"]:
        for b in item.get("binds", []):
            if b["binder"]["id"].get("name") == args["binding"] and b["rhs"]["kind"] == "closure":
                body, b["rhs"]["body"] = b["rhs"]["body"], sentinel
    if body is None:
        raise RuntimeError(f"deepen-document: no closure binding {args['binding']} in {args['module']}")
    rendered = json.dumps(doc, sort_keys=True, separators=(",", ":"), ensure_ascii=False)
    marker = json.dumps(sentinel)
    if rendered.count(marker) != 1:
        raise RuntimeError("deepen-document: the body marker is not unique")
    target = work / "deep" / docs[args["module"]].name
    target.parent.mkdir(parents=True)
    target.write_text(rendered.replace(marker, deep_text(body, args["depth"])), encoding="utf-8")
    return [str(target if m == args["module"] else d) for m, d in sorted(docs.items())]


DOCUMENT_MUTATIONS = {"stale-document": stale_documents, "deepen-document": deep_documents}


def prepare(case: Path, level: str, work: Path, mutation: dict | None, argv: list[str]) -> dict[str, list[str]]:
    values = {
        "driver": [sys.executable, str(DRIVER)],
        "java": [java()],
        "out": [str(work / "out")],
        "modules": modules(case),
        "level": [level],
        "rts": [str(RTS_JAR)],
        "compiler_cp": [os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)])],
        "out_jar": [str(work / "out.jar")],
    }
    if mutation is None:
        if "{jar}" in argv:
            values["jar"] = [str(clean_build(case, level, work / "clean"))]
        return values
    name = mutation["name"]
    if name in DOCUMENT_MUTATIONS:
        values["docs"] = DOCUMENT_MUTATIONS[name](case, level, work, mutation.get("args", {}))
        return values
    if name not in MUTATIONS:
        raise ValueError(f"unknown mutation {name}")
    jar = clean_build(case, level, work / "clean")
    target = work / "mutated.jar"
    rewrite_manifests(jar, target, MUTATIONS[name](mutation.get("args", {})))
    values["jar"] = [str(target)]
    return values


# freeze §7.3: phases and exit statuses per tool.
PHASES = {
    "build": {"frontend": 1, "validator": 3, "compiler": 4, "link": 5, "timeout": 6},
    "launcher": {"link": 3, "fault": 4, "load": 5},
    "compiler": {"refused": 3},
    "validator": {"refused": 3},
}
BUILD_LEFTOVERS = {"src", "jstg", "ghc"}


def verdict(expect: dict, result: subprocess.CompletedProcess, out: Path | None) -> list[str]:
    """Every way `result` differs from one level of an EXPECT; empty when it matches."""
    problems = []
    tool, phase, status = expect["tool"], expect["phase"], expect["status"]
    if PHASES.get(tool, {}).get(phase) != status:
        problems.append(f"EXPECT names {tool} phase {phase} with status {status}, which freeze §7.3 does not")
    if result.returncode != status:
        problems.append(f"exit status {result.returncode}, expected {status} ({phase})")
    text = (result.stdout or "") + (result.stderr or "")
    if expect["diagnostic"] not in text:
        problems.append(f"diagnostic {expect['diagnostic']!r} not in the output")
    if tool == "build" and out is not None and out.exists():
        left = {p.name for p in out.iterdir()}
        if not left <= BUILD_LEFTOVERS:
            problems.append(f"output directory holds {sorted(left - BUILD_LEFTOVERS)}")
    return problems


def expand(argv: list[str], values: dict[str, list[str]]) -> list[str]:
    """Replace each `{name}` element by its values; a placeholder inside a longer element is refused."""
    out = []
    for a in argv:
        if a.startswith("{") and a.endswith("}"):
            out.extend(values[a[1:-1]])
        elif "{" in a:
            raise ValueError(f"placeholder inside {a!r}")
        else:
            out.append(a)
    return out
