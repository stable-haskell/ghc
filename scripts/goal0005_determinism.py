#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §10: are builds byte-identical?

  goal0005_determinism.py whole  --evidence DIR [--clones 3]
  goal0005_determinism.py subset --evidence DIR [--builds 20]

A build's record is its `ghc_jvm.py build` exit status and, when it built, the
SHA-256 of every JSTG document, of every entry in `program.jar`, and of the JAR
itself. The JAR's own digest sees entry order and zip metadata, which the entry
digests do not.

`whole` makes 3 fresh `git clone`s of HEAD, each in its own temporary
directory. In each clone it refuses if `nix build --dry-run` of the frontend
would build anything, then runs `make frontend jvm` and builds every corpus
program at -O0 and -O1. It compares every clone with the first. Three builds
are a count, not a rate bound.

`subset` builds, in this tree, the lexically first program of every §7.2
category, the lexically first program meeting the R2 predicate, and the first
three positive programs with at least two modules. Each is built 20 times at
each level. Build 0 is the reference. Builds 1..19 vary the working directory,
module order, output path, TMPDIR, PYTHONHASHSEED, LC_ALL, TZ, umask,
-dinitial-unique and -dunique-increment (`variation`), and each is compared
with build 0.

Each command writes its records and `<command>-result.json` under DIR. Exit
status: 0 every record matches; 1 a record differs (each difference is listed);
2 usage or a setup failure. `make goal0005-heavy` runs both commands. They are
not part of `make check`, where tests/goal0005/test_determinism_tooling.py
controls the comparison with planted changes.

Not covered, as freeze §2 requires stating: other hosts, other users, other
Nix stores and other JDK or GHC builds; the native harness; files the build
writes outside `jstg/` and `program.jar` (`ghc/` holds GHC's own outputs); the
clones share this machine's store, so a store path that differs by host is not
exercised; 3 clones and 20 builds are counts.
"""
from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

LEVELS = ("-O0", "-O1")
TIMEOUT = 1800
CATEGORIES = tuple(f"P{n:02d}" for n in range(1, 13))
REF_SOURCE = ("-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
              "module Ref (entry) where\nimport GHC.Exts\nentry :: Int# -> Int#\nentry n = n +# 1#\n")


def sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


# Note [B3 corpus metadata caches]
# `category`/`modules` are asked about the same programs over and over:
# `category_firsts` used to re-read every CATEGORY file once per category
# (O(categories * programs) reads), and `build` re-globbed its program on
# every one of its 20 builds. The corpus is a frozen input within a run, so
# memoizing both answers is a pure win; copies are handed out so no caller
# can alias and mutate a cached list.
_CATEGORY_CACHE: dict[str, str] = {}
_MODULES_CACHE: dict[str, list[Path]] = {}


def category(program: Path) -> str:
    key = str(program)
    hit = _CATEGORY_CACHE.get(key)
    if hit is None:
        f = program / "CATEGORY"
        hit = f.read_text(encoding="utf-8").strip() if f.is_file() else ""
        _CATEGORY_CACHE[key] = hit
    return hit


def corpus(root: Path) -> list[Path]:
    base = root / "oracle" / "0005" / "corpus"
    return sorted(p for p in base.iterdir() if p.is_dir() and category(p))


def modules(program: Path) -> list[Path]:
    key = str(program)
    hit = _MODULES_CACHE.get(key)
    if hit is None:
        hit = sorted(p for p in program.glob("*.hs") if p.name != "Main.hs")
        _MODULES_CACHE[key] = hit
    return list(hit)


def record(out: Path, status: int) -> dict[str, str]:
    """The build's status and, when it built, the digest of every document, JAR entry and the JAR."""
    rec = {"status": str(status)}
    if status != 0:
        return rec
    for doc in sorted((out / "jstg").glob("*.jstg.json")):
        rec[f"jstg/{doc.name}"] = sha(doc.read_bytes())
    jar = out / "program.jar"
    rec["program.jar"] = sha(jar.read_bytes())
    with zipfile.ZipFile(jar) as z:
        for info in z.infolist():
            rec[f"jar/{info.filename}"] = sha(z.read(info))
    return rec


def compare(reference: dict[str, dict[str, str]], other: dict[str, dict[str, str]]) -> list[str]:
    """Every `build key` that differs or exists on one side only, in sorted order."""
    diffs = []
    for build in sorted(set(reference) | set(other)):
        a, b = reference.get(build), other.get(build)
        if a is None or b is None:
            diffs.append(f"{build}: only in {'the other' if a is None else 'the reference'}")
            continue
        diffs += [f"{build} {key}" for key in sorted(set(a) | set(b)) if a.get(key) != b.get(key)]
    return diffs


def category_firsts(programs: list[Path]) -> list[Path]:
    # See Note [B3 corpus metadata caches]: one CATEGORY read per program
    # up front (served by the cache however often this is called), then a
    # single in-memory scan per category. The old nested form re-read every
    # CATEGORY file from disk once per category, and scanned twice per
    # category (`any` plus `next`). Same members in CATEGORIES order.
    cats = [(p, category(p)) for p in programs]
    out = []
    for c in CATEGORIES:
        for p, cat in cats:
            if cat == c:
                out.append(p)
                break
    return out


def multi_module(programs: list[Path], n: int = 3) -> list[Path]:
    return [p for p in programs if category(p).startswith("P") and len(modules(p)) >= 2][:n]


def variation(b: int) -> dict:
    """Build b's environment. Build 0 is the reference: no unique flags, umask 022, UTC."""
    return {
        "cwd": ("tmp", "root", "slash")[b % 3],
        "rotate": b,
        "reverse": b % 2 == 1,
        "PYTHONHASHSEED": str(b),
        "LC_ALL": ("C", "en_US.UTF-8")[b % 2],
        "TZ": ("UTC", "Asia/Seoul", "America/Los_Angeles")[b % 3],
        "umask": (0o022, 0o077, 0o002)[b % 3],
        "uniques": None if b == 0 else (1000 * b + 7, 1 + b % 13),
    }


def build(root: Path, program: Path, level: str, out: Path, v: dict | None = None) -> int:
    v = v or variation(0)
    mods = [str(m) for m in modules(program)]
    k = v["rotate"] % len(mods)
    mods = mods[k:] + mods[:k]
    if v["reverse"]:
        mods.reverse()
    argv = [sys.executable, str(root / "scripts" / "ghc_jvm.py"), "build", "--out", str(out), "--entry",
            f"{program.name}.entry", level]
    if v["uniques"] is not None:
        argv += [f"--initial-unique={v['uniques'][0]}", f"--unique-increment={v['uniques'][1]}"]
    work = Path(tempfile.mkdtemp(prefix="goal0005-det-"))
    env = {**os.environ, "TMPDIR": str(work), "PYTHONHASHSEED": v["PYTHONHASHSEED"], "LC_ALL": v["LC_ALL"],
           "TZ": v["TZ"]}
    cwd = {"tmp": work, "root": root, "slash": Path("/")}[v["cwd"]]
    old = os.umask(v["umask"])
    try:
        return procgroup.run([*argv, *mods], cwd=cwd, env=env, timeout=TIMEOUT).returncode
    finally:
        os.umask(old)
        shutil.rmtree(work, ignore_errors=True)


def write(path: Path, data) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data, indent=1, sort_keys=True) + "\n", encoding="utf-8")


def whole(evidence: Path, clones: int) -> int:
    head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=ROOT, capture_output=True, text=True, check=True).stdout.strip()
    records = []
    for i in range(clones):
        tmp = Path(tempfile.mkdtemp(prefix=f"goal0005-clone{i}-"))
        try:
            repo = tmp / "repo"
            subprocess.run(["git", "clone", "--quiet", "--no-hardlinks", str(ROOT), str(repo)], check=True, timeout=1800)
            subprocess.run(["git", "checkout", "--quiet", "--detach", head], cwd=repo, check=True, timeout=600)
            dry = subprocess.run(["nix", "build", "--dry-run", "--impure", "--offline", ".#ghc-jvm-frontend"], cwd=repo,
                                 capture_output=True, text=True, timeout=1200)
            if dry.returncode != 0 or "will be built" in dry.stderr:
                print(f"goal0005_determinism: clone {i}: the frontend would be built; refusing\n{dry.stderr}", file=sys.stderr)
                return 2
            tools = subprocess.run(["make", "frontend", "jvm"], cwd=repo, capture_output=True, text=True, timeout=3600)
            if tools.returncode != 0:
                print(f"goal0005_determinism: clone {i}: make frontend jvm failed\n{tools.stderr[-3000:]}", file=sys.stderr)
                return 2
            rec = {}
            for program in corpus(repo):
                for level in LEVELS:
                    out = tmp / "out" / f"{program.name}{level}"
                    rec[f"{program.name}{level}"] = record(out, build(repo, program, level, out))
            write(evidence / f"whole-clone{i}.json", {"head": head, "records": rec})
            records.append(rec)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)
    diffs = {f"clone{i}": compare(records[0], rec) for i, rec in enumerate(records) if i}
    built = sum(1 for r in records[0].values() if r["status"] == "0")
    write(evidence / "whole-result.json", {"head": head, "clones": clones, "builds_per_clone": len(records[0]),
                                           "built_per_clone": built, "differences": diffs})
    for name, d in diffs.items():
        for line in d:
            print(f"{name}: {line}")
    return 1 if any(diffs.values()) else 0


def reference_flags(work: Path) -> dict[str, list[str]]:
    frontend = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
    ref = {}
    for level in LEVELS:
        d = work / f"reference{level}"
        (d / "src").mkdir(parents=True)
        (d / "src" / "Ref.hs").write_text(REF_SOURCE, encoding="utf-8")
        r = procgroup.run([str(frontend), "--jstg-out", str(d / "jstg"), level, "-no-link", "-outputdir", str(d / "ghc"),
                           "Ref.hs"], cwd=d / "src", timeout=TIMEOUT)
        if r.returncode != 0:
            raise RuntimeError(f"reference module failed at {level}:\n{r.stderr[-3000:]}")
        [doc] = sorted((d / "jstg").glob("*.jstg.json"))
        ref[level] = json.loads(doc.read_bytes())["opt_flags"]
    return ref


def first_r2(programs: list[Path], work: Path) -> Path | None:
    spec = importlib.util.spec_from_file_location("goal0005_classify", ROOT / "scripts" / "goal0005_classify.py")
    classify = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(classify)
    ref = reference_flags(work)
    for program in multi_module(programs, n=len(programs)):
        docs = {}
        for level in LEVELS:
            out = work / f"r2-{program.name}{level}"
            if build(ROOT, program, level, out) != 0:
                break
            docs[level] = [json.loads(p.read_bytes()) for p in sorted((out / "jstg").glob("*.jstg.json"))]
        if len(docs) == len(LEVELS) and classify.classify(f"{program.name}.entry", docs, ref)["r2_at_both_levels"]:
            return program
    return None


def subset(evidence: Path, builds: int) -> int:
    programs = corpus(ROOT)
    with tempfile.TemporaryDirectory(prefix="goal0005-subset-") as tmp:
        work = Path(tmp)
        chosen: dict[str, list[str]] = {}
        for p in category_firsts(programs):
            chosen.setdefault(p.name, []).append(f"first {category(p)}")
        r2 = first_r2(programs, work)
        if r2 is None:
            print("goal0005_determinism: no program meets the R2 predicate", file=sys.stderr)
            return 2
        chosen.setdefault(r2.name, []).append("first R2")
        for p in multi_module(programs):
            chosen.setdefault(p.name, []).append("multi-module")
        # Note [B3 shared variation table]
        # `variation(b)` is pure in `b`; the old code recomputed it three
        # times per build (build call, diff label, records file). One table
        # serves all three uses with identical dicts.
        variations = [variation(b) for b in range(builds)]
        results, diffs = {}, {}
        for name in sorted(chosen):
            program = ROOT / "oracle" / "0005" / "corpus" / name
            for level in LEVELS:
                key = f"{name}{level}"
                runs = []
                for b in range(builds):
                    out = work / "out" / f"{key}-{b}"
                    runs.append(record(out, build(ROOT, program, level, out, variations[b])))
                    shutil.rmtree(out, ignore_errors=True)
                results[key] = runs
                for b in range(1, builds):
                    d = compare({key: runs[0]}, {key: runs[b]})
                    if d:
                        diffs[f"{key} build {b} {json.dumps(variations[b], sort_keys=True)}"] = d
        write(evidence / "subset-records.json", {"chosen": chosen, "builds": builds,
                                                 "variations": variations, "records": results})
        write(evidence / "subset-result.json", {"chosen": chosen, "builds_per_level": builds, "differences": diffs})
    for name, d in diffs.items():
        print(f"{name}: {d}")
    return 1 if diffs else 0


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("command", choices=["whole", "subset"])
    parser.add_argument("--evidence", required=True)
    parser.add_argument("--clones", type=int, default=3)
    parser.add_argument("--builds", type=int, default=20)
    args = parser.parse_args()
    evidence = Path(args.evidence).resolve()
    try:
        return whole(evidence, args.clones) if args.command == "whole" else subset(evidence, args.builds)
    except (RuntimeError, subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        print(f"goal0005_determinism: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
