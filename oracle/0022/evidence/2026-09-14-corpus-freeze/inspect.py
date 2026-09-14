#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Freeze inspection prototype for the Goal 0022 corpus.

Reads the JSTG v2 documents of one program, computes the top-level bindings
reachable from `entry`, and gives each a verdict under the Goal 0022 subset
(ADR 0012). Prints one line per reachable binding with the reasons it would be
refused. This is a prototype of admission, not the compiler's implementation.
"""
import json
import os
import sys


def key(ident):
    return json.dumps(ident, sort_keys=True, separators=(",", ":"))


def load(dirpath):
    docs = {}
    for f in sorted(os.listdir(dirpath)):
        d = json.load(open(os.path.join(dirpath, f)))
        docs[d["module"]["name"]] = d
    return docs


SUPPORTED_REPS = {"int", "word", "int8", "int16", "int32", "int64", "word8",
                  "word16", "word32", "word64", "float", "double", "lifted"}


def analyse(docs, entry_module):
    top = {}        # key(id) -> (module, binder, rhs or string item)
    program_modules = set(docs)
    for mod, d in docs.items():
        for item in d["bindings"]:
            if item["kind"] == "string":
                top[key(item["binder"]["id"])] = (mod, item["binder"], item)
            else:
                for b in item["binds"]:
                    top[key(b["binder"]["id"])] = (mod, b["binder"], b["rhs"])
    entry = [k for k, (m, b, r) in top.items()
             if m == entry_module and b["id"].get("name") == "entry" and "ord" not in b["id"]]
    if not entry:
        return [("<entry>", ["no exported entry binding"])]
    seen, order, verdicts = set(), [], {}
    stack = list(entry)
    while stack:
        k = stack.pop()
        if k in seen:
            continue
        seen.add(k)
        order.append(k)
        mod, binder, rhs = top[k]
        reasons, refs = [], []
        check_binding(binder, rhs, top, program_modules, reasons, refs, docs[mod])
        verdicts[k] = reasons
        for r in refs:
            if r in top and r not in seen:
                stack.append(r)
    return [(describe(top[k][1]["id"]), verdicts[k]) for k in order]


def describe(i):
    s = i.get("module", "") + "." + i["name"] if "module" in i else i["name"]
    return s + (f"#{i['ord']}" if "ord" in i else "")


def check_binding(binder, rhs, top, program_modules, reasons, refs, doc):
    for rep in binder.get("reps", []):
        if rep not in SUPPORTED_REPS:
            reasons.append(f"binder rep {rep}")
    if rhs.get("kind") == "string":
        reasons.append("string literal (Addr#)")
        return
    if rhs["kind"] == "con":
        for a in rhs["args"]:
            arg(a, {}, top, program_modules, reasons, refs, value_only=True)
        if rhs.get("ticks"):
            reasons.append("ticks")
        return
    if rhs["update"] != "reentrant":
        reasons.append(f"top-level closure update={rhs['update']} (thunk/CAF)")
    if not rhs["args"]:
        reasons.append("zero-arity top-level closure")
    env = {key(a["id"]): ("arg", a) for a in rhs["args"]}
    expr(rhs["body"], env, top, program_modules, reasons, refs)


def arity_of(k, env, top, program_modules):
    if k in env:
        kind, info = env[k]
        return kind, info
    if k in top:
        mod, binder, rhs = top[k]
        if rhs.get("kind") == "closure":
            return "top-fun", len(rhs["args"])
        return "top-value", None
    return "external", None


def arg(a, env, top, program_modules, reasons, refs, value_only=False):
    if "lit" in a:
        lit(a["lit"], reasons)
        return
    k = key(a["var"])
    refs.append(k)
    kind, info = arity_of(k, env, top, program_modules)
    if kind == "top-fun":
        reasons.append(f"function value {describe(a['var'])}")
    elif kind == "external":
        ext(a["var"], program_modules, reasons, as_value=True)
    elif kind == "join":
        reasons.append(f"join point used as value {describe(a['var'])}")


def ext(i, program_modules, reasons, as_value=False, nargs=0):
    if i.get("unit") == "main" and i.get("module") in program_modules:
        return
    reasons.append(f"external {'value' if as_value else 'call'} {describe(i)} ({i.get('unit')})")


def lit(l, reasons):
    if l["l"] not in ("number", "char", "float", "double"):
        reasons.append(f"literal {l['l']}")
    if l["l"] == "number" and l["type"] == "bignat":
        reasons.append("bignat literal")


def expr(e, env, top, program_modules, reasons, refs):
    t = e["e"]
    if t == "app":
        k = key(e["fun"])
        refs.append(k)
        kind, info = arity_of(k, env, top, program_modules)
        n = len(e["args"])
        if kind == "top-fun":
            if n != info:
                reasons.append(f"call {describe(e['fun'])} with {n} args, arity {info}")
        elif kind == "join":
            if n != info:
                reasons.append(f"jump {describe(e['fun'])} with {n} args, arity {info}")
        elif kind in ("arg", "case", "alt"):
            if n > 0:
                reasons.append(f"unknown call of {describe(e['fun'])}")
        elif kind == "let-con" or kind == "top-value":
            if n > 0:
                reasons.append(f"call of a constructor value {describe(e['fun'])}")
        elif kind == "external":
            ext(e["fun"], program_modules, reasons, nargs=n)
        for a in e["args"]:
            arg(a, env, top, program_modules, reasons, refs)
    elif t == "lit":
        lit(e["lit"], reasons)
    elif t == "con":
        for a in e["args"]:
            arg(a, env, top, program_modules, reasons, refs)
    elif t == "op":
        if e["op"]["k"] != "primop":
            reasons.append(f"operation {e['op']['k']}")
        for a in e["args"]:
            arg(a, env, top, program_modules, reasons, refs)
    elif t == "case":
        expr(e["scrut"], env, top, program_modules, reasons, refs)
        env2 = dict(env)
        env2[key(e["binder"]["id"])] = ("case", None)
        for alt in e["alts"]:
            env3 = dict(env2)
            for b in alt["binders"]:
                env3[key(b["id"])] = ("alt", None)
            if alt["con"]["c"] == "lit":
                lit(alt["con"]["lit"], reasons)
            expr(alt["rhs"], env3, top, program_modules, reasons, refs)
    elif t in ("let", "let-no-escape"):
        env2 = dict(env)
        for b in e["binds"]:
            r = b["rhs"]
            k = key(b["binder"]["id"])
            if t == "let-no-escape" and r["kind"] == "closure":
                env2[k] = ("join", len(r["args"]))
            elif r["kind"] == "con":
                env2[k] = ("let-con", None)
            else:
                env2[k] = ("let-closure", None)
                reasons.append(f"let-bound closure {describe(b['binder']['id'])} update={r['update']}")
        for b in e["binds"]:
            r = b["rhs"]
            if r["kind"] == "closure":
                env3 = dict(env2)
                for a in r["args"]:
                    env3[key(a["id"])] = ("arg", a)
                expr(r["body"], env3, top, program_modules, reasons, refs)
            else:
                for a in r["args"]:
                    arg(a, env2, top, program_modules, reasons, refs)
        expr(e["body"], env2, top, program_modules, reasons, refs)
    elif t == "tick":
        reasons.append("tick")
        expr(e["body"], env, top, program_modules, reasons, refs)
    else:
        reasons.append(f"unknown expression {t}")


def main():
    root = sys.argv[1]
    for pid in sorted(os.listdir(root)):
        for opt in ("-O0", "-O1"):
            d = os.path.join(root, pid, opt, "jstg")
            if not os.path.isdir(d):
                continue
            docs = load(d)
            entry_module = pid if pid in docs else sorted(docs)[-1]
            res = analyse(docs, entry_module)
            refused = [(n, r) for n, r in res if r]
            verdict = "INSIDE" if not refused else "REFUSED"
            sizes = sum(os.path.getsize(os.path.join(d, f)) for f in os.listdir(d))
            req = sorted({x for doc in docs.values() for x in doc["requires"]})
            print(f"{pid:<11} {opt} {verdict:<8} reachable={len(res)} bytes={sizes} requires={req}")
            for n, r in refused:
                print(f"    {n}: {'; '.join(sorted(set(r)))}")


if __name__ == "__main__":
    main()
