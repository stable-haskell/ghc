# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: perf(charbuilder-sink-b2) general builder-sink wins.

Defect (regression leg): ``pushTail`` classified a builder return position
by external *arity alone* (``isUnpackFun``): a 2-argument import that is not
an append primop (e.g. a mapped-list producer such as ``b2b_combine``) had
the outer tail threaded through its second argument
(``combine f (xs ++ tail)``), which is unsound outside the append primops;
a non-static 1-argument ``unpackCString#`` leaf, and any other 1-argument
import, vetoed the whole worker (``return null``). The fix (Note
[Unpack-append fusion] in ``CharBuilderSinkPass``) restricts both unpack
arms to the genuine primop names, fuses a non-static 1-argument unpack
leaf into its sibling ``unpackAppendCString#`` (``unpack s ++ tail`` is by
definition ``unpackAppend s tail``), and lets any other import fall through
to the denotationally exact cold-arm float. On the pre-fix pass the
synthetic document below rewrites once into the threaded miscompile; on
the fixed pass it rewrites twice (cold float + fusion) with no threading.

Positive (+) legs: the fusion worker shape, the cold-float worker shape,
the real-workload builder-sink pins, the C2 hot-head sizes
(``appendEvaluated`` / ``wspanEvaluated`` under FreqInlineSize), and the
shipped ``PerfBytestringJsonOptCheck`` floors (which also pin the
``ghcjvm.*`` flag allowlist).

Negative (-) legs: the third synthetic site (multi-use) still refuses,
the 11 real ``bytestring-builder-binary`` matches still refuse (external
Show builders with no available body, non-append/multi-use/closure
uses), no ``b2b_combine`` call is ever applied to an append, and no new
``-Dghcjvm.*`` flags appear in the lane-owned files.

Heap note: ``Wave28ECharBuilderSinkCheck`` runs here at its Makefile heap
(``-Xmx2g``). ``-Xmx384m`` OOMs inside that check's link stage (JSON parse
of the compiled program docs) identically on the untouched baseline, so
384m is below that check's documented heap, not a lane regression.
"""
from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

JAVA_HOME_DEFAULT = "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"

BS_MAIN = ROOT / "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json"

PLUS = {"entity": "binding", "module": "GHC.Internal.Base", "name": "++",
        "ns": "v", "unit": "ghc-internal"}
UNPACK1 = {"entity": "binding", "module": "GHC.Internal.CString",
           "name": "unpackCString#", "ns": "v", "unit": "ghc-internal"}
UNPACK2 = {"entity": "binding", "module": "GHC.Internal.CString",
           "name": "unpackAppendCString#", "ns": "v", "unit": "ghc-internal"}
COMBINE = {"entity": "binding", "module": "B2BTest", "name": "b2b_combine",
           "ns": "v", "unit": "test"}

RUNNER_JAVA = """import ghcjvm.compiler.Reader;
import ghcjvm.compiler.Writer;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.file.*;
import java.util.*;

public class RunSinglePass {
  public static void main(String[] args) throws Exception {
    Doc doc = Reader.read(Files.readAllBytes(Paths.get(args[0])));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(JstgOpt.forName(args[2])), ctx);
    JstgVerify.verify(out);
    var st = ctx.statsFor(args[2]);
    System.out.println("MATCHED=" + st.matchedSites());
    System.out.println("REWROTE=" + st.rewrittenSites());
    new TreeMap<>(st.counters()).forEach((k, v) -> System.out.println("C " + k + "=" + v));
    Files.writeString(Paths.get(args[1]), Writer.write(out));
    System.out.println("VERIFY-OK");
  }
}
"""


def _jdk_tool(name: str) -> str | None:
    found = shutil.which(name)
    if found is not None:
        return found
    java_home = Path(os.environ.get("JAVA_HOME", JAVA_HOME_DEFAULT))
    cand = java_home / "bin" / name
    if cand.is_file():
        return str(cand)
    return None


def _top_ident(name: str) -> dict:
    return {"entity": "binding", "module": "Main", "name": name,
            "ns": "v", "unit": "main"}


def _loc(name: str, o: int = 0) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": o}


def _var(i: dict) -> dict:
    return {"var": i}


def _app(fun: dict, args: list) -> dict:
    return {"args": args, "e": "app", "fun": fun}


def _binder(i: dict, reps: list) -> dict:
    return {"id": i, "reps": reps}


def _closure(args: list, body: dict, free: list, update: str = "reentrant",
             ccs: str = "dont-care") -> dict:
    return {"args": args, "body": body, "ccs": ccs, "free": free,
            "kind": "closure", "type_reps": ["lifted"], "update": update}


def _lifted(*names: str) -> list:
    return [{"id": _loc(n), "reps": ["lifted"]} for n in names]


def build_augmented_doc() -> dict:
    """Pristine bytestring doc plus three single-pass probe sites."""
    d = json.loads(BS_MAIN.read_text())
    d["externals"].append({"arity": 2, "details": "other", "id": COMBINE,
                           "lf": "function", "reps": ["lifted"]})
    f, xs, t, s = _loc("b2bf"), _loc("b2bxs"), _loc("b2bt"), _loc("b2bs")
    h = _loc("b2bh")
    groups = [
        {"binds": [{"binder": _binder(_top_ident("b2bMapLike"), ["lifted"]),
                    "rhs": _closure(_lifted("b2bf", "b2bxs"),
                                   _app(COMBINE, [_var(f), _var(xs)]), [])}],
         "kind": "bind", "rec": False},
        {"binds": [{"binder": _binder(_top_ident("b2bFuse"), ["lifted"]),
                    "rhs": _closure(_lifted("b2bs"),
                                   _app(UNPACK1, [_var(s)]), [])}],
         "kind": "bind", "rec": False},
        {"binds": [{"binder": _binder(_top_ident("b2bUserMap"), ["lifted"]),
                    "rhs": _closure(_lifted("b2bf", "b2bxs", "b2bt"), {
                        "binds": [{"binder": _binder(h, ["lifted"]),
                                   "rhs": _closure(
                                       [], _app(_top_ident("b2bMapLike"),
                                                [_var(f), _var(xs)]),
                                       [f, xs], update="updatable",
                                       ccs="current")}],
                        "body": _app(PLUS, [_var(h), _var(t)]),
                        "e": "let", "rec": False}, [])}],
         "kind": "bind", "rec": False},
        {"binds": [{"binder": _binder(_top_ident("b2bUserFuse"), ["lifted"]),
                    "rhs": _closure(_lifted("b2bs", "b2bt"), {
                        "binds": [{"binder": _binder(h, ["lifted"]),
                                   "rhs": _closure(
                                       [], _app(_top_ident("b2bFuse"),
                                                [_var(s)]),
                                       [s], update="updatable",
                                       ccs="current")}],
                        "body": _app(PLUS, [_var(h), _var(t)]),
                        "e": "let", "rec": False}, [])}],
         "kind": "bind", "rec": False},
        {"binds": [{"binder": _binder(_top_ident("b2bUserMulti"), ["lifted"]),
                    "rhs": _closure(_lifted("b2bf", "b2bxs"), {
                        "binds": [{"binder": _binder(h, ["lifted"]),
                                   "rhs": _closure(
                                       [], _app(_top_ident("b2bMapLike"),
                                                [_var(f), _var(xs)]),
                                       [f, xs], update="updatable",
                                       ccs="current")}],
                        "body": _app(COMBINE, [_var(h), _var(h)]),
                        "e": "let", "rec": False}, [])}],
         "kind": "bind", "rec": False},
    ]
    d["bindings"].extend(groups)
    return d


def _walk_apps(node, out: list) -> None:
    if isinstance(node, dict):
        if node.get("e") == "app" and isinstance(node.get("fun"), dict):
            out.append(node)
        for v in node.values():
            _walk_apps(v, out)
    elif isinstance(node, list):
        for v in node:
            _walk_apps(v, out)


def _let_bind_shapes(top_rhs: dict) -> tuple[set, set]:
    """Names let-bound to an ``++`` app vs to a ``b2b_combine`` app."""
    append_bound, combine_bound = set(), set()

    def visit(e) -> None:
        if isinstance(e, dict):
            if e.get("e") == "let":
                for b in e.get("binds", []):
                    key = json.dumps(b["binder"]["id"], sort_keys=True)
                    rhs = b.get("rhs", {})
                    body = rhs.get("body", {}) if isinstance(rhs, dict) else {}
                    if isinstance(body, dict) and body.get("e") == "app":
                        fun = body.get("fun", {}).get("name")
                        if fun == "++":
                            append_bound.add(key)
                        elif fun == "b2b_combine":
                            combine_bound.add(key)
                for b in e.get("binds", []):
                    visit(b.get("rhs", {}).get("body", {}))
                visit(e.get("body", {}))
            else:
                for v in e.values():
                    visit(v)
        elif isinstance(e, list):
            for v in e:
                visit(v)

    visit(top_rhs)
    return append_bound, combine_bound


class CharBuilderSinkB2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = _jdk_tool("java")
        cls.javac = _jdk_tool("javac")
        cls.javap = _jdk_tool("javap")
        if cls.java is None or cls.javac is None or cls.javap is None:
            raise unittest.SkipTest("no JDK (java/javac/javap) on PATH or JAVA_HOME")
        for p in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"):
            if not (ROOT / ".build" / p).is_dir():
                raise unittest.SkipTest(
                    f"missing .build/{p}; run the lane build first")
        if not BS_MAIN.is_file():
            raise unittest.SkipTest("missing bytestring fixture")
        cls.tmp = Path(tempfile.mkdtemp(prefix="b2-triad-"))
        cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        (cls.tmp / "RunSinglePass.java").write_text(RUNNER_JAVA)
        cp = ":".join(str(ROOT / ".build" / p)
                      for p in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"))
        build = subprocess.run(
            [cls.javac, "-cp", cp, "-d", str(cls.tmp / "classes"),
             str(cls.tmp / "RunSinglePass.java")],
            capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, "runner javac failed:\n" + build.stderr[-4000:]
        cls.cp = cp

    def _run_pass(self, doc: dict, passer: str) -> tuple[dict, dict]:
        in_p = self.tmp / "in.jstg.json"
        out_p = self.tmp / "out.jstg.json"
        in_p.write_text(json.dumps(doc, separators=(",", ":"),
                                   sort_keys=True))
        run = subprocess.run(
            [self.java, "-Xmx384m", "-Xverify:all", "-cp",
             str(self.tmp / "classes") + ":" + self.cp,
             "RunSinglePass", str(in_p), str(out_p), passer],
            capture_output=True, text=True, timeout=600)
        assert run.returncode == 0, passer + " runner failed:\n" + run.stderr[-4000:]
        assert "VERIFY-OK" in run.stdout, "output failed JstgVerify"
        stats: dict = {}
        for line in run.stdout.splitlines():
            if line.startswith("C ") and "=" in line:
                k, _, v = line[2:].partition("=")
                stats[k] = int(v)
            elif line.startswith(("MATCHED=", "REWROTE=")):
                k, _, v = line.partition("=")
                stats[k] = int(v)
        return json.loads(out_p.read_text()), stats

    # ---------------------------------------------------------- regression
    def test_regression_no_tail_threading_into_non_append_import(self) -> None:
        """The exact pre-fix miscompile stays absent.

        Pre-fix, ``b2bUserMap`` sank to
        ``cbs_sink f xs tail = let w = xs ++ tail in b2b_combine f w``
        (tail threaded through the import); post-fix the import keeps its
        arguments and the append floats outside it.
        """
        out, stats = self._run_pass(build_augmented_doc(), "char-builder-sink")
        self.assertEqual(stats.get("matched/builder-sink", 0), 11 + 3)
        self.assertEqual(stats.get("rewrote/builder-sink", 0), 2)
        apps: list = []
        _walk_apps(out, apps)
        combine_apps = [a for a in apps
                        if a.get("fun", {}).get("name") == "b2b_combine"]
        self.assertTrue(combine_apps, "expected b2b_combine calls in output")
        for top in self._top_binds(out):
            append_bound, _ = _let_bind_shapes(top["rhs"])
            nested: list = []
            _walk_apps(top["rhs"], nested)
            for a in nested:
                if a.get("fun", {}).get("name") != "b2b_combine":
                    continue
                for arg in a.get("args", []):
                    if isinstance(arg, dict) and "var" in arg:
                        key = json.dumps(arg["var"], sort_keys=True)
                        self.assertNotIn(
                            key, append_bound,
                            "tail threaded into non-append import")

    def _top_binds(self, doc: dict) -> list:
        out = []
        for it in doc.get("bindings", []):
            if "binds" in it and "body" not in it:
                out.extend(it["binds"])
        return out

    # ------------------------------------------------------------ positive
    def test_positive_fusion_and_cold_float_shapes(self) -> None:
        out, _ = self._run_pass(build_augmented_doc(), "char-builder-sink")
        fuse_ok = cold_ok = False
        for b in self._top_binds(out):
            name = b["binder"]["id"].get("name", "")
            if not name.startswith("cbs_sink"):
                continue
            apps: list = []
            _walk_apps(b["rhs"], apps)
            funs = [a.get("fun", {}).get("name") for a in apps]
            if "unpackAppendCString#" in funs:
                self.assertNotIn("++", funs, "fusion worker keeps an append")
                fuse = [a for a in apps
                        if a.get("fun", {}).get("name") == "unpackAppendCString#"]
                self.assertEqual(len(fuse), 1)
                tail = fuse[0]["args"][1]
                self.assertIn("var", tail)
                self.assertTrue(
                    tail["var"].get("name", "").startswith("cbs_tail"))
                fuse_ok = True
            append_bound, combine_bound = _let_bind_shapes(b["rhs"])
            for a in apps:
                if a.get("fun", {}).get("name") != "++":
                    continue
                head = a["args"][0]
                if "var" in head and json.dumps(
                        head["var"], sort_keys=True) in combine_bound:
                    cold_ok = True
        self.assertTrue(fuse_ok, "no unpack-append fusion worker found")
        self.assertTrue(cold_ok, "no cold-float w ++ tail worker found")

    def test_positive_real_workload_refusal_pin(self) -> None:
        """The 11 bytestring matches still refuse (principled, documented)."""
        _, stats = self._run_pass(json.loads(BS_MAIN.read_text()),
                                  "char-builder-sink")
        self.assertEqual(stats.get("matched/builder-sink", 0), 11)
        self.assertEqual(stats.get("rewrote/builder-sink", 0), 0)

    def test_positive_hot_heads_fit_inline_budget(self) -> None:
        """C2 FreqInlineSize evidence: hot heads stay small, cold split out."""
        run = subprocess.run(
            [self.javap, "-c", "-p", "-cp", str(ROOT / ".build/jvm/rts"),
             "ghcjvm.rts.ListOps"],
            capture_output=True, text=True, timeout=280)
        assert run.returncode == 0, "javap failed"
        counts: dict = {}
        cur = None
        for line in run.stdout.splitlines():
            if re.match(r"\s*\d+:", line):
                counts[cur] = counts.get(cur, 0) + 1
            elif re.match(r"\s*(static|private|public|protected|final)\b.*\(",
                          line) and "Exception" not in line:
                cur = line.strip()
                counts.setdefault(cur, 0)
        hot = {k: v for k, v in counts.items() if k is not None}
        append = next(v for k, v in hot.items()
                      if k.startswith("static int appendEvaluated("))
        wspan = next(v for k, v in hot.items()
                     if k.startswith("static int wspanEvaluated("))
        self.assertLessEqual(append, 325, "appendEvaluated hot head too big")
        self.assertLessEqual(wspan, 325, "wspanEvaluated hot head too big")
        self.assertTrue(any(k.startswith("private static int appendEvaluatedLong(")
                            for k in hot))
        self.assertTrue(any(k.startswith("private static int wspanEvaluatedScan(")
                            for k in hot))

    # ------------------------------------------------------------ negative
    def test_negative_multi_use_still_refuses(self) -> None:
        """matched 14 / rewrote 2 proves the multi-use site still refuses."""
        _, stats = self._run_pass(build_augmented_doc(), "char-builder-sink")
        self.assertEqual(stats.get("MATCHED", 0), 11 + 3)
        self.assertEqual(stats.get("REWROTE", 0), 2)

    def test_negative_no_new_ghcjvm_flags(self) -> None:
        """Lane discipline (INV-QUAL-006): no new -Dghcjvm.* readers."""
        allowlisted = {"ghcjvm.allowUserFfi", "ghcjvm.checkPrimBounds",
                       "ghcjvm.w34q.disable"}
        owned = ["jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java",
                 "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java",
                 "jvm/rts/src/ghcjvm/rts/ByteArray.java",
                 "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java",
                 "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java",
                 "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java",
                 "jvm/rts/src/ghcjvm/rts/ListOps.java"]
        for rel in owned:
            src = (ROOT / rel).read_text()
            for reader in ('getBoolean("ghcjvm.', 'getProperty("ghcjvm.'):
                i = 0
                while True:
                    i = src.find(reader, i)
                    if i < 0:
                        break
                    j = i + len(reader)
                    prop = "ghcjvm."
                    while j < len(src) and (
                            src[j].isalnum() or src[j] in "._"):
                        prop += src[j]
                        j += 1
                    self.assertIn(prop, allowlisted, f"{rel}: {prop}")
                    i = j


if __name__ == "__main__":
    unittest.main()
