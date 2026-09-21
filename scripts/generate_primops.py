#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Generate the checked-in GHC-JVM primop table from pinned primops.txt.pp.

Reads the pinned GHC ``primops.txt.pp`` (see ``primops/PIN.json``), emits
585 table rows plus refusing compiler/RTS stubs, failing test skeletons,
and documentation rows under ``primops/generated/``.

Does not rewrite production ``Primops.java`` or ``Admission.java``.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import shutil
import sys
from dataclasses import asdict, dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PIN_PATH = ROOT / "primops" / "PIN.json"
TARGET_DEFINED_PATH = ROOT / "primops" / "target_defined.json"
IMPLEMENTED_NAMES_PATH = ROOT / "primops" / "implemented-names.txt"
GENERATED = ROOT / "primops" / "generated"


@dataclass(frozen=True)
class PrimopRow:
    index: int
    internal_name: str
    name: str
    category: str
    section: str
    operand_reps: list[str]
    result_reps: list[str]
    can_fail: bool
    effect_class: str
    target_defined: bool
    implemented: bool
    vector: str
    type_sig: str


@dataclass
class ParseState:
    section: str = ""
    defaults_effect: str = "NoEffect"


def die(msg: str, code: int = 1) -> None:
    print(f"generate_primops: {msg}", file=sys.stderr)
    raise SystemExit(code)


def load_pin() -> dict:
    if not PIN_PATH.is_file():
        die(f"missing pin file {PIN_PATH}")
    return json.loads(PIN_PATH.read_text(encoding="utf-8"))


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def candidate_sources(pin: dict) -> list[Path]:
    rel = pin["relative_path"]
    env = Path(__import__("os").environ["PRIMOPS_TXT"]) if "PRIMOPS_TXT" in __import__("os").environ else None
    out: list[Path] = []
    if env is not None:
        out.append(env)
    out.append(ROOT / ".cache" / "ghc-native" / "src" / rel)
    # Sibling main-tree cache (worktree bootstrap may not copy .cache).
    sibling = ROOT.parent / "jvm-ghc" / ".cache" / "ghc-native" / "src" / Path(rel)
    out.append(sibling)
    out.append(ROOT / pin["vendor_path"])
    return out


def resolve_source(pin: dict, *, require: bool) -> Path | None:
    expected = pin["sha256"]
    seen: list[str] = []
    for path in candidate_sources(pin):
        if not path.is_file():
            seen.append(f"missing:{path}")
            continue
        digest = sha256_file(path)
        if digest != expected:
            seen.append(f"hash-mismatch:{path}:{digest}")
            continue
        return path
    if require:
        obtain = "\n".join(f"  - {line}" for line in pin.get("obtain", []))
        detail = "\n".join(f"  - {s}" for s in seen) or "  (no candidates)"
        die(
            "pinned primops.txt.pp not found or hash mismatch (fail closed).\n"
            f"expected sha256={expected}\ntried:\n{detail}\nobtain:\n{obtain}"
        )
    return None


def strip_line_comment(line: str) -> str:
    if "--" not in line:
        return line
    # Keep strings intact: comments in this file never sit inside quotes on
    # attribute lines we care about; attribute values use { ... } blocks.
    return line.split("--", 1)[0]


def split_top_arrows(sig: str) -> list[str]:
    parts: list[str] = []
    buf: list[str] = []
    depth_paren = 0
    depth_unboxed = 0
    i = 0
    while i < len(sig):
        if sig.startswith("(#", i):
            depth_unboxed += 1
            buf.append("(#")
            i += 2
            continue
        if sig.startswith("#)", i):
            depth_unboxed = max(0, depth_unboxed - 1)
            buf.append("#)")
            i += 2
            continue
        ch = sig[i]
        if ch == "(":
            depth_paren += 1
            buf.append(ch)
            i += 1
            continue
        if ch == ")":
            depth_paren = max(0, depth_paren - 1)
            buf.append(ch)
            i += 1
            continue
        if ch == "-" and i + 1 < len(sig) and sig[i + 1] == ">" and depth_paren == 0 and depth_unboxed == 0:
            parts.append("".join(buf).strip())
            buf = []
            i += 2
            continue
        buf.append(ch)
        i += 1
    tail = "".join(buf).strip()
    if tail:
        parts.append(tail)
    return [p for p in parts if p]


def split_unboxed_tuple(inner: str) -> list[str]:
    parts: list[str] = []
    buf: list[str] = []
    depth_paren = 0
    depth_unboxed = 0
    i = 0
    while i < len(inner):
        if inner.startswith("(#", i):
            depth_unboxed += 1
            buf.append("(#")
            i += 2
            continue
        if inner.startswith("#)", i):
            depth_unboxed = max(0, depth_unboxed - 1)
            buf.append("#)")
            i += 2
            continue
        ch = inner[i]
        if ch == "(":
            depth_paren += 1
            buf.append(ch)
            i += 1
            continue
        if ch == ")":
            depth_paren = max(0, depth_paren - 1)
            buf.append(ch)
            i += 1
            continue
        if ch == "," and depth_paren == 0 and depth_unboxed == 0:
            parts.append("".join(buf).strip())
            buf = []
            i += 1
            continue
        buf.append(ch)
        i += 1
    tail = "".join(buf).strip()
    if tail:
        parts.append(tail)
    return [p for p in parts if p]


def normalize_rep(rep: str) -> str:
    return re.sub(r"\s+", " ", rep.strip())


def explode_result(res: str) -> list[str]:
    res = normalize_rep(res)
    if res.startswith("(#") and res.endswith("#)"):
        inner = res[2:-2].strip()
        if not inner:
            return []  # (# #) void
        return [normalize_rep(p) for p in split_unboxed_tuple(inner)]
    return [res]


def parse_type_sig(sig: str) -> tuple[list[str], list[str]]:
    sig = normalize_rep(sig)
    if not sig:
        return [], []
    parts = split_top_arrows(sig)
    if not parts:
        return [], []
    if len(parts) == 1:
        return [], explode_result(parts[0])
    operands = [normalize_rep(p) for p in parts[:-1]]
    results = explode_result(parts[-1])
    return operands, results


def extract_type_and_attrs(body_lines: list[str]) -> tuple[str, str, dict[str, str]]:
    """Return (category_maybe_empty, type_sig, attrs) from a primop block body."""
    text = "\n".join(strip_line_comment(l) for l in body_lines)
    # Split off trailing haddock { ... } at brace depth, then attributes after `with`.
    # Strategy: find `with` at line-start-ish outside braces.
    attrs: dict[str, str] = {}
    with_idx = None
    depth = 0
    i = 0
    while i < len(text):
        ch = text[i]
        if ch == "{":
            depth += 1
            i += 1
            continue
        if ch == "}":
            depth = max(0, depth - 1)
            i += 1
            continue
        if depth == 0 and text.startswith("with", i) and (i == 0 or text[i - 1].isspace()):
            # ensure not part of a longer word
            end = i + 4
            if end >= len(text) or text[end].isspace() or text[end] == "\n":
                with_idx = i
                break
        i += 1

    head = text if with_idx is None else text[:with_idx]
    attr_text = "" if with_idx is None else text[with_idx + 4 :]

    # Remove haddock { ... } blocks from head for type extraction.
    cleaned: list[str] = []
    depth = 0
    for ch in head:
        if ch == "{":
            depth += 1
            continue
        if ch == "}":
            depth = max(0, depth - 1)
            continue
        if depth == 0:
            cleaned.append(ch)
    head_clean = "".join(cleaned)

    # Parse attributes: key = value, value may be {...} or a token.
    if attr_text.strip():
        attrs.update(parse_attrs(attr_text))

    tokens = head_clean.split()
    category = ""
    type_tokens: list[str] = []
    if tokens and tokens[0] in ("Compare", "GenPrimOp"):
        category = tokens[0]
        type_tokens = tokens[1:]
    else:
        type_tokens = tokens
    type_sig = normalize_rep(" ".join(type_tokens))
    return category, type_sig, attrs


def parse_attrs(attr_text: str) -> dict[str, str]:
    attrs: dict[str, str] = {}
    # Tokenise by finding key = value pairs.
    pos = 0
    text = attr_text
    key_re = re.compile(
        r"\b(effect|out_of_line|commutable|code_size|work_free|cheap|strictness|"
        r"fixity|vector|deprecated_msg|div_like|defined_bits|can_fail_warning)\s*=\s*"
    )
    while True:
        m = key_re.search(text, pos)
        if not m:
            break
        key = m.group(1)
        i = m.end()
        if i < len(text) and text[i] == "{":
            depth = 0
            j = i
            while j < len(text):
                if text[j] == "{":
                    depth += 1
                elif text[j] == "}":
                    depth -= 1
                    if depth == 0:
                        j += 1
                        break
                j += 1
            attrs[key] = text[i:j].strip()
            pos = j
        else:
            mval = re.match(r"(\S+)", text[i:])
            if not mval:
                break
            attrs[key] = mval.group(1)
            pos = i + mval.end()
    return attrs


def parse_primops(source_text: str, *, target_defined: set[str], implemented: set[str]) -> list[PrimopRow]:
    lines = source_text.splitlines()
    state = ParseState()
    rows: list[PrimopRow] = []
    i = 0
    index = 0
    while i < len(lines):
        raw = lines[i]
        line = strip_line_comment(raw).rstrip()
        stripped = line.strip()
        if not stripped or stripped.startswith("#"):
            i += 1
            continue
        if stripped.startswith("section "):
            m = re.match(r'section\s+"([^"]*)"', stripped)
            state.section = m.group(1) if m else stripped
            i += 1
            continue
        if stripped == "defaults":
            # consume default attribute block until blank-ish section break
            j = i + 1
            block: list[str] = []
            while j < len(lines):
                raw_line = lines[j]
                s = strip_line_comment(raw_line).strip()
                if s.startswith("section ") or re.match(r"^primop\s+\S+", s) or re.match(r"^primtype\b", s):
                    break
                if s.startswith("----"):
                    break
                # Notes after the defaults keys are commentary only; stop once we
                # leave the attribute list (a non-empty non-attribute line).
                if s and not re.match(
                    r"^(effect|out_of_line|commutable|code_size|work_free|cheap|strictness|"
                    r"fixity|vector|deprecated_msg|div_like|defined_bits|can_fail_warning)\s*=",
                    s,
                ):
                    break
                if s:
                    block.append(s)
                j += 1
            attrs = parse_attrs("\n".join(block))
            if "effect" in attrs:
                state.defaults_effect = attrs["effect"].rstrip(".`")
            i = j
            continue
        if re.match(r"^primtype\b", stripped):
            i += 1
            # skip attributes belonging to primtype
            while i < len(lines):
                s = strip_line_comment(lines[i]).strip()
                if (
                    not s
                    or re.match(r"^primop\s+\S+", s)
                    or re.match(r"^primtype\b", s)
                    or s.startswith("section ")
                    or s.startswith("----")
                    or s.startswith("#")
                ):
                    break
                i += 1
            continue
        if re.match(r"^primop\s+\S+", stripped):
            # First line: primop Internal "name" [Category] [type...]
            m = re.match(
                r'primop\s+(\S+)\s+"([^"]+)"\s*(.*)$',
                stripped,
            )
            if not m:
                die(f"unparseable primop line {i + 1}: {raw}")
            internal, name, rest = m.group(1), m.group(2), m.group(3)
            body = [rest] if rest.strip() else []
            j = i + 1
            while j < len(lines):
                s = strip_line_comment(lines[j]).strip()
                if not s:
                    # blank lines inside a block are allowed before `with` / type cont
                    # Peek ahead: if next non-empty is primop/primtype/section/defaults/#/----, stop
                    k = j + 1
                    while k < len(lines) and not strip_line_comment(lines[k]).strip():
                        k += 1
                    if k >= len(lines):
                        break
                    nxt = strip_line_comment(lines[k]).strip()
                    if (
                        re.match(r"^primop\s+\S+", nxt)
                        or re.match(r"^primtype\b", nxt)
                        or nxt.startswith("section ")
                        or nxt.startswith("defaults")
                        or nxt.startswith("#")
                        or nxt.startswith("----")
                    ):
                        break
                    body.append("")
                    j += 1
                    continue
                if (
                    re.match(r"^primop\s+\S+", s)
                    or re.match(r"^primtype\b", s)
                    or s.startswith("section ")
                    or s.startswith("defaults")
                    or s.startswith("#")
                    or s.startswith("----")
                ):
                    break
                body.append(strip_line_comment(lines[j]))
                j += 1
            cat_rest, type_sig, attrs = extract_type_and_attrs(body)
            category = cat_rest
            if not category:
                die(f"missing category for primop {name} at line {i + 1}")
            effect = attrs.get("effect", state.defaults_effect).rstrip(".`")
            # Normalize known typo/punctuation in source comments attached to values.
            if effect not in {"NoEffect", "CanFail", "ReadWriteEffect", "ThrowsException"}:
                # Tolerate trailing punctuation already stripped; otherwise fail closed.
                die(f"unknown effect {effect!r} for primop {name} at line {i + 1}")
            operands, results = parse_type_sig(type_sig)
            if category == "Compare" and not type_sig:
                die(f"Compare primop {name} missing type at line {i + 1}")
            index += 1
            rows.append(
                PrimopRow(
                    index=index,
                    internal_name=internal,
                    name=name,
                    category=category,
                    section=state.section,
                    operand_reps=operands,
                    result_reps=results,
                    can_fail=(effect == "CanFail"),
                    effect_class=effect,
                    target_defined=(name in target_defined),
                    implemented=(name in implemented),
                    vector=attrs.get("vector", "[]"),
                    type_sig=type_sig,
                )
            )
            i = j
            continue
        i += 1
    return rows


def load_implemented() -> set[str]:
    if not IMPLEMENTED_NAMES_PATH.is_file():
        die(f"missing {IMPLEMENTED_NAMES_PATH}")
    names = [ln.strip() for ln in IMPLEMENTED_NAMES_PATH.read_text(encoding="utf-8").splitlines() if ln.strip()]
    if len(names) != 240:
        die(f"expected 240 implemented names, found {len(names)}")
    return set(names)


def load_target_defined() -> set[str]:
    data = json.loads(TARGET_DEFINED_PATH.read_text(encoding="utf-8"))
    names = set(data["names"])
    # Sanity: every edge_row primop is in names.
    for edge in data.get("edge_rows", []):
        for n in edge["primops"]:
            if n not in names:
                die(f"edge {edge['id']} names {n} missing from target_defined.names")
    if len(data.get("edge_rows", [])) != 11:
        die(f"expected 11 D5 edge_rows, found {len(data.get('edge_rows', []))}")
    return names


def write_table(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    jsonl = out_dir / "table.jsonl"
    tsv = out_dir / "table.tsv"
    meta = out_dir / "table.meta.json"
    with jsonl.open("w", encoding="utf-8", newline="\n") as f:
        for row in rows:
            f.write(json.dumps(asdict(row), separators=(",", ":"), ensure_ascii=False))
            f.write("\n")
    headers = [
        "index",
        "internal_name",
        "name",
        "category",
        "section",
        "operand_reps",
        "result_reps",
        "can_fail",
        "effect_class",
        "target_defined",
        "implemented",
        "vector",
        "type_sig",
    ]
    with tsv.open("w", encoding="utf-8", newline="\n") as f:
        f.write("\t".join(headers) + "\n")
        for row in rows:
            vals = [
                str(row.index),
                row.internal_name,
                row.name,
                row.category,
                row.section.replace("\t", " "),
                json.dumps(row.operand_reps, separators=(",", ":")),
                json.dumps(row.result_reps, separators=(",", ":")),
                "true" if row.can_fail else "false",
                row.effect_class,
                "true" if row.target_defined else "false",
                "true" if row.implemented else "false",
                row.vector.replace("\t", " "),
                row.type_sig.replace("\t", " "),
            ]
            f.write("\t".join(vals) + "\n")
    meta.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "row_count": len(rows),
                "distinct_names": len({r.name for r in rows}),
                "implemented_count": sum(1 for r in rows if r.implemented),
                "target_defined_count": sum(1 for r in rows if r.target_defined),
                "can_fail_count": sum(1 for r in rows if r.can_fail),
            },
            indent=2,
            sort_keys=True,
        )
        + "\n",
        encoding="utf-8",
    )


def java_string(s: str) -> str:
    return json.dumps(s, ensure_ascii=False)


def write_compiler_stubs(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "RefusingPrimopTable.java"
    refused = [r for r in rows if not r.implemented]
    lines = [
        "// SPDX-License-Identifier: Apache-2.0",
        "// GENERATED by scripts/generate_primops.py — do not edit.",
        "// Not wired into production compiler. Future Admission/Primops dual-read may import this.",
        "package ghcjvm.compiler.primops.generated;",
        "",
        "import java.util.Collections;",
        "import java.util.LinkedHashMap;",
        "import java.util.Map;",
        "",
        "/** Refusing stubs for every GHC primop not yet implemented in Primops.java. */",
        "public final class RefusingPrimopTable {",
        "  private RefusingPrimopTable() {}",
        "",
        "  public static final class Row {",
        "    public final String internalName;",
        "    public final String name;",
        "    public final String[] operandReps;",
        "    public final String[] resultReps;",
        "    public final boolean canFail;",
        "    public final String effectClass;",
        "    public final boolean targetDefined;",
        "",
        "    public Row(String internalName, String name, String[] operandReps, String[] resultReps,",
        "        boolean canFail, String effectClass, boolean targetDefined) {",
        "      this.internalName = internalName;",
        "      this.name = name;",
        "      this.operandReps = operandReps;",
        "      this.resultReps = resultReps;",
        "      this.canFail = canFail;",
        "      this.effectClass = effectClass;",
        "      this.targetDefined = targetDefined;",
        "    }",
        "  }",
        "",
        "  private static final Map<String, Row> BY_INTERNAL;",
        "  static {",
        "    Map<String, Row> m = new LinkedHashMap<>();",
    ]
    for r in refused:
        op = ", ".join(java_string(x) for x in r.operand_reps)
        res = ", ".join(java_string(x) for x in r.result_reps)
        lines.append(
            "    m.put("
            + java_string(r.internal_name)
            + ", new Row("
            + java_string(r.internal_name)
            + ", "
            + java_string(r.name)
            + ", new String[] {"
            + op
            + "}, new String[] {"
            + res
            + "}, "
            + ("true" if r.can_fail else "false")
            + ", "
            + java_string(r.effect_class)
            + ", "
            + ("true" if r.target_defined else "false")
            + "));"
        )
    lines += [
        "    BY_INTERNAL = Collections.unmodifiableMap(m);",
        "  }",
        "",
        "  public static Map<String, Row> all() { return BY_INTERNAL; }",
        "",
        "  /** Always refuses: production emitters live in Primops.java until Goal 0024 wiring. */",
        "  public static void refuse(String name) {",
        "    throw new UnsupportedOperationException(\"primop not implemented: \" + name);",
        "  }",
        "}",
        "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")


def write_rts_stubs(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "RefusingPrimopRts.java"
    refused = [r for r in rows if not r.implemented]
    lines = [
        "// SPDX-License-Identifier: Apache-2.0",
        "// GENERATED by scripts/generate_primops.py — do not edit.",
        "// Not wired into production RTS.",
        "package ghcjvm.rts.primops.generated;",
        "",
        "import java.util.Collections;",
        "import java.util.LinkedHashSet;",
        "import java.util.Set;",
        "",
        "/** Refusing RTS entry points for unimplemented primops (skeleton only). */",
        "public final class RefusingPrimopRts {",
        "  private RefusingPrimopRts() {}",
        "",
        "  private static final Set<String> REFUSED;",
        "  static {",
        "    Set<String> s = new LinkedHashSet<>();",
    ]
    # Unique by external name for RTS surface (duplicates: vector vs array share names).
    seen: set[str] = set()
    for r in refused:
        if r.name in seen:
            continue
        seen.add(r.name)
        lines.append(f"    s.add({java_string(r.name)});")
    lines += [
        "    REFUSED = Collections.unmodifiableSet(s);",
        "  }",
        "",
        "  public static Set<String> refusedNames() { return REFUSED; }",
        "",
        "  public static void refuse(String name) {",
        "    throw new UnsupportedOperationException(\"RTS primop not implemented: \" + name);",
        "  }",
        "}",
        "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")


def write_test_skeletons(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "test_unimplemented_primop_skeletons.py"
    refused = [r for r in rows if not r.implemented]
    # Keep skeleton compact: one parameterized module listing names.
    names = []
    seen: set[str] = set()
    for r in refused:
        if r.name in seen:
            continue
        seen.add(r.name)
        names.append(r.name)
    body = [
        "#!/usr/bin/env python3",
        "# SPDX-License-Identifier: Apache-2.0",
        "# GENERATED by scripts/generate_primops.py — do not edit.",
        "# Failing skeletons for unimplemented primops. Not wired into make check yet.",
        '"""Each unimplemented primop must eventually gain a differential case.',
        "",
        "These tests fail on purpose until Goal 0024 family WPs implement the op.",
        '"""',
        "from __future__ import annotations",
        "",
        "import unittest",
        "",
        "UNIMPLEMENTED = [",
    ]
    for n in names:
        body.append(f"    {json.dumps(n)},")
    body += [
        "]",
        "",
        "",
        "class UnimplementedPrimopSkeletons(unittest.TestCase):",
        "    def test_count(self) -> None:",
        f"        self.assertEqual(len(UNIMPLEMENTED), {len(names)})",
        "",
        "    def test_each_still_unimplemented(self) -> None:",
        "        # Placeholder: replace with conformance runner cases per family.",
        "        remaining = list(UNIMPLEMENTED)",
        "        self.assertTrue(remaining, 'skeleton list unexpectedly empty')",
        "        self.fail(",
        "            f'{len(remaining)} primops still lack differential evidence; '",
        "            'see primops/generated/doc-rows.md'",
        "        )",
        "",
        "",
        "if __name__ == '__main__':",
        "    unittest.main()",
        "",
    ]
    path.write_text("\n".join(body), encoding="utf-8")


def write_doc_rows(rows: list[PrimopRow], out_dir: Path) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    path = out_dir / "doc-rows.md"
    lines = [
        "<!-- SPDX-License-Identifier: Apache-2.0 -->",
        "<!-- GENERATED by scripts/generate_primops.py — do not edit. -->",
        "",
        "# Primop table (generated)",
        "",
        f"Rows: {len(rows)}. Implemented: {sum(1 for r in rows if r.implemented)}. "
        f"CanFail: {sum(1 for r in rows if r.can_fail)}. "
        f"Target-defined: {sum(1 for r in rows if r.target_defined)}.",
        "",
        "| # | name | operands | results | CanFail | effect | TD | impl | section |",
        "|---|---|---|---|---|---|---|---|---|",
    ]
    for r in rows:
        op = ", ".join(r.operand_reps) if r.operand_reps else "—"
        res = ", ".join(r.result_reps) if r.result_reps else "—"
        lines.append(
            f"| {r.index} | `{r.name}` | `{op}` | `{res}` | "
            f"{'Y' if r.can_fail else 'N'} | {r.effect_class} | "
            f"{'Y' if r.target_defined else 'N'} | {'Y' if r.implemented else 'N'} | {r.section} |"
        )
    lines.append("")
    path.write_text("\n".join(lines), encoding="utf-8")


def generate_into(out_dir: Path, source: Path, pin: dict) -> list[PrimopRow]:
    target_defined = load_target_defined()
    implemented = load_implemented()
    text = source.read_text(encoding="utf-8")
    rows = parse_primops(text, target_defined=target_defined, implemented=implemented)
    expected = pin["expected_primop_rows"]
    if len(rows) != expected:
        die(f"expected {expected} primop rows, parsed {len(rows)}")
    distinct = len({r.name for r in rows})
    if distinct != pin["expected_distinct_names"]:
        die(f"expected {pin['expected_distinct_names']} distinct names, got {distinct}")
    # Every implemented name must appear.
    table_names = {r.name for r in rows}
    missing = sorted(implemented - table_names)
    if missing:
        die(f"implemented names missing from GHC table: {missing[:10]}")
    extra_flags = [r.name for r in rows if r.implemented and r.name not in implemented]
    if extra_flags:
        die(f"internal implemented flag inconsistency: {extra_flags[:10]}")
    impl_rows = [r for r in rows if r.implemented]
    # Duplicate external names: implemented flag is by name, so both rows mark implemented.
    # Count distinct implemented names.
    if len({r.name for r in impl_rows}) != 240:
        die(f"expected 240 distinct implemented names in table, got {len({r.name for r in impl_rows})}")

    write_table(rows, out_dir)
    write_compiler_stubs(rows, out_dir / "compiler-stubs")
    write_rts_stubs(rows, out_dir / "rts-stubs")
    write_test_skeletons(rows, out_dir / "test-skeletons")
    write_doc_rows(rows, out_dir)
    (out_dir / "SOURCE_SHA256").write_text(sha256_file(source) + "\n", encoding="utf-8")
    return rows


def sync_vendor_if_needed(source: Path, pin: dict) -> None:
    vendor = ROOT / pin["vendor_path"]
    vendor.parent.mkdir(parents=True, exist_ok=True)
    if not vendor.is_file() or sha256_file(vendor) != pin["sha256"]:
        if sha256_file(source) != pin["sha256"]:
            die("refusing to vendor a source that does not match PIN.json sha256")
        shutil.copy2(source, vendor)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--out",
        type=Path,
        default=GENERATED,
        help="output directory (default: primops/generated)",
    )
    parser.add_argument(
        "--check-only",
        action="store_true",
        help="generate to a temp dir and exit (used by check_primops)",
    )
    args = parser.parse_args(argv)
    pin = load_pin()
    source = resolve_source(pin, require=True)
    assert source is not None
    if not args.check_only:
        # Keep vendor byte-identical to the resolved pin.
        sync_vendor_if_needed(source, pin)
    generate_into(args.out, source, pin)
    print(f"generate_primops: wrote {pin['expected_primop_rows']} rows to {args.out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
