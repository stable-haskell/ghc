#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Render the Stackage 9.14 pixel report (JSON/SVG/HTML).

Reads the committed ``stackage-914-conformance.json`` campaign report and
optionally projects Wave-5 (``pixel-matrix-wave5b.json``) and Wave-6
(``*.suite.json`` + ``w6-wave.json``) differential results into one
deterministic pixel-facet summary: every suite x target pair becomes one
pixel, colored by its verdict bucket.

Fail-closed: missing/malformed inputs, broken provenance, unknown verdicts,
or unverified pass claims abort with a non-zero exit and write no output.
Pass verdicts (``pass-exact``/``pass-normalized``) are honored only when
the matching native/target exit codes are both zero and both legs carry
64-hex ``buildKey``/``testKey`` bindings to the same compiled sources
(INV-TEST-004 same-source provenance). ``semantic-mismatch`` claims
without a reproducer are refused. Standard library only.
"""

from __future__ import annotations

import argparse
import hashlib
import html
import json
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

import run_stackage_w6_diff as w6driver

SCHEMA = 1
SUITE_TYPE = "exitcode-stdio-1.0"
SNAPSHOT = "stackage-914"

PIXEL_TARGETS = ("native-ghc914", "jvm-temurin25", "jvm-graalvm25")
WAVE6_TARGETS = ("wave6-native", "wave6-target")
ALL_TARGET_ORDER = PIXEL_TARGETS + WAVE6_TARGETS

REQUIRED_TOP_KEYS = frozenset({
    "snapshot",
    "upstream",
    "compiler",
    "targetId",
    "artifactAbi",
    "seedConfig",
    "cacheHits",
    "cacheMisses",
    "packageCount",
    "packages",
})

REQUIRED_SUITE_KEYS = frozenset({
    "package",
    "suite",
    "origin",
    "suiteType",
    "profile",
    "nativeExit",
    "targetExit",
    "verdict",
    "graalExit",
    "graalVerdict",
    "repro",
    "buildKey",
    "testKey",
})

PASS_VERDICTS = ("pass-exact", "pass-normalized")

# Note [B3 Pixel-report single pass]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``build_report`` tallied its cells in five separate passes (bucket
# assignment, target/bucket counts, suite set, temurin sum, graal
# sum).  The fold assigns buckets and accumulates every summary
# figure in one pass over ``cells``; the sort stays exactly where it
# was (bucket assignment never affected its keys), so cell order and
# every summary figure are unchanged.  The small membership tuples
# below gain O(1) frozenset companions for the per-cell/per-suite
# ``in`` checks (``startswith`` call sites keep their tuples, which
# that API requires).
_PASS_VERDICT_SET = frozenset(PASS_VERDICTS)
_PIXEL_TARGET_SET = frozenset(PIXEL_TARGETS)

ALLOWED_VERDICTS = {
    "pass-exact",
    "pass-normalized",
    "test-failure-parity",
    "compile-failure:ghc-compile-failure",
}

ALLOWED_SUBSTRINGS = (
    "missing-deps",
    "build-failed",
    "unpack",
    "hash-mismatch",
    "no-cabal",
    "cabal-parse",
    "driver-compile",
    "semantic-mismatch:driver",
)

ALLOWED_PREFIXES = (
    "compile-failure:jvm-",
    "compile-failure:graalvm-",
    "semantic-mismatch:native-exit=",
    "fail-closed:",
)

NOTRUN_PREFIXES = (
    "not-run:",
    "temurin-not-run",
    "graal-not-run",
    "native-not-built",
)

REFUSED_VERDICTS = ("pending", "timeout")
_REFUSED_VERDICT_SET = frozenset(REFUSED_VERDICTS)

HEX64 = re.compile(r"[0-9a-f]{64}\Z")

BUCKET_COLORS = {
    "pass": (0x22, 0xC5, 0x5E),
    "parity": (0x06, 0xB6, 0xD4),
    "blocked": (0xA8, 0x55, 0xF7),
    "mismatch": (0xEF, 0x44, 0x44),
    "not-built": (0x33, 0x41, 0x55),
}

BUCKET_DESCRIPTIONS = {
    "pass": "byte-identical differential pass on both legs",
    "parity": "both legs failed identically (test-failure parity)",
    "blocked": "could not build or run (unsupported code, missing deps)",
    "mismatch": "legs diverged (native vs target output/exit differ)",
    "not-built": "no result recorded for this suite on this target",
}


class PixelError(ValueError):
    """Fail-closed validation failure: no output may be emitted."""


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def _load_json(path: Path) -> object:
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except FileNotFoundError:
        raise PixelError("missing input: %s" % path)
    except (OSError, json.JSONDecodeError) as exc:
        raise PixelError("malformed JSON %s: %s" % (path, exc))


def _verdict_allowed(verdict: object) -> bool:
    if not isinstance(verdict, str):
        return False
    if verdict in _REFUSED_VERDICT_SET:
        return False
    if verdict in ALLOWED_VERDICTS:
        return True
    if any(sub in verdict for sub in ALLOWED_SUBSTRINGS):
        return True
    return verdict.startswith(ALLOWED_PREFIXES + NOTRUN_PREFIXES)


def _check_hex64(value: object, field: str, where: str) -> None:
    if not isinstance(value, str) or not HEX64.match(value):
        raise PixelError(
            "bad provenance %s for %s: expected 64-hex %s"
            % (field, where, repr(value)))


def _validate_suite(suite: object) -> dict:
    if not isinstance(suite, dict):
        raise PixelError("suite record must be an object: %r" % (suite,))
    missing = sorted(REQUIRED_SUITE_KEYS - set(suite))
    if missing:
        raise PixelError(
            "suite %s missing keys: %s"
            % (suite.get("suite", "?"), ",".join(missing)))
    where = "%s:%s" % (suite.get("package"), suite.get("suite"))
    if suite["suiteType"] != SUITE_TYPE:
        raise PixelError(
            "suite %s: only %s suites run, got %r"
            % (where, SUITE_TYPE, suite["suiteType"]))
    for key in ("verdict", "graalVerdict"):
        verdict = suite[key]
        if not _verdict_allowed(verdict):
            raise PixelError(
                "suite %s: verdict not in taxonomy: %r" % (where, verdict))
    _check_hex64(suite["buildKey"], "buildKey", where)
    _check_hex64(suite["testKey"], "testKey", where)
    if suite["verdict"] in _PASS_VERDICT_SET and not (
            suite.get("nativeExit") == 0 and suite.get("targetExit") == 0):
        raise PixelError(
            "suite %s: unverified temurin pass claim %r "
            "(nativeExit=%r targetExit=%r)"
            % (where, suite["verdict"],
               suite.get("nativeExit"), suite.get("targetExit")))
    if suite["graalVerdict"] in _PASS_VERDICT_SET and not (
            suite.get("nativeExit") == 0 and suite.get("graalExit") == 0):
        raise PixelError(
            "suite %s: unverified graal pass claim %r "
            "(nativeExit=%r graalExit=%r)"
            % (where, suite["graalVerdict"],
               suite.get("nativeExit"), suite.get("graalExit")))
    for key in ("verdict", "graalVerdict"):
        verdict = suite[key]
        if (isinstance(verdict, str)
                and verdict.startswith("semantic-mismatch:")
                and not suite.get("repro")):
            raise PixelError(
                "suite %s: diverged %s %r carries no reproducer"
                % (where, key, verdict))
    return suite


def load_conformance(path: Path) -> tuple[dict, str]:
    """Load and validate the campaign report; return (doc, sha256)."""
    if not path.is_file():
        raise PixelError("missing input: %s" % path)
    doc = _load_json(path)
    if not isinstance(doc, dict):
        raise PixelError("conformance report must be a JSON object")
    missing = sorted(REQUIRED_TOP_KEYS - set(doc))
    if missing:
        raise PixelError(
            "conformance report missing keys: %s" % ",".join(missing))
    if doc["snapshot"] != SNAPSHOT:
        raise PixelError(
            "conformance snapshot must be %r, got %r"
            % (SNAPSHOT, doc["snapshot"]))
    for key in ("upstream", "compiler", "targetId", "artifactAbi",
                "seedConfig"):
        if not doc[key]:
            raise PixelError(
                "conformance provenance %s must be non-empty" % key)
    packages = doc["packages"]
    if not isinstance(packages, list) or not packages:
        raise PixelError("conformance packages must be a non-empty list")
    if doc["packageCount"] != len(packages):
        raise PixelError(
            "packageCount %r != %d packages on disk"
            % (doc["packageCount"], len(packages)))
    for package in packages:
        if not isinstance(package, dict):
            raise PixelError("package record must be an object")
        for key in ("name", "version", "profile", "wave", "buildStatus",
                    "suites"):
            if key not in package:
                raise PixelError(
                    "package %s missing key: %s"
                    % (package.get("name", "?"), key))
        if not isinstance(package["suites"], list):
            raise PixelError(
                "package %s suites must be a list" % package.get("name"))
        for suite in package["suites"]:
            _validate_suite(suite)
    return doc, _sha256_file(path)


def bucket_of(verdict: str) -> str:
    """Map a pixel verdict to its coarse bucket (unknowns raise)."""
    if verdict == "w6-pass":
        return "pass"
    if verdict == "w6-unbuilt":
        return "not-built"
    if verdict.startswith("w6-fail:"):
        tail = verdict[len("w6-fail:"):]
        if tail in ("compile-frontend", "th-impurity", "c-ffi-symbol"):
            return "blocked"
        return "mismatch"
    if verdict in _PASS_VERDICT_SET or verdict == "native-pass":
        return "pass"
    if verdict == "test-failure-parity":
        return "parity"
    if verdict.startswith("semantic-mismatch:") or verdict.startswith(
            "native-fail:") or verdict.startswith("fail-closed:"):
        return "mismatch"
    if verdict in NOTRUN_PREFIXES or verdict.startswith(NOTRUN_PREFIXES):
        return "not-built"
    if (verdict.startswith("compile-failure:")
            or any(sub in verdict for sub in ALLOWED_SUBSTRINGS)):
        return "blocked"
    raise PixelError("cannot bucket unknown verdict: %r" % (verdict,))


def _conformance_cells(doc: dict) -> list[dict]:
    cells: list[dict] = []
    for package in doc["packages"]:
        for suite in package["suites"]:
            native_exit = suite.get("nativeExit")
            if native_exit == 0:
                native = "native-pass"
            elif native_exit is None:
                native = "native-not-built"
            else:
                native = "native-fail:%d" % native_exit
            base = {"package": package["name"], "suite": suite["suite"]}
            cells.append({**base, "target": "native-ghc914",
                          "verdict": native, "origin": suite["origin"]})
            cells.append({**base, "target": "jvm-temurin25",
                          "verdict": suite["verdict"],
                          "origin": suite["origin"]})
            cells.append({**base, "target": "jvm-graalvm25",
                          "verdict": suite["graalVerdict"],
                          "origin": suite["origin"]})
    return cells


def _wave6_cells(report_dir: Path) -> tuple[list[dict], dict]:
    """Validate a Wave-6 report dir and project its suites to cells."""
    if not report_dir.is_dir():
        raise PixelError("missing wave dir: %s" % report_dir)
    problems = w6driver.check_report_dir(report_dir)
    if problems:
        raise PixelError(
            "wave-6 report dir refused: %s" % "; ".join(problems))
    wave_path = report_dir / "w6-wave.json"
    if not wave_path.is_file():
        raise PixelError("missing wave summary: %s" % wave_path)
    wave = _load_json(wave_path)
    if not isinstance(wave, dict):
        raise PixelError("w6-wave.json must be an object")
    cells: list[dict] = []
    for path in sorted(report_dir.glob("*.suite.json")):
        try:
            suite_doc = w6driver.parse_suite_report(path)
        except (ValueError, OSError) as exc:
            raise PixelError("wave-6 suite refused %s: %s" % (path.name, exc))
        source = suite_doc.get("source_sha256")
        if not isinstance(source, str) or not HEX64.match(source):
            raise PixelError(
                "wave-6 suite %s:%s lacks same-source sha256 "
                "(INV-TEST-004)" % (suite_doc.get("package"),
                                    suite_doc.get("suite")))
        classification = suite_doc["classification"]
        for target, rc_key in (("wave6-native", "native_rc"),
                               ("wave6-target", "target_rc")):
            rc = suite_doc.get(rc_key)
            if rc is None:
                leg = "unbuilt"
            elif rc == 0 and classification == "pass":
                leg = "pass"
            else:
                leg = "fail:%s" % classification
            cells.append({
                "package": suite_doc["package"],
                "suite": suite_doc["suite"],
                "target": target,
                "verdict": "w6-%s" % leg,
                "origin": suite_doc.get("origin", "probe"),
                "source_sha256": source,
            })
    counts: dict[str, int] = {}
    for cell in cells:
        bucket = bucket_of(cell["verdict"])
        counts[bucket] = counts.get(bucket, 0) + 1
    return cells, {"wave": 6, "suites": len(cells) // 2, "cells": len(cells),
                   "counts": counts}


def _wave5_cells(pixel_path: Path) -> tuple[list[dict], dict]:
    """Validate a Wave-5B pixel rollup and project its cells."""
    if not pixel_path.is_file():
        raise PixelError("missing wave-5 pixel file: %s" % pixel_path)
    payload = _load_json(pixel_path)
    if not isinstance(payload, dict):
        raise PixelError("wave-5 pixel rollup must be an object")
    if payload.get("wave") != "5B":
        raise PixelError(
            "wave-5 pixel rollup must name wave 5B, got %r"
            % (payload.get("wave"),))
    raw_cells = payload.get("cells")
    if not isinstance(raw_cells, list) or not raw_cells:
        raise PixelError("wave-5 pixel rollup carries no cells")
    cells: list[dict] = []
    for cell in raw_cells:
        if not isinstance(cell, dict):
            raise PixelError("wave-5 cell must be an object")
        for key in ("package", "suite", "target", "verdict"):
            if key not in cell:
                raise PixelError("wave-5 cell missing key: %s" % key)
        if cell["target"] not in _PIXEL_TARGET_SET:
            raise PixelError(
                "wave-5 cell has unknown target: %r" % (cell["target"],))
        if not _verdict_allowed(cell["verdict"]):
            raise PixelError(
                "wave-5 cell verdict not in taxonomy: %r"
                % (cell["verdict"],))
        cells.append({
            "package": cell["package"],
            "suite": cell["suite"],
            "target": cell["target"],
            "verdict": cell["verdict"],
            "origin": "wave5b-probe",
        })
    return cells, {"wave": "5B", "suites": len({(c["package"], c["suite"])
                                                for c in cells}),
                   "cells": len(cells)}


def build_report(conformance: Path, wave_dir: Path | None,
                 wave5_pixel: Path | None) -> dict:
    """Build the deterministic pixel-report document (raises on refusal)."""
    doc, digest = load_conformance(conformance)
    cells = _conformance_cells(doc)
    waves: list[dict] = []
    if wave_dir is not None:
        extra, summary = _wave6_cells(wave_dir)
        cells.extend(extra)
        waves.append(summary)
    if wave5_pixel is not None:
        extra, summary = _wave5_cells(wave5_pixel)
        cells.extend(extra)
        waves.append(summary)
    # See Note [B3 Pixel-report single pass]: one tally pass assigns
    # buckets and accumulates every summary figure (the sort keeps its
    # exact position: bucket assignment never affected its keys).
    targets: dict[str, int] = {}
    buckets: dict[str, int] = {}
    suite_keys: set[tuple[str, str]] = set()
    temurin = 0
    graal = 0
    for cell in cells:
        bucket = bucket_of(str(cell["verdict"]))
        cell["bucket"] = bucket
        target = cell["target"]
        targets[target] = targets.get(target, 0) + 1
        buckets[bucket] = buckets.get(bucket, 0) + 1
        suite_keys.add((cell["package"], cell["suite"]))
        if cell["verdict"] in _PASS_VERDICT_SET:
            if target == "jvm-temurin25":
                temurin += 1
            elif target == "jvm-graalvm25":
                graal += 1
    cells.sort(key=lambda c: (c["package"], c["suite"], c["target"]))
    suites = sorted(suite_keys)
    return {
        "schema": SCHEMA,
        "provenance": {
            "snapshot": doc["snapshot"],
            "upstream": doc["upstream"],
            "compiler": doc["compiler"],
            "targetId": doc["targetId"],
            "artifactAbi": doc["artifactAbi"],
            "seedConfig": doc["seedConfig"],
            "conformance_sha256": digest,
            "waves": waves,
        },
        "targets": sorted(targets),
        "cells": cells,
        "summary": {
            "suites": len(suites),
            "cells": len(cells),
            "targets": targets,
            "buckets": buckets,
            "temurinPassed": temurin,
            "graalPassed": graal,
        },
    }


def _rgb(bucket: str) -> tuple[int, int, int]:
    return BUCKET_COLORS[bucket]


def render_svg(report: dict) -> str:
    """Render the deterministic SVG raster (one pixel per cell)."""
    cell_px, label_w, top_h, legend_h = 14, 300, 44, 96
    suites = sorted({(c["package"], c["suite"]) for c in report["cells"]})
    targets = [t for t in ALL_TARGET_ORDER if t in report["summary"]["targets"]]
    targets += sorted(t for t in report["summary"]["targets"]
                      if t not in ALL_TARGET_ORDER)
    lookup = {(c["package"], c["suite"], c["target"]): c["bucket"]
              for c in report["cells"]}
    width = label_w + len(targets) * cell_px + 12
    height = top_h + len(suites) * cell_px + legend_h
    out: list[str] = [
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" '
        'role="img" aria-label="Stackage 9.14 pixel report">' % (width, height),
        "<title>Stackage 9.14 pixel report: %d suites x %d targets</title>"
        % (len(suites), len(targets)),
    ]
    prov = report["provenance"]
    out.append(
        '<text x="8" y="18" font-size="13" font-weight="bold">'
        "Stackage 9.14 pixel report (%d cells)</text>" % len(report["cells"]))
    out.append(
        '<text x="8" y="34" font-size="10" fill="#555">%s</text>'
        % html.escape("%s %s / %s (%s)" % (
            prov["snapshot"], prov["upstream"], prov["compiler"],
            prov["conformance_sha256"][:12]), quote=True))
    for j, target in enumerate(targets):
        out.append(
            '<text x="%d" y="%d" font-size="9" text-anchor="middle">%s</text>'
            % (label_w + j * cell_px + cell_px // 2, top_h - 8,
               html.escape(target, quote=True)))
    for i, (package, suite) in enumerate(suites):
        y = top_h + i * cell_px
        out.append(
            '<text x="8" y="%d" font-size="9">%s</text>'
            % (y + 11, html.escape("%s:%s" % (package, suite), quote=True)))
        for j, target in enumerate(targets):
            bucket = lookup.get((package, suite, target), "not-built")
            r, g, b = _rgb(bucket)
            out.append(
                '<rect x="%d" y="%d" width="%d" height="%d" '
                'fill="#%02x%02x%02x"><title>%s</title></rect>'
                % (label_w + j * cell_px, y, cell_px - 1, cell_px - 1,
                   r, g, b, html.escape(
                       "%s:%s %s %s" % (package, suite, target, bucket),
                       quote=True)))
    ly = top_h + len(suites) * cell_px + 22
    for k, bucket in enumerate(("pass", "parity", "blocked", "mismatch",
                                "not-built")):
        r, g, b = _rgb(bucket)
        x = 8 + k * 200
        count = report["summary"]["buckets"].get(bucket, 0)
        out.append(
            '<rect x="%d" y="%d" width="12" height="12" '
            'fill="#%02x%02x%02x"/>' % (x, ly, r, g, b))
        out.append(
            '<text x="%d" y="%d" font-size="10">%s (%d) %s</text>'
            % (x + 16, ly + 11, html.escape(bucket, quote=True), count,
               html.escape(BUCKET_DESCRIPTIONS[bucket], quote=True)))
    out.append("</svg>")
    return "\n".join(out) + "\n"


def render_html(report: dict, svg: str) -> str:
    """Render the deterministic HTML summary embedding the SVG raster."""
    prov = report["provenance"]
    summary = report["summary"]
    lines: list[str] = [
        "<!DOCTYPE html>",
        '<html lang="en"><head><meta charset="utf-8">',
        "<title>Stackage 9.14 pixel report</title>",
        "<style>body{font-family:sans-serif;max-width:1100px;margin:auto}"
        "table{border-collapse:collapse;font-size:12px}"
        "td,th{border:1px solid #999;padding:3px 8px}"
        ".pass{color:#15803d}.mismatch{color:#b91c1c}</style>",
        "</head><body>",
        "<h1>Stackage 9.14 pixel report</h1>",
        "<h2>Provenance (INV-TEST-004)</h2>",
        "<ul>",
        "<li>snapshot: %s</li>" % html.escape(str(prov["snapshot"])),
        "<li>upstream: %s</li>" % html.escape(str(prov["upstream"])),
        "<li>compiler: %s</li>" % html.escape(str(prov["compiler"])),
        "<li>target: %s</li>" % html.escape(str(prov["targetId"])),
        "<li>artifact ABI: %s</li>" % html.escape(str(prov["artifactAbi"])),
        "<li>seeds: %s</li>" % html.escape(str(prov["seedConfig"])),
        "<li>conformance sha256: <code>%s</code></li>"
        % html.escape(str(prov["conformance_sha256"])),
        "</ul>",
    ]
    if prov["waves"]:
        lines.append("<h2>Projected waves</h2><ul>")
        for wave in prov["waves"]:
            lines.append("<li>%s</li>" % html.escape(json.dumps(
                wave, sort_keys=True)))
        lines.append("</ul>")
    lines.append(
        "<h2>Summary</h2><p>%d suites, %d cells; temurin passed %d, "
        "graal passed %d.</p>"
        % (summary["suites"], summary["cells"],
           summary["temurinPassed"], summary["graalPassed"]))
    lines.append(
        "<table><tr><th>target</th><th>cells</th></tr>")
    for target in sorted(summary["targets"]):
        lines.append("<tr><td>%s</td><td>%d</td></tr>"
                     % (html.escape(target), summary["targets"][target]))
    lines.append("</table>")
    lines.append(
        "<table><tr><th>bucket</th><th>cells</th><th>meaning</th></tr>")
    for bucket in ("pass", "parity", "blocked", "mismatch", "not-built"):
        lines.append("<tr><td>%s</td><td>%d</td><td>%s</td></tr>"
                     % (html.escape(bucket),
                        summary["buckets"].get(bucket, 0),
                        html.escape(BUCKET_DESCRIPTIONS[bucket])))
    lines.append("</table>")
    lines.append("<h2>Raster</h2>")
    lines.append(svg)
    lines.append("<h2>Cells</h2>")
    lines.append("<table><tr><th>package</th><th>suite</th><th>target</th>"
                 "<th>verdict</th><th>bucket</th></tr>")
    for cell in report["cells"]:
        lines.append(
            '<tr><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>'
            % (html.escape(str(cell["package"])),
               html.escape(str(cell["suite"])),
               html.escape(str(cell["target"])),
               html.escape(str(cell["verdict"])),
               html.escape(str(cell["bucket"]))))
    lines.append("</table>")
    lines.append(
        "<p>Rendered by <code>scripts/render_stackage_pixel_report.py</code> "
        "from the committed conformance report; unverified claims are "
        "refused, never rendered green.</p>")
    lines.append("</body></html>")
    return "\n".join(lines) + "\n"


def render_all(report: dict, out_dir: Path) -> dict[str, Path]:
    """Write JSON/SVG/HTML atomically; return the three paths."""
    payload = json.dumps(report, indent=2, sort_keys=True) + "\n"
    svg = render_svg(report)
    page = render_html(report, svg)
    paths = {
        "json": out_dir / "stackage-pixel-report.json",
        "svg": out_dir / "stackage-pixel-report.svg",
        "html": out_dir / "stackage-pixel-report.html",
    }
    out_dir.mkdir(parents=True, exist_ok=True)
    tmp_paths = {}
    try:
        for key, text in (("json", payload), ("svg", svg), ("html", page)):
            tmp = paths[key].with_suffix(paths[key].suffix + ".tmp")
            tmp.write_text(text, encoding="utf-8")
            tmp_paths[key] = tmp
        for key, tmp in tmp_paths.items():
            tmp.replace(paths[key])
    finally:
        for tmp in tmp_paths.values():
            try:
                if tmp.exists():
                    tmp.unlink()
            except OSError:
                pass
    return paths


def build_parser() -> argparse.ArgumentParser:
    """CLI parser for the Stackage pixel-report renderer."""
    ap = argparse.ArgumentParser(description=__doc__)
    sub = ap.add_subparsers(dest="command", required=True)
    for name in ("render", "check"):
        sp = sub.add_parser(name, help="%s the pixel report" % name)
        sp.add_argument("--conformance", required=True,
                        help="stackage-914-conformance.json input")
        sp.add_argument("--wave-dir", default=None,
                        help="Wave-6 report dir (*.suite.json + w6-wave.json)")
        sp.add_argument("--wave5-pixel", default=None,
                        help="Wave-5B pixel rollup (pixel-matrix-wave5b.json)")
        if name == "render":
            sp.add_argument("--out-dir", required=True,
                            help="output directory for JSON/SVG/HTML")
    return ap


def main(argv: list[str] | None = None) -> int:
    """Entry point: validate (and optionally render); fail closed."""
    args = build_parser().parse_args(argv)
    try:
        report = build_report(
            Path(args.conformance),
            Path(args.wave_dir) if args.wave_dir else None,
            Path(args.wave5_pixel) if args.wave5_pixel else None)
    except PixelError as exc:
        print("stackage-pixel-report: refused: %s" % exc, file=sys.stderr)
        return 1
    if args.command == "check":
        print("stackage-pixel-report: ok: %d cells, %d suites"
              % (report["summary"]["cells"], report["summary"]["suites"]))
        return 0
    try:
        paths = render_all(report, Path(args.out_dir))
    except OSError as exc:
        print("stackage-pixel-report: write failed: %s" % exc,
              file=sys.stderr)
        return 1
    print("stackage-pixel-report: wrote %s %s %s"
          % (paths["json"], paths["svg"], paths["html"]))
    return 0


if __name__ == "__main__":
    sys.exit(main())
