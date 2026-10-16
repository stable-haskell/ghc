# SPDX-License-Identifier: Apache-2.0
"""Durable 30-slice JVM sweep runner for vecminmax-exact (fp-regress).

Runs the per-shape consumer ghcjvm.compiler.VecMinMaxExactSliceHaskellCheck
over every slice JSTG document and verifies each slice's stdout contract:
local selectors 0..N-1 echoing "n observed" plus the default-arm probe
line "N -1", where N is the slice's slCaseCount. Aggregates the 30 slices
to the full 8064-row verdict (8064 vector rows + 30 default probes).

Heavy-window use (serial, bounded, offline):
  python3 tests/primops/fixtures/vecminmax-exact/run_vecminmaxexact_slices.py \
    --jstg-dir <dir-with-SlNN-jstg> [--shapes 0-29] [--timeout 600]

Dry run (needs only the nix shell for JAVA_HOME, the committed oracle,
and scripts/ -- no JVM run, no JSTG, no GHC): --print-only prints the
exact java commands that would run, deriving per-slice widths from the
committed oracle SHAPES table. Exit 0 on full pass; any slice mismatch,
refusal, timeout, unexpected stderr, or row-count drift fails LOUD with
the exact bytes.

Route and budgets: one java process per slice, serial, executed ONLY via
the committed scripts/jvm_sandbox.launch wrapper (deny-default
sandbox-exec profile: no network, scoped filesystem reads, fixed child
environment with no inherited credentials; wall timeout plus output caps
enforced by the reader, whole process group killed). There is no --java
flag: the launcher is the pinned $JAVA_HOME/bin/java (nix Temurin) and a
missing/unset JAVA_HOME refuses LOUD -- never an arbitrary PATH java and
never the full inherited environment. Per-slice wall timeout is at most
600s and heap at most -Xmx1g (--timeout/--xmx accept lower values only,
never above the fixed maxima); --enable-native-access=ALL-UNNAMED is
always passed so the known FFM warnings are gone and any remaining
stderr fails the slice LOUD. Per-slice stdout/stderr are captured to
--out-dir for evidence (default: a fresh mkdtemp, never the source
tree). Empty, descending, or malformed --shapes selections refuse with
exit 2 and never print a sweep verdict.
"""

from __future__ import annotations

import argparse
import importlib.util
import os
import re
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO_ROOT = HERE.parents[3]
ORACLE_JAVA = (
    REPO_ROOT / "jvm/compiler/test/ghcjvm/compiler/VecMinMaxExactCheck.java"
)
SCRIPTS = REPO_ROOT / "scripts"


def load_module(name: str, path: Path):
    """Load a committed scripts/ wrapper by path (no new framework)."""
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise SystemExit(f"missing committed wrapper: {path}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


sandbox = load_module("vecminmax_jvm_sandbox", SCRIPTS / "jvm_sandbox.py")

SHAPE_RE = re.compile(
    r'new Shape\("([^"]+)",\s*Elem\.(\w+),\s*(\d+),\s*(\d+),\s*(\d+)\)'
)
ROW_RE = re.compile(r"^(\d+) (-?\d+)$")
XMX_RE = re.compile(r"(\d+)([kKmMgG])")

DEFAULT_CP_ENTRIES = (
    ".build/jvm/rts",
    ".build/jvm/compiler",
    ".build/jvm/rts-test",
    ".build/jvm/compiler-test",
)
DEFAULT_CP = os.pathsep.join(DEFAULT_CP_ENTRIES)
CONSUMER = "ghcjvm.compiler.VecMinMaxExactSliceHaskellCheck"

# Fixed maxima (established sweep contract): lower values only, never above.
MAX_XMX_BYTES = 1024**3  # 1g
MAX_TIMEOUT = 600  # seconds of wall clock per slice


def oracle_widths(oracle: Path = ORACLE_JAVA) -> list[tuple[str, int]]:
    """Return [(suffix, slice_width)] for the 30 oracle shapes in order."""
    shapes = SHAPE_RE.findall(oracle.read_text(encoding="utf-8"))
    if len(shapes) != 30:
        raise AssertionError(
            f"oracle {oracle}: want 30 SHAPES rows, found {len(shapes)}"
        )
    out = []
    for suffix, _elem, _bits, lanes, cases in shapes:
        out.append((suffix, 2 * int(cases) * int(lanes) * 2))
    return out


def _shape_int(text: str, spec: str) -> int:
    """One validated shape index, or a LOUD ValueError (never silent)."""
    try:
        value = int(text.strip())
    except ValueError:
        raise ValueError(
            f"--shapes {spec!r}: malformed part {text.strip()!r}"
            " (want n or lo-hi)"
        ) from None
    if value < 0 or value > 29:
        raise ValueError(
            f"--shapes {spec!r}: shape {value} out of range 0-29"
        )
    return value


def parse_shapes(spec: str) -> list[int]:
    """Parse '0-29', '5', or '0,5,7' into a sorted shape list, strictly.

    Every comma-separated part must be non-empty and either an integer or
    a lo-hi range with lo <= hi; every index must be in 0..29. Anything
    else -- an empty spec, an empty part, a descending range, a malformed
    part, an out-of-range index -- raises ValueError LOUD. Bounds are
    checked BEFORE range expansion, so a giant range refuses instead of
    allocating. An empty selection can never reach the sweep verdict.
    """
    if not spec or not spec.strip():
        raise ValueError(
            "--shapes: empty selection (want e.g. 0-29, 5, or 0,5,7)"
        )
    picked: set[int] = set()
    for raw in spec.split(","):
        part = raw.strip()
        if not part:
            raise ValueError(
                f"--shapes {spec!r}: empty part"
                " (no ',,' and no trailing comma)"
            )
        if "-" in part:
            lo_s, hi_s = part.split("-", 1)
            lo = _shape_int(lo_s, spec)
            hi = _shape_int(hi_s, spec)
            if lo > hi:
                raise ValueError(
                    f"--shapes {spec!r}: descending range {part!r}"
                    " (lo > hi refuses; it is never silently empty)"
                )
            picked.update(range(lo, hi + 1))
        else:
            picked.add(_shape_int(part, spec))
    if not picked:
        raise ValueError(f"--shapes {spec!r}: empty selection")
    return sorted(picked)


def parse_xmx(spec: str) -> int:
    """Heap bytes for a validated --xmx value (at most the fixed 1g)."""
    m = XMX_RE.fullmatch(spec.strip())
    if not m:
        raise ValueError(
            f"--xmx {spec!r}: malformed (want e.g. 1g, 512m, 1024m)"
        )
    mult = {"k": 1024, "m": 1024**2, "g": 1024**3}[m.group(2).lower()]
    size = int(m.group(1)) * mult
    if size > MAX_XMX_BYTES:
        raise ValueError(
            f"--xmx {spec!r}: exceeds the fixed 1g maximum"
            " (lower values only)"
        )
    return size


def validate_timeout(seconds: int) -> int:
    """Validate --timeout (1..600s); never above the fixed 600s maximum."""
    if seconds < 1 or seconds > MAX_TIMEOUT:
        raise ValueError(
            f"--timeout {seconds}: outside 1..{MAX_TIMEOUT}s"
            f" (lower values only, never above {MAX_TIMEOUT}s)"
        )
    return seconds


def pinned_java() -> Path:
    """The pinned Temurin launcher; refuses PATH java outright."""
    home = os.environ.get("JAVA_HOME")
    if not home:
        raise ValueError(
            "JAVA_HOME is unset: the sweep runs only on the pinned"
            " Temurin java (the nix shell sets JAVA_HOME); refusing"
            " PATH java"
        )
    exe = Path(home) / "bin" / "java"
    if not exe.is_file():
        raise ValueError(f"pinned java missing under JAVA_HOME: {exe}")
    if not os.access(exe, os.X_OK):
        raise ValueError(f"pinned java not executable: {exe}")
    return exe.resolve()


def resolve_cp(spec: str) -> list[Path]:
    """Split --cp; anchor relative entries at the repo root as abspaths.

    The sandboxed launcher runs with a private cwd, so relative
    class-path entries would silently misresolve; absolutizing here keeps
    the --print-only text and the executed argv identical.
    """
    entries = []
    for raw in spec.split(os.pathsep):
        text = raw.strip()
        if not text:
            raise ValueError(
                "--cp: empty entry (no empty classpath elements"
                " under the sandbox)"
            )
        p = Path(text)
        entries.append(p if p.is_absolute() else REPO_ROOT / p)
    if not entries:
        raise ValueError("--cp: empty classpath")
    return entries


def slice_doc_name(shape: int, level: str) -> str:
    return f"VecMinMaxExactSl{shape:02d}-{level}.jstg.json"


def build_command(
    java: str, cp: str, shape: int, doc: Path, xmx: str = "1g"
) -> list[str]:
    """Inner java argv for one slice, executed inside jvm_sandbox.launch.

    `{work}` placeholders are substituted by the launcher with the run's
    private work dir. Flag set mirrors tests/primops/reg_suite.py run_java
    (bounded heap, work-scoped tmpdir, full verification, no perfdata
    writes, crash reports into the evidence work dir) plus FFM native
    access for this leg: that removes the known restricted-method
    warnings, so any remaining child stderr is unexpected and fails the
    slice LOUD. No `timeout` argv prefix: the wall timeout is enforced by
    the launcher, which also kills the whole process group.
    """
    return [
        java,
        f"-Xmx{xmx}",
        "-Djava.io.tmpdir={work}",
        "-Xverify:all",
        "-XX:-UsePerfData",
        "-XX:ErrorFile={work}/hs_err_pid%p.log",
        "--enable-native-access=ALL-UNNAMED",
        "-cp",
        cp,
        CONSUMER,
        "--jstg",
        str(shape),
        str(doc),
    ]


def verify_stdout(text: str, width: int, shape: int) -> int:
    """Verify selector sequence 0..width with probe 'width -1'.

    Returns the vector-row count (width) on success; raises AssertionError
    with exact observed bytes on any drift.
    """
    lines = text.splitlines()
    if len(lines) != width + 1:
        raise AssertionError(
            f"shape={shape}: want {width + 1} stdout lines"
            f" (0..{width} incl. probe), got {len(lines)}"
        )
    for n, line in enumerate(lines):
        m = ROW_RE.match(line)
        if not m or int(m.group(1)) != n:
            raise AssertionError(
                f"shape={shape}: line {n} malformed: {line!r}"
            )
        if n == width and line != f"{width} -1":
            raise AssertionError(
                f"shape={shape}: default probe want '{width} -1',"
                f" got {line!r}"
            )
    return width


def run_slice(
    *,
    java: Path,
    cp_entries: list[Path],
    shape: int,
    doc: Path,
    width: int,
    timeout: float,
    out_dir: Path,
    xmx: str,
    jdk: Path,
    launch,
) -> tuple[bool, str]:
    """Run one slice through the sandboxed launcher; verify stdout+silence.

    `launch` is scripts/jvm_sandbox.launch (a recording fake in probes).
    Returns (ok, message). Timeout, output cap, non-zero status, crash
    report, non-UTF-8 bytes, unexpected stderr, and stdout drift ALL fail
    LOUD; exact child bytes land in out_dir regardless of the verdict.
    """
    argv = build_command(
        str(java),
        os.pathsep.join(str(p) for p in cp_entries),
        shape,
        doc,
        xmx,
    )
    try:
        record = launch(
            argv,
            readable=[*cp_entries, doc],
            timeout=timeout,
            cpu_seconds=4 * int(timeout),
            jdk=jdk,
            sandbox=True,
        )
    except sandbox.UnsafePath as bad:
        return False, f"shape={shape}: unsafe sandbox path: {bad}"
    out_path = out_dir / f"slice{shape:02d}.out"
    err_path = out_dir / f"slice{shape:02d}.err"
    out_path.write_bytes(record.stdout)
    err_path.write_bytes(record.stderr)
    report_path = None
    if record.fatal_error_report is not None:
        report_path = out_dir / f"slice{shape:02d}.hs_err.log"
        report_path.write_text(
            record.fatal_error_report, encoding="utf-8"
        )
    if record.ended == "timeout":
        return False, (
            f"shape={shape}: runner timeout after {timeout:g}s"
            f" (partial bytes in {out_path.name}/{err_path.name})"
        )
    if record.ended == "output cap":
        return False, (
            f"shape={shape}: output cap exceeded; refusing to verify"
            f" truncated streams (partial bytes in"
            f" {out_path.name}/{err_path.name})"
        )
    if record.status != 0:
        tail = (
            record.stderr.decode("utf-8", errors="replace")
            or record.stdout.decode("utf-8", errors="replace")
        ).strip().splitlines()
        tail = tail[-5:] if tail else ["<empty stderr>"]
        msg = f"shape={shape}: rc={record.status}: " + " | ".join(tail)
        if report_path is not None:
            msg += (
                " (HotSpot fatal-error report in"
                f" {report_path.name})"
            )
        return False, msg
    try:
        out_text = record.stdout.decode("utf-8")
        err_text = record.stderr.decode("utf-8")
    except UnicodeDecodeError as bad:
        return False, (
            f"shape={shape}: non-UTF-8 child bytes: {bad}"
            f" (exact bytes in {out_path.name}/{err_path.name})"
        )
    if err_text.strip():
        head = err_text.strip()
        if len(head) > 2000:
            head = head[:2000] + "...[truncated]"
        return False, (
            f"shape={shape}: unexpected stderr ({len(record.stderr)}"
            " bytes; --enable-native-access=ALL-UNNAMED removes the"
            " known FFM warnings, so any stderr fails):"
            f" {head!r} (exact bytes in {err_path.name})"
        )
    try:
        verify_stdout(out_text, width, shape)
    except AssertionError as bad:
        return False, str(bad)
    return True, f"shape={shape}: {width}/{width} rows + probe OK"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Sweep the 30 vecminmax-exact slice JSTGs via the JVM."
    )
    ap.add_argument("--jstg-dir", default=None,
                    help="dir holding VecMinMaxExactSlNN-<level>.jstg.json")
    ap.add_argument("--level", default="O1",
                    help="JSTG doc level tag (default O1)")
    ap.add_argument("--shapes", default="0-29",
                    help="shapes to run, e.g. 0-29, 5, 0,5,7"
                    " (empty/descending/malformed refuses)")
    # No --java flag by design: the sweep runs ONLY on the pinned
    # $JAVA_HOME launcher (pinned_java); PATH java is never accepted.
    ap.add_argument("--cp", default=DEFAULT_CP)
    ap.add_argument("--xmx", default="1g",
                    help="heap at or below the fixed 1g maximum"
                    " (lower values only)")
    ap.add_argument("--timeout", type=int, default=600,
                    help="per-slice wall seconds, 1..600 (lower values only)")
    ap.add_argument("--out-dir", default=None)
    ap.add_argument("--print-only", action="store_true",
                    help="print exact java commands; run nothing")
    args = ap.parse_args(argv)

    # Cheap argument validation first: every refusal exits 2 before any
    # oracle read, preflight, evidence write, or JVM launch.
    try:
        shapes = parse_shapes(args.shapes)
        parse_xmx(args.xmx)
        validate_timeout(args.timeout)
        java = pinned_java()
        cp_entries = resolve_cp(args.cp)
    except ValueError as bad:
        print(f"run_vecminmaxexact_slices: error: {bad}", file=sys.stderr)
        return 2
    if not shapes:
        # Unreachable (parse_shapes refuses empties), but the sweep must
        # NEVER print a verdict over zero slices; keep the guard explicit.
        print("run_vecminmaxexact_slices: error: empty shape selection",
              file=sys.stderr)
        return 2

    widths = oracle_widths()
    total_want = sum(widths[s][1] for s in shapes)

    if args.print_only:
        jstg_dir = args.jstg_dir or "<JSTG_DIR>"
        cp = os.pathsep.join(str(p) for p in cp_entries)
        print(f"# sweep route: {java} via scripts/jvm_sandbox.launch"
              f" (wall {args.timeout}s, cpu {4 * args.timeout}s,"
              " deny-default sandbox-exec, fixed env)")
        for s in shapes:
            doc = f"{jstg_dir}/{slice_doc_name(s, args.level)}"
            cmd = build_command(str(java), cp, s, Path(doc), args.xmx)
            print(f"# shape {s} ({widths[s][0]}, {widths[s][1]} rows)")
            print(" ".join(cmd))
        print(f"# total vector rows in selection: {total_want}")
        return 0

    if not args.jstg_dir:
        print("need --jstg-dir (or --print-only)", file=sys.stderr)
        return 2
    jstg_dir = Path(args.jstg_dir)
    missing_cp = [p for p in cp_entries if not p.exists()]
    if missing_cp:
        print("run_vecminmaxexact_slices: error: missing --cp entries:"
              f" {', '.join(str(p) for p in missing_cp)}"
              " (build the jvm modules first)", file=sys.stderr)
        return 2
    if not Path(sandbox.SANDBOX_EXEC).is_file():
        print("run_vecminmaxexact_slices: error: sandbox route unavailable:"
              f" {sandbox.SANDBOX_EXEC} missing", file=sys.stderr)
        return 2
    out_dir = (
        Path(args.out_dir)
        if args.out_dir
        else Path(tempfile.mkdtemp(prefix="vecminmaxexact-sweep-"))
    )
    out_dir.mkdir(parents=True, exist_ok=True)

    failures: list[str] = []
    vector_rows = 0
    for s in shapes:
        doc = jstg_dir / slice_doc_name(s, args.level)
        if not doc.is_file():
            failures.append(f"shape={s}: missing doc {doc}")
            continue
        ok, msg = run_slice(
            java=java,
            cp_entries=cp_entries,
            shape=s,
            doc=doc.resolve(),
            width=widths[s][1],
            timeout=args.timeout,
            out_dir=out_dir,
            xmx=args.xmx,
            jdk=java.parent.parent,
            launch=sandbox.launch,
        )
        print(msg, flush=True)
        if ok:
            vector_rows += widths[s][1]
        else:
            failures.append(msg)
    print(f"vector rows verified: {vector_rows}/{total_want}")
    print(f"evidence dir: {out_dir}")
    if failures:
        print(f"SWEEP FAILED: {len(failures)}/{len(shapes)} slices", flush=True)
        for f in failures:
            print("FAIL " + f, flush=True)
        return 1
    print(f"SWEEP PASS: {len(shapes)} slices, {vector_rows} rows + "
          f"{len(shapes)} probes")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
