# SPDX-License-Identifier: Apache-2.0
"""Hand-built packaged-jar fixture builders + contract validators (Goal 0028).

These helpers assemble contract-shaped jars with :mod:`zipfile` (no network,
no launcher) so the driver can exercise the FROZEN packaged-jar contracts
before the integrator lands `make jar-hello` and `ghcjvm.rts.JarMain`:

- manifest: ``Main-Class: ghcjvm.rts.JarMain``,
  ``Enable-Native-Access: ALL-UNNAMED``
- ``META-INF/ghcjvm/entry.json`` (canonical compact JSON): the ALWAYS exact
  root Ident (unit main, module :Main, ns v, name main, no ord),
  ``declaring_module`` exactly ``Main`` (``Other`` under -main-is
  Other.start; NO colon prefix -- the root NEVER moves), ``io: true``
  (see :data:`ENTRY_SCHEMA`)
- ``META-INF/ghcjvm/native.json`` + ``NATIVE/...`` assets (native slice shape)
- license record under ``META-INF/ghcjvm/licenses/``

Hand-built contract jars carry a ``META-INF/ghcjvm/fixture-note.txt`` marker
and are NEVER executed as Haskell programs: without the real launcher they
prove layout/contract conformance only. The executable hand-built jars are
harness-level only (fixture ``Main-Class``, never the packaged launcher):

- ``build_harness_echo_jar`` (``jarhello.EchoArgs``): byte-exact argv
  delivery through ``java -jar``, distinct from the queued
  compiled-Haskell ``getArgs`` acceptance.
- ``build_harness_reexec_jar`` (``jarhello.ReexecEcho``): argv across one
  self re-exec hop (harness mechanism proof; not the launcher's chain).
- ``build_harness_envprobe_jar`` (``jarhello.EnvProbe``): child-side
  environment reads for the isolation no-leak proof.

``validate_*`` mirrors the refusal contract: every breach returns a loud
``REFUSED ...`` message naming the offending key/file. The integrator-owned
launcher owns its own refusal bytes; these validator texts are the fixture
contract proposal pinned by the structural legs.

``repack_jar``/``truncate_jar`` derive corrupted runtime fixtures from a
built jar (hand-built now; the real ``make jar-hello`` product at
integration, keeping the launcher classes intact).
"""

from __future__ import annotations

import hashlib
import json
import shutil
import subprocess
import zipfile
from pathlib import Path

HERE = Path(__file__).resolve().parent

MAIN_CLASS = "ghcjvm.rts.JarMain"
NATIVE_ACCESS = "ALL-UNNAMED"

MANIFEST_PATH = "META-INF/MANIFEST.MF"
ENTRY_PATH = "META-INF/ghcjvm/entry.json"
NATIVE_PATH = "META-INF/ghcjvm/native.json"
LICENSE_DIR = "META-INF/ghcjvm/licenses/"
FIXTURE_NOTE_PATH = "META-INF/ghcjvm/fixture-note.txt"

ENTRY_SCHEMA = 1
NATIVE_SCHEMA = 1

ENTRY_TOP_KEYS = ("schema", "entry", "declaring_module", "io")
ENTRY_IDENT_KEYS = ("entity", "unit", "module", "ns", "name")

DEFAULT_ENTRY = {
    "entity": "binding",
    "unit": "main",
    "module": ":Main",
    "ns": "v",
    "name": "main",
}
DEFAULT_DECLARING_MODULE = "Main"

# -main-is Other.start routing: the root entry Ident NEVER changes (it is
# ALWAYS the exact :Main.main root above: unit main, ns v, no ord key).
# ONLY declaring_module changes (Main -> Other, NO colon prefix). The
# launcher routes via declaring_module, never by numbered-binding
# inference. (Linker.java H0: the root-main binder's identity module is
# :Main while the manifest/declaring module is Main, or whatever -main-is
# names.)
OTHER_START_ENTRY = {
    "entity": "binding",
    "unit": "main",
    "module": ":Main",
    "ns": "v",
    "name": "main",
}
OTHER_START_DECLARING_MODULE = "Other"

HELLO_BYTES = b"Hello JVM!"
OTHER_START_BYTES = b"Other start!"

FIXTURE_NOTE = (
    "jarhello contract fixture: layout/contract conformance only, "
    "not executable Haskell output. Built by tests/e2e/fixtures/jarhello/jar_builder.py "
    "until the integrator lands `make jar-hello` + ghcjvm.rts.JarMain.\n"
)

SUPPORTED_JDK_MAJOR = 25
SUPPORTED_PLATFORMS = ("darwin64", "linux-x86_64", "linux-aarch64")

LICENSE_RECORD = """\
jarhello packaged-jar license record (fixture copy; the real target embeds
its own record at the same jar path).
- ghc-jvm runtime/compiler output: Apache-2.0 (see repo LICENSE).
- Bouncy Castle bcprov-jdk18on (bundled only if the target embeds it):
  MIT-style Bouncy Castle licence; jar must carry its LICENCE file.
- Fixture Haskell/Java sources under tests/e2e/fixtures/jarhello/:
  Apache-2.0 (SPDX headers in each file).
"""


# ---------------------------------------------------------------------------
# builders
# ---------------------------------------------------------------------------

def manifest_bytes(main_class: str = MAIN_CLASS,
                   native_access: str | None = NATIVE_ACCESS,
                   extra: dict[str, str] | None = None) -> bytes:
    lines = ["Manifest-Version: 1.0"]
    if main_class:
        lines.append(f"Main-Class: {main_class}")
    if native_access:
        lines.append(f"Enable-Native-Access: {native_access}")
    for key, value in (extra or {}).items():
        lines.append(f"{key}: {value}")
    return ("\n".join(lines) + "\n").encode("utf-8")


def canonical_json(doc: dict) -> bytes:
    """Canonical jar-metadata JSON bytes: sorted keys, compact, LF.

    Every entry.json / native.json emitted here -- valid jars and
    corruption mutations alike -- uses this form, so a strict launcher
    never refuses a fixture on whitespace before reaching the intended
    schema/key/value check.
    """
    return (json.dumps(doc, sort_keys=True, separators=(",", ":")) + "\n").encode(
        "utf-8")


def entry_doc(entry: dict | None = None,
              declaring_module: str = DEFAULT_DECLARING_MODULE,
              io: bool = True,
              schema: int = ENTRY_SCHEMA) -> dict:
    """Exact entry.json document (mutate the result for corruption legs)."""
    return {
        "schema": schema,
        "entry": dict(entry if entry is not None else DEFAULT_ENTRY),
        "declaring_module": declaring_module,
        "io": io,
    }


def entry_json_bytes(entry: dict | None = None,
                     declaring_module: str = DEFAULT_DECLARING_MODULE,
                     io: bool = True,
                     schema: int = ENTRY_SCHEMA) -> bytes:
    return canonical_json(
        entry_doc(entry, declaring_module, io, schema))


def other_start_entry_json_bytes() -> bytes:
    """Exact entry.json bytes for the -main-is Other.start variant.

    Same root Ident as the default; ONLY declaring_module differs
    (Other, no colon prefix).
    """
    return entry_json_bytes(OTHER_START_ENTRY, OTHER_START_DECLARING_MODULE)


def native_json_bytes(assets: list[tuple[str, bytes]]) -> bytes:
    doc = {
        "schema": NATIVE_SCHEMA,
        "assets": [
            {"path": name, "sha256": hashlib.sha256(blob).hexdigest()}
            for name, blob in assets
        ],
    }
    return canonical_json(doc)


def build_contract_jar(path: Path, *,
                       entry: dict | None = None,
                       declaring_module: str = DEFAULT_DECLARING_MODULE,
                       manifest_extra: dict[str, str] | None = None,
                       main_class: str = MAIN_CLASS,
                       native_access: str | None = NATIVE_ACCESS,
                       native_assets: list[tuple[str, bytes]] | None = None,
                       entry_raw: bytes | None = None,
                       native_raw: bytes | None = None,
                       omit: tuple[str, ...] = (),
                       license_record: str = LICENSE_RECORD) -> Path:
    """Assemble a contract-shaped (non-executable) fixture jar at *path*.

    ``omit`` drops entries by jar path (e.g. ``(ENTRY_PATH,)``);
    ``entry_raw``/``native_raw`` substitute exact bytes for corruption legs.
    """
    if native_assets is None:
        native_assets = [("NATIVE/darwin64/libjarhello-test.dylib", b"fake-dylib-bytes")]
    path.parent.mkdir(parents=True, exist_ok=True)
    entry_blob = entry_raw if entry_raw is not None else entry_json_bytes(
        entry, declaring_module)
    native_blob = native_raw if native_raw is not None else native_json_bytes(
        native_assets)
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as zf:
        if MANIFEST_PATH not in omit:
            zf.writestr(MANIFEST_PATH,
                        manifest_bytes(main_class, native_access, manifest_extra))
        if ENTRY_PATH not in omit:
            zf.writestr(ENTRY_PATH, entry_blob)
        if NATIVE_PATH not in omit:
            zf.writestr(NATIVE_PATH, native_blob)
        for name, blob in native_assets:
            if name not in omit:
                zf.writestr(name, blob)
        zf.writestr(LICENSE_DIR + "RECORD.txt", license_record.encode("utf-8"))
        zf.writestr(FIXTURE_NOTE_PATH, FIXTURE_NOTE)
    return path


def javac_tool() -> str | None:
    import os  # local: keep module import side-effect free

    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "javac"
        if cand.is_file():
            return str(cand)
    return shutil.which("javac")


def build_harness_java_jar(path: Path, workdir: Path, *,
                           src_rel: str, fqcn: str, note: str,
                           timeout: int = 120) -> Path:
    """Build an executable harness-level jar from one fixture Java source.

    Compiles ``src_rel`` (relative to the fixture dir) with the ambient
    ``javac --release 25`` and packs it under ``Main-Class: fqcn``.
    Raises :class:`RuntimeError` (caller converts to a loud skip) when
    ``javac`` is unavailable or compilation fails.
    """
    javac = javac_tool()
    if javac is None:
        raise RuntimeError("javac not found (no JAVA_HOME, none on PATH)")
    src = HERE / src_rel
    classes = workdir / ("classes-" + fqcn.rsplit(".", 1)[-1].lower())
    classes.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [javac, "--release", "25", "-d", str(classes), str(src)],
        capture_output=True, text=True, timeout=timeout)
    if proc.returncode != 0:
        raise RuntimeError(
            f"{src_rel} javac failed:\n{proc.stderr[-4000:]}")
    blob = (classes / (fqcn.replace(".", "/") + ".class")).read_bytes()
    manifest = manifest_bytes(main_class=fqcn, native_access=None)
    path.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as zf:
        zf.writestr(MANIFEST_PATH, manifest)
        zf.writestr(fqcn.replace(".", "/") + ".class", blob)
        zf.writestr(FIXTURE_NOTE_PATH, note)
    return path


def build_harness_echo_jar(path: Path, workdir: Path,
                           timeout: int = 120) -> Path:
    """Build the executable harness-level argv-echo jar (fixture Main-Class).

    Compiles ``echo/EchoArgs.java`` with the ambient ``javac`` and packs it
    as ``Main-Class: jarhello.EchoArgs``. Raises :class:`RuntimeError`
    (caller converts to a loud skip) when ``javac`` is unavailable.
    """
    return build_harness_java_jar(
        path, workdir, src_rel="echo/EchoArgs.java",
        fqcn="jarhello.EchoArgs", timeout=timeout, note=(
            "jarhello HARNESS echo jar: proves byte-exact argv "
            "delivery through `java -jar`. Not the packaged "
            "launcher; not Haskell output.\n"))


def build_harness_reexec_jar(path: Path, workdir: Path,
                             timeout: int = 120) -> Path:
    """Build the harness-level re-exec argv-echo jar (``jarhello.ReexecEcho``).

    First hop re-execs ``java -jar <self>`` with a marker; second hop echoes
    line-per-arg. Proves byte-exact argv across a re-exec hop at harness
    level only -- not the integrator-owned launcher's chain.
    """
    return build_harness_java_jar(
        path, workdir, src_rel="echo/ReexecEcho.java",
        fqcn="jarhello.ReexecEcho", timeout=timeout, note=(
            "jarhello HARNESS re-exec echo jar: proves byte-exact argv "
            "across one self re-exec hop. Not the packaged "
            "launcher; not Haskell output.\n"))


def build_harness_envprobe_jar(path: Path, workdir: Path,
                               timeout: int = 120) -> Path:
    """Build the harness-level env-probe jar (``jarhello.EnvProbe``).

    Prints one ``NAME=value`` (or ``NAME=<UNSET>``) line per argv entry for
    the isolation no-leak proof. Harness level only.
    """
    return build_harness_java_jar(
        path, workdir, src_rel="isolation/EnvProbe.java",
        fqcn="jarhello.EnvProbe", timeout=timeout, note=(
            "jarhello HARNESS env-probe jar: child-side environment reads "
            "for the isolation no-leak proof. Not the packaged "
            "launcher; not Haskell output.\n"))


def read_jar_entry(path: Path, name: str) -> bytes:
    """Read one entry from a jar (KeyError when absent)."""
    with zipfile.ZipFile(path) as zf:
        return zf.read(name)


def repack_jar(src: Path, dst: Path,
               replacements: dict[str, bytes | None]) -> Path:
    """Copy *src* to *dst*, replacing (bytes) or deleting (None) entries.

    Untouched entries keep their names and bytes (recompressed).
    Used to derive corrupted runtime fixtures from a built jar while
    keeping the launcher classes intact.
    """
    dst.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(src) as zin:
        infos = zin.infolist()
        blobs = {info.filename: zin.read(info.filename) for info in infos}
    for name, blob in replacements.items():
        if blob is None:
            blobs.pop(name, None)
        else:
            blobs[name] = blob
    with zipfile.ZipFile(dst, "w", zipfile.ZIP_DEFLATED) as zout:
        for info in infos:
            if info.filename in blobs:
                zout.writestr(info.filename, blobs.pop(info.filename))
        for name, blob in blobs.items():
            zout.writestr(name, blob)
    return dst


def truncate_jar(src: Path, dst: Path, keep_fraction: float = 0.5) -> Path:
    """Copy the first *keep_fraction* of *src*'s bytes to *dst*.

    Produces a truncated zip the launcher (or the JVM) must loudly refuse.
    """
    dst.parent.mkdir(parents=True, exist_ok=True)
    blob = src.read_bytes()
    cut = max(1, int(len(blob) * keep_fraction))
    dst.write_bytes(blob[:cut])
    return dst


def flip_native_sha(native_blob: bytes) -> tuple[bytes, str]:
    """Corrupt one sha-looking hex run in native.json bytes, schema-robustly.

    Finds the first run of >= 32 lowercase hex chars and flips one nibble;
    falls back to flipping a byte mid-file when no such run exists (still a
    refusal case: broken JSON or a wrong value). Returns the corrupted bytes
    plus a human-readable tamper description for the case log.
    """
    import re  # local: keep module import surface small

    text = native_blob.decode("utf-8", errors="replace")
    match = re.search(r"[0-9a-f]{32,}", text)
    if match is None:
        raw = bytearray(native_blob)
        pos = len(raw) // 2
        raw[pos] ^= 0x01
        return bytes(raw), f"flipped byte at offset {pos} (no hex run found)"
    start = match.start()
    pos = start + 7
    raw = bytearray(native_blob)
    old = chr(raw[pos])
    raw[pos] = ord("0" if old != "0" else "1")
    return bytes(raw), (
        f"flipped sha nibble at offset {pos} ({old!r} -> "
        f"{chr(raw[pos])!r} in run starting at {start})")


# ---------------------------------------------------------------------------
# validators (refusal contract mirror)
# ---------------------------------------------------------------------------

def _refused(what: str) -> str:
    return f"REFUSED packaged jar: {what}"


def validate_manifest(manifest: bytes) -> list[str]:
    errors: list[str] = []
    try:
        text = manifest.decode("utf-8")
    except UnicodeDecodeError:
        return [_refused("META-INF/MANIFEST.MF is not UTF-8")]
    attrs: dict[str, str] = {}
    for line in text.splitlines():
        if not line.strip() or line.startswith(" "):
            continue
        key, sep, value = line.partition(":")
        if sep:
            attrs[key.strip()] = value.strip()
    if attrs.get("Main-Class") != MAIN_CLASS:
        errors.append(_refused(
            f"Main-Class must be exactly {MAIN_CLASS!r}, "
            f"got {attrs.get('Main-Class')!r}"))
    if attrs.get("Enable-Native-Access") != NATIVE_ACCESS:
        errors.append(_refused(
            "Enable-Native-Access must be exactly "
            f"{NATIVE_ACCESS!r}, got {attrs.get('Enable-Native-Access')!r}"))
    return errors


def validate_entry_json(blob: bytes) -> list[str]:
    try:
        doc = json.loads(blob.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        return [_refused(f"{ENTRY_PATH} is not valid UTF-8 JSON: {exc}")]
    if not isinstance(doc, dict):
        return [_refused(f"{ENTRY_PATH} root must be an object")]
    keys = tuple(doc.keys())
    if set(keys) != set(ENTRY_TOP_KEYS):
        return [_refused(
            f"{ENTRY_PATH} keys must be exactly {list(ENTRY_TOP_KEYS)}, "
            f"got {sorted(keys)}")]
    if doc["schema"] != ENTRY_SCHEMA:
        return [_refused(
            f"{ENTRY_PATH} schema must be {ENTRY_SCHEMA}, "
            f"got {doc['schema']!r}")]
    entry = doc["entry"]
    if not isinstance(entry, dict) or set(entry.keys()) != set(ENTRY_IDENT_KEYS):
        return [_refused(
            f"{ENTRY_PATH} entry must be the exact root Ident "
            f"{list(ENTRY_IDENT_KEYS)} (no ord key), "
            f"got {entry!r}")]
    if entry != DEFAULT_ENTRY:
        return [_refused(
            f"{ENTRY_PATH} entry must be the exact root Ident "
            f"{DEFAULT_ENTRY} (unit main, module :Main, ns v, no ord), "
            f"got {entry!r}")]
    if doc["declaring_module"] not in ("Main", "Other"):
        return [_refused(
            f"{ENTRY_PATH} declaring_module must be exactly 'Main' "
            f"('Other' under -main-is Other.start; NO colon prefix), "
            f"got {doc['declaring_module']!r}")]
    if doc["io"] is not True:
        return [_refused(
            f"{ENTRY_PATH} io must be exactly true, got {doc['io']!r}")]
    return []


def validate_native_json(blob: bytes, zf: zipfile.ZipFile) -> list[str]:
    try:
        doc = json.loads(blob.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        return [_refused(f"{NATIVE_PATH} is not valid UTF-8 JSON: {exc}")]
    if not isinstance(doc, dict) or doc.get("schema") != NATIVE_SCHEMA:
        return [_refused(
            f"{NATIVE_PATH} schema must be {NATIVE_SCHEMA}, "
            f"got {(doc.get('schema') if isinstance(doc, dict) else doc)!r}")]
    assets = doc.get("assets")
    if not isinstance(assets, list):
        return [_refused(f"{NATIVE_PATH} assets must be a list")]
    errors: list[str] = []
    names = set(zf.namelist())
    for asset in assets:
        if not isinstance(asset, dict):
            errors.append(_refused(
                f"{NATIVE_PATH} asset entry must be an object, got {asset!r}"))
            continue
        name, want = asset.get("path"), asset.get("sha256")
        if not isinstance(name, str) or not name.startswith("NATIVE/"):
            errors.append(_refused(
                f"{NATIVE_PATH} asset path must live under NATIVE/, "
                f"got {name!r}"))
            continue
        if name not in names:
            errors.append(_refused(
                f"{NATIVE_PATH} asset missing from jar: {name}"))
            continue
        have = hashlib.sha256(zf.read(name)).hexdigest()
        if have != want:
            errors.append(_refused(
                f"{NATIVE_PATH} asset sha256 mismatch for {name}: "
                f"manifest {want}, jar {have}"))
    return errors


def validate_jar_layout(path: Path) -> list[str]:
    """Full layout validation; empty list means contract-conformant."""
    try:
        zf = zipfile.ZipFile(path)
    except (zipfile.BadZipFile, OSError) as exc:
        return [_refused(f"jar is not a readable zip: {exc}")]
    with zf:
        names = set(zf.namelist())
        errors: list[str] = []
        if MANIFEST_PATH not in names:
            errors.append(_refused("missing META-INF/MANIFEST.MF"))
        else:
            errors.extend(validate_manifest(zf.read(MANIFEST_PATH)))
        if ENTRY_PATH not in names:
            errors.append(_refused(f"missing {ENTRY_PATH}"))
        else:
            errors.extend(validate_entry_json(zf.read(ENTRY_PATH)))
        if NATIVE_PATH not in names:
            errors.append(_refused(f"missing {NATIVE_PATH}"))
        else:
            errors.extend(validate_native_json(zf.read(NATIVE_PATH), zf))
        if not [n for n in names if n.startswith(LICENSE_DIR)]:
            errors.append(_refused(
                f"missing license record under {LICENSE_DIR}"))
        return errors
