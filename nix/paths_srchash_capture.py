#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D9b Paths_* src-hash capture protocol + pinned-Downsweep hook applicator.

034000Z contract: opt-in only (GHC_JVM_PATHS_SRCHASH_CAPTURE=1). Default-off is a
byte/argv/semantic no-op. Does not wire into native-ghc.nix or launch a realization.

Hook target (pinned GHC 2c2ebfa8): summariseModuleWithSource → new_summary after
src_fn/getFileHash (src_hash argument). Modules: Paths_Cabal, Paths_haddock_api only.
"""
from __future__ import annotations

import json
import os
import re
import secrets
import sys
import tempfile
import threading
from pathlib import Path

SCHEMA = "PathsSrcHashCapture v1"
STDERR_PREFIX = "PathsSrcHashCapture v1"
CAPTURE_ENV = "GHC_JVM_PATHS_SRCHASH_CAPTURE"
CAPTURE_DIR_ENV = "GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"
ALLOWED_MODULES = ("Paths_Cabal", "Paths_haddock_api")
GHC_REV_EXPECTED = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
HOOK_MARKER = "BEGIN GHC_JVM_PATHS_SRCHASH_CAPTURE HOOK"
MAX_RECORD_BYTES = 65536

_lock = threading.Lock()

_IMPORT_BLOCK = """\
import qualified Control.Exception
import qualified Data.List
import qualified System.Environment
import qualified System.Directory
import qualified System.IO
"""

_CALL_LINE = (
    "        liftIO $ capturePathsSrcHashIfEnabled mod src_fn src_hash "
    "(Data.Maybe.isJust maybe_buf)"
)

_HS_HELPER = """
-- BEGIN GHC_JVM_PATHS_SRCHASH_CAPTURE HOOK
-- Opt-in Paths_* src-hash capture (Goal 0020 D9b / 034000Z).
-- Default-off: no-op unless GHC_JVM_PATHS_SRCHASH_CAPTURE=1.
-- Enabled path must never abort summarisation (swallow IO errors).
-- Named handler signature avoids ScopedTypeVariables (RG48-P1-01).
capturePathsSrcHashIfEnabled
  :: Module -> FilePath -> Fingerprint -> Bool -> IO ()
capturePathsSrcHashIfEnabled mod src_fn src_hash used_buf =
  let ignorePathsSrcHashCaptureExc :: Control.Exception.SomeException -> IO ()
      ignorePathsSrcHashCaptureExc _ = return ()
  in Control.Exception.handle ignorePathsSrcHashCaptureExc $ do
  menv <- System.Environment.lookupEnv "GHC_JVM_PATHS_SRCHASH_CAPTURE"
  case menv of
    Just "1" -> do
      let mname = moduleNameString (moduleName mod)
      if mname `notElem` ["Paths_Cabal", "Paths_haddock_api"]
        then return ()
        else do
          abs_fn <- System.Directory.makeAbsolute src_fn
          let uid = unitString (moduleUnit mod)
              fpShow = show src_hash
              line =
                "PathsSrcHashCapture v1"
                  ++ " module=" ++ mname
                  ++ " unit=" ++ uid
                  ++ " src_hash=" ++ fpShow
                  ++ " maybe_buf=" ++ (if used_buf then "1" else "0")
                  ++ " path=" ++ abs_fn
          System.IO.hPutStrLn System.IO.stderr line
          System.IO.hFlush System.IO.stderr
          mdir <- System.Environment.lookupEnv "GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"
          case mdir of
            Just dest
              | not (null dest)
              , isAbsolute dest
              , not ("/nix/store/" `Data.List.isPrefixOf` dest) -> do
              System.Directory.createDirectoryIfMissing True dest
              (tmp, h) <- System.IO.openTempFile dest "paths-srchash-.json"
              let body =
                    "{\\n"
                      ++ "  \\"schema\\": \\"PathsSrcHashCapture v1\\",\\n"
                      ++ "  \\"module\\": " ++ show mname ++ ",\\n"
                      ++ "  \\"unit_id\\": " ++ show uid ++ ",\\n"
                      ++ "  \\"ml_hs_file\\": " ++ show abs_fn ++ ",\\n"
                      ++ "  \\"src_hash\\": " ++ show fpShow ++ ",\\n"
                      ++ "  \\"maybe_buf\\": "
                      ++ (if used_buf then "true" else "false")
                      ++ ",\\n"
                      ++ "  \\"ghc_rev_expected\\": \\"2c2ebfa8a18a017f023d3681efc98e6731281abd\\"\\n"
                      ++ "}\\n"
              System.IO.hPutStr h body
              System.IO.hClose h
              return ()
            _ -> return ()
    _ -> return ()
-- END GHC_JVM_PATHS_SRCHASH_CAPTURE HOOK
"""


def capture_enabled() -> bool:
    """Opt-in only. Exact \"1\". No other truthy values."""
    return os.environ.get(CAPTURE_ENV) == "1"


def fingerprint_words_to_show_hex(w1: int, w2: int) -> str:
    """Match GHC.Internal.Fingerprint.Type Show Fingerprint (hex16++hex16)."""
    return f"{w1:016x}{w2:016x}"


def capture_dir_ok(dest: str | None) -> bool:
    """Evidence dir must be absolute and outside /nix/store."""
    if not dest:
        return False
    if not os.path.isabs(dest):
        return False
    # Reject store writes (Nix outs and source pins).
    if dest == "/nix/store" or dest.startswith("/nix/store/"):
        return False
    return True


def capture_dir() -> str | None:
    d = os.environ.get(CAPTURE_DIR_ENV, "").strip()
    if not capture_dir_ok(d):
        return None
    return d


def unique_stem() -> str:
    return "paths-srchash-" + f"{os.getpid():d}-" + secrets.token_hex(8)


def format_stderr_marker(rec: dict) -> str:
    """Single-line Nix-log friendly marker; no secrets."""
    return (
        f"{STDERR_PREFIX}"
        f" module={rec.get('module', '')}"
        f" unit={rec.get('unit_id') or ''}"
        f" src_hash={rec.get('src_hash', '')}"
        f" maybe_buf={1 if rec.get('maybe_buf') else 0}"
        f" path={rec.get('ml_hs_file', '')}"
    )


def emit_capture_record(
    *,
    module: str,
    unit_id: str | None,
    ml_hs_file: str,
    src_hash_hex: str,
    maybe_buf: bool,
) -> str | None:
    """Write one JSON evidence file when enabled+allowlisted. Else no-op.

    Never raises into the caller on IO failure (diagnostic must not change
    recipe semantics). Oversized records are skipped, not truncated.
    """
    try:
        if not capture_enabled():
            return None
        if module not in ALLOWED_MODULES:
            return None
        dest = capture_dir()
        if not dest:
            return None
        Path(dest).mkdir(parents=True, exist_ok=True)
        rec = {
            "schema": SCHEMA,
            "module": module,
            "unit_id": unit_id,
            "ml_hs_file": ml_hs_file,
            "src_hash": src_hash_hex.lower(),
            "maybe_buf": bool(maybe_buf),
            "ghc_rev_expected": GHC_REV_EXPECTED,
        }
        raw = json.dumps(rec, indent=2, sort_keys=True).encode("utf-8") + b"\n"
        if len(raw) > MAX_RECORD_BYTES:
            return None
        with _lock:
            for _ in range(32):
                path = os.path.join(dest, unique_stem() + ".json")
                try:
                    fd = os.open(path, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o644)
                except FileExistsError:
                    continue
                try:
                    with os.fdopen(fd, "wb") as f:
                        f.write(raw)
                except Exception:
                    try:
                        os.unlink(path)
                    except OSError:
                        pass
                    return None
                print(format_stderr_marker(rec), file=sys.stderr, flush=True)
                return path
        return None
    except Exception:
        return None


def apply_downsweep_capture_hook(src: Path | str, dest: Path | str) -> dict:
    """Insert opt-in capture helper + new_summary call into a Downsweep.hs copy.

    Idempotent. Tests copy the nix-store pin to a tempfile before applying.
    """
    src_p = Path(src)
    dest_p = Path(dest)
    text = src_p.read_text(encoding="utf-8")
    if HOOK_MARKER in text and "liftIO $ capturePathsSrcHashIfEnabled" in text:
        if src_p.resolve() != dest_p.resolve():
            dest_p.write_text(text, encoding="utf-8")
        return {"ok": True, "already_applied": True}

    if "summariseModuleWithSource" not in text:
        return {"ok": False, "error": "summariseModuleWithSource not found"}
    if "src_fn = expectJust (ml_hs_file location)" not in text:
        return {"ok": False, "error": "ml_hs_file anchor not found"}

    if "import qualified System.Environment" not in text:
        if "import GHC.Platform.Ways\n" in text:
            text = text.replace(
                "import GHC.Platform.Ways\n",
                _IMPORT_BLOCK + "import GHC.Platform.Ways\n",
                1,
            )
        else:
            text = text.replace(
                "import GHC.Prelude\n",
                "import GHC.Prelude\n" + _IMPORT_BLOCK,
                1,
            )

    if "import qualified Data.Maybe\n" not in text:
        text = text.replace(
            "import GHC.Data.Maybe      ( expectJust )\n",
            "import GHC.Data.Maybe      ( expectJust )\n"
            "import qualified Data.Maybe\n",
            1,
        )

    helper = _HS_HELPER.strip("\n") + "\n\n"
    if HOOK_MARKER not in text:
        anchor = (
            "-- | The continuation to summarise a home module if we want "
            "to find the source file"
        )
        if anchor in text:
            text = text.replace(anchor, helper + anchor, 1)
        else:
            m = re.search(r"^summariseModuleWithSource\s*::", text, flags=re.M)
            if not m:
                return {"ok": False, "error": "could not place helper"}
            text = text[: m.start()] + helper + text[m.start() :]

    if "liftIO $ capturePathsSrcHashIfEnabled" not in text:
        # Only the summariseModuleWithSource local new_summary (4 args).
        m = re.search(
            r"(new_summary location mod src_fn src_hash\s*\n"
            r"\s*= runExceptT \$ do\s*\n)",
            text,
        )
        if not m:
            return {"ok": False, "error": "new_summary runExceptT anchor not found"}
        insert = m.group(1) + _CALL_LINE + "\n"
        text = text[: m.start()] + insert + text[m.end() :]

    dest_p.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(
        prefix=".downsweep-hook-", suffix=".hs", dir=str(dest_p.parent)
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            f.write(text)
        os.replace(tmp, dest_p)
    except Exception:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise
    return {"ok": True, "already_applied": False, "dest": str(dest_p)}


def d10_wrapper_paths_census(root: Path | str) -> dict:
    """Read-only: optp/cabal-e1 must not rewrite Paths_*.hs except via Option A module.

    043000Z AUTHORIZED Option A lives solely in nix/paths_out_placeholder.py.
    """
    root_p = Path(root)
    files = [
        root_p / "nix/optp_out_stable.py",
        root_p / "nix/cabal-e1-storedir-wrapper.py",
    ]
    writers: list[dict] = []
    notes: list[str] = []
    for path in files:
        if not path.is_file():
            writers.append({"path": str(path), "error": "missing"})
            continue
        text = path.read_text(encoding="utf-8", errors="replace")
        suspicious = []
        for i, line in enumerate(text.splitlines(), 1):
            if not re.search(r"Paths_.*\.hs|Paths_Cabal\.hs|Paths_haddock_api\.hs", line):
                continue
            # Call-through to paths_out_placeholder is permitted (Option A).
            if "paths_out_placeholder" in line or "apply_paths_out_placeholder" in line:
                continue
            if re.search(
                r"(write|open\(|\.write_text\(|\.write_bytes\(|rewriteFile)",
                line,
            ):
                suspicious.append({"line": i, "text": line.strip()[:200]})
        if suspicious:
            writers.append({"path": str(path), "hits": suspicious})
        if path.name == "optp_out_stable.py":
            if "materialize_include_tree" in text and "SHADOW" in text:
                notes.append("materialize_include_tree_copies_to_shadow_only")
            if "copy_back_output_artifacts" in text:
                notes.append("copy_back_is_artifacts_not_paths_hs_source")
            if "apply_paths_out_placeholder" in text:
                notes.append("option_a_paths_out_placeholder_call_site")
    placeholder = root_p / "nix/paths_out_placeholder.py"
    return {
        "ok": len(writers) == 0 and placeholder.is_file(),
        "paths_hs_content_writers": writers,
        "notes": notes,
        "files_scanned": [str(p) for p in files],
        "option_a_module": str(placeholder),
        "option_a_present": placeholder.is_file(),
    }
