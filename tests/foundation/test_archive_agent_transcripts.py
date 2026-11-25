# SPDX-License-Identifier: Apache-2.0
"""Tests for scripts/archive_agent_transcripts.py.

Builds synthetic provider stores under a temporary directory (never
touches real host session stores) and checks jvm-ghc admission,
cross-project rejection, secret scrubbing, compression round-trips,
bounded chunking, incremental sync, Gemini scratch archiving, Drive
receipt generation, and fail-closed unmounted-Drive refusal.
"""
from __future__ import annotations

import bz2
import json
import os
import shutil
import sqlite3
import sys
import tempfile
import unittest
import urllib.parse
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import archive_agent_transcripts as arch

JVM = "/Users/angerman/Projects/zw3rk/jvm-ghc"
REDEYE = "/Users/angerman/Projects/zw3rk/redeye"

SECRET_CASES = [
    ("token sk-ant-abcdefghijklmnopqrstuvwx done",
     "token <REDACTED_SECRET> done"),
    ("key ghp_abcdefghijklmnopqrstuvwxyz123456 tail",
     "key <REDACTED_SECRET> tail"),
    ("xai-abcdefghijklmnopqrstuvwx here",
     "<REDACTED_SECRET> here"),
    ("AIza" + "C" * 35 + " tail",
     "<REDACTED_SECRET> tail"),
    ("Authorization: Bearer abcdefghijklmnop1234",
     "Authorization: Bearer <REDACTED_SECRET>"),
    ("OPENAI_API_KEY=supersecretvalue99 rest",
     "OPENAI_API_KEY=<REDACTED_SECRET> rest"),
    ('{"access_token": "s3cr3t-value-99"}',
     '{"access_token": "<REDACTED_SECRET>"}'),
    ("-----BEGIN RSA PRIVATE KEY-----\\nMIIE\\n-----END RSA PRIVATE KEY-----",
     "<REDACTED_PRIVATE_KEY>"),
]


def _write(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


class ArchiveAgentTranscriptsTests(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="agent-logs-test-"))
        base = self.tmp / "stores"
        self.dirs = {}
        for name in ("claude", "codex", "muse", "grok", "gemini"):
            d = base / name
            d.mkdir(parents=True)
            self.dirs[name] = d
        self._saved = {}
        for attr, val in (
            ("CLAUDE_DIR", self.dirs["claude"]),
            ("CODEX_HOME", self.dirs["codex"]),
            ("MUSE_HOME", self.dirs["muse"]),
            ("GROK_HOME", self.dirs["grok"]),
            ("GEMINI_BRAIN", self.dirs["gemini"]),
            ("OPENCODE_DB", base / "opencode.db"),
        ):
            self._saved[attr] = getattr(arch, attr)
            setattr(arch, attr, val)
        self.out = self.tmp / "agent.logs"
        self.seed_ids = self._seed_all()

    def tearDown(self) -> None:
        for attr, val in self._saved.items():
            setattr(arch, attr, val)
        shutil.rmtree(self.tmp, ignore_errors=True)

    # -- fixtures ------------------------------------------------------
    def _seed_all(self) -> dict:
        # claude: one jvm-ghc project dir (plus nested subagent file).
        croot = self.dirs["claude"] / "-Users-angerman-Projects-zw3rk-jvm-ghc"
        _write(croot / "sess-a.jsonl",
               '{"role":"user","text":"hello jvm-ghc"}\n')
        _write(croot / "subagents" / "sub.jsonl",
               '{"role":"assistant","text":"subagent work"}\n')
        _write(self.dirs["claude"] / "-Users-angerman-Projects-zw3rk-redeye"
               / "other.jsonl", '{"role":"user","text":"redeye"}\n')

        # codex: sqlite threads table + sessions dir.
        db = self.dirs["codex"] / "state_5.sqlite"
        con = sqlite3.connect(str(db))
        con.execute("CREATE TABLE threads (id TEXT, cwd TEXT,"
                    " rollout_path TEXT, created_at INTEGER,"
                    " updated_at INTEGER, title TEXT, model_provider TEXT)")
        rollout_ok = self.dirs["codex"] / "rollouts" / "r1.jsonl"
        _write(rollout_ok, '{"type":"session_meta","payload":{"cwd":"%s"}}\n'
               '{"type":"item","text":"codex jvm work"}\n' % JVM)
        rollout_bad = self.dirs["codex"] / "rollouts" / "r2.jsonl"
        _write(rollout_bad, '{"type":"session_meta","payload":{"cwd":"%s"}}\n'
               % REDEYE)
        con.execute("INSERT INTO threads VALUES (?,?,?,?,?,?,?)",
                    ("t1", JVM, str(rollout_ok), 1, 2, "t", "openai"))
        con.execute("INSERT INTO threads VALUES (?,?,?,?,?,?,?)",
                    ("t2", REDEYE, str(rollout_bad), 1, 2, "t", "openai"))
        con.commit()
        con.close()
        _write(self.dirs["codex"] / "sessions" / "u1.jsonl",
               '{"type":"session_meta","payload":{"cwd":"%s-x"}}\n'
               % (JVM + "-wt-feat"))
        _write(self.dirs["codex"] / "sessions" / "u2.jsonl",
               '{"type":"session_meta","payload":{"cwd":"%s"}}\n' % REDEYE)

        # muse: session-index.db + unindexed log.
        mdb = self.dirs["muse"] / "session-index.db"
        con = sqlite3.connect(str(mdb))
        con.execute("CREATE TABLE sessions (session_id TEXT,"
                    " workspace_root TEXT, session_log_path TEXT,"
                    " provider_id TEXT, model_id TEXT, git_branch TEXT,"
                    " title TEXT, created_at_us INTEGER,"
                    " updated_at_us INTEGER)")
        mlog = self.dirs["muse"] / "logs" / "m1.jsonl"
        _write(mlog, '{"workspace_root":"%s","text":"muse work"}\n' % JVM)
        con.execute("INSERT INTO sessions VALUES (?,?,?,?,?,?,?,?,?)",
                    ("m1", JVM, str(mlog), "p", "mod", "b", "t", 1, 2))
        badlog = self.dirs["muse"] / "logs" / "mbad.jsonl"
        _write(badlog, '{"workspace_root":"%s"}\n' % REDEYE)
        con.execute("INSERT INTO sessions VALUES (?,?,?,?,?,?,?,?,?)",
                    ("mbad", REDEYE, str(badlog), "p", "mod", "b", "t", 1, 2))
        con.commit()
        con.close()
        _write(self.dirs["muse"] / "sessions" / "2026" / "un1.jsonl",
               '{"workspace_root":"%s","text":"unindexed"}\n' % JVM)

        # grok: URL-encoded session dirs.
        enc = urllib.parse.quote(JVM, safe="")
        _write(self.dirs["grok"] / "sessions" / enc / "s.jsonl",
               '{"text":"grok jvm"}\n')
        enc_bad = urllib.parse.quote(REDEYE, safe="")
        _write(self.dirs["grok"] / "sessions" / enc_bad / "s.jsonl",
               '{"text":"grok redeye"}\n')

        # gemini: brain uuid transcripts.
        parent = "11111111-1111-1111-1111-111111111111"
        child = "22222222-2222-2222-2222-222222222222"
        other = "33333333-3333-3333-3333-333333333333"
        head = ("<user_information>\nActive Workspaces:\n- %s\n\n"
                "Command Working Directory: %s\n</user_information>\n"
                % (JVM, JVM))
        _write(self.dirs["gemini"] / parent / ".system_generated" / "logs"
               / "transcript_full.jsonl",
               head + '{"text":"parent turn",'
               ' "conversationId":"%s"}\n' % child)
        _write(self.dirs["gemini"] / child / ".system_generated" / "logs"
               / "transcript_full.jsonl",
               head + '{"text":"child subagent turn"}\n')
        bad_head = ("<user_information>\nActive Workspaces:\n- %s\n\n"
                    "</user_information>\n" % REDEYE)
        _write(self.dirs["gemini"] / other / ".system_generated" / "logs"
               / "transcript_full.jsonl",
               bad_head + '{"text":"redeye gemini"}\n')
        return {"parent": parent, "child": child, "other": other}

    # -- positive: admission across all five synthetic stores ------------
    def test_discovers_all_five_synthetic_stores(self) -> None:
        by_provider: dict[str, list] = {}
        for fn in (arch.discover_claude, arch.discover_codex,
                   arch.discover_gemini, arch.discover_muse,
                   arch.discover_grok):
            for s in fn():
                by_provider.setdefault(s.provider, []).append(s)
        self.assertEqual(len(by_provider["claude"]), 2)
        self.assertEqual(len(by_provider["codex"]), 2)
        self.assertEqual(len(by_provider["muse"]), 2)
        self.assertEqual(len(by_provider["grok"]), 1)
        gem_ids = {s.session_id for s in by_provider["gemini"]}
        self.assertTrue(any(self.seed_ids["parent"][-8:] in g
                            for g in gem_ids))
        self.assertTrue(any(self.seed_ids["child"][-8:] in g
                            for g in gem_ids))
        self.assertFalse(any(self.seed_ids["other"][-8:] in g
                             for g in gem_ids))
        for sessions in by_provider.values():
            for s in sessions:
                self.assertNotIn("redeye", s.workspace.lower())

    def test_opencode_zero_rows_records_nothing(self) -> None:
        db = self.dirs["opencode"] if "opencode" in self.dirs else None
        _ = db
        odb = arch.OPENCODE_DB
        con = sqlite3.connect(str(odb))
        con.execute("CREATE TABLE session (id TEXT, directory TEXT,"
                    " title TEXT)")
        con.execute("CREATE TABLE message (id TEXT, session_id TEXT,"
                    " role TEXT, content TEXT)")
        con.execute("CREATE TABLE part (id TEXT, message_id TEXT)")
        con.commit()
        con.close()
        self.assertEqual(arch.discover_opencode(), [])

    # -- positive: redaction cases ---------------------------------------
    def test_redact_secrets_positive(self) -> None:
        for raw, expected in SECRET_CASES:
            with self.subTest(raw=raw[:24]):
                red, n = arch.redact_secrets(raw)
                self.assertEqual(red, expected)
                self.assertGreaterEqual(n, 1)
                arch.verify_no_unredacted_secrets(red)

    # -- negative: cross-project exclusion + fail-closed verifier --------
    def test_verify_fails_closed_on_raw_markers(self) -> None:
        with self.assertRaises(RuntimeError):
            arch.verify_no_unredacted_secrets(
                "leak ghp_abcdefghijklmnopqrstuvwxyz123456")
        with self.assertRaises(RuntimeError):
            arch.verify_no_unredacted_secrets(
                "leak sk-ant-abcdefghijklmnopqrstuvwx")

    def test_prose_prefix_mentions_do_not_abort_session(self) -> None:
        # Regression + positive + negative triad (INV-QUAL-007):
        # 1. Regression: prose/regex documentation mentioning short prefixes
        #    like `ghp_*` or `AKIA*` or base64 `AKIAxyz` used to trip bare
        #    substring _VERIFY_TOKENS and abort the whole session.
        prose = 'doc mentions `ghp_*`, `AKIA*`, and base64 chunk ZAKIAbcdef01\n'
        red, n = arch.redact_secrets(prose)
        self.assertEqual(n, 0)
        arch.verify_no_unredacted_secrets(red)
        # 2. Positive: real 16-char AWS access key ID and 20-char GitHub PAT
        #    on the same line are scrubbed cleanly and pass verification.
        mixed = 'doc `ghp_*` + real ghp_1234567890abcdef1234 + AKIAIOSFODNN7EXAMPLE\n'
        red2, n2 = arch.redact_secrets(mixed)
        self.assertEqual(n2, 2)
        self.assertIn("`ghp_*`", red2)
        self.assertNotIn("ghp_1234567890abcdef1234", red2)
        self.assertNotIn("AKIAIOSFODNN7EXAMPLE", red2)
        arch.verify_no_unredacted_secrets(red2)
        # 3. Negative: unredacted 16-char AWS key or 20-char GitHub PAT fails closed.
        with self.assertRaises(RuntimeError):
            arch.verify_no_unredacted_secrets("raw AKIAIOSFODNN7EXAMPLE here")

    def test_process_session_scrubs_and_roundtrips(self) -> None:
        src = (self.dirs["claude"]
               / "-Users-angerman-Projects-zw3rk-jvm-ghc" / "s.jsonl")
        _write(src, '{"text":"plain"}\n'
                    'key ghp_abcdefghijklmnopqrstuvwxyz123456\n'
                    'OPENAI_API_KEY=supersecretvalue99\n')
        sess = arch.Session("claude", "unit-one", src, JVM)
        rec = arch.process_session(sess, self.out, "bz2", None,
                                   max_part_bytes=10 * 1024 * 1024)
        self.assertEqual(rec["parts"], ["unit-one.jsonl.bz2"])
        blob = self.out / "claude" / rec["created_month"] / rec["parts"][0]
        data = bz2.decompress(blob.read_bytes()).decode()
        self.assertNotIn("ghp_", data)
        self.assertNotIn("supersecretvalue99", data)
        self.assertEqual(data.count("<REDACTED_SECRET>"), 2)
        self.assertEqual(rec["redactions"], 2)

    def test_process_session_fails_closed_on_leak(self) -> None:
        src = (self.dirs["claude"]
               / "-Users-angerman-Projects-zw3rk-jvm-ghc" / "leak.jsonl")
        _write(src, "token ghp_abcdefghijklmnopqrstuvwxyz123456\n")
        saved = arch.redact_secrets
        arch.redact_secrets = lambda line: (line, 0)  # type: ignore[assignment]
        try:
            sess = arch.Session("claude", "leak-one", src, JVM)
            with self.assertRaises(RuntimeError):
                arch.process_session(sess, self.out, "bz2", None)
        finally:
            arch.redact_secrets = saved  # type: ignore[assignment]

    # -- chunking + incremental ------------------------------------------
    def test_multipart_splits_on_newlines(self) -> None:
        src = (self.dirs["claude"]
               / "-Users-angerman-Projects-zw3rk-jvm-ghc" / "big.jsonl")
        _write(src, "".join('{"n":%d,"pad":"%s"}\n' % (i, "x" * 40)
                            for i in range(30)))
        sess = arch.Session("claude", "big-one", src, JVM)
        rec = arch.process_session(sess, self.out, "bz2", None,
                                   max_part_bytes=200)
        self.assertGreater(len(rec["parts"]), 1)
        self.assertTrue(all("part" in p for p in rec["parts"]))
        blob_dir = self.out / "claude" / rec["created_month"]
        joined = b"".join(bz2.decompress((blob_dir / p).read_bytes())
                          for p in sorted(rec["parts"]))
        self.assertEqual(joined, src.read_bytes())
        for p in rec["parts"]:
            self.assertTrue(
                bz2.decompress((blob_dir / p).read_bytes()).endswith(b"\n"))

    def test_main_bz2_end_to_end_and_incremental(self) -> None:
        rc = arch.main(["--out-dir", str(self.out), "--compression", "bz2",
                        "--jobs", "2", "--no-receipt"])
        self.assertEqual(rc, 0)
        first = json.loads((self.out / "summary.json").read_text())
        self.assertGreaterEqual(first["total_sessions"], 9)
        self.assertEqual(first["providers"]["claude"]["sessions"], 2)
        blobs = sorted(p for p in self.out.rglob("*.jsonl.bz2")
                         if p.name != "manifest.jsonl.bz2")
        self.assertTrue(blobs)
        mtimes = {p: p.stat().st_mtime_ns for p in blobs}
        rc = arch.main(["--out-dir", str(self.out), "--compression", "bz2",
                        "--jobs", "2", "--no-receipt"])
        self.assertEqual(rc, 0)
        for p, mt in mtimes.items():
            self.assertEqual(p.stat().st_mtime_ns, mt)
        src = (self.dirs["claude"]
               / "-Users-angerman-Projects-zw3rk-jvm-ghc" / "sess-a.jsonl")
        with open(src, "a", encoding="utf-8") as fh:
            fh.write('{"role":"user","text":"appended"}\n')
        rc = arch.main(["--out-dir", str(self.out), "--compression", "bz2",
                        "--jobs", "2", "--no-receipt"])
        self.assertEqual(rc, 0)
        second = json.loads((self.out / "summary.json").read_text())
        self.assertEqual(second["total_sessions"], first["total_sessions"])
        self.assertNotEqual(second["sync_index"], first["sync_index"])

    # -- positive: --out-dir isolation + lightweight Drive receipt --------
    def test_main_writes_gdrive_receipt(self) -> None:
        receipt = self.tmp / "receipt.json"
        rc = arch.main(["--out-dir", str(self.out), "--compression", "bz2",
                        "--jobs", "2", "--receipt", str(receipt)])
        self.assertEqual(rc, 0)
        text = receipt.read_text(encoding="utf-8")
        data = json.loads(text)
        self.assertEqual(data["schema_version"], 1)
        self.assertEqual(data["account"], "moritz.angermann@gmail.com")
        self.assertEqual(data["gdrive_folder"], "My Drive/jvm-ghc-agent-logs")
        self.assertEqual(data["compression"], "bz2")
        self.assertGreaterEqual(data["total_sessions"], 9)
        self.assertIn("compression_ratio", data)
        self.assertIn("manifest_sha256", data)
        self.assertEqual(data["providers"]["claude"]["sessions"], 2)
        for stats in data["providers"].values():
            self.assertIn("raw_bytes", stats)
            self.assertIn("compressed_bytes", stats)
        # Receipt is lightweight and carries zero local absolute paths.
        self.assertLess(receipt.stat().st_size, 2048)
        self.assertNotIn(str(Path.home()), text)
        self.assertNotIn(str(self.out), text)

    # -- positive: gemini scratch prompts archived + redacted -------------
    def test_gemini_scratch_archived_and_redacted(self) -> None:
        scratch = self.dirs["gemini"] / self.seed_ids["parent"] / "scratch"
        scratch.mkdir(parents=True, exist_ok=True)
        (scratch / "wo_test.md").write_text(
            "# worker prompt\nmodel: muse-spark-1.3\n"
            "OPENAI_API_KEY=supersecretvalue99\n", encoding="utf-8")
        (scratch / "notes.txt").write_text("plain notes\n",
                                           encoding="utf-8")
        (scratch / "ignored.bin").write_text("not a text suffix\n",
                                            encoding="utf-8")
        rc = arch.main(["--out-dir", str(self.out), "--compression", "bz2",
                        "--jobs", "2", "--no-receipt"])
        self.assertEqual(rc, 0)
        blobs = sorted((self.out / "gemini").rglob("*-scratch.jsonl.bz2"))
        self.assertEqual(len(blobs), 1)
        recs = [json.loads(line) for line in
                bz2.decompress(blobs[0].read_bytes()).decode().splitlines()]
        by_rel = {r["relpath"]: r["content"] for r in recs}
        self.assertIn("wo_test.md", by_rel)
        self.assertIn("notes.txt", by_rel)
        self.assertNotIn("ignored.bin", by_rel)
        self.assertIn("muse-spark-1.3", by_rel["wo_test.md"])
        self.assertNotIn("supersecretvalue99", by_rel["wo_test.md"])
        self.assertIn("<REDACTED_SECRET>", by_rel["wo_test.md"])
        manifest_raw = arch.decompress_bytes(
            self.out / "manifest.jsonl.bz2").decode()
        self.assertTrue(any('"model": "scratch"' in line
                            for line in manifest_raw.splitlines()))

    # -- negative: default out-dir refuses an unmounted Drive -------------
    def test_default_out_dir_refuses_unmounted_drive(self) -> None:
        saved_mount, saved_out = (arch.DEFAULT_GDRIVE_MOUNT,
                                  arch.DEFAULT_OUT_DIR)
        saved_env = os.environ.pop("GHC_JVM_AGENT_LOGS_DIR", None)
        arch.DEFAULT_GDRIVE_MOUNT = self.tmp / "no-such-drive-mount"
        arch.DEFAULT_OUT_DIR = (self.tmp / "no-such-drive-mount"
                                / "jvm-ghc-agent-logs")
        try:
            with self.assertRaises(RuntimeError):
                arch.main(["--jobs", "1", "--no-receipt"])
            self.assertFalse((self.tmp / "no-such-drive-mount").exists())
        finally:
            arch.DEFAULT_GDRIVE_MOUNT = saved_mount
            arch.DEFAULT_OUT_DIR = saved_out
            if saved_env is not None:
                os.environ["GHC_JVM_AGENT_LOGS_DIR"] = saved_env

    # -- negative: other project roots rejected at path and store level ---
    def test_is_jvmghc_path_filters_other_projects(self) -> None:
        for other in ("/Users/angerman/Projects/zw3rk/redeye",
                      "/Users/angerman/Projects/zw3rk/cabol",
                      "/Users/angerman/Projects/iohk/bean",
                      "/Users/angerman/Projects/zw3rk/birc"):
            self.assertFalse(arch.is_jvmghc_path(other))
            self.assertFalse(arch.is_jvmghc_path(other + "/src/Main.hs"))
        for good in (JVM, JVM + "/compiler", JVM + "-wt-feat",
                     "/private/tmp/jvm-ghc-123"):
            self.assertTrue(arch.is_jvmghc_path(good))

    def test_codex_rejects_cabol_and_bean_threads(self) -> None:
        db = self.dirs["codex"] / "state_5.sqlite"
        con = sqlite3.connect(str(db))
        n_before = len(arch.discover_codex())
        for tid, cwd in (
                ("cx-cabol", "/Users/angerman/Projects/zw3rk/cabol"),
                ("cx-bean", "/Users/angerman/Projects/iohk/bean")):
            rp = self.dirs["codex"] / "rollouts" / f"{tid}.jsonl"
            _write(rp, '{"type":"session_meta","payload":{"cwd":"%s"}}\n'
                   % cwd)
            con.execute("INSERT INTO threads VALUES (?,?,?,?,?,?,?)",
                        (tid, cwd, str(rp), 1, 2, "t", "openai"))
        con.commit()
        con.close()
        found = arch.discover_codex()
        self.assertEqual(len(found), n_before)
        for s in found:
            self.assertNotIn("cabol", s.workspace)
            self.assertNotIn("bean", s.workspace)

    def test_bundle_shards_packs_monthly_tars_and_skips_unchanged(self) -> None:
        stage = self.tmp / "ssd-stage"
        gdrive = self.tmp / "gdrive-dest"
        rc = arch.main([
            "--jobs", "2", "--compression", "bz2",
            "--bundle-shards", "--stage-dir", str(stage),
            "--out-dir", str(gdrive), "--no-receipt",
        ])
        self.assertEqual(rc, 0)
        idx_file = gdrive / "shards-index.json"
        self.assertTrue(idx_file.is_file())
        idx = json.loads(idx_file.read_text(encoding="utf-8"))
        self.assertGreaterEqual(len(idx), 5)
        tars = list((gdrive / "shards").glob("*.tar"))
        self.assertGreaterEqual(len(tars), 5)
        mtimes_before = {t.name: t.stat().st_mtime_ns for t in tars}
        rc2 = arch.main([
            "--jobs", "2", "--compression", "bz2",
            "--bundle-shards", "--stage-dir", str(stage),
            "--out-dir", str(gdrive), "--no-receipt",
        ])
        self.assertEqual(rc2, 0)
        for t in (gdrive / "shards").glob("*.tar"):
            self.assertEqual(t.stat().st_mtime_ns, mtimes_before[t.name])

    def test_grok_nested_uuid_dirs_do_not_collide_by_stem(self) -> None:
        # Regression + positive + negative triad (INV-QUAL-007):
        # Nested <uuid>/summary.json files under the same Grok workspace dir
        # used to share path.stem == "summary" and deduplicate to 1 session.
        enc = urllib.parse.quote(JVM, safe="")
        gdir = self.dirs["grok"] / "sessions" / enc
        _write(gdir / "uuid-1" / "summary.json", '{"id":1}\n')
        _write(gdir / "uuid-2" / "summary.json", '{"id":2}\n')
        _write(gdir / "uuid-2" / "auth.json", '{"secret":"ignored"}\n')
        found = arch.discover_grok()
        sids = {s.session_id for s in found}
        # 1 seeded top-level s.jsonl + 2 distinct nested summary.json; auth.json refused.
        self.assertEqual(len(sids), 3)


if __name__ == "__main__":
    unittest.main()
