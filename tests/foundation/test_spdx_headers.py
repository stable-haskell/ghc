# SPDX-License-Identifier: Apache-2.0
"""Every tracked .py/.hs/.java file must carry an SPDX-License-Identifier.

2026-09-06 periodic whole-tree review, finding L4. Project rule 11
(Agents.md) requires `SPDX-License-Identifier: Apache-2.0` on new source
where the language supports comments. Four tracked sources shipped without
one -- `patches/ghc/plugin/Ac8FrontendRw.hs`,
`patches/ghc/plugin/Ac8FrontendLoad.hs`, and the two C8 corpus-shape
programs -- and no gate checked the rule, which is why they slipped in.

This test is that gate. It enumerates via `git ls-files` (the index, not a
filesystem walk), so untracked scratch is out of scope. A glob that
matches nothing has passed silently in this repository twice; the scanned
list must be non-empty and above a floor well below the current ~940
tracked sources and well above zero.

Files that legitimately cannot carry a header -- frozen Goal 0001 evidence
excerpts, captured Cabal autogen, captured testsuite copies -- are named
individually with a one-line reason. A prefix skip is not an allowlist.
"""
from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

#: First N lines searched for the SPDX tag. Covers shebang + LANGUAGE
#: pragmas + the header itself. A tag buried in the body does not count.
HEADER_WINDOW = 30

#: Well below the ~940 tracked .py/.hs/.java files at introduction, well
#: above the empty-glob / tests-only-glob sizes that have passed silently.
MIN_TRACKED_SOURCES = 200

SPDX_RE = re.compile(r"SPDX-License-Identifier:\s+\S+")

#: Exact tracked path -> one-line reason. Never a prefix, glob, or
#: directory skip. A file that later gains a header must leave this map
#: or the stale-entry test fails.
ALLOWLIST: dict[str, str] = {
    'oracle/0001/evidence/2026-08-20T125749Z-0020-alex-3530-paths-experiment/Paths_alex.hs': 'captured Cabal autogen in 2026-08-20T125749Z-0020-alex-3530-paths-experiment; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T165748Z-0020-ghc-boot-git-setup/experiment/GitProbe.hs': 'frozen experiment source in 2026-08-20T165748Z-0020-ghc-boot-git-setup; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T165748Z-0020-ghc-boot-git-setup/sources/Setup.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T165748Z-0020-ghc-boot-git-setup; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T165748Z-0020-ghc-boot-git-setup/sources/Version.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T165748Z-0020-ghc-boot-git-setup; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/Cabal.DistDirLayout.storeDirectory.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/Cabal.PathsModule.generatePathsModule.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/Cabal.ProjectPlanning.computeInstallDirs.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Cmm.UniqueRenamer.note.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Driver.DynFlags.defaultFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Driver.Flags.codeGenFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Driver.Session.object-determinism-flag.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Iface.Binary.writeBinIface.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Iface.Flags.IfaceDynFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Iface.Recomp.Flags.fingerprintDynFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Types.Unique.object-determinism.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Unit.Module.Graph.hide-source-paths.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/GHC.Unit.Module.ModIface.Binary.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/hadrian.Cabal.ghcversion-file.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources/hadrian.Ghc.ghcversion-file.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-20T194000Z-0020-iface-determinism; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/Cabal.BuildPaths.autogen.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/Cabal.GHC.Internal.includePaths.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/Cabal.Program.GHC.renderGhcOptions.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/Cabal.Program.ResponseFile.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.DynFlags.Note-Implicit-include-paths.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.DynFlags.ghcVersionFile.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Flags.codeGenFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.IncludeSpecs.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Pipeline.Execute.collectIncludeDirs.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Pipeline.addImplicitQuoteInclude.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Session.addIncludePath-picPOpts.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Session.addIncludePath.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Session.augmentByWorkingDirectory.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Session.opt_P_signature.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Driver.Session.setStubDir-setOutputDir.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Iface.Flags.IfaceDynFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Iface.Recomp.Binary.computeFingerprint.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Iface.Recomp.Flags.fingerprintDynFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Iface.Recomp.Types.IfaceSelfRecomp.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Iface.Recomp.mkSelfRecomp.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.SysTools.Cpp.getGhcVersionIncludeFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.SysTools.Cpp.offsetIncludePaths.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause/sources/GHC.Utils.Binary.FingerprintWithValue.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T075200Z-0020-hi-flags-root-cause; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv/sources/Cabal.GHC.Build.Modules.runGhcProg.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T082200Z-0020-cabal-dummy-rsp-argv; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv/sources/Cabal.Program.GHC.runGHCWithResponseFile.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T082200Z-0020-cabal-dummy-rsp-argv; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv/sources/Cabal.Program.ResponseFile.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T082200Z-0020-cabal-dummy-rsp-argv; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv/sources/Cabal.Utils.withTempFileEx.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T082200Z-0020-cabal-dummy-rsp-argv; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv/sources/ghc-bignum.Dummy.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T082200Z-0020-cabal-dummy-rsp-argv; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv/sources/ghc-prim.Dummy.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T082200Z-0020-cabal-dummy-rsp-argv; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T085000Z-0020-hi-semantic-diff/sources/GHC.Driver.Session.opt_P_signature.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T085000Z-0020-hi-semantic-diff; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T085000Z-0020-hi-semantic-diff/sources/GHC.Iface.Recomp.Flags.opt_P_signature.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T085000Z-0020-hi-semantic-diff; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T085000Z-0020-hi-semantic-diff/sources/GHC.Settings.IO.toolSettings_opt_P_fingerprint.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T085000Z-0020-hi-semantic-diff; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T102500Z-0020-dx1-stage2-fwrite/sources/GHC.Driver.Flags.codeGenFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T102500Z-0020-dx1-stage2-fwrite; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T144500Z-0020-dx2-opt-p-signature/fixtures/Dummy.hs': 'captured test fixture in 2026-08-21T144500Z-0020-dx2-opt-p-signature; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T160000Z-0020-dx3-optp-strings/sources/Cabal.GHC.Internal.ghcOptCppIncludes.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T160000Z-0020-dx3-optp-strings; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T160000Z-0020-dx3-optp-strings/sources/Cabal.Program.GHC.optP-include.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T160000Z-0020-dx3-optp-strings; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T160000Z-0020-dx3-optp-strings/sources/GHC.Driver.Session.addOptP.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T160000Z-0020-dx3-optp-strings; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T160000Z-0020-dx3-optp-strings/sources/GHC.Internal.Fingerprint.fingerprintString.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T160000Z-0020-dx3-optp-strings; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T163000Z-0020-p-det-optp-out-stable/sources/Cabal.Program.ResponseFile.escape.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T163000Z-0020-p-det-optp-out-stable; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T163000Z-0020-p-det-optp-out-stable/sources/GHC.Driver.CmdLine.processArgs-at.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T163000Z-0020-p-det-optp-out-stable; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-21T163000Z-0020-p-det-optp-out-stable/sources/GHC.Internal.ResponseFile.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-21T163000Z-0020-p-det-optp-out-stable; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/incomplete-out-logs/PackageInfo_hp2ps.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/incomplete-out-logs/PackageInfo_unlit.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/incomplete-out-logs/Paths_hp2ps.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/incomplete-out-logs/Paths_unlit.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/incomplete-out-logs/hp2ps/autogen/PackageInfo_hp2ps.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/incomplete-out-logs/hp2ps/autogen/Paths_hp2ps.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/stage2-cabal-logs/hp2ps-0.1-hp2ps/build/hp2ps/autogen/PackageInfo_hp2ps.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/stage2-cabal-logs/hp2ps-0.1-hp2ps/build/hp2ps/autogen/Paths_hp2ps.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/stage2-cabal-logs/unlit-0.1-unlit/build/unlit/autogen/PackageInfo_unlit.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire/captured/stage2-cabal-logs/unlit-0.1-unlit/build/unlit/autogen/Paths_unlit.hs': 'captured Cabal autogen in 2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-25T234500Z-0020-wire19-flags-fp-causal-isolation/sources/GHC.Iface.Flags.IfaceDynFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-25T234500Z-0020-wire19-flags-fp-causal-isolation; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-26T011500Z-0020-wire19-flags-fp-lbi-argv-capture/sources/Cabal.ShowBuildInfo.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-26T011500Z-0020-wire19-flags-fp-lbi-argv-capture; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth/deep-triage/diagnostics-d12/excerpts/ghc-9.8.4-fingerprintDynFlags.hs': 'captured upstream GHC/Cabal excerpt in 2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-30T114900Z-0020-rev49-opaque-iface-hash-usagefile-out-divergence/one-off-probe/ProbeConsistency.hs': 'frozen one-off probe source in 2026-08-30T114900Z-0020-rev49-opaque-iface-hash-usagefile-out-divergence; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-30T195500Z-0020-rev49-t1b-allowlist-standing-auth-package/harvest/alex-smoke/Tok.hs': 'captured harvest fixture in 2026-08-30T195500Z-0020-rev49-t1b-allowlist-standing-auth-package; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/A.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/B.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/C.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/Hub.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/M1.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/j1/A.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/j1/B.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/j1/C.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/j2/A.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/j2/B.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/j2/C.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/jf1/A.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/jf1/B.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/jf1/C.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/jf2/A.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/jf2/B.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/jf2/C.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/pre/A.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/repro/pre/B.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/Hub.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M1.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M10.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M11.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M12.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M13.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M14.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M15.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M16.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M17.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M18.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M19.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M2.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M20.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M3.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M4.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M5.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M6.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M7.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M8.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/M9.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/Hub.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M1.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M10.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M11.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M12.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M13.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M14.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M15.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M16.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M17.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M18.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M19.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M2.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M20.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M3.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M4.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M5.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M6.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M7.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M8.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/M9.hs': 'frozen unique-fix repro source in 2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-08-31T170000Z-0020-rev49-c3-iface-hash-e4-e2-decode-recompute/one-off-probe/ProbeIfaceHashTuple.hs': 'frozen one-off probe source in 2026-08-31T170000Z-0020-rev49-c3-iface-hash-e4-e2-decode-recompute; INV-TEST-001, do not mutate',
    'oracle/0001/evidence/2026-09-03T100000Z-0020-ghc-upstream-findings/testsuite-determ025/A.hs': 'captured GHC testsuite fixture in 2026-09-03T100000Z-0020-ghc-upstream-findings; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/native-algebraic-next/TreeHeightRenamed.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_native_algebraic_renamed_pipeline.py SOURCE_SHA256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-T7689/T7689.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_ghc_testsuite_next_cases.py evidence source_sha256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun004/cgrun004.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_native_list_constructor_pipeline.py SOURCE_SHA256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun005/cgrun005.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_native_closed_let_pipeline.py SOURCE_SHA256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun006/cgrun006.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_native_lazy_list_pipeline.py SOURCE_SHA256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun007/cgrun007.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_native_algebraic_tree_pipeline.py SOURCE_SHA256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun008/cgrun008.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_ghc_testsuite_next_cases.py evidence source_sha256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun009/cgrun009.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_ghc_testsuite_next_cases.py evidence source_sha256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-cgrun010/cgrun010.hs': 'captured upstream testsuite copy byte-pinned by tests/e2e/test_native_closed_literal_caf_pipeline.py SOURCE_SHA256; INV-TEST-001, do not mutate',
    'tests/e2e/fixtures/upstream-t21962/T21962.hs': 'captured upstream testsuite copy byte-pinned by tests/foundation/test_pixel_temurin_ref_scrutinee_triad.py FIXTURE_DOC; INV-TEST-001, do not mutate',
}

def _tracked_sources() -> list[str]:
    """Tracked .py/.hs/.java paths from `git ls-files`, not a walk."""
    proc = subprocess.run(
        ["git", "ls-files", "-z"],
        cwd=ROOT,
        capture_output=True,
        check=True,
    )
    out: list[str] = []
    for raw in proc.stdout.split(b"\0"):
        if not raw:
            continue
        rel = raw.decode("utf-8")
        if rel.endswith((".py", ".hs", ".java")):
            out.append(rel)
    return out


def _has_spdx(text: str) -> bool:
    head = "\n".join(text.splitlines()[:HEADER_WINDOW])
    return bool(SPDX_RE.search(head))


class SpdxHeaderTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tracked = _tracked_sources()

    def test_scanned_list_is_nonempty_and_above_floor(self) -> None:
        """Control: an empty or tiny glob must not pass having measured nothing."""
        n = len(self.tracked)
        self.assertGreater(
            n,
            0,
            "git ls-files returned no .py/.hs/.java paths -- this test "
            "would pass having measured nothing",
        )
        self.assertGreaterEqual(
            n,
            MIN_TRACKED_SOURCES,
            f"git ls-files returned only {n} .py/.hs/.java paths; "
            f"floor is {MIN_TRACKED_SOURCES}. A glob that matches a "
            "narrow subtree would pass silently, the shape that has "
            "bitten this repository twice.",
        )

    def test_header_matcher_accepts_known_forms_and_rejects_absence(self) -> None:
        """Firing control for the matcher itself."""
        self.assertTrue(_has_spdx("# SPDX-License-Identifier: Apache-2.0\n"))
        self.assertTrue(_has_spdx("-- SPDX-License-Identifier: Apache-2.0\n"))
        self.assertTrue(_has_spdx("// SPDX-License-Identifier: Apache-2.0\n"))
        self.assertTrue(
            _has_spdx("#!/usr/bin/env python3\n# SPDX-License-Identifier: Apache-2.0\n")
        )
        self.assertTrue(
            _has_spdx(
                "{-# LANGUAGE MagicHash #-}\n-- SPDX-License-Identifier: Apache-2.0\n"
            )
        )
        self.assertFalse(_has_spdx(""))
        self.assertFalse(_has_spdx("module Foo where\n"))
        self.assertFalse(_has_spdx("package x;\nclass Y {}\n"))
        self.assertFalse(_has_spdx("# SPDX-License-Identifier:\n"))

    def test_every_tracked_source_has_spdx_or_is_allowlisted(self) -> None:
        missing = []
        for rel in self.tracked:
            text = (ROOT / rel).read_text(encoding="utf-8", errors="replace")
            if _has_spdx(text):
                continue
            if rel in ALLOWLIST:
                continue
            missing.append(rel)
        self.assertEqual(
            missing,
            [],
            "tracked .py/.hs/.java without SPDX-License-Identifier and "
            "not on the exact-path allowlist:\n  " + "\n  ".join(missing),
        )

    def test_allowlist_entries_are_tracked_missing_spdx_and_reasoned(self) -> None:
        """A stale allowlist entry (file gone, or now carrying a header)
        is a failure. Reasons must be non-empty. Paths are exact."""
        tracked = set(self.tracked)
        stale_gone = []
        stale_now_headed = []
        empty_reason = []
        wild = []
        for rel, reason in ALLOWLIST.items():
            if "*" in rel or "?" in rel or rel.endswith("/"):
                wild.append(rel)
            if not (reason and reason.strip()):
                empty_reason.append(rel)
            if rel not in tracked:
                stale_gone.append(rel)
                continue
            text = (ROOT / rel).read_text(encoding="utf-8", errors="replace")
            if _has_spdx(text):
                stale_now_headed.append(rel)
        self.assertEqual(wild, [], f"allowlist used a glob/prefix, not an exact path: {wild}")
        self.assertEqual(empty_reason, [], f"allowlist reason empty: {empty_reason}")
        self.assertEqual(
            stale_gone,
            [],
            "allowlist names paths git ls-files does not track: " + ", ".join(stale_gone),
        )
        self.assertEqual(
            stale_now_headed,
            [],
            "allowlist names files that now carry SPDX; remove them: "
            + ", ".join(stale_now_headed),
        )


if __name__ == "__main__":
    unittest.main()
