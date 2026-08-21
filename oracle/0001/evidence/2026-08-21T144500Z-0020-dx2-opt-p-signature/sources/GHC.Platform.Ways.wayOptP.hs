-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Platform/Ways.hs lines 203-208
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
wayOptP :: Platform -> Way -> [String]
wayOptP _ (WayCustom {}) = []
wayOptP _ WayThreaded = []
wayOptP _ WayDebug    = []
wayOptP _ WayDyn      = []
wayOptP _ WayProf     = ["-DPROFILING"]
