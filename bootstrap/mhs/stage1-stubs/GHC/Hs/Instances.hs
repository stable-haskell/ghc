-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Hs/Instances.hs.
--
-- The derived Data instances for the GHC AST (GHC.Hs.Instances.*) are only
-- needed for -ddump-*-ast, HIE files and TH annotations, none of which Stage 2
-- uses. Importing nothing keeps mhs from compiling ~340 derived instances.
module GHC.Hs.Instances () where
