-- SPDX-License-Identifier: Apache-2.0
-- | Phase 0: RTS @r14@/@lr@ use audit.
--
-- The NCG wants @lr@ (r14) as a scratch register between calls
-- ('Arm32Regs.freeGprs' takes a @withLr@ flag for exactly this), but that
-- is only sound if the RTS never keeps Haskell state live in @lr@ across
-- a call boundary.  This module is a pure, dependency-free text scanner:
-- feed it the RTS sources that own @lr@ ('StgCRun.c', the @rts/*.cmm@
-- sources and @rts-headers/include/stg/MachRegs/arm32.h@) and it reports
-- every @r14@/@lr@ mention plus a verdict.  The integrator wires
-- 'lrMayAllocate' (or 'lrAllocConfig') into the @withLr@ argument of
-- 'Arm32Regs.freeGprs'; nothing in this module touches codegen itself.
module Arm32LrAudit
  ( LrUseKind (..)
  , LrUse (..)
  , LrAuditVerdict (..)
  , scanLrUses
  , auditLrUses
  , lrMayAllocate
  , LrAllocConfig (..)
  , lrAllocConfig
  ) where

import Data.Char (isAlphaNum, toLower)

-- | How one source line uses @lr@.
data LrUseKind
  = LrSave -- ^ @stmfd sp!, {..., lr}@ / push: StgRun preserves @lr@ on entry
  | LrRestore -- ^ @ldmfd sp!, {..., lr}@ / pop: StgRun restores @lr@ on exit
  | LrClobberDecl -- ^ @%lr@ in an asm clobber list: GCC knows @lr@ dies here
  | LrReturn -- ^ @bx lr@ style return: reads @lr@, keeps no state in it
  | LrOther -- ^ Anything else: must be explained before @lr@ is allocated
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One @r14@/@lr@ mention in an RTS source file.
data LrUse = LrUse
  { useFile :: !String -- ^ Label of the scanned text (e.g. @rts/StgCRun.c@)
  , useLine :: !Int -- ^ 1-based line number
  , useText :: !String -- ^ The source line
  , useKind :: !LrUseKind -- ^ Classification of the use
  } deriving (Eq, Ord, Show)

-- | Audit outcome.  @lr@ is safe to allocate only together with the
-- listed conditions; the conditions are part of the verdict so they
-- survive into logs and reports rather than living in a comment.
data LrAuditVerdict
  = LrSafeToAllocate
      { lrConditions :: ![String] -- ^ Must all hold while @lr@ is allocated
      }
  | LrUnsafe
      { lrReasons :: ![String] -- ^ Each must be resolved before retrying
      }
  deriving (Eq, Show)

-- | Scan one file text for @r14@/@lr@ mentions.
-- @scanLrUses label content@; lines are numbered from 1.
--
-- The scan is preprocessor-aware: it tracks @#if@\/@#ifdef@\/@#ifndef@\/
-- @#elif@\/@#else@\/@#endif@ nesting and only reports uses whose
-- enclosing conditions do not positively select a non-ARM host
-- architecture.  Comment-only lines are out of scope (prose cannot
-- hold register state).  Whole multi-arch files such as
-- @rts/StgCRun.c@ can therefore be fed in directly: x86-64 @r14@,
-- PPC @mflr@ and stack-layout comments do not constrain ARM @lr@.
scanLrUses :: String -> String -> [LrUse]
scanLrUses label content = go [] (zip [1 ..] (lines content))
  where
    go _ [] = []
    go stack ((n, ln) : rest) = case ppDirective ln of
      Just action -> go (applyDirective action stack) rest
      Nothing
        | inArmScope stack && isCodeLine ln && mentionsLr ln ->
            LrUse label n ln (classifyLrUse ln) : go stack rest
        | otherwise -> go stack rest

-- | Preprocessor nesting update for one directive line.
data PpAction
  = PpPush !String -- ^ @#if@\/@#ifdef@\/@#ifndef@: push the condition
  | PpReplace !String -- ^ @#elif@\/@#else@: replace the top condition
  | PpPop -- ^ @#endif@: pop
  deriving (Eq, Show)

-- | Parse a preprocessor directive line, if it is one.  Only the
-- leading keyword and the condition text are significant.
ppDirective :: String -> Maybe PpAction
ppDirective ln = case words (dropWhile (== ' ') (dropWhile (== '\t') ln)) of
  ("#if" : cond) -> Just (PpPush (unwords cond))
  ("#ifdef" : cond) -> Just (PpPush (unwords cond))
  ("#ifndef" : cond) -> Just (PpPush (unwords cond))
  ("#elif" : cond) -> Just (PpReplace (unwords cond))
  ("#else" : _) -> Just (PpReplace "")
  ("#endif" : _) -> Just PpPop
  _ -> Nothing

-- | Apply a preprocessor action to the condition stack.
applyDirective :: PpAction -> [String] -> [String]
applyDirective (PpPush c) stack = c : stack
applyDirective (PpReplace c) (_ : stack) = c : stack
applyDirective (PpReplace _) [] = []
applyDirective PpPop (_ : stack) = stack
applyDirective PpPop [] = []

-- | Condition markers that select a non-ARM host architecture.  Uses
-- under them do not constrain ARM @lr@.
otherArchMarkers :: [String]
otherArchMarkers =
  [ "i386_host_arch", "x86_64_host_arch", "aarch64_host_arch"
  , "powerpc_host_arch", "powerpc64_host_arch", "powerpc64le_host_arch"
  , "ppc_host_arch", "ppc64_host_arch", "riscv64_host_arch"
  , "loongarch64_host_arch", "wasm32_host_arch", "javascript_host_arch"
  , "s390x_host_arch", "sparc_host_arch", "alpha_host_arch"
  ]

-- | 'True' iff the line is code rather than a comment.  Comment prose
-- (line comments, block-comment openers and @*@ continuations) cannot
-- keep Haskell state in @lr@, so it is out of audit scope; the string
-- contents of code lines (such as inline @asm@ templates) are in scope.
isCodeLine :: String -> Bool
isCodeLine ln = case dropWhile (`elem` " \t") ln of
  '/' : '/' : _ -> False
  '/' : '*' : _ -> False
  '*' : _ -> False
  _ -> True

-- | 'True' iff no enclosing preprocessor condition positively selects
-- a non-ARM architecture.  A condition naming @arm_host_arch@ counts
-- as ARM even if it also names another arch, erring toward auditing.
inArmScope :: [String] -> Bool
inArmScope = all scopeOk
  where
    scopeOk cond =
      let l = map toLower cond
      in "arm_host_arch" `isInfixOf` l
          || not (any (`isInfixOf` l) otherArchMarkers)

-- | Audit a batch of @(label, content)@ RTS texts.  The verdict is
-- 'LrSafeToAllocate' iff the scan finds at least one save and one
-- restore, every remaining mention is a clobber declaration or a
-- return, and nothing is left unexplained.
auditLrUses :: [(String, String)] -> ([LrUse], LrAuditVerdict)
auditLrUses files =
  let uses = concatMap (uncurry scanLrUses) files
      kinds = map useKind uses
      has k = k `elem` kinds
      others = filter ((== LrOther) . useKind) uses
      verdict
        | not (null others) =
            LrUnsafe
              [ "unexplained lr use at " ++ useFile u ++ ":" ++ show (useLine u)
              | u <- others
              ]
        | not (has LrSave) = LrUnsafe ["no lr save (stmfd/push) found in scanned texts"]
        | not (has LrRestore) = LrUnsafe ["no lr restore (ldmfd/pop) found in scanned texts"]
        | not (has LrClobberDecl) =
            LrUnsafe ["lr not listed in the StgRun asm clobber set"]
        | otherwise =
            LrSafeToAllocate
              [ "StgRun saves lr on entry (stmfd sp!, {r4-r11, ip, lr})"
              , "StgRun restores lr on exit (ldmfd sp!, {r4-r11, ip, lr})"
              , "lr is in the StgRun asm clobber set, so GCC assumes it dies"
              , "scanned RTS texts keep no Haskell state in lr: only save, restore, clobber and bx-lr return"
              , "ARM-state STG code only; ARM<->Thumb calls go through linker veneers, never through lr"
              ]
  in (uses, verdict)

-- | The predicate the integrator wires into codegen: 'True' iff the
-- audit verdict permits allocating @lr@ (the @withLr@ argument of
-- 'Arm32Regs.freeGprs').
lrMayAllocate :: LrAuditVerdict -> Bool
lrMayAllocate (LrSafeToAllocate _) = True
lrMayAllocate (LrUnsafe _) = False

-- | Config fragment for the allocator.  The integrator threads
-- 'allowLrAlloc' into 'Arm32Regs.freeGprs' as its @withLr@ argument.
newtype LrAllocConfig = LrAllocConfig
  { allowLrAlloc :: Bool -- ^ Mirrors 'lrMayAllocate' for the audited verdict
  } deriving (Eq, Show)

-- | Build the allocator config fragment from an audit verdict.
lrAllocConfig :: LrAuditVerdict -> LrAllocConfig
lrAllocConfig = LrAllocConfig . lrMayAllocate

-- | 'True' iff the line mentions @lr@ or @r14@ as a register token.
-- Tokens are maximal alphanumeric runs of the lowercased line, so
-- @%lr@, @{lr@ and @r14@ match while @clr@ or @already@ do not.
mentionsLr :: String -> Bool
mentionsLr = any (`elem` ["lr", "r14"]) . tokens
  where
    tokens :: String -> [String]
    tokens = words . map (\c -> if isAlphaNum c then toLower c else ' ')

-- | Classify a line already known to mention @lr@.
classifyLrUse :: String -> LrUseKind
classifyLrUse ln
  | has "stm" = LrSave
  | has "push" = LrSave
  | has "ldm" = LrRestore
  | has "pop" = LrRestore
  | has "%lr" = LrClobberDecl
  | has "clobber" = LrClobberDecl
  | has "bx" = LrReturn
  | otherwise = LrOther
  where
    lowered = map toLower ln
    has sub = sub `isInfixOf` lowered

-- | Substring test (local to avoid extra dependencies).
isInfixOf :: String -> String -> Bool
isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails ys@(_ : xs) = ys : tails xs
