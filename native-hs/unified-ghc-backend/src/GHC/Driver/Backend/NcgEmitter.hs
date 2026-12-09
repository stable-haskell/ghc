-- SPDX-License-Identifier: Apache-2.0
-- | Real @NCG@ (@-fasm@) assembly emission for canonical @MSTG@
-- functions (Goal 0037 NCG slice, @INV-COMP-007@).
--
-- 'NcgAsmTarget' is the closed assembly set this slice lowers:
-- @x86_64-unknown-linux@ (ELF, AT&T syntax, System V AMD64 ABI) and
-- @aarch64-apple-darwin@ (Mach-O, AAPCS64); 'NcgFunction' is the
-- canonical @MSTG 3.0@ function subset this slice consumes (pure
-- integer arithmetic, direct calls, zero-tested conditionals, and
-- value\/expression lets over parameters and literals);
-- 'emitNcgAssembly' lowers validated functions to real @.s@ text with
-- C-ABI prologues, ready for an external assembler
-- (@clang -c@) and verifier (@llvm-objdump@, @llvm-readobj@, @otool@).
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this emitter
-- ('ncgEmitterUsesHadrian').
--
-- See Note [NCG Emitter].
module GHC.Driver.Backend.NcgEmitter
  ( NcgAsmTarget (..)
  , parseNcgAsmTarget
  , ncgAsmTriple
  , ncgAsmFlavor
  , ncgAsmTargets
  , NcgOp (..)
  , NcgCmp (..)
  , NcgValue (..)
  , NcgExpr (..)
  , NcgFunction (..)
  , maxNcgArgs
  , maxNcgDepth
  , maxNcgLets
  , maxNcgCases
  , ncgFrameBytes
  , checkNcgSymbol
  , validateNcgFunction
  , emitNcgAssembly
  , ncgEmitterUsesHadrian
  ) where

import Data.Char (isAlpha, isAlphaNum, isSpace)

-- | Closed assembly targets this slice lowers. Total over the two
-- supported @INV-COMP-003@ triples; anything else is refused by
-- 'parseNcgAsmTarget', never silently defaulted.
-- See Note [NCG Emitter].
data NcgAsmTarget
  = NcgElfX86_64
  | NcgMachoAarch64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Resolve an @arch-vendor-os@ spelling to its assembly target. Only
-- the two supported triples resolve; anything else fails closed.
-- See Note [NCG Emitter].
parseNcgAsmTarget :: String -> Either String NcgAsmTarget
parseNcgAsmTarget triple = case triple of
  "x86_64-unknown-linux" -> Right NcgElfX86_64
  "aarch64-apple-darwin" -> Right NcgMachoAarch64
  other ->
    Left
      ( "ncg-emitter: unsupported assembly triple: " ++ show other
          ++ " (refusing; want x86_64-unknown-linux|aarch64-apple-darwin)"
      )

-- | Canonical triple spelling of an assembly target. Total over
-- 'NcgAsmTarget'.
-- See Note [NCG Emitter].
ncgAsmTriple :: NcgAsmTarget -> String
ncgAsmTriple NcgElfX86_64 = "x86_64-unknown-linux"
ncgAsmTriple NcgMachoAarch64 = "aarch64-apple-darwin"

-- | Object/ABI flavor of an assembly target: the format and C ABI the
-- emitted @.s@ text obeys. Total over 'NcgAsmTarget'.
-- See Note [NCG Emitter].
ncgAsmFlavor :: NcgAsmTarget -> String
ncgAsmFlavor NcgElfX86_64 = "elf-sysv"
ncgAsmFlavor NcgMachoAarch64 = "macho-aapcs64"

-- | Canonical assembly-triple spellings, in target order.
-- See Note [NCG Emitter].
ncgAsmTargets :: [String]
ncgAsmTargets = map ncgAsmTriple [NcgElfX86_64, NcgMachoAarch64]

-- | Closed pure 64-bit integer operators. Division, remainder, and
-- floating point are absent on purpose: requesting them must extend
-- this type, never silently degrade to a wrong sequence. Shifts are
-- logical-left (@NcgShl@), logical-right (@NcgShr@), and
-- arithmetic-right (@NcgSar@); the shift count is masked modulo 64
-- by both target ISAs (@%cl@ on @x86_64@, register operand on
-- @aarch64@), and the emitter documents that masking rather than
-- inventing a per-target divergence.
-- See Note [NCG Emitter].
data NcgOp
  = NcgAdd
  | NcgSub
  | NcgMul
  | NcgAnd
  | NcgOr
  | NcgXor
  | NcgShl
  | NcgShr
  | NcgSar
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Closed 64-bit comparison operators, signed and unsigned.
-- Lowering materializes the 0\/1 result ('NcgCompare') or branches
-- directly on the flags ('NcgCondCmp', 'NcgSwitch' dispatch uses
-- 'NcgCEq'); signed\/unsigned confusion here would silently invert
-- results for negative operands, so the two families are distinct
-- constructors, never a boolean flag.
-- See Note [NCG Emitter].
data NcgCmp
  = NcgCEq
  | NcgCNe
  | NcgCLt
  | NcgCLe
  | NcgCGt
  | NcgCGe
  | NcgCULT
  | NcgCULE
  | NcgCUGT
  | NcgCUGE
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Leaf operands: a function parameter by name or a signed 64-bit
-- integer literal.
-- See Note [NCG Emitter].
data NcgValue
  = NcgParam String
  | NcgConst Integer
  deriving (Eq, Ord, Show)

-- | Canonical @MSTG@ function-body subset: a value, pure arithmetic
-- and 64-bit comparisons over nested expressions, a direct call
-- with nested arguments, a zero-tested conditional, a generalized
-- compare-then-branch conditional, a multi-way switch, or a let
-- binding a nested right-hand side.
-- 'NcgCond' @cond then_ else_@ runs @then_@ when @cond@ evaluates to
-- zero and @else_@ otherwise (the @MCase@-on-literal-zero shape).
-- 'NcgCondCmp' runs its then-branch when the comparison is true
-- (a flags branch, no 0/1 materialization); 'NcgSwitch' dispatches
-- on equality against each case tag in order, falling through to
-- the default expression.
-- Every other @MSTG 3.0@ node (heap allocation, case on tags beyond
-- zero-testing, foreign calls, unboxed returns) is outside this
-- slice and must be handled by extending this type with its own
-- refusal or lowering, never by reinterpreting these nodes.
-- See Note [NCG Emitter].
data NcgExpr
  = NcgVal NcgValue
  | NcgArith NcgOp NcgExpr NcgExpr
  | NcgCompare NcgCmp NcgExpr NcgExpr
  | NcgCall String [NcgExpr]
  | NcgCond NcgExpr NcgExpr NcgExpr
  | NcgCondCmp NcgCmp NcgExpr NcgExpr NcgExpr NcgExpr
  | NcgSwitch NcgExpr [(Integer, NcgExpr)] NcgExpr
  | NcgLet String NcgExpr NcgExpr
  deriving (Eq, Show)

-- | One canonical @MSTG@ function: an assembly symbol, up to
-- 'maxNcgArgs' register-passed parameters, and a single body
-- expression whose value is the function result.
-- See Note [NCG Emitter].
data NcgFunction = NcgFunction
  { ncgFuncName :: String
  , ncgFuncArgs :: [String]
  , ncgFuncBody :: NcgExpr
  }
  deriving (Eq, Show)

-- | Register-passed parameter budget, matching both ABIs lowered here
-- (System V AMD64 integer registers and AAPCS64 @x0@-@x7@). A wider
-- arity is refused rather than silently passed differently.
-- See Note [NCG Emitter].
maxNcgArgs :: Int
maxNcgArgs = 6

-- | Expression-nesting budget guarding the recursive lowering pass.
-- Deeper bodies are refused rather than risking stack exhaustion in
-- the emitter.
-- See Note [NCG Emitter].
maxNcgDepth :: Int
maxNcgDepth = 256

-- | Let-binding budget of one function: every 'NcgLet' reserves one
-- 8-byte frame slot, so the frame stays bounded and 16-byte aligned.
-- See Note [NCG Emitter].
maxNcgLets :: Int
maxNcgLets = 1024

-- | Switch-case budget of one 'NcgSwitch': dispatch is a linear
-- compare chain, so an unbounded case list is refused rather than
-- emitted as an unbounded instruction sequence.
-- See Note [NCG Emitter].
maxNcgCases :: Int
maxNcgCases = 64

-- | Reserved let-slot frame bytes for a slot count: @slots * 8@
-- rounded up to a 16-byte multiple on both ABIs (a negative count
-- reserves nothing). This is the exact reserve 'reserve' emits, so
-- planners outside the emitter can size frames without re-deriving
-- the rounding.
-- See Note [NCG Emitter].
ncgFrameBytes :: Int -> Int
ncgFrameBytes slots
  | slots <= 0 = 0
  | otherwise = alignFrame (slots * 8)

-- | Maximum exclusive bound of a signed 64-bit literal.
-- See Note [NCG Emitter].
maxNcgConst :: Integer
maxNcgConst = 9223372036854775808

-- | 'True' for a character permitted inside an assembly symbol after
-- the first character.
-- See Note [NCG Emitter].
isNcgSymbolRest :: Char -> Bool
isNcgSymbolRest c = isAlphaNum c || c == '_' || c == '.' || c == '$'

-- | Validate an assembly symbol: non-empty, starting with a letter,
-- underscore, or dot, continuing with symbol characters. Anything
-- else is refused rather than emitted into @.globl@\/call position.
-- See Note [NCG Emitter].
checkNcgSymbol :: String -> Either String String
checkNcgSymbol text = case text of
  [] -> Left "ncg-emitter: empty symbol refused (refusing to emit a nameless function)"
  (first : rest)
    | not (isAlpha first || first == '_' || first == '.') ->
        Left ("ncg-emitter: bad symbol start refused: " ++ show text)
    | any (not . isNcgSymbolRest) rest ->
        Left ("ncg-emitter: bad symbol character refused: " ++ show text)
    | otherwise -> Right text

-- | Validate a let-binder name: non-empty with no whitespace. Binder
-- names never reach the @.s@ text (binders live in fixed frame
-- slots), but an empty or whitespace-carrying name is refused rather
-- than tracked silently.
-- See Note [NCG Emitter].
checkNcgBinder :: String -> Either String String
checkNcgBinder text
  | null text = Left "ncg-emitter: empty binder refused"
  | any isSpace text = Left ("ncg-emitter: whitespace binder refused: " ++ show text)
  | otherwise = Right text

-- | Validate a 64-bit literal: it must fit the signed 64-bit range
-- both ABIs materialize (@movabs@ \/ @movz@+@movk@).
-- See Note [NCG Emitter].
checkNcgConst :: Integer -> Either String Integer
checkNcgConst value
  | value >= negate maxNcgConst && value < maxNcgConst = Right value
  | otherwise =
      Left
        ( "ncg-emitter: integer literal out of signed 64-bit range refused: "
            ++ show value
        )

-- | 'True' when a name occurs in a list.
-- See Note [NCG Emitter].
nameOccurs :: String -> [String] -> Bool
nameOccurs _ [] = False
nameOccurs want (have : rest)
  | want == have = True
  | otherwise = nameOccurs want rest

-- | Refuse a duplicated parameter name: two parameters cannot share
-- one register.
-- See Note [NCG Emitter].
checkNoDupArgs :: [String] -> Either String ()
checkNoDupArgs [] = Right ()
checkNoDupArgs (arg : rest)
  | nameOccurs arg rest =
      Left ("ncg-emitter: duplicated parameter refused: " ++ show arg)
  | otherwise = checkNoDupArgs rest

-- | 'True' when a case tag occurs in a tag list.
-- See Note [NCG Emitter].
tagOccurs :: Integer -> [Integer] -> Bool
tagOccurs _ [] = False
tagOccurs want (have : rest)
  | want == have = True
  | otherwise = tagOccurs want rest

-- | Refuse a duplicated switch tag: the second arm would be dead
-- dispatch and almost certainly a miscompiled pattern match.
-- See Note [NCG Emitter].
checkNoDupTags :: [Integer] -> Either String ()
checkNoDupTags [] = Right ()
checkNoDupTags (tag : rest)
  | tagOccurs tag rest =
      Left ("ncg-emitter: duplicated switch case refused: " ++ show tag)
  | otherwise = checkNoDupTags rest

-- | Validate one switch head before lowering: at least one case, at
-- most 'maxNcgCases', every tag a signed 64-bit literal, no
-- duplicate tags. Body scope is checked during lowering.
-- See Note [NCG Emitter].
checkSwitchCases :: [(Integer, NcgExpr)] -> Either String ()
checkSwitchCases [] =
  Left "ncg-emitter: empty switch refused (refusing to emit a caseless dispatch)"
checkSwitchCases cases
  | length cases > maxNcgCases =
      Left
        ( "ncg-emitter: switch case count "
            ++ show (length cases)
            ++ " exceeds budget "
            ++ show maxNcgCases
            ++ " (refusing rather than emitting an unbounded dispatch)"
        )
  | otherwise = do
      mapM_ (checkNcgConst . fst) cases
      checkNoDupTags (map fst cases)

-- | Count the 'NcgLet' nodes of a body: the frame-slot budget.
-- Total over 'NcgExpr'.
-- See Note [NCG Emitter].
countLets :: NcgExpr -> Int
countLets expr = case expr of
  NcgVal _ -> 0
  NcgArith _ left right -> countLets left + countLets right
  NcgCompare _ left right -> countLets left + countLets right
  NcgCall _ args -> sumCounts args
  NcgCond cond then_ else_ -> countLets cond + countLets then_ + countLets else_
  NcgCondCmp _ left right then_ else_ ->
    countLets left + countLets right + countLets then_ + countLets else_
  NcgSwitch scrut cases fallback ->
    countLets scrut + sumCaseCounts cases + countLets fallback
  NcgLet _ rhs body -> 1 + countLets rhs + countLets body
  where
    sumCounts [] = 0
    sumCounts (arg : rest) = countLets arg + sumCounts rest
    sumCaseCounts [] = 0
    sumCaseCounts ((_tag, body) : rest) = countLets body + sumCaseCounts rest

-- | Nesting depth of a body: the recursion budget checked against
-- 'maxNcgDepth'. Total over 'NcgExpr'.
-- See Note [NCG Emitter].
exprDepth :: NcgExpr -> Int
exprDepth expr = case expr of
  NcgVal _ -> 1
  NcgArith _ left right -> 1 + max (exprDepth left) (exprDepth right)
  NcgCompare _ left right -> 1 + max (exprDepth left) (exprDepth right)
  NcgCall _ args -> 1 + maxCounts args
  NcgCond cond then_ else_ ->
    1 + max (exprDepth cond) (max (exprDepth then_) (exprDepth else_))
  NcgCondCmp _ left right then_ else_ ->
    1 + max (exprDepth left)
          (max (exprDepth right) (max (exprDepth then_) (exprDepth else_)))
  NcgSwitch scrut cases fallback ->
    1 + max (exprDepth scrut) (max (maxCaseDepths cases) (exprDepth fallback))
  NcgLet _ rhs body -> 1 + max (exprDepth rhs) (exprDepth body)
  where
    maxCounts [] = 0
    maxCounts (arg : rest) = max (exprDepth arg) (maxCounts rest)
    maxCaseDepths [] = 0
    maxCaseDepths ((_tag, body) : rest) =
      max (exprDepth body) (maxCaseDepths rest)

-- | Validate one function head and body budget: the symbol, the
-- parameter list (each name, at most 'maxNcgArgs', no duplicates),
-- and the body depth and let budgets. Operand scope (every
-- 'NcgParam' bound) is checked during lowering, where the
-- environment is known.
-- See Note [NCG Emitter].
validateNcgFunction :: NcgFunction -> Either String NcgFunction
validateNcgFunction func = do
  _ <- checkNcgSymbol (ncgFuncName func)
  mapM_ checkNcgBinder (ncgFuncArgs func)
  checkNoDupArgs (ncgFuncArgs func)
  if length (ncgFuncArgs func) > maxNcgArgs
    then
      Left
        ( "ncg-emitter: arity "
            ++ show (length (ncgFuncArgs func))
            ++ " exceeds register-passed budget "
            ++ show maxNcgArgs
            ++ " (refusing rather than passing stack arguments silently)"
        )
    else Right ()
  if exprDepth (ncgFuncBody func) > maxNcgDepth
    then
      Left
        ( "ncg-emitter: body nesting exceeds budget "
            ++ show maxNcgDepth
            ++ " (refusing rather than risking emitter stack exhaustion)"
        )
    else Right ()
  if countLets (ncgFuncBody func) > maxNcgLets
    then
      Left
        ( "ncg-emitter: let budget "
            ++ show maxNcgLets
            ++ " exceeded (refusing rather than emitting an unbounded frame)"
        )
    else Right ()
  Right func

-- | Integer argument registers of the System V AMD64 ABI, in order.
-- See Note [NCG Emitter].
sysvArgRegs :: [String]
sysvArgRegs = ["%rdi", "%rsi", "%rdx", "%rcx", "%r8", "%r9"]

-- | Integer argument registers of AAPCS64, in order.
-- See Note [NCG Emitter].
aapcsArgRegs :: [String]
aapcsArgRegs = ["x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7"]

-- | Argument registers of a target, in order.
-- See Note [NCG Emitter].
targetArgRegs :: NcgAsmTarget -> [String]
targetArgRegs NcgElfX86_64 = sysvArgRegs
targetArgRegs NcgMachoAarch64 = aapcsArgRegs

-- | Lowering context: the target, the parameter registers in order,
-- and the let environment mapping binder names to frame slot
-- indices (slot @i@ lives at @-8*(i+1)@ from the frame pointer).
-- See Note [NCG Emitter].
data NcgCtx = NcgCtx
  { ctxTarget :: NcgAsmTarget
  , ctxArgRegs :: [String]
  , ctxEnv :: [(String, Int)]
  }
  deriving (Eq, Show)

-- | Look up the register of the @n@th parameter (zero-based).
-- 'Nothing' when the arity check failed to run first, which
-- 'validateNcgFunction' prevents.
-- See Note [NCG Emitter].
lookupArgReg :: Int -> [String] -> Maybe String
lookupArgReg _ [] = Nothing
lookupArgReg n (reg : rest)
  | n == 0 = Just reg
  | n < 0 = Nothing
  | otherwise = lookupArgReg (n - 1) rest

-- | Index of a parameter name in the parameter list ('Nothing' when
-- the name is not a parameter).
-- See Note [NCG Emitter].
paramIndex :: String -> [String] -> Int -> Maybe Int
paramIndex _ [] _ = Nothing
paramIndex want (have : rest) n
  | want == have = Just n
  | otherwise = paramIndex want rest (n + 1)

-- | Slot index of a let binder ('Nothing' when unbound).
-- See Note [NCG Emitter].
lookupSlot :: String -> [(String, Int)] -> Maybe Int
lookupSlot _ [] = Nothing
lookupSlot want ((have, slot) : rest)
  | want == have = Just slot
  | otherwise = lookupSlot want rest

-- | Scratch registers: the evaluation temporaries. Calls preserve
-- nothing in them across the call; every sequence below moves live
-- values to the stack before evaluating anything that may call.
-- See Note [NCG Emitter].
scratchA :: NcgAsmTarget -> String
scratchA NcgElfX86_64 = "%r10"
scratchA NcgMachoAarch64 = "x9"

-- | Second scratch register, holding a popped left operand.
-- See Note [NCG Emitter].
scratchB :: NcgAsmTarget -> String
scratchB NcgElfX86_64 = "%r11"
scratchB NcgMachoAarch64 = "x10"

-- | Function-result register of the C ABI.
-- See Note [NCG Emitter].
resultReg :: NcgAsmTarget -> String
resultReg NcgElfX86_64 = "%rax"
resultReg NcgMachoAarch64 = "x0"

-- | Mangled callee spelling: Mach-O symbols carry the leading
-- underscore, ELF symbols do not.
-- See Note [NCG Emitter].
mangledCall :: NcgAsmTarget -> String -> String
mangledCall NcgElfX86_64 name = name
mangledCall NcgMachoAarch64 name = "_" ++ name

-- | Mangled definition spelling, as for 'mangledCall'.
-- See Note [NCG Emitter].
mangledDef :: NcgAsmTarget -> String -> String
mangledDef NcgElfX86_64 name = name
mangledDef NcgMachoAarch64 name = "_" ++ name

-- | Split a masked 64-bit value into four 16-bit chunks, low first.
-- Total on non-negative inputs.
-- See Note [NCG Emitter].
immChunks :: Integer -> [Integer]
immChunks masked = [chunk 0, chunk 1, chunk 2, chunk 3]
  where
    chunk :: Integer -> Integer
    chunk k = (masked `div` (65536 ^ k)) `mod` 65536

-- | Materialize a 64-bit literal into a register: @movabs@ on
-- @x86_64@, a @movz@+@movk@ sequence on @aarch64@. The input was
-- range-checked by 'checkNcgConst'.
-- See Note [NCG Emitter].
genConst :: NcgAsmTarget -> String -> Integer -> [String]
genConst NcgElfX86_64 dest value =
  ["  movabs $" ++ show value ++ ", " ++ dest]
genConst NcgMachoAarch64 dest value =
  case immChunks masked of
    [c0, c1, c2, c3] ->
      ["  movz " ++ dest ++ ", #" ++ show c0]
        ++ movkIf c1 16
        ++ movkIf c2 32
        ++ movkIf c3 48
    _ -> ["  movz " ++ dest ++ ", #0"]
  where
    masked = if value < 0 then value + 18446744073709551616 else value
    movkIf :: Integer -> Integer -> [String]
    movkIf chunk shift
      | chunk == 0 = []
      | otherwise =
          ["  movk " ++ dest ++ ", #" ++ show chunk ++ ", lsl #" ++ show shift]

-- | Lower a leaf operand into a register: parameters move from their
-- argument register (or load from their frame slot), literals
-- materialize. An unbound name fails closed.
-- See Note [NCG Emitter].
genVal :: NcgCtx -> [String] -> String -> NcgValue -> Either String [String]
genVal ctx params dest value = case value of
  NcgConst lit -> do
    checked <- checkNcgConst lit
    Right (genConst (ctxTarget ctx) dest checked)
  NcgParam name -> case paramIndex name params 0 of
    Just n -> case lookupArgReg n (ctxArgRegs ctx) of
      Just reg
        | reg == dest -> Right []
        | otherwise -> Right (moveInstr (ctxTarget ctx) dest reg)
      Nothing ->
        Left
          ( "ncg-emitter: parameter "
              ++ show name
              ++ " has no register (arity validation slipped)"
          )
    Nothing -> case lookupSlot name (ctxEnv ctx) of
      Just slot -> Right (loadSlot (ctxTarget ctx) dest slot)
      Nothing ->
        Left
          ( "ncg-emitter: unbound variable refused: "
              ++ show name
              ++ " (refusing rather than reading a stray register)"
          )

-- | Register-to-register move.
-- See Note [NCG Emitter].
moveInstr :: NcgAsmTarget -> String -> String -> [String]
moveInstr NcgElfX86_64 dest src
  | dest == src = []
  | otherwise = ["  movq " ++ src ++ ", " ++ dest]
moveInstr NcgMachoAarch64 dest src
  | dest == src = []
  | otherwise = ["  mov " ++ dest ++ ", " ++ src]

-- | Load frame slot @i@ into a register.
-- See Note [NCG Emitter].
loadSlot :: NcgAsmTarget -> String -> Int -> [String]
loadSlot NcgElfX86_64 dest slot =
  ["  movq " ++ show (negate (8 * (slot + 1))) ++ "(%rbp), " ++ dest]
loadSlot NcgMachoAarch64 dest slot =
  ["  ldr " ++ dest ++ ", [x29, #" ++ show (negate (8 * (slot + 1))) ++ "]"]

-- | Store a register into frame slot @i@.
-- See Note [NCG Emitter].
storeSlot :: NcgAsmTarget -> String -> Int -> [String]
storeSlot NcgElfX86_64 src slot =
  ["  movq " ++ src ++ ", " ++ show (negate (8 * (slot + 1))) ++ "(%rbp)"]
storeSlot NcgMachoAarch64 src slot =
  ["  str " ++ src ++ ", [x29, #" ++ show (negate (8 * (slot + 1))) ++ "]"]

-- | Arithmetic instruction over the two scratch registers, result in
-- 'scratchA'.
-- See Note [NCG Emitter].
arithInstr :: NcgAsmTarget -> NcgOp -> [String]
arithInstr target op = case target of
  NcgElfX86_64 -> case op of
    NcgAdd -> ["  addq %r11, %r10"]
    NcgSub -> ["  subq %r11, %r10"]
    NcgMul -> ["  imulq %r11, %r10"]
    NcgAnd -> ["  andq %r11, %r10"]
    NcgOr -> ["  orq %r11, %r10"]
    NcgXor -> ["  xorq %r11, %r10"]
    NcgShl -> ["  movq %r11, %rcx", "  shlq %cl, %r10"]
    NcgShr -> ["  movq %r11, %rcx", "  shrq %cl, %r10"]
    NcgSar -> ["  movq %r11, %rcx", "  sarq %cl, %r10"]
  NcgMachoAarch64 -> case op of
    NcgAdd -> ["  add x9, x9, x10"]
    NcgSub -> ["  sub x9, x9, x10"]
    NcgMul -> ["  mul x9, x9, x10"]
    NcgAnd -> ["  and x9, x9, x10"]
    NcgOr -> ["  orr x9, x9, x10"]
    NcgXor -> ["  eor x9, x9, x10"]
    NcgShl -> ["  lsl x9, x9, x10"]
    NcgShr -> ["  lsr x9, x9, x10"]
    NcgSar -> ["  asr x9, x9, x10"]

-- | Flags-setting compare of the scratch pair (@left@ in
-- 'scratchA', @right@ in 'scratchB'): @cmpq %r11, %r10@ computes
-- @left - right@ on @x86_64@ (AT&T operand order), @cmp x9, x10@
-- on @aarch64@. Every conditional mnemonic below reads these flags
-- with exactly that operand order.
-- See Note [NCG Emitter].
cmpFlagsInstr :: NcgAsmTarget -> [String]
cmpFlagsInstr NcgElfX86_64 = ["  cmpq %r11, %r10"]
cmpFlagsInstr NcgMachoAarch64 = ["  cmp x9, x10"]

-- | Condition mnemonic for a comparison: @setcc@ suffix on
-- @x86_64@, condition-code suffix on @aarch64@. Total and explicit
-- per constructor: a signed\/unsigned swap here is a silent
-- miscompilation.
-- See Note [NCG Emitter].
cmpCondCode :: NcgAsmTarget -> NcgCmp -> String
cmpCondCode NcgElfX86_64 cmp = case cmp of
  NcgCEq -> "e"
  NcgCNe -> "ne"
  NcgCLt -> "l"
  NcgCLe -> "le"
  NcgCGt -> "g"
  NcgCGe -> "ge"
  NcgCULT -> "b"
  NcgCULE -> "be"
  NcgCUGT -> "a"
  NcgCUGE -> "ae"
cmpCondCode NcgMachoAarch64 cmp = case cmp of
  NcgCEq -> "eq"
  NcgCNe -> "ne"
  NcgCLt -> "lt"
  NcgCLe -> "le"
  NcgCGt -> "gt"
  NcgCGe -> "ge"
  NcgCULT -> "lo"
  NcgCULE -> "ls"
  NcgCUGT -> "hi"
  NcgCUGE -> "hs"

-- | Materialize the comparison of the scratch pair as 0\/1 in
-- 'scratchA' (left operand preserved until the flags are read).
-- The zeroing move does not touch the flags on either ISA; on
-- @aarch64@ @cset@ yields all-ones\/zero, so an @and #1@ normalizes
-- to exactly 0\/1.
-- See Note [NCG Emitter].
cmpMaterializeInstr :: NcgAsmTarget -> NcgCmp -> [String]
cmpMaterializeInstr target cmp =
  cmpFlagsInstr target ++ case target of
    NcgElfX86_64 ->
      [ "  movq $0, %r10"
      , "  set" ++ cmpCondCode target cmp ++ " %r10b"
      ]
    NcgMachoAarch64 ->
      [ "  cset x9, " ++ cmpCondCode target cmp
      , "  and x9, x9, #1"
      ]

-- | Conditional-jump mnemonic for a comparison, taken when the
-- comparison is true.
-- See Note [NCG Emitter].
jumpCond :: NcgAsmTarget -> NcgCmp -> String
jumpCond NcgElfX86_64 cmp = "j" ++ cmpCondCode NcgElfX86_64 cmp
jumpCond NcgMachoAarch64 cmp = "b." ++ cmpCondCode NcgMachoAarch64 cmp

-- | Static stack parity at an expression point: @%rsp@
-- (or @sp@) modulo 16 relative to function-body entry (0 or 8).
-- Function body entry is 0 on both ABIs here (SysV: entry @%rsp@
-- at 8 mod 16, @pushq %rbp@ brings it to 0, the reserve is a
-- multiple of 16; AAPCS64: prologue @stp@ pair plus the aligned
-- reserve keeps @sp@ at 0). Only x86_64 single-word pushes flip
-- the parity; @aarch64@ spills move 16 bytes at a time.
-- See Note [NCG Emitter].
flipSpParity :: NcgAsmTarget -> Int -> Int
flipSpParity NcgElfX86_64 parity
  | parity == 0 = 8
  | otherwise = 0
flipSpParity NcgMachoAarch64 parity = parity

-- | Pad before a call so the call instruction itself obeys the
-- ABI alignment: SysV requires @%rsp % 16 == 8@ at the @call@
-- (after the return-address push the callee sees 16-byte
-- alignment); AAPCS64 requires @sp % 16 == 0@ at @bl@, which the
-- 16-byte spill pairs already guarantee, so no pad is emitted.
-- 'callPadAfter' undoes the pad. Body-entry parity is 0, so a
-- top-level call on x86_64 is padded by 8 -- without this a callee
-- using aligned SSE spills would fault.
-- See Note [NCG Emitter].
callPadBefore :: NcgAsmTarget -> Int -> [String]
callPadBefore NcgElfX86_64 parity
  | parity == 0 = ["  subq $8, %rsp"]
  | otherwise = []
callPadBefore NcgMachoAarch64 _ = []

-- | Undo 'callPadBefore'.
-- See Note [NCG Emitter].
callPadAfter :: NcgAsmTarget -> Int -> [String]
callPadAfter NcgElfX86_64 parity
  | parity == 0 = ["  addq $8, %rsp"]
  | otherwise = []
callPadAfter NcgMachoAarch64 _ = []

-- | Lower an expression into a register, threading the else\/end
-- label counter. Returns the instruction lines and the next free
-- label. Every sequence is push\/pop balanced and keeps the stack
-- 16-byte aligned at every call: @x86_64@ pads the single pushed
-- word, @aarch64@ spills in 16-byte pairs.
-- See Note [NCG Emitter].
genExpr ::
  NcgCtx -> [String] -> Int -> Int -> String -> NcgExpr -> Int -> Either String ([String], Int)
genExpr ctx params depth parity dest expr next =
  if depth > maxNcgDepth
    then
      Left
        ( "ncg-emitter: body nesting exceeds budget "
            ++ show maxNcgDepth
            ++ " (refusing rather than risking emitter stack exhaustion)"
        )
    else case expr of
      NcgVal value -> do
        lines_ <- genVal ctx params dest value
        Right (lines_, next)
      NcgArith op left right -> do
        let tmpA = scratchA (ctxTarget ctx)
        (leftLines, next1) <- genExpr ctx params (depth + 1) parity tmpA left next
        (rightLines, next2) <- genExpr ctx params (depth + 1) parity tmpA right next1
        Right
          ( leftLines
              ++ pushScratch (ctxTarget ctx)
              ++ rightLines
              ++ unspillLeft (ctxTarget ctx)
              ++ arithInstr (ctxTarget ctx) op
              ++ moveInstr (ctxTarget ctx) dest tmpA,
            next2
          )
      NcgCompare cmp left right -> do
        let tmpA = scratchA (ctxTarget ctx)
        (leftLines, next1) <- genExpr ctx params (depth + 1) parity tmpA left next
        (rightLines, next2) <- genExpr ctx params (depth + 1) parity tmpA right next1
        Right
          ( leftLines
              ++ pushScratch (ctxTarget ctx)
              ++ rightLines
              ++ unspillLeft (ctxTarget ctx)
              ++ cmpMaterializeInstr (ctxTarget ctx) cmp
              ++ moveInstr (ctxTarget ctx) dest tmpA,
            next2
          )
      NcgCall callee args -> do
        _ <- checkNcgSymbol callee
        if length args > maxNcgArgs
          then
            Left
              ( "ncg-emitter: call arity "
                  ++ show (length args)
                  ++ " exceeds register-passed budget "
                  ++ show maxNcgArgs
                  ++ " (refusing rather than passing stack arguments silently)"
              )
          else do
            (argLines, next1) <- genArgPushes ctx params (depth + 1) parity args next
            Right
              ( argLines
                  ++ popArgs (ctxTarget ctx) (length args)
                  ++ callPadBefore (ctxTarget ctx) parity
                  ++ callInstr (ctxTarget ctx) callee
                  ++ callPadAfter (ctxTarget ctx) parity
                  ++ moveInstr (ctxTarget ctx) dest (resultReg (ctxTarget ctx)),
                next1
              )
      NcgCond cond then_ else_ -> do
        let tmpA = scratchA (ctxTarget ctx)
        (condLines, next1) <- genExpr ctx params (depth + 1) parity tmpA cond next
        (thenLines, next2) <- genExpr ctx params (depth + 1) parity dest then_ (next1 + 1)
        (elseLines, next3) <- genExpr ctx params (depth + 1) parity dest else_ next2
        Right
          ( condLines
              ++ testZero (ctxTarget ctx)
              ++ ["  " ++ jumpNonZero (ctxTarget ctx) ++ " .Lncg_else_" ++ show next1]
              ++ thenLines
              ++ ["  " ++ jumpEnd (ctxTarget ctx) ++ " .Lncg_end_" ++ show next1]
              ++ [".Lncg_else_" ++ show next1 ++ ":"]
              ++ elseLines
              ++ [".Lncg_end_" ++ show next1 ++ ":"],
            next3
          )
      NcgCondCmp cmp left right then_ else_ -> do
        let tmpA = scratchA (ctxTarget ctx)
        (leftLines, next1) <- genExpr ctx params (depth + 1) parity tmpA left next
        let labelId = next1
            thenLabel = ".Lncg_then_" ++ show labelId
            elseLabel = ".Lncg_else_" ++ show labelId
            endLabel = ".Lncg_end_" ++ show labelId
        (rightLines, next2) <- genExpr ctx params (depth + 1) parity tmpA right (labelId + 1)
        (thenLines, next3) <- genExpr ctx params (depth + 1) parity dest then_ next2
        (elseLines, next4) <- genExpr ctx params (depth + 1) parity dest else_ next3
        Right
          ( leftLines
              ++ pushScratch (ctxTarget ctx)
              ++ rightLines
              ++ unspillLeft (ctxTarget ctx)
              ++ cmpFlagsInstr (ctxTarget ctx)
              ++ [ "  " ++ jumpCond (ctxTarget ctx) cmp ++ " " ++ thenLabel
                 , "  " ++ jumpEnd (ctxTarget ctx) ++ " " ++ elseLabel
                 , elseLabel ++ ":"
                 ]
              ++ elseLines
              ++ ["  " ++ jumpEnd (ctxTarget ctx) ++ " " ++ endLabel]
              ++ [thenLabel ++ ":"]
              ++ thenLines
              ++ [endLabel ++ ":"],
            next4
          )
      NcgSwitch scrut cases fallback -> do
        _ <- checkSwitchCases cases
        let tmpA = scratchA (ctxTarget ctx)
            tmpB = scratchB (ctxTarget ctx)
        (scrutLines, next1) <- genExpr ctx params (depth + 1) parity tmpA scrut next
        let labelId = next1
            caseLabel :: Int -> String
            caseLabel i = ".Lncg_case_" ++ show labelId ++ "_" ++ show i
            defaultLabel = ".Lncg_def_" ++ show labelId
            endLabel = ".Lncg_end_" ++ show labelId
        (bodyLines, next2) <-
          genCaseBodies ctx params (depth + 1) parity dest labelId 0 cases (labelId + 1)
        (fallbackLines, next3) <- genExpr ctx params (depth + 1) parity dest fallback next2
        let dispatch =
              concatMap
                (\(i, (tag, _body)) ->
                   genConst (ctxTarget ctx) tmpB tag
                     ++ cmpFlagsInstr (ctxTarget ctx)
                     ++ ["  " ++ jumpCond (ctxTarget ctx) NcgCEq ++ " " ++ caseLabel i])
                (zip [0 ..] cases)
        Right
          ( scrutLines
              ++ dispatch
              ++ ["  " ++ jumpEnd (ctxTarget ctx) ++ " " ++ defaultLabel]
              ++ bodyLines
              ++ [defaultLabel ++ ":"]
              ++ fallbackLines
              ++ ["  " ++ jumpEnd (ctxTarget ctx) ++ " " ++ endLabel]
              ++ [endLabel ++ ":"],
            next3
          )
      NcgLet binder rhs body -> do
        _ <- checkNcgBinder binder
        let tmpA = scratchA (ctxTarget ctx)
            slot = length (ctxEnv ctx)
        (rhsLines, next1) <- genExpr ctx params (depth + 1) parity tmpA rhs next
        let ctx1 =
              NcgCtx
                { ctxTarget = ctxTarget ctx
                , ctxArgRegs = ctxArgRegs ctx
                , ctxEnv = ctxEnv ctx ++ [(binder, slot)]
                }
        (bodyLines, next2) <- genExpr ctx1 params (depth + 1) parity dest body next1
        Right (rhsLines ++ storeSlot (ctxTarget ctx) tmpA slot ++ bodyLines, next2)

-- | Lower switch case bodies in order, each under its dispatch
-- label and followed by a jump to the shared end label. The label
-- base is the switch id allocated by the caller; body label-counter
-- seeds thread monotonically so nested branches cannot collide
-- with sibling case labels.
-- See Note [NCG Emitter].
genCaseBodies ::
  NcgCtx -> [String] -> Int -> Int -> String -> Int -> Int ->
  [(Integer, NcgExpr)] -> Int ->
  Either String ([String], Int)
genCaseBodies _ _ _ _ _ _ _ [] next = Right ([], next)
genCaseBodies ctx params depth parity dest base index ((_tag, body) : rest) next = do
  (bodyLines, next1) <- genExpr ctx params depth parity dest body next
  (restLines, next2) <-
    genCaseBodies ctx params depth parity dest base (index + 1) rest next1
  let caseLabel = ".Lncg_case_" ++ show base ++ "_" ++ show index
      endLabel = ".Lncg_end_" ++ show base
  Right
    ( [caseLabel ++ ":"]
        ++ bodyLines
        ++ ["  " ++ jumpEnd (ctxTarget ctx) ++ " " ++ endLabel]
        ++ restLines,
      next2
    )

-- | Evaluate call arguments left to right, pushing each onto the
-- stack, so later evaluations cannot clobber earlier argument
-- values. The parity flips per x86_64 single-word push, so a call
-- nested in a later argument still pads correctly; popping every
-- argument restores the call-entry parity at the call itself.
-- See Note [NCG Emitter].
genArgPushes ::
  NcgCtx -> [String] -> Int -> Int -> [NcgExpr] -> Int -> Either String ([String], Int)
genArgPushes _ _ _ _ [] next = Right ([], next)
genArgPushes ctx params depth parity (arg : rest) next = do
  let tmpA = scratchA (ctxTarget ctx)
  (headLines, next1) <- genExpr ctx params depth parity tmpA arg next
  (tailLines, next2) <-
    genArgPushes ctx params depth (flipSpParity (ctxTarget ctx) parity) rest next1
  Right (headLines ++ pushOne (ctxTarget ctx) tmpA ++ tailLines, next2)

-- | Spill one scratch register for a binary operand or call
-- argument, keeping 16-byte call alignment on @x86_64@.
-- See Note [NCG Emitter].
pushOne :: NcgAsmTarget -> String -> [String]
pushOne NcgElfX86_64 reg = ["  pushq " ++ reg]
pushOne NcgMachoAarch64 reg = ["  str " ++ reg ++ ", [sp, #-16]!"]

-- | Spill 'scratchA' across a nested evaluation.
-- See Note [NCG Emitter].
pushScratch :: NcgAsmTarget -> [String]
pushScratch NcgElfX86_64 = ["  pushq %r10", "  subq $8, %rsp"]
pushScratch target = pushOne target (scratchA target)

-- | Move the evaluated right operand aside into 'scratchB' and
-- restore the spilled left operand into 'scratchA', so the
-- arithmetic instruction always computes @left op right@. Getting
-- this order wrong silently swaps non-commutative operands.
-- See Note [NCG Emitter].
unspillLeft :: NcgAsmTarget -> [String]
unspillLeft NcgElfX86_64 =
  ["  movq %r10, %r11", "  addq $8, %rsp", "  popq %r10"]
unspillLeft NcgMachoAarch64 = ["  mov x10, x9", "  ldr x9, [sp], #16"]

-- | Pop pushed call arguments into argument registers, last pushed
-- first. On @x86_64@ an odd push count misaligns the stack, so the
-- call sequence pads it back before the call.
-- See Note [NCG Emitter].
popArgs :: NcgAsmTarget -> Int -> [String]
popArgs target count = pops
  where
    regs = take count (targetArgRegs target)
    pops = case target of
      NcgElfX86_64 -> map ("  popq " ++) (reverse regs)
      NcgMachoAarch64 -> map (\reg -> "  ldr " ++ reg ++ ", [sp], #16") (reverse regs)

-- | Call instruction for a validated callee.
-- See Note [NCG Emitter].
callInstr :: NcgAsmTarget -> String -> [String]
callInstr target callee = ["  " ++ op ++ " " ++ mangledCall target callee]
  where
    op = case target of
      NcgElfX86_64 -> "call"
      NcgMachoAarch64 -> "bl"

-- | Test 'scratchA' against zero for 'NcgCond'.
-- See Note [NCG Emitter].
testZero :: NcgAsmTarget -> [String]
testZero NcgElfX86_64 = ["  testq %r10, %r10"]
testZero NcgMachoAarch64 = ["  cmp x9, #0"]

-- | Conditional jump to the else label, taken when the tested value
-- is nonzero (the then-branch runs inline on zero).
-- See Note [NCG Emitter].
jumpNonZero :: NcgAsmTarget -> String
jumpNonZero NcgElfX86_64 = "jnz"
jumpNonZero NcgMachoAarch64 = "b.ne"

-- | Unconditional jump to the end label.
-- See Note [NCG Emitter].
jumpEnd :: NcgAsmTarget -> String
jumpEnd NcgElfX86_64 = "jmp"
jumpEnd NcgMachoAarch64 = "b"

-- | Round a frame size up to 16-byte alignment.
-- See Note [NCG Emitter].
alignFrame :: Int -> Int
alignFrame bytes = ((bytes + 15) `div` 16) * 16

-- | C-ABI prologue: define the symbol, build the frame pointer, and
-- reserve the let-slot area (16-byte aligned).
-- See Note [NCG Emitter].
genPrologue :: NcgAsmTarget -> String -> Int -> [String]
genPrologue NcgElfX86_64 name slots =
  [ "  .text"
  , "  .globl " ++ name
  , "  .type " ++ name ++ ", @function"
  , name ++ ":"
  , "  pushq %rbp"
  , "  movq %rsp, %rbp"
  ]
    ++ reserve NcgElfX86_64 slots
genPrologue NcgMachoAarch64 name slots =
  [ "  .text"
  , "  .globl " ++ mangledDef NcgMachoAarch64 name
  , "  .p2align 2"
  , mangledDef NcgMachoAarch64 name ++ ":"
  , "  stp x29, x30, [sp, #-16]!"
  , "  mov x29, sp"
  ]
    ++ reserve NcgMachoAarch64 slots

-- | Reserve the let-slot area of a frame.
-- See Note [NCG Emitter].
reserve :: NcgAsmTarget -> Int -> [String]
reserve target slots
  | aligned == 0 = []
  | otherwise = case target of
      NcgElfX86_64 -> ["  subq $" ++ show aligned ++ ", %rsp"]
      NcgMachoAarch64 -> ["  sub sp, sp, #" ++ show aligned]
  where
    aligned = ncgFrameBytes slots

-- | C-ABI epilogue: the result is already in the result register.
-- See Note [NCG Emitter].
genEpilogue :: NcgAsmTarget -> String -> [String]
genEpilogue NcgElfX86_64 name =
  ["  popq %rbp", "  ret", "  .size " ++ name ++ ", .-" ++ name]
genEpilogue NcgMachoAarch64 _ =
  ["  mov sp, x29", "  ldp x29, x30, [sp], #16", "  ret"]

-- | Lower one validated function to @.s@ lines, threading the
-- translation-unit label counter: local labels must be unique
-- across the whole @.s@, not just within one function, or the
-- assembler rejects the duplicate definitions.
-- See Note [NCG Emitter].
genFunction :: Int -> NcgFunction -> NcgAsmTarget -> Either String ([String], Int)
genFunction seed func target = do
  valid <- validateNcgFunction func
  let params = ncgFuncArgs valid
      regs = take (length params) (targetArgRegs target)
      ctx =
        NcgCtx
          { ctxTarget = target
          , ctxArgRegs = regs
          , ctxEnv = []
          }
      slots = countLets (ncgFuncBody valid)
  (bodyLines, next) <-
    genExpr ctx params 0 0 (resultReg target) (ncgFuncBody valid) seed
  Right
    ( genPrologue target (ncgFuncName valid) slots
        ++ bodyLines
        ++ genEpilogue target (ncgFuncName valid),
      next
    )

-- | Lower every function of a unit in order, threading the label
-- counter from 'genFunction' so branch labels never repeat.
-- See Note [NCG Emitter].
genFunctions :: Int -> [NcgFunction] -> NcgAsmTarget -> Either String [String]
genFunctions _ [] _ = Right []
genFunctions seed (func : rest) target = do
  (lines_, next) <- genFunction seed func target
  restLines <- genFunctions next rest target
  Right (lines_ ++ restLines)

-- | Lower validated functions to one deterministic @.s@ translation
-- unit: fixed header, functions in order, so the bytes depend only on
-- the accepted functions and never on lane completion order. An
-- empty unit, an unknown target spelling, and any invalid function
-- fail closed before any byte is described.
-- See Note [NCG Emitter].
emitNcgAssembly :: String -> [NcgFunction] -> Either String String
emitNcgAssembly _ [] =
  Left "ncg-emitter: empty translation unit refused (refusing to emit an empty .s)"
emitNcgAssembly triple funcs = do
  target <- parseNcgAsmTarget triple
  lowered <- genFunctions 0 funcs target
  Right
    ( unlines
        ( [ "# ncg-emitter triple=" ++ ncgAsmTriple target
          , "# ncg-emitter flavor=" ++ ncgAsmFlavor target
          ]
            ++ lowered
        )
    )

-- | 'False': the emitter lowers in-process with no build-description
-- evaluation at dispatch time.
-- See Note [NCG Emitter].
ncgEmitterUsesHadrian :: Bool
ncgEmitterUsesHadrian = False

-- Note [NCG Emitter]
-- ~~~~~~~~~~~~~~~~~~~
-- One module owns the five facts the single binary needs beyond
-- backend selection for the real @NCG@ slice: the closed assembly
-- target set ('NcgAsmTarget' with its triple spellings and
-- object\/ABI flavors), the canonical @MSTG 3.0@ function subset
-- ('NcgFunction' with pure arithmetic 'NcgArith', direct calls
-- 'NcgCall', zero-tested conditionals 'NcgCond', and 'NcgLet' frame
-- slots over parameter\/literal leaves), the validated lowering
-- ('emitNcgAssembly' with C-ABI prologues: System V AMD64 frames on
-- ELF, @x29@\/@x30@ frames on AAPCS64 Mach-O), and the in-process
-- witness ('ncgEmitterUsesHadrian'). MSTG mapping: @MOp@ integer
-- primops map to 'NcgArith', @MDirectCall@\/@MApp@ to 'NcgCall',
-- @MCase@ scrutinizing for zero to 'NcgCond', and @MLet@ chains to
-- nested 'NcgLet'; every other @MSTG 3.0@ node has no constructor
-- here, so it cannot be silently miscompiled -- extending coverage
-- means extending this type. Every entry point is total and
-- fail-closed: unknown triples, bad symbols, over-arity heads and
-- calls, duplicated parameters, unbound variables, out-of-range
-- literals, empty units, and over-deep or over-let bodies are 'Left',
-- never a silent default or a miscompiled emission. The w261
-- extension adds 64-bit bitwise/shift operators ('NcgAnd' to
-- 'NcgSar', shift counts masked modulo 64 by both ISAs), signed and
-- unsigned comparisons materialized as 0/1 ('NcgCompare') or
-- branched on directly ('NcgCondCmp'), linear equality dispatch
-- ('NcgSwitch', duplicate/empty/over-budget/out-of-range cases
-- refused), and exact 16-byte frame alignment: 'ncgFrameBytes' is
-- the reserve word size, and x86_64 call sites pad by 8 whenever
-- the static spill parity would otherwise call at @%rsp % 16 == 0@.
-- Evaluation spills
-- keep the stack 16-byte aligned at every call on both ABIs, and
-- label counters make output deterministic. See Note [NCG Emitter].
