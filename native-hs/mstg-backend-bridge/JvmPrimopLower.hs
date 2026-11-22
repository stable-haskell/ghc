-- SPDX-License-Identifier: Apache-2.0
-- | Primitive-operation lane classification for the JVM backend bridge.
--
-- Lane selection is by result representation spelling: @int@,
-- @word@\/@word64@, @double@\/@float@, and @char@ share mnemonic names
-- across lanes (GHC reuses @+#@ for @Int#@, @Word#@, @Double#@ and
-- @Float#@), so the caller resolves the lane first and dispatches on
-- the name within it. Unsigned @Word#@ division and comparison lower
-- to @java\/lang\/Long.divideUnsigned@\/@remainderUnsigned@\/
-- @compareUnsigned@; state-token spellings erase to a null reference.
module JvmPrimopLower
  ( PrimLane (..)
  , laneOfRep
  , isWordOp
  , isDoubleOp
  , isCharOp
  , isTagOp
  , isSeqOp
  , isExceptionOp
  , isStateRep
  , isStdoutOp
  , isUnsignedWordOp
  , isShiftWordOp
  ) where

-- | Scalar lane selected by result representation spelling.
data PrimLane
  = IntLane
  | WordLane
  | DoubleLane
  | CharLane
  | OtherLane
  deriving (Eq, Show)

-- | Lane for one result representation spelling.
laneOfRep :: String -> PrimLane
laneOfRep rep
  | rep == "int" = IntLane
  | rep == "word" || rep == "word64" = WordLane
  | rep == "double" || rep == "float" = DoubleLane
  | rep == "char" = CharLane
  | otherwise = OtherLane

-- | @Word#@ primops (unsigned semantics).
isWordOp :: String -> Bool
isWordOp name = name `elem` (wordArith ++ wordCmp ++ wordConv)
  where
    wordArith =
      [ "plusWord#", "subWord#", "mulWord#", "quotWord#", "remWord#"
      , "and#", "or#", "xor#", "not#"
      , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
      ]
    wordCmp =
      ["eqWord#", "neWord#", "gtWord#", "geWord#", "ltWord#", "leWord#"]
    wordConv = ["int2Word#", "word2Int#"]

-- | @Double#@\/@Float#@ primops.
isDoubleOp :: String -> Bool
isDoubleOp name =
  name `elem`
    [ "+#", "-#", "*#", "/#", "==#", "/=#", "<#", "<=#", ">#", ">=#"
    , "int2Double#", "double2Int#"
    ]

-- | @Char#@ primops, represented as JVM integers.
isCharOp :: String -> Bool
isCharOp name =
  name `elem`
    [ "chr#", "ord#", "eqChar#", "neChar#"
    , "gtChar#", "geChar#", "ltChar#", "leChar#"
    ]

-- | Tag conversion primops.
isTagOp :: String -> Bool
isTagOp name = name == "tagToEnum#" || name == "dataToTag#"

-- | The strict sequencing primop.
isSeqOp :: String -> Bool
isSeqOp name = name == "seq#"

-- | Exception primops lowered to JVM exception tables.
isExceptionOp :: String -> Bool
isExceptionOp name =
  name == "catch#" || name == "raise#" || name == "raiseIO#"

-- | Representation spellings erased to a null @State# RealWorld@ token.
isStateRep :: String -> Bool
isStateRep rep =
  rep == "State#" || rep == "RealWorld" || rep == "state" || rep == "realworld"

-- | Standard-output primops printed through @System.out@.
isStdoutOp :: String -> Bool
isStdoutOp name = name == "putStr#" || name == "printString#"

-- | @Word#@ primops requiring unsigned @Long@ JDK helpers.
isUnsignedWordOp :: String -> Bool
isUnsignedWordOp name =
  name `elem`
    ["quotWord#", "remWord#", "gtWord#", "geWord#", "ltWord#", "leWord#"]

-- | @Word#@ shifts: the amount lane stays a machine integer.
isShiftWordOp :: String -> Bool
isShiftWordOp name =
  name == "uncheckedShiftL#"
    || name == "uncheckedShiftRL#"
    || name == "uncheckedShiftRA#"
