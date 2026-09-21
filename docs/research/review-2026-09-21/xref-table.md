Legend: "admitted" is always `yes` because `Admission` delegates to `Primops.supported`
(Admission.java:377-379), so admitted == implemented by construction.
"exec" = verified by running the emitted bytecode against an independent model
(see section (f)). "corpus" = named .hs programs under oracle/{0002,0005,0006,0022} that
mention the primop at source level (a lower bound: GHC may synthesise more).

| primop | impl a/r | GHC a/r | agree | exec | corpus tests |
|---|---|---|---|---|---|
| **Int#** — 26 implemented | | | | | |
| `*#` | 2/1 | 2/1 | yes | pass | 145: L01Seq01 L01Share01 L01Share02 … |
| `+#` | 2/1 | 2/1 | yes | pass | 177: C1Prim L01Bottom01 L01Seq01 … |
| `-#` | 2/1 | 2/1 | yes | pass | 29: N02RecursiveApply N08LocalOverflow N09DropIdentity … |
| `/=#` | 2/1 | 2/1 | yes | pass | 1: P01Compare |
| `<#` | 2/1 | 2/1 | yes | pass | 5: P01Compare P04Nested P05MultiField … |
| `<=#` | 2/1 | 2/1 | yes | pass | 1: P01Compare |
| `==#` | 2/1 | 2/1 | yes | pass | 6: P01Compare P05StrictPair P09JoinLoop … |
| `>#` | 2/1 | 2/1 | yes | pass | 9: N05Raise N06SumPointer P01Compare … |
| `>=#` | 2/1 | 2/1 | yes | pass | 1: P01Compare |
| `andI#` | 2/1 | 2/1 | yes | pass | 6: P01IntBits P05Nullary P08SelfTail … |
| `chr#` | 1/1 | 1/1 | yes | pass | 7: P01Char P01CharUnsigned P04CharCase … |
| `int2Double#` | 1/1 | 1/1 | yes | pass | 8: C1Prim N03Sin N07Power … |
| `int2Float#` | 1/1 | 1/1 | yes | pass | 3: P02FloatArith P02FloatSweep P04FloatLitCase |
| `int2Word#` | 1/1 | 1/1 | yes | pass | 25: N10StaleDocument P01QuotRem P01Shifts … |
| `negateInt#` | 1/1 | 1/1 | yes | pass | 11: N03CCall N03LabelCall N06SumPointer … |
| `notI#` | 1/1 | 1/1 | yes | pass | 2: P01IntBits P10MutualLocal |
| `orI#` | 2/1 | 2/1 | yes | pass | 1: P01IntBits |
| `quotInt#` | 2/1 | 2/1 | yes | pass | 5: P01QuotRem P11Chained P11QuotRem … |
| `quotRemInt#` | 2/2 | 2/2 | yes | pass | **none** |
| `remInt#` | 2/1 | 2/1 | yes | pass | 23: N01LazyArgs N06AddrPlus N06AddrString … |
| `uncheckedIShiftL#` | 2/1 | 2/1 | yes | pass | 2: P01Shifts S02Arith |
| `uncheckedIShiftRA#` | 2/1 | 2/1 | yes | pass | 1: P01Shifts |
| `uncheckedIShiftRL#` | 2/1 | 2/1 | yes | pass | 1: P01Shifts |
| `word2Double#` | 1/1 | 1/1 | yes | pass | 1: P02FloatSweep |
| `word2Float#` | 1/1 | 1/1 | yes | pass | 1: P02FloatSweep |
| `xorI#` | 2/1 | 2/1 | yes | pass | 8: N08JoinOverflow N09OtherAbi P01IntBits … |
| **Double#** — 16 implemented | | | | | |
| `*##` | 2/1 | 2/1 | yes | pass | 5: N03Sin N07Power N07Sin … |
| `+##` | 2/1 | 2/1 | yes | pass | 2: C1Prim P02DoubleArith |
| `-##` | 2/1 | 2/1 | yes | pass | **none** |
| `/##` | 2/1 | 2/1 | yes | pass | 1: P02SqrtDivide |
| `/=##` | 2/1 | 2/1 | yes | pass | 1: P02DoubleCompare |
| `<##` | 2/1 | 2/1 | yes | pass | 1: P02DoubleCompare |
| `<=##` | 2/1 | 2/1 | yes | pass | 1: P02DoubleCompare |
| `==##` | 2/1 | 2/1 | yes | pass | 2: P02DoubleCompare P02NegateFabs |
| `>##` | 2/1 | 2/1 | yes | pass | 1: P02DoubleCompare |
| `>=##` | 2/1 | 2/1 | yes | pass | 1: P02DoubleCompare |
| `castDoubleToWord64#` | 1/1 | 1/1 | yes | pass | 4: P02DoubleArith P02FloatSweep P02NegateFabs … |
| `castWord64ToDouble#` | 1/1 | 1/1 | yes | pass | 1: P04DoubleLitCase |
| `double2Int#` | 1/1 | 1/1 | yes | pass | 3: N03Sin N07Power N07Sin |
| `fabsDouble#` | 1/1 | 1/1 | yes | pass | 1: P02NegateFabs |
| `negateDouble#` | 1/1 | 1/1 | yes | pass | 2: P02NegateFabs P04DoubleLitCase |
| `sqrtDouble#` | 1/1 | 1/1 | yes | pass | 1: P02SqrtDivide |
| **Word#** — 19 implemented | | | | | |
| `and#` | 2/1 | 2/1 | yes | pass | 3: P01WordBits P08WordTail P09JoinWord |
| `eqWord#` | 2/1 | 2/1 | yes | pass | **none** |
| `geWord#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtWord#` | 2/1 | 2/1 | yes | pass | **none** |
| `leWord#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltWord#` | 2/1 | 2/1 | yes | pass | **none** |
| `minusWord#` | 2/1 | 2/1 | yes | pass | 4: P01WordArith P08WordTail P09JoinWord … |
| `neWord#` | 2/1 | 2/1 | yes | pass | **none** |
| `not#` | 1/1 | 1/1 | yes | pass | 2: P01WordBits P03UnsignedSweep |
| `or#` | 2/1 | 2/1 | yes | pass | 2: P01WordBits P12CrossWordLib |
| `plusWord#` | 2/1 | 2/1 | yes | pass | 7: N10StaleDocumentLib P01QuotRem P01WordArith … |
| `quotRemWord#` | 2/2 | 2/2 | yes | pass | **none** |
| `quotWord#` | 2/1 | 2/1 | yes | pass | 1: P01QuotRem |
| `remWord#` | 2/1 | 2/1 | yes | pass | 1: P01QuotRem |
| `timesWord#` | 2/1 | 2/1 | yes | pass | 6: N10StaleDocumentLib P01WordArith P07WordCall … |
| `uncheckedShiftL#` | 2/1 | 2/1 | yes | pass | 2: P01Shifts P12CrossWordLib |
| `uncheckedShiftRL#` | 2/1 | 2/1 | yes | pass | 3: P01Shifts P12CrossWordLib S02Arith |
| `word2Int#` | 1/1 | 1/1 | yes | pass | 27: N10StaleDocument P01QuotRem P01Shifts … |
| `xor#` | 2/1 | 2/1 | yes | pass | 7: P01WordBits P04DoubleLitCase P04FloatLitCase … |
| **Word64#** — 20 implemented | | | | | |
| `and64#` | 2/1 | 2/1 | yes | pass | **none** |
| `eqWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `geWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtWord64#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `leWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltWord64#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `neWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `not64#` | 1/1 | 1/1 | yes | pass | **none** |
| `or64#` | 2/1 | 2/1 | yes | pass | **none** |
| `plusWord64#` | 2/1 | 2/1 | yes | pass | 1: P03Wide64 |
| `quotWord64#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `remWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `subWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `timesWord64#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftL64#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftRL64#` | 2/1 | 2/1 | yes | pass | **none** |
| `word64ToInt64#` | 1/1 | 1/1 | yes | pass | **none** |
| `word64ToWord#` | 1/1 | 1/1 | yes | pass | 6: P02DoubleArith P02FloatSweep P02NegateFabs … |
| `wordToWord64#` | 1/1 | 1/1 | yes | pass | 3: P03UnsignedSweep P03Wide64 P04DoubleLitCase |
| `xor64#` | 2/1 | 2/1 | yes | pass | **none** |
| **Word16#** — 20 implemented | | | | | |
| `andWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `eqWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `geWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `leWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `neWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `notWord16#` | 1/1 | 1/1 | yes | pass | **none** |
| `orWord16#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `plusWord16#` | 2/1 | 2/1 | yes | pass | 1: P03Word16 |
| `quotWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `remWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `subWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `timesWord16#` | 2/1 | 2/1 | yes | pass | 1: P03Word16 |
| `uncheckedShiftLWord16#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `uncheckedShiftRLWord16#` | 2/1 | 2/1 | yes | pass | **none** |
| `word16ToInt16#` | 1/1 | 1/1 | yes | pass | **none** |
| `word16ToWord#` | 1/1 | 1/1 | yes | pass | 2: P03UnsignedSweep P03Word16 |
| `wordToWord16#` | 1/1 | 1/1 | yes | pass | 2: P03UnsignedSweep P03Word16 |
| `xorWord16#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| **Word32#** — 20 implemented | | | | | |
| `andWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `eqWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `geWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `leWord32#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `ltWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `neWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `notWord32#` | 1/1 | 1/1 | yes | pass | **none** |
| `orWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `plusWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `quotWord32#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `remWord32#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `subWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `timesWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftLWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftRLWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| `word32ToInt32#` | 1/1 | 1/1 | yes | pass | 1: P03UnsignedSweep |
| `word32ToWord#` | 1/1 | 1/1 | yes | pass | 3: P02FloatArith P02FloatSweep P03UnsignedSweep |
| `wordToWord32#` | 1/1 | 1/1 | yes | pass | 2: P03UnsignedSweep P04FloatLitCase |
| `xorWord32#` | 2/1 | 2/1 | yes | pass | **none** |
| **Word8#** — 20 implemented | | | | | |
| `andWord8#` | 2/1 | 2/1 | yes | pass | 1: P03Word8Bits |
| `eqWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `geWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `leWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `neWord8#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `notWord8#` | 1/1 | 1/1 | yes | pass | 2: P03UnsignedSweep P03Word8Bits |
| `orWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `plusWord8#` | 2/1 | 2/1 | yes | pass | 1: P03Word8Bits |
| `quotWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `remWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `subWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `timesWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftLWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftRLWord8#` | 2/1 | 2/1 | yes | pass | 1: P03UnsignedSweep |
| `word8ToInt8#` | 1/1 | 1/1 | yes | pass | **none** |
| `word8ToWord#` | 1/1 | 1/1 | yes | pass | 3: P03SignedSweep P03UnsignedSweep P03Word8Bits |
| `wordToWord8#` | 1/1 | 1/1 | yes | pass | 2: P03UnsignedSweep P03Word8Bits |
| `xorWord8#` | 2/1 | 2/1 | yes | pass | **none** |
| **Float#** — 14 implemented | | | | | |
| `castFloatToWord32#` | 1/1 | 1/1 | yes | pass | 2: P02FloatArith P02FloatSweep |
| `castWord32ToFloat#` | 1/1 | 1/1 | yes | pass | 1: P04FloatLitCase |
| `divideFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatSweep |
| `eqFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatSweep |
| `fabsFloat#` | 1/1 | 1/1 | yes | pass | 1: P02FloatSweep |
| `geFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatSweep |
| `gtFloat#` | 2/1 | 2/1 | yes | pass | **none** |
| `leFloat#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatSweep |
| `minusFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatArith |
| `neFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatSweep |
| `negateFloat#` | 1/1 | 1/1 | yes | pass | 2: P02FloatSweep P04FloatLitCase |
| `plusFloat#` | 2/1 | 2/1 | yes | pass | 1: P02FloatSweep |
| `timesFloat#` | 2/1 | 2/1 | yes | pass | 3: P02FloatArith P02FloatSweep P04FloatLitCase |
| **Char#** — 7 implemented | | | | | |
| `eqChar#` | 2/1 | 2/1 | yes | pass | 1: P01Char |
| `geChar#` | 2/1 | 2/1 | yes | pass | 1: P01CharUnsigned |
| `gtChar#` | 2/1 | 2/1 | yes | pass | 1: P01CharUnsigned |
| `leChar#` | 2/1 | 2/1 | yes | pass | 1: P01CharUnsigned |
| `ltChar#` | 2/1 | 2/1 | yes | pass | 2: P01Char P01CharUnsigned |
| `neChar#` | 2/1 | 2/1 | yes | pass | 1: P01CharUnsigned |
| `ord#` | 1/1 | 1/1 | yes | pass | 7: N06AddrString P01Char P01CharUnsigned … |
| **Int16#** — 18 implemented | | | | | |
| `eqInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `geInt16#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `gtInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `int16ToInt#` | 1/1 | 1/1 | yes | pass | 1: P03SignedSweep |
| `int16ToWord16#` | 1/1 | 1/1 | yes | pass | **none** |
| `intToInt16#` | 1/1 | 1/1 | yes | pass | 1: P03SignedSweep |
| `leInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `neInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `negateInt16#` | 1/1 | 1/1 | yes | pass | 1: P03SignedSweep |
| `plusInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `quotInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `remInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `subInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `timesInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftLInt16#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `uncheckedShiftRAInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftRLInt16#` | 2/1 | 2/1 | yes | pass | **none** |
| **Int32#** — 18 implemented | | | | | |
| `eqInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `geInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `int32ToInt#` | 1/1 | 1/1 | yes | pass | 3: P03Int32Shift P03SignedSweep P03UnsignedSweep |
| `int32ToWord32#` | 1/1 | 1/1 | yes | pass | **none** |
| `intToInt32#` | 1/1 | 1/1 | yes | pass | 2: P03Int32Shift P03SignedSweep |
| `leInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `neInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `negateInt32#` | 1/1 | 1/1 | yes | pass | **none** |
| `plusInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `quotInt32#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `remInt32#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `subInt32#` | 2/1 | 2/1 | yes | pass | 1: P03Int32Shift |
| `timesInt32#` | 2/1 | 2/1 | yes | pass | 1: P03Int32Shift |
| `uncheckedShiftLInt32#` | 2/1 | 2/1 | yes | pass | 1: P03Int32Shift |
| `uncheckedShiftRAInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftRLInt32#` | 2/1 | 2/1 | yes | pass | **none** |
| **Int64#** — 18 implemented | | | | | |
| `eqInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `geInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtInt64#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `int64ToInt#` | 1/1 | 1/1 | yes | pass | 2: P03SignedSweep P03Wide64 |
| `int64ToWord64#` | 1/1 | 1/1 | yes | pass | **none** |
| `intToInt64#` | 1/1 | 1/1 | yes | pass | 2: P03SignedSweep P03Wide64 |
| `leInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `neInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `negateInt64#` | 1/1 | 1/1 | yes | pass | **none** |
| `plusInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `quotInt64#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `remInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `subInt64#` | 2/1 | 2/1 | yes | pass | **none** |
| `timesInt64#` | 2/1 | 2/1 | yes | pass | 1: P03Wide64 |
| `uncheckedIShiftL64#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedIShiftRA64#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedIShiftRL64#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| **Int8#** — 18 implemented | | | | | |
| `eqInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `geInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `gtInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `int8ToInt#` | 1/1 | 1/1 | yes | pass | 2: P03Int8Wrap P03SignedSweep |
| `int8ToWord8#` | 1/1 | 1/1 | yes | pass | 1: P03SignedSweep |
| `intToInt8#` | 1/1 | 1/1 | yes | pass | 2: P03Int8Wrap P03SignedSweep |
| `leInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `ltInt8#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `neInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `negateInt8#` | 1/1 | 1/1 | yes | pass | **none** |
| `plusInt8#` | 2/1 | 2/1 | yes | pass | 1: P03Int8Wrap |
| `quotInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `remInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `subInt8#` | 2/1 | 2/1 | yes | pass | 1: P03Int8Wrap |
| `timesInt8#` | 2/1 | 2/1 | yes | pass | 1: P03Int8Wrap |
| `uncheckedShiftLInt8#` | 2/1 | 2/1 | yes | pass | **none** |
| `uncheckedShiftRAInt8#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| `uncheckedShiftRLInt8#` | 2/1 | 2/1 | yes | pass | 1: P03SignedSweep |
| **Narrowings** — 6 implemented | | | | | |
| `narrow16Int#` | 1/1 | 1/1 | yes | pass | **none** |
| `narrow16Word#` | 1/1 | 1/1 | yes | pass | **none** |
| `narrow32Int#` | 1/1 | 1/1 | yes | pass | **none** |
| `narrow32Word#` | 1/1 | 1/1 | yes | pass | **none** |
| `narrow8Int#` | 1/1 | 1/1 | yes | pass | **none** |
| `narrow8Word#` | 1/1 | 1/1 | yes | pass | **none** |
