<!-- SPDX-License-Identifier: Apache-2.0 -->
# Hello refusal census — ghc-internal closure

**Master at scan:** `5f28bef1` (R-7 pair integrated; R-6 not integrated).
**Link map:** native `main = putStrLn "Hello JVM!"`, `-O1 -threaded`
(`/private/tmp/claude-501/hello-review/native/map.txt`).
**Source:** pinned GHC `libraries/ghc-internal/src` (`vxm9dwf6…-source`).
**Primop universe:** `table.tsv` names present as source tokens, minus Spec `implemented-names.txt` (382).

## Closure (FACT)

| Class | Count |
|---|---|
| `libHSghc-internal` members linked | **154** |
| Haskell modules | **143** |
| C / non-Haskell members | **11** |
| Modules with source | **143** |
| Modules with no source file | **0** |

C / non-Haskell members (no JSTG):

- `PrelIOUtils.o`
- `iconv.o`
- `inputReady.o`
- `md5.o`
- `primFloat.o`
- `strerror.o`
- `Stack_c.o`
- `RtsIface.o`
- `StackCloningDecoding.o`
- `Stack.o`
- `HeapPrim.o`

## Method

**FACT.** Module names are z-decoded from `_ghczminternal_<module>_` symbols in the link map (`zi`→`.`, `zz`→`z`). Each `.hs`/`.hsc` was read with line comments removed. A token counts only when it is a `table.tsv` primop name absent from the 382-row Spec. `foreign import` is counted by convention (`ccall` / `capi` / `prim`).

**INFERENCE.** GHC emits `$trModule` as an Addr# string literal in every module. The compiler refuses that shape on Main (review C5). That all 143 modules hit the same refusal is not re-run here; H0 measures it.

**Not measured.** Per-binding JSTG admission (frontend has not emitted this closure; review C3). Block comments and CPP are not stripped.

Operator decision 2026-09-27: **STRICT** linking. All 154 members must compile. No fault-on-entry stubs.

## Counts (FACT)

- Modules that name an unimplemented TABLE primop: **41** / 143
- Distinct unimplemented TABLE primops named: **164**
- Modules with `foreign import`: **31** / 143 (capi in **2**, prim in **5**)
- Foreign occurrences: `{'ccall': 160, 'prim': 20, 'javascript': 80, 'capi': 37}`
- Modules with a source string literal: **110** / 143

### Unimplemented TABLE primops

| Primop | Modules |
|---|---|
| `clz#` | 5 |
| `plusAddr#` | 5 |
| `popCnt#` | 4 |
| `timesWord2#` | 4 |
| `subWordC#` | 4 |
| `ctz#` | 3 |
| `mkWeakNoFinalizer#` | 3 |
| `writeWord8OffAddr#` | 3 |
| `double2Float#` | 3 |
| `mkWeak#` | 3 |
| `plusWord2#` | 3 |
| `addWordC#` | 3 |
| `keepAlive#` | 2 |
| `whereFrom#` | 2 |
| `yield#` | 2 |
| `decodeFloat_Int#` | 2 |
| `atomicModifyMutVar2#` | 2 |
| `finalizeWeak#` | 2 |
| `noDuplicate#` | 2 |
| `clz16#` | 2 |
| `clz32#` | 2 |
| `clz64#` | 2 |
| `clz8#` | 2 |
| `ctz16#` | 2 |
| `ctz32#` | 2 |
| `ctz64#` | 2 |
| `ctz8#` | 2 |
| `popCnt16#` | 2 |
| `popCnt32#` | 2 |
| `popCnt64#` | 2 |
| `popCnt8#` | 2 |
| `quotRemInt16#` | 2 |
| `quotRemInt32#` | 2 |
| `quotRemInt8#` | 2 |
| `makeStablePtr#` | 2 |
| `readWord8OffAddr#` | 2 |
| `readWordOffAddr#` | 2 |
| `writeWordOffAddr#` | 2 |
| `quotRemWord2#` | 2 |
| `setOtherThreadAllocationCounter#` | 1 |
| `control0#` | 1 |
| `byteArrayContents#` | 1 |
| `unsafeThawArray#` | 1 |
| `dataToTagLarge#` | 1 |
| `dataToTagSmall#` | 1 |
| `delay#` | 1 |
| `waitRead#` | 1 |
| `waitWrite#` | 1 |
| `catchSTM#` | 1 |
| `fork#` | 1 |
| `forkOn#` | 1 |
| `getSpark#` | 1 |
| `killThread#` | 1 |
| `labelThread#` | 1 |
| `listThreads#` | 1 |
| `myThreadId#` | 1 |
| `numSparks#` | 1 |
| `par#` | 1 |
| `setThreadAllocationCounter#` | 1 |
| `sizeofArray#` | 1 |
| `threadLabel#` | 1 |
| `threadStatus#` | 1 |
| `indexWord8OffAddr#` | 1 |
| `acosDouble#` | 1 |
| `acosFloat#` | 1 |
| `acoshDouble#` | 1 |
| `acoshFloat#` | 1 |
| `asinDouble#` | 1 |
| `asinFloat#` | 1 |
| `asinhDouble#` | 1 |
| `asinhFloat#` | 1 |
| `atanDouble#` | 1 |
| `atanFloat#` | 1 |
| `atanhDouble#` | 1 |
| `atanhFloat#` | 1 |
| `cosDouble#` | 1 |
| `cosFloat#` | 1 |
| `coshDouble#` | 1 |
| `coshFloat#` | 1 |
| `expDouble#` | 1 |
| `expFloat#` | 1 |
| `expm1Double#` | 1 |
| `expm1Float#` | 1 |
| `float2Double#` | 1 |
| `log1pDouble#` | 1 |
| `log1pFloat#` | 1 |
| `logDouble#` | 1 |
| `logFloat#` | 1 |
| `powerFloat#` | 1 |
| `sinDouble#` | 1 |
| `sinFloat#` | 1 |
| `sinhDouble#` | 1 |
| `sinhFloat#` | 1 |
| `sqrtFloat#` | 1 |
| `tanDouble#` | 1 |
| `tanFloat#` | 1 |
| `tanhDouble#` | 1 |
| `tanhFloat#` | 1 |
| `indexInt8OffAddr#` | 1 |
| `float2Int#` | 1 |
| `addCFinalizerToWeak#` | 1 |
| `mutableByteArrayContents#` | 1 |
| `touch#` | 1 |
| `closureSize#` | 1 |
| `atomicModifyMutVar_#` | 1 |
| `atomicSwapMutVar#` | 1 |
| `addr2Int#` | 1 |
| `minusAddr#` | 1 |
| `remAddr#` | 1 |
| `deRefStablePtr#` | 1 |
| `eqStablePtr#` | 1 |
| `clearCCS#` | 1 |
| `getCCSOf#` | 1 |
| `getCurrentCCS#` | 1 |
| `readAddrOffAddr#` | 1 |
| `readDoubleOffAddr#` | 1 |
| `readFloatOffAddr#` | 1 |
| `readInt16OffAddr#` | 1 |
| `readInt32OffAddr#` | 1 |
| `readInt64OffAddr#` | 1 |
| `readInt8OffAddr#` | 1 |
| `readIntOffAddr#` | 1 |
| `readStablePtrOffAddr#` | 1 |
| `readWideCharOffAddr#` | 1 |
| `readWord16OffAddr#` | 1 |
| `readWord32OffAddr#` | 1 |
| `readWord64OffAddr#` | 1 |
| `writeAddrOffAddr#` | 1 |
| `writeDoubleOffAddr#` | 1 |
| `writeFloatOffAddr#` | 1 |
| `writeInt16OffAddr#` | 1 |
| `writeInt32OffAddr#` | 1 |
| `writeInt64OffAddr#` | 1 |
| `writeInt8OffAddr#` | 1 |
| `writeIntOffAddr#` | 1 |
| `writeStablePtrOffAddr#` | 1 |
| `writeWideCharOffAddr#` | 1 |
| `writeWord16OffAddr#` | 1 |
| `writeWord32OffAddr#` | 1 |
| `writeWord64OffAddr#` | 1 |
| `deRefWeak#` | 1 |
| `bitReverse16#` | 1 |
| `bitReverse32#` | 1 |
| `bitReverse64#` | 1 |
| `bitReverse8#` | 1 |
| `byteSwap16#` | 1 |
| `byteSwap32#` | 1 |
| `byteSwap64#` | 1 |
| `quotRemWord16#` | 1 |
| `quotRemWord32#` | 1 |
| `quotRemWord8#` | 1 |
| `indexCharOffAddr#` | 1 |
| `eqAddr#` | 1 |
| `raiseDivZero#` | 1 |
| `raiseOverflow#` | 1 |
| `raiseUnderflow#` | 1 |
| `tagToEnum#` | 1 |
| `addIntC#` | 1 |
| `decodeDouble_Int64#` | 1 |
| `subIntC#` | 1 |
| `timesInt2#` | 1 |
| `sizeofMutableArray#` | 1 |
| `atomicExchangeAddrAddr#` | 1 |
| `fetchAddIntArray#` | 1 |

## Per module

| Module | Object | Unimplemented primops | Foreign | String lit |
|---|---|---|---|---|
| `GHC.Internal.AllocationLimitHandler` | `AllocationLimitHandler.o` | `setOtherThreadAllocationCounter#` | ccall×3, prim×1 | yes |
| `GHC.Internal.ClosureTypes` | `ClosureTypes.o` | — | — | — |
| `GHC.Internal.Control.Exception.Base` | `Base.o` | `control0#` | — | yes |
| `GHC.Internal.Control.Monad.Fail` | `Fail.o` | — | — | — |
| `GHC.Internal.Control.Monad.Fix` | `Fix.o` | — | — | yes |
| `GHC.Internal.Control.Monad.ST.Imp` | `Imp.o` | — | — | yes |
| `GHC.Internal.Data.Dynamic` | `Dynamic.o` | — | — | yes |
| `GHC.Internal.Data.Either` | `Either.o` | — | — | yes |
| `GHC.Internal.Data.Foldable` | `Foldable.o` | — | — | yes |
| `GHC.Internal.Data.Functor.Const` | `Const.o` | — | — | yes |
| `GHC.Internal.Data.Functor.Identity` | `Identity.o` | — | — | yes |
| `GHC.Internal.Data.Functor.Utils` | `Utils.o` | — | — | — |
| `GHC.Internal.Data.Maybe` | `Maybe.o` | — | — | yes |
| `GHC.Internal.Data.Monoid` | `Monoid.o` | — | — | — |
| `GHC.Internal.Data.NonEmpty` | `NonEmpty.o` | — | — | — |
| `GHC.Internal.Data.OldList` | `OldList.o` | — | — | yes |
| `GHC.Internal.Data.Ord` | `Ord.o` | — | — | yes |
| `GHC.Internal.Data.Proxy` | `Proxy.o` | — | — | yes |
| `GHC.Internal.Data.Semigroup.Internal` | `Internal.o` | — | — | yes |
| `GHC.Internal.Data.Traversable` | `Traversable.o` | — | — | — |
| `GHC.Internal.Data.Tuple` | `Tuple.o` | — | — | — |
| `GHC.Internal.Data.Type.Equality` | `Equality.o` | — | — | yes |
| `GHC.Internal.Foreign.C.Error` | `Error.o` | — | ccall×4 | yes |
| `GHC.Internal.Foreign.C.String` | `String.o` | — | — | yes |
| `GHC.Internal.Foreign.C.String.Encoding` | `Encoding.o` | — | — | yes |
| `GHC.Internal.Foreign.C.Types` | `Types.o` | — | — | yes |
| `GHC.Internal.Foreign.Marshal.Alloc` | `Alloc.o` | `byteArrayContents#`, `keepAlive#` | ccall×5 | yes |
| `GHC.Internal.Foreign.Storable` | `Storable.o` | — | — | yes |
| `GHC.Internal.Arr` | `Arr.o` | `unsafeThawArray#` | — | yes |
| `GHC.Internal.Base` | `Base.o` | `dataToTagLarge#`, `dataToTagSmall#`, `whereFrom#` | — | yes |
| `GHC.Internal.Bits` | `Bits.o` | `clz#`, `ctz#`, `popCnt#` | — | yes |
| `GHC.Internal.ByteOrder` | `ByteOrder.o` | — | — | — |
| `GHC.Internal.Char` | `Char.o` | — | — | yes |
| `GHC.Internal.Conc.IO` | `IO.o` | `delay#`, `waitRead#`, `waitWrite#` | ccall×1 | yes |
| `GHC.Internal.Conc.Signal` | `Signal.o` | — | ccall×1 | yes |
| `GHC.Internal.Conc.Sync` | `Sync.o` | `catchSTM#`, `fork#`, `forkOn#`, `getSpark#`, `killThread#`, `labelThread#` (+10) | ccall×11 | yes |
| `GHC.Internal.Encoding.UTF8` | `UTF8.o` | `indexWord8OffAddr#`, `plusAddr#`, `writeWord8OffAddr#` | — | — |
| `GHC.Internal.Enum` | `Enum.o` | — | — | yes |
| `GHC.Internal.Err` | `Err.o` | — | — | yes |
| `GHC.Internal.Exception` | `Exception.o` | — | — | yes |
| `GHC.Internal.Exception.Backtrace` | `Backtrace.o` | — | — | yes |
| `GHC.Internal.Exception.Context` | `Context.o` | — | — | yes |
| `GHC.Internal.Exception.Type` | `Type.o` | — | — | yes |
| `GHC.Internal.ExecutionStack.Internal` | `Internal.o` | — | ccall×6 | yes |
| `GHC.Internal.Fingerprint` | `Fingerprint.o` | — | ccall×3 | yes |
| `GHC.Internal.Fingerprint.Type` | `Type.o` | — | — | yes |
| `GHC.Internal.Float` | `Float.o` | `acosDouble#`, `acosFloat#`, `acoshDouble#`, `acoshFloat#`, `asinDouble#`, `asinFloat#` (+31) | ccall×10 | yes |
| `GHC.Internal.Float.ConversionUtils` | `ConversionUtils.o` | `indexInt8OffAddr#` | — | yes |
| `GHC.Internal.Float.RealFracMethods` | `RealFracMethods.o` | `decodeFloat_Int#`, `float2Int#` | ccall×2 | yes |
| `GHC.Internal.ForeignPtr` | `ForeignPtr.o` | `addCFinalizerToWeak#`, `atomicModifyMutVar2#`, `finalizeWeak#`, `keepAlive#`, `mkWeak#`, `mkWeakNoFinalizer#` (+3) | — | yes |
| `GHC.Internal.Generics` | `Generics.o` | — | — | yes |
| `GHC.Internal.Heap.Closures` | `Closures.o` | `closureSize#` | prim×2 | yes |
| `GHC.Internal.Heap.InfoTable.Types` | `Types.o` | — | — | yes |
| `GHC.Internal.Heap.ProfInfo.Types` | `Types.o` | — | — | — |
| `GHC.Internal.InfoProv.Types` | `Types.o` | `whereFrom#` | ccall×1 | yes |
| `GHC.Internal.IO` | `IO.o` | — | — | yes |
| `GHC.Internal.IO.Buffer` | `Buffer.o` | — | ccall×1 | yes |
| `GHC.Internal.IO.BufferedIO` | `BufferedIO.o` | — | — | — |
| `GHC.Internal.IO.Device` | `Device.o` | — | — | — |
| `GHC.Internal.IO.Encoding` | `Encoding.o` | — | — | yes |
| `GHC.Internal.IO.Encoding.Failure` | `Failure.o` | — | — | yes |
| `GHC.Internal.IO.Encoding.Iconv` | `Iconv.o` | — | ccall×4 | yes |
| `GHC.Internal.IO.Encoding.Latin1` | `Latin1.o` | — | — | yes |
| `GHC.Internal.IO.Encoding.Types` | `Types.o` | — | — | — |
| `GHC.Internal.IO.Encoding.UTF16` | `UTF16.o` | — | — | yes |
| `GHC.Internal.IO.Encoding.UTF32` | `UTF32.o` | — | — | yes |
| `GHC.Internal.IO.Encoding.UTF8` | `UTF8.o` | — | — | yes |
| `GHC.Internal.IO.Exception` | `Exception.o` | — | — | yes |
| `GHC.Internal.IO.FD` | `FD.o` | — | ccall×10 | yes |
| `GHC.Internal.IO.Handle` | `Handle.o` | — | — | yes |
| `GHC.Internal.IO.Handle.FD` | `FD.o` | — | ccall×1 | yes |
| `GHC.Internal.IO.Handle.Internals` | `Internals.o` | — | — | yes |
| `GHC.Internal.IO.Handle.Text` | `Text.o` | — | ccall×1 | yes |
| `GHC.Internal.IO.Handle.Types` | `Types.o` | — | — | yes |
| `GHC.Internal.IO.IOMode` | `IOMode.o` | — | — | — |
| `GHC.Internal.IO.Unsafe` | `Unsafe.o` | `noDuplicate#` | — | yes |
| `GHC.Internal.IO.StdHandles` | `StdHandles.o` | — | — | — |
| `GHC.Internal.IORef` | `IORef.o` | `atomicModifyMutVar2#`, `atomicModifyMutVar_#`, `atomicSwapMutVar#` | — | — |
| `GHC.Internal.Int` | `Int.o` | `clz16#`, `clz32#`, `clz64#`, `clz8#`, `ctz16#`, `ctz32#` (+9) | — | yes |
| `GHC.Internal.Ix` | `Ix.o` | — | — | yes |
| `GHC.Internal.List` | `List.o` | — | — | yes |
| `GHC.Internal.Maybe` | `Maybe.o` | — | — | — |
| `GHC.Internal.MVar` | `MVar.o` | `makeStablePtr#`, `mkWeak#` | — | — |
| `GHC.Internal.Num` | `Num.o` | — | — | yes |
| `GHC.Internal.Pack` | `Pack.o` | — | — | — |
| `GHC.Internal.Ptr` | `Ptr.o` | `addr2Int#`, `minusAddr#`, `plusAddr#`, `remAddr#` | — | yes |
| `GHC.Internal.Read` | `Read.o` | — | — | yes |
| `GHC.Internal.Real` | `Real.o` | — | — | yes |
| `GHC.Internal.ST` | `ST.o` | `noDuplicate#` | — | yes |
| `GHC.Internal.STRef` | `STRef.o` | — | — | — |
| `GHC.Internal.Show` | `Show.o` | — | — | yes |
| `GHC.Internal.Stable` | `Stable.o` | `deRefStablePtr#`, `eqStablePtr#`, `makeStablePtr#` | ccall×1 | yes |
| `GHC.Internal.Stack` | `Stack.o` | — | — | yes |
| `GHC.Internal.Stack.CCS` | `CCS.o` | `clearCCS#`, `getCCSOf#`, `getCurrentCCS#` | — | yes |
| `GHC.Internal.Stack.CloneStack` | `CloneStack.o` | — | prim×2 | yes |
| `GHC.Internal.Stack.Constants` | `Constants.o` | — | — | yes |
| `GHC.Internal.Stack.Decode` | `Decode.o` | — | prim×13 | yes |
| `GHC.Internal.Stack.Types` | `Types.o` | — | — | — |
| `GHC.Internal.Storable` | `Storable.o` | `readAddrOffAddr#`, `readDoubleOffAddr#`, `readFloatOffAddr#`, `readInt16OffAddr#`, `readInt32OffAddr#`, `readInt64OffAddr#` (+24) | — | — |
| `GHC.Internal.TopHandler` | `TopHandler.o` | — | ccall×5 | yes |
| `GHC.Internal.Unicode` | `Unicode.o` | — | — | — |
| `GHC.Internal.Weak` | `Weak.o` | `deRefWeak#`, `finalizeWeak#`, `mkWeak#`, `mkWeakNoFinalizer#` | — | — |
| `GHC.Internal.Weak.Finalize` | `Finalize.o` | — | — | yes |
| `GHC.Internal.Word` | `Word.o` | `bitReverse16#`, `bitReverse32#`, `bitReverse64#`, `bitReverse8#`, `byteSwap16#`, `byteSwap32#` (+16) | — | yes |
| `GHC.Internal.Numeric` | `Numeric.o` | — | — | yes |
| `GHC.Internal.System.IO` | `IO.o` | — | ccall×2 | yes |
| `GHC.Internal.System.Posix.Internals` | `Internals.o` | `yield#` | capi×36, ccall×68, javascript×80 | yes |
| `GHC.Internal.System.Posix.Types` | `Types.o` | — | — | yes |
| `GHC.Internal.Text.ParserCombinators.ReadP` | `ReadP.o` | — | — | yes |
| `GHC.Internal.Text.ParserCombinators.ReadPrec` | `ReadPrec.o` | — | — | — |
| `GHC.Internal.Text.Read.Lex` | `Lex.o` | — | — | yes |
| `GHC.Internal.Unsafe.Coerce` | `Coerce.o` | — | — | yes |
| `GHC.Internal.CString` | `CString.o` | `indexCharOffAddr#`, `plusAddr#` | ccall×1 | yes |
| `GHC.Internal.Classes` | `Classes.o` | `eqAddr#`, `quotRemInt16#`, `quotRemInt32#`, `quotRemInt8#` | — | yes |
| `GHC.Internal.Prim.Panic` | `Panic.o` | — | prim×2 | yes |
| `GHC.Internal.Prim.Exception` | `Exception.o` | `raiseDivZero#`, `raiseOverflow#`, `raiseUnderflow#` | — | — |
| `GHC.Internal.Tuple` | `Tuple.o` | — | — | yes |
| `GHC.Internal.Types` | `Types.o` | `tagToEnum#` | — | yes |
| `GHC.Internal.Bignum.Primitives` | `Primitives.o` | `clz#`, `ctz#`, `plusWord2#`, `popCnt#`, `quotRemWord2#`, `readWord8OffAddr#` (+4) | ccall×2 | yes |
| `GHC.Internal.Bignum.WordArray` | `WordArray.o` | `addWordC#`, `plusWord2#`, `subWordC#` | — | yes |
| `GHC.Internal.Bignum.BigNat` | `BigNat.o` | `ctz#`, `plusAddr#`, `subWordC#`, `timesWord2#` | — | yes |
| `GHC.Internal.Bignum.Backend.Native` | `Native.o` | `clz#`, `plusWord2#`, `popCnt#`, `quotRemWord2#`, `subWordC#`, `timesWord2#` | — | yes |
| `GHC.Internal.Bignum.Natural` | `Natural.o` | `addWordC#`, `clz#`, `double2Float#`, `popCnt#`, `subWordC#`, `timesWord2#` | — | yes |
| `GHC.Internal.Bignum.Integer` | `Integer.o` | `addIntC#`, `addWordC#`, `decodeDouble_Int64#`, `double2Float#`, `subIntC#`, `timesInt2#` | — | yes |
| `GHC.Internal.Data.Typeable.Internal` | `Internal.o` | — | — | yes |
| `GHC.Internal.Event.Arr` | `Arr.o` | `sizeofMutableArray#` | — | — |
| `GHC.Internal.Event.Array` | `Array.o` | — | ccall×2 | yes |
| `GHC.Internal.Event.Internal` | `Internal.o` | `atomicExchangeAddrAddr#` | — | — |
| `GHC.Internal.Event.Internal.Types` | `Types.o` | — | — | yes |
| `GHC.Internal.Event.IntTable` | `IntTable.o` | — | — | — |
| `GHC.Internal.Event.IntVar` | `IntVar.o` | — | — | — |
| `GHC.Internal.Event.PSQ` | `PSQ.o` | `clz#` | — | yes |
| `GHC.Internal.Event.Unique` | `Unique.o` | `fetchAddIntArray#` | — | yes |
| `GHC.Internal.Unicode.Char.UnicodeData.GeneralCategory` | `GeneralCategory.o` | — | — | yes |
| `GHC.Internal.Unicode.Char.UnicodeData.SimpleLowerCaseMapping` | `SimpleLowerCaseMapping.o` | — | — | — |
| `GHC.Internal.Unicode.Char.UnicodeData.SimpleTitleCaseMapping` | `SimpleTitleCaseMapping.o` | — | — | — |
| `GHC.Internal.Unicode.Char.UnicodeData.SimpleUpperCaseMapping` | `SimpleUpperCaseMapping.o` | — | — | — |
| `GHC.Internal.Event.Control` | `Control.o` | — | ccall×4 | yes |
| `GHC.Internal.Event.KQueue` | `KQueue.o` | — | capi×1, ccall×2 | yes |
| `GHC.Internal.Event.Manager` | `Manager.o` | — | — | yes |
| `GHC.Internal.Event.Poll` | `Poll.o` | — | ccall×2 | yes |
| `GHC.Internal.Event.Thread` | `Thread.o` | — | ccall×7 | yes |
| `GHC.Internal.Event.TimerManager` | `TimerManager.o` | — | — | yes |

## Next (H0)

Admit string items and the `addr` representation, and fix validator V3.2 (`:Main.main`). Device-layer ADR draft (link-time Java bindings; `write` is capi) follows with H1, not this census.

