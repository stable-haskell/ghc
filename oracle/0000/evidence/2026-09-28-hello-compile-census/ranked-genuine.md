<!-- SPDX-License-Identifier: Apache-2.0 -->
# HELLO compile census — ranked genuine refusals (xmod excluded)

Module names are full `GHC.Internal.*` (or `Main`). Counts are docs naming the reason in >=1 binding verdict.

## primop (168 distinct)

### 30 `dataToTagSmall#`
- GHC.Internal.Bits
- GHC.Internal.ByteOrder
- GHC.Internal.Classes
- GHC.Internal.Conc.Sync
- GHC.Internal.Data.Data
- GHC.Internal.Data.Either
- GHC.Internal.Data.Type.Ord
- GHC.Internal.Enum
- GHC.Internal.Event.Control
- GHC.Internal.Event.Internal.Types
- GHC.Internal.Event.Manager
- GHC.Internal.Event.TimerManager
- GHC.Internal.Exception.Type
- GHC.Internal.Exts
- GHC.Internal.Generics
- GHC.Internal.Heap.Closures
- GHC.Internal.Heap.InfoTable.Types
- GHC.Internal.Heap.ProfInfo.Types
- GHC.Internal.IO
- GHC.Internal.IO.Buffer
- GHC.Internal.IO.Device
- GHC.Internal.IO.Encoding.Types
- GHC.Internal.IO.Exception
- GHC.Internal.IO.FD
- GHC.Internal.IO.Handle
- GHC.Internal.IO.Handle.Types
- GHC.Internal.IO.IOMode
- GHC.Internal.IO.SubSystem
- GHC.Internal.Maybe
- GHC.Internal.Text.Read.Lex

### 25 `plusAddr#`
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Debug.Trace
- GHC.Internal.Encoding.UTF8
- GHC.Internal.Event.KQueue
- GHC.Internal.Event.Poll
- GHC.Internal.Fingerprint
- GHC.Internal.Foreign.Storable
- GHC.Internal.ForeignPtr
- GHC.Internal.Heap.InfoTableProf
- GHC.Internal.IO.Buffer
- GHC.Internal.IO.BufferedIO
- GHC.Internal.IO.Encoding
- GHC.Internal.IO.Encoding.Failure
- GHC.Internal.IO.Encoding.Latin1
- GHC.Internal.IO.Encoding.UTF16
- GHC.Internal.IO.Encoding.UTF32
- GHC.Internal.IO.Encoding.UTF8
- GHC.Internal.IO.FD
- GHC.Internal.IO.Handle.Internals
- GHC.Internal.IO.Handle.Lock.LinuxOFD
- GHC.Internal.IO.Handle.Text
- GHC.Internal.InfoProv.Types
- GHC.Internal.Ptr
- GHC.Internal.RTS.Flags.Test
- GHC.Internal.Stack.CCS

### 24 `tagToEnum#`
- GHC.Internal.ByteOrder
- GHC.Internal.Classes
- GHC.Internal.ClosureTypes
- GHC.Internal.Data.Typeable.Internal
- GHC.Internal.Enum
- GHC.Internal.Event.Manager
- GHC.Internal.Event.TimerManager
- GHC.Internal.Fingerprint.Type
- GHC.Internal.Float
- GHC.Internal.Foreign.C.Error
- GHC.Internal.Generics
- GHC.Internal.IO.Buffer
- GHC.Internal.IO.Device
- GHC.Internal.IO.Encoding.Failure
- GHC.Internal.IO.Handle.Text
- GHC.Internal.IO.IOMode
- GHC.Internal.IO.SubSystem
- GHC.Internal.Int
- GHC.Internal.Ix
- GHC.Internal.Stack.Decode
- GHC.Internal.TypeLits
- GHC.Internal.Types
- GHC.Internal.Unicode
- GHC.Internal.Word

### 19 `noDuplicate#`
- GHC.Internal.AllocationLimitHandler
- GHC.Internal.Conc.Signal
- GHC.Internal.Conc.Sync
- GHC.Internal.Control.Exception.Base
- GHC.Internal.Debug.Trace
- GHC.Internal.Event.Thread
- GHC.Internal.Exception.Backtrace
- GHC.Internal.ExecutionStack.Internal
- GHC.Internal.Foreign.C.Error
- GHC.Internal.IO.Encoding
- GHC.Internal.IO.Encoding.Iconv
- GHC.Internal.IO.Handle
- GHC.Internal.IO.Handle.FD
- GHC.Internal.IO.Handle.Internals
- GHC.Internal.IO.Handle.Text
- GHC.Internal.IO.Unsafe
- GHC.Internal.ST
- GHC.Internal.System.IO
- GHC.Internal.Weak.Finalize

### 11 `readWideCharOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.IO.Buffer
- GHC.Internal.IO.Encoding
- GHC.Internal.IO.Encoding.Failure
- GHC.Internal.IO.Encoding.Latin1
- GHC.Internal.IO.Encoding.UTF16
- GHC.Internal.IO.Encoding.UTF32
- GHC.Internal.IO.Encoding.UTF8
- GHC.Internal.IO.Handle.Internals
- GHC.Internal.IO.Handle.Text
- GHC.Internal.Storable

### 9 `eqAddr#`
- GHC.Internal.Classes
- GHC.Internal.ExecutionStack.Internal
- GHC.Internal.Foreign.C.Error
- GHC.Internal.Foreign.Marshal.Utils
- GHC.Internal.ForeignPtr
- GHC.Internal.Generics
- GHC.Internal.Pack
- GHC.Internal.Ptr
- GHC.Internal.Stack.CCS

### 8 `atomicModifyMutVar2#`
- GHC.Internal.Data.IORef
- GHC.Internal.Event.Array
- GHC.Internal.Event.Manager
- GHC.Internal.Event.Thread
- GHC.Internal.Event.TimerManager
- GHC.Internal.Exts
- GHC.Internal.ForeignPtr
- GHC.Internal.IORef

### 7 `clz#`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Integer
- GHC.Internal.Bignum.Natural
- GHC.Internal.Bignum.Primitives
- GHC.Internal.Bits
- GHC.Internal.Event.PSQ

### 7 `popCnt#`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Integer
- GHC.Internal.Bignum.Natural
- GHC.Internal.Bignum.Primitives
- GHC.Internal.Bits
- GHC.Internal.Natural

### 6 `atomicSwapMutVar#`
- GHC.Internal.Data.IORef
- GHC.Internal.Event.Control
- GHC.Internal.Event.Manager
- GHC.Internal.Event.TimerManager
- GHC.Internal.ForeignPtr
- GHC.Internal.IORef

### 6 `mutableByteArrayContents#`
- GHC.Internal.Event.KQueue
- GHC.Internal.Foreign.C.String.Encoding
- GHC.Internal.ForeignPtr
- GHC.Internal.IO.Buffer
- GHC.Internal.IO.FD
- GHC.Internal.IO.Handle.Text

### 6 `writeWord8OffAddr#`
- GHC.Internal.Bignum.Primitives
- GHC.Internal.Encoding.UTF8
- GHC.Internal.Event.Control
- GHC.Internal.Fingerprint
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 5 `dataToTagLarge#`
- GHC.Internal.ClosureTypes
- GHC.Internal.Enum
- GHC.Internal.Heap.Closures
- GHC.Internal.IO.Exception
- GHC.Internal.Unicode

### 5 `readWord32OffAddr#`
- GHC.Internal.Conc.Sync
- GHC.Internal.Event.Thread
- GHC.Internal.Foreign.Storable
- GHC.Internal.Heap.InfoTable
- GHC.Internal.Storable

### 5 `touch#`
- GHC.Internal.Event.Array
- GHC.Internal.Event.KQueue
- GHC.Internal.Foreign.C.String.Encoding
- GHC.Internal.ForeignPtr
- GHC.Internal.IO.Buffer

### 5 `writeWideCharOffAddr#`
- GHC.Internal.Foreign.C.String.Encoding
- GHC.Internal.Foreign.Storable
- GHC.Internal.IO.Buffer
- GHC.Internal.IO.Handle.Text
- GHC.Internal.Storable

### 4 `byteArrayContents#`
- GHC.Internal.Fingerprint
- GHC.Internal.Foreign.Marshal.Alloc
- GHC.Internal.InfoProv.Types
- GHC.Internal.Unicode.Bits

### 4 `fetchAddIntArray#`
- GHC.Internal.Event.Manager
- GHC.Internal.Event.Thread
- GHC.Internal.Event.TimerManager
- GHC.Internal.Event.Unique

### 4 `makeStablePtr#`
- GHC.Internal.Conc.Sync
- GHC.Internal.MVar
- GHC.Internal.Stable
- GHC.Internal.Stack.CloneStack

### 4 `mkWeak#`
- GHC.Internal.Control.Concurrent.MVar
- GHC.Internal.Data.IORef
- GHC.Internal.IO.Handle.Internals
- GHC.Internal.MVar

### 4 `myThreadId#`
- GHC.Internal.Conc.Signal
- GHC.Internal.Conc.Sync
- GHC.Internal.Event.Thread
- GHC.Internal.TopHandler

### 4 `plusWord2#`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Primitives
- GHC.Internal.Bignum.WordArray

### 4 `quotRemWord2#`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Integer
- GHC.Internal.Bignum.Primitives

### 4 `readInt32OffAddr#`
- GHC.Internal.Event.Poll
- GHC.Internal.Foreign.C.String
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 4 `subWordC#`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Natural
- GHC.Internal.Bignum.WordArray

### 4 `timesWord2#`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Natural
- GHC.Internal.Bignum.Primitives

### 4 `writeInt32OffAddr#`
- GHC.Internal.Event.Poll
- GHC.Internal.Foreign.C.String
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `addWordC#`
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Natural
- GHC.Internal.Bignum.WordArray

### 3 `decodeDouble_Int64#`
- GHC.Internal.Bignum.Integer
- GHC.Internal.Float
- GHC.Internal.Float.RealFracMethods

### 3 `indexWord8OffAddr#`
- GHC.Internal.Encoding.UTF8
- GHC.Internal.Unicode.Bits
- GHC.Internal.Unicode.Char.UnicodeData.GeneralCategory

### 3 `ltAddr#`
- GHC.Internal.ForeignPtr
- GHC.Internal.Generics
- GHC.Internal.Ptr

### 3 `mkWeakNoFinalizer#`
- GHC.Internal.Conc.Sync
- GHC.Internal.ForeignPtr
- GHC.Internal.Weak

### 3 `readAddrOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.InfoProv.Types
- GHC.Internal.Storable

### 3 `readInt64OffAddr#`
- GHC.Internal.Event.KQueue
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `readInt8OffAddr#`
- GHC.Internal.Foreign.C.String
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `readWord64OffAddr#`
- GHC.Internal.Event.KQueue
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `readWord8OffAddr#`
- GHC.Internal.Bignum.Primitives
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `readWordOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Stack.Decode
- GHC.Internal.Storable

### 3 `sizeofMutableArray#`
- GHC.Internal.ArrayArray
- GHC.Internal.Event.Arr
- GHC.Internal.Event.IntTable

### 3 `writeAddrOffAddr#`
- GHC.Internal.Foreign.C.String.Encoding
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `writeInt64OffAddr#`
- GHC.Internal.Event.KQueue
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `writeInt8OffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable
- GHC.Internal.TopHandler

### 3 `writeWord32OffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Heap.InfoTable
- GHC.Internal.Storable

### 3 `writeWord64OffAddr#`
- GHC.Internal.Event.KQueue
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 3 `writeWordOffAddr#`
- GHC.Internal.Bignum.Primitives
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `addr2Int#`
- GHC.Internal.Foreign.Ptr
- GHC.Internal.Ptr

### 2 `atomicModifyMutVar_#`
- GHC.Internal.Exception.Backtrace
- GHC.Internal.IORef

### 2 `clz16#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `clz32#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `clz64#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `clz8#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `ctz#`
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bits

### 2 `ctz16#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `ctz32#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `ctz64#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `ctz8#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `decodeFloat_Int#`
- GHC.Internal.Float
- GHC.Internal.Float.RealFracMethods

### 2 `double2Float#`
- GHC.Internal.Bignum.Integer
- GHC.Internal.Float

### 2 `indexCharOffAddr#`
- GHC.Internal.CString
- GHC.Internal.Text.Read.Lex

### 2 `keepAlive#`
- GHC.Internal.Event.Array
- GHC.Internal.ForeignPtr

### 2 `popCnt16#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `popCnt32#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `popCnt64#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `popCnt8#`
- GHC.Internal.Int
- GHC.Internal.Word

### 2 `quotRemInt16#`
- GHC.Internal.Classes
- GHC.Internal.Int

### 2 `quotRemInt32#`
- GHC.Internal.Classes
- GHC.Internal.Int

### 2 `quotRemInt8#`
- GHC.Internal.Classes
- GHC.Internal.Int

### 2 `readDoubleOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `readFloatOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `readInt16OffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `readIntOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `readStablePtrOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `readWord16OffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `setAddrRange#`
- GHC.Internal.Foreign.Marshal.Utils
- GHC.Internal.IO.Handle.Lock.LinuxOFD

### 2 `sizeofArray#`
- GHC.Internal.ArrayArray
- GHC.Internal.Conc.Sync

### 2 `threadStatus#`
- GHC.Internal.Conc.Sync
- GHC.Internal.Event.Thread

### 2 `writeDoubleOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `writeFloatOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `writeInt16OffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `writeIntOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `writeStablePtrOffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `writeWord16OffAddr#`
- GHC.Internal.Foreign.Storable
- GHC.Internal.Storable

### 2 `yield#`
- GHC.Internal.Conc.Sync
- GHC.Internal.System.Posix.Internals

### 1 `**##`
- GHC.Internal.Float

### 1 `acosDouble#`
- GHC.Internal.Float

### 1 `acosFloat#`
- GHC.Internal.Float

### 1 `acoshDouble#`
- GHC.Internal.Float

### 1 `acoshFloat#`
- GHC.Internal.Float

### 1 `addIntC#`
- GHC.Internal.Bignum.Integer

### 1 `asinDouble#`
- GHC.Internal.Float

### 1 `asinFloat#`
- GHC.Internal.Float

### 1 `asinhDouble#`
- GHC.Internal.Float

### 1 `asinhFloat#`
- GHC.Internal.Float

### 1 `atanDouble#`
- GHC.Internal.Float

### 1 `atanFloat#`
- GHC.Internal.Float

### 1 `atanhDouble#`
- GHC.Internal.Float

### 1 `atanhFloat#`
- GHC.Internal.Float

### 1 `atomicExchangeAddrAddr#`
- GHC.Internal.Event.Internal

### 1 `bitReverse16#`
- GHC.Internal.Word

### 1 `bitReverse32#`
- GHC.Internal.Word

### 1 `bitReverse64#`
- GHC.Internal.Word

### 1 `bitReverse8#`
- GHC.Internal.Word

### 1 `byteSwap16#`
- GHC.Internal.Word

### 1 `byteSwap32#`
- GHC.Internal.Word

### 1 `byteSwap64#`
- GHC.Internal.Word

### 1 `clearCCS#`
- GHC.Internal.Stack.CCS

### 1 `closureSize#`
- GHC.Internal.Heap.Closures

### 1 `copyAddrToAddr#`
- GHC.Internal.Foreign.Marshal.Utils

### 1 `copyAddrToAddrNonOverlapping#`
- GHC.Internal.Foreign.Marshal.Utils

### 1 `copyAddrToByteArray#`
- GHC.Internal.Unicode.Bits

### 1 `copyArray#`
- GHC.Internal.ArrayArray

### 1 `cosDouble#`
- GHC.Internal.Float

### 1 `cosFloat#`
- GHC.Internal.Float

### 1 `coshDouble#`
- GHC.Internal.Float

### 1 `coshFloat#`
- GHC.Internal.Float

### 1 `deRefStablePtr#`
- GHC.Internal.Stable

### 1 `deRefWeak#`
- GHC.Internal.Weak

### 1 `eqStablePtr#`
- GHC.Internal.Stable

### 1 `expDouble#`
- GHC.Internal.Float

### 1 `expFloat#`
- GHC.Internal.Float

### 1 `expm1Double#`
- GHC.Internal.Float

### 1 `expm1Float#`
- GHC.Internal.Float

### 1 `finalizeWeak#`
- GHC.Internal.Weak

### 1 `float2Double#`
- GHC.Internal.Float

### 1 `float2Int#`
- GHC.Internal.Float.RealFracMethods

### 1 `fork#`
- GHC.Internal.Conc.Sync

### 1 `forkOn#`
- GHC.Internal.Conc.Sync

### 1 `getCCSOf#`
- GHC.Internal.Stack.CCS

### 1 `getCurrentCCS#`
- GHC.Internal.Stack.CCS

### 1 `getSizeofSmallMutableArray#`
- GHC.Internal.Exts

### 1 `getSpark#`
- GHC.Internal.Conc.Sync

### 1 `indexInt8OffAddr#`
- GHC.Internal.Float.ConversionUtils

### 1 `int2Addr#`
- GHC.Internal.Foreign.Ptr

### 1 `killThread#`
- GHC.Internal.Conc.Sync

### 1 `labelThread#`
- GHC.Internal.Conc.Sync

### 1 `listThreads#`
- GHC.Internal.Conc.Sync

### 1 `log1pDouble#`
- GHC.Internal.Float

### 1 `log1pFloat#`
- GHC.Internal.Float

### 1 `logDouble#`
- GHC.Internal.Float

### 1 `logFloat#`
- GHC.Internal.Float

### 1 `minusAddr#`
- GHC.Internal.Ptr

### 1 `numSparks#`
- GHC.Internal.Conc.Sync

### 1 `par#`
- GHC.Internal.Conc.Sync

### 1 `powerFloat#`
- GHC.Internal.Float

### 1 `quotRemWord16#`
- GHC.Internal.Word

### 1 `quotRemWord32#`
- GHC.Internal.Word

### 1 `quotRemWord8#`
- GHC.Internal.Word

### 1 `raiseDivZero#`
- GHC.Internal.Prim.Exception

### 1 `raiseOverflow#`
- GHC.Internal.Prim.Exception

### 1 `raiseUnderflow#`
- GHC.Internal.Prim.Exception

### 1 `remAddr#`
- GHC.Internal.Ptr

### 1 `setOtherThreadAllocationCounter#`
- GHC.Internal.AllocationLimitHandler

### 1 `setThreadAllocationCounter#`
- GHC.Internal.Conc.Sync

### 1 `sinDouble#`
- GHC.Internal.Float

### 1 `sinFloat#`
- GHC.Internal.Float

### 1 `sinhDouble#`
- GHC.Internal.Float

### 1 `sinhFloat#`
- GHC.Internal.Float

### 1 `sqrtFloat#`
- GHC.Internal.Float

### 1 `subIntC#`
- GHC.Internal.Bignum.Integer

### 1 `tanDouble#`
- GHC.Internal.Float

### 1 `tanFloat#`
- GHC.Internal.Float

### 1 `tanhDouble#`
- GHC.Internal.Float

### 1 `tanhFloat#`
- GHC.Internal.Float

### 1 `threadLabel#`
- GHC.Internal.Conc.Sync

### 1 `timesInt2#`
- GHC.Internal.Bignum.Integer

### 1 `traceEvent#`
- GHC.Internal.Debug.Trace

### 1 `traceMarker#`
- GHC.Internal.Debug.Trace

### 1 `unsafeThawArray#`
- GHC.Internal.Arr

## foreign (130 distinct)

### 4 `__word_encodeDouble`
- GHC.Internal.Bignum.Backend.Native
- GHC.Internal.Bignum.BigNat
- GHC.Internal.Bignum.Natural
- GHC.Internal.Bignum.Primitives

### 3 `__hscore_o_nonblock`
- GHC.Internal.IO.FD
- GHC.Internal.System.IO
- GHC.Internal.System.Posix.Internals

### 3 `ghczuwrapperZC21ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite`
- GHC.Internal.IO.FD
- GHC.Internal.IO.Handle.Internals
- GHC.Internal.System.Posix.Internals

### 3 `rtsSupportsBoundThreads`
- GHC.Internal.Conc.IO
- GHC.Internal.Event.Thread
- GHC.Internal.IO.FD

### 2 `__hscore_get_errno`
- GHC.Internal.Foreign.C.Error
- GHC.Internal.IO.FD

### 2 `__hscore_o_append`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `__hscore_o_noctty`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `__hscore_o_rdwr`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `__hscore_o_wronly`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `__int_encodeDouble`
- GHC.Internal.Bignum.Integer
- GHC.Internal.Bignum.Primitives

### 2 `close`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `dup`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `dup2`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `getMonotonicNSec`
- GHC.Internal.Clock
- GHC.Internal.Event.TimerManager

### 2 `getpid`
- GHC.Internal.Event.KQueue
- GHC.Internal.System.Posix.Internals

### 2 `ghczuwrapperZC23ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread`
- GHC.Internal.Event.Control
- GHC.Internal.System.Posix.Internals

### 2 `ghczuwrapperZC2ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuCUR`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `isatty`
- GHC.Internal.IO.FD
- GHC.Internal.System.Posix.Internals

### 2 `strlen`
- GHC.Internal.CString
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_bufsiz`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_echo`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_f_getfl`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_f_setfd`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_f_setfl`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_fd_cloexec`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_fstat`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_ftruncate`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_get_saved_termios`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_icanon`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_lflag`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_lstat`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_o_binary`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_o_creat`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_o_excl`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_o_rdonly`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_o_trunc`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_open`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_poke_lflag`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_ptr_c_cc`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_set_errno`
- GHC.Internal.Foreign.C.Error

### 1 `__hscore_set_saved_termios`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_sig_block`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_sig_setmask`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_sigttou`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_sizeof_siginfo_t`
- GHC.Internal.Event.Control

### 1 `__hscore_sizeof_sigset_t`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_sizeof_stat`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_sizeof_termios`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_st_dev`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_st_ino`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_st_mode`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_st_mtime`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_st_size`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_stat`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_tcsanow`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_vmin`
- GHC.Internal.System.Posix.Internals

### 1 `__hscore_vtime`
- GHC.Internal.System.Posix.Internals

### 1 `access`
- GHC.Internal.System.Posix.Internals

### 1 `calloc`
- GHC.Internal.Foreign.Marshal.Alloc

### 1 `chmod`
- GHC.Internal.System.Posix.Internals

### 1 `cmp_thread`
- GHC.Internal.Conc.Sync

### 1 `creat`
- GHC.Internal.System.Posix.Internals

### 1 `debugErrLn`
- GHC.Internal.Debug

### 1 `debugLn`
- GHC.Internal.Debug

### 1 `eq_thread`
- GHC.Internal.Conc.Sync

### 1 `fdReady`
- GHC.Internal.IO.FD

### 1 `flushEventLog`
- GHC.Internal.Debug.Trace

### 1 `fork`
- GHC.Internal.System.Posix.Internals

### 1 `free`
- GHC.Internal.Foreign.Marshal.Alloc

### 1 `freeHaskellFunctionPtr`
- GHC.Internal.Foreign.Ptr

### 1 `getNumberOfProcessors`
- GHC.Internal.Conc.Sync

### 1 `getOrSetSystemEventThreadEventManagerStore`
- GHC.Internal.Event.Thread

### 1 `getOrSetSystemTimerThreadEventManagerStore`
- GHC.Internal.Event.Thread

### 1 `ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl`
- GHC.Internal.IO.Handle.Lock.LinuxOFD

### 1 `ghczuwrapperZC0ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuEND`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC10ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcgetattr`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC11ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigprocmask`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC12ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigaddset`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC13ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigemptyset`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC14ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCmkfifo`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC15ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC18ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCutime`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC19ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZClseek`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC1ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuSET`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC22ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC3ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISSOCK`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC4ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISFIFO`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC5ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISDIR`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC6ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISBLK`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC7ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISCHR`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC8ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISREG`
- GHC.Internal.System.Posix.Internals

### 1 `ghczuwrapperZC9ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcsetattr`
- GHC.Internal.System.Posix.Internals

### 1 `hs_free_stable_ptr`
- GHC.Internal.Stable

### 1 `hs_iconv_close`
- GHC.Internal.IO.Encoding.Iconv

### 1 `isDoubleDenormalized`
- GHC.Internal.Float

### 1 `isDoubleFinite`
- GHC.Internal.Float

### 1 `isDoubleInfinite`
- GHC.Internal.Float

### 1 `isDoubleNaN`
- GHC.Internal.Float

### 1 `isDoubleNegativeZero`
- GHC.Internal.Float

### 1 `isFloatDenormalized`
- GHC.Internal.Float

### 1 `isFloatFinite`
- GHC.Internal.Float

### 1 `isFloatInfinite`
- GHC.Internal.Float

### 1 `isFloatNaN`
- GHC.Internal.Float

### 1 `isFloatNegativeZero`
- GHC.Internal.Float

### 1 `kqueue`
- GHC.Internal.Event.KQueue

### 1 `libdwPoolClear`
- GHC.Internal.ExecutionStack.Internal

### 1 `libdwPoolTake`
- GHC.Internal.ExecutionStack.Internal

### 1 `link`
- GHC.Internal.System.Posix.Internals

### 1 `malloc`
- GHC.Internal.Foreign.Marshal.Alloc

### 1 `memcpy`
- GHC.Internal.IO.Handle.Text

### 1 `pipe`
- GHC.Internal.System.Posix.Internals

### 1 `poll`
- GHC.Internal.Event.Poll

### 1 `realloc`
- GHC.Internal.Foreign.Marshal.Alloc

### 1 `reportHeapOverflow`
- GHC.Internal.Conc.Sync

### 1 `rintDouble`
- GHC.Internal.Float.RealFracMethods

### 1 `rintFloat`
- GHC.Internal.Float.RealFracMethods

### 1 `rts_disableThreadAllocationLimit`
- GHC.Internal.AllocationLimitHandler

### 1 `rts_enableThreadAllocationLimit`
- GHC.Internal.AllocationLimitHandler

### 1 `rts_getThreadId`
- GHC.Internal.Conc.Sync

### 1 `rts_isThreaded`
- GHC.Internal.System.Posix.Internals

### 1 `setAllocLimitKill`
- GHC.Internal.AllocationLimitHandler

### 1 `setNumCapabilities`
- GHC.Internal.Conc.Sync

### 1 `shutdownHaskellAndExit`
- GHC.Internal.TopHandler

### 1 `umask`
- GHC.Internal.System.Posix.Internals

### 1 `unlink`
- GHC.Internal.System.Posix.Internals

### 1 `unlockFile`
- GHC.Internal.IO.FD

### 1 `waitpid`
- GHC.Internal.System.Posix.Internals

## primcall (15 distinct)

### 2 `stg_cloneMyStackzh`
- GHC.Internal.Exception.Backtrace
- GHC.Internal.Stack.CloneStack

### 2 `stg_getThreadAllocationCounterzh`
- GHC.Internal.Conc.Sync
- GHC.Internal.Prim.Ext

### 1 `aToWordzh`
- GHC.Internal.Heap.Closures

### 1 `advanceStackFrameLocationzh`
- GHC.Internal.Stack.Decode

### 1 `getBCOLargeBitmapzh`
- GHC.Internal.Stack.Decode

### 1 `getInfoTableAddrszh`
- GHC.Internal.Stack.Decode

### 1 `getLargeBitmapzh`
- GHC.Internal.Stack.Decode

### 1 `getRetFunLargeBitmapzh`
- GHC.Internal.Stack.Decode

### 1 `getStackClosurezh`
- GHC.Internal.Stack.Decode

### 1 `getStackFieldszh`
- GHC.Internal.Stack.Decode

### 1 `getStackInfoTableAddrzh`
- GHC.Internal.Stack.Decode

### 1 `reallyUnsafePtrEqualityUpToTag`
- GHC.Internal.Heap.Closures

### 1 `stg_absentErrorzh`
- GHC.Internal.Prim.Panic

### 1 `stg_getOtherThreadAllocationCounterzh`
- GHC.Internal.AllocationLimitHandler

### 1 `stg_paniczh`
- GHC.Internal.Prim.Panic

## other (136 distinct)

### 1 ` GHC.Internal.ArrayArray.sameMutableArrayArray#: unbound local eta#2`
- GHC.Internal.ArrayArray

### 1 ` GHC.Internal.Bignum.WordArray.mwaRead#: unbound local eta#2`
- GHC.Internal.Bignum.WordArray

### 1 ` GHC.Internal.Bignum.WordArray.mwaWrite#: unbound local eta#3`
- GHC.Internal.Bignum.WordArray

### 1 ` GHC.Internal.Classes.$fCTuple33c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple34c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple35c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple36c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple37c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple38c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple39c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple40c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple41c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple42c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple43c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple44c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple45c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple46c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple47c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple48c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple49c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple50c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple51c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple52c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple53c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple54c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple55c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple56c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple57c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple58c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple59c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple60c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple61c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple62c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple63c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.$fCTuple64c1c2c3c4c5c6c7c8c9c10c11c12c13c14c15c16c17c18c19c20c21c22c23c24c25c26c27c28c29`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple33: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple34: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple35: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple36: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple37: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple38: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple39: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple40: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple41: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple42: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple43: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple44: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple45: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple46: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple47: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple48: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple49: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple50: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple51: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple52: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple53: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple54: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple55: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple56: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple57: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple58: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple59: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple60: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple61: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple62: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple63: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Classes.CTuple64: more arguments than registers (32 per lane)`
- GHC.Internal.Classes

### 1 ` GHC.Internal.Conc.Signal.$wrunHandlersPtr: literal label is not supported`
- GHC.Internal.Conc.Signal

### 1 ` GHC.Internal.Data.Version.$fReadVersion12: call of thunk GHC.Internal.Data.Version.$fReadVersion13`
- GHC.Internal.Data.Version

### 1 ` GHC.Internal.Event.Array.empty1: literal null-addr is not supported`
- GHC.Internal.Event.Array

### 1 ` GHC.Internal.Event.KQueue.new12: literal null-addr is not supported`
- GHC.Internal.Event.KQueue

### 1 ` GHC.Internal.Event.KQueue.new5: literal null-addr is not supported`
- GHC.Internal.Event.KQueue

### 1 ` GHC.Internal.Event.Manager.$wstep: literal rubbish is not supported`
- GHC.Internal.Event.Manager

### 1 ` GHC.Internal.Event.Poll.new1: literal null-addr is not supported`
- GHC.Internal.Event.Poll

### 1 ` GHC.Internal.Event.Poll.new5: literal null-addr is not supported`
- GHC.Internal.Event.Poll

### 1 ` GHC.Internal.Event.Thread.lvl11#0: call of thunk GHC.Internal.Event.Thread.lvl8#0`
- GHC.Internal.Event.Thread

### 1 ` GHC.Internal.Event.Thread.lvl17#0: call of thunk GHC.Internal.Event.Thread.lvl14#0`
- GHC.Internal.Event.Thread

### 1 ` GHC.Internal.Event.Thread.lvl23#0: call of thunk GHC.Internal.Event.Thread.lvl20#0`
- GHC.Internal.Event.Thread

### 1 ` GHC.Internal.Event.Thread.lvl32#0: call of thunk GHC.Internal.Event.Thread.lvl29#0`
- GHC.Internal.Event.Thread

### 1 ` GHC.Internal.Foreign.ForeignPtr.Imp.newForeignPtr1: literal null-addr is not supported`
- GHC.Internal.Foreign.ForeignPtr.Imp

### 1 ` GHC.Internal.Foreign.Marshal.Alloc.finalizerFree: literal label is not supported`
- GHC.Internal.Foreign.Marshal.Alloc

### 1 ` GHC.Internal.ForeignPtr.$waddForeignPtrFinalizer: literal null-addr is not supported`
- GHC.Internal.ForeignPtr

### 1 ` GHC.Internal.IO.FD.$wmkFD: call of thunk GHC.Internal.IO.FD.mkFD15`
- GHC.Internal.IO.FD

### 1 ` GHC.Internal.IO.Handle.Internals.$wwantWritableHandle': call of thunk GHC.Internal.IO.Handle.Internals.ioe_cl`
- GHC.Internal.IO.Handle.Internals

### 1 ` GHC.Internal.IO.Handle.Internals.wantReadableHandle2: call of thunk GHC.Internal.IO.Handle.Internals.ioe_clos`
- GHC.Internal.IO.Handle.Internals

### 1 ` GHC.Internal.IO.Handle.lvl22#0: call of thunk GHC.Internal.IO.Handle.lvl19#0`
- GHC.Internal.IO.Handle

### 1 ` GHC.Internal.IO.Handle.lvl28#0: call of thunk GHC.Internal.IO.Handle.lvl25#0`
- GHC.Internal.IO.Handle

### 1 ` GHC.Internal.List.repeat: recursive let-bound constructors`
- GHC.Internal.List

### 1 ` GHC.Internal.Prim.PtrEq.eqStableName#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.reallyUnsafePtrEquality: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameArray#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameMVar#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameMutVar#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameMutableArray#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameMutableByteArray#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.samePromptTag#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameSmallArray#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameSmallMutableArray#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.sameTVar#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Prim.PtrEq.unsafePtrEquality#: unbound local eta#2`
- GHC.Internal.Prim.PtrEq

### 1 ` GHC.Internal.Ptr.nullFunPtr: literal null-addr is not supported`
- GHC.Internal.Ptr

### 1 ` GHC.Internal.Ptr.nullPtr: literal null-addr is not supported`
- GHC.Internal.Ptr

### 1 ` GHC.Internal.Read.$fReadChar2: call of thunk GHC.Internal.Read.$fReadChar_ds1`
- GHC.Internal.Read

### 1 ` GHC.Internal.System.Posix.Internals.statGetType1: call of thunk GHC.Internal.System.Posix.Internals.fdStat2`
- GHC.Internal.System.Posix.Internals

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane)`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lane`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per lan`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per la`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per l`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per `
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 per`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 pe`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 p`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32 `
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (32`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (3`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers (`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers `
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registers`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than register`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than registe`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than regist`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than regis`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than regi`
- GHC.Internal.Tuple

### 1 ` GHC.Internal.Tuple.(,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,): more arguments than reg`
- GHC.Internal.Tuple
