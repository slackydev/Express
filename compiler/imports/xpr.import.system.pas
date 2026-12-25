unit xpr.Import.System;
{
  Copyright 2026 Jarl K. Holta

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
}
{
  Declares the system library: the routines of the runtime (runtime/runtime.c),
  by name, and the units in system/.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types, xpr.CompilerContext;

procedure ImportExternalMethods(ctx: TCompilerContext);
procedure ImportSystemModules(ctx: TCompilerContext);
procedure ImportPascalCompatModules(ctx: TCompilerContext);

implementation

uses
  xpr.Tree, xpr.Tokenizer, xpr.Vartypes, xpr.Parser, xpr.Native;

const
  SystemDocPos:TDocPos = (Document:'__system__'; Line:0; Column:0);

procedure ImportAtomics(ctx: TCompilerContext);
var
  Decls: string;
  Bindings: array of TNativeBinding;

  // FPC's five for a type
  procedure AddInterlocked(const Suffix, T: string; IncFunc, DecFunc, ExchangeFunc, AddFunc, CompareFunc: Pointer);

    procedure Add(const Name, Args: string; ArgCount: Int32; Func: Pointer);
    var
      Types: XTypeArray;
      i: Int32;
    begin
      Decls := Decls + 'func ' + Name + Suffix + '(ref target: ' + T + Args + '): ' + T + LineEnding;
      SetLength(Types, ArgCount);
      for i := 0 to High(Types) do Types[i] := ctx.GetType(T);
      SetLength(Bindings, Length(Bindings) + 1);
      Bindings[High(Bindings)] := BindOverload(Name + Suffix, Func, Types);
    end;

  begin
    Add('InterlockedIncrement',       '', 1, IncFunc);
    Add('InterlockedDecrement',       '', 1, DecFunc);
    Add('InterlockedExchange',        '; source: ' + T, 2, ExchangeFunc);
    Add('InterlockedExchangeAdd',     '; source: ' + T, 2, AddFunc);
    Add('InterlockedCompareExchange', '; newValue, comperand: ' + T, 3, CompareFunc);
  end;

  procedure AddInterlocked32(const T: string);
  begin
    AddInterlocked('', T, Native('InterlockedIncrement32'), Native('InterlockedDecrement32'), Native('InterlockedExchange32'),
      Native('InterlockedExchangeAdd32'), Native('InterlockedCompareExchange32'));
  end;

  procedure AddInterlocked64(const Suffix, T: string);
  begin
    AddInterlocked(Suffix, T, Native('InterlockedIncrement64'), Native('InterlockedDecrement64'), Native('InterlockedExchange64'),
      Native('InterlockedExchangeAdd64'), Native('InterlockedCompareExchange64'));
  end;

begin
  Decls    := '';
  Bindings := nil;
  AddInterlocked32('Int32');
  AddInterlocked32('UInt32');
  AddInterlocked64('64', 'Int64');
  AddInterlocked64('64', 'UInt64');
  {$IFDEF CPU64}
  AddInterlocked64('', 'Pointer');
  {$ELSE}
  AddInterlocked32('Pointer');
  {$ENDIF}
  ctx.ParseNativeDecls(Decls, Bindings);

  ctx.ParseNativeDecls(
    'func __atomic_load(p, res: Pointer; size: Int)'                         + LineEnding +
    'func __atomic_exchange(p, value, res: Pointer; size: Int)'              + LineEnding +
    'func __atomic_cas(p, expected, value: Pointer; size: Int): Bool'        + LineEnding +
    'func AtomicAdd(ref x: Int32; n: Int32): Int32'                          + LineEnding +
    'func AtomicAdd(ref x: UInt32; n: UInt32): UInt32'                       + LineEnding +
    'func AtomicAdd(ref x: Int64; n: Int64): Int64'                          + LineEnding +
    'func AtomicAdd(ref x: UInt64; n: UInt64): UInt64'                       + LineEnding,
    [Bind('__atomic_load',     Native('AtomicLoad')),
     Bind('__atomic_exchange', Native('AtomicExchange')),
     Bind('__atomic_cas',      Native('AtomicCAS')),
     BindOverload('AtomicAdd', Native('AtomicAdd32'), [ctx.GetType('Int32'),  ctx.GetType('Int32')]),
     BindOverload('AtomicAdd', Native('AtomicAdd32'), [ctx.GetType('UInt32'), ctx.GetType('UInt32')]),
     BindOverload('AtomicAdd', Native('AtomicAdd64'), [ctx.GetType('Int64'),  ctx.GetType('Int64')]),
     BindOverload('AtomicAdd', Native('AtomicAdd64'), [ctx.GetType('UInt64'), ctx.GetType('UInt64')])]
  );
end;

procedure ImportExternalMethods(ctx: TCompilerContext);
var
  tCS, tSizeInt, tInt, tInt32, tInt64, tFloat32, tFloat64, tFloat,
  tString, tUString, tChar, tPointer, tInt8,
  tUInt8, tUInt32, tUInt64: XType;
begin
  // Cache common types to make definitions cleaner
  tSizeInt := ctx.GetType('Int');
  tInt     := ctx.GetType('Int64');
  tInt64   := ctx.GetType('Int64');
  tInt32   := ctx.GetType('Int32');
  tFloat   := ctx.GetType('Double');
  tFloat32 := ctx.GetType('Single');
  tFloat64 := ctx.GetType('Double');
  tString  := ctx.GetType('String');
  tUString := ctx.GetType('UnicodeString');
  tChar    := ctx.GetType('Char');
  tPointer := ctx.GetType('Pointer');
  tInt8    := ctx.GetType('Int8');
  tUInt8   := ctx.GetType('UInt8');
  tUInt32  := ctx.GetType('UInt32');
  tUInt64  := ctx.GetType('UInt64');

  ctx.ParseNativeDecls(
    'type TMemoryManager = record' + LineEnding +
    '  NeedLock: Bool'             + LineEnding +
    '  Getmem: Pointer'            + LineEnding +
    '  Freemem: Pointer'           + LineEnding +
    '  FreememSize: Pointer'       + LineEnding +
    '  AllocMem: Pointer'          + LineEnding +
    '  ReAllocMem: Pointer'        + LineEnding +
    '  MemSize: Pointer'           + LineEnding +
    '  InitThread: Pointer'        + LineEnding +
    '  DoneThread: Pointer'        + LineEnding +
    '  RelocateHeap: Pointer'      + LineEnding +
    '  GetHeapStatus: Pointer'     + LineEnding +
    '  GetFPCHeapStatus: Pointer'  + LineEnding, []);


  // --- native internals ---
  ctx.ParseNativeDecls(
    'func __atomic_inc_ref(p: pointer)'                          + LineEnding +
    'func __atomic_dec_ref(p: pointer)'                          + LineEnding +
    'func __array_setlength_raw(p: pointer; NewLen, ElSize: Int): pointer' + LineEnding +
    'func __out_of_memory()'                                     + LineEnding +
    'func __object_release(p: pointer; Done: Bool): pointer'     + LineEnding +
    'func __object_free_body(p: pointer): pointer'               + LineEnding +
    'func __astring_setlength(ref s:ansistring; sz:sizeint)'     + LineEnding +
    'func __ustring_setlength(ref s:unicodestring; sz:sizeint)'  + LineEnding +
    'func __astring_refcount(ref p: ansistring): sizeint'        + LineEnding +
    'func __ustring_refcount(ref p: unicodestring): sizeint'     + LineEnding +
    'func __class_name_of(p: pointer): string'                   + LineEnding,
    [Bind('__atomic_inc_ref',     Native('AtomicIncRef')),
     Bind('__atomic_dec_ref',     Native('AtomicDecRef')),
     Bind('__array_setlength_raw', Native('ArraySetLengthRaw')),
     Bind('__out_of_memory',      Native('OutOfMemory')),
     Bind('__object_release',     Native('ObjectRelease')),
     Bind('__object_free_body',   Native('ObjectFreeBody')),
     Bind('__astring_setlength',  Native('AnsiSetLength')),
     Bind('__ustring_setlength',  Native('UnicodeSetLength')),
     Bind('__astring_refcount',   Native('Ansirefcount')),
     Bind('__ustring_refcount',   Native('UnicodeRefcount')),
     Bind('__class_name_of',      Native('ClassNameOf'))]
  );

  ctx.ParseNativeDecls(
    'func FreeMem(ref p: pointer)'                               + LineEnding +
    'func ReAllocMem(ref p: pointer; ref sz:sizeint): pointer'   + LineEnding +
    'func AllocMem(sz:sizeint): pointer'                         + LineEnding +
    'func GetMem(sz:sizeint): pointer'                           + LineEnding +
    'func FillByte(p:pointer; sz:sizeint; v:int8)'               + LineEnding +
    'func Memmove(src, dst:pointer; sz:sizeint)'                 + LineEnding +
    'func GetMemoryManager(): TMemoryManager'                    + LineEnding,
    [Bind('FreeMem',    Native('FreeMem')),
     Bind('ReAllocMem', Native('ReallocMem')),
     Bind('AllocMem',   Native('AllocMem')),
     Bind('GetMem',     Native('GetMem')),
     Bind('FillByte',   Native('FillByte')),
     Bind('Memmove',    Native('Move')),
     Bind('GetMemoryManager', Native('GetMemoryManager'))]
  );

  XprSetCasts([Native('Ord'), Native('Chr')]);

  // pascal compatible wrapper using generics
  ctx.ParseNativeDecls(
    'func Move<T,U>(ref left:T; ref right:U; Size:SizeInt)' + LineEnding +
    '  system::MemMove(system::Addr(left), system::Addr(right), size);' + LineEnding,[]
  );

  ctx.ParseNativeDecls(
    'func __MergeSort(base: Pointer; count, size: Int; cmp: Pointer)',
    [Bind('__MergeSort', Native('ExpressMergeSort'))]
  );


  // --- Time & Date --------------
  ctx.ParseNativeDecls(
    'func GetTickCount(): Int64' + LineEnding +
    'func MarkTime(): Double' + LineEnding +
    'func UnixTime(): Int64' + LineEnding +
    'func Now(): Double' + LineEnding +
    'func Date(): Double' + LineEnding +
    'func Time(): Double' + LineEnding +
    'func EncodeDate(y, m, d: Int64): Double' + LineEnding +
    'func EncodeTime(h, m, s, ms: Int64): Double' + LineEnding +
    'func DecodeDate(d: Double; ref y, m, day: Int64)' + LineEnding +
    'func DecodeTime(d: Double; ref h, m, s, ms: Int64)' + LineEnding +
    'func DateTimeToUnix(d: Double): Int64' + LineEnding +
    'func UnixToDateTime(u: Int64): Double' + LineEnding +
    'func FormatDateTime(fmt: String; d: Double): String' + LineEnding +
    'func Sleep(t: Int64)' + LineEnding,

    [Bind('GetTickCount',   Native('GetTickCount')),
     Bind('MarkTime',       Native('MarkTime')),
     Bind('UnixTime',       Native('UnixTime')),
     Bind('Now',            Native('Now')),
     Bind('Date',           Native('Date')),
     Bind('Time',           Native('Time')),
     Bind('EncodeDate',     Native('EncodeDate')),
     Bind('EncodeTime',     Native('EncodeTime')),
     Bind('DecodeDate',     Native('DecodeDate')),
     Bind('DecodeTime',     Native('DecodeTime')),
     Bind('DateTimeToUnix', Native('DateTimeToUnix')),
     Bind('UnixToDateTime', Native('UnixToDateTime')),
     Bind('FormatDateTime', Native('FormatDateTime')),
     Bind('Sleep',          Native('Sleep'))]
  );

  // --- Random ------------------
  ctx.ParseNativeDecls(
    'var RandSeed: Int32' + LineEnding +
    'func RandInt(min, max: Int64): Int64' + LineEnding +
    'func Random(min, max: Int64): Int64' + LineEnding +
    'func Random(): Double' + LineEnding,

    [Bind('RandSeed',  Native('RandSeed')),
     Bind('RandInt',   Native('RandInt')),
     BindOverload('Random', Native('RandInt'),     [tInt64,   tInt64]),
     BindOverload('Random', Native('RandomFloat'), [])]
  );


  // --- Math -------------------
  ctx.ParseNativeDecls(
    'const PI   : Double = 3.14159265358979' + LineEnding +
    'const Euler: Double = 2.71828182845904' + LineEnding +

    // a typed pointer steps by whole items, an untyped one by bytes. (p += n is
    // always in bytes)
    '@inline' + LineEnding +
    'func Inc<T: pointer>(ref x: T) x += 1' + LineEnding +
    '@inline' + LineEnding +
    'func Inc<T: pointer>(ref x: T; n: Int) x += n' + LineEnding +
    '@inline' + LineEnding +
    'func Inc<T>(ref x: ^T) x += SizeOf(x^)' + LineEnding +
    '@inline' + LineEnding +
    'func Inc<T>(ref x: ^T; n: Int) x += n * SizeOf(x^)' + LineEnding +
    '@inline' + LineEnding +
    'func Inc<T: numeric>(ref x: T) x += 1' + LineEnding +
    '@inline' + LineEnding +
    'func Inc<T: numeric>(ref x: T; n: T) x += n' + LineEnding +

    '@inline' + LineEnding +
    'func Dec<T: pointer>(ref x: T) x -= 1' + LineEnding +
    '@inline' + LineEnding +
    'func Dec<T: pointer>(ref x: T; n: Int) x -= n' + LineEnding +
    '@inline' + LineEnding +
    'func Dec<T>(ref x: ^T) x -= SizeOf(x^)' + LineEnding +
    '@inline' + LineEnding +
    'func Dec<T>(ref x: ^T; n: Int) x -= n * SizeOf(x^)' + LineEnding +
    '@inline' + LineEnding +
    'func Dec<T: numeric>(ref x: T) x -= 1' + LineEnding +
    '@inline' + LineEnding +
    'func Dec<T: numeric>(ref x: T; n: T) x -= n' + LineEnding +

    '@inline' + LineEnding +
    'func Abs<T: numeric>(x: T): T => if(x >= 0) x else -x' + LineEnding +

    '@inline' + LineEnding +
    'func Min<T: numeric>(x,y: T): T => if(x <= y) x else y' + LineEnding +

    '@inline' + LineEnding +
    'func Max<T: numeric>(x,y: T): T => if(x >= y) x else y' + LineEnding +

    'func Sin(v: Double): Double'       + LineEnding +
    'func Cos(v: Double): Double'       + LineEnding +
    'func Tan(v: Double): Double'       + LineEnding +
    'func ArcTan(v: Double): Double'    + LineEnding +
    'func ArcSin(v: Double): Double'    + LineEnding +
    'func ArcCos(v: Double): Double'    + LineEnding +
    'func ArcTan2(y,x: Double): Double' + LineEnding +
    'func Sqrt(v: Double): Double'      + LineEnding +
    'func Ln(v: Double): Double'        + LineEnding +
    'func Exp(v: Double): Double'       + LineEnding +
    'func Frac(v: Double): Double'      + LineEnding +
    'func Power(b,e: Double): Double'   + LineEnding +
    'func Trunc(v: Double): Int64'      + LineEnding +
    'func Floor(v: Double): Int64'      + LineEnding +
    'func Ceil(v: Double): Int64'       + LineEnding +
    'func Round(v: Double): Int64'            + LineEnding +
    'func Round(v: Double; p: Int64): Double' + LineEnding,

    [Bind('Sin',        Native('Sin')),
     Bind('Cos',        Native('Cos')),
     Bind('Tan',        Native('Tan')),
     Bind('ArcTan',     Native('ArcTan')),
     Bind('ArcSin',     Native('ArcSin')),
     Bind('ArcCos',     Native('ArcCos')),
     Bind('ArcTan2',    Native('ArcTan2')),
     Bind('Sqrt',       Native('Sqrt')),
     Bind('Ln',         Native('Ln')),
     Bind('Exp',        Native('Exp')),
     Bind('Frac',       Native('Frac')),
     Bind('Power',      Native('Power')),
     Bind('Trunc',      Native('Trunc')),
     Bind('Floor',      Native('Floor')),
     Bind('Ceil',       Native('Ceil')),

     BindOverload('Round', Native('Round'),    [tFloat64]),
     BindOverload('Round', Native('RoundTo'),  [tFloat64, tInt64])]
     //BindOverload('Abs',   Native('AbsInt'),   [tInt64]),
     //BindOverload('Abs',   Native('AbsFloat'), [tFloat64]),
     //BindOverload('Min',   Native('MinInt'),   [tInt64, tInt64]),
     //BindOverload('Max',   Native('MaxInt'),   [tInt64, tInt64]),
  );


  // --- Text output helpers (used by XTree_Write) -
  ctx.ParseNativeDecls(
    'func __WriteNoLn(s: String)' + LineEnding +
    'func __WriteError(s: String)' + LineEnding +
    'func __PadLeft(s: String; width: Int64): String' + LineEnding +
    'func __FormatFixed(x: Double; width, decimals: Int64): String' + LineEnding +
    'func __StrCompare(a, b: String): Int64' + LineEnding,
    [Bind('__WriteNoLn',   Native('WriteNoLn')),
     Bind('__WriteError',  Native('WriteError')),
     Bind('__StrCompare',  Native('StrCompare')),
     Bind('__PadLeft',     Native('PadLeft')),
     Bind('__FormatFixed', Native('FormatFixed'))]
  );

  // --- File & Directory -------------------------
  ctx.ParseNativeDecls(
    'func FileExists(path: String): Bool' + LineEnding +
    'func DirectoryExists(path: String): Bool' + LineEnding +
    'func DeleteFile(path: String): Bool' + LineEnding +
    'func ExtractFilePath(path: String): String' + LineEnding +
    'func ExtractFileName(path: String): String' + LineEnding +
    'func ExtractFileExt(path: String): String' + LineEnding +
    'func GetFileSize(path: String): Int64' + LineEnding +
    'func ReadFile(path: String): String' + LineEnding +
    'func WriteFile(path, content: String): Bool' + LineEnding +
    'func AppendFile(path, content: String): Bool' + LineEnding +
    'func RenameFile(path, newPath: String): Bool' + LineEnding +
    'func CreateDir(path: String): Bool' + LineEnding +
    'func FileAge(path: String): Int64' + LineEnding +
    'func GetCurrentDir(): String' + LineEnding +
    'func ExpandFileName(path: String): String' + LineEnding +
    'func RealFileName(path: String): String' + LineEnding,
    [Bind('FileExists',      Native('FileExists')),
     Bind('DirectoryExists', Native('DirectoryExists')),
     Bind('DeleteFile',      Native('DeleteFile')),
     Bind('ExtractFilePath', Native('ExtractFilePath')),
     Bind('ExtractFileName', Native('ExtractFileName')),
     Bind('ExtractFileExt',  Native('ExtractFileExt')),
     Bind('GetFileSize',     Native('GetFileSize')),
     Bind('ReadFile',        Native('ReadFile')),
     Bind('WriteFile',       Native('WriteFile')),
     Bind('AppendFile',      Native('AppendFile')),
     Bind('RenameFile',      Native('RenameFile')),
     Bind('CreateDir',       Native('CreateDir')),
     Bind('FileAge',         Native('FileAge')),
     Bind('GetCurrentDir',   Native('GetCurrentDir')),
     Bind('ExpandFileName',  Native('ExpandFileName')),
     Bind('RealFileName',    Native('RealFileName'))]
  );

  // --- The program and other programs -----------
  ctx.ParseNativeDecls(
    'func ParamCount(): Int64' + LineEnding +
    'func ParamStr(index: Int64): String' + LineEnding +
    'func GetEnvironmentVariable(name: String): String' + LineEnding +
    'func GetProcessID(): Int64' + LineEnding +
    'func ExecuteProcess(path, arguments: String): Int64' + LineEnding,
    [Bind('ParamCount',             Native('ParamCount')),
     Bind('ParamStr',               Native('ParamStr')),
     Bind('GetEnvironmentVariable', Native('GetEnvironmentVariable')),
     Bind('GetProcessID',           Native('GetProcessID')),
     Bind('ExecuteProcess',         Native('ExecuteProcess'))]
  );

  // --- String & Type Conversion ---
  ctx.AddExternalFunc(Native('IntToStr'),   'IntToStr',   [tInt],   [pbCopy], tString);
  ctx.AddExternalFunc(Native('UIntToStr'),  'UIntToStr',  [ctx.GetType(xtUInt64)], [pbCopy], tString);
  ctx.AddExternalFunc(Native('FloatToStr'), 'FloatToStr', [tFloat], [pbCopy], tString);
  ctx.AddExternalFunc(Native('PtrToStr'),   'PtrToStr',   [tPointer], [pbCopy], tString);
  ctx.AddExternalFunc(Native('StrToInt'),   'StrToInt',   [tString], [pbCopy], tInt);
  ctx.AddExternalFunc(Native('IntToHex'),   'IntToHex',   [tInt, tInt], [pbCopy, pbCopy], tString);
  ctx.AddExternalFunc(Native('StrToIntDef'), 'StrToIntDef', [tString, tInt], [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(Native('StrToIntDef'), 'StrToInt64Def', [tString, tInt], [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(Native('StrToInt'),   'StrToInt64', [tString], [pbCopy], tInt);
  ctx.AddExternalFunc(Native('Halt'), 'Halt', [], [], nil);
  ctx.AddExternalFunc(Native('HaltCode'), 'Halt', [tInt], [pbCopy], nil);
  ctx.AddExternalFunc(Native('StrToIntDef'), 'StrToInt',  [tString, tInt], [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(Native('StrToFloat'), 'StrToFloat', [tString], [pbCopy], tFloat64);
  ctx.AddExternalFunc(Native('StrToFloatDef'),'StrToFloat',[tString, tFloat64], [pbCopy, pbCopy], tFloat64);
  ctx.AddExternalFunc(Native('Ord'),        'Ord',        [tChar], [pbCopy], tInt);
  ctx.AddExternalFunc(Native('Chr'),        'Chr',        [tInt], [pbCopy], tChar);
  ctx.AddExternalFunc(Native('Lowercase'),  'Lowercase',  [tString], [pbCopy], tString);
  ctx.AddExternalFunc(Native('Uppercase'),  'Uppercase',  [tString], [pbCopy], tString);
  ctx.AddExternalFunc(Native('Capitalize'), 'Capitalize', [tString], [pbCopy], tString);

  // Formating
  ctx.AddExternalFunc(Native('FormatInt'),   'FormatInt',     [tString, tInt], [pbCopy, pbCopy], tString);
  ctx.AddExternalFunc(Native('FormatFloat'), 'FormatFloat',   [tString, tFloat], [pbCopy, pbCopy], tString);
  ctx.AddExternalFunc(Native('FormatStr'),   'FormatString',  [tString, tString], [pbCopy, pbCopy], tString);

  // --- Threading ---
  ctx.AddExternalFunc(Native('ThreadJoin'),    'ThreadJoin',    [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(Native('ThreadSuspend'), 'ThreadSuspend', [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(Native('ThreadResume'),  'ThreadResume',  [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(Native('ThreadClose'),   'ThreadClose',   [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(Native('ThreadID'),      'GetThreadID',   [], [], tUInt64);

  TCS := XType_Pointer.Create(nil);  // opaque pointer
  TCS.Name := 'TCriticalSection';
  ctx.AddType('TCriticalSection', TCS, True);

  ctx.AddExternalMethod(Native('CSInit'),    'Create',  TCS, [], [], TCS);
  ctx.AddExternalMethod(Native('CSDestroy'), 'Destroy', TCS, [], [], nil);
  ctx.AddExternalMethod(Native('CSLock'),    'Lock',    TCS, [], [], nil);
  ctx.AddExternalMethod(Native('CSUnlock'),  'Unlock',  TCS, [], [], nil);


  ImportAtomics(ctx);

  // --- FFI / Dynamic Library ---
  ctx.AddExternalFunc(Native('LoadLib'),        'LoadLib',        [tString],         [pbCopy],         tInt);
  ctx.AddExternalFunc(Native('FreeLib'),        'FreeLib',        [tInt],            [pbCopy],         nil);
  ctx.AddExternalFunc(Native('GetProc'),        'GetProc',        [tInt, tString],   [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(Native('FreeCallback'),   'free_callback',  [tPointer],        [pbCopy],         nil);


  // --- Sockets & Serial -------------------
  ctx.ParseNativeDecls(
    // --- Types ---
    'type TSerialParity = enum(NoneParity, OddParity, EvenParity, MarkParity, SpaceParity)' + LineEnding +
    // --- Socket constants ---
    'const AF_INET:  Int32 = 2'   + LineEnding +
    'const AF_INET6: Int32 = 10'  + LineEnding +
    'const AF_UNIX:  Int32 = 1'   + LineEnding +

    'const SOCK_STREAM: Int32 = 1'   + LineEnding +
    'const SOCK_DGRAM:  Int32 = 2'   + LineEnding +
    'const SOCK_RAW:    Int32 = 3'   + LineEnding +

    'const IPPROTO_TCP: Int32 = 6'   + LineEnding +
    'const IPPROTO_UDP: Int32 = 17'  + LineEnding +

    'const SOL_SOCKET:  Int32 = 1'  + LineEnding +

    'const SO_REUSEADDR:Int32 = 2'  + LineEnding +
    'const SO_KEEPALIVE:Int32 = 9'  + LineEnding +
    'const SO_RCVBUF:   Int32 = 8'  + LineEnding +
    'const SO_SNDBUF:   Int32 = 7'  + LineEnding +
    'const SO_RCVTIMEO: Int32 = 20' + LineEnding +
    'const SO_SNDTIMEO: Int32 = 21' + LineEnding +

    'const SHUT_RD:   Int32 = 0' + LineEnding +
    'const SHUT_WR:   Int32 = 1' + LineEnding +
    'const SHUT_RDWR: Int32 = 2' + LineEnding +

    'const INADDR_ANY:       Int32 = 0'         + LineEnding +
    'const INADDR_LOOPBACK:  Int32 = $7F000001' + LineEnding +
    'const INADDR_BROADCAST: Int32 = $FFFFFFFF' + LineEnding +

    'const MSG_PEEK:     Int32 = 2'   + LineEnding +
    'const MSG_WAITALL:  Int32 = 256' + LineEnding +
    'const MSG_DONTWAIT: Int32 = 64'  + LineEnding +

    // --- Sockets ---
    'func fpSocket(domain, typ, protocol: Int32): Int32' + LineEnding +
    'func fpConnect(sockfd: Int32; addr: Pointer; addrlen: Int32): Int32' + LineEnding +
    'func fpBind(sockfd: Int32; addr: Pointer; addrlen: Int32): Int32' + LineEnding +
    'func fpListen(sockfd: Int32; backlog: Int32): Int32' + LineEnding +
    'func fpAccept(sockfd: Int32; addr: Pointer; ref addrlen: Int32): Int32' + LineEnding +
    'func fpRecv(sockfd: Int32; buf: Pointer; len, flags: Int32): Int32' + LineEnding +
    'func fpRecvFrom(sockfd: Int32; buf: Pointer; len, flags: Int32; addr: Pointer; ref addrlen: Int32): Int32' + LineEnding +
    'func fpSend(sockfd: Int32; buf: Pointer; len, flags: Int32): Int32' + LineEnding +
    'func fpSendTo(sockfd: Int32; buf: Pointer; len, flags: Int32; addr: Pointer; addrlen: Int32): Int32' + LineEnding +
    'func fpClose(sockfd: Int32): Int32' + LineEnding +
    'func fpSetSockOpt(sockfd, level, optname: Int32; optval: Pointer; optlen: Int32): Int32' + LineEnding +
    'func fpGetSockOpt(sockfd, level, optname: Int32; optval: Pointer; ref optlen: Int32): Int32' + LineEnding +
    'func fpSelect(nfds: Int32; readfds, writefds, exceptfds: Pointer; timeout: Pointer): Int32' + LineEnding +
    'func fpShutdown(sockfd, how: Int32): Int32' + LineEnding +

    // --- Byte order ---
    'func htons(v: UInt16): UInt16' + LineEnding +
    'func htonl(v: UInt32): UInt32' + LineEnding +
    'func ntohs(v: UInt16): UInt16' + LineEnding +
    'func ntohl(v: UInt32): UInt32' + LineEnding +

    // --- Serial ---
    'func SerOpen(device: string): Int32' + LineEnding +
    'func SerClose(handle: Int32)'        + LineEnding +
    'func SerSetParams(handle: Int32; baud, bits: Int32; parity: TSerialParity; stopBits: Int32; flags: Int32)' + LineEnding +
    'func SerRead(handle: Int32; buffer: Pointer; count: Int32): Int32' + LineEnding +
    'func SerWrite(handle: Int32; buffer: Pointer; count: Int32): Int32' + LineEnding +
    'func SerSync(handle: Int32)' + LineEnding +
    'func SerFlushOutput(handle: Int32)' + LineEnding,

    [Bind('fpSocket',        Native('fpSocket')),
     Bind('fpConnect',       Native('fpConnect')),
     Bind('fpBind',          Native('fpBind')),
     Bind('fpListen',        Native('fpListen')),
     Bind('fpAccept',        Native('fpAccept')),
     Bind('fpRecv',          Native('fpRecv')),
     Bind('fpRecvFrom',      Native('fpRecvFrom')),
     Bind('fpSend',          Native('fpSend')),
     Bind('fpSendTo',        Native('fpSendTo')),
     Bind('fpClose',         Native('fpClose')),
     Bind('fpSetSockOpt',    Native('fpSetSockOpt')),
     Bind('fpGetSockOpt',    Native('fpGetSockOpt')),
     Bind('fpSelect',        Native('fpSelect')),
     Bind('fpShutdown',      Native('fpShutdown')),

     Bind('htons',           Native('htons')),
     Bind('htonl',           Native('htonl')),
     Bind('ntohs',           Native('ntohs')),
     Bind('ntohl',           Native('ntohl')),

     Bind('SerOpen',         Native('SerOpen')),
     Bind('SerClose',        Native('SerClose')),
     Bind('SerSetParams',    Native('SerSetParams')),
     Bind('SerRead',         Native('SerRead')),
     Bind('SerWrite',        Native('SerWrite')),
     Bind('SerSync',         Native('SerSync')),
     Bind('SerFlushOutput',  Native('SerFlushOutput'))]
  );
end;


procedure ImportSystemModules(ctx: TCompilerContext);
var
  DocPos: TDocPos;
  oldFileContents: string;
begin
  DocPos := SystemDocPos;

  oldFileContents := ctx.MainFileContents;

  // Critical, everything refcounted needs this
  // This is imported before exception handling exists, it will cause
  // internal kaboom on failure.
  with XTree_ImportUnit.Create('system/internals.xpr', 'system', ctx, DocPos) do 
  try
    Compile(NullResVar, []);
  finally
    Free();
  end;  
  
  // TObject, the root of every class: before any class is declared
  with XTree_ImportUnit.Create('system/object.xpr', '', ctx, DocPos) do
  try
    Compile(NullResVar, []);
  finally
    Free();
  end;

  ctx.AddType('!ClosureOwner', ctx.GetType('TObject'));

  // Everything with exception handling needs this!
  // This uses refcounted classes, so it needs the above!
  with XTree_ImportUnit.Create('system/exception.xpr', '', ctx, DocPos) do
  try
    Compile(NullResVar, []);
  finally
    Free();
  end;

  // generic array helpers (First, Last, Mode, Difference, ...): only what a
  // script calls is ever compiled
  with XTree_ImportUnit.Create('system/arrays.xpr', '', ctx, DocPos) do
  try
    Compile(NullResVar, []);
  finally
    Free();
  end;

  // generic as well: AtomicLoad, AtomicCAS, ...
  with XTree_ImportUnit.Create('system/atomics.xpr', '', ctx, DocPos) do
  try
    Compile(NullResVar, []);
  finally
    Free();
  end;

  ctx.MainFileContents:=oldFileContents;
end;

procedure ImportPascalCompatModules(ctx: TCompilerContext);
var
  DocPos: TDocPos;
  oldFileContents: string;
  oldNoHints: Boolean;
begin
  DocPos := SystemDocPos;

  oldFileContents := ctx.MainFileContents;

  // priority 1, everything refcounted needs this
  // This is imported before exception handling exists, it will cause
  // internal kaboom on failure.
  // the compat unit is the compiler's own code: no hints from it, also when a
  // script overrides a routine it calls
  oldNoHints := ctx.FSettings.NoHints;
  ctx.FSettings.NoHints := True;
  with XTree_ImportUnit.Create('system/pascal.xpr', '', ctx, DocPos) do
  try
    Compile(NullResVar, []);
  finally
    // before Free: inside the with, ctx is the node's own (freed) field
    ctx.FSettings.NoHints := oldNoHints;
    Free();
  end;

  ctx.MainFileContents:=oldFileContents;
end;


end.
