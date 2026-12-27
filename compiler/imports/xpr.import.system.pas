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
  Language exports from Free Pascal.
}
{$I header.inc}

interface

uses
  SysUtils, DateUtils, classes, serial, sockets, StrUtils, xpr.Types, xpr.CompilerContext;

procedure ImportExternalMethods(ctx: TCompilerContext);
procedure ImportSystemModules(ctx: TCompilerContext);
procedure ImportPascalCompatModules(ctx: TCompilerContext; const ForUnit: string = '');

// The name of a native routine or variable of this unit, '' if it is not one
function NativeNameOf(P: Pointer): string;

implementation

uses 
  xpr.Tree, xpr.Utils, xpr.Errors, xpr.Tokenizer, Math, xpr.Objects, xpr.Interpreter, xpr.Bytecode,
  xpr.Vartypes,
  xpr.Parser,
  xpr.ffi, xpr.Cycles, xpr.Waiting, xpr.MainThread,
  xpr.libffi, DynLibs
  {$IFDEF UNIX},BaseUnix{$ENDIF};

const
  SystemDocPos:TDocPos = (Document:'__system__'; Line:0; Column:0);

// What the natives need to know about the program that calls them
function ProgramClasses(): PVMTList;
var Interp, BC: Pointer;
begin
  Result := nil;
  XprGetCurrentContext(Interp, BC);
  if BC <> nil then Result := @PBytecode(BC)^.ClassVMTs;
end;

procedure WriteProgramText(const Text: string);
var
  Current, BC: Pointer;
  Interp: ^TInterpreter;
begin
  XprGetCurrentContext(Current, BC);
  Interp := Current;
  Interp^.WriteOutput(Text, False);
end;

{$I xpr.inc.import.system.inc}
{$I xpr.inc.import.sort.inc}
{$I xpr.inc.import.atomic.inc}
{$I xpr.inc.import.names.inc}

function NativeNameOf(P: Pointer): string;
var i: Int32;
begin
  for i := 0 to High(NATIVES) do
    if NATIVES[i].Ptr = P then Exit(NATIVES[i].Name);
  Result := '';
end;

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
    AddInterlocked('', T, @_InterlockedIncrement32, @_InterlockedDecrement32, @_InterlockedExchange32,
      @_InterlockedExchangeAdd32, @_InterlockedCompareExchange32);
  end;

  procedure AddInterlocked64(const Suffix, T: string);
  begin
    AddInterlocked(Suffix, T, @_InterlockedIncrement64, @_InterlockedDecrement64, @_InterlockedExchange64,
      @_InterlockedExchangeAdd64, @_InterlockedCompareExchange64);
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
    [Bind('__atomic_load',     @_AtomicLoad),
     Bind('__atomic_exchange', @_AtomicExchange),
     Bind('__atomic_cas',      @_AtomicCAS),
     BindOverload('AtomicAdd', @_AtomicAdd32, [ctx.GetType('Int32'),  ctx.GetType('Int32')]),
     BindOverload('AtomicAdd', @_AtomicAdd32, [ctx.GetType('UInt32'), ctx.GetType('UInt32')]),
     BindOverload('AtomicAdd', @_AtomicAdd64, [ctx.GetType('Int64'),  ctx.GetType('Int64')]),
     BindOverload('AtomicAdd', @_AtomicAdd64, [ctx.GetType('UInt64'), ctx.GetType('UInt64')])]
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
    'func __object_mark_destroyed(p: pointer): pointer'          + LineEnding +
    'func __object_finish(p: pointer): pointer'                  + LineEnding +
    'func __astring_setlength(ref s:ansistring; sz:sizeint)'     + LineEnding +
    'func __ustring_setlength(ref s:unicodestring; sz:sizeint)'  + LineEnding +
    'func __astring_refcount(ref p: ansistring): sizeint'        + LineEnding +
    'func __ustring_refcount(ref p: unicodestring): sizeint'     + LineEnding +
    'func __class_name_of(p: pointer): string'                   + LineEnding +
    'func __class_ref_of(p: pointer): pointer'                   + LineEnding +
    'func __class_ref_name(c: pointer): string'                  + LineEnding +
    'func __class_ref_parent(c: pointer): pointer'               + LineEnding +
    'func __class_ref_inherits(c, other: pointer): bool'         + LineEnding +
    'func __class_ref_size(c: pointer): int'                     + LineEnding +
    'func __class_ref_guid(c: pointer): string'                  + LineEnding +
    'func __class_is(p, c: pointer): bool'                       + LineEnding +
    'func __class_new(c: pointer): pointer'                      + LineEnding +
    'func __class_has_init(c: pointer): bool'                    + LineEnding +
    'func __class_has_guid(p: pointer; guid: string): bool'      + LineEnding,
    [Bind('__atomic_inc_ref',     @_AtomicIncRef),
     Bind('__atomic_dec_ref',     @_AtomicDecRef),
     Bind('__array_setlength_raw', @_ArraySetLengthRaw),
     Bind('__out_of_memory',      @_OutOfMemory),
     Bind('__object_release',     @_ObjectRelease),
     Bind('__object_free_body',   @_ObjectFreeBody),
     Bind('__object_mark_destroyed', @_ObjectMarkDestroyed),
     Bind('__object_finish',      @_ObjectFinish),
     Bind('__astring_setlength',  @_AnsiSetLength),
     Bind('__ustring_setlength',  @_UnicodeSetLength),
     Bind('__astring_refcount',   @_Ansirefcount),
     Bind('__ustring_refcount',   @_UnicodeRefcount),
     Bind('__class_name_of',      @_ClassNameOf),
     Bind('__class_ref_of',       @_ClassRefOf),
     Bind('__class_ref_name',     @_ClassRefName),
     Bind('__class_ref_parent',   @_ClassRefParent),
     Bind('__class_ref_inherits', @_ClassRefInherits),
     Bind('__class_ref_size',     @_ClassRefSize),
     Bind('__class_ref_guid',     @_ClassRefGUID),
     Bind('__class_is',           @_ClassIs),
     Bind('__class_new',          @_ClassNew),
     Bind('__class_has_init',     @_ClassHasInit),
     Bind('__class_has_guid',     @_ClassHasGUID)]
  );

  ctx.ParseNativeDecls(
    'func FreeMem(ref p: pointer)'                               + LineEnding +
    'func ReAllocMem(ref p: pointer; ref sz:sizeint): pointer'   + LineEnding +
    'func AllocMem(sz:sizeint): pointer'                         + LineEnding +
    'func GetMem(sz:sizeint): pointer'                           + LineEnding +
    'func FillByte(p:pointer; sz:sizeint; v:int8)'               + LineEnding +
    'func Memmove(src, dst:pointer; sz:sizeint)'                 + LineEnding +
    'func GetMemoryManager(): TMemoryManager'                    + LineEnding,
    [Bind('FreeMem',    @_FreeMem),
     Bind('ReAllocMem', @_ReallocMem),
     Bind('AllocMem',   @_AllocMem),
     Bind('GetMem',     @_GetMem),
     Bind('FillByte',   @_FillByte),
     Bind('Memmove',    @_Move),
     Bind('GetMemoryManager', @_GetMemoryManager)]
  );

  {$IFNDEF EXPRESS} // compiled by Express they are bytecode
  XprSetJITCallable([@_AtomicIncRef, @_AtomicDecRef, @_ArraySetLengthRaw,
    @_AnsiSetLength, @_UnicodeSetLength, @_AnsiRefcount, @_UnicodeRefcount,
    @_FreeMem, @_ReallocMem, @_AllocMem, @_GetMem, @_FillByte, @_Move,
    @_AtomicAdd32, @_AtomicAdd64, @_AtomicLoad, @_AtomicExchange, @_AtomicCAS,
    @_InterlockedIncrement32, @_InterlockedDecrement32, @_InterlockedExchange32,
    @_InterlockedExchangeAdd32, @_InterlockedCompareExchange32,
    @_InterlockedIncrement64, @_InterlockedDecrement64, @_InterlockedExchange64,
    @_InterlockedExchangeAdd64, @_InterlockedCompareExchange64]);
  XprSetCasts([@_Ord, @_Chr]);
  {$ENDIF}

  // pascal compatible wrapper using generics
  ctx.ParseNativeDecls(
    'func Move<T,U>(ref left:T; ref right:U; Size:SizeInt)' + LineEnding +
    '  system::MemMove(system::Addr(left), system::Addr(right), size);' + LineEnding,[]
  );

  ctx.ParseNativeDecls(
    'func __MergeSort(base: Pointer; count, size: Int; cmp: Pointer)',
    [Bind('__MergeSort', @_ExpressMergeSort)]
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

    [Bind('GetTickCount',   @_GetTickCount),
     Bind('MarkTime',       @_MarkTime),
     Bind('UnixTime',       @_UnixTime),
     Bind('Now',            @_Now),
     Bind('Date',           @_Date),
     Bind('Time',           @_Time),
     Bind('EncodeDate',     @_EncodeDate),
     Bind('EncodeTime',     @_EncodeTime),
     Bind('DecodeDate',     @_DecodeDate),
     Bind('DecodeTime',     @_DecodeTime),
     Bind('DateTimeToUnix', @_DateTimeToUnix),
     Bind('UnixToDateTime', @_UnixToDateTime),
     Bind('FormatDateTime', @_FormatDateTime),
     Bind('Sleep',          @_Sleep)]
  );

  // --- Random ------------------
  ctx.ParseNativeDecls(
    'var RandSeed: Int32' + LineEnding +
    'func RandInt(min, max: Int64): Int64' + LineEnding +
    'func Random(min, max: Int64): Int64' + LineEnding +
    'func Random(): Double' + LineEnding,

    [Bind('RandSeed',  @RandSeed),
     Bind('RandInt',   @_RandInt),
     BindOverload('Random', @_RandInt,     [tInt64,   tInt64]),
     BindOverload('Random', @_RandomFloat, [])]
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

    [Bind('Sin',        @_Sin),
     Bind('Cos',        @_Cos),
     Bind('Tan',        @_Tan),
     Bind('ArcTan',     @_ArcTan),
     Bind('ArcSin',     @_ArcSin),
     Bind('ArcCos',     @_ArcCos),
     Bind('ArcTan2',    @_ArcTan2),
     Bind('Sqrt',       @_Sqrt),
     Bind('Ln',         @_Ln),
     Bind('Exp',        @_Exp),
     Bind('Frac',       @_Frac),
     Bind('Power',      @_Power),
     Bind('Trunc',      @_Trunc),
     Bind('Floor',      @_Floor),
     Bind('Ceil',       @_Ceil),

     BindOverload('Round', @_Round,    [tFloat64]),
     BindOverload('Round', @_RoundTo,  [tFloat64, tInt64])]
     //BindOverload('Abs',   @_AbsInt,   [tInt64]),
     //BindOverload('Abs',   @_AbsFloat, [tFloat64]),
     //BindOverload('Min',   @_MinInt,   [tInt64, tInt64]),
     //BindOverload('Max',   @_MaxInt,   [tInt64, tInt64]),
  );


  // --- Text output helpers (used by XTree_Write) -
  ctx.ParseNativeDecls(
    'func __WriteNoLn(s: String)' + LineEnding +
    'func __PadLeft(s: String; width: Int64): String' + LineEnding +
    'func __FormatFixed(x: Double; width, decimals: Int64): String' + LineEnding +
    'func __StrCompare(a, b: String): Int64' + LineEnding,
    [Bind('__WriteNoLn',   @_WriteNoLn),
     Bind('__StrCompare',  @_StrCompare),
     Bind('__PadLeft',     @_PadLeft),
     Bind('__FormatFixed', @_FormatFixed)]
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
    'func AppendFile(path, content: String): Bool' + LineEnding,
    [Bind('FileExists',      @_FileExists),
     Bind('DirectoryExists', @_DirectoryExists),
     Bind('DeleteFile',      @_DeleteFile),
     Bind('ExtractFilePath', @_ExtractFilePath),
     Bind('ExtractFileName', @_ExtractFileName),
     Bind('ExtractFileExt',  @_ExtractFileExt),
     Bind('GetFileSize',     @_GetFileSize),
     Bind('ReadFile',        @_ReadFile),
     Bind('WriteFile',       @_WriteFile),
     Bind('AppendFile',      @_AppendFile)]
  );

  // --- What system/rtl is made of ---
  ctx.ParseNativeDecls(
    'func __FloatToStrF(v: Double; fmt, precision, digits: Int64): String' + LineEnding +
    'func __FileOpen(name: String; mode: Int64): Int64' + LineEnding +
    'func __FileCreate(name: String): Int64' + LineEnding +
    'func __FileRead(handle: Int64; buffer: Pointer; count: Int64): Int64' + LineEnding +
    'func __FileWrite(handle: Int64; buffer: Pointer; count: Int64): Int64' + LineEnding +
    'func __FileSeek(handle, offset, origin: Int64): Int64' + LineEnding +
    'func __FileClose(handle: Int64)' + LineEnding +
    'func __StdHandle(which: Int64): Int64' + LineEnding +
    'func __FileTruncate(handle, size: Int64): Bool' + LineEnding +
    'func __RenameFile(old, new_: String): Bool' + LineEnding +
    'func __CreateDir(path: String): Bool' + LineEnding +
    'func __RemoveDir(path: String): Bool' + LineEnding +
    'func __GetCurrentDir(): String' + LineEnding +
    'func __SetCurrentDir(path: String): Bool' + LineEnding +
    'func __FileAge(path: String): Int64' + LineEnding +
    'func __FileSetDate(path: String; age: Int64): Int64' + LineEnding +
    'func __FileDateToDateTime(age: Int64): Double' + LineEnding +
    'func __DateTimeToFileDate(d: Double): Int64' + LineEnding +
    'func __ListDir(mask: String): String' + LineEnding +
    'func __GetEnv(name: String): String' + LineEnding +
    'func __ArgCount(): Int64' + LineEnding +
    'func __Arg(index: Int64): String' + LineEnding +
    'func __GetProcessID(): Int64' + LineEnding +
    'func __GetLastOSError(): Int64' + LineEnding +
    'func __SysErrorMessage(code: Int64): String' + LineEnding +
    'func __LocalTimeOffset(): Int64' + LineEnding +
    'func __ToWide(s: String): UnicodeString' + LineEnding +
    'func __ToUTF8(s: UnicodeString): String' + LineEnding +
    'func __WideAdd(a, b: UnicodeString): UnicodeString' + LineEnding +
    'func __WideCompare(a, b: UnicodeString): Int64' + LineEnding +
    'func __EnvCount(): Int64' + LineEnding +
    'func __EnvString(index: Int64): String' + LineEnding +
    'func __Execute(path, args: String): Int64' + LineEnding +
    'func __DiskFree(drive: Int64): Int64' + LineEnding +
    'func __DiskSize(drive: Int64): Int64' + LineEnding +
    'func __FileSetAttr(path: String; attr: Int64): Int64' + LineEnding +
    'func __ReadLink(path: String): String' + LineEnding,
    [Bind('__FloatToStrF', @_FloatToStrF),
     Bind('__FileOpen', @_FileOpen),
     Bind('__FileCreate', @_FileCreate),
     Bind('__FileRead', @_FileRead),
     Bind('__StdHandle', @_StdHandle),
     Bind('__FileWrite', @_FileWrite),
     Bind('__FileSeek', @_FileSeek),
     Bind('__FileClose', @_FileClose),
     Bind('__FileTruncate', @_FileTruncate),
     Bind('__RenameFile', @_RenameFile),
     Bind('__CreateDir', @_CreateDir),
     Bind('__RemoveDir', @_RemoveDir),
     Bind('__GetCurrentDir', @_GetCurrentDir),
     Bind('__SetCurrentDir', @_SetCurrentDir),
     Bind('__FileAge', @_FileAge),
     Bind('__FileSetDate', @_FileSetDate),
     Bind('__FileDateToDateTime', @_FileDateToDateTime),
     Bind('__DateTimeToFileDate', @_DateTimeToFileDate),
     Bind('__ListDir', @_ListDir),
     Bind('__GetEnv', @_GetEnv),
     Bind('__ArgCount', @_ProgramArgCount),
     Bind('__Arg', @_ProgramArg),
     Bind('__GetProcessID', @_GetProcessID),
     Bind('__GetLastOSError', @_GetLastOSError),
     Bind('__SysErrorMessage', @_SysErrorMessage),
     Bind('__LocalTimeOffset', @_LocalTimeOffset),
     Bind('__ToWide', @_ToWide),
     Bind('__ToUTF8', @_ToUTF8),
     Bind('__WideAdd', @_WideAdd),
     Bind('__WideCompare', @_WideCompare),
     Bind('__EnvCount', @_EnvCount),
     Bind('__EnvString', @_EnvString),
     Bind('__Execute', @_Execute),
     Bind('__DiskFree', @_DiskFree),
     Bind('__DiskSize', @_DiskSize),
     Bind('__FileSetAttr', @_FileSetAttr),
     Bind('__ReadLink', @_ReadLink)]
  );

  // --- String & Type Conversion ---
  ctx.AddExternalFunc(@_IntToStr,   'IntToStr',   [tInt],   [pbCopy], tString);
  ctx.AddExternalFunc(@_UIntToStr,  'UIntToStr',  [ctx.GetType(xtUInt64)], [pbCopy], tString);
  ctx.AddExternalFunc(@_FloatToStr, 'FloatToStr', [tFloat], [pbCopy], tString);
  ctx.AddExternalFunc(@_PtrToStr,   'PtrToStr',   [tPointer], [pbCopy], tString);
  ctx.AddExternalFunc(@_StrToInt,   'StrToInt',   [tString], [pbCopy], tInt);
  ctx.AddExternalFunc(@_IntToHex,   'IntToHex',   [tInt, tInt], [pbCopy, pbCopy], tString);
  ctx.AddExternalFunc(@_StrToIntDef, 'StrToIntDef', [tString, tInt], [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(@_StrToIntDef, 'StrToInt64Def', [tString, tInt], [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(@_StrToInt,   'StrToInt64', [tString], [pbCopy], tInt);
  ctx.AddExternalFunc(@_Halt, 'Halt', [], [], nil);
  ctx.AddExternalFunc(@_StrToIntDef, 'StrToInt',  [tString, tInt], [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(@_StrToFloat, 'StrToFloat', [tString], [pbCopy], tFloat64);
  ctx.AddExternalFunc(@_StrToFloatDef,'StrToFloat',[tString, tFloat64], [pbCopy, pbCopy], tFloat64);
  ctx.AddExternalFunc(@_Ord,        'Ord',        [tChar], [pbCopy], tInt);
  ctx.AddExternalFunc(@_Chr,        'Chr',        [tInt], [pbCopy], tChar);
  ctx.AddExternalFunc(@_Lowercase,  'Lowercase',  [tString], [pbCopy], tString);
  ctx.AddExternalFunc(@_Uppercase,  'Uppercase',  [tString], [pbCopy], tString);
  ctx.AddExternalFunc(@_Capitalize, 'Capitalize', [tString], [pbCopy], tString);

  // Between UTF-8, in a String, and UTF-16, which Windows takes
  ctx.AddExternalMethod(@_ToWide,    'ToUTF16',   tString,  [], [], tUString);
  ctx.AddExternalMethod(@_ToUTF8,    'ToUTF8',    tUString, [], [], tString);
  ctx.AddExternalFunc(@_UTF16ToStr,  'UTF16ToStr', [tPointer, tInt], [pbCopy, pbCopy], tString);

  // Formating
  ctx.AddExternalFunc(@_FormatInt,   'FormatInt',     [tString, tInt], [pbCopy, pbCopy], tString);
  ctx.AddExternalFunc(@_FormatFloat, 'FormatFloat',   [tString, tFloat], [pbCopy, pbCopy], tString);
  ctx.AddExternalFunc(@_FormatStr,   'FormatString',  [tString, tString], [pbCopy, pbCopy], tString);

  // --- Threading ---
  ctx.AddExternalFunc(@_ThreadJoin,    'ThreadJoin',    [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(@_ThreadSuspend, 'ThreadSuspend', [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(@_ThreadResume,  'ThreadResume',  [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(@_ThreadClose,   'ThreadClose',   [tInt], [pbCopy], tUInt32);
  ctx.AddExternalFunc(@_MainThreadRun, '__main_thread_run', [tPointer], [pbCopy], nil);
  ctx.AddExternalFunc(@_SignalSet,     '__signal_set',   [tPointer], [pbCopy], nil);
  ctx.AddExternalFunc(@_SignalReset,   '__signal_reset', [tPointer], [pbCopy], nil);
  ctx.AddExternalFunc(@_SignalWait,    '__signal_wait',  [tPointer, tInt], [pbCopy, pbCopy], tInt32);
  ctx.AddExternalFunc(@_ThreadID,      'GetThreadID',   [], [], tUInt64);

  ctx.AddExternalFunc(@_HandledException, '__HandledException', [], [], ctx.GetType(xtPointer));

  TCS := XType_Pointer.Create(nil);  // opaque pointer
  TCS.Name := 'TCriticalSection';
  ctx.AddType('TCriticalSection', TCS, True);

  ctx.AddExternalMethod(@_CSInit,    'Create',  TCS, [], [], TCS);
  ctx.AddExternalMethod(@_CSDestroy, 'Destroy', TCS, [], [], nil);
  ctx.AddExternalMethod(@_CSLock,    'Lock',    TCS, [], [], nil);
  ctx.AddExternalMethod(@_CSTryLock, 'TryLock', TCS, [], [], ctx.GetType(xtBool));
  ctx.AddExternalMethod(@_CSUnlock,  'Unlock',  TCS, [], [], nil);


  ImportAtomics(ctx);

  // --- FFI / Dynamic Library ---
  ctx.AddExternalFunc(@_LoadLib,        'LoadLib',        [tString],         [pbCopy],         tInt);
  ctx.AddExternalFunc(@_FreeLib,        'FreeLib',        [tInt],            [pbCopy],         nil);
  ctx.AddExternalFunc(@_GetProc,        'GetProc',        [tInt, tString],   [pbCopy, pbCopy], tInt);
  ctx.AddExternalFunc(@_FreeCallback,   'free_callback',  [tPointer],        [pbCopy],         nil);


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
    'func fpGetSockName(sockfd: Int32; addr, addrlen: Pointer): Int32' + LineEnding +
    'func fpGetPeerName(sockfd: Int32; addr, addrlen: Pointer): Int32' + LineEnding +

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

    [Bind('fpSocket',        @_fpSocket),
     Bind('fpConnect',       @_fpConnect),
     Bind('fpBind',          @_fpBind),
     Bind('fpListen',        @_fpListen),
     Bind('fpAccept',        @_fpAccept),
     Bind('fpRecv',          @_fpRecv),
     Bind('fpRecvFrom',      @_fpRecvFrom),
     Bind('fpSend',          @_fpSend),
     Bind('fpSendTo',        @_fpSendTo),
     Bind('fpClose',         @_fpClose),
     Bind('fpSetSockOpt',    @_fpSetSockOpt),
     Bind('fpGetSockOpt',    @_fpGetSockOpt),
     Bind('fpSelect',        @_fpSelect),
     Bind('fpShutdown',      @_fpShutdown),
     Bind('fpGetSockName',   @_fpGetSockName),
     Bind('fpGetPeerName',   @_fpGetPeerName),

     Bind('htons',           @_htons),
     Bind('htonl',           @_htonl),
     Bind('ntohs',           @_ntohs),
     Bind('ntohl',           @_ntohl),

     Bind('SerOpen',         @_SerOpen),
     Bind('SerClose',        @_SerClose),
     Bind('SerSetParams',    @_SerSetParams),
     Bind('SerRead',         @_SerRead),
     Bind('SerWrite',        @_SerWrite),
     Bind('SerSync',         @_SerSync),
     Bind('SerFlushOutput',  @_SerFlushOutput)]
  );
end;


procedure ImportSystemModules(ctx: TCompilerContext);
var
  DocPos: TDocPos;
  oldFileContents: string;
  oldJIT: Int8;
begin
  DocPos := SystemDocPos;

  oldFileContents := ctx.MainFileContents;

  // Critical, everything refcounted needs this
  // This is imported before exception handling exists, it will cause
  // internal kaboom on failure.
  oldJIT := ctx.FSettings.JIT;
  ctx.FSettings.JIT := JIT_AUTO;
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
    // before Free: inside the with, ctx is the node's own (freed) field
    ctx.FSettings.JIT := oldJIT;
    Free();
  end;

  ctx.MainFileContents:=oldFileContents;
end;

// What all Pascal source has without a `uses`. ForUnit is the file that needs
// it, where the program itself is Express: a Pascal unit or one of system/rtl.
// (It is one of these modules too, that needs the ones before it.)
procedure ImportPascalCompatModules(ctx: TCompilerContext; const ForUnit: string = '');
const
  PASCAL_MODULES: array[0..4] of string = (
    'system/pascal.xpr',     // names and routines FPC's System unit has
    'system/pascalsys.xpr',  // the rest of them: files, bits, memory
    'system/interfaces.pas', // TGUID, IInterface, TInterfacedObject
    'system/variant.pas',    // Variant, and TVarRec: what an `array of const` is made of
    'system/format.xpr');    // Format, as the units and a Variant need it
var
  i, Count: Int32;
  Module: XTree_ImportUnit;
  DocPos: TDocPos;
  oldFileContents, FileName: string;
  Settings: TCompilerSettings;
  oldSystem: Boolean;
begin
  Count := Length(PASCAL_MODULES);
  FileName := StringReplace(ForUnit, '\', '/', [rfReplaceAll]);
  for i := High(PASCAL_MODULES) downto 0 do
    if FileName.EndsWith(PASCAL_MODULES[i], True) then Count := i;

  DocPos := SystemDocPos;
  oldFileContents := ctx.MainFileContents;
  oldSystem := ctx.SystemDecl;
  Settings  := ctx.FSettings;
  ctx.SystemDecl := True;
  ctx.FNamespaceStack.Add(''); // for all to see, whatever unit asked
  if ForUnit = '' then ctx.SpareFrom := Length(ctx.Units);
  try
    for i := 0 to Count - 1 do
    begin
      // the modules are the compiler's own code: no hints from them, also when
      // a script overrides a routine they call
      ctx.FSettings := Settings;
      ctx.FSettings.NoHints := True;
      ctx.FSettings.JIT := JIT_AUTO;
      ctx.FSettings.OneBasedStrings := False;
      Module := XTree_ImportUnit.Create(PASCAL_MODULES[i], '', ctx, DocPos);
      try
        Module.Compile(NullResVar, []);
      finally
        Module.Free();
      end;
    end;
    if ForUnit = '' then ctx.SpareTo := High(ctx.Units);
  finally
    ctx.FNamespaceStack.Pop();
    ctx.FSettings  := Settings; // a module's directives are its own
    ctx.SystemDecl := oldSystem;
  end;
  ctx.MainFileContents := oldFileContents;
end;

initialization
  OnNeedPascal := @ImportPascalCompatModules;
  InitCriticalSection(AtomicLock);

end.
