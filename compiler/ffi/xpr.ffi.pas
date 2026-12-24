unit xpr.ffi;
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
  Foreign Function Interface for Express.

  Two directions:
    Import  - call a native C function from script via @native annotation
    Export  - give a script lambda to native code as a callback pointer

  Callback design:
    Two ways to one: create_callback, freed by the script, and a function with
    a calling convention where a native pointer is wanted. That one has a single
    callback (XprSharedCallback), which is freed with the script.

    Each closure gets a dedicated TInterpreter (via NewForThread) plus a
    pre-built FFI CIF. ScanPrologue reads the bytecode prologue once at
    creation time and records the exact frame slot for each argument,
    result pointer, and captured variable. ExpressCallbackBinder then writes
    directly into those slots and jumps past the prologue, skipping all
    icNEWFRAME / icPOP / icPOPH dispatch overhead on every call.

  Thread safety:
    A single closure must not be called concurrently from multiple threads.
    Multiple distinct closures are safe - each has independent state.

  Context:
    Call XprSetCurrentContext before running any script that creates callbacks.

  Merger with the x64 JIT - disabled with xpr_NoFFIJIT:
    Extended reasoning about opcode, where JITed function-bodies gets pointed to
    directly by libffi. There is still a lot of overhead, and may be unsafe.
    Experimental feature.
}
{$I header.inc}
{$hints off}

interface

uses
  SysUtils,
  {$IFDEF WINDOWS}Windows,{$ELSE}dynlibs,{$ENDIF}
  xpr.Types,
  xpr.Bytecode,
  xpr.Interpreter,
  xpr.Vartypes,
  xpr.libffi,
  xpr.nativecall;

// -- Context -------------------------------------------------------------------

procedure XprSetCurrentContext(var Interp: TInterpreter; var BC: TBytecode);
procedure XprGetCurrentContext(out Interp: Pointer; out BC: Pointer);
procedure XprRestoreCurrentContext(Interp, BC: Pointer);
// Sets them and gives those there were
procedure XprSwapCurrentContext(var Interp, BC: Pointer);
procedure XprClearCurrentContext();

// -- Type mapping --------------------------------------------------------------

function XprTypeToFFIType(T: EExpressBaseType): PFFIType;

// -- Import --------------------------------------------------------------------

type
  // How an argument gets into its slot: as the address on the ArgStack, or
  // from there and widened to the whole slot
  EArgLoad = (alAddress, al64, alInt32, alUInt32, alInt16, alUInt16, alInt8, alUInt8);
  TNativeArg = record
    Load: EArgLoad;
    Slot: Byte;
  end;

  TXprNativeImport = record
    Func:            Pointer;
    Cif:             TFFICif;
    // ArgCount = total CIF arg count (= ExpressArgCount + 1 when FPCResult).
    // ExpressArgCount = number of args actually on the Express ArgStack.
    ArgCount:        Int32;
    ExpressArgCount: Int32;
    // ArgTypes[0..ArgCount-1].  Sized to 65: slot 0 may be FPCResult hidden ptr.
    ArgTypes:        array[0..64] of PFFIType;
    RetType:         PFFIType;
    HasReturn:       Boolean;
    // When True the return type is a FPC managed type (AnsiString / UnicodeString /
    // dynamic array).  FPC exports those with a hidden first parameter (a pointer to
    // the caller's result slot) and a void C-level return, rather than returning via
    // a register.  XprCallImport prepends that pointer automatically.
    FPCResult:       Boolean;
    // ffi_call writes a whole register for an integer result shorter than one:
    // its size then, else 0
    ShortResult:     Int32;
    // IsRef[i] - true when Express param i is pbRef.
    // The CIF entry is ffi_type_pointer; XprCallImport supplies an extra indirection
    // layer so ffi_call passes &(address-of-original) rather than (address-of-original).
    IsRef:           array[0..63] of Boolean;
    // How to call it without libffi, see PlanNativeCall
    Planned:         Boolean;
    StackSlots:      Int32;
    FloatSlots:      Int32;
    RetSize:         Int32;   // 0: none, or it goes to the address in slot 0
    RetFloat:        Boolean;
    Args:            array[0..MAX_NATIVE_SLOTS - 1] of TNativeArg;
  end;
  PXprNativeImport = ^TXprNativeImport;

function XprResolveImport(
  out   Import:   TXprNativeImport;
  const Lib:      string;
  const Sym:      string;
        FuncType: XType_Method;
        ABI:      TFFIABI = FFI_DEFAULT_ABI): Boolean;

procedure XprCallImport(
  var Interp: TInterpreter;
  var Import: TXprNativeImport);

procedure XprCallDynamicImport(
  var Interp: TInterpreter;
  var Import: TXprNativeImport);

// -- Export --------------------------------------------------------------------

type
  PXprClosureData = ^TXprClosureData;
  TXprClosureData = record
    Interp:         ^TInterpreter;
    BC:             ^TBytecode;
    FuncEntry:      Int32;
    Cif:            TFFICif;
    ArgCount:       Int32;
    ArgSizes:       array[0..63] of Int32;
    ArgTypes:       array[0..63] of EExpressBaseType;
    ArgIsRef:       array[0..63] of Boolean;  // true = pbRef param -> pointer-sized slot
    RetSize:        Int32;
    RetType:        EExpressBaseType;
    HasReturn:      Boolean;
    FFIClosure:     PFFIClosure;
    FFIFuncPtr:     Pointer;
    FFIArgTypes:    array[0..63] of PFFIType;
    // Captured outer variable refs
    CaptureCount:   Int32;
    CaptureRefs:    array[0..63] of Pointer;
    // Precomputed frame layout (filled by ScanPrologue)
    FrameSize:      Int32;
    Zero1, Zero2:   Int64;   // the frame's parts to zero, see InitFrame
    BodyEntry:      Int32;              // first instruction after prologue
    ArgOffsets:     array[0..63] of Int32;
    RetOffset:      Int32;
    CaptureOffsets: array[0..63] of Int32;

    {$IFNDEF xpr_NoFFIJIT}
    IsJITDirect: Boolean;  // True when body is one complete bcJIT block
    JitBodyPtr:  Pointer;  // The native code pointer from bcJIT.Args[4]
    JitPC:       Int32;    // index of that bcJIT, for resuming after a bail-out
    {$ENDIF}
    // Serializes runs on the closure's interpreter (recursive: a callback
    // may re-enter itself through native code on the same thread).
    Lock:        TRTLCriticalSection;
    Shared:      Boolean;  // see XprSharedCallback
    ABI:         TFFIABI;
  end;

  TXprCallbackTypeInfo = packed record
    ArgCount:  Int32;
    RetSize:   Int32;
    HasReturn: Boolean;
    RetType:   EExpressBaseType;
    ArgSizes:  array[0..63] of Int32;
    ArgTypes:  array[0..63] of EExpressBaseType;
    ABI:       TFFIABI;
    Shared:    Boolean;  // the one callback of a function, see XprSharedCallback
  end;
  PXprCallbackTypeInfo = ^TXprCallbackTypeInfo;

  TCallBackbinder = procedure(
    var Cif:      TFFICif;
        Ret:      Pointer;
        Args:     PPointerArray;
        UserData: Pointer); cdecl;


  function XprCreateClosureFromTypeInfo(
    Lambda:    Pointer;
    TypeInfo:  PXprCallbackTypeInfo): PXprClosureData;

function XprCreateClosure(
  var   MainInterp: TInterpreter;
  var   BC:         TBytecode;
        FuncEntry:  Int32;
        FuncType:   XType_Method;
        ABI:        TFFIABI = FFI_DEFAULT_ABI): PXprClosureData;

function XprCreateClosureFromRaw(
  FuncEntry: PtrInt;
  FuncType:  XType_Method;
  ABI:       TFFIABI = FFI_DEFAULT_ABI): PXprClosureData;

procedure XprFreeClosure(var Closure: PXprClosureData);

procedure XprRegisterClosure(Closure: PXprClosureData);
procedure XprUnregisterAndFreeClosure(FuncPtr: Pointer);

// The native pointer to the function at FuncEntry, which has a calling
// convention: made the first time, the same one after that. nil for nil.
function XprSharedCallback(FuncEntry: PtrInt; TypeInfo: PXprCallbackTypeInfo): Pointer;

// Frees those of a script, given by its bytecode
procedure XprFreeSharedCallbacks(BC: Pointer);

{$IFDEF EXPRESS}{$callbacks on}{$ENDIF} // C calls it
procedure ExpressCallbackBinder(
  var Cif:      TFFICif;
      Ret:      Pointer;
      Args:     PPointerArray;
      UserData: Pointer); cdecl;
{$IFDEF EXPRESS}{$callbacks off}{$ENDIF}

function XprBuildImport(
  out   Import:   TXprNativeImport;
        Func:     Pointer;
        FuncType: XType_Method;
        ABI:      TFFIABI): Boolean;

function XprBuildImportCIF(
  out   Import:   TXprNativeImport;
        FuncType: XType_Method;
        ABI:      TFFIABI): Boolean;

// A routine of a host's or its plugins', written in Pascal or C: with records
// by value, and const ones as FPC passes them. Consts has a 1 for each
// parameter that is const (Self not counted), else 0. Structs, when not nil,
// has to live as long as Import; free it with FreeMem. False when it cannot be
// called: a record by value with fields that are not aligned, on x64 Linux.
function XprBuildHostImport(
  out   Import:   TXprNativeImport;
        Func:     Pointer;
        FuncType: XType_Method;
        ABI:      TFFIABI;
  const Consts:   string;
  out   Structs:  Pointer): Boolean;

{$IFNDEF xpr_NoFFIJIT}
function TryLinkJITBody(Data: PXprClosureData; var BC: TBytecode): Boolean;
procedure JitDirectBinder(var Cif: TFFICif; Ret: Pointer; Args: PPointerArray; UserData: Pointer); cdecl;
{$ENDIF}

procedure ScanPrologue(Data: PXprClosureData; var BC: TBytecode);


implementation

uses
  Math, xpr.Tokenizer, xpr.Utils, xpr.CompilerContext,
  JIT_x64_ffi;

// -- Context -------------------------------------------------------------------

// Per thread: each thread's RunSafe sets its own interpreter, so a thread
// never sees (or races on) another thread's interpreter, and a finished
// thread's freed interpreter is never used. Threadvars start out nil.
threadvar
  GCurrent: record // one threadvar: to find it takes a call
    Interp: ^TInterpreter;
    BC:     ^TBytecode;
  end;

procedure XprSetCurrentContext(var Interp: TInterpreter; var BC: TBytecode);
begin
  GCurrent.Interp := @Interp;
  GCurrent.BC          := @BC;
end;

procedure XprGetCurrentContext(out Interp: Pointer; out BC: Pointer);
begin
  Interp := GCurrent.Interp;
  BC     := GCurrent.BC;
end;

procedure XprRestoreCurrentContext(Interp, BC: Pointer);
begin
  GCurrent.Interp := Interp;
  GCurrent.BC          := BC;
end;

procedure XprSwapCurrentContext(var Interp, BC: Pointer);
var
  P: ^Pointer;
  OldInterp, OldBC: Pointer;
begin
  P := Pointer(@GCurrent);
  OldInterp := P[0];
  OldBC     := P[1];
  P[0] := Interp;
  P[1] := BC;
  Interp := OldInterp;
  BC     := OldBC;
end;

procedure XprClearCurrentContext();
begin
  GCurrent.Interp := nil;
  GCurrent.BC          := nil;
end;

// -- Closure registry ----------------------------------------------------------

var
  GClosures:     array of PXprClosureData;
  GClosureCount: Int32 = 0;
  GClosureLock:  TRTLCriticalSection; // script threads make and free them too

procedure XprRegisterClosure(Closure: PXprClosureData);
begin
  EnterCriticalSection(GClosureLock);
  try
    if GClosureCount >= Length(GClosures) then
      SetLength(GClosures, Max(8, Length(GClosures) * 2));
    GClosures[GClosureCount] := Closure;
    Inc(GClosureCount);
  finally
    LeaveCriticalSection(GClosureLock);
  end;
end;

// Call with GClosureLock held
procedure FreeRegisteredClosure(Index: Int32);
begin
  XprFreeClosure(GClosures[Index]);
  GClosures[Index] := GClosures[GClosureCount - 1];
  Dec(GClosureCount);
end;

procedure XprUnregisterAndFreeClosure(FuncPtr: Pointer);
var i: Int32;
begin
  EnterCriticalSection(GClosureLock);
  try
    for i := 0 to GClosureCount - 1 do
      if GClosures[i]^.FFIFuncPtr = FuncPtr then
      begin
        // a shared one may be in use elsewhere: it goes with the script
        if not GClosures[i]^.Shared then FreeRegisteredClosure(i);
        Exit;
      end;
  finally
    LeaveCriticalSection(GClosureLock);
  end;
end;

procedure XprFreeSharedCallbacks(BC: Pointer);
var i: Int32;
begin
  EnterCriticalSection(GClosureLock);
  try
    for i := GClosureCount - 1 downto 0 do
      if GClosures[i]^.Shared and (Pointer(GClosures[i]^.BC) = BC) then
        FreeRegisteredClosure(i);
  finally
    LeaveCriticalSection(GClosureLock);
  end;
end;

function XprSharedCallback(FuncEntry: PtrInt; TypeInfo: PXprCallbackTypeInfo): Pointer;
var
  i: Int32;
  Data: PXprClosureData;
  // as a closure record: the entry, and no captures
  Lambda: record
    Entry: PtrInt;
    Count: SizeInt;
    Refs:  Pointer;
  end;
begin
  if FuncEntry = 0 then Exit(nil);
  if not FFILoaded() then
    raise Exception.Create('FFI module is not loaded!');

  // an imported function (NOOP, NEWFRAME, FFICALL): its own address
  if (FuncEntry + 2 <= GCurrent.BC^.Code.High) and (GCurrent.BC^.Code.Data[FuncEntry + 2].Code = bcFFICALL) then
    Exit(PXprNativeImport(GCurrent.BC^.Code.Data[FuncEntry + 2].Args[0].Data.Addr)^.Func);

  EnterCriticalSection(GClosureLock);
  try
    for i := 0 to GClosureCount - 1 do
    begin
      Data := GClosures[i];
      if Data^.Shared and (Data^.FuncEntry = FuncEntry) and (Data^.ABI = TypeInfo^.ABI) and
         (Pointer(Data^.BC) = Pointer(GCurrent.BC)) then
        Exit(Data^.FFIFuncPtr);
    end;

    Lambda.Entry := FuncEntry;
    Lambda.Count := 0;
    Lambda.Refs  := nil;
    Data := XprCreateClosureFromTypeInfo(@Lambda, TypeInfo);
    if Data = nil then
      raise Exception.Create('Could not make a native callback for a function');
    Data^.Shared := True;
    Data^.ABI    := TypeInfo^.ABI;
    XprRegisterClosure(Data);
    Result := Data^.FFIFuncPtr;
  finally
    LeaveCriticalSection(GClosureLock);
  end;
end;

// -- Type mapping --------------------------------------------------------------

function XprTypeToFFIType(T: EExpressBaseType): PFFIType;
begin
  case T of
    xtInt8:           Result := @ffi_type_sint8;
    xtUInt8:          Result := @ffi_type_uint8;
    xtInt16:          Result := @ffi_type_sint16;
    xtUInt16:         Result := @ffi_type_uint16;
    xtInt32:          Result := @ffi_type_sint32;
    xtUInt32:         Result := @ffi_type_uint32;
    xtInt64:          Result := @ffi_type_sint64;
    xtUInt64:         Result := @ffi_type_uint64;
    xtSingle:         Result := @ffi_type_float;
    xtDouble:         Result := @ffi_type_double;
    xtBool:           Result := @ffi_type_uint8;
    xtAnsiChar:       Result := @ffi_type_uint8;
    xtUnicodeChar:    Result := @ffi_type_uint16;
    xtAnsiString,
    xtUnicodeString,
    xtArray,
    xtClass,
    xtRecord,
    xtPointer,
    xtMethod,
    xtExternalMethod: Result := @ffi_type_pointer;
  else
    Result := @ffi_type_void;
  end;
end;

// -- Import -------------------------------------------------------------------

// Works out how to call it without libffi. Planned stays False when that cannot
// be done: for a record by value or on another processor.
procedure PlanNativeCall(var Import: TXprNativeImport; FuncType: XType_Method; ABI: TFFIABI);
{$IFNDEF xpr_NoNativeCall}
var
  i, Ints, Floats, First: Int32;
  T: PFFIType;
  IsFloat: Boolean;
begin
  Import.Planned := False;
  First := Ord(Import.FPCResult);
  if (Import.ArgCount > MAX_NATIVE_SLOTS) or (ABI <> FFI_DEFAULT_ABI) then Exit;

  Ints   := First;
  Floats := 0;
  Import.StackSlots := 0;
  for i := First to Import.ArgCount - 1 do
  begin
    T := Import.ArgTypes[i];
    with Import.Args[i - First] do
    begin
      IsFloat := (T = @ffi_type_float) or (T = @ffi_type_double);
      if Import.IsRef[i - First] then Load := alAddress
      else if (T = @ffi_type_pointer) or (T = @ffi_type_sint64) or (T = @ffi_type_uint64) or (T = @ffi_type_double) then Load := al64
      else if (T = @ffi_type_uint32) or (T = @ffi_type_float) then Load := alUInt32
      else if T = @ffi_type_sint32 then Load := alInt32
      else if T = @ffi_type_sint16 then Load := alInt16
      else if T = @ffi_type_uint16 then Load := alUInt16
      else if T = @ffi_type_sint8  then Load := alInt8
      else if T = @ffi_type_uint8  then Load := alUInt8
      else Exit;

      {$IFDEF WINDOWS}
      Slot := i;
      Import.StackSlots := Max(0, i + 1 - WIN64_SLOTS);
      {$ELSE}
      if IsFloat and (Floats < SYSV_FLOAT_SLOTS) then
      begin
        Slot := SYSV_INT_SLOTS + Floats;
        Inc(Floats);
      end
      else if not IsFloat and (Ints < SYSV_INT_SLOTS) then
      begin
        Slot := Ints;
        Inc(Ints);
      end else
      begin
        Slot := SYSV_INT_SLOTS + SYSV_FLOAT_SLOTS + Import.StackSlots;
        Inc(Import.StackSlots);
      end;
      {$ENDIF}
    end;
  end;
  Import.FloatSlots := Floats;
  if Import.StackSlots > MAX_STACK_SLOTS then Exit;

  Import.RetSize  := 0;
  Import.RetFloat := False;
  if Import.HasReturn and not Import.FPCResult then
  begin
    T := Import.RetType;
    if (T^._type = Ord(FFI_CTYPE_STRUCT)) or (T = @ffi_type_void) then Exit;
    Import.RetFloat := (T = @ffi_type_float) or (T = @ffi_type_double);
    Import.RetSize  := T^.size;
    if Import.ShortResult > 0 then Import.RetSize := Import.ShortResult;
  end;
  Import.Planned := True;
end;
{$ELSE}
begin
  Import.Planned := False;
end;
{$ENDIF}

// Its types are set
function PrepareImport(var Import: TXprNativeImport; FuncType: XType_Method; ABI: TFFIABI): Boolean;
var
  ArgPtrs: PFFITypeArray;
begin
  Import.ShortResult := 0;
  if Import.HasReturn and not Import.FPCResult and (FuncType.ReturnType.Size() < SizeOf(PtrInt)) and
     not (FuncType.ReturnType.BaseType in [xtSingle, xtDouble]) and
     ((FuncType.ReturnType.BaseType <> xtRecord) or (FuncType.ReturnType is XType_Set)) then
    Import.ShortResult := FuncType.ReturnType.Size();

  if Import.ArgCount > 0 then
    ArgPtrs := PFFITypeArray(@Import.ArgTypes[0])
  else
    ArgPtrs := nil;

  Result := ffi_prep_cif(
    Import.Cif, ABI,
    Import.ArgCount,
    Import.RetType,
    ArgPtrs) = FFI_OK;

  PlanNativeCall(Import, FuncType, ABI);
end;

function XprBuildImport(
  out   Import:   TXprNativeImport;
        Func:     Pointer;
        FuncType: XType_Method;
        ABI:      TFFIABI): Boolean;
var
  i, paramStart, cifI: Int32;
begin
  FillChar(Import, SizeOf(Import), 0);
  Import.Func            := Func;
  Import.ExpressArgCount := FuncType.RealParamcount;
  Import.HasReturn       := (FuncType.ReturnType <> nil) and
                            (FuncType.ReturnType.BaseType <> xtUnknown);

  // -- Detect FPC managed return types ----------------------------------------
  // FPC does weird stuff here:
  // strings / dyn arrays aren't returned normally, it passes a hidden pointer
  // as first arg instead (result goes there, function returns void)
  //
  // also structs:
  // - win64: >8 bytes => hidden pointer
  // - sysv:  >16 bytes => same thing
  //
  // small structs go in registers but libffi can't deal with that properly
  // unless you define ffi_type_struct (not doing that here)
  //
  // workaround: just pass them by ref instead
  Import.FPCResult := Import.HasReturn and
    ((FuncType.ReturnType.BaseType in [xtAnsiString, xtUnicodeString, xtArray]) or
     ((FuncType.ReturnType.BaseType = xtRecord) and
      (FuncType.ReturnType.Size() > {$IFDEF MSWINDOWS}8{$ELSE}16{$ENDIF})));

  // -- Build CIF arg type list ------------------------------------------------
  cifI       := 0;
  paramStart := Length(FuncType.Params) - Import.ExpressArgCount;

  if Import.FPCResult then
  begin
    // Slot 0: hidden result pointer passed before all declared params
    Import.ArgTypes[0] := @ffi_type_pointer;
    cifI := 1;
  end;

  for i := 0 to Import.ExpressArgCount - 1 do
  begin
    // pbRef: C receives a pointer to the value.  ffi_type_pointer + RefStore.
    //
    // pbCopy xtRecord: on x86_64 (both Win64 and System V) structs larger than
    // 8/16 bytes are passed via an implicit pointer anyway, the caller provides
    // the address, the callee reads through it. bcPUSH already leaves &record_slot
    // on the ArgStack, so using the same RefStore indirection as pbRef gives
    // ffi_call the right address to pass as the pointer argument.
    // small records that fit in registers need an ffi_type_struct descriptor
    if (FuncType.Passing[paramStart + i] = pbRef) or
       (FuncType.Params[paramStart + i].BaseType = xtRecord) then
    begin
      Import.IsRef[i]       := True;
      Import.ArgTypes[cifI] := @ffi_type_pointer;
    end else
    begin
      Import.IsRef[i]       := False;
      Import.ArgTypes[cifI] := XprTypeToFFIType(FuncType.Params[paramStart + i].BaseType);
    end;
    Inc(cifI);
  end;

  Import.ArgCount := cifI;  // total CIF args (hidden + declared)

  // -- Return type -------------------------------------------------------------
  if Import.FPCResult then
    Import.RetType := @ffi_type_void   // hidden-param convention, void C return
  else if Import.HasReturn then
    Import.RetType := XprTypeToFFIType(FuncType.ReturnType.BaseType)
  else
    Import.RetType := @ffi_type_void;

  Result := PrepareImport(Import, FuncType, ABI);
end;

type
  // A record by value: its type, and the types of what is in it
  PFFIStruct = ^TFFIStruct;
  TFFIStruct = record
    Typ:   TFFIType;
    Elems: array[0..32] of PFFIType; // nil ends it
  end;

// What is in a record, as C has it. More than fits: such a record goes over
// memory, where only its size counts. False if it is not laid out as in C.
function StructElements(T: XType; Offset: PtrInt; var S: TFFIStruct; var Count: Int32): Boolean;
var
  i: Int32;
  R: XType_Record;
  A: XType_StaticArray;
begin
  Result := True;
  if T is XType_StaticArray then
  begin
    A := T as XType_StaticArray;
    for i := 0 to A.Count - 1 do
      if (Count > High(S.Elems)) or not StructElements(A.ItemType, Offset + i * A.ItemType.Size(), S, Count) then
        Exit(Count > High(S.Elems));
  end
  else if T is XType_Record then
  begin
    R := T as XType_Record;
    if Length(R.FieldArm) > 0 then Exit(False);
    for i := 0 to R.FieldTypes.High do
      if (Count > High(S.Elems)) or not StructElements(R.FieldTypes.Data[i], Offset + R.FieldOffsetAt(i), S, Count) then
        Exit(Count > High(S.Elems));
  end
  else
  begin
    Result := (Offset mod T.Size()) = 0;
    if Count < High(S.Elems) then
      S.Elems[Count] := XprTypeToFFIType(T.BaseType);
    Inc(Count);
  end;
end;

function Aligned(T: XType; Offset: PtrInt): Boolean;
var i: Int32;
begin
  Result := True;
  if T is XType_StaticArray then
    Exit(Aligned(XType_StaticArray(T).ItemType, Offset))
  else if T is XType_Record then
  begin
    for i := 0 to XType_Record(T).FieldTypes.High do
      if not Aligned(XType_Record(T).FieldTypes.Data[i], Offset + XType_Record(T).FieldOffsetAt(i)) then
        Exit(False);
  end else
    Result := (Offset mod T.Size()) = 0;
end;

// False if it cannot be passed
function MakeStruct(T: XType; out S: TFFIStruct): Boolean;
var
  i, Count: Int32;
begin
  Result := True;
  FillChar(S, SizeOf(S), 0);
  Count := 0;
  S.Typ.size      := T.Size();
  S.Typ.alignment := 1;
  S.Typ._type     := Ord(FFI_CTYPE_STRUCT);
  S.Typ.elements  := PFFITypeArray(@S.Elems[0]);
  if StructElements(T, 0, S, Count) then
  begin
    for i := 0 to Min(Count, High(S.Elems)) - 1 do
      S.Typ.alignment := Max(S.Typ.alignment, S.Elems[i]^.alignment);
    if (T.Size() mod S.Typ.alignment) = 0 then Exit;
  end;
  {$IF DEFINED(CPUX86_64) AND NOT DEFINED(WINDOWS)}
  // one with a field that is not aligned goes over memory, which libffi cannot
  // be told. (What is left here has a variant part, or is packed at its end.)
  if not Aligned(T, 0) then Exit(False);
  {$ENDIF}
  // bytes: elsewhere only the size counts
  S.Typ.alignment := 1;
  for i := 0 to High(S.Elems) do
    if i < Min(T.Size(), High(S.Elems)) then
      S.Elems[i] := @ffi_type_uint8
    else
      S.Elems[i] := nil;
end;

function XprBuildHostImport(
  out   Import:   TXprNativeImport;
        Func:     Pointer;
        FuncType: XType_Method;
        ABI:      TFFIABI;
  const Consts:   string;
  out   Structs:  Pointer): Boolean;
var
  i, cifI, paramStart, firstConst, Used: Int32;
  T: XType;
  Item: PFFIStruct;
  Fits: Boolean;

  function IsRecord(T: XType): Boolean;
  begin
    Result := (T.BaseType = xtRecord) and not (T is XType_StaticArray) and not (T is XType_Set);
  end;

  function InRegister(Size: SizeInt): Boolean;
  begin
    Result := (Size = 1) or (Size = 2) or (Size = 4) or (Size = 8);
  end;

  // As FPC does it, by which Lape goes too
  function ByPointer(T: XType; IsConst: Boolean): Boolean;
  begin
    if T.BaseType <> xtRecord then Exit(False);
    {$IFDEF CPUI386}
    if ABI in [FFI_SYSV, FFI_MS_CDECL] then Exit(T is XType_StaticArray);
    {$ENDIF}
    if T is XType_StaticArray then Exit(True);
    if T is XType_Set then Exit(not XType_Set(T).IsSmall());
    {$IFDEF CPUI386}
    if (ABI in [FFI_REGISTER, FFI_PASCAL, FFI_FASTCALL]) and (T.Size() > SizeOf(Pointer)) then Exit(True);
    {$ENDIF}
    {$IF DEFINED(CPUX86_64) AND DEFINED(WINDOWS)}
    Result := IsConst or not InRegister(T.Size());
    {$ELSE}
    Result := IsConst and (T.Size() > SizeOf(Pointer)) {$IFNDEF CPUI386}and (T.Size() <> 2 * SizeOf(Pointer)){$ENDIF};
    {$ENDIF}
  end;

  // to FPC
  function IsManaged(T: XType): Boolean;
  var i: Int32;
  begin
    if T is XType_StaticArray then Exit(IsManaged(XType_StaticArray(T).ItemType));
    if T is XType_Record then
      for i := 0 to XType_Record(T).FieldTypes.High do
        if IsManaged(XType_Record(T).FieldTypes.Data[i]) then Exit(True);
    Result := T.BaseType in [xtAnsiString, xtUnicodeString, xtArray];
  end;

  // The result goes to an address that is passed first
  function HiddenResult(T: XType): Boolean;
  begin
    if IsManaged(T) or (T is XType_StaticArray) then Exit(True);
    if T is XType_Set then Exit(not XType_Set(T).IsSmall());
    if T.BaseType <> xtRecord then Exit(False);
    {$IFDEF CPUI386}
    Result := not InRegister(T.Size()) or
              ((ABI in [FFI_PASCAL, FFI_REGISTER, FFI_STDCALL]) and (T.Size() = 8)) or
              ((ABI = FFI_PASCAL) and (T.Size() <= SizeOf(Pointer)));
    {$ELSE}
      {$IFDEF CPUX86_64}
      Result := {$IFDEF WINDOWS}not InRegister(T.Size()){$ELSE}T.Size() > 16{$ENDIF};
      {$ELSE}
      Result := False; // libffi knows
      {$ENDIF}
    {$ENDIF}
  end;

  function ValueType(T: XType): PFFIType;
  begin
    if T is XType_Set then
      Exit(XprTypeToFFIType(XType_Set(T).FieldTypes.Data[0].BaseType));
    if not IsRecord(T) then
      Exit(XprTypeToFFIType(T.BaseType));
    if Structs = nil then
      Structs := AllocMem((Import.ExpressArgCount + 1) * SizeOf(TFFIStruct));
    Item := PFFIStruct(PByte(Structs) + Used * SizeOf(TFFIStruct));
    Inc(Used);
    if not MakeStruct(T, Item^) then Fits := False;
    Result := @Item^.Typ;
  end;

begin
  FillChar(Import, SizeOf(Import), 0);
  Structs := nil;
  Used    := 0;
  Fits    := True;
  if not FFILoaded() then Exit(False);
  Import.Func            := Func;
  Import.ExpressArgCount := FuncType.RealParamcount;
  Import.HasReturn       := (FuncType.ReturnType <> nil) and (FuncType.ReturnType.BaseType <> xtUnknown);
  Import.FPCResult       := Import.HasReturn and HiddenResult(FuncType.ReturnType);

  cifI := 0;
  if Import.FPCResult then
  begin
    Import.ArgTypes[0] := @ffi_type_pointer;
    cifI := 1;
  end;

  paramStart := Length(FuncType.Params) - Import.ExpressArgCount;
  firstConst := Import.ExpressArgCount - Length(Consts); // after Self
  for i := 0 to Import.ExpressArgCount - 1 do
  begin
    T := FuncType.Params[paramStart + i];
    Import.IsRef[i] := (i < firstConst) or (FuncType.Passing[paramStart + i] = pbRef) or
                       ByPointer(T, (i >= firstConst) and (Consts[i - firstConst + 1] = '1'));
    if Import.IsRef[i] then
      Import.ArgTypes[cifI] := @ffi_type_pointer
    else
      Import.ArgTypes[cifI] := ValueType(T);
    Inc(cifI);
  end;
  Import.ArgCount := cifI;

  if Import.HasReturn and not Import.FPCResult then
    Import.RetType := ValueType(FuncType.ReturnType)
  else
    Import.RetType := @ffi_type_void;

  Result := Fits and PrepareImport(Import, FuncType, ABI);
end;

function XprBuildImportCIF(
  out   Import:   TXprNativeImport;
        FuncType: XType_Method;
        ABI:      TFFIABI): Boolean;
begin
  Result := XprBuildImport(Import, nil, FuncType, ABI);
end;

function XprResolveImport(
  out   Import:   TXprNativeImport;
  const Lib:      string;
  const Sym:      string;
        FuncType: XType_Method;
        ABI:      TFFIABI): Boolean;
var
  Handle: TLibHandle;
  Func:   Pointer;
begin
  Result := False;
  if not FFILoaded() then Exit;

  Handle := system.LoadLibrary(Lib);
  if Handle = NilHandle then Exit;

  Func := system.GetProcAddress(Handle, Sym);
  if Func = nil then
  begin
    FreeLibrary(Handle);
    Exit;
  end;

  Result := XprBuildImport(Import, Func, FuncType, ABI);
end;

{$IFNDEF xpr_NoNativeCall}
// CallNative for an Import that is Planned. The callee may be back in here, on the
// same interpreter: nothing of it is kept in Import, and the ArgStack is
// popped before the call.
procedure CallPlanned(var Interp: TInterpreter; var Import: TXprNativeImport; Func: Pointer);
var
  i, base: PtrInt;
  Slots:   TNativeSlots;
  Res:     TNativeResult;
  RetPtr, Src: Pointer;
  Stack:   PPointerArray;
begin
  base   := Interp.ArgStack.Count - Import.ExpressArgCount;
  Stack  := @Interp.ArgStack.Data[0];
  RetPtr := nil;
  if Import.HasReturn then RetPtr := Stack^[base - 1];
  if Import.FPCResult then Slots[0] := PtrInt(RetPtr);

  for i := 0 to Import.ExpressArgCount - 1 do
    with Import.Args[i] do
    begin
      Src := Stack^[base + i];
      case Load of
        alAddress: Slots[Slot] := PtrInt(Src);
        al64:      Slots[Slot] := PInt64(Src)^;
        alInt32:   Slots[Slot] := PInt32(Src)^;
        alUInt32:  Slots[Slot] := PUInt32(Src)^;
        alInt16:   Slots[Slot] := PInt16(Src)^;
        alUInt16:  Slots[Slot] := PUInt16(Src)^;
        alInt8:    Slots[Slot] := PInt8(Src)^;
        alUInt8:   Slots[Slot] := PUInt8(Src)^;
      end;
    end;

  Interp.ArgStack.Count := base - Ord(Import.HasReturn);

  {$IFDEF WINDOWS}
  CallWin64(Func, @Slots, Import.StackSlots, @Res);
  {$ELSE}
  CallSysV(Func, @Slots, Import.StackSlots, Import.FloatSlots, @Res);
  {$ENDIF}

  Src := @Res.Int;
  if Import.RetFloat then Src := @Res.Float;
  case Import.RetSize of
    0: ;
    1: PInt8(RetPtr)^  := PInt8(Src)^;
    2: PInt16(RetPtr)^ := PInt16(Src)^;
    4: PInt32(RetPtr)^ := PInt32(Src)^;
    8: PInt64(RetPtr)^ := PInt64(Src)^;
  end;
end;
{$ENDIF}

// Calls Func as Import describes it. Import may be in use by other threads.
procedure CallNative(var Interp: TInterpreter; var Import: TXprNativeImport; Func: Pointer);
var
  i, base, cifI: Int32;
  // +1 for possible FPCResult hidden arg, +64 for declared args
  ArgPtrs:       array[0..64] of Pointer;

  // need an extra level of indirection for ref params
  // ArgStack already has &value, but ffi_call expects a pointer to that
  // so we stash it in RefStore and pass &RefStore[i]
  RefStore:      array[0..63] of Pointer;
  RetPtr:        Pointer;
  HiddenArg:     Pointer;
  Wide:          PtrInt;   // see ShortResult
begin
  // base = index of first Express arg in ArgStack
  base := Interp.ArgStack.Count - Import.ExpressArgCount;

  // Result slot pushed before args (one below base)
  if Import.HasReturn then
    RetPtr := Interp.ArgStack.Data[base - 1]
  else
    RetPtr := nil;

  cifI := 0;

  if Import.FPCResult then
  begin
    // FPC hidden out-param: pass the address of the result slot as the first
    // CIF argument.  ffi_call will read *ArgPtrs[0] = HiddenArg = RetPtr and
    // pass that pointer to the callee, which writes the result value there.
    HiddenArg   := RetPtr;
    ArgPtrs[0]  := @HiddenArg;
    cifI        := 1;
  end;

  for i := 0 to Import.ExpressArgCount - 1 do
  begin
    if Import.IsRef[i] then
    begin
      // The ArgStack slot already holds the address-of-original (pushed by
      // either bcPUSH on a value var or bcPUSHREF on a ref var - both result
      // in "address of the actual value" sitting in ArgStack.Data[base+i]).
      // For a pointer-typed CIF entry ffi_call reads *avalue[i], so we need
      // avalue[i] = &(address-of-original).  RefStore provides that level.
      RefStore[i]  := Interp.ArgStack.Data[base + i];
      ArgPtrs[cifI] := @RefStore[i];
    end else
      // Value param: ArgStack.Data[base+i] = address of value slot.
      // ffi reads *avalue[i] = the value itself.  Already correct.
      ArgPtrs[cifI] := Interp.ArgStack.Data[base + i];

    Inc(cifI);
  end;

  Dec(Interp.ArgStack.Count, Import.ExpressArgCount + Ord(Import.HasReturn));

  if Import.ShortResult > 0 then
  begin
    ffi_call(Import.Cif, Func, @Wide, PPointerArray(@ArgPtrs[0]));
    Move(Wide, RetPtr^, Import.ShortResult);
  end
  else if Import.FPCResult then
    // Void C-level return; result delivered via hidden first arg
    ffi_call(Import.Cif, Func, nil, PPointerArray(@ArgPtrs[0]))
  else if Import.ArgCount > 0 then
    ffi_call(Import.Cif, Func, RetPtr, PPointerArray(@ArgPtrs[0]))
  else
    ffi_call(Import.Cif, Func, RetPtr, nil);
end;

procedure XprCallImport(
  var Interp: TInterpreter;
  var Import: TXprNativeImport);
begin
  {$IFNDEF xpr_NoNativeCall}
  if Import.Planned then
    CallPlanned(Interp, Import, Import.Func)
  else
  {$ENDIF}
    CallNative(Interp, Import, Import.Func);
end;

procedure XprCallDynamicImport(
  var Interp: TInterpreter;
  var Import: TXprNativeImport);
var
  FuncPtr: Pointer;
begin
  // func_ptr is on top of ArgStack; ArgStack.Data[i] is a pointer
  // to the variable's storage slot, so one dereference gets the value.
  FuncPtr := PPointer(Interp.ArgStack.Data[Interp.ArgStack.Count - 1])^;
  Dec(Interp.ArgStack.Count, 1);

  {$IFNDEF xpr_NoNativeCall}
  if Import.Planned then
    CallPlanned(Interp, Import, FuncPtr)
  else
  {$ENDIF}
    CallNative(Interp, Import, FuncPtr);
end;

// -- Prologue scanner ----------------------------------------------------------
//
// Reads the bytecode prologue once at closure-creation time.
// Records frame-relative offsets for all args, result ptr, and captures,
//
// Prologue emitted by DelayedCompile (High downto 0 arg order):
//   bcNOOP / bcPASS
//   bcNEWFRAME [framesize]
//   bcPOPH / bcPOP × (CaptureCount + ArgCount + Ord(HasReturn))
//     captures first (implied args, highest index first)
//     then declared args (highest index first)
//     then result ptr last

procedure ScanPrologue(Data: PXprClosureData; var BC: TBytecode);
var
  pc:         Int32;
  instr:      ^TBytecodeInstruction;
  scanIdx:    Int32;
  totalPops:  Int32;
  allOffsets: array[0..129] of Int32;
  isRef:      array[0..129] of Boolean;
  capBase, argBase, resultScan, i: Int32;
begin
  pc := Data^.FuncEntry;
  Inc(pc); // skip bcNOOP (was icPASS)

  // bcNEWFRAME
  Data^.FrameSize := BC.Code.Data[pc].Args[0].Data.Addr;
  Data^.Zero1 := BC.Code.Data[pc].Args[4].Data.Arg;
  Data^.Zero2 := BC.Code.Data[pc].Args[3].Data.Arg;
  Inc(pc);

  // Collect all POP/POPH frame offsets in scan order
  scanIdx := 0;
  while (pc < BC.Code.Size) and
        (BC.Code.Data[pc].Code in [bcPOP, bcPOPH]) do
  begin
    instr := @BC.Code.Data[pc];
    if instr^.Code = bcPOP then
    begin
      allOffsets[scanIdx] := instr^.Args[1].Data.Addr;
      isRef[scanIdx]      := False;
    end else
    begin
      allOffsets[scanIdx] := instr^.Args[0].Data.Addr;
      isRef[scanIdx]      := True;
    end;
    Inc(scanIdx);
    Inc(pc);
  end;

  totalPops := scanIdx;

  // Derive CaptureCount from scan - TypeInfo doesn't carry it
  // total = CaptureCount + ArgCount + Ord(HasReturn)
  Data^.CaptureCount := totalPops - Data^.ArgCount - Ord(Data^.HasReturn);
  if Data^.CaptureCount < 0 then Data^.CaptureCount := 0;

  // Scan order: captures[High..0], args[High..0], result
  capBase    := 0;
  argBase    := Data^.CaptureCount;
  resultScan := Data^.CaptureCount + Data^.ArgCount;

  for i := 0 to Data^.CaptureCount - 1 do
    Data^.CaptureOffsets[Data^.CaptureCount - 1 - i] := allOffsets[capBase + i];

  for i := 0 to Data^.ArgCount - 1 do
  begin
    Data^.ArgOffsets[Data^.ArgCount - 1 - i] := allOffsets[argBase + i];
    // bcPOP = value param, bcPOPH = ref param (pointer-sized arg).
    // Propagate refness so callers (trampoline, JitDirectBinder) use the correct argument type
    Data^.ArgIsRef[Data^.ArgCount - 1 - i]   := isRef[argBase + i];
  end;

  if Data^.HasReturn and (resultScan < totalPops) then
    Data^.RetOffset := allOffsets[resultScan];

  Data^.BodyEntry := pc;
end;

// -- Callback binder -----------------------------------------------------------

// True when the function body at pc changes reference counts. It then has to
// run under RunSafe, not called directly: a cycle collection on another thread
// looks out only for threads that came in that way.
function ChangesRefcounts(var BC: TBytecode; pc: Int32): Boolean;
begin
  Result := False;
  while (pc <= BC.Code.High) and (BC.Code.Data[pc].Code <> bcRET_RAISE) do
  begin
    if BC.Code.Data[pc].Code in [bcINCLOCK, bcDECLOCK, bcREFCNT] then Exit(True);
    Inc(pc);
  end;
end;

// Fills a callback frame: made ready like bcNEWFRAME, then the arguments,
// the result pointer and the captures where the prologue would put them.
procedure FillCallbackFrame(Data: PXprClosureData; Frame: PByte; Ret: Pointer; Args: PPointerArray);
var i: Int32;
begin
  InitFrame(Frame, Data^.FrameSize, Data^.Zero1, Data^.Zero2);

  for i := 0 to Data^.ArgCount - 1 do
    if Data^.ArgIsRef[i] then
      // Ref param: ffi gives avalue[i] = pointer to a Pointer (the ref value);
      // the frame slot holds the pointer itself (address of the original).
      PPointer(Frame + Data^.ArgOffsets[i])^ := PPointer(Args^[i])^
    else
      Move(Args^[i]^, (Frame + Data^.ArgOffsets[i])^, Data^.ArgSizes[i]);

  if Data^.HasReturn then
  begin
    // Result starts as zero, as a call from Express has it
    FillByte(Ret^, Data^.RetSize, 0);
    PPointer(Frame + Data^.RetOffset)^ := Ret;
  end;

  for i := 0 to Data^.CaptureCount - 1 do
    PPointer(Frame + Data^.CaptureOffsets[i])^ := Data^.CaptureRefs[i];
end;

// Runs the callback body on the closure's interpreter from StartPC with
// BasePtr = Frame, under RunSafe: script exceptions are handled or reported
// there and native errors never unwind through the libffi frames. The
// interpreter's registers and stacks are saved and restored, so a callback
// that re-enters itself (callback -> native -> same callback) resumes the
// outer run intact. Call with Data^.Lock held: it is left here, as one more
// try block would be a good part of what a callback costs.
//   FrameInStack: Frame lies at the interpreter's stack top (the frame then
//                 takes stack room); otherwise it is the JIT path's buffer.
//   TryHandler:   >= 0 pushes the body's own IncTry frame first (resuming
//                 after a JIT bail-out, past the IncTry the JIT skipped).
procedure RunCallbackBody(Data: PXprClosureData; Frame: PByte; FrameInStack: Boolean;
                          StartPC: Int32; TryHandler: PtrInt);
var
  Interp: ^TInterpreter;
  SavedStackPtr, SavedBasePtr: PByte;
  SavedCallTop, SavedTryTop, SavedDepth: Int32;
  SavedArgCount: SizeInt;
  SavedStart, SavedPC: PtrUInt;
  SavedIsThread: Boolean;
  SavedRunCode: Int32;
  SavedTry: Pointer; // not a dynamic array, which costs every call a try block
begin
  Interp := Data^.Interp;

  SavedStackPtr := Interp^.StackPtr;
  SavedBasePtr  := Interp^.BasePtr;
  SavedCallTop  := Interp^.CallStack.Top;
  SavedTryTop   := Interp^.TryStack.Top;
  SavedArgCount := Interp^.ArgStack.Count;
  SavedDepth    := Interp^.RecursionDepth;
  SavedStart    := Interp^.ProgramStart;
  SavedPC       := Interp^.ProgramCounter;
  SavedIsThread := Interp^.IsThread;
  SavedRunCode  := Interp^.RunCode;
  // the call starts with an empty try stack; an outer run's frames are
  // kept aside so this run's pushes don't overwrite them
  SavedTry := nil;
  if SavedTryTop >= 0 then
  begin
    SavedTry := GetMem((SavedTryTop + 1) * SizeOf(TCallFrame));
    Move(Interp^.TryStack.Frames[0], SavedTry^, (SavedTryTop + 1) * SizeOf(TCallFrame));
  end;

  try
    if FrameInStack then
      Interp^.StackPtr := Frame + Data^.FrameSize;
    Interp^.BasePtr := Frame;
    Interp^.TryStack.Top := -1;
    Interp^.CallStack.Push(nil, Interp^.StackPtr, Frame, Data^.FuncEntry);
    if TryHandler >= 0 then
      Interp^.TryStack.Push(Pointer(TryHandler), Interp^.StackPtr, Frame, 0, Interp^.CallStack.Top);

    Interp^.ProgramStart    := StartPC;
    Interp^.IsThread        := True; // RunSafe starts at ProgramStart
    Interp^.SoftStopPending := False;
    Interp^.RunCode         := VM_RUNNING;
    Interp^.RunSafe(Data^.BC^, True);
  finally
    if SavedTry <> nil then
    begin
      Move(SavedTry^, Interp^.TryStack.Frames[0], (SavedTryTop + 1) * SizeOf(TCallFrame));
      FreeMem(SavedTry);
    end;
    Interp^.StackPtr          := SavedStackPtr;
    Interp^.BasePtr           := SavedBasePtr;
    Interp^.MemBases[mpLocal] := SavedBasePtr;
    Interp^.CallStack.Top     := SavedCallTop;
    Interp^.TryStack.Top      := SavedTryTop;
    Interp^.ArgStack.Count    := SavedArgCount;
    Interp^.RecursionDepth    := SavedDepth;
    Interp^.ProgramStart      := SavedStart;
    Interp^.ProgramCounter    := SavedPC;
    Interp^.IsThread          := SavedIsThread;
    Interp^.RunCode           := SavedRunCode;
    LeaveCriticalSection(Data^.Lock);
  end;
end;

{$IFDEF EXPRESS}{$callbacks on}{$ENDIF} // C calls it
procedure ExpressCallbackBinder(
  var Cif:      TFFICif;
      Ret:      Pointer;
      Args:     PPointerArray;
      UserData: Pointer); cdecl;
var
  Data:   PXprClosureData;
  Interp: ^TInterpreter;
  Frame:  PByte;
begin
  Data   := PXprClosureData(UserData);
  Interp := Data^.Interp;

  EnterCriticalSection(Data^.Lock);
  // Build the frame at the interpreter's stack top, not at Data[0]: a
  // recursive callback must not overwrite the frame of the one below it.
  Frame := Interp^.StackPtr;
  if PtrUInt(Frame - @Interp^.Data[0]) + PtrUInt(Data^.FrameSize) + 2*SizeOf(Pointer)
     > PtrUInt(Length(Interp^.Data)) then
  begin
    LeaveCriticalSection(Data^.Lock);
    if Data^.HasReturn then FillByte(Ret^, Data^.RetSize, 0);
    // no script can run here and no exception may unwind through libffi
    if Assigned(Interp^.OnRuntimeError) then
      Interp^.OnRuntimeError('callback stack overflow (recursion too deep)', NoDocPos, '')
    else
      WriteLn('Fatal: callback stack overflow (recursion too deep)');
    Exit;
  end;
  FillCallbackFrame(Data, Frame, Ret, Args);
  RunCallbackBody(Data, Frame, True, Data^.BodyEntry, -1); // leaves the lock
end;
{$IFDEF EXPRESS}{$callbacks off}{$ENDIF}

// -- Closure creation ----------------------------------------------------------

function XprCreateClosureFromTypeInfo(
  Lambda:    Pointer;
  TypeInfo:  PXprCallbackTypeInfo): PXprClosureData;
var
  Data:         PXprClosureData;
  FuncPtr:      Pointer;
  i:            Int32;
  ArgPtrs:      PFFITypeArray;
  RetPtr:       PFFIType;

  FuncEntry:    Int32;
  CaptureCount: Int32;
  CaptureRefs:  PPointerArray;

  BinderProc: TCallBackbinder;

  {$IFNDEF xpr_NoFFIJIT}
  instr:        ^TBytecodeInstruction;
  JitPtr:       Pointer;

  function IsSafeForJitFFI(TypeInfo: PXprCallbackTypeInfo): Boolean;
  var
    i: Int32;
  begin
    Result := True;

    // 1. Check Return Type
    if TypeInfo^.HasReturn then
    begin
      // If it returns a Record, or a managed type that requires FPC hidden-pointer ABI
      if TypeInfo^.RetType in [xtRecord, xtArray, xtAnsiString, xtUnicodeString] then
        Exit(False);
    end;

    // 2. Check Argument Types
    for i := 0 to TypeInfo^.ArgCount - 1 do
    begin
      // If an argument is a Record passed by value, the ABI rules are too complex.
      // (Note: Arrays and Strings as ARGUMENTS are fine, they are just passed as pointers).
      if TypeInfo^.ArgTypes[i] = xtRecord then
        Exit(False);
    end;
  end;
  {$ENDIF}
begin
  Result := nil;
  if not FFILoaded() then Exit;
  if GCurrent.Interp = nil then
    raise Exception.Create('XprSetCurrentContext must be called before creating callbacks');

  // Extract closure details directly from the Lambda record
  FuncEntry    := PtrInt(Lambda^);
  CaptureCount := PSizeInt(PByte(Lambda) + SizeOf(PtrInt))^;
  CaptureRefs  := PPointerArray(PPointer(PByte(Lambda) + SizeOf(PtrInt) + SizeOf(SizeInt))^);

  {$IFNDEF xpr_NoFFIJIT} {$IFNDEF xpr_NoX64_FFI}
  // check if the JIT tagged this function!
  instr := @GCurrent.BC^.Code.Data[FuncEntry + 1]; // land on bcNEWFRAME
  // a body that calls other JIT bodies natively places their frames after
  // its own, on the VM stack: it needs a frame there, not the trampoline's
  // a shared callback may be called by several threads at once, and the
  // trampoline has one frame for all calls
  if (not TypeInfo^.Shared) and
     (instr^.Code = bcNEWFRAME) and (instr^.Args[1].Pos = mpImm) and
     (instr^.Args[3].Pos <> mpImm) then
  begin
    // only route to JIT-FFI if the ABI is simple primitives/pointers
    if IsSafeForJitFFI(TypeInfo) and not ChangesRefcounts(GCurrent.BC^, FuncEntry + 1) then
    begin
      JitPtr := Pointer(instr^.Args[1].Data.Addr);

      // reroute entirely to the faster native x64 emitter
      Result := XprCreateJITClosure(
        GCurrent.Interp^, GCurrent.BC^, FuncEntry, TypeInfo,
        JitPtr, CaptureRefs, CaptureCount
      );
      // no need to copy captures, the JIT trampoline baked them in natively!
      Exit;
    end;
  end;
  {$ENDIF} {$ENDIF}

  // 2. Fallback to libffi
  Data := AllocMem(SizeOf(TXprClosureData));
  InitCriticalSection(Data^.Lock);
  try
    Data^.Interp := AllocMem(SizeOf(TInterpreter));
    Data^.Interp^ := TInterpreter.NewForThread(
      GCurrent.Interp^, FuncEntry, GCurrent.BC^.Code.Size);
    Data^.BC        := GCurrent.BC;
    Data^.FuncEntry := FuncEntry;
    Data^.ArgCount  := TypeInfo^.ArgCount;
    Data^.HasReturn := TypeInfo^.HasReturn;
    Data^.RetSize   := TypeInfo^.RetSize;
    Data^.RetType   := TypeInfo^.RetType;

    // Copy the captures for the fallback ExpressCallbackBinder
    Data^.CaptureCount := CaptureCount;
    if (CaptureCount > 0) and (CaptureRefs <> nil) then
      for i := 0 to CaptureCount - 1 do
        Data^.CaptureRefs[i] := CaptureRefs^[i];

    for i := 0 to Data^.ArgCount - 1 do
    begin
      Data^.ArgTypes[i]    := TypeInfo^.ArgTypes[i];
      Data^.ArgIsRef[i]    := False;
      Data^.ArgSizes[i]    := TypeInfo^.ArgSizes[i];
      Data^.FFIArgTypes[i] := XprTypeToFFIType(TypeInfo^.ArgTypes[i]);
    end;

    ScanPrologue(Data, GCurrent.BC^);

    if Data^.HasReturn then
      RetPtr := XprTypeToFFIType(Data^.RetType)
    else
      RetPtr := @ffi_type_void;

    if Data^.ArgCount > 0 then
      ArgPtrs := PFFITypeArray(@Data^.FFIArgTypes[0])
    else
      ArgPtrs := nil;

    if ffi_prep_cif(Data^.Cif, TypeInfo^.ABI,
                    Data^.ArgCount, RetPtr, ArgPtrs) <> FFI_OK then
    begin
      FreeMem(Data^.Interp); FreeMem(Data); Exit;
    end;

    Data^.FFIClosure := ffi_closure_alloc(SizeOf(TFFIClosure), FuncPtr);
    if Data^.FFIClosure = nil then
    begin
      FreeMem(Data^.Interp); FreeMem(Data); Exit;
    end;

    // {<<< JIT-DIRECT [libffi layers the x64 jit body]
    {$IFNDEF xpr_NoFFIJIT}
    if TryLinkJITBody(Data, GCurrent.BC^) then
      BinderProc := @JitDirectBinder
    else
    {$ENDIF}
      BinderProc := @ExpressCallbackBinder;
    // }

    if ffi_prep_closure_loc(Data^.FFIClosure^, Data^.Cif,
         BinderProc, Data, FuncPtr) <> FFI_OK then
    begin
      ffi_closure_free(Data^.FFIClosure);
      FreeMem(Data^.Interp); FreeMem(Data); Exit;
    end;

    Data^.FFIFuncPtr := FuncPtr;
    Result := Data;
  except
    if Assigned(Data) then
    begin
      if Assigned(Data^.Interp) then FreeMem(Data^.Interp);
      FreeMem(Data);
    end;
    raise;
  end;
end;

function XprCreateClosure(
  var   MainInterp: TInterpreter;
  var   BC:         TBytecode;
        FuncEntry:  Int32;
        FuncType:   XType_Method;
        ABI:        TFFIABI): PXprClosureData;
var
  Data:       PXprClosureData;
  FuncPtr:    Pointer;
  i:          Int32;
  paramStart: Int32;
  ArgPtrs:    PFFITypeArray;
  RetPtr:     PFFIType;
  BinderProc: TCallBackbinder;
begin
  Result := nil;
  if not FFILoaded() then Exit;

  Data := AllocMem(SizeOf(TXprClosureData));
  InitCriticalSection(Data^.Lock);
  try
    Data^.Interp := AllocMem(SizeOf(TInterpreter));
    Data^.Interp^ := TInterpreter.NewForThread(MainInterp, FuncEntry, BC.Code.Size);
    Data^.BC        := @BC;
    Data^.FuncEntry := FuncEntry;
    Data^.ArgCount  := FuncType.RealParamcount;
    Data^.HasReturn := (FuncType.ReturnType <> nil) and
                       (FuncType.ReturnType.BaseType <> xtUnknown);

    paramStart := Length(FuncType.Params) - Data^.ArgCount;
    for i := 0 to Data^.ArgCount - 1 do
    begin
      Data^.ArgTypes[i]  := FuncType.Params[paramStart + i].BaseType;
      Data^.ArgIsRef[i]  := (FuncType.Passing[paramStart + i] = pbRef);
      if Data^.ArgIsRef[i] then
      begin
        Data^.ArgSizes[i]    := SizeOf(Pointer);
        Data^.FFIArgTypes[i] := @ffi_type_pointer;
      end else
      begin
        Data^.ArgSizes[i]    := XprTypeSize[Data^.ArgTypes[i]];
        Data^.FFIArgTypes[i] := XprTypeToFFIType(Data^.ArgTypes[i]);
      end;
    end;

    ScanPrologue(Data, BC);

    if Data^.HasReturn then
    begin
      Data^.RetType := FuncType.ReturnType.BaseType;
      Data^.RetSize := XprTypeSize[Data^.RetType];
      RetPtr        := XprTypeToFFIType(Data^.RetType);
    end else
    begin
      Data^.RetSize := 0;
      RetPtr        := @ffi_type_void;
    end;

    if Data^.ArgCount > 0 then
      ArgPtrs := PFFITypeArray(@Data^.FFIArgTypes[0])
    else
      ArgPtrs := nil;

    if ffi_prep_cif(Data^.Cif, ABI, Data^.ArgCount,
                    RetPtr, ArgPtrs) <> FFI_OK then
    begin
      FreeMem(Data^.Interp); FreeMem(Data); Exit;
    end;

    Data^.FFIClosure := ffi_closure_alloc(SizeOf(TFFIClosure), FuncPtr);
    if Data^.FFIClosure = nil then
    begin
      FreeMem(Data^.Interp); FreeMem(Data); Exit;
    end;

    // {<<< JIT-DIRECT: [libffi layers the x64 jit body]
    {$IFNDEF xpr_NoFFIJIT}
    if TryLinkJITBody(Data, BC) then
      BinderProc := @JitDirectBinder
    else
    {$ENDIF}
      BinderProc := @ExpressCallbackBinder;
    // }

    if ffi_prep_closure_loc(                            // {<<< JIT-DIRECT: was hardcoded @ExpressCallbackBinder
         Data^.FFIClosure^, Data^.Cif,
         BinderProc, Data, FuncPtr) <> FFI_OK then
    begin
      ffi_closure_free(Data^.FFIClosure);
      FreeMem(Data^.Interp); FreeMem(Data); Exit;
    end;

    Data^.FFIFuncPtr := FuncPtr;
    Result := Data;
  except
    if Assigned(Data) then
    begin
      if Assigned(Data^.Interp) then FreeMem(Data^.Interp);
      FreeMem(Data);
    end;
    raise;
  end;
end;

function XprCreateClosureFromRaw(
  FuncEntry: PtrInt;
  FuncType:  XType_Method;
  ABI:       TFFIABI): PXprClosureData;
begin
  if GCurrent.Interp = nil then
    raise Exception.Create('XprSetCurrentContext must be called before creating callbacks');
  Result := XprCreateClosure(
    GCurrent.Interp^, GCurrent.BC^, FuncEntry, FuncType, ABI);
end;



// Called once, right after ScanPrologue.
// Returns True and populates JitBodyPtr / IsJITDirect when the whole
// function body is a single JIT trace followed by bcRET.
{$IFNDEF xpr_NoFFIJIT}
function TryLinkJITBody(Data: PXprClosureData; var BC: TBytecode): Boolean;
var
  pc, len: Int32;
  instr, final: ^TBytecodeInstruction;
begin
  Result := False;
  pc := Data^.BodyEntry;
  if (pc > BC.Code.High) or ChangesRefcounts(BC, pc) then Exit;

  instr := @BC.Code.Data[pc];

  // A body that calls other JIT bodies natively places their frames right
  // after its own, so it must run on the VM stack, not on the binder's
  // native frame: leave it to the interpreter binder (bcNEWFRAME.Args[3]).
  final := instr;
  while (PtrUInt(final) > PtrUInt(@BC.Code.Data[0])) and ((final-1)^.Code in [bcPOP, bcPOPH]) do
    Dec(final);
  if (PtrUInt(final) > PtrUInt(@BC.Code.Data[0])) and ((final-1)^.Code = bcNEWFRAME) and
     ((final-1)^.Args[3].Pos = mpImm) then
    Exit;

  // function bodies are generally packed in IncTry .. DecTry
  if instr^.Code = bcIncTry then Inc(instr);

  // Must start with a JIT super-instruction
  if instr^.Code <> bcJIT then Exit;

  // The bcJIT instruction's Args[3] = number of original opcodes merged
  // This is only valid if the trace cover the whole body.
  len := instr^.Args[3].Data.Addr;
  if (pc + len + 2) > BC.Code.High then Exit;

  // a trace that ends in the function's own RET, right before its
  // exception exit, covers the whole body too (its returns exit the block
  // as bail-outs onto a bcRET, see JitDirectBinder)
  if (instr = @BC.Code.Data[pc]) and
     (BC.Code.Data[pc + len - 1].Code = bcRET) and
     (BC.Code.Data[pc + len].Code = bcRET_RAISE) then
  begin
    Data^.JitBodyPtr  := Pointer(instr^.Args[4].Data.Addr);
    Data^.JitPC       := (PtrUInt(instr) - PtrUInt(@BC.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    Data^.IsJITDirect := Data^.JitBodyPtr <> nil;
    Exit(Data^.IsJITDirect);
  end;

  final := instr;
  Inc(final, len);

  // here comes a bcDecTry
  if final^.Code = bcDecTry then Inc(final);

  if final^.Code <> bcRET then Exit;

  // Whole body covered - grab the pre-compiled native code pointer.
  Data^.JitBodyPtr  := Pointer(instr^.Args[4].Data.Addr);
  Data^.JitPC       := (PtrUInt(instr) - PtrUInt(@BC.Code.Data[0])) div SizeOf(TBytecodeInstruction);
  Data^.IsJITDirect := Data^.JitBodyPtr <> nil;
  Result            := Data^.IsJITDirect;
end;


// Drop-in replacement for ExpressCallbackBinder.
// A specialized JIT body trampoline.
//
// libffi still owns ABI translation; this stub only replaces the inner
// interpreter.Run() call with a direct call to the JIT body.
//
// TJitMethod = function(BasePtr: Pointer): Int32 (from xpr.Interpreter)
//   - BasePtr lands in rbx (see JIT Preamble: mov rbx, rdi / mov rbx, rcx)
//   - All locals are [rbx + offset]
//   - The JIT body writes the return value through the pointer stored at
//     [rbx + RetOffset], which we set to `ret` below.
procedure JitDirectBinder(
  var Cif:      TFFICif;
      Ret:      Pointer;
      Args:     PPointerArray;
      UserData: Pointer); cdecl;
const
  LOCAL_FRAME = 2048;
var
  Data:     PXprClosureData;
  Frame:    PByte;
  Local:    array[0..LOCAL_FRAME-1] of Byte;
  JitFunc:  TJitMethod;
  BailOut:  Int32;
  Handler:  PtrInt;
  EntryIns: ^TBytecodeInstruction;
begin
  Data := PXprClosureData(UserData);

  // A frame of its own per call, on the native stack: recursive and
  // concurrent calls of the same callback no longer share Data[0].
  if Data^.FrameSize + SizeOf(Pointer) <= LOCAL_FRAME then
    Frame := @Local[0]
  else
    Frame := GetMem(Data^.FrameSize + SizeOf(Pointer));
  try
    FillCallbackFrame(Data, Frame, Ret, Args);

    // Call the JIT body directly:
    //   rbx = Frame; the body reads args from [rbx + ArgOffset[i]] and writes
    //   the result through the pointer at [rbx + RetOffset], which is Ret.
    JitFunc := TJitMethod(Data^.JitBodyPtr);
    BailOut := JitFunc(Frame, nil); // no native calls in here, see TryLinkJITBody

    // a RET inside the trace exits it as a bail-out onto that bcRET: the
    // body has returned and the result is written
    if (BailOut <> 0) and (Data^.BC^.Code.Data[Data^.JitPC + BailOut - 1].Code = bcRET) then
      BailOut := 0;

    // Non-zero = the JIT bailed out (e.g. a range check failed): finish the
    // body in the interpreter from the failing instruction, as bcJIT does,
    // so the error is raised there instead of a partial result returned.
    if BailOut <> 0 then
    begin
      Handler := -1;
      EntryIns := @Data^.BC^.Code.Data[Data^.BodyEntry];
      if (Data^.JitPC > Data^.BodyEntry) and (EntryIns^.Code = bcIncTry) then
        Handler := EntryIns^.Args[0].Data.Addr;
      EnterCriticalSection(Data^.Lock);
      RunCallbackBody(Data, Frame, False, Data^.JitPC + BailOut - 1, Handler); // leaves the lock
    end;
  finally
    if Frame <> @Local[0] then FreeMem(Frame);
  end;
end;
{$ENDIF}


// -- Closure free --------------------------------------------------------------

procedure XprFreeClosure(var Closure: PXprClosureData);
begin
  if Closure = nil then Exit;
  if Assigned(Closure^.FFIClosure) then
    ffi_closure_free(Closure^.FFIClosure)
  else if Assigned(Closure^.FFIFuncPtr) then
    XprFreeJITCode(Closure^.FFIFuncPtr);
  DoneCriticalSection(Closure^.Lock);
  if Assigned(Closure^.Interp) then
  begin
    SetLength(Closure^.Interp^.Data,              0);  // thread stack
    SetLength(Closure^.Interp^.CallStack.Frames,  0);  // call stack
    SetLength(Closure^.Interp^.TryStack.Frames,   0);  // try stack
    SetLength(Closure^.Interp^.ArgStack.Data,     0);  // arg stack
    FreeMem(Closure^.Interp);
  end;
  FreeMem(Closure);
  Closure := nil;
end;

initialization
  InitCriticalSection(GClosureLock);

finalization
  while GClosureCount > 0 do
  begin
    Dec(GClosureCount);
    XprFreeClosure(GClosures[GClosureCount]);
  end;
  GClosures := nil;
  DoneCriticalSection(GClosureLock);
end.
