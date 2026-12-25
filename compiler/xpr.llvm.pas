unit xpr.LLVM;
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
  Writes the linked intermediate code of a program as LLVM IR, in its text form.
  LLVM does the rest: it is run by its JIT, or made into an executable. Nothing
  else runs Express code.

  Memory
    The globals of all units are one block, @G, as the linker placed them. The
    frame of a function is an alloca per variable. What the compiler says of the
    variables (FrameVars) tells where each ends; when that leaves a doubt about
    one, the function gets its frame in one piece.

  Functions
    `i32 @f(params)`: 0, or 1 when it raised, with the exception in the runtime.
    There is no unwinding, every call is followed by a test. A parameter is what
    the POP or POPH of the function's prologue takes: the value if that is 1, 2, 4
    or 8 bytes, else an address.
    What a variable of a routine type holds, and a class table, is the function's
    thunk, `i32 @t(ptr args, i64 n, ptr refs)`: parameter j is at args[j], or at
    refs[j - n], where a closure has the variables that it captured.

  Calls
    PUSH and PUSHREF put addresses on a stack that INVOKE and the like take them
    from. How deep it is at an instruction, and which handlers are active there,
    is known from the code (Flow), so it needs no memory.

  Errors
    IncTry's handler is where a call that failed, or a check, goes on. Halt fails
    the same way, but goes past the script's own handlers (PadText).

  The runtime (runtime/runtime.c) has all that is called xr_ (for the code made
  here), xn_ (natives a script calls by name), and starts the program: xm_ is what
  it needs of this module.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.Dictionary, xpr.Intermediate, xpr.CompilerContext, xpr.Vartypes;

type
  // Text in pieces: a long string that grows a line at a time is slow
  TLLVMText = class(TObject)
    Parts: TStringArray;
    Count: Int32;
    Current: string;
    procedure Add(const S: string);
    procedure Line(const S: string);
    procedure Flush();
    procedure Clear();
    procedure AddAll(Other: TLLVMText);
  end;

  // What the prologue of a function takes. In the order they are pushed.
  TLLVMParam = record
    Size: Int64;          // bytes of the value, -1: the address itself
    Typ: string;          // of the LLVM parameter
    BaseType: EExpressBaseType;
  end;

  TLLVMFunc = record
    First, Last: Int32;   // its instructions. The program itself is the first one
    FrameSize: Int64;
    DataLocation: Int64;
    ClassID, VMTIndex: Int32;
    IsImport: Boolean;    // it only calls a C function
    Used: Boolean;        // the program can get there
    Thunk: Boolean;       // something needs its thunk
    Replaced: Boolean;    // its variable may be given another function: calls look there
    Params: array of TLLVMParam;
  end;

  // What is known at an instruction: a character per pushed address ('p', or 'c'
  // for a closure's variables), and the IncTry of each active handler
  TLLVMState = record
    Pushed: string;
    Tries: TIntArray;
  end;

  TLLVMRange = record
    Lo, Hi: Int64;
  end;

  // An address that an instruction pushed. Text is '' when it is only in memory
  TLLVMSlot = record
    Text: string;
    Stored: Boolean;
  end;

  // A method of the program that the host calls as its own, `procedure(..) of object`
  TEmitEvent = record
    Sig: XType_Method;
    ConstArgs: UInt64;       // a bit for each parameter that is const there
  end;

  TEmitOptions = record
    KeepRoutines: Boolean;   // for a host: it may call any of the program's
    Interruptible: Boolean;  // for a host: xr_ask is looked at in every loop
    Events: array of TEmitEvent; // the functions for them are in xm_events, in this order
  end;

  TLLVMEmitter = class(TObject)
  public
    ctx: TCompilerContext;
    Options: TEmitOptions;
    Output: TLLVMText;    // the module
    Funcs: array of TLLVMFunc;

    constructor Create(AContext: TCompilerContext);
    destructor Destroy; override;
    procedure Emit();

  private
    Body, Cold: TLLVMText;           // of the function being written
    FuncAt: TStringToIntDict;        // global offset to index in Funcs
    ParamOf: TIntArray;              // by instruction: the parameter a POP takes, or -1
    StateAt: TIntArray;              // by instruction: index in States, -1 not reached
    Leader: array of Boolean;        // by instruction: a block starts here
    PadUsed: array of Boolean;       // by IncTry
    States: array of TLLVMState;
    StateCount: Int32;
    Work: TIntArray;                 // instructions Flow has yet to follow
    WorkCount: Int32;

    Cur: Int32;                      // the function
    At: Int32;                       // the instruction
    Temps, Labels: Int32;
    Open: Boolean;                   // the current block has no end yet
    FailUsed: Boolean;
    Vars: array of TLLVMRange;       // of the frame, sorted
    ParamSlots: array of Int64;      // frame offsets that hold a parameter's address
    Slots: array of TLLVMSlot;
    ArgvSize, SlotCount: Int32;
    GoodPtrs: array of Int64;        // frame offsets with a pointer that was tested
    GoodCount: Int32;

    StringUsed: array of Boolean;
    Docs: TStringArray;
    LastDoc: Int32;
    Extras: TStringArray;            // more variables of the function
    HasCalls: Boolean;               // it calls functions: is there stack left for it?
    Ranges: array of Int64;          // see StaticRangeHeader
    NativeCalls: TStringToIntDict;   // name to 1: a routine, 2: a variable
    NativeNames: TStringArray;
    ImportUsed: array of Boolean;    // by index in ctx.NativeCalls
    Callbacks: TIntArray;            // the instructions that make one
    HasSpawn: Boolean;
    MethodCount: Int32;
    Methods: array of TIntArray;     // by class and method: index in Funcs, or -1
    ClassUsed: array of Boolean;     // the program makes objects of it

    procedure Fail(const Msg: string);
    procedure FindFunctions();
    procedure FindClassTables();
    procedure FindUsed();

    // the stacks at each instruction
    function NewState(const S: TLLVMState): Int32;
    function Pops(const Instr: TInstruction): Int32;
    procedure Visit(Target, State: Int32; IsJump: Boolean);
    procedure Flow();

    // the frame
    procedure FindVars();
    function VarAt(Offset: Int64): Int32;

    // text
    procedure Line(const S: string);
    function Temp(): string;
    function NewLabel(): string;
    procedure StartBlock(const Name: string);
    procedure Jump(const Name: string);

    function UseString(Index: Int64): string;
    function UseDoc(const Name: string): Int32;
    function UseRange(Count: Int64): string;
    function UseNative(const Name: string; IsVar: Boolean): string;
    function Location(): string;

    // operands
    function Address(const Arg: TInstructionData): string;
    function ConstantText(const Arg: TInstructionData; const Typ: string): string;
    function Load(const Arg: TInstructionData; const Typ: string): string;
    function LoadFrom(const Ptr, Typ: string): string;
    procedure StoreTo(const Ptr, Typ, Value: string);
    procedure Store(const Arg: TInstructionData; const Typ, Value: string);
    function LoadInt64(const Arg: TInstructionData): string;
    procedure CopyBytes(const Dest, Source: string; Size: Int64);
    function LoadPointer(const Arg: TInstructionData): string;
    procedure SetGood(const Arg: TInstructionData; Good: Boolean);
    function IsGood(const Arg: TInstructionData): Boolean;

    // control
    function RaiseLabel(): string;
    procedure CheckStatus(const Status: string);
    procedure CheckFail(const Status: string);
    procedure Poll();
    procedure ColdBranch(const Condition, ColdCode: string);
    procedure PadText();

    // the pushed addresses
    procedure Push(const Ptr: string);
    procedure SaveSlots();
    function SlotPtr(Index: Int32): string;
    procedure FillArgv(From, Count: Int32);

    // instructions
    procedure EmitMove(const Instr: TInstruction);
    procedure EmitBinary(const Instr: TInstruction);
    procedure EmitDivision(const Instr: TInstruction; const Typ: string; Signed: Boolean);
    procedure EmitShift(const Instr: TInstruction; const Typ: string; Signed: Boolean);
    procedure EmitBoundsCheck(const Instr: TInstruction);
    procedure EmitInvoke(const Instr: TInstruction);
    procedure EmitInvokeVirtual(const Instr: TInstruction);
    procedure EmitNative(const Instr: TInstruction);
    function FindImport(const Instr: TInstruction): Int32;
    procedure EmitImport(const Instr: TInstruction);
    procedure EmitCCall(const Func: string; Typ: XType_Method; Base, Count: Int32; HasResult: Boolean; ConstArgs: UInt64);
    procedure EmitCallback(const Instr: TInstruction);
    procedure EmitSpawn(const Instr: TInstruction);
    procedure EmitTable(const Instr: TInstruction);
    procedure EmitPop(const Instr: TInstruction);
    procedure EmitInstruction(const Instr: TInstruction);
    procedure EmitFunction(Index: Int32);
    procedure EmitThunk(Index: Int32);
    procedure EmitCallbackStub(Index: Int32);
    procedure EmitEvent(Index: Int32);
    procedure EmitData();
  end;

// The program that ctx has compiled, as the text of an LLVM module: written one
// after the other, the strings are the file.
function ProgramToLLVM(ctx: TCompilerContext; const Options: TEmitOptions): TStringArray;

implementation

uses
  xpr.Native, xpr.Tree;

const
  UNLIKELY = ', !prof !0';
  PIECE    = 32 * 1024;

  // what is left of the stack when a call raises EStackOverflow: the runtime, and
  // what C code calls, need some
  STACK_RESERVE = 128 * 1024;

  // what the code made here calls in the runtime
  RUNTIME_DECLS: array[0..53] of string = (
    'i32 @xr_is_stopped()',
    'void @xr_event(ptr, ptr, i64)',
    'i32 @xr_poll()',
    'i32 @xr_host_call(ptr, ptr, ptr)',
    'void @xr_str_set(ptr, ptr)',
    'void @xr_str_char(ptr, i8)',
    'void @xr_str_uchar(ptr, i16)',
    'void @xr_str_cat(ptr, ptr, ptr)',
    'void @xr_ustr_set(ptr, ptr)',
    'void @xr_ustr_char(ptr, i16)',
    'void @xr_ustr_cat(ptr, ptr, ptr)',
    'void @xr_str_unique(ptr)',
    'void @xr_incref_str(ptr)',
    'void @xr_incref_arr(ptr)',
    'void @xr_incref_obj(ptr)',
    'void @xr_decref_str(ptr)',
    'void @xr_decref_arr(ptr)',
    'void @xr_decref_obj(ptr)',
    'ptr @xr_new(i64, i64)',
    'void @xr_release(ptr)',
    'i32 @xr_cast(ptr, ptr, i32, i64)',
    'i8 @xr_is(ptr, i32)',
    'void @xr_raise(ptr, i64)',
    'void @xr_raise_nil(i64)',
    'void @xr_raise_nilcall(i64)',
    'void @xr_raise_abstract(i64)',
    'void @xr_raise_div(i64)',
    'void @xr_raise_range(ptr, i64, i32, ptr, i64)',
    'void @xr_at(i64)',
    'void @xr_get_exception(ptr)',
    'void @xr_unset_exception()',
    'void @xr_set_template(i32, ptr)',
    'void @xr_print(ptr)',
    'i64 @xr_ipow(i64, i64)',
    'double @xr_pow(double, double)',
    'double @xr_fmod(double, double)',
    'i32 @xr_import(ptr, ptr, ptr, i64)',
    'i32 @xr_after_native(i64)',
    'ptr @xr_callback(ptr, ptr, i64, ptr)',
    'ptr @xr_shared_callback(ptr, ptr)',
    'void @xr_callback_failed()',
    'i64 @xr_spawn(ptr, i64, ptr, i64, ptr)',
    'i32 @xr_is_halting()',
    'void @xr_unhandled()',
    'void @xr_raise_stack(i64)',
    'void @xr_incref_ustr(ptr)',
    'void @xr_decref_ustr(ptr)',
    'void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)',
    'void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)',
    'void @llvm.memset.p0.i64(ptr, i8, i64, i1)',
    'void @llvm.trap()',
    'void @xr_enter_callback(ptr)',
    'void @xr_leave_callback(ptr)',
    'ptr @llvm.frameaddress.p0(i32)'
  );

function Str(N: Int64): string; inline;
begin
  Result := IntToStr(N);
end;

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

function LLVMType(BaseType: EExpressBaseType): string;
begin
  case BaseType of
    xtBool, xtAnsiChar, xtInt8, xtUInt8:   Result := 'i8';
    xtUnicodeChar, xtInt16, xtUInt16:      Result := 'i16';
    xtInt32, xtUInt32:                     Result := 'i32';
    xtInt64, xtUInt64:                     Result := 'i64';
    xtSingle:                              Result := 'float';
    xtDouble:                              Result := 'double';
    xtRecord, xtUnknown:                   Result := '';
  else
    Result := 'ptr';
  end;
end;

function IntType(Size: Int64): string;
begin
  case Size of
    1: Result := 'i8';
    2: Result := 'i16';
    4: Result := 'i32';
    8: Result := 'i64';
  else
    Result := '';
  end;
end;

function TypeSize(const Typ: string): Int64;
begin
  if Typ = 'i8' then Result := 1
  else if Typ = 'i16' then Result := 2
  else if (Typ = 'i32') or (Typ = 'float') then Result := 4
  else Result := 8;
end;

function IsPointerType(BaseType: EExpressBaseType): Boolean;
begin
  Result := BaseType in XprPointerTypes;
end;

// what of a value of this type has to be counted, for the runtime
function ManagedKind(BaseType: EExpressBaseType): Int32;
begin
  case BaseType of
    xtAnsiString:    Result := 1;
    xtUnicodeString: Result := 2;
    xtArray:         Result := 3;
    xtClass:         Result := 4;
  else
    Result := 0;
  end;
end;

// ---------------------------------------------------------------------------
// TLLVMText
// ---------------------------------------------------------------------------

procedure TLLVMText.Add(const S: string);
begin
  Current += S;
  if Length(Current) >= PIECE then Flush();
end;

procedure TLLVMText.Line(const S: string);
begin
  Current += S;
  Current += #10;
  if Length(Current) >= PIECE then Flush();
end;

procedure TLLVMText.Flush();
begin
  if Current = '' then Exit;
  if Count >= Length(Parts) then SetLength(Parts, 16 + 2 * Length(Parts));
  Parts[Count] := Current;
  Inc(Count);
  Current := '';
end;

procedure TLLVMText.Clear();
begin
  Count := 0;
  Current := '';
end;

procedure TLLVMText.AddAll(Other: TLLVMText);
var i: Int32;
begin
  for i := 0 to Other.Count - 1 do
    Add(Other.Parts[i]);
  Add(Other.Current);
end;

// ---------------------------------------------------------------------------
// TLLVMEmitter
// ---------------------------------------------------------------------------

constructor TLLVMEmitter.Create(AContext: TCompilerContext);
begin
  ctx         := AContext;
  Output      := TLLVMText.Create();
  Body        := TLLVMText.Create();
  Cold        := TLLVMText.Create();
  FuncAt      := TStringToIntDict.Create(@HashStr);
  NativeCalls := TStringToIntDict.Create(@HashStr);
  LastDoc     := -1;
end;

destructor TLLVMEmitter.Destroy;
begin
  Output.Free();
  Body.Free();
  Cold.Free();
  FuncAt.Free();
  NativeCalls.Free();
  inherited;
end;

procedure TLLVMEmitter.Fail(const Msg: string);
begin
  if (At >= 0) and (At < ctx.Intermediate.DocPos.Size) then
    ctx.RaiseException('No machine code can be made of this: ' + Msg, ctx.Intermediate.DocPos.Data[At]);
  raise Exception.Create('No machine code can be made of this program: ' + Msg);
end;

// The program's own code is before the first function
procedure TLLVMEmitter.FindFunctions();
var
  i, k, n, Stop: Int32;
  Found: TIntArray;
  Instr: TInstruction;
  Param: TLLVMParam;
begin
  n := Length(ctx.Intermediate.FunctionTable);
  SetLength(Funcs, n + 1);
  SetLength(ParamOf, ctx.Intermediate.Code.Size + 1);
  for i := 0 to High(ParamOf) do ParamOf[i] := -1;

  Funcs[0].First        := 0;
  Funcs[0].Last         := ctx.Intermediate.Code.High;
  Funcs[0].DataLocation := -1;
  Funcs[0].ClassID      := -1;
  Funcs[0].VMTIndex     := -1;
  if n > 0 then
    Funcs[0].Last := ctx.Intermediate.FunctionTable[0].CodeLocation - 1;

  for i := 1 to n do
  begin
    Funcs[i].First        := ctx.Intermediate.FunctionTable[i - 1].CodeLocation;
    Funcs[i].DataLocation := ctx.Intermediate.FunctionTable[i - 1].DataLocation;
    Funcs[i].ClassID      := ctx.Intermediate.FunctionTable[i - 1].ClassID;
    Funcs[i].VMTIndex     := ctx.Intermediate.FunctionTable[i - 1].VMTIndex;
    if i < n then Funcs[i].Last := Int32(ctx.Intermediate.FunctionTable[i].CodeLocation) - 1
    else          Funcs[i].Last := ctx.Intermediate.Code.High;
    FuncAt[Str(Funcs[i].DataLocation)] := i;

    At := Funcs[i].First + 1;
    if (At > Funcs[i].Last) or (ctx.Intermediate.Code.Data[At].Code <> icNEWFRAME) then
      Fail('a function without a frame');
    Funcs[i].FrameSize := ctx.Intermediate.Code.Data[At].Args[0].Arg;

    // a C function: it takes all that is pushed for it as it is
    if (At < Funcs[i].Last) and (ctx.Intermediate.Code.Data[At + 1].Code = icFFICALL) then
    begin
      Instr := ctx.Intermediate.Code.Data[At + 1];
      Funcs[i].IsImport := True;
      SetLength(Funcs[i].Params, Instr.Args[1].Arg + Instr.Args[2].Arg);
      for k := 0 to High(Funcs[i].Params) do
      begin
        Funcs[i].Params[k].Size     := -1;
        Funcs[i].Params[k].Typ      := 'ptr';
        Funcs[i].Params[k].BaseType := xtPointer;
      end;
      Continue;
    end;

    // the prologue takes the last one first
    Found := nil;
    Stop  := At + 1;
    while Stop <= Funcs[i].Last do
    begin
      Instr := ctx.Intermediate.Code.Data[Stop];
      if Instr.Code in [icPOP, icPOPH] then
      begin
        SetLength(Found, Length(Found) + 1);
        Found[High(Found)] := Stop;
      end
      else if Instr.Code in [icIncTry, icRET, icRET_RAISE, icPUSH, icPUSHREF, icINVOKE, icINVOKEX,
                             icJMP..icJBREAK, icJZ, icJNZ, icJNIL, icJTABLE] then
        Break;
      Inc(Stop);
    end;
    SetLength(Funcs[i].Params, Length(Found));
    for k := 0 to High(Found) do
    begin
      ParamOf[Found[k]] := High(Found) - k;
      Instr := ctx.Intermediate.Code.Data[Found[k]];
      if Instr.Code = icPOPH then
      begin
        Param.Size     := -1;
        Param.Typ      := 'ptr';
        Param.BaseType := xtPointer;
      end else
      begin
        Param.Size     := Instr.Args[0].Arg;
        Param.BaseType := Instr.Args[1].BaseType;
        Param.Typ      := LLVMType(Param.BaseType);
        if (Param.Typ = '') or (TypeSize(Param.Typ) <> Param.Size) then
          Param.Typ := IntType(Param.Size);
        if Param.Typ = '' then Param.Typ := 'ptr'; // of the value
      end;
      Funcs[i].Params[High(Found) - k] := Param;
    end;
  end;
end;

// Which function is a class's n-th virtual method: its own, or its parent's
procedure TLLVMEmitter.FindClassTables();
var i, k, Parent: Int32;
begin
  MethodCount := 1;
  for i := 1 to High(Funcs) do
    if (Funcs[i].ClassID >= 0) and (Funcs[i].VMTIndex >= MethodCount) then
      MethodCount := Funcs[i].VMTIndex + 1;

  SetLength(Methods, ctx.Intermediate.ClassVMTs.Size);
  for i := 0 to High(Methods) do
  begin
    SetLength(Methods[i], MethodCount);
    for k := 0 to MethodCount - 1 do Methods[i][k] := -1;
  end;
  for i := 1 to High(Funcs) do
    if Funcs[i].ClassID >= 0 then
      Methods[Funcs[i].ClassID][Funcs[i].VMTIndex] := i;

  // a parent is before its children
  for i := 0 to High(Methods) do
  begin
    Parent := ctx.Intermediate.ClassVMTs.Data[i].ParentID;
    if Parent < 0 then Continue;
    for k := 0 to MethodCount - 1 do
      if Methods[i][k] < 0 then Methods[i][k] := Methods[Parent][k];
  end;
end;

// Which functions the program can reach, from its own code on, and which of them
// need a thunk: those in the table of a class that it makes objects of, and those
// whose variable is used other than to call it. The rest is not written.
procedure TLLVMEmitter.FindUsed();
var
  Todo: TIntArray;
  Count, i, k, f: Int32;
  Index: SizeInt;
  Instr: TInstruction;

  procedure Use(Func: Int32; Thunk: Boolean);
  begin
    if Thunk then Funcs[Func].Thunk := True;
    if Funcs[Func].Used then Exit;
    Funcs[Func].Used := True;
    if Count >= Length(Todo) then SetLength(Todo, 64 + 2 * Length(Todo));
    Todo[Count] := Func;
    Inc(Count);
  end;

  procedure UseClass(ID: Int32);
  var m: Int32; FreeFunc: SizeInt;
  begin
    if ClassUsed[ID] then Exit;
    ClassUsed[ID] := True;
    for m := 0 to MethodCount - 1 do
      if Methods[ID][m] >= 0 then Use(Methods[ID][m], True);
    if (ctx.Intermediate.ClassVMTs.Data[ID].FreeAddr <> -1) and
       FuncAt.Get(Str(ctx.Intermediate.ClassVMTs.Data[ID].FreeAddr), FreeFunc) then
      Use(FreeFunc, True);
  end;

begin
  SetLength(ClassUsed, Length(Methods));
  Todo  := nil;
  Count := 0;
  Use(0, False);
  if Options.KeepRoutines then
    for i := 0 to ctx.Variables.High do
      if (ctx.Variables.Data[i].VarType is XType_Method) and (ctx.Variables.Data[i].MemPos in [mpLocal, mpGlobal]) and
         (UnitOfAddr(ctx.Variables.Data[i].Addr) = 1) and
         FuncAt.Get(Str(ctx.LinkedAddr(ctx.Variables.Data[i].Addr)), Index) then
        Use(Index, True);
  while Count > 0 do
  begin
    Dec(Count);
    f := Todo[Count];
    for i := Funcs[f].First to Funcs[f].Last do
    begin
      Instr := ctx.Intermediate.Code.Data[i];
      if Instr.Code = icSPAWN then HasSpawn := True;
      if Instr.Code = icNEW   then UseClass(Instr.Args[1].Arg);
      for k := 0 to Instr.nArgs - 1 do
        if (Instr.Args[k].Pos = mpGlobal) or ((Instr.Args[k].Pos = mpLocal) and (f = 0)) then
          if FuncAt.Get(Str(Instr.Args[k].Addr), Index) then
          begin
            Use(Index, not ((Instr.Code = icINVOKE) and (k = 0) and (Instr.Args[2].Arg = Length(Funcs[Index].Params))));
            if not ((Instr.Code in [icINVOKE, icSPAWN, icCREATE_CALLBACK]) and (k = 0)) and
               not ((Instr.Code in [icMOV, icMOVH, icCOPY_GLOBAL]) and (k = 1)) then
              Funcs[Index].Replaced := True;
          end;
    end;
  end;
  for i := 1 to High(Funcs) do
    if Funcs[i].Replaced then Funcs[i].Thunk := True;
end;

// ---------------------------------------------------------------------------
// What is pushed, and which handlers are active, at each instruction
// ---------------------------------------------------------------------------

function TLLVMEmitter.NewState(const S: TLLVMState): Int32;
begin
  if StateCount >= Length(States) then SetLength(States, 64 + 2 * Length(States));
  States[StateCount] := S;
  Result := StateCount;
  Inc(StateCount);
end;

// How many addresses an instruction takes from the stack
function TLLVMEmitter.Pops(const Instr: TInstruction): Int32;
begin
  case Instr.Code of
    icINVOKE, icSPAWN: Result := Instr.Args[2].Arg;
    icINVOKE_VIRTUAL,
    icINVOKEX:         Result := Instr.Args[1].Arg;
    icFFICALL:         Result := Instr.Args[1].Arg + Instr.Args[2].Arg;
    icFFICALL_DYN:     Result := Instr.Args[1].Arg + Instr.Args[2].Arg + 1;
  else
    Result := 0;
  end;
end;

procedure TLLVMEmitter.Visit(Target, State: Int32; IsJump: Boolean);
begin
  if (Target < Funcs[Cur].First) or (Target > Funcs[Cur].Last) then
    Fail('a jump out of its function');
  if IsJump then Leader[Target] := True;

  if StateAt[Target] >= 0 then
  begin
    if StateAt[Target] = State then Exit;
    if (States[StateAt[Target]].Pushed <> States[State].Pushed) or
       (Length(States[StateAt[Target]].Tries) <> Length(States[State].Tries)) then
      Fail('two ways to instruction ' + Str(Target) + ' that differ in what is pushed');
    Exit;
  end;

  StateAt[Target] := State;
  if WorkCount >= Length(Work) then SetLength(Work, 64 + 2 * Length(Work));
  Work[WorkCount] := Target;
  Inc(WorkCount);
end;

procedure TLLVMEmitter.Flow();
var
  i, k, n, s: Int32;
  Instr: TInstruction;
  State: TLLVMState;
begin
  StateCount := 0;
  WorkCount  := 0;
  State.Pushed := '';
  State.Tries  := nil;
  if Funcs[Cur].IsImport then
    for k := 1 to Length(Funcs[Cur].Params) do State.Pushed += 'p';
  Visit(Funcs[Cur].First, NewState(State), False);

  while WorkCount > 0 do
  begin
    Dec(WorkCount);
    i := Work[WorkCount];
    At := i;
    s := StateAt[i];
    Instr := ctx.Intermediate.Code.Data[i];
    case Instr.Code of
      icJMP:
        Visit(Instr.Args[0].Arg + 1, s, True);

      icRELJMP, icJFUNC, icJCONT, icJBREAK:
        Visit(i + Instr.Args[0].Arg + 1, s, True);

      icJZ, icJNZ, icJNIL:
        begin
          Visit(i + 1, s, True);
          Visit(i + Instr.Args[1].Arg + 1, s, True);
        end;

      icJTABLE:
        begin
          n := Instr.Args[2].Arg;
          for k := i + 1 to i + 1 + n do
          begin
            StateAt[k] := -2; // the entries are part of the instruction
            Visit(k + ctx.Intermediate.Code.Data[k].Args[0].Arg + 1, s, True);
          end;
        end;

      icRET, icRET_RAISE, icRAISE: ;

      icPUSH, icPUSHREF, icPUSH_CLOSURE:
        begin
          State.Pushed := States[s].Pushed;
          State.Tries  := States[s].Tries;
          if Instr.Code = icPUSH_CLOSURE then State.Pushed += 'c'
          else                                State.Pushed += 'p';
          Visit(i + 1, NewState(State), False);
        end;

      icIncTry:
        begin
          Visit(Instr.Args[0].Arg, s, True);
          State.Pushed := States[s].Pushed;
          State.Tries  := Copy(States[s].Tries, 0, Length(States[s].Tries));
          SetLength(State.Tries, Length(State.Tries) + 1);
          State.Tries[High(State.Tries)] := i;
          Visit(i + 1, NewState(State), False);
        end;

      icDecTry:
        begin
          if Length(States[s].Tries) = 0 then Fail('DecTry without a handler');
          State.Pushed := States[s].Pushed;
          State.Tries  := Copy(States[s].Tries, 0, Length(States[s].Tries) - 1);
          Visit(i + 1, NewState(State), False);
        end;
    else
      n := Pops(Instr);
      if n = 0 then
        Visit(i + 1, s, False)
      else begin
        if n > Length(States[s].Pushed) then Fail('a call that takes more than was pushed');
        State.Pushed := Copy(States[s].Pushed, 1, Length(States[s].Pushed) - n);
        State.Tries  := States[s].Tries;
        Visit(i + 1, NewState(State), False);
      end;
    end;
  end;
end;

// ---------------------------------------------------------------------------
// The frame
// ---------------------------------------------------------------------------

// How many bytes an instruction uses of an operand in the frame, 0: not known
function OperandSize(const Instr: TInstruction; Index: Int32): Int64;
begin
  Result := 0;
  case Instr.Code of
    icPUSH, icPUSH_CLOSURE: Exit(0);
    icPOP:   if Index = 1 then Exit(Instr.Args[0].Arg);
    icFILL:  if Index = 0 then Exit(Instr.Args[1].Arg);
    icDREF:  if Index = 0 then Exit(Instr.Args[2].Arg);
    icADDR:  if Index = 1 then Exit(Instr.Args[2].Arg);
    icMOV:   if not (Instr.Args[Index].BaseType in XprSimpleTypes + XprPointerTypes) then Exit(Instr.Args[2].Arg);
    icMOVH:  if (Index = 1) and not (Instr.Args[1].BaseType in XprSimpleTypes + XprPointerTypes) then Exit(Instr.Args[2].Arg);
    icSPAWN, icCREATE_CALLBACK: if (Index = 0) and (Instr.Args[0].BaseType = xtRecord) then Exit(0);
  end;
  Result := XprTypeSize[Instr.Args[Index].BaseType];
  if Result < SizeOf(Pointer) then
    case Instr.Code of
      icMOVH, icPOPH, icPUSHREF: if Index = 0 then Result := SizeOf(Pointer);
      icADDR: if Index = 0 then Result := SizeOf(Pointer);
      icDREF: if Index = 1 then Result := SizeOf(Pointer);
      icFMA:  if Index >= 2 then Result := SizeOf(Pointer);
    end;
end;

// ADDR of a static array gives the place that item 0 would have. How far its first
// item lies from there: with a low bound of 50 that place is not in the array.
function AddrShift(const Instr: TInstruction; Index: Int32): Int64;
begin
  Result := 0;
  if (Instr.Code = icADDR) and (Index = 1) and (Instr.nArgs > 3) then Result := Instr.Args[3].Arg;
end;

procedure TLLVMEmitter.FindVars();
var
  i, j, k, n, Known: Int32;
  Size, Shift: Int64;
  Instr: TInstruction;
  All: array of TLLVMRange;
  Whole: Boolean;

  procedure AddRange(Lo, Hi: Int64);
  begin
    if n >= Length(All) then SetLength(All, 32 + 2 * Length(All));
    All[n].Lo := Lo;
    All[n].Hi := Hi;
    Inc(n);
  end;

  function InKnown(Offset: Int64): Boolean;
  var m: Int32;
  begin
    for m := 0 to Known - 1 do
      if (All[m].Lo <= Offset) and (Offset < All[m].Hi) then Exit(True);
    Result := False;
  end;

  procedure Sort(Left, Right: Int32);
  var
    a, b: Int32;
    Pivot: Int64;
    t: TLLVMRange;
  begin
    if Left >= Right then Exit;
    a := Left;
    b := Right;
    Pivot := All[(Left + Right) div 2].Lo;
    repeat
      while All[a].Lo < Pivot do Inc(a);
      while All[b].Lo > Pivot do Dec(b);
      if a <= b then
      begin
        t := All[a]; All[a] := All[b]; All[b] := t;
        Inc(a);
        Dec(b);
      end;
    until a > b;
    Sort(Left, b);
    Sort(a, Right);
  end;

begin
  Vars       := nil;
  ParamSlots := nil;
  if Cur = 0 then Exit;

  All := nil;
  n   := 0;
  k   := ctx.Intermediate.Code.Data[Funcs[Cur].First + 1].Args[3].Arg - 1;
  if (k >= 0) and (k <= High(ctx.Intermediate.FrameVars)) then
    for i := 0 to High(ctx.Intermediate.FrameVars[k]) do
      if ctx.Intermediate.FrameVars[k][i].Kind = fvStatic then
        // with the three words in front that an array view reads
        AddRange(ctx.Intermediate.FrameVars[k][i].Addr - XPR_STATIC_HEADER,
                 ctx.Intermediate.FrameVars[k][i].Addr + ctx.Intermediate.FrameVars[k][i].Size)
      else
        AddRange(ctx.Intermediate.FrameVars[k][i].Addr,
                 ctx.Intermediate.FrameVars[k][i].Addr + ctx.Intermediate.FrameVars[k][i].Size);
  Known := n;

  Whole := False;
  for i := Funcs[Cur].First to Funcs[Cur].Last do
  begin
    if StateAt[i] < 0 then Continue;
    Instr := ctx.Intermediate.Code.Data[i];
    if Instr.Code = icPOPH then
    begin
      SetLength(ParamSlots, Length(ParamSlots) + 1);
      ParamSlots[High(ParamSlots)] := Instr.Args[0].Addr;
    end;
    for j := 0 to Instr.nArgs - 1 do
    begin
      if Instr.Args[j].Pos <> mpLocal then Continue;
      Size  := OperandSize(Instr, j);
      Shift := AddrShift(Instr, j);
      if Size > 0 then
        AddRange(Instr.Args[j].Addr + Shift, Instr.Args[j].Addr + Shift + Size)
      else if not InKnown(Instr.Args[j].Addr + Shift) then
        Whole := True;
    end;
  end;
  if n = 0 then Exit;

  if Whole then
  begin
    for i := 1 to n - 1 do
    begin
      if All[i].Lo < All[0].Lo then All[0].Lo := All[i].Lo;
      if All[i].Hi > All[0].Hi then All[0].Hi := All[i].Hi;
    end;
    if All[0].Lo > 0 then All[0].Lo := 0;
    if All[0].Hi < Funcs[Cur].FrameSize then All[0].Hi := Funcs[Cur].FrameSize;
    SetLength(Vars, 1);
    Vars[0] := All[0];
    Exit;
  end;

  Sort(0, n - 1);
  k := 0;
  for i := 1 to n - 1 do
    if All[i].Lo < All[k].Hi then
    begin
      if All[i].Hi > All[k].Hi then All[k].Hi := All[i].Hi;
    end else
    begin
      Inc(k);
      All[k] := All[i];
    end;
  SetLength(Vars, k + 1);
  for i := 0 to k do Vars[i] := All[i];
end;

function TLLVMEmitter.VarAt(Offset: Int64): Int32;
var Lo, Hi, Mid: Int32;
begin
  Lo := 0;
  Hi := High(Vars);
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) div 2;
    if Offset < Vars[Mid].Lo then Hi := Mid - 1
    else if Offset >= Vars[Mid].Hi then Lo := Mid + 1
    else Exit(Mid);
  end;
  Fail('no variable at ' + Str(Offset) + ' of the frame');
  Result := -1;
end;

// ---------------------------------------------------------------------------
// Text
// ---------------------------------------------------------------------------

procedure TLLVMEmitter.Line(const S: string);
begin
  Body.Line(S);
end;

function TLLVMEmitter.Temp(): string;
begin
  Inc(Temps);
  Result := '%t' + Str(Temps);
end;

function TLLVMEmitter.NewLabel(): string;
begin
  Inc(Labels);
  Result := 'C' + Str(Labels);
end;

procedure TLLVMEmitter.StartBlock(const Name: string);
begin
  if Open then Line('br label %' + Name);
  Line(Name + ':');
  Open := True;
end;

procedure TLLVMEmitter.Jump(const Name: string);
begin
  Line('br label %' + Name);
  Open := False;
end;

// The characters of a string of the string table
function TLLVMEmitter.UseString(Index: Int64): string;
begin
  if (Index < 0) or (Index > High(StringUsed)) then Fail('a string that is not there');
  if ctx.Intermediate.StringTable[Index] = '' then Exit('null');
  // the compiler's own, which it counts as any other: a host may keep it for longer
  // than the program is there
  if Options.KeepRoutines then
    Exit('inttoptr (i64 ' + Str(Int64(PtrUInt(Pointer(ctx.Intermediate.StringTable[Index])))) + ' to ptr)');
  StringUsed[Index] := True;
  Result := 'getelementptr (i8, ptr @S' + Str(Index) + ', i64 24)';
end;

function TLLVMEmitter.UseDoc(const Name: string): Int32;
var i: Int32;
begin
  if (LastDoc >= 0) and (Docs[LastDoc] = Name) then Exit(LastDoc);
  Result := -1;
  for i := 0 to High(Docs) do
    if Docs[i] = Name then Result := i;
  if Result < 0 then
  begin
    SetLength(Docs, Length(Docs) + 1);
    Docs[High(Docs)] := Name;
    Result := High(Docs);
  end;
  LastDoc := Result;
end;

// An array header with that many items, for the range check of a static array
function TLLVMEmitter.UseRange(Count: Int64): string;
var
  i: Int32;
  Known: Boolean;
begin
  Known := False;
  for i := 0 to High(Ranges) do
    if Ranges[i] = Count then Known := True;
  if not Known then
  begin
    SetLength(Ranges, Length(Ranges) + 1);
    Ranges[High(Ranges)] := Count;
  end;
  Result := 'getelementptr (i8, ptr @R' + Str(Count) + ', i64 16)';
end;

function TLLVMEmitter.UseNative(const Name: string; IsVar: Boolean): string;
var Kind: SizeInt;
begin
  if not NativeCalls.Get(Name, Kind) then
  begin
    SetLength(NativeNames, Length(NativeNames) + 1);
    NativeNames[High(NativeNames)] := Name;
    if IsVar then NativeCalls[Name] := 2
    else          NativeCalls[Name] := 1;
  end;
  Result := '@xn_' + Name;
end;

// Where the instruction comes from, as an argument of a runtime routine: a number,
// with the file and the function in tables that EmitData writes. See Location there.
function TLLVMEmitter.Location(): string;
var
  Pos, Row, Column: Int64;
begin
  Row    := ctx.Intermediate.DocPos.Data[At].Line + 1;
  Column := ctx.Intermediate.DocPos.Data[At].Column + 1;
  if (Row < 0) or (Row >= 1 shl 20) then Row := 0;
  if (Column < 0) or (Column >= 1 shl 12) then Column := 0;
  Pos    := UseDoc(ctx.Intermediate.DocPos.Data[At].Document);
  Pos    := (Pos shl 18) or (Cur and (1 shl 18 - 1));
  Pos    := (Pos shl 20) or Row;
  Pos    := (Pos shl 12) or Column;
  Result := 'i64 ' + Str(Pos);
end;

// ---------------------------------------------------------------------------
// Operands
// ---------------------------------------------------------------------------

function TLLVMEmitter.Address(const Arg: TInstructionData): string;
var
  v: Int32;
  Name: string;
begin
  case Arg.Pos of
    mpLocal, mpGlobal:
      if (Arg.Pos = mpGlobal) or (Cur = 0) then
      begin
        if Arg.Addr = 0 then Exit('@G');
        Result := 'getelementptr (i8, ptr @G, i64 ' + Str(Arg.Addr) + ')';
      end else
      begin
        v := VarAt(Arg.Addr);
        if Arg.Addr = Vars[v].Lo then Exit('%v' + Str(v));
        Result := Temp();
        Line(Result + ' = getelementptr i8, ptr %v' + Str(v) + ', i64 ' + Str(Arg.Addr - Vars[v].Lo));
      end;

    mpHeap:
      begin
        Name := NativeName(Pointer(PtrUInt(Arg.Addr)));
        if Name <> '' then Result := UseNative(Name, True)
        else               Result := 'inttoptr (i64 ' + Str(Arg.Addr) + ' to ptr)'; // the host's
      end;

    mpConst, mpImm:
      begin
        // a constant that is passed by its address: the callee only reads it
        Result := '@K' + Str(At) + '_' + Str(Temps);
        Inc(Temps);
        if Arg.BaseType in XprStringTypes then
          Output.Line(Result + ' = private constant ptr ' + UseString(Arg.Addr))
        else if IsPointerType(Arg.BaseType) then
          Output.Line(Result + ' = private constant ptr ' + ConstantText(Arg, 'ptr'))
        else
          Output.Line(Result + ' = private constant i64 ' + ConstantText(Arg, 'i64'));
      end;
  else
    Fail('an operand of no kind');
  end;
end;

// The bits of a constant, read as that type
function TLLVMEmitter.ConstantText(const Arg: TInstructionData; const Typ: string): string;
var
  Bits, n: Int64;
  IsPtr: Boolean;
begin
  IsPtr := False;
  if Arg.Pos = mpImm then
    Bits := Arg.Arg
  else begin
    if Arg.BaseType in XprStringTypes then
    begin
      Result := UseString(Arg.Addr);
      if Typ <> 'ptr' then Result := 'ptrtoint (ptr ' + Result + ' to i64)';
      Exit;
    end;
    Bits  := ctx.Intermediate.Constants.Data[Arg.Addr].val_i64;
    IsPtr := (ctx.Intermediate.Constants.Data[Arg.Addr].Typ in XprPointerTypes) and (Bits <> 0);
  end;

  if IsPtr then
  begin
    n := StaticRangeCount(Pointer(PtrUInt(Bits)));
    if n >= 0 then
      Result := UseRange(n)
    else if NativeName(Pointer(PtrUInt(Bits))) <> '' then
      Result := UseNative(NativeName(Pointer(PtrUInt(Bits))), False)
    else
      Result := 'inttoptr (i64 ' + Str(Bits) + ' to ptr)';
    if Typ <> 'ptr' then Result := 'ptrtoint (ptr ' + Result + ' to i64)';
    Exit;
  end;

  if Typ = 'ptr' then
  begin
    if Bits = 0 then Result := 'null'
    else             Result := 'inttoptr (i64 ' + Str(Bits) + ' to ptr)';
  end
  else if Typ = 'i8'  then Result := Str(Int8(Bits and $FF))
  else if Typ = 'i16' then Result := Str(Int16(Bits and $FFFF))
  else if Typ = 'i32' then Result := Str(Int32(Bits and $FFFFFFFF))
  else if Typ = 'i64' then Result := Str(Bits)
  else if Typ = 'float' then
  begin
    Result := Temp();
    Line(Result + ' = bitcast i32 ' + Str(Int32(Bits and $FFFFFFFF)) + ' to float');
  end else
  begin
    Result := Temp();
    Line(Result + ' = bitcast i64 ' + Str(Bits) + ' to double');
  end;
end;

function TLLVMEmitter.LoadFrom(const Ptr, Typ: string): string;
begin
  Result := Temp();
  Line(Result + ' = load ' + Typ + ', ptr ' + Ptr + ', align 1');
end;

function TLLVMEmitter.Load(const Arg: TInstructionData; const Typ: string): string;
begin
  if Arg.Pos in [mpConst, mpImm] then
    Result := ConstantText(Arg, Typ)
  else
    Result := LoadFrom(Address(Arg), Typ);
end;

procedure TLLVMEmitter.StoreTo(const Ptr, Typ, Value: string);
begin
  Line('store ' + Typ + ' ' + Value + ', ptr ' + Ptr + ', align 1');
end;

procedure TLLVMEmitter.Store(const Arg: TInstructionData; const Typ, Value: string);
begin
  StoreTo(Address(Arg), Typ, Value);
  SetGood(Arg, False);
end;

// An integer operand, widened
function TLLVMEmitter.LoadInt64(const Arg: TInstructionData): string;
var Typ, Narrow: string;
begin
  Typ := LLVMType(Arg.BaseType);
  if (Typ = 'ptr') or (Typ = '') then Typ := 'i64';
  if Arg.Pos in [mpConst, mpImm] then
  begin
    if (Arg.Pos = mpConst) and (Arg.BaseType in XprUnsignedInts) and (Typ <> 'i64') then
      Exit(Str(ctx.Intermediate.Constants.Data[Arg.Addr].val_i64 and ((Int64(1) shl (8 * TypeSize(Typ))) - 1)));
    Exit(ConstantText(Arg, Typ));
  end;
  Narrow := Load(Arg, Typ);
  if Typ = 'i64' then Exit(Narrow);
  Result := Temp();
  if Arg.BaseType in XprSignedInts then
    Line(Result + ' = sext ' + Typ + ' ' + Narrow + ' to i64')
  else
    Line(Result + ' = zext ' + Typ + ' ' + Narrow + ' to i64');
end;

procedure TLLVMEmitter.CopyBytes(const Dest, Source: string; Size: Int64);
begin
  if Size <= 0 then Exit;
  Line('call void @llvm.memmove.p0.p0.i64(ptr ' + Dest + ', ptr ' + Source + ', i64 ' + Str(Size) + ', i1 false)');
end;

// Pointers that need no test before they are used: those a parameter came as,
// and those that were tested in this block
procedure TLLVMEmitter.SetGood(const Arg: TInstructionData; Good: Boolean);
var i: Int32;
begin
  if Arg.Pos <> mpLocal then Exit;
  for i := GoodCount - 1 downto 0 do
    if GoodPtrs[i] = Arg.Addr then
    begin
      if Good then Exit;
      GoodPtrs[i] := GoodPtrs[GoodCount - 1];
      Dec(GoodCount);
    end;
  if not Good then Exit;
  if GoodCount >= Length(GoodPtrs) then SetLength(GoodPtrs, 16 + 2 * Length(GoodPtrs));
  GoodPtrs[GoodCount] := Arg.Addr;
  Inc(GoodCount);
end;

function TLLVMEmitter.IsGood(const Arg: TInstructionData): Boolean;
var i: Int32;
begin
  Result := False;
  if Arg.Pos <> mpLocal then Exit;
  for i := 0 to High(ParamSlots) do
    if ParamSlots[i] = Arg.Addr then Exit(True);
  for i := 0 to GoodCount - 1 do
    if GoodPtrs[i] = Arg.Addr then Exit(True);
end;

// A pointer that is about to be used. nil, and what is a little above it (a field
// of a nil object), raises EAccessViolation.
function TLLVMEmitter.LoadPointer(const Arg: TInstructionData): string;
var c: string;
begin
  Result := Load(Arg, 'ptr');
  if IsGood(Arg) then Exit;
  c := Temp();
  Line(c + ' = icmp ult ptr ' + Result + ', inttoptr (i64 65536 to ptr)');
  ColdBranch(c, 'call void @xr_raise_nil(' + Location() + ')');
  SetGood(Arg, True);
end;

// ---------------------------------------------------------------------------
// Control
// ---------------------------------------------------------------------------

// Where an error goes from here
function TLLVMEmitter.RaiseLabel(): string;
var h: Int32;
begin
  if Length(States[StateAt[At]].Tries) = 0 then
  begin
    FailUsed := True;
    Exit('Fail');
  end;
  h := States[StateAt[At]].Tries[High(States[StateAt[At]].Tries)];
  PadUsed[h] := True;
  Result := 'P' + Str(h);
end;

// After a call: when it raised, notes that the error came by here
procedure TLLVMEmitter.CheckStatus(const Status: string);
var c: string;
begin
  c := Temp();
  Line(c + ' = icmp ne i32 ' + Status + ', 0');
  ColdBranch(c, 'call void @xr_at(' + Location() + ')');
end;

// The same for a runtime routine that has noted where it was called
procedure TLLVMEmitter.CheckFail(const Status: string);
var c, Next: string;
begin
  c    := Temp();
  Next := NewLabel();
  Line(c + ' = icmp ne i32 ' + Status + ', 0');
  Line('br i1 ' + c + ', label %' + RaiseLabel() + ', label %' + Next + UNLIKELY);
  Line(Next + ':');
end;

// In a loop: does the host want the program to stop or to wait?
procedure TLLVMEmitter.Poll();
var Asked, r, c, Ask, Next: string;
begin
  if not Options.Interruptible then Exit;
  Asked := Temp();
  c     := Temp();
  Ask   := NewLabel();
  Next  := NewLabel();
  Line(Asked + ' = load volatile i32, ptr @xr_ask');
  Line(c + ' = icmp ne i32 ' + Asked + ', 0');
  Line('br i1 ' + c + ', label %' + Ask + ', label %' + Next + UNLIKELY);
  Cold.Line(Ask + ':');
  r := Temp();
  Cold.Line(r + ' = call i32 @xr_poll()');
  c := Temp();
  Cold.Line(c + ' = icmp ne i32 ' + r + ', 0');
  Cold.Line('br i1 ' + c + ', label %' + RaiseLabel() + ', label %' + Next);
  Line(Next + ':');
end;

// When Condition holds, runs ColdCode and fails
procedure TLLVMEmitter.ColdBranch(const Condition, ColdCode: string);
var Bad, Next: string;
begin
  Bad  := NewLabel();
  Next := NewLabel();
  Line('br i1 ' + Condition + ', label %' + Bad + ', label %' + Next + UNLIKELY);
  Cold.Line(Bad + ':');
  Cold.Line(ColdCode);
  Cold.Line('br label %' + RaiseLabel());
  Line(Next + ':');
end;

// In front of each handler: Halt passes the ones that the script has written,
// which start with GET_EXCEPTION, but not a finally (IncTry with a 1)
procedure TLLVMEmitter.PadText();
var
  i, h: Int32;
  c, Outer: string;
  Instr: TInstruction;
  IsFinally: Boolean;
begin
  // an inner one uses the one around it, which came first
  for i := Funcs[Cur].Last downto Funcs[Cur].First do
  begin
    if (ctx.Intermediate.Code.Data[i].Code <> icIncTry) or not PadUsed[i] then Continue;
    Instr := ctx.Intermediate.Code.Data[i];
    h     := Instr.Args[0].Arg;
    Line('P' + Str(i) + ':');
    IsFinally := (Instr.nArgs > 1) and (Instr.Args[1].Arg = 1);
    if (ctx.Intermediate.Code.Data[h].Code = icGET_EXCEPTION) and
       (Options.Interruptible or not IsFinally) then
    begin
      At    := i;
      Outer := RaiseLabel();
      c     := Temp();
      if IsFinally then Line(c + ' = call i32 @xr_is_stopped()')
      else              Line(c + ' = call i32 @xr_is_halting()');
      Inc(Temps);
      Line('%t' + Str(Temps) + ' = icmp ne i32 ' + c + ', 0');
      Line('br i1 %t' + Str(Temps) + ', label %' + Outer + ', label %L' + Str(h) + UNLIKELY);
    end else
    begin
      // the outermost one of the program: nobody has handled it
      if (Cur = 0) and (Length(States[StateAt[i]].Tries) = 0) then Line('call void @xr_unhandled()');
      Line('br label %L' + Str(h));
    end;
  end;
  if FailUsed then
  begin
    Line('Fail:');
    Line('ret i32 1');
  end;
end;

// ---------------------------------------------------------------------------
// The pushed addresses
// ---------------------------------------------------------------------------

procedure TLLVMEmitter.Push(const Ptr: string);
var n: Int32;
begin
  n := Length(States[StateAt[At]].Pushed);
  if n >= Length(Slots) then SetLength(Slots, 16 + 2 * n);
  Slots[n].Text   := Ptr;
  Slots[n].Stored := False;
end;

// Before the block ends: another one may take them
procedure TLLVMEmitter.SaveSlots();
var i: Int32;
begin
  for i := 0 to Length(States[StateAt[At]].Pushed) - 1 do
    if not Slots[i].Stored then
    begin
      Line('store ptr ' + Slots[i].Text + ', ptr %s' + Str(i));
      Slots[i].Stored := True;
      if i >= SlotCount then SlotCount := i + 1;
    end;
end;

function TLLVMEmitter.SlotPtr(Index: Int32): string;
begin
  if Slots[Index].Text = '' then
  begin
    if Index >= SlotCount then SlotCount := Index + 1;
    Slots[Index].Text := Temp();
    Line(Slots[Index].Text + ' = load ptr, ptr %s' + Str(Index));
  end;
  Result := Slots[Index].Text;
end;

// Puts Count of them where a thunk or a native looks for them
procedure TLLVMEmitter.FillArgv(From, Count: Int32);
var
  i: Int32;
  p, a: string;
begin
  if Count > ArgvSize then ArgvSize := Count;
  for i := 0 to Count - 1 do
  begin
    p := SlotPtr(From + i);
    a := '%argv';
    if i > 0 then
    begin
      a := Temp();
      Line(a + ' = getelementptr ptr, ptr %argv, i64 ' + Str(i));
    end;
    Line('store ptr ' + p + ', ptr ' + a);
  end;
end;

// ---------------------------------------------------------------------------
// Instructions
// ---------------------------------------------------------------------------

// MOV [dest, source, size], MOVH the same to where dest points
procedure TLLVMEmitter.EmitMove(const Instr: TInstruction);
var
  Src, Dst: EExpressBaseType;
  DestPtr, v, r, SrcTyp, DstTyp: string;
  SrcSize, DstSize: Int64;

  function Dest(): string;
  begin
    if Instr.Code = icMOVH then Result := LoadPointer(Instr.Args[0])
    else                        Result := Address(Instr.Args[0]);
  end;

begin
  Dst := Instr.Args[0].BaseType;
  Src := Instr.Args[1].BaseType;

  // text
  if (Dst = xtAnsiString) and (Src = xtAnsiString) and (Instr.Args[1].Pos = mpConst) then
  begin
    Line('call void @xr_str_set(ptr ' + Dest() + ', ptr ' + UseString(Instr.Args[1].Addr) + ')');
    Exit;
  end;
  if (Dst = xtUnicodeString) and (Src = xtUnicodeString) and (Instr.Args[1].Pos = mpConst) then
  begin
    Line('call void @xr_ustr_set(ptr ' + Dest() + ', ptr ' + UseString(Instr.Args[1].Addr) + ')');
    Exit;
  end;
  if (Dst = xtAnsiString) and (Src = xtAnsiChar) then
  begin
    v := Load(Instr.Args[1], 'i8');
    Line('call void @xr_str_char(ptr ' + Dest() + ', i8 ' + v + ')');
    Exit;
  end;
  if (Dst = xtUnicodeString) and (Src = xtUnicodeChar) then
  begin
    v := Load(Instr.Args[1], 'i16');
    Line('call void @xr_ustr_char(ptr ' + Dest() + ', i16 ' + v + ')');
    Exit;
  end;
  if (Dst = xtAnsiString) and (Src = xtUnicodeChar) then
  begin
    v := Load(Instr.Args[1], 'i16');
    Line('call void @xr_str_uchar(ptr ' + Dest() + ', i16 ' + v + ')');
    Exit;
  end;
  if (Dst = xtUnicodeString) and (Src = xtAnsiChar) then
  begin
    v := Temp();
    Line(v + ' = zext i8 ' + Load(Instr.Args[1], 'i8') + ' to i16');
    Line('call void @xr_ustr_char(ptr ' + Dest() + ', i16 ' + v + ')');
    Exit;
  end;

  SrcTyp := LLVMType(Src);
  DstTyp := LLVMType(Dst);
  if (SrcTyp = '') or (DstTyp = '') then
  begin
    DestPtr := Dest();
    CopyBytes(DestPtr, Address(Instr.Args[1]), Instr.Args[2].Arg);
    Exit;
  end;
  SrcSize := TypeSize(SrcTyp);
  DstSize := TypeSize(DstTyp);

  if Dst in XprFloatTypes then
  begin
    if SrcTyp = 'ptr' then SrcTyp := 'i64';
    v := Load(Instr.Args[1], SrcTyp);
    if SrcTyp <> DstTyp then
    begin
      r := Temp();
      if Src = xtDouble then      Line(r + ' = fptrunc double ' + v + ' to float')
      else if Src = xtSingle then Line(r + ' = fpext float ' + v + ' to double')
      else if (Src in XprSignedInts) or IsPointerType(Src) then
        Line(r + ' = sitofp ' + SrcTyp + ' ' + v + ' to ' + DstTyp)
      else
        Line(r + ' = uitofp ' + SrcTyp + ' ' + v + ' to ' + DstTyp);
      v := r;
    end;
  end
  else if DstSize <= SrcSize then
  begin
    // the low bytes of it
    if not ((DstTyp = 'ptr') and (SrcTyp = 'ptr')) and not (DstTyp = 'ptr') then DstTyp := IntType(DstSize);
    v := Load(Instr.Args[1], DstTyp);
  end else
  begin
    DstTyp := IntType(DstSize);
    v := Load(Instr.Args[1], IntType(SrcSize));
    r := Temp();
    if Src in XprSignedInts then
      Line(r + ' = sext ' + IntType(SrcSize) + ' ' + v + ' to ' + DstTyp)
    else
      Line(r + ' = zext ' + IntType(SrcSize) + ' ' + v + ' to ' + DstTyp);
    v := r;
  end;

  if Instr.Code = icMOVH then StoreTo(Dest(), DstTyp, v)
  else                        Store(Instr.Args[0], DstTyp, v);
end;

// a div b, a mod b: tested for zero, and for the one quotient that has no place
procedure TLLVMEmitter.EmitDivision(const Instr: TInstruction; const Typ: string; Signed: Boolean);
var
  a, b, c, d, q, n, r, Op: string;
  Known: Boolean;
begin
  a := Load(Instr.Args[0], Typ);
  b := Load(Instr.Args[1], Typ);
  Known := (Instr.Args[1].Pos in [mpConst, mpImm]) and (b <> '0') and (b <> '-1');

  if not Known then
  begin
    c := Temp();
    Line(c + ' = icmp eq ' + Typ + ' ' + b + ', 0');
    ColdBranch(c, 'call void @xr_raise_div(' + Location() + ')');
  end;

  if Instr.Code = icDIV then Op := 'div ' else Op := 'rem ';
  if Signed then Op := 's' + Op else Op := 'u' + Op;
  r := Temp();
  if Known or not Signed then
    Line(r + ' = ' + Op + Typ + ' ' + a + ', ' + b)
  else begin
    // by -1: the lowest number has no positive one
    c := Temp();
    Line(c + ' = icmp eq ' + Typ + ' ' + b + ', -1');
    d := Temp();
    Line(d + ' = select i1 ' + c + ', ' + Typ + ' 1, ' + Typ + ' ' + b);
    if Instr.Code = icMOD then
      Line(r + ' = ' + Op + Typ + ' ' + a + ', ' + d)
    else begin
      q := Temp();
      Line(q + ' = ' + Op + Typ + ' ' + a + ', ' + d);
      n := Temp();
      Line(n + ' = sub ' + Typ + ' 0, ' + a);
      Line(r + ' = select i1 ' + c + ', ' + Typ + ' ' + n + ', ' + Typ + ' ' + q);
    end;
  end;
  Store(Instr.Args[2], Typ, r);
end;

// In 32 bits, or 64, where the processor uses the low bits of the count
procedure TLLVMEmitter.EmitShift(const Instr: TInstruction; const Typ: string; Signed: Boolean);
var
  a, b, r, Wide, Op, Extend: string;
begin
  a := Load(Instr.Args[0], Typ);
  b := Load(Instr.Args[1], Typ);
  Wide := Typ;
  if (Typ = 'i8') or (Typ = 'i16') then
  begin
    Wide := 'i32';
    if Signed then Extend := ' = sext ' else Extend := ' = zext ';
    r := Temp();
    Line(r + Extend + Typ + ' ' + a + ' to i32');
    a := r;
    r := Temp();
    Line(r + Extend + Typ + ' ' + b + ' to i32');
    b := r;
  end;
  r := Temp();
  if Wide = 'i64' then Line(r + ' = and i64 ' + b + ', 63')
  else                 Line(r + ' = and i32 ' + b + ', 31');
  b := r;

  case Instr.Code of
    icSHL: Op := 'shl ';
    icSHR: Op := 'lshr ';
  else
    Op := 'ashr ';
  end;
  r := Temp();
  Line(r + ' = ' + Op + Wide + ' ' + a + ', ' + b);
  if Wide <> Typ then
  begin
    a := r;
    r := Temp();
    Line(r + ' = trunc i32 ' + a + ' to ' + Typ);
  end;
  Store(Instr.Args[2], Typ, r);
end;

// [left, right, result]. Both are of the left one's type.
procedure TLLVMEmitter.EmitBinary(const Instr: TInstruction);
var
  Kind: EExpressBaseType;
  Typ, a, b, r, w, Op: string;
  Signed, IsFloat: Boolean;
begin
  if Instr.Args[2].BaseType in XprStringTypes then
  begin
    if (Instr.Args[0].BaseType in XprStringTypes) and (Instr.Args[1].BaseType in XprStringTypes) then
    begin
      a := Load(Instr.Args[0], 'ptr');
      b := Load(Instr.Args[1], 'ptr');
      if Instr.Args[2].BaseType = xtAnsiString then Op := '@xr_str_cat' else Op := '@xr_ustr_cat';
      Line('call void ' + Op + '(ptr ' + Address(Instr.Args[2]) + ', ptr ' + a + ', ptr ' + b + ')');
      SetGood(Instr.Args[2], False);
      Exit;
    end;
    if not IsPointerType(Instr.Args[0].BaseType) then
      Fail('text joined with what is not text');
  end;

  Kind    := Instr.Args[0].BaseType;
  Typ     := LLVMType(Kind);
  IsFloat := Kind in XprFloatTypes;
  Signed  := (Kind in XprSignedInts) or IsPointerType(Kind) or (Kind = xtBool);
  if Typ = '' then Fail('a record has no such operator');

  if Typ = 'ptr' then
  begin
    // an address stays one: LLVM then knows what it points into
    if (Instr.Code in [icADD, icSUB]) and (Instr.Args[0].Pos <> mpConst) and
       IsPointerType(Instr.Args[2].BaseType) and not IsPointerType(Instr.Args[1].BaseType) then
    begin
      a := Load(Instr.Args[0], 'ptr');
      b := Load(Instr.Args[1], 'i64');
      if Instr.Code = icSUB then
      begin
        r := Temp();
        Line(r + ' = sub i64 0, ' + b);
        b := r;
      end;
      r := Temp();
      Line(r + ' = getelementptr i8, ptr ' + a + ', i64 ' + b);
      Store(Instr.Args[2], 'ptr', r);
      Exit;
    end;
    if not (Instr.Code in [icEQ, icNEQ]) then Typ := 'i64';
  end;

  case Instr.Code of
    icDIV, icMOD:
      if not IsFloat then
      begin
        EmitDivision(Instr, Typ, Signed);
        Exit;
      end;
    icSHL, icSHR, icSAR:
      begin
        EmitShift(Instr, Typ, Signed);
        Exit;
      end;
  end;

  if (Instr.Code = icPOW) and not IsFloat then
  begin
    a := LoadInt64(Instr.Args[0]);
    // the right one is read as the left one is
    w := Load(Instr.Args[1], Typ);
    if Typ <> 'i64' then
    begin
      b := Temp();
      if Signed then Line(b + ' = sext ' + Typ + ' ' + w + ' to i64')
      else           Line(b + ' = zext ' + Typ + ' ' + w + ' to i64');
    end else
      b := w;
    r := Temp();
    Line(r + ' = call i64 @xr_ipow(i64 ' + a + ', i64 ' + b + ')');
    if Typ <> 'i64' then
    begin
      w := r;
      r := Temp();
      Line(r + ' = trunc i64 ' + w + ' to ' + Typ);
    end;
    Store(Instr.Args[2], Typ, r);
    Exit;
  end;

  a := Load(Instr.Args[0], Typ);
  b := Load(Instr.Args[1], Typ);

  if IsFloat and (Instr.Code in [icPOW, icMOD]) then
  begin
    if Typ = 'float' then
    begin
      w := Temp();
      Line(w + ' = fpext float ' + a + ' to double');
      a := w;
      w := Temp();
      Line(w + ' = fpext float ' + b + ' to double');
      b := w;
    end;
    r := Temp();
    if Instr.Code = icPOW then Op := '@xr_pow' else Op := '@xr_fmod';
    Line(r + ' = call double ' + Op + '(double ' + a + ', double ' + b + ')');
    if Typ = 'float' then
    begin
      w := r;
      r := Temp();
      Line(r + ' = fptrunc double ' + w + ' to float');
    end;
    Store(Instr.Args[2], Typ, r);
    Exit;
  end;

  Op := '';
  if IsFloat then
    case Instr.Code of
      icADD: Op := 'fadd ';
      icSUB: Op := 'fsub ';
      icMUL: Op := 'fmul ';
      icDIV: Op := 'fdiv ';
      icEQ:  Op := 'fcmp oeq ';
      icNEQ: Op := 'fcmp une ';
      icLT:  Op := 'fcmp olt ';
      icLTE: Op := 'fcmp ole ';
      icGT:  Op := 'fcmp ogt ';
      icGTE: Op := 'fcmp oge ';
    end
  else
    case Instr.Code of
      icADD: Op := 'add ';
      icSUB: Op := 'sub ';
      icMUL: Op := 'mul ';
      icBND: Op := 'and ';
      icBOR: Op := 'or ';
      icXOR: Op := 'xor ';
      icEQ:  Op := 'icmp eq ';
      icNEQ: Op := 'icmp ne ';
      icLT:  if Signed then Op := 'icmp slt ' else Op := 'icmp ult ';
      icLTE: if Signed then Op := 'icmp sle ' else Op := 'icmp ule ';
      icGT:  if Signed then Op := 'icmp sgt ' else Op := 'icmp ugt ';
      icGTE: if Signed then Op := 'icmp sge ' else Op := 'icmp uge ';
    end;
  if Op = '' then Fail('an operation that this type does not have');

  r := Temp();
  Line(r + ' = ' + Op + Typ + ' ' + a + ', ' + b);
  if Instr.Code in [icEQ, icGTE, icGT, icLT, icLTE, icNEQ] then
  begin
    w := Temp();
    Line(w + ' = zext i1 ' + r + ' to i8');
    Store(Instr.Args[2], 'i8', w);
  end else
    Store(Instr.Args[2], Typ, r);
end;

// [array, index, the template of the error]
procedure TLLVMEmitter.EmitBoundsCheck(const Instr: TInstruction);
var
  a, i, p, n, c, Bad, Next, Test: string;
  IsStr: Int32;
begin
  IsStr := Ord(Instr.Args[0].BaseType in XprStringTypes);
  a := Load(Instr.Args[0], 'ptr');
  i := LoadInt64(Instr.Args[1]);
  Bad  := NewLabel();
  Next := NewLabel();
  Test := NewLabel();

  c := Temp();
  Line(c + ' = icmp eq ptr ' + a + ', null');
  Line('br i1 ' + c + ', label %' + Bad + ', label %' + Test + UNLIKELY);
  Line(Test + ':');
  p := Temp();
  Line(p + ' = getelementptr i8, ptr ' + a + ', i64 -8');
  n := LoadFrom(p, 'i64');
  c := Temp();
  // text has its length there, an array its last index
  if IsStr = 1 then Line(c + ' = icmp uge i64 ' + i + ', ' + n)
  else begin
    p := Temp();
    Line(p + ' = add i64 ' + n + ', 1');
    Line(c + ' = icmp uge i64 ' + i + ', ' + p);
  end;
  Line('br i1 ' + c + ', label %' + Bad + ', label %' + Next + UNLIKELY);
  Line(Next + ':');

  Cold.Line(Bad + ':');
  Inc(Temps);
  Cold.Line('%t' + Str(Temps) + ' = load ptr, ptr ' + 'getelementptr (i8, ptr @G, i64 ' + Str(Instr.Args[2].Addr) + ')');
  Cold.Line('call void @xr_raise_range(ptr ' + a + ', i64 ' + i + ', i32 ' + Str(IsStr) + ', ptr %t' + Str(Temps) + ', ' + Location() + ')');
  Cold.Line('br label %' + RaiseLabel());
end;

// [function, name, how many are pushed for it]
procedure TLLVMEmitter.EmitInvoke(const Instr: TInstruction);
var
  i, f, Count, Base: Int32;
  Index: SizeInt;
  c, r, p, Func, Args, Refs: string;
begin
  Count := Instr.Args[2].Arg;
  Base  := Length(States[StateAt[At]].Pushed) - Count;

  // a function by its name
  f := -1;
  if ((Instr.Args[0].Pos = mpGlobal) or ((Instr.Args[0].Pos = mpLocal) and (Cur = 0))) and
     FuncAt.Get(Str(Instr.Args[0].Addr), Index) then
    if (Length(Funcs[Index].Params) = Count) and not Funcs[Index].Replaced then f := Index;
  if f >= 0 then
  begin
    Args := '';
    for i := 0 to Count - 1 do
    begin
      p := SlotPtr(Base + i);
      if Funcs[f].Params[i].Typ <> 'ptr' then
        p := LoadFrom(p, Funcs[f].Params[i].Typ)
      else if (Funcs[f].Params[i].Size = 8) then
        p := LoadFrom(p, 'ptr');
      if i > 0 then Args += ', ';
      Args += Funcs[f].Params[i].Typ + ' ' + p;
    end;
    r := Temp();
    Line(r + ' = call i32 @f' + Str(f) + '(' + Args + ')');
    GoodCount := 0;
    HasCalls  := True;
    CheckStatus(r);
    Exit;
  end;

  Func := Load(Instr.Args[0], 'ptr');
  c := Temp();
  Line(c + ' = icmp eq ptr ' + Func + ', null');
  ColdBranch(c, 'call void @xr_raise_nilcall(' + Location() + ')');

  Refs := 'null';
  if (Count > 0) and (States[StateAt[At]].Pushed[Base + Count] = 'c') then
  begin
    // [function, count, variables, owner]
    p := Temp();
    Line(p + ' = getelementptr i8, ptr ' + SlotPtr(Base + Count - 1) + ', i64 16');
    Refs := LoadFrom(p, 'ptr');
    Dec(Count);
  end;
  FillArgv(Base, Count);
  if ArgvSize = 0 then ArgvSize := 1;
  r := Temp();
  Line(r + ' = call i32 ' + Func + '(ptr %argv, i64 ' + Str(Count) + ', ptr ' + Refs + ')');
  GoodCount := 0;
  HasCalls  := True;
  CheckStatus(r);
end;

// [method, how many are pushed, whether the first is for the result]
procedure TLLVMEmitter.EmitInvokeVirtual(const Instr: TInstruction);
var
  Count, Base: Int32;
  Obj, c, p, Func, r: string;
begin
  Count := Instr.Args[1].Arg;
  Base  := Length(States[StateAt[At]].Pushed) - Count;
  Obj   := LoadFrom(SlotPtr(Base + Instr.Args[2].Arg), 'ptr');
  c := Temp();
  Line(c + ' = icmp ult ptr ' + Obj + ', inttoptr (i64 65536 to ptr)');
  ColdBranch(c, 'call void @xr_raise_nilcall(' + Location() + ')');

  p := Temp();
  Line(p + ' = getelementptr i8, ptr ' + Obj + ', i64 -24');
  c := LoadFrom(p, 'i64');
  p := Temp();
  Line(p + ' = getelementptr [' + Str(MethodCount) + ' x ptr], ptr @VMT, i64 ' + c + ', i64 ' + Str(Instr.Args[0].Arg));
  Func := LoadFrom(p, 'ptr');
  c := Temp();
  Line(c + ' = icmp eq ptr ' + Func + ', null');
  ColdBranch(c, 'call void @xr_raise_abstract(' + Location() + ')');

  FillArgv(Base, Count);
  r := Temp();
  Line(r + ' = call i32 ' + Func + '(ptr %argv, i64 ' + Str(Count) + ', ptr null)');
  GoodCount := 0;
  HasCalls  := True;
  CheckStatus(r);
end;

// INVOKEX, a routine of the runtime: [routine, how many are pushed, has a result]
procedure TLLVMEmitter.EmitNative(const Instr: TInstruction);
var
  Count, Base: Int32;
  Name, r, Params, Res: string;
begin
  Count := Instr.Args[1].Arg;
  Base  := Length(States[StateAt[At]].Pushed) - Count;
  Name  := NativeName(Pointer(PtrUInt(Instr.Args[0].Addr)));

  Params := 'null';
  Res    := 'null';
  if Instr.Args[2].Arg <> 0 then
  begin
    Res := SlotPtr(Base);
    Inc(Base);
    Dec(Count);
  end;
  if Count > 0 then
  begin
    FillArgv(Base, Count);
    Params := '%argv';
  end;
  r := Temp();
  if Name <> '' then
    Line(r + ' = call i32 ' + UseNative(Name, False) + '(ptr ' + Params + ', ptr ' + Res + ')')
  else // the host's
    Line(r + ' = call i32 @xr_host_call(ptr inttoptr (i64 ' + Str(Instr.Args[0].Addr) + ' to ptr), ptr ' + Params + ', ptr ' + Res + ')');
  GoodCount := 0;
  CheckStatus(r);
end;

function TLLVMEmitter.FindImport(const Instr: TInstruction): Int32;
var i: Int32;
begin
  for i := 0 to High(ctx.NativeCalls) do
    if ctx.NativeCalls[i].Import = Pointer(PtrUInt(Instr.Args[0].Arg)) then Exit(i);
  Fail('a C function that is not known');
  Result := -1;
end;

// FPC takes care of its references
function IsManagedInFPC(T: XType): Boolean;
var i: Int32;
begin
  if T is XType_StaticArray then Exit(IsManagedInFPC(XType_StaticArray(T).ItemType));
  if T is XType_Record then
    for i := 0 to XType_Record(T).FieldTypes.High do
      if IsManagedInFPC(XType_Record(T).FieldTypes.Data[i]) then Exit(True);
  Result := T.BaseType in [xtAnsiString, xtUnicodeString, xtArray];
end;

// A record of one floating point field. FPC passes it as that field, C as a whole number
function IsOneFloat(T: XType): Boolean;
begin
  if (T is XType_StaticArray) or (T is XType_Set) then Exit(False);
  if not (T is XType_Record) then Exit(False);
  if XType_Record(T).FieldTypes.Size <> 1 then Exit(False);
  T := XType_Record(T).FieldTypes.Data[0];
  Result := (T.BaseType in [xtSingle, xtDouble]) or IsOneFloat(T);
end;

// How C, and FPC, return a T. '': at an address that they are given in front
function ResultType(T: XType): string;
begin
  if (T is XType_StaticArray) or IsManagedInFPC(T) then Exit('');
  if (T is XType_Set) and not XType_Set(T).IsSmall() then Exit('');
  Result := LLVMType(T.BaseType);
  if Result = '' then Result := IntType(T.Size());
end;

// How they pass a T by value. '': the address of one that is the callee's
function ParameterType(T: XType; IsConst: Boolean): string;
begin
  if T is XType_StaticArray then Exit('');
  if (T is XType_Set) and not XType_Set(T).IsSmall() then Exit('');
  Result := LLVMType(T.BaseType);
  if (Result = '') and (not IsConst or (T is XType_Set)) then Result := IntType(T.Size());
end;

// A call as C makes it. Records of a size that fits a register go in one, others
// by the address of a copy.
procedure TLLVMEmitter.EmitCCall(const Func: string; Typ: XType_Method; Base, Count: Int32; HasResult: Boolean; ConstArgs: UInt64);
var
  IsConst, Both: Boolean;
  i, First: Int32;
  T: XType;
  Args, a, p, r, LT, Res, ResTyp, c, Ext, Bad, Next, Where: string;

  procedure Arg(const S: string);
  begin
    if Args <> '' then Args += ', ';
    Args += S;
  end;

begin
  Args   := '';
  Res    := '';
  ResTyp := 'void';
  if HasResult then
  begin
    Res := SlotPtr(Base);
    Inc(Base);
    ResTyp := ResultType(Typ.ReturnType);
    if ResTyp = '' then
    begin
      Arg('ptr ' + Res);
      ResTyp := 'void';
      Res    := '';
    end;
  end;

  First := Length(Typ.Params) - Count;
  Both  := False;
  for i := 0 to Count - 1 do
  begin
    p := SlotPtr(Base + i);
    T := nil;
    if First + i >= 0 then T := Typ.Params[First + i];
    if (T = nil) or (Typ.Passing[First + i] = pbRef) or (T is XType_StaticArray) then
    begin
      Arg('ptr ' + p);
      Continue;
    end;
    IsConst := (i < 64) and (ConstArgs and (UInt64(1) shl i) <> 0);
    LT := ParameterType(T, IsConst);
    if LT = '' then
    begin
      if IsConst then
      begin
        Arg('ptr ' + p);
        Continue;
      end else
      begin
        a := '%b' + Str(Length(Extras));
        SetLength(Extras, Length(Extras) + 1);
        Extras[High(Extras)] := a + ' = alloca [' + Str(T.Size()) + ' x i8], align 16';
        CopyBytes(a, p, T.Size());
        Arg('ptr ' + a);
        Continue;
      end;
    end;
    if IsOneFloat(T) then
    begin
      Both := True;
      a := LoadFrom(p, LT);
      if LT <> 'i64' then
      begin
        r := Temp();
        Line(r + ' = zext ' + LT + ' ' + a + ' to i64');
        a := r;
      end;
      r := Temp();
      Line(r + ' = bitcast i64 ' + a + ' to double');
      Arg('double ' + r);
      Continue;
    end;
    Ext := '';
    if (LT = 'i8') or (LT = 'i16') then
      if T.BaseType in XprSignedInts then Ext := ' signext' else Ext := ' zeroext';
    a := LoadFrom(p, LT);
    Arg(LT + Ext + ' ' + a);
  end;

  // a `...` function takes a number in both kinds of registers, on Windows
  if Both then ResTyp := ResTyp + ' (...)';
  if Res <> '' then
  begin
    r := Temp();
    Line(r + ' = call ' + ResTyp + ' ' + Func + '(' + Args + ')');
    ResTyp := ResultType(Typ.ReturnType);
    StoreTo(Res, ResTyp, r);
  end else
    Line('call ' + ResTyp + ' ' + Func + '(' + Args + ')');
  GoodCount := 0;
  HasCalls  := True; // that may call the program

  // it may have called a function of the script that raised
  c := LoadFrom('@xr_callback_error', 'i32');
  r := Temp();
  Line(r + ' = icmp ne i32 ' + c + ', 0');
  Bad  := NewLabel();
  Next := NewLabel();
  Line('br i1 ' + r + ', label %' + Bad + ', label %' + Next + UNLIKELY);
  Line(Next + ':');
  c := Temp();
  Cold.Line(Bad + ':');
  // the declaration of an imported function is not a place in the trace
  if Funcs[Cur].IsImport then Where := 'i64 0' else Where := Location();
  Cold.Line(c + ' = call i32 @xr_after_native(' + Where + ')');
  r := Temp();
  Cold.Line(r + ' = icmp ne i32 ' + c + ', 0');
  Cold.Line('br i1 ' + r + ', label %' + RaiseLabel() + ', label %' + Next);
end;

// FFICALL [import, count, has a result], FFICALL_DYN with the address pushed last
procedure TLLVMEmitter.EmitImport(const Instr: TInstruction);
var
  n, Count, Base: Int32;
  Func, c, Get, Next, r: string;
begin
  n     := FindImport(Instr);
  Count := Instr.Args[1].Arg;
  Base  := Length(States[StateAt[At]].Pushed) - Pops(Instr);

  if Instr.Code = icFFICALL_DYN then
  begin
    Func := LoadFrom(SlotPtr(Length(States[StateAt[At]].Pushed) - 1), 'ptr');
    c := Temp();
    Line(c + ' = icmp eq ptr ' + Func + ', null');
    ColdBranch(c, 'call void @xr_raise_nilcall(' + Location() + ')');
  end else
  begin
    // found the first time that it is called
    ImportUsed[n] := True;
    Get  := NewLabel();
    Next := NewLabel();
    SaveSlots();
    c := Temp();
    Line(c + ' = load ptr, ptr @I' + Str(n));
    r := Temp();
    Line(r + ' = icmp eq ptr ' + c + ', null');
    Line('br i1 ' + r + ', label %' + Get + ', label %' + Next + UNLIKELY);
    Line(Get + ':');
    r := Temp();
    Line(r + ' = call i32 @xr_import(ptr @I' + Str(n) + ', ptr @IL' + Str(n) + ', ptr @IS' + Str(n) + ', ' + Location() + ')');
    CheckFail(r);
    StartBlock(Next);
    Func := Temp();
    Line(Func + ' = load ptr, ptr @I' + Str(n));
  end;
  EmitCCall(Func, XType_Method(ctx.NativeCalls[n].Typ), Base, Count, Instr.Args[2].Arg <> 0,
            PXprNativeImport(ctx.NativeCalls[n].Import)^.ConstArgs);
end;

// [function or closure, what C passes, the native pointer]
procedure TLLVMEmitter.EmitCallback(const Instr: TInstruction);
var
  n: Int32;
  Info: PXprCallbackTypeInfo;
  Src, Func, r, p, Count, Refs: string;
begin
  n := Length(Callbacks);
  SetLength(Callbacks, n + 1);
  Callbacks[n] := At;
  Info := PXprCallbackTypeInfo(PtrUInt(Instr.Args[1].Arg));

  r := Temp();
  if Info^.Shared then
  begin
    Func := Load(Instr.Args[0], 'ptr');
    Line(r + ' = call ptr @xr_shared_callback(ptr @cb' + Str(n) + ', ptr ' + Func + ')');
  end else
  begin
    Src  := Address(Instr.Args[0]);
    Func := LoadFrom(Src, 'ptr');
    p := Temp();
    Line(p + ' = getelementptr i8, ptr ' + Src + ', i64 8');
    Count := LoadFrom(p, 'i64');
    p := Temp();
    Line(p + ' = getelementptr i8, ptr ' + Src + ', i64 16');
    Refs := LoadFrom(p, 'ptr');
    Inc(Temps);
    r := '%t' + Str(Temps);
    Line(r + ' = call ptr @xr_callback(ptr @cb' + Str(n) + ', ptr ' + Func + ', i64 ' + Count + ', ptr ' + Refs + ')');
  end;
  Store(Instr.Args[2], 'ptr', r);
end;

// [function or closure, handle, how many are pushed]
procedure TLLVMEmitter.EmitSpawn(const Instr: TInstruction);
var
  Count: Int32;
  Src, Func, p, n, Refs, r: string;
begin
  Count := Instr.Args[2].Arg;
  FillArgv(Length(States[StateAt[At]].Pushed) - Count, Count);
  if ArgvSize = 0 then ArgvSize := 1;
  Refs := 'null';
  n    := '0';
  Src  := Address(Instr.Args[0]);
  Func := LoadFrom(Src, 'ptr');
  if Instr.Args[0].BaseType <> xtMethod then
  begin
    p := Temp();
    Line(p + ' = getelementptr i8, ptr ' + Src + ', i64 8');
    n := LoadFrom(p, 'i64');
    p := Temp();
    Line(p + ' = getelementptr i8, ptr ' + Src + ', i64 16');
    Refs := LoadFrom(p, 'ptr');
  end;
  r := Temp();
  Line(r + ' = call i64 @xr_spawn(ptr ' + Func + ', i64 ' + Str(Count) + ', ptr %argv, i64 ' + n + ', ptr ' + Refs + ')');
  Store(Instr.Args[1], 'i64', r);
end;

// [subject, low, count], then a jump for each and one for the rest
procedure TLLVMEmitter.EmitTable(const Instr: TInstruction);
var
  k, n: Int32;
  v: string;

  function Target(Index: Int32): string;
  begin
    Index  := At + 1 + Index;
    Result := '%L' + Str(Index + ctx.Intermediate.Code.Data[Index].Args[0].Arg + 1);
  end;

begin
  n := Instr.Args[2].Arg;
  if Instr.Args[0].BaseType = xtInt32 then v := LoadInt64(Instr.Args[0])
  else                                     v := Load(Instr.Args[0], 'i64');
  SaveSlots();
  Line('switch i64 ' + v + ', label ' + Target(n) + ' [');
  for k := 0 to n - 1 do
    Line('i64 ' + Str(Instr.Args[1].Arg + k) + ', label ' + Target(k));
  Line(']');
  Open := False;
end;

procedure TLLVMEmitter.EmitPop(const Instr: TInstruction);
var p: Int32;
begin
  p := ParamOf[At];
  if p < 0 then Fail('an argument taken in the middle of a function');
  if Instr.Code = icPOPH then
    Store(Instr.Args[0], 'ptr', '%a' + Str(p))
  else if (Funcs[Cur].Params[p].Typ = 'ptr') and (Funcs[Cur].Params[p].Size <> 8) then
    CopyBytes(Address(Instr.Args[1]), '%a' + Str(p), Instr.Args[0].Arg)
  else
    Store(Instr.Args[1], Funcs[Cur].Params[p].Typ, '%a' + Str(p));
end;

procedure TLLVMEmitter.EmitInstruction(const Instr: TInstruction);
var
  a, b, r, v, Suffix: string;
  Kind: Int32;
  n: Int64;
  Arg: TInstructionData;

  function CountedSuffix(): string;
  begin
    Kind := ManagedKind(Instr.Args[0].BaseType);
    case Kind of
      1: Result := 'str';
      2: Result := 'ustr';
      3: Result := 'arr';
      4: Result := 'obj';
    else
      Result := '';
      Fail('a reference that is not counted');
    end;
  end;

begin
  case Instr.Code of
    icNOOP, icERROR, icPASS, icNEWFRAME, icDecTry: ;

    icIncTry: SaveSlots(); // the handler finds them in memory

    icJMP:
      begin
        if Instr.Args[0].Arg + 1 <= At then Poll();
        SaveSlots();
        Jump('L' + Str(Instr.Args[0].Arg + 1));
      end;

    icRELJMP, icJFUNC, icJCONT, icJBREAK:
      begin
        if Instr.Args[0].Arg < 0 then Poll();
        SaveSlots();
        Jump('L' + Str(At + Instr.Args[0].Arg + 1));
      end;

    icJZ, icJNZ, icJNIL:
      begin
        if Instr.Args[1].Arg < 0 then Poll();
        r := Temp();
        if Instr.Code = icJNIL then
        begin
          v := Load(Instr.Args[0], 'ptr');
          r := Temp();
          Line(r + ' = icmp eq ptr ' + v + ', null');
        end else
        begin
          v := Load(Instr.Args[0], 'i8');
          r := Temp();
          if Instr.Code = icJZ then Line(r + ' = icmp eq i8 ' + v + ', 0')
          else                      Line(r + ' = icmp ne i8 ' + v + ', 0');
        end;
        SaveSlots();
        Line('br i1 ' + r + ', label %L' + Str(At + Instr.Args[1].Arg + 1) + ', label %L' + Str(At + 1));
        Open := False;
      end;

    icJTABLE: EmitTable(Instr);

    icRET:
      begin
        Line('ret i32 0');
        Open := False;
      end;

    icRET_RAISE:
      begin
        Line('ret i32 1');
        Open := False;
      end;

    icPUSH, icPUSH_CLOSURE: Push(Address(Instr.Args[0]));
    icPUSHREF:              Push(Load(Instr.Args[0], 'ptr'));
    icPOP, icPOPH:          EmitPop(Instr);

    icINVOKE:         EmitInvoke(Instr);
    icINVOKE_VIRTUAL: EmitInvokeVirtual(Instr);
    icINVOKEX:        EmitNative(Instr);
    icFFICALL,
    icFFICALL_DYN:    EmitImport(Instr);
    icCREATE_CALLBACK: EmitCallback(Instr);
    icSPAWN:          EmitSpawn(Instr);

    icLOAD_GLOBAL:
      begin
        Store(Instr.Args[0], 'ptr', 'getelementptr (i8, ptr @G, i64 ' + Str(Instr.Args[1].Addr) + ')');
        SetGood(Instr.Args[0], True);
      end;

    icCOPY_GLOBAL:
      Store(Instr.Args[0], 'ptr', LoadFrom('getelementptr (i8, ptr @G, i64 ' + Str(Instr.Args[1].Addr) + ')', 'ptr'));

    icFILL:
      begin
        a := Address(Instr.Args[0]);
        if (Instr.Args[2].Arg = 0) and (IntType(Instr.Args[1].Arg) <> '') then
        begin
          if Instr.Args[1].Arg = 8 then StoreTo(a, 'ptr', 'null')
          else                          StoreTo(a, IntType(Instr.Args[1].Arg), '0');
        end else
          Line('call void @llvm.memset.p0.i64(ptr ' + a + ', i8 ' + Str(Instr.Args[2].Arg and $FF) + ', i64 ' + Str(Instr.Args[1].Arg) + ', i1 false)');
        GoodCount := 0;
      end;

    icMOV, icMOVH: EmitMove(Instr);

    icADDR:
      begin
        n := AddrShift(Instr, 1);
        Arg := Instr.Args[1];
        Arg.Addr := Arg.Addr + n;
        a := Address(Arg);
        if n <> 0 then
        begin
          b := Temp();
          Line(b + ' = getelementptr i8, ptr ' + a + ', i64 ' + Str(-n));
          a := b;
        end;
        Store(Instr.Args[0], 'ptr', a);
        SetGood(Instr.Args[0], True);
      end;

    icDREF:
      begin
        a := LoadPointer(Instr.Args[1]);
        v := LLVMType(Instr.Args[0].BaseType);
        if (v = '') or (TypeSize(v) <> Instr.Args[2].Arg) then v := IntType(Instr.Args[2].Arg);
        if v <> '' then
          Store(Instr.Args[0], v, LoadFrom(a, v))
        else begin
          CopyBytes(Address(Instr.Args[0]), a, Instr.Args[2].Arg);
          GoodCount := 0;
        end;
      end;

    icFMA:
      begin
        // [index, size, base, result]
        a := Load(Instr.Args[2], 'ptr');
        v := LoadInt64(Instr.Args[0]);
        if Instr.Args[1].Arg <> 1 then
        begin
          b := Temp();
          Line(b + ' = mul i64 ' + v + ', ' + Str(Instr.Args[1].Arg));
          v := b;
        end;
        r := Temp();
        Line(r + ' = getelementptr i8, ptr ' + a + ', i64 ' + v);
        Store(Instr.Args[3], 'ptr', r);
        // the array has been found to have that item
        if (At > 0) and (ctx.Intermediate.Code.Data[At - 1].Code = icBCHK) and (StateAt[At - 1] >= 0) and
           (ctx.Intermediate.Code.Data[At - 1].Args[0].Addr = Instr.Args[2].Addr) then
          SetGood(Instr.Args[3], True);
      end;

    icBCHK: EmitBoundsCheck(Instr);

    icADD..icSAR: EmitBinary(Instr);

    icINCLOCK:
      begin
        Suffix := CountedSuffix();
        Line('call void @xr_incref_' + Suffix + '(ptr ' + Load(Instr.Args[0], 'ptr') + ')');
      end;
    icDECLOCK:
      begin
        Suffix := CountedSuffix();
        Line('call void @xr_decref_' + Suffix + '(ptr ' + Address(Instr.Args[0]) + ')');
        SetGood(Instr.Args[0], False);
      end;
    icREFCNT:
      begin
        // [address of the variable, what it is about to get]: the same one stays as it is
        Suffix := CountedSuffix();
        a := LoadPointer(Instr.Args[0]);
        v := Load(Instr.Args[1], 'ptr');
        b := LoadFrom(a, 'ptr');
        r := Temp();
        Line(r + ' = icmp eq ptr ' + b + ', ' + v);
        a := '';
        b := NewLabel();
        a := NewLabel();
        Line('br i1 ' + r + ', label %' + a + ', label %' + b);
        Line(b + ':');
        Line('call void @xr_incref_' + Suffix + '(ptr ' + v + ')');
        Line('call void @xr_decref_' + Suffix + '(ptr ' + Load(Instr.Args[0], 'ptr') + ')');
        Line('br label %' + a);
        Line(a + ':');
      end;
    icUNIQUE_LIT:
      begin
        if Instr.Args[1].Arg = 0 then a := Address(Instr.Args[0])
        else                          a := LoadPointer(Instr.Args[0]);
        Line('call void @xr_str_unique(ptr ' + a + ')');
        SetGood(Instr.Args[0], False);
      end;

    icNEW:
      begin
        r := Temp();
        Line(r + ' = call ptr @xr_new(i64 ' + Str(Instr.Args[1].Arg) + ', i64 ' + Str(Instr.Args[2].Arg) + ')');
        Store(Instr.Args[0], 'ptr', r);
        SetGood(Instr.Args[0], True);
      end;
    icRELEASE:
      Line('call void @xr_release(ptr ' + Address(Instr.Args[0]) + ')');
    icDYNCAST:
      begin
        r := Temp();
        v := Load(Instr.Args[1], 'ptr');
        a := Address(Instr.Args[0]);
        Line(r + ' = call i32 @xr_cast(ptr ' + a + ', ptr ' + v + ', i32 ' + Str(Instr.Args[2].i32) + ', ' + Location() + ')');
        SetGood(Instr.Args[0], False);
        CheckFail(r);
      end;
    icIS:
      begin
        v := Load(Instr.Args[1], 'ptr');
        r := Temp();
        Line(r + ' = call i8 @xr_is(ptr ' + v + ', i32 ' + Str(Instr.Args[2].i32) + ')');
        Store(Instr.Args[0], 'i8', r);
      end;

    icRAISE:
      begin
        v := Load(Instr.Args[0], 'ptr');
        Line('call void @xr_raise(ptr ' + v + ', ' + Location() + ')');
        SaveSlots();
        Jump(RaiseLabel());
      end;
    icGET_EXCEPTION:
      begin
        Line('call void @xr_get_exception(ptr ' + Address(Instr.Args[0]) + ')');
        SetGood(Instr.Args[0], False);
      end;
    icUNSET_EXCEPTION:
      Line('call void @xr_unset_exception()');
    icSET_ERRHANDLER:
      Line('call void @xr_set_template(i32 ' + Str(Instr.Args[1].Arg) + ', ptr ' + Load(Instr.Args[0], 'ptr') + ')');

    icPRINT:
      begin
        v := 'null';
        if Instr.Args[1].Arg <> 0 then v := Load(Instr.Args[0], 'ptr');
        Line('call void @xr_print(ptr ' + v + ')');
      end;
  else
    Fail('an instruction (' + Str(Ord(Instr.Code)) + ') that is not made into LLVM code');
  end;
end;

procedure TLLVMEmitter.EmitFunction(Index: Int32);
var
  i, k: Int32;
  Size: Int64;
  s, Header, Where: string;
begin
  Cur       := Index;
  Temps     := 0;
  Labels    := 0;
  Open      := True;
  FailUsed  := False;
  ArgvSize  := 0;
  SlotCount := 0;
  GoodCount := 0;
  Extras    := nil;
  HasCalls  := False;
  Body.Clear();
  Cold.Clear();

  Flow();
  FindVars();

  if Funcs[Index].IsImport then
  begin
    if Length(Slots) < Length(Funcs[Index].Params) then SetLength(Slots, Length(Funcs[Index].Params));
    for k := 0 to High(Funcs[Index].Params) do
    begin
      Slots[k].Text   := '%a' + Str(k);
      Slots[k].Stored := False;
    end;
  end;

  for i := Funcs[Index].First to Funcs[Index].Last do
  begin
    if StateAt[i] < 0 then Continue;
    At := i;
    if Leader[i] then
    begin
      if Open then SaveSlots();
      StartBlock('L' + Str(i));
      GoodCount := 0;
      k := Length(States[StateAt[i]].Pushed);
      if k > Length(Slots) then SetLength(Slots, k + 16);
      for k := 0 to Length(States[StateAt[i]].Pushed) - 1 do
      begin
        Slots[k].Text   := '';
        Slots[k].Stored := True;
      end;
    end;
    EmitInstruction(ctx.Intermediate.Code.Data[i]);
  end;
  if Open then Line('unreachable');
  PadText();

  // the start, now that it is known what it needs
  At    := Funcs[Index].First;
  Where := '';
  if Funcs[Index].FrameSize > STACK_RESERVE div 4 then HasCalls := True;
  if HasCalls then Where := Location(); // (it is written now)
  if Index = 0 then Header := 'define internal i32 @xm_body('
  else              Header := 'define internal i32 @f' + Str(Index) + '(';
  for k := 0 to High(Funcs[Index].Params) do
  begin
    if k > 0 then Header += ', ';
    Header += Funcs[Index].Params[k].Typ + ' %a' + Str(k);
  end;
  Output.Line(Header + ') #0 {');
  for i := 0 to High(Vars) do
  begin
    Size := Vars[i].Hi - Vars[i].Lo;
    s    := '%v' + Str(i);
    if (Size = 8) or (Size = 4) or (Size = 2) or (Size = 1) then
    begin
      Output.Line(s + ' = alloca ' + IntType(Size) + ', align 8');
      Output.Line('store ' + IntType(Size) + ' 0, ptr ' + s);
    end else
    begin
      Output.Line(s + ' = alloca [' + Str(Size) + ' x i8], align 16');
      Output.Line('call void @llvm.memset.p0.i64(ptr align 16 ' + s + ', i8 0, i64 ' + Str(Size) + ', i1 false)');
    end;
  end;
  if ArgvSize > 0 then Output.Line('%argv = alloca [' + Str(ArgvSize) + ' x ptr], align 16');
  for i := 0 to SlotCount - 1 do
    Output.Line('%s' + Str(i) + ' = alloca ptr');
  for i := 0 to High(Extras) do Output.Line(Extras[i]);
  if HasCalls then
  begin
    // [gs:$1478] is the end of this thread's stack
    Output.Line('%sp = call ptr @llvm.frameaddress.p0(i32 0)');
    Output.Line('%end = load ptr, ptr addrspace(256) inttoptr (i64 5240 to ptr addrspace(256))');
    Output.Line('%low = getelementptr i8, ptr %end, i64 ' + Str(STACK_RESERVE + Funcs[Index].FrameSize * 2));
    Output.Line('%over = icmp ult ptr %sp, %low');
    Output.Line('br i1 %over, label %Over, label %Start' + UNLIKELY);
    Output.Line('Over:');
    Output.Line('call void @xr_raise_stack(' + Where + ')');
    Output.Line('ret i32 1');
    Output.Line('Start:');
  end;
  Output.AddAll(Body);
  Output.AddAll(Cold);
  Output.Line('}');
end;

// The function as a value: it finds its arguments itself
procedure TLLVMEmitter.EmitThunk(Index: Int32);
var
  k: Int32;
  s, Args, Typ: string;
begin
  s := Str(Index);
  Output.Line('define internal i32 @t' + s + '(ptr %args, i64 %n, ptr %refs) #0 {');
  Args := '';
  for k := 0 to High(Funcs[Index].Params) do
  begin
    // args[k] or refs[k - n]
    s := Str(k);
    Output.Line('%c' + s + ' = icmp sgt i64 %n, ' + s);
    Output.Line('%i' + s + ' = sub i64 ' + s + ', %n');
    Output.Line('%x' + s + ' = getelementptr ptr, ptr %args, i64 ' + s);
    Output.Line('%y' + s + ' = getelementptr ptr, ptr %refs, i64 %i' + s);
    Output.Line('%z' + s + ' = select i1 %c' + s + ', ptr %x' + s + ', ptr %y' + s);
    Output.Line('%p' + s + ' = load ptr, ptr %z' + s);
    Typ := Funcs[Index].Params[k].Typ;
    if Args <> '' then Args += ', ';
    if (Typ <> 'ptr') or (Funcs[Index].Params[k].Size = 8) then
    begin
      Output.Line('%u' + s + ' = load ' + Typ + ', ptr %p' + s + ', align 1');
      Args += Typ + ' %u' + s;
    end else
      Args += 'ptr %p' + s;
  end;
  Output.Line('%r = call i32 @f' + Str(Index) + '(' + Args + ')');
  Output.Line('ret i32 %r');
  Output.Line('}');
end;

// What C calls for one of the script's functions. ctx is [thunk, count, variables].
procedure TLLVMEmitter.EmitCallbackStub(Index: Int32);
var
  Info: PXprCallbackTypeInfo;
  i, n: Int32;
  Ret, Params, T, s: string;
begin
  Info := PXprCallbackTypeInfo(PtrUInt(ctx.Intermediate.Code.Data[Callbacks[Index]].Args[1].Arg));
  Ret := 'void';
  if Info^.HasReturn then
  begin
    Ret := LLVMType(Info^.RetType);
    if Ret = '' then Fail('a callback that returns a record');
  end;
  Params := 'ptr nest %ctx';
  for i := 0 to Info^.ArgCount - 1 do
  begin
    T := LLVMType(Info^.ArgTypes[i]);
    if T = '' then Fail('a callback that takes a record');
    Params += ', ' + T + ' %a' + Str(i);
  end;
  Output.Line('define internal ' + Ret + ' @cb' + Str(Index) + '(' + Params + ') #0 {');
  n := Info^.ArgCount + Ord(Info^.HasReturn);
  Output.Line('%argv = alloca [' + Str(n + 1) + ' x ptr], align 16');
  if Info^.HasReturn then
  begin
    Output.Line('%res = alloca i64, align 8');
    Output.Line('store i64 0, ptr %res');
    Output.Line('store ptr %res, ptr %argv');
  end;
  for i := 0 to Info^.ArgCount - 1 do
  begin
    s := Str(i);
    T := LLVMType(Info^.ArgTypes[i]);
    Output.Line('%v' + s + ' = alloca i64, align 8');
    Output.Line('store ' + T + ' %a' + s + ', ptr %v' + s);
    Output.Line('%x' + s + ' = getelementptr ptr, ptr %argv, i64 ' + Str(i + Ord(Info^.HasReturn)));
    if Info^.ArgIsRef[i] then
      Output.Line('store ptr %a' + s + ', ptr %x' + s)
    else
      Output.Line('store ptr %v' + s + ', ptr %x' + s);
  end;
  Output.Line('%f = load ptr, ptr %ctx');
  Output.Line('%qr = getelementptr i8, ptr %ctx, i64 16');
  Output.Line('%refs = load ptr, ptr %qr');
  Output.Line('%save = alloca [2 x ptr]');
  Output.Line('call void @xr_enter_callback(ptr %save)');
  Output.Line('%s = call i32 %f(ptr %argv, i64 ' + Str(n) + ', ptr %refs)');
  Output.Line('%c = icmp ne i32 %s, 0');
  Output.Line('br i1 %c, label %Bad, label %Done');
  Output.Line('Bad:');
  Output.Line('call void @xr_callback_failed()');
  Output.Line('br label %Done');
  Output.Line('Done:');
  Output.Line('call void @xr_leave_callback(ptr %save)');
  if Info^.HasReturn then
  begin
    Output.Line('%r = load ' + Ret + ', ptr %res');
    Output.Line('ret ' + Ret + ' %r');
  end else
    Output.Line('ret void');
  Output.Line('}');
end;

// How FPC passes it
function EventParameter(const Event: TEmitEvent; Index: Int32): string;
var
  T: XType;
  k: Int32;
begin
  k := Length(Event.Sig.Params) - Event.Sig.RealParamcount + Index;
  if Event.Sig.Passing[k] = pbRef then Exit('');
  T := Event.Sig.Params[k];
  Result := ParameterType(T, (Index < 64) and (Event.ConstArgs and (UInt64(1) shl Index) <> 0));
  if (Result <> '') and IsOneFloat(T) then
    if Result = 'i64' then Result := 'double' else Result := 'float';
end;

// The Code of a TMethod for a method of the program: Data, which comes first, is the
// address of its value. An address for the result comes behind that.
procedure TLLVMEmitter.EmitEvent(Index: Int32);
var
  Sig: XType_Method;
  i, Count: Int32;
  Ret, Params, LT, s: string;
  HasResult: Boolean;
begin
  Sig    := Options.Events[Index].Sig;
  Ret    := 'void';
  Params := 'ptr %self';
  HasResult := (Sig.ReturnType <> nil) and (Sig.ReturnType.BaseType <> xtUnknown);
  if HasResult then
  begin
    Ret := ResultType(Sig.ReturnType);
    if Ret = '' then
    begin
      Ret    := 'void';
      Params += ', ptr %res';
    end;
  end;
  Count := Sig.RealParamcount + Ord(HasResult);

  for i := 0 to Sig.RealParamcount - 1 do
  begin
    LT := EventParameter(Options.Events[Index], i);
    if LT = '' then Params += ', ptr %v' + Str(i)
    else            Params += ', ' + LT + ' %a' + Str(i);
  end;
  Output.Line('define internal ' + Ret + ' @e' + Str(Index) + '(' + Params + ') #0 {');
  Output.Line('%argv = alloca [' + Str(Count + 1) + ' x ptr], align 16');
  if HasResult then
  begin
    if Ret <> 'void' then
    begin
      Output.Line('%res = alloca i64, align 8');
      Output.Line('store i64 0, ptr %res');
    end;
    Output.Line('store ptr %res, ptr %argv');
  end;
  for i := 0 to Sig.RealParamcount - 1 do
  begin
    s  := Str(i);
    LT := EventParameter(Options.Events[Index], i);
    if LT <> '' then
    begin
      Output.Line('%v' + s + ' = alloca i64, align 8');
      Output.Line('store ' + LT + ' %a' + s + ', ptr %v' + s);
    end;
    Output.Line('%x' + s + ' = getelementptr ptr, ptr %argv, i64 ' + Str(i + Ord(HasResult)));
    Output.Line('store ptr %v' + s + ', ptr %x' + s);
  end;
  Output.Line('call void @xr_event(ptr %self, ptr %argv, i64 ' + Str(Count) + ')');
  if Ret <> 'void' then
  begin
    Output.Line('%r = load ' + Ret + ', ptr %res');
    Output.Line('ret ' + Ret + ' %r');
  end else
    Output.Line('ret void');
  Output.Line('}');
end;

function EscapeText(const S: string): string;
const
  Hex: string = '0123456789ABCDEF';
var
  i, c: Int32;
begin
  Result := '';
  for i := 1 to Length(S) do
  begin
    c := Ord(S[i]);
    if (c < 32) or (c > 126) or (c = 34) or (c = 92) then
      Result := Result + '\' + Hex[c div 16 + 1] + Hex[c mod 16 + 1]
    else
      Result := Result + S[i];
  end;
end;

procedure TLLVMEmitter.EmitData();
var
  i, k, n, f: Int32;
  Index: SizeInt;
  s, Row: string;
  VMT: TVirtualMethodTable;

  procedure CText(const Name, Value: string);
  begin
    Output.Line(Name + ' = private constant [' + Str(Length(Value) + 1) + ' x i8] c"' + EscapeText(Value) + '\00"');
  end;

begin
  Output.Line('@G = internal global [' + Str(ctx.Intermediate.StackPosArr[0] + 64) + ' x i8] zeroinitializer, align 16');

  // the files and functions that Location names
  Row := '';
  for i := 0 to High(Docs) do
  begin
    CText('@D' + Str(i), Docs[i]);
    if i > 0 then Row += ', ';
    Row += 'ptr @D' + Str(i);
  end;
  Output.Line('@xm_files = constant [' + Str(Length(Docs)) + ' x ptr] [' + Row + ']');
  Row := 'ptr null';
  for i := 1 to High(Funcs) do
    if Funcs[i].Used and (ctx.Intermediate.Code.Data[Funcs[i].First].nArgs > 0) then
      Row += ', ptr ' + UseString(ctx.Intermediate.Code.Data[Funcs[i].First].Args[0].Addr)
    else
      Row += ', ptr null';
  Output.Line('@xm_functions = constant [' + Str(Length(Funcs)) + ' x ptr] [' + Row + ']');
  for i := 0 to High(StringUsed) do
    if StringUsed[i] then
    begin
      s := ctx.Intermediate.StringTable[i];
      n := Length(s);
      Output.Line('@S' + Str(i) + ' = private constant { i64, i64, i64, [' + Str(n + 1) + ' x i8] } { i64 65536, i64 -1, i64 ' + Str(n) +
                  ', [' + Str(n + 1) + ' x i8] c"' + EscapeText(s) + '\00" }, align 8');
    end;
  for i := 0 to High(Ranges) do
    Output.Line('@R' + Str(Ranges[i]) + ' = private constant [3 x i64] [i64 -1, i64 ' + Str(Ranges[i] - 1) + ', i64 0]');

  for i := 0 to High(ImportUsed) do
    if ImportUsed[i] then
    begin
      if ctx.NativeCalls[i].Lib = HOST_FFI_LIBRARY then
        Output.Line('@I' + Str(i) + ' = internal global ptr inttoptr (i64 ' +
                    Str(Int64(PtrUInt(PXprNativeImport(ctx.NativeCalls[i].Import)^.Func))) + ' to ptr)')
      else
        Output.Line('@I' + Str(i) + ' = internal global ptr null');
      CText('@IL' + Str(i), ctx.NativeCalls[i].Lib);
      CText('@IS' + Str(i), ctx.NativeCalls[i].Sym);
    end;

  // the classes: see Class and Field in the runtime
  n := Length(Methods);
  for i := 0 to n - 1 do
  begin
    VMT := ctx.Intermediate.ClassVMTs.Data[i];
    CText('@CN' + Str(i), VMT.Name);
    if Length(VMT.ManagedFields) > 0 then
    begin
      Row := '';
      for k := 0 to High(VMT.ManagedFields) do
      begin
        if k > 0 then Row += ', ';
        f := ManagedKind(VMT.ManagedFields[k].BaseType); // 0: a static array
        Row += '%Field { i64 ' + Str(VMT.ManagedFields[k].Offset) + ', i32 ' + Str(f) +
               ', i32 ' + Str(VMT.ManagedFields[k].ClassID) + ', i64 ' + Str(VMT.ManagedFields[k].Count) +
               ', i64 ' + Str(VMT.ManagedFields[k].ItemSize) + ', i32 ' + Str(VMT.ManagedFields[k].ItemFirst) +
               ', i32 ' + Str(VMT.ManagedFields[k].ItemLast) + ' }';
      end;
      Output.Line('@CF' + Str(i) + ' = private constant [' + Str(Length(VMT.ManagedFields)) + ' x %Field] [' + Row + ']');
    end;
  end;

  if n > 0 then
  begin
    Output.Line('@VMT = internal constant [' + Str(n) + ' x [' + Str(MethodCount) + ' x ptr]] [');
    for i := 0 to n - 1 do
    begin
      Row := '[' + Str(MethodCount) + ' x ptr] [';
      for k := 0 to MethodCount - 1 do
      begin
        if k > 0 then Row += ', ';
        if (Methods[i][k] < 0) or not ClassUsed[i] then Row += 'ptr null'
        else Row += 'ptr @t' + Str(Methods[i][k]);
      end;
      if i < n - 1 then Output.Line(Row + '],') else Output.Line(Row + ']');
    end;
    Output.Line(']');

    Output.Line('@Classes = internal constant [' + Str(n) + ' x %Class] [');
    for i := 0 to n - 1 do
    begin
      VMT := ctx.Intermediate.ClassVMTs.Data[i];
      Row := '%Class { i32 ' + Str(VMT.ParentID) + ', i32 ' + Str(VMT.SelfID) + ', ptr @CN' + Str(i) +
             ', i32 ' + Str(VMT.ManagedCount) + ', i32 ' + Str(Ord(VMT.Cycles <> nil));
      if Length(VMT.ManagedFields) > 0 then Row += ', ptr @CF' + Str(i)
      else                                  Row += ', ptr null';
      s := 'null';
      if ClassUsed[i] and (VMT.FreeAddr <> -1) and FuncAt.Get(Str(VMT.FreeAddr), Index) then s := '@t' + Str(Index);
      Row += ', ptr ' + s + ' }';
      if i < n - 1 then Output.Line(Row + ',') else Output.Line(Row);
    end;
    Output.Line(']');
    Output.Line('@xm_classes = constant ptr @Classes');
  end else
    Output.Line('@xm_classes = constant ptr null');
  Output.Line('@xm_class_count = constant i64 ' + Str(n));
  if Options.KeepRoutines then
  begin
    Output.Line('@xm_globals = constant ptr @G');
    Row := '';
    for i := 0 to High(Options.Events) do
      Row += 'ptr @e' + Str(i) + ', ';
    Output.Line('@xm_events = constant [' + Str(Length(Options.Events) + 1) + ' x ptr] [' + Row + 'ptr null]');
  end;

  // how a thread takes the arguments of a function it runs
  n := 0;
  Row := '';
  if HasSpawn then
    for i := 1 to High(Funcs) do
    begin
      if not Funcs[i].Thunk then Continue;
      k := Length(Funcs[i].Params);
      s := '';
      for f := 0 to k - 1 do
      begin
        if f > 0 then s += ', ';
        s += '%Param { i64 ' + Str(Funcs[i].Params[f].Size) + ', i64 ' + Str(ManagedKind(Funcs[i].Params[f].BaseType)) + ' }';
      end;
      Output.Line('@M' + Str(i) + ' = private constant [' + Str(k) + ' x %Param] [' + s + ']');
      if n > 0 then Row += ', ';
      Row += '%Entry { ptr @t' + Str(i) + ', i64 ' + Str(k) + ', ptr @M' + Str(i) + ' }';
      Inc(n);
    end;
  Output.Line('@Entries = internal constant [' + Str(n) + ' x %Entry] [' + Row + ']');
  Output.Line('@xm_entries = constant ptr @Entries');
  Output.Line('@xm_entry_count = constant i64 ' + Str(n));

  // the variables of the functions that are used as values
  Output.Line('define void @xm_init() #0 {');
  for i := 1 to High(Funcs) do
    if Funcs[i].Thunk then
      Output.Line('store ptr @t' + Str(i) + ', ptr getelementptr (i8, ptr @G, i64 ' + Str(Funcs[i].DataLocation) + ')');
  Output.Line('ret void');
  Output.Line('}');
  Output.Line('define i32 @xm_main() #0 {');
  Output.Line('%r = call i32 @xm_body()');
  Output.Line('ret i32 %r');
  Output.Line('}');

  for i := 0 to High(NativeNames) do
    if NativeCalls[NativeNames[i]] = 2 then
      Output.Line('@xn_' + NativeNames[i] + ' = external global i64')
    else
      Output.Line('declare i32 @xn_' + NativeNames[i] + '(ptr, ptr) #0');
  for i := 0 to High(RUNTIME_DECLS) do
    Output.Line('declare ' + RUNTIME_DECLS[i] + ' #0');
end;

procedure TLLVMEmitter.Emit();
var i: Int32;
begin
  FindFunctions();
  FindClassTables();
  FindUsed();

  SetLength(StateAt, ctx.Intermediate.Code.Size + 1);
  SetLength(Leader, ctx.Intermediate.Code.Size + 1);
  SetLength(PadUsed, ctx.Intermediate.Code.Size + 1);
  for i := 0 to High(StateAt) do StateAt[i] := -1;
  SetLength(StringUsed, Length(ctx.Intermediate.StringTable));
  SetLength(ImportUsed, Length(ctx.NativeCalls));

  Output.Line('target datalayout = "e-m:w-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"');
  Output.Line('target triple = "x86_64-pc-windows-msvc"');
  Output.Line('%Class = type { i32, i32, ptr, i32, i32, ptr, ptr }');
  Output.Line('%Field = type { i64, i32, i32, i64, i64, i32, i32 }');
  Output.Line('%Param = type { i64, i64 }');
  Output.Line('%Entry = type { ptr, i64, ptr }');
  Output.Line('@xr_callback_error = external global i32');
  Output.Line('@xr_ask = external global i32');

  for i := 0 to High(Funcs) do
    if Funcs[i].Used then EmitFunction(i);
  for i := 1 to High(Funcs) do
    if Funcs[i].Thunk then EmitThunk(i);
  for i := 0 to High(Callbacks) do EmitCallbackStub(i);
  for i := 0 to High(Options.Events) do EmitEvent(i);
  EmitData();

  Output.Line('attributes #0 = { nounwind uwtable }');
  Output.Line('!0 = !{!"branch_weights", i32 1, i32 100000}');
  Output.Flush();
end;

function ProgramToLLVM(ctx: TCompilerContext; const Options: TEmitOptions): TStringArray;
var
  Emitter: TLLVMEmitter;
  i: Int32;
begin
  Emitter := TLLVMEmitter.Create(ctx);
  Emitter.Options := Options;
  try
    Emitter.Emit();
    Result := nil;
    SetLength(Result, Emitter.Output.Count);
    for i := 0 to High(Result) do
      Result[i] := Emitter.Output.Parts[i];
  finally
    Emitter.Free();
  end;
end;

end.
