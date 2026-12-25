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
    `@f(params)` returns two: the result, and 0, or 1 when it raised, with the
    exception in the runtime. Every call is followed by a test of that. All go in
    registers. A parameter is what the POP or POPH of the function's prologue takes:
    the value if that is 1, 2, 4 or 8 bytes, else an address. So is the result: a
    larger one goes where the first parameter says, and what is returned is an i32.
    A class table has the functions themselves.
    What a variable of a routine type holds is the function's entry, @v. That takes
    the same, without the variables that a closure captured, and behind the others
    the place where the addresses of those are.
    The runtime finds the function's thunk in a table, by its entry: that is
    `i32 @t(ptr args, i64 n, ptr refs)`, where parameter j is at args[j], or at
    refs[j - n], and the result at args[0].

  Calls
    PUSH and PUSHREF put addresses on a stack that INVOKE and the like take them
    from. How deep it is at an instruction, and which handlers are active there,
    is known from the code (Flow), so it needs no memory.

  Errors
    IncTry's handler is where a call that failed goes on. Halt fails the same way,
    but goes past the script's own handlers (PadText).
    Nothing is tested before it is used. A bad pointer, and a stack that is full, are
    found by the processor: Windows then looks for the innermost handler, in tables
    that LLVM makes of the `seh` regions around the code from IncTry to DecTry. What
    those handlers read of the function's variables has to be in memory, see FindKept.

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

  // What the prologue of a function takes. In the order they are pushed. One for the
  // result is the first.
  TLLVMParam = record
    Size: Int64;          // bytes of the value, -1: the address itself
    Typ: string;          // of the LLVM parameter
    BaseType: EExpressBaseType;
  end;
  TLLVMParams = array of TLLVMParam;

  TLLVMFunc = record
    First, Last: Int32;   // its instructions. The program itself is the first one
    FrameSize: Int64;
    DataLocation: Int64;
    ClassID, VMTIndex: Int32;
    IsImport: Boolean;    // it only calls a C function
    Used: Boolean;        // the program can get there
    IsValue: Boolean;     // a variable may hold it: it needs its entry and thunk
    Endless: Boolean;     // there is no way through it without a call to itself
    Replaced: Boolean;    // its variable may be given another function: calls look there
    Params: TLLVMParams;
    Retains: array of Boolean; // of each: may the address that it gets be used after the call?
    Changes: array of Boolean; // of each: may what is at that address be another value after the call?
    Ret: string;          // type of the result, '' for none, or one that Params[0] is for
    Captured: Int32;      // how many of the Params are variables that it captured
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
    v: Int32;             // in what variable (index in Vars), RESULT_VAR, or -1
    Offset: Int64;        // where in it
  end;

  // What a handler needs of a variable, see FindKept
  EKeep = (keepNot, keepCopy, keepPlace);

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
    Kept: array of EKeep;            // of each
    KeptResult: EKeep;
    ResultSlot: Int64;               // frame offset of the result's address, when there is a Ret
    HasRegions: Boolean;             // this function has handlers
    AnyRegions: Boolean;             // some function does
    Slots: array of TLLVMSlot;
    ArgvSize, SlotCount: Int32;

    StringUsed: array of Boolean;
    Docs: TStringArray;
    LastDoc: Int32;
    Extras: TStringArray;            // more variables of the function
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
    function JumpTarget(Index: Int32): Int32;
    function CalledByName(const Instr: TInstruction): Int32;
    procedure FindRetained();

    // the stacks at each instruction
    function NewState(const S: TLLVMState): Int32;
    function Pops(const Instr: TInstruction): Int32;
    procedure Visit(Target, State: Int32; IsJump: Boolean);
    procedure Flow();

    // the frame
    procedure FindVars();
    procedure FindKept();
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
    function IsResult(const Arg: TInstructionData): Boolean;
    function LoadPointer(const Arg: TInstructionData): string;
    function Shadow(v: Int32; Offset: Int64): string;
    procedure Sync(v: Int32);
    procedure Fetch(v: Int32);
    procedure SyncArg(const Arg: TInstructionData);
    function Lend(const Arg: TInstructionData): string;
    function LendPointer(const Arg: TInstructionData): string;
    procedure TakeBack(const Arg: TInstructionData);
    procedure TakePushed(const Params: TLLVMParams; First, Base: Int32);
    function InHandledCode(): Boolean;

    // control
    function RaiseLabel(): string;
    procedure CheckStatus(const Status: string);
    procedure CheckFail(const Status: string);
    procedure Poll();
    procedure ColdBranch(const Condition, ColdCode: string);
    function Region(): string;
    procedure Return(Raised: Int32);
    procedure PadText();

    // calls
    function ReadSignature(const Text: string; out Ret: string): TLLVMParams;
    function Signature(const Arg: TInstructionData; out Ret: string): TLLVMParams;
    function Arguments(const Params: TLLVMParams; Base, First, Last: Int32): string;
    procedure CallScript(const Func, Ret, Args: string; const Params: TLLVMParams; Base: Int32);

    // the pushed addresses
    procedure Push(const Ptr: string; const Arg: TInstructionData);
    procedure SaveSlots();
    function SlotPtr(Index: Int32): string;
    function LentSlot(Index: Int32): string;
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
    procedure EmitEntry(Index: Int32);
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

  RESULT_VAR = -2; // for TLLVMSlot
  KEEP_COPY  = 64; // bytes: a larger variable is kept in its place

  // what the code made here calls in the runtime
  RUNTIME_DECLS: array[0..51] of string = (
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
    'void @xr_fault(i64)',
    'void @xr_caught()',
    'void @xr_abstract()',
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
    'void @xr_run_callback(ptr, ptr, i64)',
    'i64 @xr_spawn(ptr, i64, ptr, i64, ptr)',
    'i32 @xr_is_halting()',
    'void @xr_unhandled()',
    'void @xr_incref_ustr(ptr)',
    'void @xr_decref_ustr(ptr)',
    'void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)',
    'void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)',
    'void @llvm.memset.p0.i64(ptr, i8, i64, i1)',
    'void @llvm.seh.try.begin()',
    'void @llvm.seh.try.end()',
    'i32 @__CxxFrameHandler3(...)'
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

// Size: -1 for the address of a variable
function MakeParam(Size: Int64; BaseType: EExpressBaseType): TLLVMParam;
begin
  Result.Size     := Size;
  Result.BaseType := BaseType;
  if Size < 0 then
    Result.Typ := 'ptr'
  else begin
    Result.Typ := LLVMType(BaseType);
    if (Result.Typ = '') or (TypeSize(Result.Typ) <> Size) then Result.Typ := IntType(Size);
    if Result.Typ = '' then Result.Typ := 'ptr'; // where the value is
  end;
end;

// What a function returns
function ReturnType(const Ret: string): string;
begin
  if Ret = '' then Result := 'i32'
  else             Result := '{ ' + Ret + ', i32 }';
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

  // Every way from the start to a RET calls the function again: it can only end by
  // running out of stack. LLVM would make a loop of it, that never does.
  function IsEndless(f: Int32): Boolean;
  var
    Seen: array of Boolean;
    Todo: TIntArray;
    Count, p, j: Int32;
    Code: EIntermediate;
    CallsItself: Boolean;

    procedure Go(Target: Int32);
    begin
      if (Target < Funcs[f].First) or (Target > Funcs[f].Last) or Seen[Target - Funcs[f].First] then Exit;
      Seen[Target - Funcs[f].First] := True;
      Todo[Count] := Target;
      Inc(Count);
    end;

    function IsCall(Index: Int32): Boolean;
    var Data: TInstruction;
    begin
      Data   := ctx.Intermediate.Code.Data[Index];
      Result := (Data.Code = icINVOKE) and (Data.Args[0].Pos = mpGlobal) and (Data.Args[0].Addr = Funcs[f].DataLocation);
    end;

  begin
    CallsItself := False;
    for p := Funcs[f].First to Funcs[f].Last do
      if IsCall(p) then CallsItself := True;
    if not CallsItself then Exit(False);
    SetLength(Seen, Funcs[f].Last - Funcs[f].First + 1);
    SetLength(Todo, Length(Seen));
    Count := 0;
    Go(Funcs[f].First);
    while Count > 0 do
    begin
      Dec(Count);
      p := Todo[Count];
      if IsCall(p) then Continue;
      Code := ctx.Intermediate.Code.Data[p].Code;
      case Code of
        icRET: Exit(False);
        icRET_RAISE, icRAISE: ;
        icJMP: Go(ctx.Intermediate.Code.Data[p].Args[0].Arg + 1);
        icRELJMP, icJFUNC, icJCONT, icJBREAK: Go(p + ctx.Intermediate.Code.Data[p].Args[0].Arg + 1);
        icJTABLE:
          for j := p + 1 to p + 1 + ctx.Intermediate.Code.Data[p].Args[2].Arg do Go(j);
      else
        Go(p + 1);
        if Code in [icJZ, icJNZ, icJNIL] then Go(p + ctx.Intermediate.Code.Data[p].Args[1].Arg + 1);
      end;
    end;
    Result := True;
  end;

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
      if Instr.Args[2].Arg = 2 then Inc(Funcs[i].Captured);
      if Instr.Code = icPOPH then
      begin
        Funcs[i].Params[High(Found) - k] := MakeParam(-1, xtPointer);
        if (Instr.Args[2].Arg = 1) and (IntType(Instr.Args[1].Arg) <> '') then
          Funcs[i].Ret := MakeParam(Instr.Args[1].Arg, Instr.Args[0].BaseType).Typ;
      end else
        Funcs[i].Params[High(Found) - k] := MakeParam(Instr.Args[0].Arg, Instr.Args[1].BaseType);
    end;
    Funcs[i].Endless := IsEndless(i);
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
// are used as a value: in a variable other than their own, or by the runtime. The
// rest is not written.
procedure TLLVMEmitter.FindUsed();
var
  Todo: TIntArray;
  Count, i, k, f: Int32;
  Index: SizeInt;
  Instr: TInstruction;

  procedure Use(Func: Int32; IsValue: Boolean);
  begin
    if IsValue then Funcs[Func].IsValue := True;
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
      if Methods[ID][m] >= 0 then Use(Methods[ID][m], False);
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
    if Funcs[i].Replaced then Funcs[i].IsValue := True;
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
  Vars := nil;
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

// Where the jump at Index goes, or -1
function TLLVMEmitter.JumpTarget(Index: Int32): Int32;
var Instr: TInstruction;
begin
  Instr := ctx.Intermediate.Code.Data[Index];
  case Instr.Code of
    icJMP: Result := Instr.Args[0].Arg + 1;
    icRELJMP, icJFUNC, icJCONT, icJBREAK: Result := Index + Instr.Args[0].Arg + 1;
    icJZ, icJNZ, icJNIL: Result := Index + Instr.Args[1].Arg + 1;
    icIncTry: Result := Instr.Args[0].Arg;
  else
    Result := -1;
  end;
end;

// The function that a call names, or -1
function TLLVMEmitter.CalledByName(const Instr: TInstruction): Int32;
var Index: SizeInt;
begin
  Result := -1;
  if (Instr.Code <> icINVOKE) or not ((Instr.Args[0].Pos = mpGlobal) or ((Instr.Args[0].Pos = mpLocal) and (Cur = 0))) then Exit;
  if FuncAt.Get(Str(Instr.Args[0].Addr), Index) then
    if (Length(Funcs[Index].Params) = Instr.Args[2].Arg) and not Funcs[Index].Replaced then Result := Index;
end;

// Which functions may keep an address that they get, in a closure or a pointer. What
// they do with the variable that it is in shows that: all but reading, writing and
// giving it to a function that does not keep it, counts as such. And which may write
// there: a caller has to read the variable again after a call to those (TakePushed).
procedure TLLVMEmitter.FindRetained();
type
  TLink = record f, p, g, k: Int32; end; // f's parameter p goes to parameter k of g
var
  i, j, k, f, p, n, Base, Count, Links, Depth, Index: Int32;
  Instr: TInstruction;
  IsTarget: array of Boolean;
  Pushed: TIntArray;         // which parameter's address, or -1
  Slot: array of Int64;      // where the function has each
  Link: array of TLink;
  Again: Boolean;

  function ParamIn(const Arg: TInstructionData): Int32;
  var m: Int32;
  begin
    Result := -1;
    if Arg.Pos <> mpLocal then Exit;
    for m := 0 to High(Slot) do
      if Slot[m] = Arg.Addr then Exit(m);
  end;

  procedure Keep(Param: Int32);
  begin
    if Param < 0 then Exit;
    Funcs[f].Retains[Param] := True;
    Funcs[f].Changes[Param] := True;
  end;

  procedure Forget();
  begin
    while Depth > 0 do
    begin
      Dec(Depth);
      Keep(Pushed[Depth]);
    end;
  end;

  procedure Put(Param: Int32);
  begin
    if Depth >= Length(Pushed) then SetLength(Pushed, 16 + 2 * Depth);
    Pushed[Depth] := Param;
    Inc(Depth);
  end;

begin
  n := ctx.Intermediate.Code.Size;
  SetLength(IsTarget, n + 1);
  for i := 0 to n - 1 do
  begin
    j := JumpTarget(i);
    if (j >= 0) and (j <= n) then IsTarget[j] := True;
    if ctx.Intermediate.Code.Data[i].Code = icJTABLE then
      for k := i + 1 to i + 1 + ctx.Intermediate.Code.Data[i].Args[2].Arg do IsTarget[k] := True;
  end;

  Links := 0;
  Depth := 0;
  for f := 1 to High(Funcs) do
  begin
    SetLength(Funcs[f].Retains, Length(Funcs[f].Params));
    SetLength(Funcs[f].Changes, Length(Funcs[f].Params));
    if not Funcs[f].Used then Continue;
    if Funcs[f].IsImport then // C may keep it
    begin
      for k := 0 to High(Funcs[f].Retains) do
      begin
        Funcs[f].Retains[k] := True;
        Funcs[f].Changes[k] := True;
      end;
      Continue;
    end;
    SetLength(Slot, Length(Funcs[f].Params));
    for k := 0 to High(Slot) do Slot[k] := -1;
    for i := Funcs[f].First to Funcs[f].Last do
      if (ParamOf[i] >= 0) and (ctx.Intermediate.Code.Data[i].Code = icPOPH) then
        Slot[ParamOf[i]] := ctx.Intermediate.Code.Data[i].Args[0].Addr;
    Depth := 0;
    for i := Funcs[f].First to Funcs[f].Last do
    begin
      if IsTarget[i] then Forget();
      Instr := ctx.Intermediate.Code.Data[i];
      if JumpTarget(i) >= 0 then Forget();
      for j := 0 to Instr.nArgs - 1 do
      begin
        p := ParamIn(Instr.Args[j]);
        if p < 0 then Continue;
        case Instr.Code of
          icPOPH, icPUSHREF: if j <> 0 then Keep(p);
          icMOVH, icREFCNT, icUNIQUE_LIT:
            if j <> 0 then Keep(p) else Funcs[f].Changes[p] := True;
          icDREF: if j <> 1 then Keep(p);
        else
          Keep(p);
        end;
      end;
      case Instr.Code of
        icPUSH, icPUSH_CLOSURE: Put(-1);
        icPUSHREF:              Put(ParamIn(Instr.Args[0]));
        icINVOKE, icINVOKE_VIRTUAL, icINVOKEX, icFFICALL, icFFICALL_DYN, icSPAWN, icCREATE_CALLBACK:
          begin
            Count := Pops(Instr);
            Base  := Depth - Count;
            Index := CalledByName(Instr);
            for k := 0 to Count - 1 do
            begin
              if (Base + k < 0) or (Pushed[Base + k] < 0) then Continue;
              if Instr.Code = icINVOKEX then // the runtime does not keep any
                Funcs[f].Changes[Pushed[Base + k]] := True
              else if Index < 0 then
                Keep(Pushed[Base + k])
              else if Funcs[Index].Params[k].Size < 0 then
              begin
                if Links >= Length(Link) then SetLength(Link, 64 + 2 * Links);
                Link[Links].f := f;
                Link[Links].p := Pushed[Base + k];
                Link[Links].g := Index;
                Link[Links].k := k;
                Inc(Links);
              end;
            end;
            if Base > 0 then Depth := Base else Depth := 0;
          end;
      end;
    end;
    Forget();
  end;
  repeat
    Again := False;
    for i := 0 to Links - 1 do
    begin
      if Funcs[Link[i].g].Retains[Link[i].k] and not Funcs[Link[i].f].Retains[Link[i].p] then
      begin
        Funcs[Link[i].f].Retains[Link[i].p] := True;
        Again := True;
      end;
      if Funcs[Link[i].g].Changes[Link[i].k] and not Funcs[Link[i].f].Changes[Link[i].p] then
      begin
        Funcs[Link[i].f].Changes[Link[i].p] := True;
        Again := True;
      end;
    end;
  until not Again;
end;

// A fault takes the program to a handler from anywhere in its region. LLVM does not
// know that: for it, the variables are there as they were at the IncTry. So what
// the handlers read is kept where they find it. A variable that is only written by the
// function itself, and by those that it calls, is as fast as any other, and has a copy
// in memory (keepCopy): each instruction writes that too, and a call is given its
// address in place of the variable's (Lend). One whose address others may still have
// after that stays in its place, which LLVM is told that they can see (keepPlace).
procedure TLLVMEmitter.FindKept();
var
  i, j, k, n, v, w, f, First, Words, Count, Base: Int32;
  Instr: TInstruction;
  Params: TLLVMParams;
  Ret: string;
  Taken, ByHand, Again: Boolean;
  Live, Needed: array of UInt64;
  LiveAt: array of UInt64;       // Words of them for each leader
  LeaderOf: TIntArray;           // from First on, its number, or -1
  AddressTaken: array of Boolean;
  SlotVar: TIntArray;

  function LocalVar(const Arg: TInstructionData): Int32;
  begin
    if Arg.Pos = mpLocal then Result := VarAt(Arg.Addr) else Result := -1;
  end;

  // What is live where the code goes on at Target
  procedure Join(Target: Int32);
  var m, l: Int32;
  begin
    if (Target < First) or (Target > Funcs[Cur].Last) then Exit;
    l := LeaderOf[Target - First];
    if l < 0 then Exit;
    for m := 0 to Words - 1 do Live[m] := Live[m] or LiveAt[l * Words + m];
  end;

  procedure Clear();
  var m: Int32;
  begin
    for m := 0 to Words - 1 do Live[m] := 0;
  end;

  // The operand that the instruction gives a new value, or -1
  function Written(const I_: TInstruction): Int32;
  begin
    case I_.Code of
      icMOV, icFILL, icDREF, icADDR, icPOPH, icLOAD_GLOBAL, icCOPY_GLOBAL, icNEW, icDYNCAST, icIS: Result := 0;
      icPOP, icSPAWN:                   Result := 1;
      icCREATE_CALLBACK, icADD..icSAR:  Result := 2;
      icFMA:                            Result := 3;
    else
      Result := -1;
    end;
  end;

  procedure Take(Slot: Int32);
  begin
    if SlotVar[Slot] >= 0 then AddressTaken[SlotVar[Slot]] := True
    else if SlotVar[Slot] = RESULT_VAR then Taken := True;
  end;

begin
  HasRegions := False;
  KeptResult := keepNot;
  Kept       := nil;
  SetLength(Kept, Length(Vars));
  First  := -1;
  ByHand := False;
  for i := Funcs[Cur].First to Funcs[Cur].Last do
    if (StateAt[i] >= 0) and (ctx.Intermediate.Code.Data[i].Code = icIncTry) then
    begin
      HasRegions := True;
      j := ctx.Intermediate.Code.Data[i].Args[0].Arg;
      if (First < 0) or (j < First) then First := j;
      if ctx.Intermediate.Code.Data[j].Code = icGET_EXCEPTION then ByHand := True;
    end;
  if not HasRegions then Exit;
  AnyRegions := True;
  if (Length(Vars) = 0) and (Funcs[Cur].Ret = '') then Exit;

  // all that the handlers can get to is from here on
  repeat
    Again := False;
    for i := First to Funcs[Cur].Last do
    begin
      if StateAt[i] < 0 then Continue;
      j := JumpTarget(i);
      if (j >= Funcs[Cur].First) and (j < First) then
      begin
        First := j;
        Again := True;
      end;
    end;
  until not Again;

  // which variables are read there before they are written
  Words := (Length(Vars) + 63) div 64;
  SetLength(Live, Words);
  SetLength(Needed, Words);
  SetLength(LeaderOf, Funcs[Cur].Last - First + 1);
  n := 0;
  for i := First to Funcs[Cur].Last do
    if (StateAt[i] >= 0) and Leader[i] then
    begin
      LeaderOf[i - First] := n;
      Inc(n);
    end else
      LeaderOf[i - First] := -1;
  SetLength(LiveAt, n * Words);
  if Words > 0 then
  repeat
    Again := False;
    Clear();
    for i := Funcs[Cur].Last downto First do
    begin
      if StateAt[i] < 0 then Continue;
      Instr := ctx.Intermediate.Code.Data[i];
      case Instr.Code of
        icRET, icRET_RAISE, icRAISE: Clear();
        icJMP: begin Clear(); Join(Instr.Args[0].Arg + 1); end;
        icRELJMP, icJFUNC, icJCONT, icJBREAK: begin Clear(); Join(i + Instr.Args[0].Arg + 1); end;
        icJZ, icJNZ, icJNIL: Join(i + Instr.Args[1].Arg + 1);
        icJTABLE:
          begin
            Clear();
            for k := i + 1 to i + 1 + Instr.Args[2].Arg do
              Join(k + ctx.Intermediate.Code.Data[k].Args[0].Arg + 1);
          end;
      end;
      w := Written(Instr);
      if w >= 0 then
      begin
        v := LocalVar(Instr.Args[w]);
        if (v >= 0) and (Instr.Args[w].Addr = Vars[v].Lo) and (OperandSize(Instr, w) = Vars[v].Hi - Vars[v].Lo) then
          Live[v div 64] := Live[v div 64] and not (UInt64(1) shl (v mod 64));
      end;
      for j := 0 to Instr.nArgs - 1 do
        if (j <> w) and (Instr.Args[j].Pos = mpLocal) then
        begin
          v := VarAt(Instr.Args[j].Addr + AddrShift(Instr, j));
          Live[v div 64] := Live[v div 64] or (UInt64(1) shl (v mod 64));
        end;
      // it may raise, and go to the handler from here
      n := Length(States[StateAt[i]].Tries);
      if n > 0 then Join(ctx.Intermediate.Code.Data[States[StateAt[i]].Tries[n - 1]].Args[0].Arg);
      if LeaderOf[i - First] >= 0 then
      begin
        k := LeaderOf[i - First] * Words;
        for j := 0 to Words - 1 do
          if LiveAt[k + j] <> Live[j] then
          begin
            LiveAt[k + j] := Live[j];
            Again := True;
          end;
      end;
    end;
  until not Again;
  for i := Funcs[Cur].First to Funcs[Cur].Last do
    if (StateAt[i] >= 0) and (ctx.Intermediate.Code.Data[i].Code = icIncTry) then
    begin
      Clear();
      Join(ctx.Intermediate.Code.Data[i].Args[0].Arg);
      for j := 0 to Words - 1 do Needed[j] := Needed[j] or Live[j];
    end;

  // whose address is given away
  Taken := False;
  SetLength(AddressTaken, Length(Vars));
  for i := Funcs[Cur].First to Funcs[Cur].Last do
  begin
    if StateAt[i] < 0 then Continue;
    Instr := ctx.Intermediate.Code.Data[i];
    n := Length(States[StateAt[i]].Pushed);
    if n >= Length(SlotVar) then SetLength(SlotVar, 16 + 2 * n);
    if Leader[i] then
      for k := 0 to n - 1 do
      begin
        Take(k); // from here on it is only an address, see EmitFunction
        SlotVar[k] := -1;
      end;
    for j := 0 to Instr.nArgs - 1 do
      if IsResult(Instr.Args[j]) and
         not ((Instr.Code in [icMOVH, icREFCNT, icPUSHREF, icPOPH]) and (j = 0)) and not ((Instr.Code = icDREF) and (j = 1)) then
        Taken := True;
    case Instr.Code of
      icPUSH, icPUSH_CLOSURE: SlotVar[n] := LocalVar(Instr.Args[0]);
      icPUSHREF:
        if IsResult(Instr.Args[0]) then SlotVar[n] := RESULT_VAR else SlotVar[n] := -1;
      icADDR:
        if Instr.Args[1].Pos = mpLocal then AddressTaken[VarAt(Instr.Args[1].Addr + AddrShift(Instr, 1))] := True;
      icFFICALL, icFFICALL_DYN, icSPAWN:
        for k := n - Pops(Instr) to n - 1 do Take(k);
      icINVOKE, icINVOKE_VIRTUAL:
        begin
          Count := Pops(Instr);
          Base  := n - Count;
          f     := CalledByName(Instr);
          if f >= 0 then
          begin
            for k := 0 to High(Funcs[f].Params) do
              if Funcs[f].Retains[k] then Take(Base + k);
          end else
          begin
            Params := Signature(Instr.Args[3], Ret);
            for k := Ord(Ret <> '') to High(Params) do
              if (Params[k].Size < 0) and (k < Count) then Take(Base + k);
          end;
        end;
    end;
  end;

  for v := 0 to High(Vars) do
    if AddressTaken[v] and (ByHand or (Needed[v div 64] and (UInt64(1) shl (v mod 64)) <> 0)) then
      Kept[v] := keepPlace
    else if Needed[v div 64] and (UInt64(1) shl (v mod 64)) <> 0 then
      if Vars[v].Hi - Vars[v].Lo > KEEP_COPY then Kept[v] := keepPlace
      else                                        Kept[v] := keepCopy;
  if Funcs[Cur].Ret <> '' then
    if Taken then KeptResult := keepPlace else KeptResult := keepCopy;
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
var
  Place: string;
  v: Int32;
  How: EKeep;
begin
  Place := Address(Arg);
  How   := keepNot;
  v     := -1;
  if (Arg.Pos = mpLocal) and (Cur <> 0) then
  begin
    v   := VarAt(Arg.Addr);
    How := Kept[v];
  end
  else if InHandledCode() then
    How := keepPlace;
  if How = keepPlace then Line('store volatile ' + Typ + ' ' + Value + ', ptr ' + Place + ', align 1')
  else                    StoreTo(Place, Typ, Value);
  if How = keepCopy then
    Line('store volatile ' + Typ + ' ' + Value + ', ptr ' + Shadow(v, Arg.Addr - Vars[v].Lo) + ', align 1');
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

// Is it the variable with the address of the function's result?
function TLLVMEmitter.IsResult(const Arg: TInstructionData): Boolean;
begin
  Result := (Arg.Pos = mpLocal) and (Cur <> 0) and (Funcs[Cur].Ret <> '') and (Arg.Addr = ResultSlot);
end;

function TLLVMEmitter.LoadPointer(const Arg: TInstructionData): string;
begin
  if IsResult(Arg) then Result := '%a0'
  else                  Result := Load(Arg, 'ptr');
end;

// Where the copy of a variable is (keepCopy)
function TLLVMEmitter.Shadow(v: Int32; Offset: Int64): string;
var Base: string;
begin
  if v = RESULT_VAR then Base := '%ha' else Base := '%h' + Str(v);
  if Offset = 0 then Exit(Base);
  Result := Temp();
  Line(Result + ' = getelementptr i8, ptr ' + Base + ', i64 ' + Str(Offset));
end;

// After it was written by its address: brings the copy up to date
procedure TLLVMEmitter.Sync(v: Int32);
var
  Offset, Size: Int64;
  p, Typ, Place, Value: string;
begin
  if v = RESULT_VAR then
  begin
    if KeptResult <> keepCopy then Exit;
    Value := LoadFrom('%a0', Funcs[Cur].Ret);
    Line('store volatile ' + Funcs[Cur].Ret + ' ' + Value + ', ptr %ha, align 1');
    Exit;
  end;
  if (v < 0) or (Kept[v] <> keepCopy) then Exit;
  Offset := 0;
  while Offset < Vars[v].Hi - Vars[v].Lo do
  begin
    Size := 8;
    while Size > Vars[v].Hi - Vars[v].Lo - Offset do Size := Size div 2;
    Typ   := IntType(Size);
    Place := '%v' + Str(v);
    if Offset > 0 then
    begin
      p := Temp();
      Line(p + ' = getelementptr i8, ptr ' + Place + ', i64 ' + Str(Offset));
      Place := p;
    end;
    Value := LoadFrom(Place, Typ);
    Line('store volatile ' + Typ + ' ' + Value + ', ptr ' + Shadow(v, Offset) + ', align 1');
    Offset += Size;
  end;
end;

procedure TLLVMEmitter.SyncArg(const Arg: TInstructionData);
begin
  if (Arg.Pos = mpLocal) and (Cur <> 0) then Sync(VarAt(Arg.Addr));
end;

// The other way: the variable gets what its copy has
procedure TLLVMEmitter.Fetch(v: Int32);
var
  Offset, Size: Int64;
  p, Typ, Place, Value: string;
begin
  if v = RESULT_VAR then
  begin
    if KeptResult <> keepCopy then Exit;
    Value := Temp();
    Line(Value + ' = load volatile ' + Funcs[Cur].Ret + ', ptr %ha, align 1');
    StoreTo('%a0', Funcs[Cur].Ret, Value);
    Exit;
  end;
  if (v < 0) or (Kept[v] <> keepCopy) then Exit;
  Offset := 0;
  while Offset < Vars[v].Hi - Vars[v].Lo do
  begin
    Size := 8;
    while Size > Vars[v].Hi - Vars[v].Lo - Offset do Size := Size div 2;
    Typ   := IntType(Size);
    Value := Temp();
    Line(Value + ' = load volatile ' + Typ + ', ptr ' + Shadow(v, Offset) + ', align 1');
    Place := '%v' + Str(v);
    if Offset > 0 then
    begin
      p := Temp();
      Line(p + ' = getelementptr i8, ptr ' + Place + ', i64 ' + Str(Offset));
      Place := p;
    end;
    StoreTo(Place, Typ, Value);
    Offset += Size;
  end;
end;

// The address of a variable for a routine that may write it. Then TakeBack
function TLLVMEmitter.Lend(const Arg: TInstructionData): string;
var v: Int32;
begin
  if (Arg.Pos = mpLocal) and (Cur <> 0) then
  begin
    v := VarAt(Arg.Addr);
    if Kept[v] = keepCopy then Exit(Shadow(v, Arg.Addr - Vars[v].Lo));
  end;
  Result := Address(Arg);
end;

// The same for what a variable points to: that can be the function's result
function TLLVMEmitter.LendPointer(const Arg: TInstructionData): string;
begin
  if IsResult(Arg) and (KeptResult = keepCopy) then Result := '%ha'
  else                                              Result := LoadPointer(Arg);
end;

procedure TLLVMEmitter.TakeBack(const Arg: TInstructionData);
begin
  if IsResult(Arg) then Fetch(RESULT_VAR)
  else if (Arg.Pos = mpLocal) and (Cur <> 0) then Fetch(VarAt(Arg.Addr));
end;

// What the call here may have written, of its Params from First on. Params[0] was pushed at Base
procedure TLLVMEmitter.TakePushed(const Params: TLLVMParams; First, Base: Int32);
var k, f: Int32;
begin
  f := CalledByName(ctx.Intermediate.Code.Data[At]);
  for k := First to High(Params) do
    if (Params[k].Size < 0) and (Base + k < Length(States[StateAt[At]].Pushed)) and
       ((f < 0) or Funcs[f].Changes[k]) then
      Fetch(Slots[Base + k].v);
end;

// Is this in a `try` that the script has written? A global that is given one value
// after another then gets each: the handler can look at it.
function TLLVMEmitter.InHandledCode(): Boolean;
var i: Int32;
begin
  Result := False;
  if StateAt[At] < 0 then Exit;
  for i := 0 to High(States[StateAt[At]].Tries) do
    if ctx.Intermediate.Code.Data[ctx.Intermediate.Code.Data[States[StateAt[At]].Tries[i]].Args[0].Arg].Code = icGET_EXCEPTION then
      Exit(True);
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

// Where a fault goes from here, in front of the handlers of this function. '': to
// those of its callers
function TLLVMEmitter.Region(): string;
begin
  Result := '';
  if Length(States[StateAt[At]].Tries) > 0 then
    Result := 'D' + Str(States[StateAt[At]].Tries[High(States[StateAt[At]].Tries)]);
end;

procedure TLLVMEmitter.Return(Raised: Int32);
var v, r: string;
begin
  if Funcs[Cur].Ret = '' then
  begin
    Line('ret i32 ' + Str(Raised));
    Exit;
  end;
  // also when it raised: a text or an array in it is the caller's to release
  v := LoadFrom('%a0', Funcs[Cur].Ret);
  r := Temp();
  Line(r + ' = insertvalue ' + ReturnType(Funcs[Cur].Ret) + ' { ' + Funcs[Cur].Ret + ' poison, i32 ' + Str(Raised) + ' }, ' +
       Funcs[Cur].Ret + ' ' + v + ', 0');
  Line('ret ' + ReturnType(Funcs[Cur].Ret) + ' ' + r);
end;

// The ways to each handler. For the IncTry at i: P has the calls that failed, which
// leave its region there, and D the faults, that go on at R. To Windows it is a
// `catch (...)` of C++: what is between the catchpad and the catchret is a function
// of its own. So LLVM knows that R finds nothing in registers. It would not with the
// handlers of C (__C_specific_handler), and relies on what the code in the region
// may have changed.
// Both go to Q, where Halt passes the handlers that the script has written, which
// start with GET_EXCEPTION, but not a finally (IncTry with a 1).
procedure TLLVMEmitter.PadText();
var
  i, h: Int32;
  c, n, Outer: string;
  Instr: TInstruction;
  IsFinally: Boolean;
begin
  for i := Funcs[Cur].Last downto Funcs[Cur].First do
  begin
    if (ctx.Intermediate.Code.Data[i].Code <> icIncTry) or (StateAt[i] < 0) then Continue;
    Instr := ctx.Intermediate.Code.Data[i];
    h     := Instr.Args[0].Arg;
    n     := Str(i);
    At    := i;
    if PadUsed[i] then
    begin
      Line('P' + n + ':');
      Line('invoke void @llvm.seh.try.end() to label %Q' + n + ' unwind label %D' + n);
    end;
    Outer := Region();
    if Outer = '' then Outer := 'to caller' else Outer := 'label %' + Outer;
    Line('D' + n + ':');
    Line('%d' + n + ' = catchswitch within none [label %H' + n + '] unwind ' + Outer);
    Line('H' + n + ':');
    Line('%c' + n + ' = catchpad within %d' + n + ' [ptr null, i32 0, ptr null]');
    Line('call void @xr_caught() ["funclet"(token %c' + n + ')]');
    Line('catchret from %c' + n + ' to label %R' + n);
    Line('R' + n + ':');
    Line('call void @xr_fault(' + Location() + ')');
    Line('br label %Q' + n);

    // also for the calls that failed: else each would bring all the variables itself,
    // which takes LLVM minutes in a large function
    Line('Q' + n + ':');
    for h := 0 to High(Vars) do Fetch(h);
    Fetch(RESULT_VAR);
    h := Instr.Args[0].Arg;
    IsFinally := (Instr.nArgs > 1) and (Instr.Args[1].Arg = 1);
    if (ctx.Intermediate.Code.Data[h].Code = icGET_EXCEPTION) and
       (Options.Interruptible or not IsFinally) then
    begin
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
    Return(1);
  end;
end;

// ---------------------------------------------------------------------------
// Calls
// ---------------------------------------------------------------------------

// What a routine of some type is called with, see XType_Method.Signature. The one for
// the result is there as in TLLVMFunc
function TLLVMEmitter.ReadSignature(const Text: string; out Ret: string): TLLVMParams;
var
  i, n, Size: Int32;
  Base: EExpressBaseType;
begin
  Ret := '';
  n   := (Length(Text) - 1) div 2;
  Result := nil;
  SetLength(Result, n);
  for i := 0 to n - 1 do
  begin
    Size := Ord(Text[3 + 2 * i]) - Ord('0');
    if Text[2 + 2 * i] in ['R', 'C'] then
    begin
      Result[i] := MakeParam(-1, xtPointer);
      if Text[2 + 2 * i] = 'C' then Result[i].BaseType := xtMethod; // see EmitInvoke
      Continue;
    end;
    Base := EExpressBaseType(Ord(Text[2 + 2 * i]) - Ord('a'));
    Result[i] := MakeParam(Size, Base);
    if (i = 0) and (Text[1] = '=') then
    begin
      if Size > 0 then Ret := Result[0].Typ;
      Result[0] := MakeParam(-1, xtPointer);
    end;
  end;
end;

function TLLVMEmitter.Signature(const Arg: TInstructionData; out Ret: string): TLLVMParams;
begin
  if (Arg.Pos <> mpConst) or (Arg.BaseType <> xtAnsiString) then Fail('a call that does not say what it passes');
  Result := ReadSignature(ctx.Intermediate.StringTable[Arg.Addr], Ret);
end;

// Those from First to Last, as LLVM takes them. The one for Params[0] was pushed at Base
function TLLVMEmitter.Arguments(const Params: TLLVMParams; Base, First, Last: Int32): string;
var
  i: Int32;
  p: string;
begin
  Result := '';
  for i := First to Last do
  begin
    if (Params[i].Typ <> 'ptr') or (Params[i].Size = 8) then p := LoadFrom(SlotPtr(Base + i), Params[i].Typ)
    else                                                     p := LentSlot(Base + i);
    if Result <> '' then Result += ', ';
    Result += Params[i].Typ + ' ' + p;
  end;
end;

// Params: for what was pushed from Base on
procedure TLLVMEmitter.CallScript(const Func, Ret, Args: string; const Params: TLLVMParams; Base: Int32);
var r, v, Status, Next: string;
begin
  r := Temp();
  if Region() <> '' then
  begin
    // so that its regions are inside this one when it is inlined
    Next := NewLabel();
    Line(r + ' = invoke ' + ReturnType(Ret) + ' ' + Func + '(' + Args + ') to label %' + Next + ' unwind label %' + Region());
    Line(Next + ':');
  end else
    Line(r + ' = call ' + ReturnType(Ret) + ' ' + Func + '(' + Args + ')');
  Status := r;
  TakePushed(Params, Ord(Ret <> ''), Base);
  if Ret <> '' then
  begin
    v := Temp();
    Line(v + ' = extractvalue ' + ReturnType(Ret) + ' ' + r + ', 0');
    Status := Temp();
    Line(Status + ' = extractvalue ' + ReturnType(Ret) + ' ' + r + ', 1');
    StoreTo(SlotPtr(Base), Ret, v);
    if Slots[Base].v = RESULT_VAR then
    begin
      if KeptResult = keepCopy then Line('store volatile ' + Ret + ' ' + v + ', ptr %ha, align 1');
    end
    else if (Slots[Base].v >= 0) and (Kept[Slots[Base].v] = keepCopy) then
      Line('store volatile ' + Ret + ' ' + v + ', ptr ' + Shadow(Slots[Base].v, Slots[Base].Offset) + ', align 1');
  end;
  CheckStatus(Status);
end;

// ---------------------------------------------------------------------------
// The pushed addresses
// ---------------------------------------------------------------------------

// Arg: the variable that it is the address of
procedure TLLVMEmitter.Push(const Ptr: string; const Arg: TInstructionData);
var n: Int32;
begin
  n := Length(States[StateAt[At]].Pushed);
  if n >= Length(Slots) then SetLength(Slots, 16 + 2 * n);
  Slots[n].Text   := Ptr;
  Slots[n].Stored := False;
  Slots[n].v      := -1;
  Slots[n].Offset := 0;
  if IsResult(Arg) then
    Slots[n].v := RESULT_VAR
  else if (Arg.Pos = mpLocal) and (Cur <> 0) then
  begin
    Slots[n].v      := VarAt(Arg.Addr);
    Slots[n].Offset := Arg.Addr - Vars[Slots[n].v].Lo;
  end;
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

// For a routine that may write it, see Lend. Then TakePushed
function TLLVMEmitter.LentSlot(Index: Int32): string;
var v: Int32;
begin
  v := Slots[Index].v;
  if ((v = RESULT_VAR) and (KeptResult = keepCopy)) or ((v >= 0) and (Kept[v] = keepCopy)) then
    Result := Shadow(v, Slots[Index].Offset)
  else
    Result := SlotPtr(Index);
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
    p := LentSlot(From + i);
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

  // the same for the runtime
  function Lent(): string;
  begin
    if Instr.Code = icMOVH then Result := LendPointer(Instr.Args[0])
    else                        Result := Lend(Instr.Args[0]);
  end;

begin
  Dst := Instr.Args[0].BaseType;
  Src := Instr.Args[1].BaseType;

  // text
  if (Dst = xtAnsiString) and (Src = xtAnsiString) and (Instr.Args[1].Pos = mpConst) then
  begin
    Line('call void @xr_str_set(ptr ' + Lent() + ', ptr ' + UseString(Instr.Args[1].Addr) + ')');
    TakeBack(Instr.Args[0]);
    Exit;
  end;
  if (Dst = xtUnicodeString) and (Src = xtUnicodeString) and (Instr.Args[1].Pos = mpConst) then
  begin
    Line('call void @xr_ustr_set(ptr ' + Lent() + ', ptr ' + UseString(Instr.Args[1].Addr) + ')');
    TakeBack(Instr.Args[0]);
    Exit;
  end;
  if (Dst = xtAnsiString) and (Src = xtAnsiChar) then
  begin
    v := Load(Instr.Args[1], 'i8');
    Line('call void @xr_str_char(ptr ' + Lent() + ', i8 ' + v + ')');
    TakeBack(Instr.Args[0]);
    Exit;
  end;
  if (Dst = xtUnicodeString) and (Src = xtUnicodeChar) then
  begin
    v := Load(Instr.Args[1], 'i16');
    Line('call void @xr_ustr_char(ptr ' + Lent() + ', i16 ' + v + ')');
    TakeBack(Instr.Args[0]);
    Exit;
  end;
  if (Dst = xtAnsiString) and (Src = xtUnicodeChar) then
  begin
    v := Load(Instr.Args[1], 'i16');
    Line('call void @xr_str_uchar(ptr ' + Lent() + ', i16 ' + v + ')');
    TakeBack(Instr.Args[0]);
    Exit;
  end;
  if (Dst = xtUnicodeString) and (Src = xtAnsiChar) then
  begin
    v := Temp();
    Line(v + ' = zext i8 ' + Load(Instr.Args[1], 'i8') + ' to i16');
    Line('call void @xr_ustr_char(ptr ' + Lent() + ', i16 ' + v + ')');
    TakeBack(Instr.Args[0]);
    Exit;
  end;

  SrcTyp := LLVMType(Src);
  DstTyp := LLVMType(Dst);
  if (SrcTyp = '') or (DstTyp = '') then
  begin
    DestPtr := Dest();
    CopyBytes(DestPtr, Address(Instr.Args[1]), Instr.Args[2].Arg);
    if Instr.Code = icMOV then SyncArg(Instr.Args[0])
    else if IsResult(Instr.Args[0]) then Sync(RESULT_VAR);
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

  if Instr.Code = icMOV then
    Store(Instr.Args[0], DstTyp, v)
  else if IsResult(Instr.Args[0]) then
  begin
    if KeptResult = keepPlace then Line('store volatile ' + DstTyp + ' ' + v + ', ptr %a0, align 1')
    else                           StoreTo('%a0', DstTyp, v);
    if KeptResult = keepCopy then Line('store volatile ' + DstTyp + ' ' + v + ', ptr %ha, align 1');
  end else
    StoreTo(Dest(), DstTyp, v);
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
      Line('call void ' + Op + '(ptr ' + Lend(Instr.Args[2]) + ', ptr ' + a + ', ptr ' + b + ')');
      TakeBack(Instr.Args[2]);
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

// [function, name, how many are pushed for it, what they are]
procedure TLLVMEmitter.EmitInvoke(const Instr: TInstruction);
var
  f, n, Count, Base: Int32;
  Params: TLLVMParams;
  Ret, Func, Args, Refs, p: string;
begin
  Count := Instr.Args[2].Arg;
  Base  := Length(States[StateAt[At]].Pushed) - Count;

  f := CalledByName(Instr);
  if f >= 0 then
  begin
    Args := Arguments(Funcs[f].Params, Base, Ord(Funcs[f].Ret <> ''), Count - 1);
    CallScript('@f' + Str(f), Funcs[f].Ret, Args, Funcs[f].Params, Base);
    Exit;
  end;

  // what a variable holds: see EmitEntry. nil faults
  Func   := Load(Instr.Args[0], 'ptr');
  Params := Signature(Instr.Args[3], Ret);
  n      := Length(Params);
  while (n > 0) and (Params[n - 1].BaseType = xtMethod) do Dec(n);
  Refs := 'null';
  if (Count > 0) and (States[StateAt[At]].Pushed[Base + Count] = 'c') then
  begin
    // [function, count, variables, owner]
    p := Temp();
    Line(p + ' = getelementptr i8, ptr ' + SlotPtr(Base + Count - 1) + ', i64 16');
    Refs := LoadFrom(p, 'ptr');
    Dec(Count);
  end
  else if Count > n then
  begin
    // the variables that a nested function uses, one by one
    FillArgv(Base + n, Count - n);
    Refs  := '%argv';
    Count := n;
  end;
  if n <> Count then Fail('a call with ' + Str(Count) + ' values, of a routine that takes ' + Str(n));
  Args := Arguments(Params, Base, Ord(Ret <> ''), n - 1);
  if Args <> '' then Args += ', ';
  CallScript(Func, Ret, Args + 'ptr ' + Refs, Params, Base);
end;

// [method, how many are pushed, whether the first is for the result, what they are]
procedure TLLVMEmitter.EmitInvokeVirtual(const Instr: TInstruction);
var
  Count, Base: Int32;
  Params: TLLVMParams;
  Obj, c, p, Ret, Func, Args: string;
begin
  Count  := Instr.Args[1].Arg;
  Base   := Length(States[StateAt[At]].Pushed) - Count;
  Params := Signature(Instr.Args[3], Ret);
  if Length(Params) <> Count then Fail('a method that is called with other values than it takes');
  Obj := LoadFrom(SlotPtr(Base + Instr.Args[2].Arg), 'ptr');
  p := Temp();
  Line(p + ' = getelementptr i8, ptr ' + Obj + ', i64 -24');
  c := LoadFrom(p, 'i64');
  p := Temp();
  Line(p + ' = getelementptr [' + Str(MethodCount) + ' x ptr], ptr @VMT, i64 ' + c + ', i64 ' + Str(Instr.Args[0].Arg));
  Func := LoadFrom(p, 'ptr');
  Args := Arguments(Params, Base, Ord(Ret <> ''), Count - 1);
  CallScript(Func, Ret, Args, Params, Base);
end;

// INVOKEX, a routine of the runtime: [routine, how many are pushed, has a result, what they are]
procedure TLLVMEmitter.EmitNative(const Instr: TInstruction);
var
  Count, Base: Int32;
  Name, r, Params, Res, Ret: string;
begin
  Count := Instr.Args[1].Arg;
  Base  := Length(States[StateAt[At]].Pushed) - Count;
  Name  := NativeName(Pointer(PtrUInt(Instr.Args[0].Addr)));

  Params := 'null';
  Res    := 'null';
  if Instr.Args[2].Arg <> 0 then
  begin
    Res := LentSlot(Base);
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
  TakePushed(Signature(Instr.Args[3], Ret), 0, Length(States[StateAt[At]].Pushed) - Instr.Args[1].Arg);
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
  begin
    CopyBytes(Address(Instr.Args[1]), '%a' + Str(p), Instr.Args[0].Arg);
    SyncArg(Instr.Args[1]);
  end else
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
    icNOOP, icERROR, icPASS, icNEWFRAME: ;

    icIncTry:
      begin
        SaveSlots(); // the handler finds them in memory
        a := NewLabel();
        Line('invoke void @llvm.seh.try.begin() to label %' + a + ' unwind label %D' + Str(At));
        Line(a + ':');
      end;
    icDecTry:
      begin
        a := NewLabel();
        Line('invoke void @llvm.seh.try.end() to label %' + a + ' unwind label %' + Region());
        Line(a + ':');
      end;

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
        Return(0);
        Open := False;
      end;

    icRET_RAISE:
      begin
        Return(1);
        Open := False;
      end;

    icPUSH, icPUSH_CLOSURE: Push(Address(Instr.Args[0]), Instr.Args[0]);
    icPUSHREF:
      begin
        Arg := Instr.Args[0];
        a   := LoadPointer(Arg);
        if not IsResult(Arg) then Arg.Pos := mpUnknown; // the variable is another
        Push(a, Arg);
      end;
    icPOP, icPOPH:          EmitPop(Instr);

    icINVOKE:         EmitInvoke(Instr);
    icINVOKE_VIRTUAL: EmitInvokeVirtual(Instr);
    icINVOKEX:        EmitNative(Instr);
    icFFICALL,
    icFFICALL_DYN:    EmitImport(Instr);
    icCREATE_CALLBACK: EmitCallback(Instr);
    icSPAWN:          EmitSpawn(Instr);

    icLOAD_GLOBAL:
      Store(Instr.Args[0], 'ptr', 'getelementptr (i8, ptr @G, i64 ' + Str(Instr.Args[1].Addr) + ')');

    icCOPY_GLOBAL:
      Store(Instr.Args[0], 'ptr', LoadFrom('getelementptr (i8, ptr @G, i64 ' + Str(Instr.Args[1].Addr) + ')', 'ptr'));

    icFILL:
      begin
        a := Address(Instr.Args[0]);
        if (Instr.Args[2].Arg = 0) and (IntType(Instr.Args[1].Arg) <> '') then
        begin
          if Instr.Args[1].Arg = 8 then Store(Instr.Args[0], 'ptr', 'null')
          else                          Store(Instr.Args[0], IntType(Instr.Args[1].Arg), '0');
        end else
        begin
          Line('call void @llvm.memset.p0.i64(ptr ' + a + ', i8 ' + Str(Instr.Args[2].Arg and $FF) + ', i64 ' + Str(Instr.Args[1].Arg) + ', i1 false)');
          SyncArg(Instr.Args[0]);
        end;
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
          SyncArg(Instr.Args[0]);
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
        Line('call void @xr_decref_' + Suffix + '(ptr ' + Lend(Instr.Args[0]) + ')');
        TakeBack(Instr.Args[0]);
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
        Line('call void @xr_decref_' + Suffix + '(ptr ' + LendPointer(Instr.Args[0]) + ')');
        if IsResult(Instr.Args[0]) then Fetch(RESULT_VAR);
        Line('br label %' + a);
        Line(a + ':');
      end;
    icUNIQUE_LIT:
      begin
        if Instr.Args[1].Arg = 0 then a := Lend(Instr.Args[0])
        else                          a := LendPointer(Instr.Args[0]);
        Line('call void @xr_str_unique(ptr ' + a + ')');
        TakeBack(Instr.Args[0]);
      end;

    icNEW:
      begin
        r := Temp();
        Line(r + ' = call ptr @xr_new(i64 ' + Str(Instr.Args[1].Arg) + ', i64 ' + Str(Instr.Args[2].Arg) + ')');
        Store(Instr.Args[0], 'ptr', r);
      end;
    icRELEASE:
      begin
        Line('call void @xr_release(ptr ' + Lend(Instr.Args[0]) + ')');
        TakeBack(Instr.Args[0]);
      end;
    icDYNCAST:
      begin
        r := Temp();
        v := Load(Instr.Args[1], 'ptr');
        a := Lend(Instr.Args[0]);
        Line(r + ' = call i32 @xr_cast(ptr ' + a + ', ptr ' + v + ', i32 ' + Str(Instr.Args[2].i32) + ', ' + Location() + ')');
        TakeBack(Instr.Args[0]);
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
        Line('call void @xr_get_exception(ptr ' + Lend(Instr.Args[0]) + ')');
        TakeBack(Instr.Args[0]);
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
  s, Header: string;

  // For LLVM it is used by code that it does not see, from here on
  procedure ShowToOthers(const Name: string);
  begin
    Output.Line('call void asm sideeffect "", "r,~{memory}"(ptr ' + Name + ')');
  end;

begin
  Cur       := Index;
  Temps     := 0;
  Labels    := 0;
  Open      := True;
  FailUsed  := False;
  ArgvSize  := 0;
  SlotCount := 0;
  Extras    := nil;
  Body.Clear();
  Cold.Clear();

  Flow();
  FindVars();
  if Funcs[Index].Ret <> '' then
    for i := Funcs[Index].First to Funcs[Index].Last do
      if ParamOf[i] = 0 then ResultSlot := ctx.Intermediate.Code.Data[i].Args[0].Addr;
  FindKept();

  if Funcs[Index].IsImport then
  begin
    if Length(Slots) < Length(Funcs[Index].Params) then SetLength(Slots, Length(Funcs[Index].Params));
    for k := 0 to High(Funcs[Index].Params) do
    begin
      Slots[k].Text   := '%a' + Str(k);
      Slots[k].Stored := False;
      Slots[k].v      := -1;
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
      k := Length(States[StateAt[i]].Pushed);
      if k > Length(Slots) then SetLength(Slots, k + 16);
      for k := 0 to Length(States[StateAt[i]].Pushed) - 1 do
      begin
        Slots[k].Text   := '';
        Slots[k].Stored := True;
        Slots[k].v      := -1;
      end;
    end;
    EmitInstruction(ctx.Intermediate.Code.Data[i]);
  end;
  if Open then Line('unreachable');
  PadText();

  // the start, now that it is known what it needs
  if Index = 0 then Header := 'define internal i32 @xm_body('
  else              Header := 'define internal ' + ReturnType(Funcs[Index].Ret) + ' @f' + Str(Index) + '(';
  for k := Ord(Funcs[Index].Ret <> '') to High(Funcs[Index].Params) do
  begin
    if k > Ord(Funcs[Index].Ret <> '') then Header += ', ';
    Header += Funcs[Index].Params[k].Typ + ' %a' + Str(k);
  end;
  if Funcs[Index].Endless then Header += ') #1' else Header += ') #0';
  if HasRegions then Header += ' personality ptr @__CxxFrameHandler3';
  Output.Line(Header + ' {');
  if Funcs[Index].Ret <> '' then
  begin
    Output.Line('%a0 = alloca ' + Funcs[Index].Ret + ', align 8');
    Output.Line('store ' + Funcs[Index].Ret + ' zeroinitializer, ptr %a0');
    if KeptResult = keepCopy then
    begin
      Output.Line('%ha = alloca ' + Funcs[Index].Ret + ', align 8');
      Output.Line('store volatile ' + Funcs[Index].Ret + ' zeroinitializer, ptr %ha');
    end;
    if KeptResult = keepPlace then ShowToOthers('%a0');
  end;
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
    if Kept[i] = keepPlace then ShowToOthers(s);
    if Kept[i] <> keepCopy then Continue;
    s := '%h' + Str(i);
    Output.Line(s + ' = alloca [' + Str(Size) + ' x i8], align 8');
    Output.Line('call void @llvm.memset.p0.i64(ptr align 8 ' + s + ', i8 0, i64 ' + Str(Size) + ', i1 true)');
  end;
  if ArgvSize > 0 then Output.Line('%argv = alloca [' + Str(ArgvSize) + ' x ptr], align 16');
  for i := 0 to SlotCount - 1 do
    Output.Line('%s' + Str(i) + ' = alloca ptr');
  for i := 0 to High(Extras) do Output.Line(Extras[i]);
  Output.AddAll(Body);
  Output.AddAll(Cold);
  Output.Line('}');
end;

// For the runtime, which knows no more of a function than how many values it is given:
// it finds its arguments itself
procedure TLLVMEmitter.EmitThunk(Index: Int32);
var
  k: Int32;
  s, Args, Typ, Ret: string;
begin
  s   := Str(Index);
  Ret := Funcs[Index].Ret;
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
    if (k = 0) and (Ret <> '') then Continue;
    Typ := Funcs[Index].Params[k].Typ;
    if Args <> '' then Args += ', ';
    if (Typ <> 'ptr') or (Funcs[Index].Params[k].Size = 8) then
    begin
      Output.Line('%u' + s + ' = load ' + Typ + ', ptr %p' + s + ', align 1');
      Args += Typ + ' %u' + s;
    end else
      Args += 'ptr %p' + s;
  end;
  Output.Line('%r = call ' + ReturnType(Ret) + ' @f' + Str(Index) + '(' + Args + ')');
  if Ret <> '' then
  begin
    Output.Line('%v = extractvalue ' + ReturnType(Ret) + ' %r, 0');
    Output.Line('%s = extractvalue ' + ReturnType(Ret) + ' %r, 1');
    Output.Line('store ' + Ret + ' %v, ptr %p0, align 1');
    Output.Line('ret i32 %s');
  end else
    Output.Line('ret i32 %r');
  Output.Line('}');
end;

// The function as a value. See the top of this file.
procedure TLLVMEmitter.EmitEntry(Index: Int32);
var
  k, n, First: Int32;
  s, f, Args, Given, Ret, Typ: string;
  Params: TLLVMParams;
  Call: TInstruction;
begin
  f      := Str(Index);
  Ret    := Funcs[Index].Ret;
  Params := Funcs[Index].Params;
  if Funcs[Index].IsImport then
  begin
    // that takes the address of each, a call gives what the function was declared with
    Call := ctx.Intermediate.Code.Data[Funcs[Index].First + 2];
    Params := ReadSignature(XType_Method(ctx.NativeCalls[FindImport(Call)].Typ).Signature(), Ret);
  end;
  First := Ord(Ret <> '');
  n     := Length(Params) - Funcs[Index].Captured;
  Args  := '';
  for k := First to n - 1 do
    Args += Params[k].Typ + ' %a' + Str(k) + ', ';
  Output.Line('define internal ' + ReturnType(Ret) + ' @v' + f + '(' + Args + 'ptr %refs) #0 {');
  Given := '';
  for k := First to High(Params) do
  begin
    s   := Str(k);
    Typ := Params[k].Typ;
    if k >= n then
    begin
      Output.Line('%x' + s + ' = getelementptr ptr, ptr %refs, i64 ' + Str(k - n));
      if (Typ <> 'ptr') or (Params[k].Size = 8) then
      begin
        Output.Line('%y' + s + ' = load ptr, ptr %x' + s);
        Output.Line('%a' + s + ' = load ' + Typ + ', ptr %y' + s + ', align 1');
      end else
        Output.Line('%a' + s + ' = load ptr, ptr %x' + s);
    end;
    if Given <> '' then Given += ', ';
    if Funcs[Index].IsImport and ((Typ <> 'ptr') or (Params[k].Size = 8)) then
    begin
      Output.Line('%m' + s + ' = alloca ' + Typ);
      Output.Line('store ' + Typ + ' %a' + s + ', ptr %m' + s);
      Given += 'ptr %m' + s;
    end else
      Given += Typ + ' %a' + s;
  end;
  if Funcs[Index].IsImport and (Ret <> '') then
  begin
    Output.Line('%res = alloca ' + Ret);
    Output.Line('store ' + Ret + ' zeroinitializer, ptr %res');
    if Given <> '' then Given := ', ' + Given;
    Output.Line('%s = call i32 @f' + f + '(ptr %res' + Given + ')');
    Output.Line('%v = load ' + Ret + ', ptr %res');
    Output.Line('%w = insertvalue ' + ReturnType(Ret) + ' poison, ' + Ret + ' %v, 0');
    Output.Line('%r = insertvalue ' + ReturnType(Ret) + ' %w, i32 %s, 1');
  end else
    Output.Line('%r = call ' + ReturnType(Ret) + ' @f' + f + '(' + Given + ')');
  Output.Line('ret ' + ReturnType(Ret) + ' %r');
  Output.Line('}');
end;

// What C calls for one of the script's functions. ctx: Callback in the runtime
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
  Output.Line('call void @xr_run_callback(ptr %ctx, ptr %argv, i64 ' + Str(n) + ')');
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
        if (Methods[i][k] < 0) or not ClassUsed[i] then Row += 'ptr @xr_abstract'
        else Row += 'ptr @f' + Str(Methods[i][k]);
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
      if ClassUsed[i] and (VMT.FreeAddr <> -1) and FuncAt.Get(Str(VMT.FreeAddr), Index) then s := '@v' + Str(Index);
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

  // what the runtime has to know of a function to call it, and a thread of its arguments
  n := 0;
  Row := '';
  for i := 1 to High(Funcs) do
  begin
    if not Funcs[i].IsValue then Continue;
    k := Length(Funcs[i].Params);
    s := '';
    for f := 0 to k - 1 do
    begin
      if f > 0 then s += ', ';
      s += '%Param { i64 ' + Str(Funcs[i].Params[f].Size) + ', i64 ' + Str(ManagedKind(Funcs[i].Params[f].BaseType)) + ' }';
    end;
    if HasSpawn then
      Output.Line('@M' + Str(i) + ' = private constant [' + Str(k) + ' x %Param] [' + s + ']');
    if n > 0 then Row += ', ';
    Row += '%Entry { ptr @v' + Str(i) + ', ptr @t' + Str(i) + ', i64 ' + Str(k) + ', ptr ';
    if HasSpawn then Row += '@M' + Str(i) + ' }' else Row += 'null }';
    Inc(n);
  end;
  Output.Line('@Entries = internal constant [' + Str(n) + ' x %Entry] [' + Row + ']');
  Output.Line('@xm_entries = constant ptr @Entries');
  Output.Line('@xm_entry_count = constant i64 ' + Str(n));

  // the variables of the functions that are used as values
  Output.Line('define void @xm_init() #0 {');
  for i := 1 to High(Funcs) do
    if Funcs[i].IsValue then
      Output.Line('store ptr @v' + Str(i) + ', ptr getelementptr (i8, ptr @G, i64 ' + Str(Funcs[i].DataLocation) + ')');
  // a handler finds the globals as they are: LLVM is not to know what is in them
  if AnyRegions then Output.Line('call void asm sideeffect "", "r,~{memory}"(ptr @G)');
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
  Cur := -1;
  FindRetained();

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
  Output.Line('%Entry = type { ptr, ptr, i64, ptr }');
  Output.Line('@xr_callback_error = external global i32');
  Output.Line('@xr_ask = external global i32');

  for i := 0 to High(Funcs) do
    if Funcs[i].Used then EmitFunction(i);
  for i := 1 to High(Funcs) do
    if Funcs[i].IsValue then
    begin
      EmitThunk(i);
      EmitEntry(i);
    end;
  for i := 0 to High(Callbacks) do EmitCallbackStub(i);
  for i := 0 to High(Options.Events) do EmitEvent(i);
  EmitData();

  // nil can be read, as far as LLVM knows: the fault is not to be optimized away
  Output.Line('attributes #0 = { nounwind uwtable null_pointer_is_valid }');
  Output.Line('attributes #1 = { nounwind uwtable null_pointer_is_valid "disable-tail-calls"="true" }');
  Output.Line('!llvm.module.flags = !{!1}');
  Output.Line('!1 = !{i32 2, !"eh-asynch", i32 1}');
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
