unit xpr.Native.CodeGen;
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
  x64 code for a whole program, straight from the intermediate code that the
  linker makes. No bytecode and no interpreter are involved: what comes out is
  a TProgramImage, which the runtime (xpr.native.runtime) loads and calls.

  Registers, the same in all code:
    rbx  the frame of the function, for top-level code the globals
    r12  the globals
    r13  the next free place on the argument stack
    r14  the thread's TNativeContext
  The four are kept by whoever is called, in both calling conventions. The
  rest is free to use within one instruction.

  Calls. The caller puts the address of each argument on the argument stack,
  as in the VM; the start of the callee takes them off. A function returns 0,
  or -1 when it raised.

  Errors. Which try an instruction is in is known here. So is where to go when
  something it calls raises: to the handler, or out of the function with -1.
  The code for that is behind the function, out of the way.

  Only what the program can reach is compiled.
}
{$I header.inc}

interface

uses
  SysUtils, Math,
  xpr.Types, xpr.Tokenizer, xpr.Errors, xpr.Intermediate, xpr.x64, xpr.Native.Image;

type
  // The name of a native routine or variable of the host, '' if it has none
  TNativeNamer = function(P: Pointer): string;

// IR is as the linker left it, and is changed: it is of no use to another
// backend after this.
procedure GenerateImage(var IR: TIntermediateCode; ABI: ENativeABI; NameOf: TNativeNamer; out Image: TProgramImage);

implementation

uses
  xpr.Dictionary, xpr.Tree, xpr.ConstObject, xpr.FrameInit, xpr.Bytecode;

const
  // Below the frame of a function: room that Win64 wants for the arguments of
  // what is called, then where r13 was at the start of each try
  SHADOW_SIZE = 32;

  ROOM = 64 * 1024; // the code of one instruction is shorter

type
  // where in the code something that is not known yet has to go
  EFixKind = (fxInstr, fxFunction, fxHandler, fxLeave, fxConst, fxSlot, fxTable);
  TFix = record
    Kind:  EFixKind;
    At:    Int32; // the 32 bits to fill in, relative to their end
    Index: Int64; // fxTable: the instruction, relative to Base
    Base:  Int32;
  end;
  TFixList = array of TFix;

  // A try that code can be in
  TTryNode = record
    Parent:  Int32; // -1: none
    Handler: Int32; // the instruction
    Depth:   Int32;
    Finally_: Boolean;
    IsRoot:  Boolean; // the one around the program, which goes on with the handler
    Code:    Int32; // where the entry of the handler is
  end;

  // Code out of the way: an error is on its way from instruction Instr
  TFailure = record
    Instr: Int32;
    Raised: Boolean; // here, and not in a function called here
    At: array of Int32; // the jumps to it
  end;

  TOperand = record
    Base:   EReg;
    Offset: Int64;
    InRip:  Boolean;
    Kind:   EFixKind;
    Index:  Int64;
  end;

  TFunctionInfo = record
    First, Last: Int32; // its instructions
    Data: Int64;        // its variable
    Name: Int32;        // in the string table, -1 for the top-level code
    Queued, Rewritten: Boolean;
    Code: Int32;
  end;

  TCodeGen = record
    IR:     ^TIntermediateCode;
    Image:  ^TProgramImage;
    ABI:    ENativeABI;
    NameOf: TNativeNamer;
    E:      TJitEmitter;
    Buffer: TBytes;

    Funcs:     array of TFunctionInfo; // 0: the top-level code
    FuncOf:    TStringToIntDict;       // by the address of its variable
    Queue:     array of Int32;
    Methods:   array of array of Int32; // of each class: a function, or -1
    FreeFunc:  array of Int32;
    UsedClass: array of Boolean;
    ConstAt:   array of Int32;  // by constant: its place, from the start of them, or -1
    ConstUsed: array of Int64;
    Slots:     TStringToIntDict;
    Names:     TStringToIntDict;

    // of the function that is being compiled
    Current:  Int32;
    NodeOf:   array of Int32;   // by instruction, from First: its try, -1 none, -2 never run
    CodeAt:   array of Int32;
    Nodes:    array of TTryNode;
    MaxDepth: Int32;
    FrameSize, FrameAt: Int32;
    Failures: array of TFailure;
    FirstFault: Int32;          // of this function, in Image.Faults
    LocalFix: TFixList;
    Fixes:    TFixList;         // of the whole program

    procedure Fail(i: Int32; const Msg: string);
    function Here(): Int32;
    procedure NeedRoom();
    procedure AddFix(Kind: EFixKind; Where: PInt32; Index: Int64);
    procedure PatchHere(At: Int32);

    procedure FindFunctions();
    procedure FindMethods();
    procedure UseFunction(Index: Int32);
    procedure UseClass(ID: Int32);
    function FunctionAt(const Arg: TInstructionData): Int32;
    procedure NoteUses(i: Int32);

    function SlotOf(Kind: ESlotKind; Index: Int32; const Text: string): Int32;
    function AddressSlot(i: Int32; const Arg: TInstructionData): Int32;
    function NameIndex(const S: string): Int32;
    function PlaceOf(i: Int32): Int32;

    function OperandOf(i: Int32; const Arg: TInstructionData): TOperand;
    procedure Emit(Pre: Byte; W: Boolean; const Opc: array of Byte; Reg: Byte; const Op: TOperand);
    procedure Lea(Reg: EReg; i: Int32; const Arg: TInstructionData);
    procedure LoadInt(Reg: EReg; i: Int32; const Arg: TInstructionData; Typ: EExpressBaseType);
    procedure LoadPtr(Reg: EReg; i: Int32; const Arg: TInstructionData);
    procedure StoreInt(Reg: EReg; i: Int32; const Arg: TInstructionData; Size: Int32);
    procedure LoadFloat(Reg: EXMMReg; i: Int32; const Arg: TInstructionData; Typ: EExpressBaseType);
    procedure StoreFloat(Reg: EXMMReg; i: Int32; const Arg: TInstructionData; Typ: EExpressBaseType);
    procedure SetReg(Reg: EReg; Value: Int64);
    procedure Copy(Dest, Src: EReg; Size: Int64);

    function Param(n: Int32): EReg;
    procedure LoadSlot(Reg: EReg; Slot: Int32);
    procedure CallRuntime(What: ERuntimeCall);
    procedure AddFailure(Where: PInt32; i: Int32; Raised: Boolean);
    procedure FailAlways(i: Int32; Raised: Boolean);
    procedure MayFault(i, First: Int32);
    procedure FailWhenSet(i: Int32; Raised: Boolean);
    procedure RaiseError(i: Int32; What: ECodeError);
    procedure JumpTo(Target: Int32);
    procedure JumpIf(Cond: EJccCondition; Target: Int32);

    procedure FindTries();
    procedure Compile(Index: Int32);
    procedure EmitEntry();
    procedure EmitLeave(Value: Int32);
    procedure EmitFailures();
    procedure EmitInstr(i: Int32);
    procedure EmitMove(i: Int32);
    procedure EmitBinary(i: Int32);
    procedure EmitFloatBinary(i: Int32; Typ: EExpressBaseType);
    procedure EmitInvoke(i: Int32);
    procedure EmitVirtual(i: Int32);
    procedure EmitNative(i: Int32);
    procedure EmitBoundsCheck(i: Int32);
    procedure EmitTable(i: Int32);

    procedure Finish();
    procedure EmitEnter();
    procedure PutClasses();
  end;

// ---------------------------------------------------------------------------
// Buffer
// ---------------------------------------------------------------------------

procedure TCodeGen.Fail(i: Int32; const Msg: string);
begin
  RaiseException('Cannot be compiled to an executable: ' + Msg, IR^.DocPos.Data[i]);
end;

function TCodeGen.Here(): Int32;
begin
  Result := E.CurrentPosition() - @Buffer[0];
end;

procedure TCodeGen.NeedRoom();
var At: Int32;
begin
  if Length(Buffer) = 0 then
  begin
    SetLength(Buffer, 16 * ROOM);
    E.Init(@Buffer[0], nil);
  end;
  At := Here();
  if At + ROOM <= Length(Buffer) then Exit;
  SetLength(Buffer, 2 * Length(Buffer));
  E.Init(@Buffer[At], nil);
end;

procedure TCodeGen.AddFix(Kind: EFixKind; Where: PInt32; Index: Int64);
var F: TFix;
begin
  F.Kind  := Kind;
  F.At    := PByte(Where) - @Buffer[0];
  F.Index := Index;
  F.Base  := F.At + 4;
  if Kind in [fxInstr, fxHandler, fxLeave, fxTable] then
  begin
    SetLength(LocalFix, Length(LocalFix) + 1);
    LocalFix[High(LocalFix)] := F;
  end else
  begin
    SetLength(Fixes, Length(Fixes) + 1);
    Fixes[High(Fixes)] := F;
  end;
end;

procedure TCodeGen.PatchHere(At: Int32);
begin
  PInt32(@Buffer[At])^ := Here() - At - 4;
end;

// ---------------------------------------------------------------------------
// What the program is made of
// ---------------------------------------------------------------------------

// Each function starts with a PASS that has its name, and all of them are
// behind the top-level code
procedure TCodeGen.FindFunctions();
var
  i, k: Int32;
  Order: array of Int32; // by instruction: the function that starts there
begin
  SetLength(Order, IR^.Code.Size);
  for i := 0 to High(IR^.FunctionTable) do
    Order[IR^.FunctionTable[i].CodeLocation] := i + 1;

  SetLength(Funcs, Length(IR^.FunctionTable) + 1);
  Funcs[0] := Default(TFunctionInfo);
  Funcs[0].Name := -1;
  Funcs[0].Data := -1;
  k := 0;
  for i := 0 to High(Order) do
    if Order[i] > 0 then
    begin
      Funcs[k].Last := i - 1;
      k := Order[i];
      Funcs[k] := Default(TFunctionInfo);
      Funcs[k].First := i;
      Funcs[k].Data  := IR^.FunctionTable[k - 1].DataLocation;
      Funcs[k].Name  := -1;
      if (IR^.Code.Data[i].Code = icPASS) and (IR^.Code.Data[i].nArgs = 1) then
        Funcs[k].Name := IR^.Code.Data[i].Args[0].Addr;
      FuncOf[IntToStr(Funcs[k].Data)] := k;
    end;
  Funcs[k].Last := High(Order);

  // one whose variable is given another value is not called directly
  for i := 0 to IR^.Code.High do
    if IR^.Code.Data[i].Code = icMOV then
    begin
      k := FunctionAt(IR^.Code.Data[i].Args[0]);
      if k > 0 then Funcs[k].Rewritten := True;
    end;
end;

function TCodeGen.FunctionAt(const Arg: TInstructionData): Int32;
var Found: SizeInt;
begin
  Result := -1;
  if (Arg.Pos = mpGlobal) and FuncOf.Get(IntToStr(Arg.Arg), Found) then
    Result := Found;
end;

// The methods of each class with those it inherits, as the VM fills its tables
// (TBytecodeEmitter.Compile)
procedure TCodeGen.FindMethods();
var
  i, k, n: Int32;
  Found: SizeInt;
begin
  SetLength(Methods, IR^.ClassVMTs.Size);
  SetLength(FreeFunc, IR^.ClassVMTs.Size);
  SetLength(UsedClass, IR^.ClassVMTs.Size);
  for i := 0 to High(Methods) do
  begin
    SetLength(Methods[i], VMT_SLOTS);
    for k := 0 to VMT_SLOTS - 1 do Methods[i][k] := -1;
  end;

  for i := 0 to High(IR^.FunctionTable) do
    if IR^.FunctionTable[i].ClassID <> -1 then
      Methods[IR^.FunctionTable[i].ClassID][IR^.FunctionTable[i].VMTIndex] := i + 1;

  for i := 1 to High(Methods) do
  begin
    n := IR^.ClassVMTs.Data[i].ParentID;
    if n < 0 then Continue;
    for k := 0 to VMT_SLOTS - 1 do
      if Methods[i][k] = -1 then Methods[i][k] := Methods[n][k];
  end;

  for i := 0 to High(Methods) do
    with IR^.ClassVMTs.Data[i] do
    begin
      for k := 0 to High(IntfMethods) do
        if IntfMethods[k].FromSlot >= 0 then
          Self.Methods[i][IntfMethods[k].Slot] := Self.Methods[i][IntfMethods[k].FromSlot]
        else if FuncOf.Get(IntToStr(IntfMethods[k].Addr), Found) then
          Self.Methods[i][IntfMethods[k].Slot] := Found;

      FreeFunc[i] := -1;
      if (FreeAddr <> -1) and FuncOf.Get(IntToStr(FreeAddr), Found) then
        FreeFunc[i] := Found;
    end;
end;

procedure TCodeGen.UseFunction(Index: Int32);
begin
  if (Index < 0) or Funcs[Index].Queued then Exit;
  Funcs[Index].Queued := True;
  SetLength(Queue, Length(Queue) + 1);
  Queue[High(Queue)] := Index;
end;

// There may be objects of it, so any method may be called
procedure TCodeGen.UseClass(ID: Int32);
var k: Int32;
begin
  while (ID >= 0) and not UsedClass[ID] do
  begin
    UsedClass[ID] := True;
    for k := 0 to VMT_SLOTS - 1 do UseFunction(Methods[ID][k]);
    UseFunction(FreeFunc[ID]);
    ID := IR^.ClassVMTs.Data[ID].ParentID;
  end;
end;

procedure TCodeGen.NoteUses(i: Int32);
var
  k: Int32;
  Arg: TInstructionData;
begin
  with IR^.Code.Data[i] do
  begin
    for k := 0 to nArgs - 1 do
    begin
      Arg := Args[k];
      if (Current = 0) and (Arg.Pos = mpLocal) then Arg.Pos := mpGlobal;
      if (Code in [icLOAD_GLOBAL, icCOPY_GLOBAL]) and (k = 1) then Arg.Pos := mpGlobal;
      UseFunction(FunctionAt(Arg));
    end;
    if Code in [icNEW, icCLASSREF] then UseClass(Args[1].i32);
  end;
end;

// ---------------------------------------------------------------------------
// Tables of the image
// ---------------------------------------------------------------------------

function TCodeGen.SlotOf(Kind: ESlotKind; Index: Int32; const Text: string): Int32;
var
  Found: SizeInt;
  Key: string;
begin
  Key := IntToStr(Ord(Kind)) + ':' + IntToStr(Index) + ':' + Text;
  if Slots.Get(Key, Found) then Exit(Found);
  Result := Length(Image^.Slots);
  SetLength(Image^.Slots, Result + 1);
  Image^.Slots[Result].Kind  := Kind;
  Image^.Slots[Result].Index := Index;
  Image^.Slots[Result].Text  := Text;
  Slots[Key] := Result;
end;

function TCodeGen.NameIndex(const S: string): Int32;
var Found: SizeInt;
begin
  if Names.Get(S, Found) then Exit(Found);
  Result := Length(Image^.Names);
  SetLength(Image^.Names, Result + 1);
  Image^.Names[Result] := S;
  Names[S] := Result;
end;

function TCodeGen.PlaceOf(i: Int32): Int32;
begin
  Result := Length(Image^.Places);
  SetLength(Image^.Places, Result + 1);
  with Image^.Places[Result] do
  begin
    Func := NameIndex('');
    if Funcs[Current].Name >= 0 then Func := NameIndex(IR^.StringTable[Funcs[Current].Name]);
    Document := NameIndex(IR^.DocPos.Data[i].Document);
    Line     := IR^.DocPos.Data[i].Line;
    Column   := IR^.DocPos.Data[i].Column;
  end;
end;

// ---------------------------------------------------------------------------
// Operands
// ---------------------------------------------------------------------------

// A constant that is an address in this process gets a slot: the runtime has
// the same thing at another address
function TCodeGen.AddressSlot(i: Int32; const Arg: TInstructionData): Int32;
var
  P: Pointer;
  Count, Address: Int64;
begin
  Result := -1;
  if (Arg.Pos <> mpConst) or (Arg.BaseType in XprStringTypes) then Exit;
  if not (IR^.Constants.Data[Arg.Arg].Typ in XprPointerTypes) then Exit;
  P := IR^.Constants.Data[Arg.Arg].val_p;
  if P = nil then Exit;
  Count := StaticRangeCount(P);
  if Count >= 0 then
    Result := SlotOf(slArrayHead, 0, IntToStr(Count))
  else if ConstObjectAddress(P, Address) then
    Result := SlotOf(slConstObject, 0, IntToStr(Address));
end;

// Where Arg is. For a variable of the runtime this puts its address in r11.
function TCodeGen.OperandOf(i: Int32; const Arg: TInstructionData): TOperand;
var
  Name: string;
  Slot: Int32;
begin
  Result := Default(TOperand);
  case Arg.Pos of
    mpLocal:  begin Result.Base := rbx; Result.Offset := Arg.Arg; end;
    mpGlobal: begin Result.Base := r12; Result.Offset := Arg.Arg; end;
    mpConst:
      begin
        if Arg.BaseType in XprStringTypes then Fail(i, 'a constant string is used as a variable');
        Slot := AddressSlot(i, Arg);
        if Slot >= 0 then
        begin
          Result.InRip := True;
          Result.Kind  := fxSlot;
          Result.Index := Slot;
          Exit;
        end;
        if ConstAt[Arg.Arg] < 0 then
        begin
          ConstAt[Arg.Arg] := Length(ConstUsed) * 8;
          SetLength(ConstUsed, Length(ConstUsed) + 1);
          ConstUsed[High(ConstUsed)] := IR^.Constants.Data[Arg.Arg].val_i64;
        end;
        Result.InRip := True;
        Result.Kind  := fxConst;
        Result.Index := ConstAt[Arg.Arg];
      end;
    mpHeap:
      begin
        Name := NameOf(Pointer(PtrUInt(Arg.Arg)));
        if Name = '' then Fail(i, 'it uses a variable of the host');
        LoadSlot(r11, SlotOf(slNativeVar, 0, Name));
        Result.Base := r11;
      end;
  else
    Fail(i, 'an operand without a place');
  end;
end;

procedure TCodeGen.Emit(Pre: Byte; W: Boolean; const Opc: array of Byte; Reg: Byte; const Op: TOperand);
begin
  if Op.InRip then AddFix(Op.Kind, E.EncRip(Pre, W, Opc, Reg), Op.Index)
  else             E.EncMem(Pre, W, Opc, Reg, Ord(Op.Base), Op.Offset);
end;

procedure TCodeGen.Lea(Reg: EReg; i: Int32; const Arg: TInstructionData);
begin
  Emit(0, True, [$8D], Ord(Reg), OperandOf(i, Arg));
end;

procedure TCodeGen.SetReg(Reg: EReg; Value: Int64);
begin
  if Value = 0 then
    E.Enc(0, False, [$31], 3, Ord(Reg), Ord(Reg), 0)
  else if (Value > 0) and (Value <= High(UInt32)) then
    E.MOV_Reg_Imm32(Reg, Int32(Value))
  else if (Value >= Low(Int32)) and (Value < 0) then
  begin
    E.Enc(0, True, [$C7], 3, 0, Ord(Reg), 0); // mov Reg, the value with its sign
    E.WriteBytes(@Value, 4);
  end
  else
    E.MOV_Reg_Imm64(Reg, Value);
end;

// The value in all 64 bits, by its own sign
procedure TCodeGen.LoadInt(Reg: EReg; i: Int32; const Arg: TInstructionData; Typ: EExpressBaseType);
var Value: Int64;
begin
  if (Arg.Pos = mpConst) and not (Arg.BaseType in XprStringTypes) and (AddressSlot(i, Arg) < 0) then
  begin
    Value := IR^.Constants.Data[Arg.Arg].val_i64;
    case Typ of
      xtInt8:   Value := Int8(Value);
      xtInt16:  Value := Int16(Value);
      xtInt32:  Value := Int32(Value);
      xtUInt8:  Value := UInt8(Value);
      xtUInt16: Value := UInt16(Value);
      xtUInt32: Value := UInt32(Value);
    end;
    SetReg(Reg, Value);
    Exit;
  end;
  case Typ of
    xtInt8:   Emit(0, True,  [$0F, $BE], Ord(Reg), OperandOf(i, Arg));
    xtInt16:  Emit(0, True,  [$0F, $BF], Ord(Reg), OperandOf(i, Arg));
    xtInt32:  Emit(0, True,  [$63],      Ord(Reg), OperandOf(i, Arg));
    xtUInt8:  Emit(0, False, [$0F, $B6], Ord(Reg), OperandOf(i, Arg));
    xtUInt16: Emit(0, False, [$0F, $B7], Ord(Reg), OperandOf(i, Arg));
    xtUInt32: Emit(0, False, [$8B],      Ord(Reg), OperandOf(i, Arg));
  else
    Emit(0, True, [$8B], Ord(Reg), OperandOf(i, Arg));
  end;
end;

procedure TCodeGen.LoadPtr(Reg: EReg; i: Int32; const Arg: TInstructionData);
begin
  LoadInt(Reg, i, Arg, xtInt64);
end;

// Reg is one of rax, rcx, rdx
procedure TCodeGen.StoreInt(Reg: EReg; i: Int32; const Arg: TInstructionData; Size: Int32);
var Op: TOperand;
begin
  Op := OperandOf(i, Arg);
  case Size of
    1: Emit(0,   False, [$88], Ord(Reg), Op);
    2: Emit($66, False, [$89], Ord(Reg), Op);
    4: Emit(0,   False, [$89], Ord(Reg), Op);
  else
    Emit(0, True, [$89], Ord(Reg), Op);
  end;
end;

procedure TCodeGen.LoadFloat(Reg: EXMMReg; i: Int32; const Arg: TInstructionData; Typ: EExpressBaseType);
begin
  if Typ = xtSingle then Emit($F3, False, [$0F, $10], Ord(Reg), OperandOf(i, Arg))
  else                   Emit($F2, False, [$0F, $10], Ord(Reg), OperandOf(i, Arg));
end;

procedure TCodeGen.StoreFloat(Reg: EXMMReg; i: Int32; const Arg: TInstructionData; Typ: EExpressBaseType);
begin
  if Typ = xtSingle then Emit($F3, False, [$0F, $11], Ord(Reg), OperandOf(i, Arg))
  else                   Emit($F2, False, [$0F, $11], Ord(Reg), OperandOf(i, Arg));
end;

// Size bytes from [Src] to [Dest], which are not r10. (It is read whole before
// it is written up to 8 bytes; more overlap only where the VM's Move is meant.)
procedure TCodeGen.Copy(Dest, Src: EReg; Size: Int64);
var At: Int64;
begin
  case Size of
    1, 2, 4, 8, 16, 24, 32, 40, 48, 56, 64: ;
  else
    if Size <= 0 then Exit;
    // a bad address has to fail here, not in the runtime
    E.EncMem(0, False, [$84], Ord(rax), Ord(Src), 0);  // test [Src], al
    E.EncMem(0, False, [$84], Ord(rax), Ord(Dest), 0);
    if Dest <> Param(0) then
    begin
      // the source may be in the register that Dest has to go to
      E.MOV_Reg_Reg(r10, Src);
      E.MOV_Reg_Reg(Param(0), Dest);
      E.MOV_Reg_Reg(Param(1), r10);
    end else
      E.MOV_Reg_Reg(Param(1), Src);
    SetReg(Param(2), Size);
    CallRuntime(rcMove);
    Exit;
  end;

  At := 0;
  case Size of
    1: begin E.EncMem(0,   False, [$0F, $B6], Ord(r10), Ord(Src), 0); E.EncMem(0,   False, [$88], Ord(r10), Ord(Dest), 0); end;
    2: begin E.EncMem(0,   False, [$0F, $B7], Ord(r10), Ord(Src), 0); E.EncMem($66, False, [$89], Ord(r10), Ord(Dest), 0); end;
    4: begin E.EncMem(0,   False, [$8B],      Ord(r10), Ord(Src), 0); E.EncMem(0,   False, [$89], Ord(r10), Ord(Dest), 0); end;
  else
    while At < Size do
    begin
      E.EncMem(0, True, [$8B], Ord(r10), Ord(Src),  At);
      E.EncMem(0, True, [$89], Ord(r10), Ord(Dest), At);
      Inc(At, 8);
    end;
  end;
end;

// ---------------------------------------------------------------------------
// Calls of the runtime, errors, jumps
// ---------------------------------------------------------------------------

function TCodeGen.Param(n: Int32): EReg;
const
  REGS: array[ENativeABI] of array[0..3] of EReg = ((rdi, rsi, rdx, rcx), (rcx, rdx, r8, r9));
begin
  Result := REGS[ABI][n];
end;

procedure TCodeGen.LoadSlot(Reg: EReg; Slot: Int32);
begin
  AddFix(fxSlot, E.EncRip(0, True, [$8B], Ord(Reg)), Slot);
end;

procedure TCodeGen.CallRuntime(What: ERuntimeCall);
begin
  AddFix(fxSlot, E.EncRip(0, False, [$FF], 2), SlotOf(slRuntime, Ord(What), ''));
end;

// The jump that Where is part of is taken when instruction i has failed
procedure TCodeGen.AddFailure(Where: PInt32; i: Int32; Raised: Boolean);
var k: Int32;
begin
  k := High(Failures);
  if (k < 0) or (Failures[k].Instr <> i) or (Failures[k].Raised <> Raised) then
  begin
    Inc(k);
    SetLength(Failures, k + 1);
    Failures[k].Instr  := i;
    Failures[k].Raised := Raised;
    Failures[k].At     := nil;
  end;
  SetLength(Failures[k].At, Length(Failures[k].At) + 1);
  Failures[k].At[High(Failures[k].At)] := PByte(Where) - @Buffer[0];
end;

procedure TCodeGen.FailAlways(i: Int32; Raised: Boolean);
begin
  AddFailure(E.JMP_Rel32(), i, Raised);
end;

// after a call that returns something else than 0 when it raised
procedure TCodeGen.FailWhenSet(i: Int32; Raised: Boolean);
begin
  E.Enc(0, False, [$85], 3, Ord(rax), Ord(rax), 0);
  AddFailure(E.Jcc_Rel32(jne), i, Raised);
end;

// The code of instruction i from First on uses an address of the program.
// Target is the try it is in until EmitFailures puts in the code.
procedure TCodeGen.MayFault(i, First: Int32);
var k: Int32;
begin
  k := Length(Image^.Faults);
  SetLength(Image^.Faults, k + 1);
  Image^.Faults[k].First  := First;
  Image^.Faults[k].Last   := Here();
  Image^.Faults[k].Target := NodeOf[i - Funcs[Current].First];
  Image^.Faults[k].Place  := PlaceOf(i);
end;

procedure TCodeGen.RaiseError(i: Int32; What: ECodeError);
begin
  E.MOV_Reg_Reg(Param(0), r14);
  SetReg(Param(1), Ord(What));
  CallRuntime(rcRaiseError);
  FailAlways(i, True);
end;

procedure TCodeGen.JumpTo(Target: Int32);
begin
  AddFix(fxInstr, E.JMP_Rel32(), Target);
end;

procedure TCodeGen.JumpIf(Cond: EJccCondition; Target: Int32);
begin
  AddFix(fxInstr, E.Jcc_Rel32(Cond), Target);
end;

// ---------------------------------------------------------------------------
// A function
// ---------------------------------------------------------------------------

// Follows the code of the current function: which instructions run, and in
// which try
procedure TCodeGen.FindTries();
type
  TStep = record At, Node: Int32; end;
var
  First, Last: Int32;
  Steps: array of TStep;
  Count, i, Node, k: Int32;

  procedure Go(At, Node: Int32);
  begin
    // The try around the program has no end: what cleans up at the end of the
    // program is its handler too
    if (Current = 0) and (Node >= 0) and (Nodes[Node].Handler = At) then
    begin
      Nodes[Node].IsRoot := True;
      Node := Nodes[Node].Parent;
    end;
    if (At < First) or (At > Last) then
      Fail(First, 'a jump leaves the function');
    if NodeOf[At - First] <> -2 then
    begin
      if NodeOf[At - First] <> Node then Fail(At, 'it is run both in and out of a try');
      Exit;
    end;
    NodeOf[At - First] := Node;
    if Count = Length(Steps) then SetLength(Steps, 2 * Count + 64);
    Steps[Count].At   := At;
    Steps[Count].Node := Node;
    Inc(Count);
  end;

begin
  First := Funcs[Current].First;
  Last  := Funcs[Current].Last;
  SetLength(NodeOf, Last - First + 1);
  for i := 0 to High(NodeOf) do NodeOf[i] := -2;
  Nodes    := nil;
  MaxDepth := 0;
  Steps    := nil;
  Count    := 0;
  Go(First, -1);

  while Count > 0 do
  begin
    Dec(Count);
    i    := Steps[Count].At;
    Node := Steps[Count].Node;
    with IR^.Code.Data[i] do
      case Code of
        icRET, icRET_RAISE, icRAISE: ;
        icJMP: Go(Args[0].Arg, Node);
        icRELJMP, icJBREAK, icJCONT, icJFUNC: Go(i + 1 + Args[0].Arg, Node);
        icJZ, icJNZ, icJNIL:
          begin
            Go(i + 1, Node);
            Go(i + 1 + Args[1].Arg, Node);
          end;
        icJTABLE:
          for k := 0 to Args[2].Arg do Go(i + 1 + k, Node);
        icIncTry:
          begin
            k := Length(Nodes);
            SetLength(Nodes, k + 1);
            Nodes[k].Parent   := Node;
            Nodes[k].Handler  := Args[0].Arg;
            Nodes[k].Finally_ := (nArgs > 1) and (Args[1].Arg = 1);
            Nodes[k].IsRoot   := False;
            Nodes[k].Depth    := 0;
            Nodes[k].Code     := -1;
            if Node >= 0 then Nodes[k].Depth := Nodes[Node].Depth + 1;
            MaxDepth := Max(MaxDepth, Nodes[k].Depth + 1);
            Go(Args[0].Arg, Node);
            Go(i + 1, k);
          end;
        icDecTry:
          begin
            if Node < 0 then Fail(i, 'a try ends that did not start');
            Go(i + 1, Nodes[Node].Parent);
          end;
      else
        Go(i + 1, Node);
      end;
  end;
end;

procedure TCodeGen.EmitLeave(Value: Int32);
begin
  SetReg(rax, Value);
  E.Enc(0, True, [$81], 3, 0, Ord(rsp), 0); // add rsp, ..
  E.WriteBytes(@FrameSize, 4);
  E.WriteBytes([$5B]);                      // pop rbx
  E.RET();
end;

procedure TCodeGen.EmitEntry();
var
  i, At: Int32;
  Size: Int64;

  procedure Zero(Range: Int64);
  var
    Lo, Hi: Int64;
    Loop: PByte;
  begin
    if Range = 0 then Exit;
    Lo := FrameZeroLo(Range);
    Hi := FrameZeroHi(Range);
    if Hi - Lo <= 64 then
      while Lo < Hi do
      begin
        E.EncMem(0, True, [$89], Ord(rax), Ord(rbx), Lo);
        Inc(Lo, 8);
      end
    else
    begin
      E.EncMem(0, True, [$8D], Ord(rcx), Ord(rbx), Lo);
      SetReg(rdx, (Hi - Lo + 7) div 8);
      Loop := E.CurrentPosition();
      E.EncMem(0, True, [$89], Ord(rax), Ord(rcx), 0);
      E.WriteBytes([$48, $83, $C1, $08]); // add rcx, 8
      E.WriteBytes([$FF, $CA]);           // dec edx
      E.WriteBytes([$75, Byte(Loop - E.CurrentPosition() - 2)]);
    end;
  end;

begin
  i := Funcs[Current].First;
  Size := 0;
  if Current > 0 then
  begin
    while (i <= Funcs[Current].Last) and (IR^.Code.Data[i].Code <> icNEWFRAME) do Inc(i);
    if i > Funcs[Current].Last then Fail(Funcs[Current].First, 'a function without a frame');
    Size := IR^.Code.Data[i].Args[0].Arg + 8;
  end;
  if Size > 256 * 1024 * 1024 then Fail(i, 'its variables do not fit on the stack');

  // rsp is 8 beside a multiple of 16 when the function is called, and right
  // again after the push
  FrameAt   := SHADOW_SIZE + ((MaxDepth * 8 + 15) and not 15);
  FrameSize := FrameAt + ((Size + 15) and not Int64(15));

  E.WriteBytes([$53]);                                    // push rbx
  E.EncMem(0, True, [$8D], Ord(rax), Ord(rsp), -FrameSize);
  E.EncMem(0, True, [$3B], Ord(rax), Ord(r14), CTX_STACK_LIMIT);
  At := PByte(E.Jcc_Rel32(jae)) - @Buffer[0];
  // Too deep. What was passed stays on the argument stack: who handles this
  // sets that back
  E.WriteBytes([$48, $83, $EC, SHADOW_SIZE]);             // sub rsp, 32
  E.MOV_Reg_Reg(Param(0), r14);
  SetReg(Param(1), Ord(reStackOverflow));
  CallRuntime(rcRaiseError);
  E.MOV_Reg_Reg(Param(0), r14);
  SetReg(Param(1), PlaceOf(i));
  CallRuntime(rcTraceRaise);
  E.WriteBytes([$48, $83, $C4, SHADOW_SIZE]);             // add rsp, 32
  SetReg(rax, -1);
  E.WriteBytes([$5B]);
  E.RET();
  PatchHere(At);

  // Windows has the stack grow by one page at a time
  if (ABI = abiWin64) and (FrameSize > 4096) then
  begin
    At := 4096;
    while At < FrameSize do
    begin
      E.EncMem(0, False, [$85], Ord(rax), Ord(rsp), -At); // test [rsp-At], eax
      Inc(At, 4096);
    end;
  end;

  E.MOV_Reg_Reg(rsp, rax);
  if Current = 0 then
  begin
    E.MOV_Reg_Reg(rbx, r12);
    Exit;
  end;
  E.EncMem(0, True, [$8D], Ord(rbx), Ord(rsp), FrameAt);
  with IR^.Code.Data[i] do
    if (Args[3].Arg <> 0) or (Args[4].Arg <> 0) then
    begin
      SetReg(rax, 0);
      Zero(Args[4].Arg);
      if Args[4].Arg <> 0 then Zero(Args[3].Arg);
    end;
end;

// Behind the function: where errors go
procedure TCodeGen.EmitFailures();
var
  i, k, At, Node, LeaveAt: Int32;
begin
  // the handlers
  for i := 0 to High(Nodes) do
  begin
    NeedRoom();
    Nodes[i].Code := Here();
    E.EncMem(0, True, [$8B], Ord(r13), Ord(rsp), SHADOW_SIZE + 8 * Nodes[i].Depth);
    if Nodes[i].IsRoot then
    begin
      E.EncMem(0, True, [$C7], 0, Ord(r14), CTX_FAILED); // mov qword [r14 + ..], 1
      E.WriteBytes([1, 0, 0, 0]);
    end;
    if (IR^.Code.Data[Nodes[i].Handler].Code = icGET_EXCEPTION) and not Nodes[i].Finally_ then
    begin
      // Halt runs what cleans up, but no except
      E.EncMem(0, False, [$83], 7, Ord(r14), CTX_STOPPING); // cmp dword [r14 + ..], 0
      E.WriteBytes([0]);
      if Nodes[i].Parent >= 0 then AddFix(fxHandler, E.Jcc_Rel32(jne), Nodes[i].Parent)
      else                         AddFix(fxLeave,   E.Jcc_Rel32(jne), 0);
    end;
    JumpTo(Nodes[i].Handler);
  end;

  // each place an error can come from says so for the trace
  for i := 0 to High(Failures) do
  begin
    NeedRoom();
    for k := 0 to High(Failures[i].At) do PatchHere(Failures[i].At[k]);
    E.MOV_Reg_Reg(Param(0), r14);
    SetReg(Param(1), PlaceOf(Failures[i].Instr));
    if Failures[i].Raised then CallRuntime(rcTraceRaise)
    else                       CallRuntime(rcTraceCall);
    Node := NodeOf[Failures[i].Instr - Funcs[Current].First];
    if Node >= 0 then AddFix(fxHandler, E.JMP_Rel32(), Node)
    else              AddFix(fxLeave,   E.JMP_Rel32(), 0);
  end;

  // a bad address, the same for all code in one try. rax has the place
  for Node := -1 to High(Nodes) do
  begin
    At := -1;
    for i := FirstFault to High(Image^.Faults) do
      if Image^.Faults[i].Target = Node then
      begin
        if At < 0 then At := Here();
        Image^.Faults[i].Target := -2 - At; // (not to be taken for a try)
      end;
    if At < 0 then Continue;
    NeedRoom();
    E.WriteBytes([$41, $57]);                // push r15, only to keep it
    E.WriteBytes([$48, $83, $EC, 40]);       // sub rsp, 40
    E.MOV_Reg_Reg(r15, rax);
    E.MOV_Reg_Reg(Param(0), r14);
    SetReg(Param(1), Ord(reBadAddress));
    CallRuntime(rcRaiseError);
    E.MOV_Reg_Reg(Param(0), r14);
    E.MOV_Reg_Reg(Param(1), r15);
    CallRuntime(rcTraceRaise);
    E.WriteBytes([$48, $83, $C4, 40]);       // add rsp, 40
    E.WriteBytes([$41, $5F]);                // pop r15
    if Node >= 0 then AddFix(fxHandler, E.JMP_Rel32(), Node)
    else              AddFix(fxLeave,   E.JMP_Rel32(), 0);
  end;
  for i := FirstFault to High(Image^.Faults) do
    Image^.Faults[i].Target := -2 - Image^.Faults[i].Target;

  NeedRoom();
  LeaveAt := Here();
  EmitLeave(-1);

  for i := 0 to High(LocalFix) do
    with LocalFix[i] do
    begin
      case Kind of
        fxInstr, fxTable: k := CodeAt[Index - Funcs[Current].First];
        fxHandler:        k := Nodes[Index].Code;
      else
        k := LeaveAt;
      end;
      PInt32(@Buffer[LocalFix[i].At])^ := k - Base;
    end;
end;

procedure TCodeGen.Compile(Index: Int32);
var
  i, First: Int32;
begin
  Current := Index;
  First   := Funcs[Index].First;
  FindTries();
  Failures := nil;
  LocalFix := nil;
  FirstFault := Length(Image^.Faults);
  SetLength(CodeAt, Length(NodeOf));

  NeedRoom();
  while Here() and 15 <> 0 do E.WriteBytes([$CC]);
  Funcs[Index].Code := Here();
  EmitEntry();
  for i := First to Funcs[Index].Last do
  begin
    CodeAt[i - First] := Here();
    if NodeOf[i - First] = -2 then Continue;
    NeedRoom();
    NoteUses(i);
    EmitInstr(i);
    if IR^.Code.Data[i].Code in [icMOVH, icDREF, icRPOP, icREFCNT, icDIV, icMOD, icPOP] then
      MayFault(i, CodeAt[i - First]);
  end;
  EmitFailures();
end;

// ---------------------------------------------------------------------------
// Instructions
// ---------------------------------------------------------------------------

// What the VM does for MOV and MOVH, see TBytecodeEmitter.SpecializeMOV: a
// string to a string variable, a number to one of another type, or bytes
procedure TCodeGen.EmitMove(i: Int32);
var
  Src, Dest: EExpressBaseType;
  SrcSize, DestSize: Int32;
  Store: Boolean;
  Size: Int64;

  procedure Text(What: ERuntimeCall);
  begin
    Lea(Param(0), i, IR^.Code.Data[i].Args[0]);
    CallRuntime(What);
  end;

  // Args[0] holds the address to write to
  procedure PutInt();
  begin
    if not Store then
      StoreInt(rax, i, IR^.Code.Data[i].Args[0], DestSize)
    else
    begin
      LoadPtr(rcx, i, IR^.Code.Data[i].Args[0]);
      case DestSize of
        1: E.EncMem(0,   False, [$88], Ord(rax), Ord(rcx), 0);
        2: E.EncMem($66, False, [$89], Ord(rax), Ord(rcx), 0);
        4: E.EncMem(0,   False, [$89], Ord(rax), Ord(rcx), 0);
      else
        E.EncMem(0, True, [$89], Ord(rax), Ord(rcx), 0);
      end;
    end;
  end;

  procedure PutFloat();
  var Pre: Byte;
  begin
    if not Store then
      StoreFloat(xmm0, i, IR^.Code.Data[i].Args[0], Dest)
    else
    begin
      LoadPtr(rcx, i, IR^.Code.Data[i].Args[0]);
      if Dest = xtSingle then Pre := $F3 else Pre := $F2;
      E.EncMem(Pre, False, [$0F, $11], Ord(xmm0), Ord(rcx), 0);
    end;
  end;

begin
  with IR^.Code.Data[i] do
  begin
    Dest  := Args[0].BaseType;
    Src   := Args[1].BaseType;
    Store := Code = icMOVH;

    if (Dest in XprStringTypes) and (Src = Dest) and (Args[1].Pos = mpConst) then
    begin
      if Dest = xtAnsiString then
      begin
        LoadSlot(Param(1), SlotOf(slString, 0, IR^.StringTable[Args[1].Arg]));
        Text(rcAssignStr);
      end else
      begin
        LoadSlot(Param(1), SlotOf(slWideString, 0, IR^.StringTable[Args[1].Arg]));
        Text(rcAssignWide);
      end;
      Exit;
    end;
    if (Dest = xtAnsiString) and (Src = xtAnsiChar) then
    begin
      LoadInt(Param(1), i, Args[1], xtUInt8);
      Text(rcCharToStr);
      Exit;
    end;
    if (Dest = xtUnicodeString) and (Src = xtUnicodeChar) then
    begin
      LoadInt(Param(1), i, Args[1], xtUInt16);
      Text(rcCharToWide);
      Exit;
    end;

    if Src  in XprPointerTypes then Src  := BaseIntType(Src);
    if Dest in XprPointerTypes then Dest := BaseIntType(Dest);
    SrcSize  := XprTypeSize[Src];
    DestSize := XprTypeSize[Dest];

    if (Dest in XprFloatTypes) and (Src in XprSimpleTypes) then
    begin
      if Src in XprFloatTypes then
      begin
        LoadFloat(xmm0, i, Args[1], Src);
        if (Src = xtSingle) and (Dest = xtDouble) then E.CVTSS2SD_XMM_XMM(xmm0, xmm0);
        if (Src = xtDouble) and (Dest = xtSingle) then E.CVTSD2SS_XMM_XMM(xmm0, xmm0);
      end else
      begin
        case Src of
          xtBool, xtAnsiChar: Src := xtUInt8;
          xtUnicodeChar:      Src := xtUInt16;
        end;
        LoadInt(rax, i, Args[1], Src);
        if Src = xtUInt64 then            E.CVTU64_XMM_Reg(xmm0, rax, rcx, rdx, Dest = xtSingle)
        else if Dest = xtSingle then      E.CVTSI2SS_XMM_Reg64(xmm0, rax)
        else                              E.CVTSI2SD_XMM_Reg(xmm0, rax);
      end;
      PutFloat();
      Exit;
    end;

    if (Dest in XprSimpleTypes) and (Src in XprSimpleTypes) then
    begin
      // what is cut off does not matter; a character and a bool have no sign
      case Src of
        xtBool, xtAnsiChar: Src := xtUInt8;
        xtUnicodeChar:      Src := xtUInt16;
        xtSingle:           Src := xtUInt32;
        xtDouble:           Src := xtInt64;
      end;
      LoadInt(rax, i, Args[1], Src);
      PutInt();
      Exit;
    end;

    // a record, or something of no known type: as many bytes as it says
    Size := Args[2].i32;
    if Args[1].Pos = mpConst then
      if Args[1].BaseType in XprStringTypes then Fail(i, 'a string is moved to something else');
    Lea(rax, i, Args[1]);
    if Store then LoadPtr(rcx, i, Args[0])
    else          Lea(rcx, i, Args[0]);
    Copy(rcx, rax, Size);
  end;
end;

procedure TCodeGen.EmitFloatBinary(i: Int32; Typ: EExpressBaseType);
var
  Pre: Byte;
  Call: ERuntimeCall;

  // in xmm0 and xmm1. An unordered compare sets the carry, zero and parity flags
  procedure Compare(Swapped: Boolean; Cond: ESetccCondition);
  begin
    if Swapped then
      if Typ = xtSingle then E.UCOMISS_XMM_XMM(xmm1, xmm0) else E.UCOMISD_XMM_XMM(xmm1, xmm0)
    else
      if Typ = xtSingle then E.UCOMISS_XMM_XMM(xmm0, xmm1) else E.UCOMISD_XMM_XMM(xmm0, xmm1);
    E.SETcc(Cond, rax);
  end;

begin
  with IR^.Code.Data[i] do
  begin
    LoadFloat(xmm0, i, Args[0], Typ);
    LoadFloat(xmm1, i, Args[1], Typ);
    if Typ = xtSingle then Pre := $F3 else Pre := $F2;
    case Code of
      icADD: E.Enc(Pre, False, [$0F, $58], 3, Ord(xmm0), Ord(xmm1), 0);
      icSUB: E.Enc(Pre, False, [$0F, $5C], 3, Ord(xmm0), Ord(xmm1), 0);
      icMUL: E.Enc(Pre, False, [$0F, $59], 3, Ord(xmm0), Ord(xmm1), 0);
      icDIV: E.Enc(Pre, False, [$0F, $5E], 3, Ord(xmm0), Ord(xmm1), 0);
      icMOD, icPOW:
        begin
          if Code = icMOD then Call := rcModDouble else Call := rcPowDouble;
          if Typ = xtSingle then Inc(Call);
          CallRuntime(Call);
        end;
      icEQ, icNEQ:
        begin
          Compare(False, setnp);
          E.SETcc(sete, rcx);
          E.WriteBytes([$20, $C8]);                    // and al, cl
          if Code = icNEQ then E.WriteBytes([$34, 1]); // xor al, 1
        end;
      icGT:  Compare(False, seta);
      icGTE: Compare(False, setae);
      icLT:  Compare(True,  seta);
      icLTE: Compare(True,  setae);
    else
      Fail(i, 'this operator has no meaning for a float');
    end;
    if Code in [icADD, icSUB, icMUL, icDIV, icMOD, icPOW] then
      StoreFloat(xmm0, i, Args[2], Typ)
    else
      StoreInt(rax, i, Args[2], 1);
  end;
end;

procedure TCodeGen.EmitBinary(i: Int32);
var
  Typ: EExpressBaseType;
  Signed, Wide: Boolean;
  Size, Over: Int32;

  procedure Compare(IfSigned, IfNot: ESetccCondition);
  begin
    E.CMP_Reg_Reg(rax, rcx);
    if Signed then E.SETcc(IfSigned, rax)
    else           E.SETcc(IfNot, rax);
    Size := 1;
  end;

begin
  with IR^.Code.Data[i] do
  begin
    if (Args[2].BaseType in XprStringTypes) and (Code = icADD) then
    begin
      Lea(Param(1), i, Args[0]);
      Lea(Param(2), i, Args[1]);
      Lea(Param(0), i, Args[2]);
      if Args[2].BaseType = xtAnsiString then CallRuntime(rcAddStr)
      else                                    CallRuntime(rcAddWide);
      Exit;
    end;

    Typ := Args[0].BaseType;
    if Typ in XprFloatTypes then
    begin
      EmitFloatBinary(i, Typ);
      Exit;
    end;

    // a character is ordered by its code, 0 and up
    case Typ of
      xtAnsiChar:    Typ := xtUInt8;
      xtUnicodeChar: Typ := xtUInt16;
    else
      Typ := BaseIntType(Typ);
    end;
    if not (Typ in XprIntTypes) then
      Fail(i, 'an operator of a type that has none');
    Signed := Typ in XprSignedInts;
    Size   := XprTypeSize[Typ];
    Wide   := Size = 8;

    // the VM shifts an unsigned one to the right with its sign
    if Code = icSAR then
      case Typ of
        xtUInt16: Typ := xtInt16;
        xtUInt32: Typ := xtInt32;
      end;
    LoadInt(rax, i, Args[0], Typ);
    LoadInt(rcx, i, Args[1], Typ);
    case Code of
      icADD: E.ADD_Reg_Reg(rax, rcx);
      icSUB: E.SUB_Reg_Reg(rax, rcx);
      icMUL: E.IMUL_Reg_Reg(rax, rcx);
      icBND: E.AND_Reg_Reg(rax, rcx);
      icBOR: E.OR_Reg_Reg(rax, rcx);
      icXOR: E.XOR_Reg_Reg(rax, rcx);
      icSHL: if Wide then E.SHL_Reg_CL(rax) else E.SHL_Reg32_CL(rax);
      icSHR: if Wide then E.SHR_Reg_CL(rax) else E.SHR_Reg32_CL(rax);
      icSAR: if Wide then E.SAR_Reg_CL(rax) else E.SAR_Reg32_CL(rax);
      icPOW:
        begin
          // (rcx is the first argument on Windows)
          E.MOV_Reg_Reg(r10, rcx);
          E.MOV_Reg_Reg(Param(0), rax);
          E.MOV_Reg_Reg(Param(1), r10);
          CallRuntime(rcPowInt);
        end;
      icDIV, icMOD:
        begin
          E.TEST_Reg_Reg(rcx, rcx);
          Over := PByte(E.Jcc_Rel32(jne)) - @Buffer[0];
          RaiseError(i, reDivByZero);
          PatchHere(Over);
          if Signed then
          begin
            E.CQO();
            E.IDIV_Reg(rcx);
          end else
          begin
            SetReg(rdx, 0);
            E.DIV_Reg(rcx);
          end;
          if Code = icMOD then E.MOV_Reg_Reg(rax, rdx);
        end;
      icEQ:  Compare(sete,  sete);
      icNEQ: Compare(setne, setne);
      icLT:  Compare(setl,  setb);
      icLTE: Compare(setle, setbe);
      icGT:  Compare(setg,  seta);
      icGTE: Compare(setge, setae);
    end;
    StoreInt(rax, i, Args[2], Size);
  end;
end;

procedure TCodeGen.EmitInvoke(i: Int32);
var
  k, Over: Int32;
  Arg: TInstructionData;
begin
  Arg := IR^.Code.Data[i].Args[0];
  if (Current = 0) and (Arg.Pos = mpLocal) then Arg.Pos := mpGlobal;
  k := FunctionAt(Arg);
  if (k > 0) and not Funcs[k].Rewritten then
  begin
    E.WriteBytes([$E8, 0, 0, 0, 0]);
    AddFix(fxFunction, PInt32(E.CurrentPosition() - 4), k);
  end else
  begin
    LoadPtr(rax, i, IR^.Code.Data[i].Args[0]);
    E.TEST_Reg_Reg(rax, rax);
    Over := PByte(E.Jcc_Rel32(jne)) - @Buffer[0];
    RaiseError(i, reNilCall);
    PatchHere(Over);
    E.WriteBytes([$FF, $D0]); // call rax
  end;
  FailWhenSet(i, False);
end;

// Args: the slot in the method table, how many arguments, which one is Self
procedure TCodeGen.EmitVirtual(i: Int32);
var
  IsNil, NoClass, None, Over: Int32;
begin
  with IR^.Code.Data[i] do
  begin
    E.EncMem(0, True, [$8B], Ord(rax), Ord(r13), -8 * (Args[1].Arg - Args[2].Arg));
    E.EncMem(0, True, [$8B], Ord(rax), Ord(rax), 0);
    E.TEST_Reg_Reg(rax, rax);
    IsNil := PByte(E.Jcc_Rel32(je)) - @Buffer[0];
    E.EncMem(0, True, [$8B], Ord(rcx), Ord(rax), -24);   // the number of its class
    E.TEST_Reg_Reg(rcx, rcx);
    NoClass := PByte(E.Jcc_Rel32(js)) - @Buffer[0];
    E.EncMem(0, True, [$8B], Ord(rdx), Ord(r14), CTX_METHOD_TABLES);
    E.WriteBytes([$48, $8B, $14, $CA]);                  // mov rdx, [rdx + rcx * 8]
    E.EncMem(0, True, [$8B], Ord(rax), Ord(rdx), 8 * Args[0].Arg);
    E.TEST_Reg_Reg(rax, rax);
    None := PByte(E.Jcc_Rel32(jg)) - @Buffer[0];
    PatchHere(IsNil);
    PatchHere(NoClass);
    E.EncMem(0, True, [$8B], Ord(Param(1)), Ord(r13), -8 * (Args[1].Arg - Args[2].Arg));
    E.MOV_Reg_Reg(Param(0), r14);
    CallRuntime(rcVirtualError);
    FailAlways(i, True);
    Over := None;
    PatchHere(Over);
    E.WriteBytes([$FF, $D0]);
    FailWhenSet(i, False);
  end;
end;

// Args: the routine, how many arguments, has it a result (then its address
// was pushed first)
procedure TCodeGen.EmitNative(i: Int32);
var
  Name: string;
  Func: Pointer;
  Count, Back: Int64;
  First: Int32;
  HasResult: Boolean;
begin
  with IR^.Code.Data[i] do
  begin
    Func := Pointer(PtrUInt(Args[0].Arg));
    Name := NameOf(Func);
    if Name = '' then Fail(i, 'it calls a routine of the host');
    Count     := Args[1].Arg;
    HasResult := (Args[2].Arg and $FF) <> 0;
    Back      := -8 * Count;

    // one that only works on its arguments is called as it is
    First := 2;
    if XprIsJITCallable(Func) then First := 0;
    if First = 2 then
    begin
      // it may call back
      E.EncMem(0, True, [$89], Ord(r13), Ord(r14), CTX_ARG_TOP);
      E.MOV_Reg_Reg(Param(0), r14);
      LoadSlot(Param(1), SlotOf(slNative, 0, Name));
    end;
    if HasResult then
    begin
      E.EncMem(0, True, [$8D], Ord(Param(First)), Ord(r13), Back + 8);
      E.EncMem(0, True, [$8B], Ord(Param(First + 1)), Ord(r13), Back);
    end else
    begin
      E.EncMem(0, True, [$8D], Ord(Param(First)), Ord(r13), Back);
      SetReg(Param(First + 1), 0);
    end;
    if Count > 0 then E.EncMem(0, True, [$8D], Ord(r13), Ord(r13), Back);

    if First = 0 then
      AddFix(fxSlot, E.EncRip(0, False, [$FF], 2), SlotOf(slNative, 0, Name))
    else
    begin
      CallRuntime(rcCallNative);
      FailWhenSet(i, True);
    end;
  end;
end;

// Args: the array or string, the index, the exception to raise a copy of
procedure TCodeGen.EmitBoundsCheck(i: Int32);
var
  IsNil, Good: Int32;
  Typ: EExpressBaseType;
begin
  with IR^.Code.Data[i] do
  begin
    Typ := BaseIntType(Args[1].BaseType);
    if not (Typ in XprIntTypes) then Fail(i, 'an index that is no integer');
    LoadPtr(rax, i, Args[0]);
    LoadInt(rdx, i, Args[1], Typ);
    E.WriteBytes([$48, $C7, $C1, $FF, $FF, $FF, $FF]);  // mov rcx, -1
    E.TEST_Reg_Reg(rax, rax);
    IsNil := PByte(E.Jcc_Rel32(je)) - @Buffer[0];
    // the word before the first item: High of an array, Length of a string
    E.EncMem(0, True, [$8B], Ord(rcx), Ord(rax), -8);
    E.CMP_Reg_Reg(rdx, rcx);
    if Args[0].BaseType in XprStringTypes then
      Good := PByte(E.Jcc_Rel32(jb)) - @Buffer[0]
    else
      Good := PByte(E.Jcc_Rel32(jbe)) - @Buffer[0];
    if Args[0].BaseType in XprStringTypes then
      E.WriteBytes([$48, $FF, $C9]);                    // dec rcx
    PatchHere(IsNil);

    // (Context, Template, Index, High)
    E.MOV_Reg_Reg(r10, rdx);
    E.MOV_Reg_Reg(rax, rcx);
    LoadPtr(Param(1), i, Args[2]);
    E.MOV_Reg_Reg(Param(0), r14);
    E.MOV_Reg_Reg(Param(2), r10);
    E.MOV_Reg_Reg(Param(3), rax);
    CallRuntime(rcRangeError);
    FailAlways(i, True);
    PatchHere(Good);
  end;
end;

// [subject, low, count], then count + 1 jumps: the last is for all the rest
procedure TCodeGen.EmitTable(i: Int32);
var
  Table: PInt32;
  k, Start: Int32;
begin
  with IR^.Code.Data[i] do
  begin
    if Args[0].BaseType = xtInt32 then LoadInt(rax, i, Args[0], xtInt32)
    else                               LoadInt(rax, i, Args[0], xtInt64);
    SetReg(rcx, Args[1].Arg);
    E.SUB_Reg_Reg(rax, rcx);
    SetReg(rcx, Args[2].Arg);
    E.CMP_Reg_Reg(rax, rcx);
    JumpIf(jae, i + 1 + Args[2].Arg);
    if Args[2].Arg * 4 > ROOM div 2 then Fail(i, 'a case with too many values');

    Table := E.EncRip(0, True, [$8D], Ord(rcx));
    E.WriteBytes([$48, $63, $04, $81]);   // movsxd rax, dword [rcx + rax * 4]
    E.ADD_Reg_Reg(rax, rcx);
    E.WriteBytes([$FF, $E0]);             // jmp rax
    PatchHere(PByte(Table) - @Buffer[0]);
    Start := Here();
    for k := 0 to Args[2].Arg - 1 do
    begin
      E.WriteBytes([0, 0, 0, 0]);
      AddFix(fxTable, PInt32(E.CurrentPosition() - 4), i + 1 + k);
      LocalFix[High(LocalFix)].Base := Start;
    end;
  end;
end;

procedure TCodeGen.EmitInstr(i: Int32);
var
  Size: Int64;
  Skip: Int32;
begin
  with IR^.Code.Data[i] do
    case Code of
      // (ERROR is what is left of an instruction that was taken back)
      icNOOP, icPASS, icERROR, icNEWFRAME: ;

      icADD, icSUB, icMUL, icDIV, icMOD, icPOW,
      icEQ, icNEQ, icLT, icLTE, icGT, icGTE,
      icBND, icBOR, icSHL, icSHR, icSAR, icXOR:
        EmitBinary(i);

      icMOV, icMOVH: EmitMove(i);

      icADDR:
        begin
          Lea(rax, i, Args[1]);
          StoreInt(rax, i, Args[0], 8);
        end;
      icLOAD_GLOBAL:
        begin
          E.EncMem(0, True, [$8D], Ord(rax), Ord(r12), Args[1].Arg);
          StoreInt(rax, i, Args[0], 8);
        end;
      icCOPY_GLOBAL:
        begin
          E.EncMem(0, True, [$8B], Ord(rax), Ord(r12), Args[1].Arg);
          StoreInt(rax, i, Args[0], 8);
        end;
      icDREF:
        begin
          Size := XprTypeSize[Args[0].BaseType];
          if (Size <> 4) and (Size <> 8) then Size := Args[2].Arg;
          LoadPtr(rax, i, Args[1]);
          Lea(rcx, i, Args[0]);
          Copy(rcx, rax, Size);
        end;
      icFILL:
        begin
          Size := Args[1].Arg;
          if (Size = 8) or (Size = 4) or (Size = 2) or (Size = 1) then
          begin
            SetReg(rax, Int64(UInt64($0101010101010101) * UInt64(Args[2].Arg and $FF)));
            StoreInt(rax, i, Args[0], Size);
          end else
          begin
            Lea(Param(0), i, Args[0]);
            SetReg(Param(1), Size);
            SetReg(Param(2), Args[2].Arg and $FF);
            CallRuntime(rcFill);
          end;
        end;
      // [index, size of an item, start, where to put the address]
      icFMA:
        begin
          LoadInt(rax, i, Args[0], BaseIntType(Args[0].BaseType));
          if (Args[1].Arg >= Low(Int32)) and (Args[1].Arg <= High(Int32)) then
            E.IMUL_Reg_Reg_Imm32(rax, rax, Args[1].Arg)
          else
          begin
            SetReg(rcx, Args[1].Arg);
            E.IMUL_Reg_Reg(rax, rcx);
          end;
          LoadPtr(rcx, i, Args[2]);
          E.ADD_Reg_Reg(rax, rcx);
          StoreInt(rax, i, Args[3], 8);
        end;

      icJMP: JumpTo(Args[0].Arg);
      icRELJMP, icJBREAK, icJCONT, icJFUNC:
        if Args[0].Arg <> 0 then JumpTo(i + 1 + Args[0].Arg);
      icJZ, icJNZ:
        begin
          Emit(0, False, [$80], 7, OperandOf(i, Args[0])); // cmp byte [..], 0
          if (Args[0].Pos = mpConst) then
            Dec(Fixes[High(Fixes)].Index); // one byte follows the offset
          E.WriteBytes([0]);
          if Code = icJZ then JumpIf(je,  i + 1 + Args[1].Arg)
          else                JumpIf(jne, i + 1 + Args[1].Arg);
        end;
      icJNIL:
        begin
          LoadPtr(rax, i, Args[0]);
          E.TEST_Reg_Reg(rax, rax);
          JumpIf(je, i + 1 + Args[1].Arg);
        end;
      icJTABLE: EmitTable(i);

      icPUSH, icPUSHREF, icPUSH_FP:
        begin
          if Code = icPUSH then         Lea(rax, i, Args[0])
          else if Code = icPUSHREF then LoadPtr(rax, i, Args[0])
          else                          E.MOV_Reg_Reg(rax, rbx);
          E.EncMem(0, True, [$89], Ord(rax), Ord(r13), 0);
          E.WriteBytes([$49, $83, $C5, 8]);               // add r13, 8
        end;
      icPUSH_CLOSURE:
        begin
          E.MOV_Reg_Reg(Param(0), r13);
          Lea(Param(1), i, Args[0]);
          CallRuntime(rcPushClosure);
          E.MOV_Reg_Reg(r13, rax);
        end;
      icPOP, icPOPH, icRPOP:
        begin
          E.WriteBytes([$49, $83, $ED, 8]);               // sub r13, 8
          E.EncMem(0, True, [$8B], Ord(rax), Ord(r13), 0);
          if Code = icPOPH then
            StoreInt(rax, i, Args[0], 8)
          else if Code = icPOP then
          begin
            Lea(rcx, i, Args[1]);
            Copy(rcx, rax, Args[0].Arg);
          end else
          begin
            Lea(rcx, i, Args[0]);
            Copy(rax, rcx, Args[1].Arg);
          end;
        end;

      icINVOKE:         EmitInvoke(i);
      icINVOKE_VIRTUAL: EmitVirtual(i);
      icINVOKEX:        EmitNative(i);
      icRET:            EmitLeave(0);
      icRET_RAISE:      EmitLeave(-1);

      icIncTry:
        E.EncMem(0, True, [$89], Ord(r13), Ord(rsp),
                 SHADOW_SIZE + 8 * Nodes[NodeOf[i + 1 - Funcs[Current].First]].Depth);
      icDecTry: ;
      icRAISE:
        begin
          E.MOV_Reg_Reg(Param(0), r14);
          LoadPtr(Param(1), i, Args[0]);
          CallRuntime(rcRaise);
          FailAlways(i, True);
        end;
      icGET_EXCEPTION:
        begin
          E.MOV_Reg_Reg(Param(0), r14);
          Lea(Param(1), i, Args[0]);
          CallRuntime(rcGetException);
        end;
      icUNSET_EXCEPTION:
        begin
          E.MOV_Reg_Reg(Param(0), r14);
          CallRuntime(rcUnsetException);
        end;
      icSET_ERRHANDLER:
        if Args[1].Arg <= Ord(High(ENativeErrorKind)) then
        begin
          LoadPtr(rax, i, Args[0]);
          E.EncMem(0, True, [$89], Ord(rax), Ord(r14), CTX_TEMPLATES + 8 * Args[1].Arg);
        end;
      icBCHK: EmitBoundsCheck(i);

      icNEW:
        begin
          SetReg(Param(0), Args[1].i32);
          CallRuntime(rcNewObject);
          StoreInt(rax, i, Args[0], 8);
        end;
      icRELEASE:
        begin
          Lea(Param(0), i, Args[0]);
          CallRuntime(rcRelease);
        end;
      icCLASSREF:
        begin
          SetReg(rax, Int64(Args[1].i32) + 1);
          StoreInt(rax, i, Args[0], 8);
        end;
      icIS, icDYNCAST:
        begin
          LoadPtr(Param(2), i, Args[1]);
          Lea(Param(1), i, Args[0]);
          SetReg(Param(3), Args[2].i32);
          E.MOV_Reg_Reg(Param(0), r14);
          if Code = icIS then CallRuntime(rcIsClass) else CallRuntime(rcDynCast);
          FailWhenSet(i, True);
        end;

      icINCLOCK, icDECLOCK:
        begin
          LoadPtr(rax, i, Args[0]);
          E.TEST_Reg_Reg(rax, rax);
          Skip := PByte(E.Jcc_Rel32(je)) - @Buffer[0];
          if Code = icINCLOCK then E.MOV_Reg_Reg(Param(0), rax)
          else                     Lea(Param(0), i, Args[0]);
          SetReg(Param(1), Ord(Args[0].BaseType));
          if Code = icINCLOCK then CallRuntime(rcIncRef) else CallRuntime(rcDecRef);
          PatchHere(Skip);
        end;
      icREFCNT:
        begin
          LoadPtr(Param(0), i, Args[0]);
          LoadPtr(Param(1), i, Args[1]);
          SetReg(Param(2), Ord(Args[0].BaseType));
          CallRuntime(rcArrayRefcount);
        end;
      icUNIQUE_LIT:
        begin
          if Args[1].Arg = 0 then Lea(Param(0), i, Args[0])
          else                    LoadPtr(Param(0), i, Args[0]);
          CallRuntime(rcUniqueLit);
        end;

      icPRINT:
        begin
          if Args[1].Arg <> 0 then LoadPtr(Param(0), i, Args[0])
          else                     SetReg(Param(0), 0);
          CallRuntime(rcPrint);
        end;

      icFFICALL, icFFICALL_DYN: Fail(i, 'calls of a library are not supported yet');
      icCREATE_CALLBACK:        Fail(i, 'callbacks are not supported yet');
      icSPAWN:                  Fail(i, 'threads are not supported yet');
    else
      Fail(i, 'instruction ' + IntToStr(Ord(Code)) + ' is not supported yet');
    end;
end;

// ---------------------------------------------------------------------------
// The whole program
// ---------------------------------------------------------------------------

// The constants go behind the code, and the slots behind those
procedure TCodeGen.Finish();
var
  i, ConstBase, SlotBase, Target, n: Int32;
begin
  NeedRoom();
  while Here() and 15 <> 0 do E.WriteBytes([$CC]);
  ConstBase := Here();
  SlotBase  := (ConstBase + Length(ConstUsed) * 8 + 15) and not 15;
  SetLength(Buffer, SlotBase);
  if ConstUsed <> nil then
    Move(ConstUsed[0], Buffer[ConstBase], Length(ConstUsed) * 8);

  for i := 0 to High(Fixes) do
    with Fixes[i] do
    begin
      case Kind of
        fxFunction: Target := Funcs[Index].Code;
        fxSlot:     Target := SlotBase + Index * 8;
      else
        Target := ConstBase + Index;
      end;
      PInt32(@Buffer[At])^ := Target - Base;
    end;
  Image^.Code  := Buffer;
  Image^.Entry := Funcs[0].Code;

  n := 0;
  SetLength(Image^.Functions, Length(Queue));
  for i := 0 to High(Queue) do
    if Queue[i] > 0 then
    begin
      Image^.Functions[n].Address := Funcs[Queue[i]].Data;
      Image^.Functions[n].Code    := Funcs[Queue[i]].Code;
      Inc(n);
    end;
  SetLength(Image^.Functions, n);
end;

// Called by the runtime: (Context, Globals, Args, Code), see TEnterCode
procedure TCodeGen.EmitEnter();
begin
  NeedRoom();
  Image^.Enter := Here();
  E.WriteBytes([$41, $54, $41, $55, $41, $56]);  // push r12, r13, r14
  E.MOV_Reg_Reg(r14, Param(0));
  E.MOV_Reg_Reg(r12, Param(1));
  E.MOV_Reg_Reg(r13, Param(2));
  E.Enc(0, False, [$FF], 3, 2, Ord(Param(3)), 0); // call Code
  E.WriteBytes([$41, $5E, $41, $5D, $41, $5C]);
  E.RET();
end;

procedure TCodeGen.PutClasses();
var i, k: Int32;
begin
  SetLength(Image^.Classes, IR^.ClassVMTs.Size);
  for i := 0 to High(Image^.Classes) do
  begin
    Image^.Classes[i] := IR^.ClassVMTs.Data[i];
    with Image^.Classes[i] do
    begin
      for k := 0 to VMT_SLOTS - 1 do
      begin
        Methods[k] := -1;
        if UsedClass[i] and (Self.Methods[i][k] >= 0) then
          Methods[k] := Funcs[Self.Methods[i][k]].Code;
      end;
      FreeAddr := -1;
      if UsedClass[i] and (FreeFunc[i] >= 0) then
        FreeAddr := Funcs[FreeFunc[i]].Code;
    end;
  end;
end;

procedure GenerateImage(var IR: TIntermediateCode; ABI: ENativeABI; NameOf: TNativeNamer; out Image: TProgramImage);
var
  Gen: TCodeGen;
  i: Int32;
begin
  Image := Default(TProgramImage);
  Image.ABI         := ABI;
  Image.GlobalsSize := IR.StackPosArr[0];

  Gen := Default(TCodeGen);
  Gen.IR     := @IR;
  Gen.Image  := @Image;
  Gen.ABI    := ABI;
  Gen.NameOf := NameOf;
  Gen.FuncOf := TStringToIntDict.Create(@HashStr);
  Gen.Slots  := TStringToIntDict.Create(@HashStr);
  Gen.Names  := TStringToIntDict.Create(@HashStr);
  try
    ResolveFrameInit(IR);
    SetLength(Gen.ConstAt, IR.Constants.Size);
    for i := 0 to High(Gen.ConstAt) do Gen.ConstAt[i] := -1;
    Gen.FindFunctions();
    Gen.FindMethods();

    // each function adds those it uses
    Gen.EmitEnter();
    Gen.UseFunction(0);
    i := 0;
    while i < Length(Gen.Queue) do
    begin
      Gen.Compile(Gen.Queue[i]);
      Inc(i);
    end;
    Gen.Finish();
    Gen.PutClasses();
  finally
    Gen.FuncOf.Free();
    Gen.Slots.Free();
    Gen.Names.Free();
  end;
end;

end.
