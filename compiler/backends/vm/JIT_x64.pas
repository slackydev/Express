unit JIT_x64;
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
  What the VM's JIT adds to the x64 encoder (xpr.x64): operands of bytecode, and
  the allocators that keep the variables of a block in registers.
}

{$I header.inc}
{$hints off}

interface

uses
  SysUtils,
  xpr.Types,
  xpr.Bytecode,
  xpr.x64;

const
  GPR_POOL_HIGH = 6;  // last index of GPR_POOL. The allocator's masks are a byte
  GPR_MAX_VIPS  = 4;  // how many of them can hold one variable for the whole block

type
  TXMMRegState = record
    IsDirty: Boolean;
    VarArg:  TOperand;
  end;

  TVarFrequency = record
    Count:   Integer;
    VarInfo: TOperand;
  end;
  TVarFrequencyArray = array of TVarFrequency;

  TVIPMapEntry = record
    VarInfo: TOperand;
    Reg:     EXMMReg;
  end;
  TVIPMap = array of TVIPMapEntry;

  TXMMRegisterAllocator = record
  private
    Regs:         array[EXMMReg] of TXMMRegState;
    VIPMap:       TVIPMap;
    Emitter:      PJitEmitter;
    SpillCounter: Integer;

    procedure Unset(Reg: EXMMReg);
    function  Isset(Reg: EXMMReg): Boolean;
    function  isEqual(Reg: EXMMReg; Operand: TOperand): Boolean;
    procedure Spill(Reg: EXMMReg);
    function  FindVIP(Operand: TOperand; out Reg: EXMMReg): Boolean;
    function  FindFree(out Reg: EXMMReg): Boolean;
    function  Evict(Exclude: TXMMRegSet = []): EXMMReg;
  public
    procedure Init(AEmitter: PJitEmitter);
    procedure AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
    procedure SpillAliased(const Aliased: TFrameRanges);
    procedure ForgetAliased(const Aliased: TFrameRanges);
    function  DirtyLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
    function  CachedLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
    function  IsVIPReg(Reg: EXMMReg): Boolean;
    procedure Drop(Reg: EXMMReg);
    function  FindReg(Offset: PtrInt; out Reg: EXMMReg): Boolean;
    function  Take(Offset: PtrInt; out Reg: EXMMReg): Boolean;
    function  GetFreeScratch(MarkAsUsed: Boolean = False; Exclude: TXMMRegSet = []): EXMMReg;
    function  GetReg(const arg: TOperand; Exclude: TXMMRegSet = []): EXMMReg;
    function  Allocate(): EXMMReg;
    procedure SetResult(Reg: EXMMReg; const dest_arg: TOperand);
    procedure SpillAllDirty;
    procedure ClearAllConst;
    procedure InvalidateAll;
    procedure InvalidateAllIncludingVIP;
  end;

  TGPRSlot = record
    IsSet  : Boolean;
    IsDirty: Boolean;
    Offset : Int64;
    Pos    : EMemPos;
    BType  : EExpressBaseType;
  end;

  TGPRRegAllocator = record
  private
    Slots     : array[0..GPR_POOL_HIGH] of TGPRSlot;
    VIPCount  : Integer;
    VIPOffsets: array[0..GPR_MAX_VIPS-1] of Int64;
    VIPPos    : array[0..GPR_MAX_VIPS-1] of EMemPos;
    VIPBTypes : array[0..GPR_MAX_VIPS-1] of EExpressBaseType;
    Emitter   : PJitEmitter;

    function  IdxOf(Reg: EReg): Integer; inline;
    function  FindCached(Offset: Int64; APos: EMemPos): Integer;
    function  VIPSlotOf(Offset: Int64; APos: EMemPos): Integer;
    procedure SpillSlot(Idx: Integer);
    procedure ClearSlotAt(Idx: Integer);
    function  AllocSlot(ExclMask: Byte): Integer;
  public
    procedure Init(AEmitter: PJitEmitter);
    procedure AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
    procedure SpillAliased(const Aliased: TFrameRanges);
    procedure ForgetAliased(const Aliased: TFrameRanges);
    function  DirtyLocal(Idx: Int32; out Reg: EReg; out Local: TOperand): Boolean;
    function  CachedLocal(Idx: Int32; out Reg: EReg; out Local: TOperand): Boolean;
    function  GetReg(const arg: TOperand; ExclMask: Byte = 0): EReg;
    function  GetResultReg(const dest: TOperand; ExclMask: Byte = 0): EReg;
    function  GetScratch(ExclMask: Byte = 0): EReg;
    procedure SetResult(Reg: EReg; const dest: TOperand; Extended: Boolean = False);
    procedure SpillAll;
    procedure InvalidateAll;
    procedure InvalidateAllIncludingVIP;
    procedure RestoreVIPs;
    function  Take(Offset: Int64; out Reg: EReg): Boolean;
    procedure ForgetLocalRange(Offset, Size: Int64);
    procedure ClearSlot(Reg: EReg);
    procedure ForceEvict(Reg: EReg);
    function  HeldLocal(Idx: Int32; out Offset: Int64): Boolean;
    procedure Drop(Idx: Int32);
    function  MaskOf(Reg: EReg): Byte; inline;
    function  IsVIPReg(Reg: EReg): Boolean;
    function  IsSlotDirty(Reg: EReg): Boolean;
  end;

// The operands of an instruction, from and to the frame (rbx)
procedure Load_Int_Operand(var E: TJitEmitter; const arg: TOperand; Reg: EReg);
procedure Store_Int_Result(var E: TJitEmitter; const arg: TOperand; Reg: EReg);
procedure Load_Float_Operand(var E: TJitEmitter; const arg: TOperand; Reg: EXMMReg; TmpReg: EReg = rbp);
procedure Store_Float_Result(var E: TJitEmitter; const arg: TOperand; Reg: EXMMReg);
procedure Store_Int_Result_To_Addr(var E: TJitEmitter; const arg: TOperand; ValueReg, AddrReg: EReg; Offset: Int32 = 0);
procedure Store_Float_Result_To_Addr(var E: TJitEmitter; const arg: TOperand; ValueReg: EXMMReg; AddrReg: EReg; Offset: Int32 = 0);

implementation

uses
  Math;

const
  GPR_POOL: array[0..GPR_POOL_HIGH] of EReg = (rax, rcx, rdx, rsi, rdi, r14, r15);
  GPR_VIP_IDX_START = 3;

// ===========================================================================
// Operands
// ===========================================================================

procedure Load_Int_Operand(var E: TJitEmitter; const arg: TOperand; Reg: EReg);
var ConstVal: Int64;
begin
  if arg.Pos = mpConst then begin
    // a constant is stored at its own width: read it so, as a local is
    case BaseJITType(arg.BaseType) of
      xtInt8:   ConstVal := PInt8  (E.ConstBase + arg.Data.Addr)^;
      xtInt16:  ConstVal := PInt16 (E.ConstBase + arg.Data.Addr)^;
      xtInt32:  ConstVal := PInt32 (E.ConstBase + arg.Data.Addr)^;
      xtUInt8:  ConstVal := PUInt8 (E.ConstBase + arg.Data.Addr)^;
      xtUInt16: ConstVal := PUInt16(E.ConstBase + arg.Data.Addr)^;
      xtUInt32: ConstVal := PUInt32(E.ConstBase + arg.Data.Addr)^;
      else      ConstVal := PInt64 (E.ConstBase + arg.Data.Addr)^;
    end;
    E.MOV_Reg_Imm64(Reg, ConstVal);
  end else if arg.Pos = mpLocal then begin
    case BaseJITType(arg.BaseType) of
      xtInt8:   E.MOVSX_Reg_Mem_i8  (Reg, rbx, arg.Data.Addr);
      xtInt16:  E.MOVSX_Reg_Mem_i16 (Reg, rbx, arg.Data.Addr);
      xtInt32:  E.MOVSXD_Reg_Mem_i32(Reg, rbx, arg.Data.Addr);
      xtInt64:  E.MOV_Reg_Mem_i64   (Reg, rbx, arg.Data.Addr);
      xtUInt8:  E.MOVZX_Reg_Mem_i8  (Reg, rbx, arg.Data.Addr);
      xtUInt16: E.MOVZX_Reg_Mem_i16 (Reg, rbx, arg.Data.Addr);
      xtUInt32: E.MOV_Reg_Mem_i32   (Reg, rbx, arg.Data.Addr);
      xtUInt64: E.MOV_Reg_Mem_i64   (Reg, rbx, arg.Data.Addr);
      else      E.MOV_Reg_Mem_i64   (Reg, rbx, arg.Data.Addr);
    end
  end else
    E.MOV_Reg_Imm64(Reg, arg.Data.arg);
end;

procedure Store_Int_Result(var E: TJitEmitter; const arg: TOperand; Reg: EReg);
begin
  case BaseJITType(arg.BaseType) of
    xtInt8,  xtUInt8:  E.MOV_Mem_Reg_i8 (rbx, arg.Data.Addr, Reg);
    xtInt16, xtUInt16: E.MOV_Mem_Reg_i16(rbx, arg.Data.Addr, Reg);
    xtInt32, xtUInt32: E.MOV_Mem_Reg_i32(rbx, arg.Data.Addr, Reg);
    else               E.MOV_Mem_Reg_i64(rbx, arg.Data.Addr, Reg);
  end;
end;

procedure Load_Float_Operand(var E: TJitEmitter; const arg: TOperand; Reg: EXMMReg; TmpReg: EReg = rbp);
var ConstVal: Int64; ConstVal32: Int32;
begin
  if arg.Pos = mpLocal then begin
    case BaseJITType(arg.BaseType) of
      xtSingle: E.MOVSS_XMM_Mem(Reg, rbx, arg.Data.Addr);
      xtDouble: E.MOVSD_XMM_Mem(Reg, rbx, arg.Data.Addr);
    end;
  end else if arg.Pos = mpConst then begin
    if BaseJITType(arg.BaseType) = xtSingle then begin
      ConstVal32 := PInt32(E.ConstBase + arg.Data.Addr)^;
      E.MOV_Reg_Imm32(TmpReg, ConstVal32);
      E.Enc($66, False, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end else begin
      ConstVal := PInt64(E.ConstBase + arg.Data.Addr)^;
      E.MOV_Reg_Imm64(TmpReg, ConstVal);
      E.Enc($66, True, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end;
  end else if arg.Pos = mpImm then begin
    if BaseJITType(arg.BaseType) = xtSingle then begin
      E.MOV_Reg_Imm32(TmpReg, arg.Data.i32);
      E.Enc($66, False, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end else begin
      E.MOV_Reg_Imm64(TmpReg, arg.Data.arg);
      E.Enc($66, True, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end;
  end;
end;

procedure Store_Float_Result(var E: TJitEmitter; const arg: TOperand; Reg: EXMMReg);
begin
  case BaseJITType(arg.BaseType) of
    xtSingle: E.MOVSS_Mem_XMM(rbx, arg.Data.Addr, Reg);
    xtDouble: E.MOVSD_Mem_XMM(rbx, arg.Data.Addr, Reg);
  end;
end;

procedure Store_Int_Result_To_Addr(var E: TJitEmitter; const arg: TOperand; ValueReg, AddrReg: EReg; Offset: Int32);
begin
  if Offset <> 0 then
    case BaseJITType(arg.BaseType) of
      xtInt8,  xtUInt8:  E.MOV_Mem_Reg_i8 (AddrReg, Offset, ValueReg);
      xtInt16, xtUInt16: E.MOV_Mem_Reg_i16(AddrReg, Offset, ValueReg);
      xtInt32, xtUInt32: E.MOV_Mem_Reg_i32(AddrReg, Offset, ValueReg);
      else               E.MOV_Mem_Reg_i64(AddrReg, Offset, ValueReg);
    end
  else
  case BaseJITType(arg.BaseType) of
    xtInt8,  xtUInt8:  E.MOV_RegAddr_Reg_i8 (AddrReg, ValueReg);
    xtInt16, xtUInt16: E.MOV_RegAddr_Reg_i16(AddrReg, ValueReg);
    xtInt32, xtUInt32: E.MOV_RegAddr_Reg_i32(AddrReg, ValueReg);
    else               E.MOV_RegAddr_Reg_i64(AddrReg, ValueReg);
  end;
end;

procedure Store_Float_Result_To_Addr(var E: TJitEmitter; const arg: TOperand; ValueReg: EXMMReg; AddrReg: EReg; Offset: Int32);
begin
  case BaseJITType(arg.BaseType) of
    xtSingle: E.MOVSS_Mem_XMM(AddrReg, Offset, ValueReg);
    xtDouble: E.MOVSD_Mem_XMM(AddrReg, Offset, ValueReg);
    else raise Exception.Create('Store_Float_Result_To_Addr: unexpected type');
  end;
end;


// ===========================================================================
// TXMMRegisterAllocator
// ===========================================================================

const RESERVED_SCRATCH_REGS = 3;

procedure TXMMRegisterAllocator.Unset(Reg: EXMMReg);
begin
  Regs[Reg].VarArg.Data.Addr := -1;
  Regs[Reg].VarArg.BaseType  := xtUnknown;
  Regs[Reg].VarArg.Pos       := mpUnknown;
end;

function TXMMRegisterAllocator.Isset(Reg: EXMMReg): Boolean;
begin
  with Regs[Reg].VarArg do
    Result := not((BaseType = xtUnknown) and (Pos = mpUnknown) and (Data.Addr = -1));
end;

function TXMMRegisterAllocator.isEqual(Reg: EXMMReg; Operand: TOperand): Boolean;
begin
  with Regs[Reg].VarArg do
    Result := (BaseType = Operand.BaseType) and (Pos = Operand.Pos)
          and (Data.Addr = Operand.Data.Addr);
end;

procedure TXMMRegisterAllocator.Init(AEmitter: PJitEmitter);
var i: EXMMReg;
begin
  Self.Emitter := AEmitter; SetLength(Self.VIPMap, 0); Self.SpillCounter := 0;
  for i := Low(EXMMReg) to High(EXMMReg) do begin Unset(i); Regs[i].IsDirty := False; end;
end;

procedure TXMMRegisterAllocator.Spill(Reg: EXMMReg);
begin
  if Regs[Reg].IsDirty and Isset(Reg) and (Regs[Reg].VarArg.Pos = mpLocal) and (Regs[Reg].VarArg.Data.Addr >= 0) then begin
    Store_Float_Result(Emitter^, Regs[Reg].VarArg, Reg);
    Regs[Reg].IsDirty := False;
  end;
end;

function TXMMRegisterAllocator.FindVIP(Operand: TOperand; out Reg: EXMMReg): Boolean;
var i: Integer;
begin
  for i := 0 to High(VIPMap) do
    if (VIPMap[i].VarInfo.Data.Addr = Operand.Data.Addr) and
       (VIPMap[i].VarInfo.BaseType  = Operand.BaseType)  and
       (VIPMap[i].VarInfo.Pos       = Operand.Pos) then
    begin Reg := VIPMap[i].Reg; Result := True; Exit; end;
  Result := False;
end;

function TXMMRegisterAllocator.FindFree(out Reg: EXMMReg): Boolean;
var i: EXMMReg;
begin
  Reg := Low(EXMMReg);
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do
    if not Isset(i) then begin Reg := i; Exit(True); end;
  Result := False;
end;
(*
function TXMMRegisterAllocator.Evict(Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do
    if not (i in Exclude) then begin Spill(i); Unset(i); Exit(i); end;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if not (i in Exclude) then begin Spill(i); Unset(i); Exit(i); end;
  Result := xmm7;
end;
*)

function TXMMRegisterAllocator.Evict(Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  // Only ever evict from the scratch pool (above the VIPs)
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do
    if not (i in Exclude) then
    begin
      Spill(i);
      Unset(i);
      Exit(i);
    end;

  // If we get here, it means EVERY scratch register is actively locked in the Exclude mask!
  // This means the math expression is too complex for the available scratch pool.
  WriteLn('XMM REGISTER ALLOCATOR IS OVERBOOKED - NEED MORE SCRATCH');
  raise Exception.Create('XMM REGISTER ALLOCATOR IS OVERBOOKED');
end;


// Writes back what a pointer may be about to read
procedure TXMMRegisterAllocator.SpillAliased(const Aliased: TFrameRanges);
var i: EXMMReg;
begin
  if Length(Aliased) = 0 then Exit;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if Regs[i].IsDirty and InFrameRanges(Aliased, Regs[i].VarArg.Data.Addr) then Spill(i);
end;

// ... and forgets what one may have written. None of them is a VIP.
procedure TXMMRegisterAllocator.ForgetAliased(const Aliased: TFrameRanges);
var i: EXMMReg;
begin
  if Length(Aliased) = 0 then Exit;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if (Regs[i].VarArg.Pos = mpLocal) and InFrameRanges(Aliased, Regs[i].VarArg.Data.Addr) then
    begin
      Unset(i);
      Regs[i].IsDirty := False;
    end;
end;

// The variable Reg holds, if memory does not have its value yet
function TXMMRegisterAllocator.DirtyLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
begin
  Local  := Regs[Reg].VarArg;
  Result := Regs[Reg].IsDirty and Isset(Reg) and (Local.Pos = mpLocal) and (Local.Data.Addr >= 0);
end;

// The variable Reg holds, whether memory has its value or not
function TXMMRegisterAllocator.CachedLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
begin
  Local  := Regs[Reg].VarArg;
  Result := Isset(Reg) and (Local.Pos = mpLocal) and (Local.Data.Addr >= 0);
end;

// Does Reg have one variable for the whole block?
function TXMMRegisterAllocator.IsVIPReg(Reg: EXMMReg): Boolean;
begin
  Result := Ord(Reg) < Ord(Low(EXMMReg)) + Length(VIPMap);
end;

// Nobody needs what Reg holds: it is not written back
procedure TXMMRegisterAllocator.Drop(Reg: EXMMReg);
begin
  Unset(Reg);
  Regs[Reg].IsDirty := False;
end;

procedure TXMMRegisterAllocator.AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
type TFreqEntry = record Addr: PtrInt; Pos: EMemPos; Freq: Integer; VarInfo: TOperand; end;
const
  MAX_F = 64;
  LOOP_WEIGHT: array[0..6] of Integer = (1, 10, 100, 1000, 10000, 100000, 1000000);
var
  FM: array[0..MAX_F-1] of TFreqEntry; FC,i,j,k,ri,MaxV: Int32;
  bc: TBytecodeInstruction; arg: TOperand; found: Boolean;
  FL: TVarFrequencyArray; tmp: TVarFrequency;
  CurrentWeight, Depth: Int32;
  WeightDrops: array of Int32;
begin
  FC := 0; FillChar(FM, SizeOf(FM), 0);
  CurrentWeight := 1;

  for i := 0 to Count-1 do
  begin
    Depth := (Settings+i)^.LoopDepth;
    if Depth > High(LOOP_WEIGHT) then Depth := High(LOOP_WEIGHT);
    if Depth < 0 then Depth := 0;

    CurrentWeight := LOOP_WEIGHT[Depth];
    if CurrentWeight < 1 then CurrentWeight := 1;

    bc := (CodeList+i)^;
    for j := 0 to bc.nArgs-1 do
    begin
      arg := bc.Args[j];
      if not (arg.Pos in [mpLocal{, mpConst}]) then Continue;
      if not(BaseJITType(arg.BaseType) in [xtSingle,xtDouble]) or (arg.Data.Addr < 0) then Continue;
      // An address that carries its pointee's type (ref vars, inlined ref
      // params, b[i].x) lives in a GPR, never in an XMM register.
      if ((bc.Code in [bcDREF, bcDREF32, bcDREF64]) and (j = 1)) or
         ((bc.Code in [bcSTORE..bcSTOREF64_f64]) and (j = 0)) or
         ((bc.Code = bcADDR) and (j = 0)) then Continue;
      if InFrameRanges(Aliased, arg.Data.Addr) then Continue;

      found := False;
      for k := 0 to FC-1 do 
        if (FM[k].Addr = arg.Data.Addr) and (FM[k].Pos = arg.Pos) then begin 
          Inc(FM[k].Freq, CurrentWeight * LOOP_WEIGHT[Depth]); 
          found:=True; 
          Break; 
        end;
        
      if not found and (FC < MAX_F) then begin
        FM[FC].Addr   := arg.Data.Addr; 
        FM[FC].Pos    := arg.Pos;
        FM[FC].Freq   := CurrentWeight * LOOP_WEIGHT[Depth]; 
        FM[FC].VarInfo:= arg; 
        Inc(FC);
      end;
    end;
  end;
  
  SetLength(FL, FC);
  for k := 0 to FC-1 do begin
    FL[k].Count := FM[k].Freq;
    FL[k].VarInfo := FM[k].VarInfo;
  end;
  for i := 0 to High(FL)-1 do
    for j := i+1 to High(FL) do
      if FL[j].Count > FL[i].Count then
      begin
        tmp:=FL[i];
        FL[i]:=FL[j];
        FL[j]:=tmp;
      end;
      
  for ri := Ord(Low(EXMMReg)) to Ord(High(EXMMReg)) do
  begin
    Unset(EXMMReg(ri));
    Regs[EXMMReg(ri)].IsDirty:=False;
  end;
  MaxV := Ord(High(EXMMReg))-Ord(Low(EXMMReg))+1-RESERVED_SCRATCH_REGS;
  if MaxV < 0 then MaxV := 0;
  
  SetLength(VIPMap, Min(Length(FL), MaxV));
  for i := 0 to High(VIPMap) do begin
    VIPMap[i].VarInfo := FL[i].VarInfo;
    VIPMap[i].Reg     := EXMMReg(i);
    Regs[EXMMReg(i)].VarArg  := FL[i].VarInfo;
    Regs[EXMMReg(i)].IsDirty := False;
    Load_Float_Operand(Emitter^, FL[i].VarInfo, EXMMReg(i));
  end;
end;

function TXMMRegisterAllocator.FindReg(Offset: PtrInt; out Reg: EXMMReg): Boolean;
var i: EXMMReg;
begin
  for i := Low(EXMMReg) to High(EXMMReg) do
    if Regs[i].VarArg.Data.Addr = Offset then begin Result:=True; Reg:=i; Exit; end;
  Result := False;
end;

// The register holding this local, which is forgotten: not written back
function TXMMRegisterAllocator.Take(Offset: PtrInt; out Reg: EXMMReg): Boolean;
begin
  Result := FindReg(Offset, Reg);
  if Result then
  begin
    Unset(Reg);
    Regs[Reg].IsDirty := False;
  end;
end;

function TXMMRegisterAllocator.GetFreeScratch(MarkAsUsed: Boolean; Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do begin
    if (i in Exclude) or Isset(i) then Continue;
    Result := i;
    if MarkAsUsed then begin Regs[Result].VarArg.Data.Addr:=-2; Regs[Result].VarArg.Pos:=mpLocal; end;
    Exit;
  end;
  Result := Self.Evict(Exclude);
  if MarkAsUsed then begin Regs[Result].VarArg.Data.Addr:=-2; Regs[Result].VarArg.Pos:=mpLocal; end;
end;

function TXMMRegisterAllocator.GetReg(const arg: TOperand; Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  if arg.Pos in [mpImm, mpConst] then begin
    Result := GetFreeScratch(False, Exclude);
    Load_Float_Operand(Emitter^, arg, Result);
    Unset(Result); Regs[Result].VarArg.Data.Addr:=-2; Regs[Result].IsDirty:=False; Exit;
  end;
  if FindVIP(arg, Result) then Exit;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if IsEqual(i, arg) then begin Result:=i; Exit; end;
  Result := GetFreeScratch(False, Exclude);
  Load_Float_Operand(Emitter^, arg, Result);
  Regs[Result].VarArg := arg; Regs[Result].IsDirty := False;
end;

function TXMMRegisterAllocator.Allocate(): EXMMReg;
begin
  if not Self.FindFree(Result) then Result := Self.Evict();
end;

procedure TXMMRegisterAllocator.SetResult(Reg: EXMMReg; const dest_arg: TOperand);
var vip_reg, final_reg, other: EXMMReg; is_reg_vip: Boolean; i: Integer;
begin
  is_reg_vip := False;
  for i := 0 to High(VIPMap) do if VIPMap[i].Reg = Reg then begin is_reg_vip:=True; Break; end;
  if FindVIP(dest_arg, vip_reg) then begin
    final_reg := vip_reg;
    if vip_reg <> Reg then begin
      if BaseJITType(dest_arg.BaseType) = xtSingle then Emitter^.MOVSS_XMM_XMM(vip_reg, Reg)
      else Emitter^.MOVSD_XMM_XMM(vip_reg, Reg);
    end;
  end else begin
    if is_reg_vip then begin
      final_reg := GetFreeScratch(False, [Reg]);
      if BaseJITType(dest_arg.BaseType) = xtSingle then Emitter^.MOVSS_XMM_XMM(final_reg, Reg)
      else Emitter^.MOVSD_XMM_XMM(final_reg, Reg);
    end else begin
      if Isset(Reg) and not IsEqual(Reg, dest_arg) then Spill(Reg);
      final_reg := Reg;
    end;
    Regs[final_reg].VarArg := dest_arg;
  end;
  Regs[final_reg].IsDirty := True;

  // another scratch register may still hold the variable's old value
  for i := Length(VIPMap) to Ord(High(EXMMReg)) do
  begin
    other := EXMMReg(i);
    if (other <> final_reg) and (Regs[other].VarArg.Pos = dest_arg.Pos) and
       (Regs[other].VarArg.Data.Addr = dest_arg.Data.Addr) then
    begin
      Unset(other);
      Regs[other].IsDirty := False;
    end;
  end;
end;

procedure TXMMRegisterAllocator.SpillAllDirty;
var i: EXMMReg;
begin for i := Low(EXMMReg) to High(EXMMReg) do Spill(i); end;

procedure TXMMRegisterAllocator.ClearAllConst;
var i: EXMMReg;
begin
  for i := Low(EXMMReg) to High(EXMMReg) do
    if Regs[i].VarArg.Data.Addr = -2 then Unset(i);
end;

procedure TXMMRegisterAllocator.InvalidateAll;
var i: EXMMReg; dummy: EXMMReg;
begin
  SpillAllDirty;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if not FindVIP(Regs[i].VarArg, dummy) then Unset(i);
end;

procedure TXMMRegisterAllocator.InvalidateAllIncludingVIP;
var
  i: EXMMReg;
  v: Integer;
  dummy: EXMMReg;
begin
  for i := Low(EXMMReg) to High(EXMMReg) do
    if not FindVIP(Regs[i].VarArg, dummy) then
    begin
      Spill(i);
      Unset(i);
    end;

  for v := 0 to High(VIPMap) do
  begin
    i := VIPMap[v].Reg;
    Regs[i].IsDirty := False;
    Load_Float_Operand(Emitter^, VIPMap[v].VarInfo, i);
  end;
end;

{$I JIT_x64_gpr.inc}

end.
