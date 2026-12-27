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
// ===========================================================================
// JIT_x64_gpr.inc
// TGPRRegAllocator implementation
//
// Pool layout:
//   idx 0 = rax  (Scratch 0 - Hardcoded required for DIV/MUL)
//   idx 1 = rcx  (Scratch 1 - Hardcoded required for Shifts)
//   idx 2 = rdx  (Scratch 2 - Hardcoded required for DIV/MUL)
//   idx 3 = rsi  (VIP 0)
//   idx 4 = rdi  (VIP 1)
//   idx 5 = r14  (VIP 2)
//   idx 6 = r15  (VIP 3)
// The VIPs are callee-saved, or the Preamble saves them. r8 to r11 are left to
// the code around calls, which uses them without asking.
// ===========================================================================

function TGPRRegAllocator.IdxOf(Reg: EReg): Integer;
begin
  case Reg of
    rax: Result := 0;
    rcx: Result := 1;
    rdx: Result := 2;
    rsi: Result := 3;
    rdi: Result := 4;
    r14: Result := 5;
    r15: Result := 6;
  else
    Result := -1;
  end;
end;

function TGPRRegAllocator.MaskOf(Reg: EReg): Byte;
var i: Integer;
begin
  i := IdxOf(Reg);
  if i >= 0 then Result := Byte(1 shl i) else Result := 0;
end;

function TGPRRegAllocator.IsVIPReg(Reg: EReg): Boolean;
var i: Integer;
begin
  i := IdxOf(Reg);
  Result := (i >= GPR_VIP_IDX_START) and (i < GPR_VIP_IDX_START + VIPCount);
end;

function TGPRRegAllocator.IsSlotDirty(Reg: EReg): Boolean;
var i: Integer;
begin
  i := IdxOf(Reg);
  Result := (i >= 0) and Slots[i].IsSet and Slots[i].IsDirty;
end;

function TGPRRegAllocator.FindCached(Offset: Int64; APos: EMemPos): Integer;
var i: Integer;
begin
  for i := 0 to GPR_POOL_HIGH do
    if Slots[i].IsSet and (Slots[i].Offset = Offset) and (Slots[i].Pos = APos) then Exit(i);
  Result := -1;
end;

function TGPRRegAllocator.VIPSlotOf(Offset: Int64; APos: EMemPos): Integer;
var i: Integer;
begin
  for i := 0 to VIPCount-1 do
    if (VIPOffsets[i] = Offset) and (VIPPos[i] = APos) then Exit(GPR_VIP_IDX_START + i);
  Result := -1;
end;

// A VIP register can be borrowed as scratch when nothing else is free.
// Its slot then holds something else and the variable must be reloaded.
function VIPHolds(const Slot: TGPRSlot; Offset: Int64; APos: EMemPos): Boolean; inline;
begin
  Result := Slot.IsSet and (Slot.Offset = Offset) and (Slot.Pos = APos);
end;

procedure TGPRRegAllocator.ClearSlotAt(Idx: Integer);
begin
  Slots[Idx].IsSet   := False;
  Slots[Idx].IsDirty := False;
  Slots[Idx].Offset  := -1;
  Slots[Idx].Pos     := mpUnknown;
  Slots[Idx].BType   := xtUnknown;
end;

procedure TGPRRegAllocator.ClearSlot(Reg: EReg);
var i: Integer;
begin
  i := IdxOf(Reg);
  if i >= 0 then ClearSlotAt(i);
end;

procedure TGPRRegAllocator.ForceEvict(Reg: EReg);
var i: Integer;
begin
  i := IdxOf(Reg);
  if i >= 0 then begin
    SpillSlot(i);
    ClearSlotAt(i);
  end;
end;

procedure TGPRRegAllocator.SpillSlot(Idx: Integer);
begin
  if not Slots[Idx].IsSet or (not Slots[Idx].IsDirty) or (Slots[Idx].Offset < 0) then
    Exit;
    
  if Slots[Idx].Pos = mpConst then begin
    Slots[Idx].IsDirty := False;
    Exit;
  end;
  
  case Slots[Idx].BType of
    xtInt8,  xtUInt8:  Emitter^.MOV_Mem_Reg_i8 (rbx, Slots[Idx].Offset, GPR_POOL[Idx]);
    xtInt16, xtUInt16: Emitter^.MOV_Mem_Reg_i16(rbx, Slots[Idx].Offset, GPR_POOL[Idx]);
    xtInt32, xtUInt32: Emitter^.MOV_Mem_Reg_i32(rbx, Slots[Idx].Offset, GPR_POOL[Idx]);
    else               Emitter^.MOV_Mem_Reg_i64(rbx, Slots[Idx].Offset, GPR_POOL[Idx]);
  end;
  Slots[Idx].IsDirty := False;
end;

function TGPRRegAllocator.AllocSlot(ExclMask: Byte): Integer;
var i: Integer;
begin
  for i := 0 to GPR_VIP_IDX_START-1 do
    if ((Byte(1 shl i) and ExclMask) = 0) and not Slots[i].IsSet then Exit(i);
  for i := GPR_VIP_IDX_START to GPR_POOL_HIGH do
    if ((Byte(1 shl i) and ExclMask) = 0) and not Slots[i].IsSet then Exit(i);
  for i := 0 to GPR_VIP_IDX_START-1 do
    if (Byte(1 shl i) and ExclMask) = 0 then
    begin SpillSlot(i); ClearSlotAt(i); Exit(i); end;
  for i := GPR_VIP_IDX_START to GPR_POOL_HIGH do
    if (Byte(1 shl i) and ExclMask) = 0 then
    begin SpillSlot(i); ClearSlotAt(i); Exit(i); end;
  SpillSlot(0); ClearSlotAt(0); Result := 0;
end;

// ---------------------------------------------------------------------------

procedure TGPRRegAllocator.Init(AEmitter: PJitEmitter);
var i: Integer;
begin
  Emitter  := AEmitter;
  VIPCount := 0;
  for i := 0 to GPR_POOL_HIGH do ClearSlotAt(i);
end;

// See TXMMRegisterAllocator for these three
procedure TGPRRegAllocator.SpillAliased(const Aliased: TFrameRanges);
var i: Integer;
begin
  if Length(Aliased) = 0 then Exit;
  for i := 0 to GPR_POOL_HIGH do
    if Slots[i].IsSet and Slots[i].IsDirty and (Slots[i].Pos = mpLocal) and
       InFrameRanges(Aliased, Slots[i].Offset) then SpillSlot(i);
end;

procedure TGPRRegAllocator.ForgetAliased(const Aliased: TFrameRanges);
var i: Integer;
begin
  if Length(Aliased) = 0 then Exit;
  for i := 0 to GPR_POOL_HIGH do
    if Slots[i].IsSet and (Slots[i].Pos = mpLocal) and InFrameRanges(Aliased, Slots[i].Offset) then
      ClearSlotAt(i);
end;

// The variable register Idx of the pool holds, whether memory has its value or not
function TGPRRegAllocator.CachedLocal(Idx: Int32; out Reg: EReg; out Local: TOperand): Boolean;
begin
  FillChar(Local, SizeOf(Local), 0);
  Reg             := GPR_POOL[Idx];
  Local.Pos       := Slots[Idx].Pos;
  Local.Data.Addr := Slots[Idx].Offset;
  Local.BaseType  := Slots[Idx].BType;
  Result := Slots[Idx].IsSet and (Local.Pos = mpLocal) and (Local.Data.Addr >= 0);
end;

function TGPRRegAllocator.DirtyLocal(Idx: Int32; out Reg: EReg; out Local: TOperand): Boolean;
begin
  Result := CachedLocal(Idx, Reg, Local) and Slots[Idx].IsDirty;
end;

procedure TGPRRegAllocator.AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
type
  TFreqEntry = record
    Offset: Int64;
    Pos: EMemPos;
    BType: EExpressBaseType;
    Cnt: UInt64;
    FirstUseIsWrite: Boolean;
    FirstAt: Int32;       // the instruction of the first use
    Mixed: Boolean;       // used at more than one width or sign
  end;
const
  MAX_VARS = 512; // a block can be a whole function: its inner loops come late in it
  LOOP_WEIGHT: array[0..6] of Integer = (1, 10, 100, 1000, 10000, 100000, 1000000);
var
  FM: array[0..MAX_VARS-1] of TFreqEntry;
  FC, i, j, k, ri: Int32;
  instr: TBytecodeInstruction;
  arg: TOperand;
  bt: EExpressBaseType;
  found: Boolean;
  tmp: TFreqEntry;
  preload: TOperand;
  Depth, CurrentWeight, TargetIndex: Int32;

  function IsWriteAccess(Code:EBytecode; argId: Int32): Boolean;
  begin
    Result := ((Code in [bcMOV..bcMOVF64_f64, bcDREF..bcDREF64]) and (argId = 0))
           or ((Code in [bcADD..bcSAR_u64]) and (argId = 2));
  end;

  function IsProbabeReadAccess(Code:EBytecode; argId: Int32): Boolean;
  begin
    Result := not IsWriteAccess(Code, ArgId);
  end;

  // Operands that hold an address but carry the pointee's type (ref vars,
  // inlined ref params). They must be tracked, preloaded and spilled as
  // 64-bit pointers, not as e.g. UInt32.
  function IsAddressArg(Code:EBytecode; argId: Int32): Boolean;
  begin
    Result := ((Code in [bcDREF, bcDREF32, bcDREF64]) and (argId = 1))
           or ((Code in [bcSTORE..bcSTOREF64_f64]) and (argId = 0))
           or ((Code = bcADDR) and (argId = 0));
  end;

begin
  FC := 0;
  FillChar(FM, SizeOf(FM), 0);


  for i := 0 to Count-1 do begin
    Depth := (Settings+i)^.LoopDepth;
    if Depth > High(LOOP_WEIGHT) then Depth := High(LOOP_WEIGHT);
    if Depth < 0 then Depth := 0;
    CurrentWeight := LOOP_WEIGHT[Depth];

    instr := (CodeList+i)^;
    for j := 0 to instr.nArgs-1 do begin
      arg := instr.Args[j];

      if (arg.Pos <> mpLocal) then Continue;
      if (arg.Data.Addr < 0)  then Continue;
      if InFrameRanges(Aliased, arg.Data.Addr) then Continue; // a pointer may point at it
      bt := BaseJITType(arg.BaseType);
      if IsAddressArg(instr.Code, j) then bt := xtInt64;

      if not (bt in [xtInt8, xtInt16, xtInt32, xtInt64,
                     xtUInt8, xtUInt16, xtUInt32, xtUInt64]) then Continue;

      found := False;
      for k := 0 to FC-1 do
        if (FM[k].Offset = arg.Data.Addr) and (FM[k].Pos = arg.Pos) then begin
          if IsProbabeReadAccess(instr.Code, j) then
            Inc(FM[k].Cnt, CurrentWeight);
          // read by the instruction that first writes it (P := P^): the
          // read comes first, so the value must be loaded
          if (FM[k].FirstAt = i) and not IsWriteAccess(instr.Code, j) then
            FM[k].FirstUseIsWrite := False;
          if IsAddressArg(instr.Code, j) then FM[k].BType := xtInt64
          else if FM[k].BType <> bt then FM[k].Mixed := True;
          found := True;
          Break;
        end;

      if not found and (FC < MAX_VARS) then begin
        FM[FC].Offset := arg.Data.Addr;
        FM[FC].Pos    := arg.Pos;
        FM[FC].BType  := bt;
        FM[FC].Cnt    := CurrentWeight;
        FM[FC].FirstUseIsWrite := IsWriteAccess(instr.Code, j);
        FM[FC].FirstAt := i;
        Inc(FC);
      end;
    end;
  end;

  for i := 0 to FC-2 do
    for j := i+1 to FC-1 do
      if FM[j].Cnt > FM[i].Cnt then
      begin tmp := FM[i]; FM[i] := FM[j]; FM[j] := tmp; end;

  VIPCount := 0;
  for i := 0 to FC-1 do begin
    if (VIPCount = GPR_MAX_VIPS) or (FM[i].Cnt < 2) then Break;
    // a slot read as a byte and as 8 bytes (a variant record's arms): a
    // register preloaded at one width would serve the other wrongly
    if FM[i].Mixed then Continue;

    ri := GPR_VIP_IDX_START + VIPCount;
    VIPOffsets[VIPCount] := FM[i].Offset;
    VIPPos[VIPCount]     := FM[i].Pos;
    VIPBTypes[VIPCount]  := FM[i].BType;
    Inc(VIPCount);

    Slots[ri].IsSet   := True;
    Slots[ri].IsDirty := False;
    Slots[ri].Offset  := FM[i].Offset;
    Slots[ri].Pos     := FM[i].Pos;
    Slots[ri].BType   := FM[i].BType;

    FillChar(preload, SizeOf(preload), 0);
    preload.Pos       := FM[i].Pos;
    preload.Data.Addr := FM[i].Offset;
    preload.BaseType  := FM[i].BType;
    if not FM[i].FirstUseIsWrite then
      Load_Int_Operand(Emitter^, preload, GPR_POOL[ri]);
  end;
end;

function TGPRRegAllocator.GetReg(const arg: TOperand; ExclMask: Byte): EReg;
var
  bt    : EExpressBaseType;
  idx   : Integer;
  vi    : Integer;
  tmp   : TOperand;
begin
  if arg.Pos in [mpImm, mpConst] then begin
    idx := AllocSlot(ExclMask);
    Load_Int_Operand(Emitter^, arg, GPR_POOL[idx]);
    Slots[idx].IsSet   := True;
    Slots[idx].IsDirty := False;
    Slots[idx].Offset  := -2;
    Slots[idx].Pos     := arg.Pos;
    Slots[idx].BType   := BaseJITType(arg.BaseType);
    Result := GPR_POOL[idx];
    Exit;
  end;

  if arg.Pos = mpLocal then begin
    bt := BaseJITType(arg.BaseType);

    vi := VIPSlotOf(arg.Data.Addr, arg.Pos);
    if vi >= 0 then begin
      if not VIPHolds(Slots[vi], arg.Data.Addr, arg.Pos) then begin
        SpillSlot(vi);
        FillChar(tmp, SizeOf(tmp), 0);
        tmp.Pos       := arg.Pos;
        tmp.Data.Addr := arg.Data.Addr;
        tmp.BaseType  := VIPBTypes[vi - GPR_VIP_IDX_START];
        bt            := tmp.BaseType;
        Load_Int_Operand(Emitter^, tmp, GPR_POOL[vi]);
        Slots[vi].IsSet   := True;
        Slots[vi].IsDirty := False;
        Slots[vi].Offset  := arg.Data.Addr;
        Slots[vi].Pos     := arg.Pos;
        Slots[vi].BType   := bt;
      end;
      Result := GPR_POOL[vi];
      Exit;
    end;

    idx := FindCached(arg.Data.Addr, arg.Pos);
    // read at another width or sign than it is held in (the arms of a
    // variant record: a byte, then all 8): write it back and load it anew
    if (idx >= 0) and (Slots[idx].BType <> bt) then
    begin
      SpillSlot(idx);
      ClearSlotAt(idx);
      idx := -1;
    end;
    if idx >= 0 then begin Result := GPR_POOL[idx]; Exit; end;

    idx := AllocSlot(ExclMask);
    FillChar(tmp, SizeOf(tmp), 0);
    tmp.Pos       := arg.Pos;
    tmp.Data.Addr := arg.Data.Addr;
    tmp.BaseType  := bt;
    Load_Int_Operand(Emitter^, tmp, GPR_POOL[idx]);
    Slots[idx].IsSet   := True;
    Slots[idx].IsDirty := False;
    Slots[idx].Offset  := arg.Data.Addr;
    Slots[idx].Pos     := arg.Pos;
    Slots[idx].BType   := bt;
    Result := GPR_POOL[idx];
  end else begin
    idx := AllocSlot(ExclMask);
    Load_Int_Operand(Emitter^, arg, GPR_POOL[idx]);
    Slots[idx].IsSet   := True;
    Slots[idx].IsDirty := False;
    Slots[idx].Offset  := -2;
    Slots[idx].Pos     := arg.Pos;
    Slots[idx].BType   := BaseJITType(arg.BaseType);
    Result := GPR_POOL[idx];
  end;
end;

function TGPRRegAllocator.GetResultReg(const dest: TOperand; ExclMask: Byte): EReg;
var vi: Integer;
begin
  if dest.Pos = mpLocal then begin
    vi := VIPSlotOf(dest.Data.Addr, mpLocal);
    if vi >= 0 then begin
      // borrowed: write back what it holds before it is overwritten
      if not VIPHolds(Slots[vi], dest.Data.Addr, mpLocal) then SpillSlot(vi);
      Result := GPR_POOL[vi];
      Exit;
    end;
  end;
  Result := GetScratch(ExclMask);
end;

function TGPRRegAllocator.GetScratch(ExclMask: Byte): EReg;
var i: Integer;
begin
  for i := 0 to GPR_VIP_IDX_START-1 do
    if ((Byte(1 shl i) and ExclMask) = 0) and not Slots[i].IsSet then Exit(GPR_POOL[i]);
  for i := GPR_VIP_IDX_START to GPR_POOL_HIGH do
    if ((Byte(1 shl i) and ExclMask) = 0) and not Slots[i].IsSet then Exit(GPR_POOL[i]);
  for i := 0 to GPR_VIP_IDX_START-1 do
    if (Byte(1 shl i) and ExclMask) = 0 then
    begin SpillSlot(i); ClearSlotAt(i); Exit(GPR_POOL[i]); end;
  for i := GPR_VIP_IDX_START to GPR_POOL_HIGH do
    if (Byte(1 shl i) and ExclMask) = 0 then
    begin SpillSlot(i); ClearSlotAt(i); Exit(GPR_POOL[i]); end;
  SpillSlot(0); ClearSlotAt(0); Result := rax;
end;

// Extended: Reg is known to hold the value at its declared width already
procedure TGPRRegAllocator.SetResult(Reg: EReg; const dest: TOperand; Extended: Boolean);
var
  ri, vi, fi, si, i: Integer;
  bt: EExpressBaseType;
begin
  if dest.Pos <> mpLocal then Exit;
  bt := BaseJITType(dest.BaseType);
  ri := IdxOf(Reg);
  vi := VIPSlotOf(dest.Data.Addr, mpLocal);

  if vi >= 0 then begin
    fi := vi;
    if ri <> vi then
      Emitter^.MOV_Reg_Reg(GPR_POOL[vi], Reg);
    if (ri >= 0) and (ri <> vi) and (Slots[ri].Offset = -2) then
      ClearSlotAt(ri);
  end else begin
    if (ri >= 0) and (ri < GPR_VIP_IDX_START) then
      fi := ri
    else begin
      si := AllocSlot(MaskOf(Reg));
      Emitter^.MOV_Reg_Reg(GPR_POOL[si], Reg);
      fi := si;
    end;
  end;

  // keep narrow integers at their declared width in the register
  if not Extended then Emitter^.Normalize_Int_Reg(GPR_POOL[fi], bt);

  for i := 0 to GPR_POOL_HIGH do
    if (i <> fi) and Slots[i].IsSet and (Slots[i].Offset = dest.Data.Addr) and (Slots[i].Pos = dest.Pos) then
      ClearSlotAt(i);

  Slots[fi].IsSet   := True;
  Slots[fi].IsDirty := True;
  Slots[fi].Offset  := dest.Data.Addr;
  Slots[fi].Pos     := dest.Pos;
  Slots[fi].BType   := bt;
end;

procedure TGPRRegAllocator.SpillAll;
var i: Integer;
begin
  for i := 0 to GPR_POOL_HIGH do SpillSlot(i);
end;

// Put every borrowed VIP register back. Block boundaries assume the VIPs
// are loaded, so this must run before any jump and at every jump target.
procedure TGPRRegAllocator.RestoreVIPs;
var
  i, k: Integer;
  preload: TOperand;
begin
  for k := 0 to VIPCount-1 do
  begin
    i := GPR_VIP_IDX_START + k;
    if VIPHolds(Slots[i], VIPOffsets[k], VIPPos[k]) then Continue;
    SpillSlot(i);
    FillChar(preload, SizeOf(preload), 0);
    preload.Pos       := VIPPos[k];
    preload.Data.Addr := VIPOffsets[k];
    preload.BaseType  := VIPBTypes[k];
    Load_Int_Operand(Emitter^, preload, GPR_POOL[i]);
    Slots[i].IsSet   := True;
    Slots[i].IsDirty := False;
    Slots[i].Offset  := VIPOffsets[k];
    Slots[i].Pos     := VIPPos[k];
    Slots[i].BType   := VIPBTypes[k];
  end;
end;

// The local that register Idx of the pool holds for now. Not one that has the
// register for the whole block.
function TGPRRegAllocator.HeldLocal(Idx: Int32; out Offset: Int64): Boolean;
begin
  Offset := Slots[Idx].Offset;
  Result := Slots[Idx].IsSet and (Slots[Idx].Pos = mpLocal) and (Offset >= 0) and
            (VIPSlotOf(Offset, mpLocal) <> Idx);
end;

// Nobody needs what register Idx of the pool holds: it is not written back
procedure TGPRRegAllocator.Drop(Idx: Int32);
begin
  ClearSlotAt(Idx);
end;

// The register holding this local, which is forgotten: not written back
function TGPRRegAllocator.Take(Offset: Int64; out Reg: EReg): Boolean;
var i: Integer;
begin
  i := FindCached(Offset, mpLocal);
  Result := i >= 0;
  if Result then
  begin
    Reg := GPR_POOL[i];
    ClearSlotAt(i);
  end;
end;

// The locals in [Offset, Offset+Size) were just written in memory, behind
// the allocator (a record copy): forget what registers hold of them. Expects
// everything spilled (SpillAll) before the write.
procedure TGPRRegAllocator.ForgetLocalRange(Offset, Size: Int64);
var i: Integer; vipHit: Boolean;
begin
  vipHit := False;
  for i := 0 to GPR_POOL_HIGH do
    if Slots[i].IsSet and (Slots[i].Pos = mpLocal) and
       (Slots[i].Offset < Offset + Size) and (Slots[i].Offset + 8 > Offset) then
    begin
      if i >= GPR_VIP_IDX_START then vipHit := True
      else ClearSlotAt(i);
    end;
  // a VIP register must hold its variable: reload it
  if vipHit then InvalidateAllIncludingVIP;
end;

procedure TGPRRegAllocator.InvalidateAll;
var i: Integer;
begin
  RestoreVIPs;
  SpillAll;
  for i := 0 to High(Slots) do
    if not IsVIPReg(GPR_POOL[i]) then ClearSlotAt(i);
end;

procedure TGPRRegAllocator.InvalidateAllIncludingVIP;
var
  i: Integer;
  preload: TOperand;
begin
  // Spill and clear non-VIP volatile slots as normal. With fewer VIPs than
  // registers for them the rest are such slots too.
  for i := 0 to High(Slots) do
    if not IsVIPReg(GPR_POOL[i]) then
    begin
      SpillSlot(i);
      ClearSlotAt(i);
    end;

  // VIP slots: reload each from memory into its own register, writing back
  // anything a borrowed register still holds first.
  for i := GPR_VIP_IDX_START to GPR_VIP_IDX_START + VIPCount - 1 do
  begin
    SpillSlot(i);
    FillChar(preload, SizeOf(preload), 0);
    preload.Pos       := VIPPos[i - GPR_VIP_IDX_START];
    preload.Data.Addr := VIPOffsets[i - GPR_VIP_IDX_START];
    preload.BaseType  := VIPBTypes[i - GPR_VIP_IDX_START];
    Load_Int_Operand(Emitter^, preload, GPR_POOL[i]);
    Slots[i].IsSet   := True;
    Slots[i].IsDirty := False;
    Slots[i].Offset  := preload.Data.Addr;
    Slots[i].Pos     := preload.Pos;
    Slots[i].BType   := preload.BaseType;
  end;
end;

