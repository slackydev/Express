// A divisor the hardware divide cannot trap on: a constant other than 0 and
// -1 (Low div -1 overflows). Those need no guard (see EmitDivGuard).
function IsSafeDivisor(const Op: TOperand; ConstBase: PByte): Boolean;
var v: Int64;
begin
  if (Op.Pos <> mpConst) or (ConstBase = nil) then Exit(False);
  case BaseJITType(Op.BaseType) of
    xtInt8,  xtUInt8:  v := PInt8 (ConstBase + Op.Data.Addr)^;
    xtInt16, xtUInt16: v := PInt16(ConstBase + Op.Data.Addr)^;
    xtInt32, xtUInt32: v := PInt32(ConstBase + Op.Data.Addr)^;
    xtInt64, xtUInt64: v := PInt64(ConstBase + Op.Data.Addr)^;
    else Exit(False);
  end;
  Result := (v <> 0) and (v <> -1);
end;

// Can the JIT code of this instruction bail out to the interpreter?
function JitCanBail(const Instr: TBytecodeInstruction; ConstBase: PByte): Boolean;
begin
  case Instr.Code of
    bcBCHK, bcUNIQUE_LIT: Result := True;
    bcDIV, bcDIV_i32, bcDIV_u32, bcDIV_i64, bcDIV_u64,
    bcMOD, bcMOD_i32, bcMOD_u32, bcMOD_i64, bcMOD_u64:
      Result := not IsSafeDivisor(Instr.Args[1], ConstBase);
    else Result := False;
  end;
end;

// What compiled code calls for the refcount ops. They run as plain routines:
// the methods don't use the interpreter they belong to.
type
  PInterpreter = ^TInterpreter;

procedure JitIncRef(Left: Pointer; BaseType: PtrInt);
begin
  PInterpreter(nil)^.IncRef(Left, EExpressBaseType(BaseType));
end;

procedure JitDecRef(Slot: PPointer; BaseType: PtrInt);
begin
  PInterpreter(nil)^.DecRef(Slot^, EExpressBaseType(BaseType));
end;

procedure JitArrayRefcount(Slot: PPointer; Right: Pointer; BaseType: PtrInt);
begin
  PInterpreter(nil)^.ArrayRefcount(Slot^, Right, EExpressBaseType(BaseType));
end;

// Orders the function table by DataLocation, for NativeCalleeFrame. Of
// entries at the same location the first is found first.
procedure TInterpreter.BuildFunctionIndex(const BC: TBytecode);
var
  i: Int32;

  function Before(a, b: Int32): Boolean;
  begin
    if BC.FunctionTable[a].DataLocation <> BC.FunctionTable[b].DataLocation then
      Result := BC.FunctionTable[a].DataLocation < BC.FunctionTable[b].DataLocation
    else
      Result := a < b;
  end;

  procedure QSort(L, R: Int32);
  var a, b, piv, t: Int32;
  begin
    while L < R do
    begin
      a := L; b := R; piv := FnIndex[(L + R) div 2];
      repeat
        while Before(FnIndex[a], piv) do Inc(a);
        while Before(piv, FnIndex[b]) do Dec(b);
        if a <= b then
        begin
          t := FnIndex[a]; FnIndex[a] := FnIndex[b]; FnIndex[b] := t;
          Inc(a); Dec(b);
        end;
      until a > b;
      if b - L < R - a then begin QSort(L, b); L := a; end
      else begin QSort(a, R); R := b; end;
    end;
  end;
begin
  SetLength(FnIndex, Length(BC.FunctionTable));
  for i := 0 to High(FnIndex) do FnIndex[i] := i;
  QSort(0, High(FnIndex));
end;

// The bcNEWFRAME of the function a call through the global at DataLoc runs,
// or -1 when no function is known there (see BuildFunctionIndex).
function TInterpreter.NativeCalleeFrame(const BC: TBytecode; DataLoc: PtrInt): Int32;
var lo, hi: Int32;
begin
  Result := -1;
  lo := 0; hi := Length(FnIndex);
  while lo < hi do
    if PtrInt(BC.FunctionTable[FnIndex[(lo + hi) div 2]].DataLocation) < DataLoc then
      lo := (lo + hi) div 2 + 1
    else
      hi := (lo + hi) div 2;
  if (lo < Length(FnIndex)) and (PtrInt(BC.FunctionTable[FnIndex[lo]].DataLocation) = DataLoc) then
    Result := BC.FunctionTable[FnIndex[lo]].CodeLocation + 1;
  if (Result < 0) or (Result > BC.Code.High) or (BC.Code.Data[Result].Code <> bcNEWFRAME) then
    Result := -1;
end;

// Globals as operands, see FindGlobalSlots.
const
  MAX_GLOBAL_OPERANDS = 4;

type
  EOperandUse = (ouRead, ouWrite, ouReadWrite);

function OperandUse(Code: EBytecode; Arg: Int32): EOperandUse;
begin
  Result := ouRead;
  case Code of
    bcINC_i32..bcINC_u64, bcDECLOCK:
      Result := ouReadWrite;
    bcADDR..bcDREF64, bcMOV..bcMOVF64_f64:
      if Arg = 0 then Result := ouWrite;
    bcFMAD64_64..bcFMA_u64:
      if Arg = 3 then Result := ouWrite;
    bcADD..bcSAR_u64:
      if Arg = 2 then Result := ouWrite;
  end;
end;

function HasGlobals(const Instr: TBytecodeInstruction): Boolean;
var a: Int32;
begin
  for a := 0 to Instr.nArgs - 1 do
    if Instr.Args[a].Pos = mpGlobal then Exit(True);
  Result := False;
end;

// Can the globals of this instruction be replaced by stand-ins?
function GlobalsReplaceable(const Instr: TBytecodeInstruction): Boolean;
var a: Int32;
begin
  if not ((Instr.Code in [bcBCHK, bcJZ, bcJNZ, bcJNIL, bcJTABLE, bcJTABLE32, bcINCLOCK, bcDECLOCK, bcREFCNT]) or
          ((Instr.Code >= bcADDR) and (Instr.Code < bcERROR))) then
    Exit(False);
  for a := 0 to Instr.nArgs - 1 do
  begin
    if Instr.Args[a].Pos <> mpGlobal then Continue;
    if (Instr.Code = bcBCHK) and (a > 1) then Continue; // the error's class, not read by a block
    // these hold an address, of whatever type
    if (Instr.Code = bcADDR) or
       ((Instr.Code in [bcDREF..bcDREF64]) and (a = 1)) or
       ((Instr.Code >= bcSTORE) and (a = 0)) then Continue;
    if (a >= MAX_GLOBAL_OPERANDS) or (BaseJITType(Instr.Args[a].BaseType) = xtUnknown) then Exit(False);
  end;
  Result := True;
end;

const
  JIT_COPY_MAX = 128; // bytes copied with plain loads and stores

// a bcMOV or bcSTORE of a record or other plain block, which has no typed op
function IsBlockCopy(const Instr: TBytecodeInstruction): Boolean;
begin
  Result := (Instr.Code in [bcMOV, bcSTORE]) and (BaseJITType(Instr.Args[0].BaseType) = xtUnknown) and
            (Instr.Args[0].Pos = mpLocal) and (Instr.Args[1].Pos in [mpLocal, mpConst]) and
            (Instr.Args[2].Data.i32 > 0) and (Instr.Args[2].Data.i32 <= JIT_COPY_MAX);
end;

const
  NATIVE_CALL_ZERO_INLINE = 128; // bytes zeroed with plain stores, above it rep stosq
  NATIVE_CALL_CODE        = 512; // upper bound of a native call's code, beyond the 100 per op
  HOST_OP_CODE            = 400; // the same for one that calls the host, a fill and a record copy
  NATIVE_ENTRY_STUB       = 19;  // bytes of the stack switch a block with calls starts with

// Does the native body at this bcNEWFRAME make native calls, so that its
// code starts with the stack switch (see EmitJITBlock)?
function NativeBodyHasCalls(const BC: TBytecode; NewFrame: Int32): Boolean;
var m: Int32;
begin
  // compiled already: it is tagged so, and its first instruction, maybe the
  // call itself, is a bcJIT now
  if (BC.Code.Data[NewFrame].Args[1].Pos = mpImm) then
    Exit(BC.Code.Data[NewFrame].Args[3].Pos = mpImm);

  m := NewFrame + 1;
  while (m <= BC.Code.High) and not (BC.Code.Data[m].Code in [bcRET_RAISE, bcNEWFRAME]) do
  begin
    if BC.Code.Data[m].Code = bcCALL then Exit(True);
    Inc(m);
  end;
  Result := False;
end;

function TInterpreter.EmitJITBlock(CodeList: PBytecodeInstruction; Count: Int32;
                                var TotalSize: SizeInt; Settings:PCompilerSettings; CanJMP: Boolean = False;
                                FrameSize: SizeInt = -1; NativeBC: PBytecode = nil): Pointer;
type
  TPatch = record PatchLocation: PInt32; TargetBCIndex, AtBCIndex: Int32; end;
  TPatchList = array of TPatch;
  TLabelMap  = array of PByte;

  function IsUnsigned(bt: EExpressBaseType): Boolean; inline;
  begin Result := bt in [xtUInt8, xtUInt16, xtUInt32, xtUInt64]; end;

  function IsUnsignedOrFloat(bt: EExpressBaseType): Boolean; inline;
  begin Result := bt in [xtUInt8, xtUInt16, xtUInt32, xtUInt64, xtSingle, xtDouble]; end;

  function DestIsA(const bc: TBytecodeInstruction): Boolean; inline;
  begin
    Result := (bc.Args[2].Pos = mpLocal) and (bc.Args[0].Pos = mpLocal)
          and (bc.Args[2].Data.Addr = bc.Args[0].Data.Addr);
  end;

  function DestIsB(const bc: TBytecodeInstruction): Boolean; inline;
  begin
    Result := (bc.Args[2].Pos = mpLocal) and (bc.Args[1].Pos = mpLocal)
          and (bc.Args[2].Data.Addr = bc.Args[1].Data.Addr);
  end;

var
  ExecMem : PByte;
  Emitter : TJitEmitter;
  GPRAlloc: TGPRRegAllocator;
  XMMAlloc: TXMMRegisterAllocator;
  SpillAt : array of Boolean;     // entered by a jump: nothing in the registers
  Patches, BailoutPatches: TPatchList;
  Labels  : TLabelMap;
  i, j, continue_count_i: Int32;
  bc, bcAsIs   : TBytecodeInstruction; // bcAsIs: before LoadGlobals
  globalDest   : TOperand;             // the global the instruction writes, or mpUnknown
  globalStandIn: PtrInt;               // its stand-in
  standIns     : PtrInt;               // where the instruction's stand-ins are, or 0
  code    : EBytecode;
  arg_type: EExpressBaseType;
  loc,loc2,loc3: PInt32;
  patch   : TPatch;
  tgt,jend: PByte;
  rel     : PtrInt;
  gA, gB, gC, gDest: EReg;
  excl    : Byte;
  reg1, reg2, reg3      : EXMMReg;
  ptr_arg, val_arg      : TOperand;
  val_type, dest_type   : EExpressBaseType;
  SuccessLabel: PByte;
  hasCalls    : Boolean;
  CaseTables  : array of record Lea: PInt32; At: Int32; end; // jump tables to place
  CaseTargets : array of PByte;
  tbl         : PByte;
  k, slot     : Int32;
  align       : PtrUInt;          // loop header alignment
  LoopHeaders : array of Boolean; // which BC indices are back-edge targets

  procedure AddPatch(var Patches: TPatchList; loc: PInt32; target: Int32);
  begin
    SetLength(Patches, Length(Patches)+1);
    Patches[High(Patches)].PatchLocation := loc;
    Patches[High(Patches)].TargetBCIndex := target;
    Patches[High(Patches)].AtBCIndex     := i;
  end;

  // Hard to reason if this is OK - or if we can prove it.
  // False path has a ~20% penality in tough cases
  // This will actully FAIL in the hypothetical case where a person points a ptr
  // INTO the VM stack and starts writing indirectly using indexing into the VM's stack
  // while in a JIT max path. Uncommon but possible - Dont use the JIT for that.
  function IsSafe_ArrayStore(): Boolean;
  var prev: TBytecodeInstruction;
  begin
    if i = 0 then
      Exit(False);

    prev := (CodeList+(i-1))^;
    Result := (prev.Code in [bcFMA_i8..bcFMA_u64]) and
              (bc.Args[0].Pos = prev.Args[3].Pos)  and
              (bc.Args[0].Data.Addr = prev.Args[3].Data.Addr);
  end;

  // A zero divisor (or -1 for signed, Low div -1) traps in idiv/div. On Win64
  // there are no unwind tables for JIT code, so the trap kills the process.
  // Bail out to the interpreter instead: it runs this instruction again and
  // raises the error as usual. Expects the divisor in rcx, all state spilled.
  procedure EmitDivGuard(Unsigned: Boolean);
  var
    okLoc, bailLoc: PInt32;
    tgt: Pointer;
  begin
    Emitter.TEST_Reg_Reg(rcx, rcx);
    okLoc := Emitter.Jcc_Rel32(jne);
    Emitter.MOV_Reg_Imm32(rax, i + 1);
    bailLoc := Emitter.JMP_Rel32;
    AddPatch(BailoutPatches, bailLoc, Count);
    tgt := Emitter.CurrentPosition;
    okLoc^ := PtrInt(tgt) - PtrInt(okLoc) - 4;

    if not Unsigned then
    begin
      Emitter.CMP_Reg_Imm32(rcx, -1);
      okLoc := Emitter.Jcc_Rel32(jne);
      Emitter.MOV_Reg_Imm32(rax, i + 1);
      bailLoc := Emitter.JMP_Rel32;
      AddPatch(BailoutPatches, bailLoc, Count);
      tgt := Emitter.CurrentPosition;
      okLoc^ := PtrInt(tgt) - PtrInt(okLoc) - 4;
    end;
  end;

  // Everything to memory, for code that reads or writes the locals there
  procedure FlushAll();
  begin
    GPRAlloc.RestoreVIPs;
    GPRAlloc.SpillAll;
    XMMAlloc.SpillAllDirty;
  end;

  // Memory was written behind the allocators, or a call has used the
  // registers: load again what they are expected to hold. Follows FlushAll.
  procedure ReloadAll();
  begin
    GPRAlloc.InvalidateAllIncludingVIP;
    XMMAlloc.InvalidateAllIncludingVIP;
  end;

  // The locals in [Offset, Offset+Size) were written in memory, no register
  // was used but scratch ones. Follows FlushAll.
  procedure WroteLocals(Offset, Size: PtrInt);
  var k: Int32; reg: EXMMReg;
  begin
    GPRAlloc.ForgetLocalRange(Offset, Size);
    for k := -1 to (Size - 1) div 4 do
      if XMMAlloc.FindReg(Offset + k * 4, reg) then
      begin
        XMMAlloc.InvalidateAllIncludingVIP;
        Break;
      end;
  end;

  // Reg := the address of a local, a constant or a global
  procedure LoadAddress(Reg: EReg; const Op: TOperand);
  begin
    if Op.Pos = mpLocal then
    begin
      Emitter.MOV_Reg_Reg(Reg, rbx);
      Emitter.ADD_Reg_Imm32(Reg, Op.Data.Addr);
    end else
      Emitter.MOV_Reg_Imm64(Reg, Int64(PtrInt(MemBases[Op.Pos] + Op.Data.Addr)));
  end;

  // Puts stand-ins for the globals of the instruction, see FindGlobalSlots.
  // One global used twice (x := x + 1) gets one stand-in.
  procedure LoadGlobals();
  var
    at, a, b, slot: Int32;
    g: EReg;
    loaded: array[0..MAX_GLOBAL_OPERANDS-1] of Boolean;
  begin
    globalDest.Pos := mpUnknown;
    standIns := 0;
    if (NativeBC = nil) or not HasGlobals(bc) then Exit;
    at := (PtrUInt(CodeList) - PtrUInt(@NativeBC^.Code.Data[0])) div SizeOf(TBytecodeInstruction) + i;
    if (at >= Length(GlobalSlot)) or (GlobalSlot[at] = 0) then Exit;
    standIns := GlobalSlot[at];

    for a := 0 to MAX_GLOBAL_OPERANDS - 1 do loaded[a] := False;
    for a := 0 to Min(bc.nArgs, MAX_GLOBAL_OPERANDS) - 1 do
    begin
      if bc.Args[a].Pos <> mpGlobal then Continue;
      if (code = bcADDR) and (a = 1) then Continue; // not its value: see EmitGlobalAddr
      if (code = bcBCHK) and (a > 1) then Continue;
      slot := a;
      for b := 0 to a - 1 do
        if (bcAsIs.Args[b].Pos = mpGlobal) and (bcAsIs.Args[b].Data.Addr = bcAsIs.Args[a].Data.Addr) then
        begin
          slot := b;
          Break;
        end;
      if OperandUse(code, a) <> ouRead then
      begin
        globalDest     := bc.Args[a];
        globalStandIn  := standIns + slot * SizeOf(Pointer);
      end;
      if (OperandUse(code, a) <> ouWrite) and not loaded[slot] then
      begin
        g := GPRAlloc.GetScratch();
        LoadAddress(g, bc.Args[a]);
        Emitter.MOV_Reg_Mem_i64(g, g, 0);
        Emitter.MOV_Mem_Reg_i64(rbx, standIns + slot * SizeOf(Pointer), g);
        loaded[slot] := True;
      end;
      bc.Args[a].Pos       := mpLocal;
      bc.Args[a].Data.Addr := standIns + slot * SizeOf(Pointer);
    end;
  end;

  // After the instruction: its result to the global, and the stand-ins are
  // not to be found in a register by the next one
  procedure StoreGlobal();
  var
    a: Int32;
    g, v: EReg;
    x: EXMMReg;
  begin
    if globalDest.Pos = mpGlobal then
    begin
      if GPRAlloc.Take(globalStandIn, v) then
      begin
        g := GPRAlloc.GetScratch(GPRAlloc.MaskOf(v));
        LoadAddress(g, globalDest);
        if code = bcADDR then globalDest.BaseType := xtInt64;
        Emitter.Store_Int_Result_To_Addr(globalDest, v, g);
      end
      else if XMMAlloc.Take(globalStandIn, x) then
      begin
        g := GPRAlloc.GetScratch();
        LoadAddress(g, globalDest);
        Emitter.Store_Float_Result_To_Addr(globalDest, x, g);
      end else
      begin
        v := GPRAlloc.GetScratch();
        Emitter.MOV_Reg_Mem_i64(v, rbx, globalStandIn);
        g := GPRAlloc.GetScratch(GPRAlloc.MaskOf(v));
        LoadAddress(g, globalDest);
        case BaseJITType(globalDest.BaseType) of
          xtSingle: globalDest.BaseType := xtInt32;
          xtDouble: globalDest.BaseType := xtInt64;
        end;
        if code = bcADDR then globalDest.BaseType := xtInt64;
        Emitter.Store_Int_Result_To_Addr(globalDest, v, g);
      end;
    end;
    for a := 0 to MAX_GLOBAL_OPERANDS - 1 do
    begin
      GPRAlloc.Take(standIns + a * SizeOf(Pointer), v);
      XMMAlloc.Take(standIns + a * SizeOf(Pointer), x);
    end;
  end;

  // bcADDR of a global: a constant
  procedure EmitGlobalAddr();
  begin
    gDest := GPRAlloc.GetScratch();
    LoadAddress(gDest, bc.Args[1]);
    Emitter.MOV_Mem_Reg_i64(rbx, bc.Args[0].Data.Addr, gDest);
    ptr_arg := bc.Args[0];
    ptr_arg.BaseType := xtInt64;
    GPRAlloc.SetResult(gDest, ptr_arg);
  end;

  procedure CallHost(Func: Pointer);
  begin
    Emitter.MOV_Reg_Imm64(rax, Int64(PtrInt(Func)));
    Emitter.WriteBytes([$FF, $D0]);  // call rax
  end;

  // A bcINVOKEX with its pushes (see FindHostCalls), as CallExternal does
  // it: an array of the pointers the pushes would have left on the
  // ArgStack, here on the native stack, is what the routine gets.
  function EmitHostCall(): Boolean;
  const
    {$IFDEF WINDOWS}SHADOW = 32;{$ELSE}SHADOW = 0;{$ENDIF}
  var
    at, m, n, size, off: Int32;
    push: PBytecodeInstruction;
  begin
    Result := False;
    if NativeBC = nil then Exit;
    at := (PtrUInt(CodeList) - PtrUInt(@NativeBC^.Code.Data[0])) div SizeOf(TBytecodeInstruction) + i;
    if (at >= Length(HostCall)) or (HostCall[at] >= 0) then Exit;
    // the whole group has to be in this block
    if -HostCall[at] - 1 < at - i then Exit;

    n    := bc.Args[1].Data.u16;
    size := SHADOW + ((n + 1) and not 1) * SizeOf(Pointer); // rsp stays aligned to 16
    FlushAll();
    Emitter.WriteBytes([$48, $81, $EC]);                    // sub rsp, size
    Emitter.WriteBytes(@size, 4);

    off := SHADOW;
    for m := -HostCall[at] - 1 to at - 1 do
    begin
      if HostCall[m] <> at + 1 then Continue;
      push := @NativeBC^.Code.Data[m];
      if push^.Code = bcPUSHREF then
        Emitter.MOV_Reg_Mem_i64(rax, rbx, push^.Args[0].Data.Addr)
      else
        LoadAddress(rax, push^.Args[0]);
      Emitter.WriteBytes([$48, $89, $84, $24]);             // mov [rsp+off], rax
      Emitter.WriteBytes(@off, 4);
      Inc(off, SizeOf(Pointer));
    end;

    // (Params) or (Params, Result): the result's slot was pushed first
    off := SHADOW;
    if bc.Args[2].Data.i8 <> 0 then
    begin
      {$IFDEF WINDOWS}
      Emitter.WriteBytes([$48, $8B, $94, $24]);             // mov rdx, [rsp+off]
      {$ELSE}
      Emitter.WriteBytes([$48, $8B, $B4, $24]);             // mov rsi, [rsp+off]
      {$ENDIF}
      Emitter.WriteBytes(@off, 4);
      Inc(off, SizeOf(Pointer));
    end;
    {$IFDEF WINDOWS}
    Emitter.WriteBytes([$48, $8D, $8C, $24]);               // lea rcx, [rsp+off]
    {$ELSE}
    Emitter.WriteBytes([$48, $8D, $BC, $24]);               // lea rdi, [rsp+off]
    {$ENDIF}
    Emitter.WriteBytes(@off, 4);
    CallHost(Pointer(bc.Args[0].Data.Addr));

    Emitter.WriteBytes([$48, $81, $C4]);                    // add rsp, size
    Emitter.WriteBytes(@size, 4);
    ReloadAll();
    Result := True;
  end;

  // INCLOCK, DECLOCK and REFCNT: calls, but not for nil
  procedure EmitRefcount();
  const
    {$IFDEF WINDOWS}ARG0 = rcx; ARG1 = rdx;{$ELSE}ARG0 = rdi; ARG1 = rsi;{$ENDIF}
  var
    skip: PInt32;
    bt: Int64;
  begin
    bt := Ord(bc.Args[0].BaseType);
    FlushAll();
    skip := nil;
    if code = bcREFCNT then
    begin
      Emitter.MOV_Reg_Mem_i64(ARG0, rbx, bc.Args[0].Data.Addr);
      if bc.Args[1].Pos = mpLocal then
        Emitter.MOV_Reg_Mem_i64(ARG1, rbx, bc.Args[1].Data.Addr)
      else
        Emitter.MOV_Reg_Imm64(ARG1, PInt64(MemBases[mpConst] + bc.Args[1].Data.Addr)^);
      {$IFDEF WINDOWS}
      Emitter.WriteBytes([$49, $B8]);                       // mov r8, imm64
      Emitter.WriteBytes(@bt, 8);
      {$ELSE}
      Emitter.MOV_Reg_Imm64(rdx, bt);
      {$ENDIF}
      CallHost(@JitArrayRefcount);
    end else
    begin
      Emitter.MOV_Reg_Mem_i64(ARG0, rbx, bc.Args[0].Data.Addr);
      Emitter.TEST_Reg_Reg(ARG0, ARG0);
      skip := Emitter.Jcc_Rel32(je);
      Emitter.MOV_Reg_Imm64(ARG1, bt);
      if code = bcINCLOCK then
        CallHost(@JitIncRef)
      else begin
        LoadAddress(ARG0, bc.Args[0]);
        CallHost(@JitDecRef);
      end;
      skip^ := PtrInt(Emitter.CurrentPosition) - PtrInt(skip) - 4;
    end;
    ReloadAll();
  end;

  // FILL: Size bytes of a local set to one value
  procedure EmitFillLocal();
  var
    at, left: PtrInt;
    v: Int64;
    g: EReg;
  begin
    at   := bc.Args[0].Data.Addr;
    left := bc.Args[1].Data.Addr;
    FillByte(v, SizeOf(v), bc.Args[2].Data.u8);
    FlushAll();
    if left > JIT_COPY_MAX then
    begin
      LoadAddress(rdi, bc.Args[0]);
      Emitter.MOV_Reg_Imm64(rcx, left);
      Emitter.MOV_Reg_Imm64(rax, v);
      Emitter.WriteBytes([$F3, $AA]);                       // rep stosb
      ReloadAll();
      Exit;
    end;
    g := GPRAlloc.GetScratch();
    if v = 0 then Emitter.XOR_Reg_Reg(g, g) else Emitter.MOV_Reg_Imm64(g, v);
    while left >= 8 do begin Emitter.MOV_Mem_Reg_i64(rbx, at, g); Inc(at, 8); Dec(left, 8); end;
    if left >= 4  then begin Emitter.MOV_Mem_Reg_i32(rbx, at, g); Inc(at, 4); Dec(left, 4); end;
    if left >= 2  then begin Emitter.MOV_Mem_Reg_i16(rbx, at, g); Inc(at, 2); Dec(left, 2); end;
    if left >= 1  then Emitter.MOV_Mem_Reg_i8(rbx, at, g);
    GPRAlloc.ClearSlot(g);
    WroteLocals(bc.Args[0].Data.Addr, bc.Args[1].Data.Addr);
  end;

  // MOV and STORE of a record (or other plain block)
  procedure EmitBlockCopy();
  var
    size, at, n: PtrInt;
  begin
    size := bc.Args[2].Data.i32;
    FlushAll();
    // rax = target, rcx = source, rdx = the bytes on their way
    if code = bcSTORE then Emitter.MOV_Reg_Mem_i64(rax, rbx, bc.Args[0].Data.Addr)
    else                   LoadAddress(rax, bc.Args[0]);
    LoadAddress(rcx, bc.Args[1]);
    at := 0;
    while at < size do
    begin
      n := size - at;
      if n >= 8 then
      begin Emitter.MOV_Reg_Mem_i64(rdx, rcx, at); Emitter.MOV_Mem_Reg_i64(rax, at, rdx); Inc(at, 8); end
      else if n >= 4 then
      begin Emitter.MOV_Reg_Mem_i32(rdx, rcx, at); Emitter.MOV_Mem_Reg_i32(rax, at, rdx); Inc(at, 4); end
      else if n >= 2 then
      begin Emitter.MOVZX_Reg_Mem_i16(rdx, rcx, at); Emitter.MOV_Mem_Reg_i16(rax, at, rdx); Inc(at, 2); end
      else
      begin Emitter.MOVZX_Reg_Mem_i8(rdx, rcx, at); Emitter.MOV_Mem_Reg_i8(rax, at, rdx); Inc(at, 1); end;
    end;
    ReloadAll();
  end;

  // Leave the block with JIT_STACK_OVERFLOW unless the condition holds.
  procedure EmitOverflowUnless(OkCond: EJccCondition);
  var okLoc, bailLoc: PInt32;
  begin
    okLoc := Emitter.Jcc_Rel32(OkCond);
    Emitter.MOV_Reg_Imm64(rax, JIT_STACK_OVERFLOW);
    bailLoc := Emitter.JMP_Rel32;
    AddPatch(BailoutPatches, bailLoc, Count);
    okLoc^ := PtrInt(Emitter.CurrentPosition) - PtrInt(okLoc) - 4;
  end;

  // A bcCALL to a body compiled by CompileNativeBodies, made natively: the
  // callee's frame is placed where StackPtr is (right after this frame in a
  // native body, FrameSize >= 0; JitCtx.StackTop in a trace), set up as
  // EnterCall does, and its code is called through its bcNEWFRAME's code
  // pointer, so that a body can call itself. Nothing is pushed on the
  // CallStack: the callee cannot bail out (see CompileNativeBodies), it
  // either returns or reports an overflow, which is passed up to the
  // interpreter (bcJIT / EnterCall raise it).
  //   rdx = the callee's frame throughout, rax = JitCtx, rcx = scratch
  function EmitNativeCall(): Boolean;
  var
    nf, p, k, a, size: Int32;
    callee: PBytecodeInstruction;
    calleeSize, dst, total: SizeInt;
    src: TOperand;
    v: Int64;
    loc: PInt32;

    // stores rax over [Lo, Hi) of the callee's frame, both multiples of 8
    procedure EmitFill(Lo, Hi: SizeInt);
    begin
      if Hi - Lo > NATIVE_CALL_ZERO_INLINE then
      begin
        // rep stosq: rdi = target, rcx = qwords (rdi is reloaded below)
        Emitter.MOV_Reg_Reg(rdi, rdx);
        if Lo > 0 then Emitter.ADD_Reg_Imm32(rdi, Lo);
        Emitter.MOV_Reg_Imm32(rcx, (Hi - Lo) div 8);
        Emitter.WriteBytes([$F3, $48, $AB]);
      end else
        while Lo < Hi do
        begin
          Emitter.MOV_Mem_Reg_i64(rdx, Lo, rax);
          Inc(Lo, 8);
        end;
    end;

  begin
    Result := False;
    if (NativeBC = nil) or (bc.Args[0].Pos <> mpGlobal) then Exit;
    nf := NativeCalleeFrame(NativeBC^, bc.Args[0].Data.Addr);
    if nf < 0 then Exit;
    callee     := @NativeBC^.Code.Data[nf];
    calleeSize := callee^.Args[0].Data.Addr;
    total      := calleeSize + SizeOf(Pointer);
    k          := bc.nArgs - 1;

    // everything to memory: the arguments are read from there, and the
    // callee writes its result through a pointer into this frame
    GPRAlloc.RestoreVIPs;
    GPRAlloc.SpillAll;
    XMMAlloc.SpillAllDirty;

    Emitter.MOV_Reg_JitCtx(rax);
    if FrameSize >= 0 then
    begin
      Emitter.MOV_Reg_Reg(rdx, rbx);
      Emitter.ADD_Reg_Imm32(rdx, FrameSize);
    end else
      Emitter.MOV_Reg_Mem_i64(rdx, rax, 16);  // JitCtx.StackTop

    // VM stack: the callee frame must fit, as EnterCall checks
    Emitter.MOV_Reg_Reg(rcx, rdx);
    Emitter.ADD_Reg_Imm32(rcx, total);
    Emitter.CMP_Reg_Mem_i64(rcx, rax, 0);    // JitCtx.StackEnd
    EmitOverflowUnless(jbe);
    // native stack
    Emitter.CMP_Reg_Mem_i64(rsp, rax, 8);    // JitCtx.NativeLimit
    EmitOverflowUnless(jae);

    // the parts of the callee's frame that must be zero, see InitFrame
    {$IFDEF xpr_PoisonFrames}
    Emitter.MOV_Reg_Imm64(rax, Int64(XPR_FRAME_POISON) * $0101010101010101);
    EmitFill(0, (total div 8) * 8);
    {$ENDIF}
    if callee^.Args[4].Data.Arg <> 0 then
    begin
      Emitter.XOR_Reg_Reg(rax, rax);
      EmitFill(FrameZeroLo(callee^.Args[4].Data.Arg), FrameZeroHi(callee^.Args[4].Data.Arg));
      EmitFill(FrameZeroLo(callee^.Args[3].Data.Arg), FrameZeroHi(callee^.Args[3].Data.Arg));
    end;

    // arguments into the callee's POP/POPH slots, last operand first
    p := nf;
    for a := k downto 1 do
    begin
      Inc(p);
      src := bc.Args[a];
      if bc.RefArgs and (1 shl a) <> 0 then
      begin
        // pushed with PUSHREF: the local holds the pointer to the argument
        Emitter.MOV_Reg_Mem_i64(rcx, rbx, src.Data.Addr);
        if NativeBC^.Code.Data[p].Code = bcPOPH then
          Emitter.MOV_Mem_Reg_i64(rdx, NativeBC^.Code.Data[p].Args[0].Data.Addr, rcx)
        else
        begin
          size := NativeBC^.Code.Data[p].Args[0].Data.Addr;
          dst  := NativeBC^.Code.Data[p].Args[1].Data.Addr;
          case size of
            8: begin Emitter.MOV_Reg_Mem_i64(rcx, rcx, 0);   Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx); end;
            4: begin Emitter.MOV_Reg_Mem_i32(rcx, rcx, 0);   Emitter.MOV_Mem_Reg_i32(rdx, dst, rcx); end;
            2: begin Emitter.MOVZX_Reg_Mem_i16(rcx, rcx, 0); Emitter.MOV_Mem_Reg_i16(rdx, dst, rcx); end;
            1: begin Emitter.MOVZX_Reg_Mem_i8(rcx, rcx, 0);  Emitter.MOV_Mem_Reg_i8 (rdx, dst, rcx); end;
          end;
        end;
      end
      else if NativeBC^.Code.Data[p].Code = bcPOPH then
      begin
        dst := NativeBC^.Code.Data[p].Args[0].Data.Addr;
        LoadAddress(rcx, src);
        Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx);
      end else
      begin
        size := NativeBC^.Code.Data[p].Args[0].Data.Addr;
        dst  := NativeBC^.Code.Data[p].Args[1].Data.Addr;
        if src.Pos = mpLocal then
          case size of
            8: Emitter.MOV_Reg_Mem_i64(rcx, rbx, src.Data.Addr);
            4: Emitter.MOV_Reg_Mem_i32(rcx, rbx, src.Data.Addr);
            2: Emitter.MOVZX_Reg_Mem_i16(rcx, rbx, src.Data.Addr);
            1: Emitter.MOVZX_Reg_Mem_i8(rcx, rbx, src.Data.Addr);
          end
        else if src.Pos = mpGlobal then
        begin
          LoadAddress(rcx, src);
          case size of
            8: Emitter.MOV_Reg_Mem_i64(rcx, rcx, 0);
            4: Emitter.MOV_Reg_Mem_i32(rcx, rcx, 0);
            2: Emitter.MOVZX_Reg_Mem_i16(rcx, rcx, 0);
            1: Emitter.MOVZX_Reg_Mem_i8(rcx, rcx, 0);
          end;
        end
        else
        begin
          case size of
            8: v := PInt64(MemBases[mpConst] + src.Data.Addr)^;
            4: v := PUInt32(MemBases[mpConst] + src.Data.Addr)^;
            2: v := PUInt16(MemBases[mpConst] + src.Data.Addr)^;
            else v := PUInt8(MemBases[mpConst] + src.Data.Addr)^;
          end;
          Emitter.MOV_Reg_Imm64(rcx, v);
        end;
        case size of
          8: Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx);
          4: Emitter.MOV_Mem_Reg_i32(rdx, dst, rcx);
          2: Emitter.MOV_Mem_Reg_i16(rdx, dst, rcx);
          1: Emitter.MOV_Mem_Reg_i8 (rdx, dst, rcx);
        end;
      end;
    end;

    // call: (callee frame, JitCtx)
    {$IFDEF WINDOWS}
    Emitter.MOV_Reg_Reg(rcx, rdx);
    Emitter.MOV_Reg_JitCtx(rdx);
    {$ELSE}
    Emitter.MOV_Reg_Reg(rdi, rdx);
    Emitter.MOV_Reg_JitCtx(rsi);
    {$ENDIF}
    Emitter.MOV_Reg_Imm64(rax, Int64(PtrInt(@callee^.Args[1].Data.Addr)));
    if NativeBodyHasCalls(NativeBC^, nf) then
    begin
      // already on the JIT stack: go past the callee's stack switch
      Emitter.MOV_Reg_Mem_i64(rax, rax, 0);
      Emitter.ADD_Reg_Imm32(rax, NATIVE_ENTRY_STUB);
      Emitter.WriteBytes([$FF, $D0]);           // call rax
    end else
      Emitter.CALL_RegAddr(rax);

    // returned (0, or the index of the RET it left at), or overflowed
    Emitter.TEST_Reg_Reg(rax, rax);
    loc := Emitter.Jcc_Rel32(js);
    AddPatch(BailoutPatches, loc, Count);

    // the callee wrote into this frame (its result), and rsi/rdi were used
    // for the call: reload what the registers are expected to hold
    GPRAlloc.InvalidateAllIncludingVIP;
    XMMAlloc.InvalidateAllIncludingVIP;
    Result := True;
  end;

  // room for the exits of JumpTarget
  function ExitStubs(): Int32;
  var m: Int32;
  begin
    Result := 0;
    for m := 0 to Count - 1 do
      if (CodeList+m)^.Code in [bcJZ, bcJNZ, bcJNIL, bcRELJMP] then Inc(Result, 10);
  end;

  // room for what takes more than an ordinary op
  function HostOps(): Int32;
  var m: Int32;
  begin
    Result := 0;
    for m := 0 to Count - 1 do
      if ((CodeList+m)^.Code in [bcINVOKEX, bcINCLOCK, bcDECLOCK, bcREFCNT, bcFILL]) or
         IsBlockCopy((CodeList+m)^) or HasGlobals((CodeList+m)^) then
        Inc(Result, HOST_OP_CODE);
  end;

  procedure MarkSpill(At: PtrInt);
  begin
    if (At >= 0) and (At <= Count) then SpillAt[At] := True;
  end;

  // Where a jump to Target lands: inside the block, its end, or past it (an
  // `if` around something the JIT can't do). The last leaves the block like
  // a bail-out: the interpreter goes on at Target.
  function JumpTarget(Target: Int32): PByte;
  var exitJmp: PInt32;
  begin
    if Target < Count then
      Result := Labels[Target]
    else if Target = Count then
      Result := SuccessLabel
    else begin
      if not ((CodeList+Target)^.Code in [bcRET, bcDecTry]) then
        JitLeaves := True;
      Result := Emitter.CurrentPosition;
      Emitter.MOV_Reg_Imm32(rax, Target + 1);
      exitJmp  := Emitter.JMP_Rel32;
      exitJmp^ := Int32(PtrInt(Labels[Count]) - PtrInt(exitJmp) - 4);
    end;
  end;

begin
  JitFailAt := 0;
  JitLeaves := False;

  // A bail-out resumes the interpreter at the failing instruction. The first
  // instruction of a trace is overwritten by bcJIT, so resuming there would
  // re-enter this block forever: leave such a trace to the interpreter.
  if (Count > 0) and JitCanBail(CodeList^, MemBases[mpConst]) then
    Exit(nil);

  // a native call's code depends on its arguments, not on the callee's
  // frame size (see NATIVE_CALL_ZERO_INLINE): bounded by NATIVE_CALL_CODE
  j := 0;
  for i := 0 to Count-1 do
    if (CodeList+i)^.Code = bcCALL then Inc(j);
  ExecMem := NewCode(Count * 100 + 256 + ExitStubs() + HostOps() + j * NATIVE_CALL_CODE);
  CaseTables := nil;
  hasCalls := j > 0;
  if ExecMem = nil then Exit(nil);

  SetLength(SpillAt, Count + 1);
  FillChar(SpillAt[0], Count + 1, 0);
  for i := 0 to Count-1 do begin
    bc := (CodeList+i)^;
    if bc.Code in [bcJZ, bcJNZ, bcJNIL] then begin
      j := bc.Args[1].Data.i32;
      MarkSpill(i + j + 1);
      bc := (CodeList + i + j)^;
      if bc.Code = bcRELJMP then
        MarkSpill((i+j) + bc.Args[0].Data.Addr + 1)
      else
        MarkSpill(i);
    end
    // any other jump (a break, say): its target is entered with nothing in
    // the registers, like the targets above
    else if bc.Code = bcRELJMP then
      MarkSpill(i + bc.Args[0].Data.i32 + 1);
  end;

  Emitter.Init(ExecMem, MemBases[mpConst]);
  SetLength(Patches, 0);
  SetLength(Labels, Count+1);

  // === loop boundary alignment ==============================
  // Pre-pass: mark every bytecode index that is the target of
  // a back edge (bcRELJMP jumping backwards). These are loop
  // headers and will be aligned to a 16-byte boundary so that
  // the first instruction of each iteration starts a fresh
  // fetch window on the CPU front end.
  SetLength(LoopHeaders, Count);
  if Count > 0 then FillChar(LoopHeaders[0], Count, 0);
  for i := 0 to Count - 1 do
    if (CodeList+i)^.Code = bcRELJMP then
    begin
      j := i + (CodeList+i)^.Args[0].Data.i32 + 1;
      if (j >= 0) and (j < i) then   // back edge only
        LoopHeaders[j] := True;
    end;
  // ==========================================================

  // A block that makes native calls runs on the interpreter's JIT stack
  // (TInterpreter.PrepareJitContext): it is entered from the interpreter
  // through this switch, and from other native code just past it.
  if hasCalls then
  begin
    {$IFDEF WINDOWS}
    Emitter.WriteBytes([$48, $8B, $42, $18]);   // mov rax, [rdx+24]  JitCtx.AltStackTop
    {$ELSE}
    Emitter.WriteBytes([$48, $8B, $46, $18]);   // mov rax, [rsi+24]  JitCtx.AltStackTop
    {$ENDIF}
    Emitter.WriteBytes([$48, $89, $60, $F0]);   // mov [rax-16], rsp
    Emitter.WriteBytes([$48, $8D, $60, $F0]);   // lea rsp, [rax-16]
    Emitter.WriteBytes([$E8, $02, 0, 0, 0]);    // call body (past the next two)
    Emitter.WriteBytes([$5C]);                  // pop rsp: back on the caller's stack
    Emitter.WriteBytes([$C3]);                  // ret
    Assert(Emitter.CurrentPosition - ExecMem = NATIVE_ENTRY_STUB);
  end;

  Emitter.Preamble;

  XMMAlloc.Init(@Emitter);
  XMMAlloc.InvalidateAll;
  XMMAlloc.AnalyzeTrace(CodeList, Count, Settings);

  GPRAlloc.Init(@Emitter);
  GPRAlloc.InvalidateAll;
  GPRAlloc.AnalyzeTrace(CodeList, Count, Settings);

  continue_count_i := 0;
  for i := 0 to Count-1 do begin
    if continue_count_i > 0 then
    begin
      Dec(continue_count_i);
      continue;
    end;

    if SpillAt[i] then
    begin
      GPRAlloc.InvalidateAll;
      XMMAlloc.InvalidateAll;
    end;

    // === loop boundary alignment ==============================
    // Align loop headers to 16 bytes so the first instruction
    // of each iteration opens a fresh CPU fetch window.
    // NOPs land in the cold fall-through path, never executed
    // inside the loop itself.
    if (i < Count) and LoopHeaders[i] then
    begin
      align := PtrUInt(Emitter.CurrentPosition) and 15;
      if align <> 0 then
        for j := 1 to 16 - Int32(align) do
          Emitter.NOP;
    end;
    // ==========================================================

    JitFailAt := i;
    Labels[i] := Emitter.CurrentPosition;
    bc       := (CodeList+i)^;
    code     := bc.Code;
    arg_type := BaseJITType(bc.Args[0].BaseType);
    bcAsIs   := bc;
    LoadGlobals();

    if CanJMP and (code = bcRET) then
    begin
      // A return inside the trace leaves the block like a bail-out, at this
      // instruction: the interpreter then runs the RET itself. Callers that
      // enter a whole-body trace directly (bcCALL, the FFI JIT binder) see
      // the bail lands on a bcRET and treat it as the function returning.
      GPRAlloc.RestoreVIPs;
      GPRAlloc.SpillAll;
      XMMAlloc.SpillAllDirty;
      Emitter.MOV_Reg_Imm32(rax, i + 1);
      loc := Emitter.JMP_Rel32;
      AddPatch(BailoutPatches, loc, Count);
    end
    else if (code = bcDREF) and (bc.Args[0].Pos = mpLocal) and
            not (BaseJITType(bc.Args[0].BaseType) in [xtInt8..xtInt64, xtUInt8..xtUInt64, xtSingle, xtDouble]) then
    begin
      // a record (or other plain block) copied into a local: Move in the
      // interpreter, a few loads and stores here
      GPRAlloc.SpillAll;
      XMMAlloc.SpillAllDirty;
      ptr_arg := bc.Args[1];
      ptr_arg.BaseType := xtInt64;
      gA := GPRAlloc.GetReg(ptr_arg);
      gB := GPRAlloc.GetScratch(GPRAlloc.MaskOf(gA));
      j := 0;
      while j + 8 <= bc.Args[2].Data.Addr do
      begin
        Emitter.MOV_Reg_Mem_i64(gB, gA, j);
        Emitter.MOV_Mem_Reg_i64(rbx, bc.Args[0].Data.Addr + j, gB);
        Inc(j, 8);
      end;
      if j + 4 <= bc.Args[2].Data.Addr then
      begin
        Emitter.MOV_Reg_Mem_i32(gB, gA, j);
        Emitter.MOV_Mem_Reg_i32(rbx, bc.Args[0].Data.Addr + j, gB);
        Inc(j, 4);
      end;
      if j + 2 <= bc.Args[2].Data.Addr then
      begin
        Emitter.MOVZX_Reg_Mem_i16(gB, gA, j);
        Emitter.MOV_Mem_Reg_i16(rbx, bc.Args[0].Data.Addr + j, gB);
        Inc(j, 2);
      end;
      if j + 1 <= bc.Args[2].Data.Addr then
      begin
        Emitter.MOVZX_Reg_Mem_i8(gB, gA, j);
        Emitter.MOV_Mem_Reg_i8(rbx, bc.Args[0].Data.Addr + j, gB);
      end;
      GPRAlloc.ClearSlot(gB);
      GPRAlloc.ForgetLocalRange(bc.Args[0].Data.Addr, bc.Args[2].Data.Addr);
      for j := 0 to (bc.Args[2].Data.Addr - 1) div 4 do
        if XMMAlloc.FindReg(bc.Args[0].Data.Addr + j * 4, reg1) then
        begin
          XMMAlloc.InvalidateAllIncludingVIP;
          Break;
        end;
    end
    else if code in [bcPUSH, bcPUSHREF] then
      // done by its bcINVOKEX
    else if code = bcINVOKEX then
    begin
      if not EmitHostCall() then
      begin
        Exit(nil);
      end;
    end
    {$IFNDEF EXPRESS}
    else if code in [bcINCLOCK, bcDECLOCK, bcREFCNT] then
      EmitRefcount()
    {$ENDIF}
    else if (code = bcADDR) and (bc.Args[1].Pos = mpGlobal) then
      EmitGlobalAddr()
    else if code = bcFILL then
      EmitFillLocal()
    else if IsBlockCopy(bc) then
      EmitBlockCopy()
    else if code = bcCALL then
    begin
      if not EmitNativeCall() then
      begin
        Exit(nil);
      end;
    end
    else if CanJMP and (code in [bcJTABLE, bcJTABLE32]) then
    begin
      // case dispatch: index := subject - low, unsigned; past the slots it
      // takes the default slot. The table (after the code, see below) holds
      // each slot's target as an offset from the table:
      //   mov rax, subject; sub rax, low; cmp rax, count; jae default
      //   lea rcx, [rip+table]; movsxd rax, [rcx+rax*4]; add rax, rcx; jmp rax
      // rsi/rdi are VIPs: only rax, rcx, after everything is written back
      GPRAlloc.RestoreVIPs;
      GPRAlloc.SpillAll;
      XMMAlloc.SpillAllDirty;
      Emitter.Load_Int_Operand(bc.Args[0], rax);
      if bc.Args[1].Data.Arg <> 0 then
        Emitter.ADD_Reg_Imm32(rax, -Int32(bc.Args[1].Data.Arg));
      Emitter.CMP_Reg_Imm32(rax, Int32(bc.Args[2].Data.Arg));
      loc := Emitter.Jcc_Rel32(jae);
      slot := i + 1 + Int32(bc.Args[2].Data.Arg);
      if (slot >= Count) or ((CodeList+slot)^.Code <> bcRELJMP) then
      begin
        Exit(nil);
      end;
      AddPatch(Patches, loc, slot + (CodeList+slot)^.Args[0].Data.i32 + 1);
      Emitter.WriteBytes([$48, $8D, $0D]);              // lea rcx, [rip+disp32]
      SetLength(CaseTables, Length(CaseTables) + 1);
      CaseTables[High(CaseTables)].Lea := PInt32(Emitter.CurrentPosition);
      CaseTables[High(CaseTables)].At  := i;
      Emitter.WriteBytes([0, 0, 0, 0]);
      Emitter.WriteBytes([$48, $63, $04, $81]);         // movsxd rax, dword [rcx+rax*4]
      Emitter.ADD_Reg_Reg(rax, rcx);
      Emitter.WriteBytes([$FF, $E0]);                   // jmp rax
      GPRAlloc.ClearSlot(rax);
      GPRAlloc.ClearSlot(rcx);
    end
    else if CanJMP and ((code = bcRELJMP) or (code = bcJZ) or (code = bcJNZ) or (code = bcJNIL)) then begin
      case code of
        bcJZ: begin
          GPRAlloc.RestoreVIPs;
          gA := GPRAlloc.GetReg(bc.Args[0]);
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          if bc.Args[0].BaseType = xtBool then Emitter.TEST_Reg8_Reg8(gA)
          else                                 Emitter.TEST_Reg_Reg(gA, gA);
          //Emitter.TEST_Reg_Reg(gA, gA);
          loc := Emitter.Jcc_Rel32(je);
          AddPatch(Patches, loc, i + bc.Args[1].Data.i32 + 1);
        end;
        bcJNZ: begin
          GPRAlloc.RestoreVIPs;
          gA := GPRAlloc.GetReg(bc.Args[0]);
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          if bc.Args[0].BaseType = xtBool then Emitter.TEST_Reg8_Reg8(gA)
          else                                 Emitter.TEST_Reg_Reg(gA, gA);
          loc := Emitter.Jcc_Rel32(jne);
          AddPatch(Patches, loc, i + bc.Args[1].Data.i32 + 1);
        end;
        bcJNIL: begin
          GPRAlloc.RestoreVIPs;
          ptr_arg := bc.Args[0];
          ptr_arg.BaseType := xtInt64;
          gA := GPRAlloc.GetReg(ptr_arg);
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          Emitter.TEST_Reg_Reg(gA, gA);
          loc := Emitter.Jcc_Rel32(je);
          AddPatch(Patches, loc, i + bc.Args[1].Data.i32 + 1);
        end;
        bcRELJMP: begin
          GPRAlloc.RestoreVIPs;
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          loc := Emitter.JMP_Rel32;
          AddPatch(Patches, loc, i + bc.Args[0].Data.i32 + 1);
        end;
      end;
    end
    else if arg_type in [xtInt8, xtInt16, xtInt32, xtInt64,
                         xtUInt8, xtUInt16, xtUInt32, xtUInt64] then
    begin
      case code of

        bcMOV, bcMOV8..bcMOVZX64_32:
        begin
          gA    := GPRAlloc.GetReg(bc.Args[1]);
          gDest := GPRAlloc.GetResultReg(bc.Args[0], GPRAlloc.MaskOf(gA));
          if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
          GPRAlloc.SetResult(gDest, bc.Args[0]);
        end;

        bcSTORE, bcSTORE8..bcSTOREZX64_32:
        begin
          // tricky, writing a piece to a memory that may be held in a regiester
          // we have to spill first
          if not(IsSafe_ArrayStore()) then
          begin
            GPRAlloc.SpillAll;
            XMMAlloc.SpillAllDirty;
          end;

          // only now can we write it. Args[0] holds an address but carries
          // the pointee's type (ref vars, inlined ref params): load it as a
          // full pointer, and use its type only for the width of the store.
          ptr_arg := bc.Args[0];
          ptr_arg.BaseType := xtInt64;
          gA := GPRAlloc.GetReg(ptr_arg);
          gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
          Emitter.Store_Int_Result_To_Addr(bc.Args[0], gB, gA);

          // followed by full register invalidation
          if not(IsSafe_ArrayStore()) then
          begin
            GPRAlloc.InvalidateAllIncludingVIP;
            XMMAlloc.InvalidateAllIncludingVIP;
          end;
        end;

        bcEQ..bcLTE, bcEQ_i32..bcLTE_u64:
        begin
          gA := GPRAlloc.GetReg(bc.Args[0]);
          gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
          Emitter.CMP_Reg_Reg(gA, gB);

          excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
          gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);

          case code of
            bcEQ, bcEQ_i32..bcEQ_f64:   Emitter.SETcc(sete,  gDest);
            bcNE, bcNE_i32..bcNE_f64:   Emitter.SETcc(setne, gDest);
            bcLT, bcLT_i32..bcLT_f64:
              if IsUnsigned(arg_type) then Emitter.SETcc(setb,  gDest)
              else                         Emitter.SETcc(setl,  gDest);
            bcGT, bcGT_i32..bcGT_f64:
              if IsUnsigned(arg_type) then Emitter.SETcc(seta,  gDest)
              else                         Emitter.SETcc(setg,  gDest);
            bcLTE, bcLTE_i32..bcLTE_f64:
              if IsUnsigned(arg_type) then Emitter.SETcc(setbe, gDest)
              else                         Emitter.SETcc(setle, gDest);
            bcGTE, bcGTE_i32..bcGTE_f64:
              if IsUnsigned(arg_type) then Emitter.SETcc(setae, gDest)
              else                         Emitter.SETcc(setge, gDest);
          end;

          Emitter.MOVZX_Reg_Reg_u8(gDest);
          GPRAlloc.SetResult(gDest, bc.Args[2]);
        end;

        bcADD, bcADD_i32, bcADD_u32, bcADD_i64, bcADD_u64: begin
          if DestIsA(bc) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.ADD_Reg_Reg(gA, gB);
            GPRAlloc.SetResult(gA, bc.Args[2]);
          end else if DestIsB(bc) then begin
            gB := GPRAlloc.GetReg(bc.Args[1]);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gB));
            Emitter.ADD_Reg_Reg(gB, gA);
            GPRAlloc.SetResult(gB, bc.Args[2]);
          end else begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            gB    := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
            gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.ADD_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcSUB, bcSUB_i32, bcSUB_u32, bcSUB_i64, bcSUB_u64: begin
          if DestIsA(bc) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.SUB_Reg_Reg(gA, gB);
            GPRAlloc.SetResult(gA, bc.Args[2]);
          end else if DestIsB(bc) then begin
            // x := a - x: the result register is B's, so MOV dest,A would
            // clobber B first. Compute B - A in place, then negate.
            gB := GPRAlloc.GetReg(bc.Args[1]);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gB));
            Emitter.SUB_Reg_Reg(gB, gA);
            Emitter.NEG_Reg(gB);
            GPRAlloc.SetResult(gB, bc.Args[2]);
          end else begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            gB    := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
            gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.SUB_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcMUL, bcMUL_i32, bcMUL_u32, bcMUL_i64, bcMUL_u64: begin
          if DestIsA(bc) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.IMUL_Reg_Reg(gA, gB);
            GPRAlloc.SetResult(gA, bc.Args[2]);
          end else if DestIsB(bc) then begin
            gB := GPRAlloc.GetReg(bc.Args[1]);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gB));
            Emitter.IMUL_Reg_Reg(gB, gA);
            GPRAlloc.SetResult(gB, bc.Args[2]);
          end else begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            gB    := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
            gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.IMUL_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcDIV, bcDIV_i32, bcDIV_u32, bcDIV_i64, bcDIV_u64: begin
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          GPRAlloc.ForceEvict(rax);
          GPRAlloc.ForceEvict(rcx);
          GPRAlloc.ForceEvict(rdx);

          Emitter.Load_Int_Operand(bc.Args[0], rax);
          Emitter.Load_Int_Operand(bc.Args[1], rcx);
          if not IsSafeDivisor(bc.Args[1], MemBases[mpConst]) then
            EmitDivGuard(IsUnsigned(arg_type));
          if IsUnsigned(arg_type) then begin
            Emitter.XOR_Reg_Reg(rdx, rdx);
            Emitter.DIV_Reg(rcx);
          end else begin
            Emitter.CQO;
            Emitter.IDIV_Reg(rcx);
          end;
          GPRAlloc.SetResult(rax, bc.Args[2]);
        end;

        bcMOD, bcMOD_i32, bcMOD_u32, bcMOD_i64, bcMOD_u64: begin
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          GPRAlloc.ForceEvict(rax);
          GPRAlloc.ForceEvict(rcx);
          GPRAlloc.ForceEvict(rdx);

          Emitter.Load_Int_Operand(bc.Args[0], rax);
          Emitter.Load_Int_Operand(bc.Args[1], rcx);
          if not IsSafeDivisor(bc.Args[1], MemBases[mpConst]) then
            EmitDivGuard(IsUnsigned(arg_type));
          if IsUnsigned(arg_type) then begin
            Emitter.XOR_Reg_Reg(rdx, rdx);
            Emitter.DIV_Reg(rcx);
          end else begin
            Emitter.CQO;
            Emitter.IDIV_Reg(rcx);
          end;
          GPRAlloc.SetResult(rdx, bc.Args[2]);
        end;

        bcBND, bcBND_i32, bcBND_u32, bcBND_i64, bcBND_u64: begin
          if DestIsA(bc) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.AND_Reg_Reg(gA, gB);
            GPRAlloc.SetResult(gA, bc.Args[2]);
          end else if DestIsB(bc) then begin
            gB := GPRAlloc.GetReg(bc.Args[1]);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gB));
            Emitter.AND_Reg_Reg(gB, gA);
            GPRAlloc.SetResult(gB, bc.Args[2]);
          end else begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            gB    := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
            gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.AND_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcBOR, bcBOR_i32, bcBOR_u32, bcBOR_i64, bcBOR_u64: begin
          if DestIsA(bc) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.OR_Reg_Reg(gA, gB);
            GPRAlloc.SetResult(gA, bc.Args[2]);
          end else if DestIsB(bc) then begin
            gB := GPRAlloc.GetReg(bc.Args[1]);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gB));
            Emitter.OR_Reg_Reg(gB, gA);
            GPRAlloc.SetResult(gB, bc.Args[2]);
          end else begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            gB    := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
            gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.OR_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcXOR, bcXOR_i32, bcXOR_u32, bcXOR_i64, bcXOR_u64: begin
          if DestIsA(bc) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.XOR_Reg_Reg(gA, gB);
            GPRAlloc.SetResult(gA, bc.Args[2]);
          end else if DestIsB(bc) then begin
            gB := GPRAlloc.GetReg(bc.Args[1]);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gB));
            Emitter.XOR_Reg_Reg(gB, gA);
            GPRAlloc.SetResult(gB, bc.Args[2]);
          end else begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            gB    := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            excl  := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);
            gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.XOR_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcSHL, bcSHL_i32, bcSHL_u32, bcSHL_i64, bcSHL_u64,
        bcSHR, bcSHR_i32, bcSHR_u32, bcSHR_i64, bcSHR_u64,
        bcSAR, bcSAR_i32, bcSAR_u32, bcSAR_i64, bcSAR_u64: begin
          gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(rcx));
          // The mask only steers a fresh load: a value already cached in rcx
          // comes back as rcx, and loading the count would overwrite it
          // (p^ shl 1 computed 1 shl 1). Move it out of rcx first.
          if gA = rcx then
          begin
            GPRAlloc.ForceEvict(rcx);
            gA := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(rcx));
          end;

          // Load the count into CL before choosing the result register: when
          // the destination is the count (x := a shl x) the result register
          // is the count's, and MOV dest,A would clobber it first.
          // XXX look into - Load_Int_Op should be sufficient for all cases
          if bc.Args[1].Pos = mpConst then
          begin
            GPRAlloc.ForceEvict(rcx);
            Emitter.Load_Int_Operand(bc.Args[1], rcx)
          end
          else
          begin
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            if gB <> rcx then
            begin
              GPRAlloc.ForceEvict(rcx);
              Emitter.MOV_Reg_Reg(rcx,gB);
            end;
          end;

          gDest := GPRAlloc.GetResultReg(bc.Args[2], GPRAlloc.MaskOf(rcx) or GPRAlloc.MaskOf(gA));
          if gA <> gDest then Emitter.MOV_Reg_Reg(gDest, gA);

          if arg_type in [xtInt64, xtUInt64] then
            case code of
              bcSHL, bcSHL_i32, bcSHL_u32, bcSHL_i64, bcSHL_u64: Emitter.SHL_Reg_CL(gDest);
              bcSHR, bcSHR_i32, bcSHR_u32, bcSHR_i64, bcSHR_u64: Emitter.SHR_Reg_CL(gDest);
              bcSAR, bcSAR_i32, bcSAR_u32, bcSAR_i64, bcSAR_u64: Emitter.SAR_Reg_CL(gDest);
            end
          else
          begin
            // narrower operands shift at 32 bits, like the interpreter.
            // Its Sar on UInt16 treats bit 15 as the sign (FPC picks the
            // SmallInt overload), so sign-extend from it first.
            if code in [bcSAR, bcSAR_i32, bcSAR_u32, bcSAR_i64, bcSAR_u64] then
              case arg_type of
                xtUInt16: Emitter.Normalize_Int_Reg(gDest, xtInt16);
              end;
            case code of
              bcSHL, bcSHL_i32, bcSHL_u32, bcSHL_i64, bcSHL_u64: Emitter.SHL_Reg32_CL(gDest);
              bcSHR, bcSHR_i32, bcSHR_u32, bcSHR_i64, bcSHR_u64: Emitter.SHR_Reg32_CL(gDest);
              bcSAR, bcSAR_i32, bcSAR_u32, bcSAR_i64, bcSAR_u64: Emitter.SAR_Reg32_CL(gDest);
            end;
          end;
          GPRAlloc.SetResult(gDest, bc.Args[2]);
        end;

        bcINC_i32, bcINC_u32, bcINC_i64, bcINC_u64: begin
          gA := GPRAlloc.GetReg(bc.Args[0]);
          if (bc.Args[1].Pos in [mpImm, mpConst]) and
             ( ((bc.Args[1].Pos = mpImm) and (bc.Args[1].Data.i32 = 1)) or
               ((bc.Args[1].Pos = mpConst) and (PInt64(MemBases[mpConst]+bc.Args[1].Data.Addr)^ = 1)) ) then
            Emitter.INC_Reg(gA)
          else if bc.Args[1].Pos = mpImm then
            Emitter.ADD_Reg_Imm32(gA, bc.Args[1].Data.i32)
          else begin
            gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));
            Emitter.ADD_Reg_Reg(gA, gB);
          end;
          GPRAlloc.SetResult(gA, bc.Args[2]);
        end;

        bcFMA_i8, bcFMA_u8, bcFMA_i16, bcFMA_u16, bcFMA_i32, bcFMA_u32, bcFMA_i64, bcFMA_u64: begin
          gA := GPRAlloc.GetReg(bc.Args[2]);
          gB := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gA));

          excl := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);

          gDest := GPRAlloc.GetResultReg(bc.Args[3], excl);

          if bc.Args[1].Data.i32 in [1,2,4,8] then begin
            Emitter.LEA_Reg_Mem(gDest, gA, gB, bc.Args[1].Data.i32);
          end else if (gDest <> gA) and (gDest <> gB) then begin
            // compute straight into the destination: no fourth register
            Emitter.IMUL_Reg_Reg_Imm32(gDest, gB, bc.Args[1].Data.i32);
            Emitter.ADD_Reg_Reg(gDest, gA);
          end else begin
            gC := GPRAlloc.GetScratch(excl or GPRAlloc.MaskOf(gDest));

            Emitter.IMUL_Reg_Reg_Imm32(gC, gB, bc.Args[1].Data.i32);
            Emitter.ADD_Reg_Reg(gC, gA);
            Emitter.MOV_Reg_Reg(gDest, gC);

            GPRAlloc.ClearSlot(gC);
          end;

          GPRAlloc.SetResult(gDest, bc.Args[3]);
        end;

        bcUNIQUE_LIT:
        begin
          // The copy itself is left to the interpreter: when the string is
          // a constant, bail out at this instruction. The copy is an ordinary
          // string, so the next pass through the trace goes straight on.
          GPRAlloc.SpillAll;
          GPRAlloc.InvalidateAll;
          XMMAlloc.SpillAllDirty;
          XMMAlloc.InvalidateAll;

          Emitter.MOV_Reg_Mem_i64(rcx, rbx, bc.Args[0].Data.Addr);
          if bc.Args[1].Data.Arg <> 0 then
            Emitter.MOV_Reg_Mem_i64(rcx, rcx, 0);

          Emitter.TEST_Reg_Reg(rcx, rcx);
          loc := Emitter.Jcc_Rel32(je);
          // constant strings (Ref < 0) are the ones to copy
          Emitter.MOVSXD_Reg_Mem_i32(rdx, rcx, -XPR_STRREF_SIGN_OFF);
          Emitter.CMP_Reg_Imm32(rdx, 0);
          loc3 := Emitter.Jcc_Rel32(jge);

          Emitter.MOV_Reg_Imm32(rax, i + 1);
          loc2 := Emitter.JMP_Rel32;
          AddPatch(BailoutPatches, loc2, Count);

          tgt := Emitter.CurrentPosition;
          loc^  := PtrInt(tgt) - PtrInt(loc) - 4;
          loc3^ := PtrInt(tgt) - PtrInt(loc3) - 4;
        end;

        bcBCHK:
        begin
          // spill everything first
          GPRAlloc.SpillAll;
          GPRAlloc.InvalidateAll;
          XMMAlloc.SpillAllDirty;
          XMMAlloc.InvalidateAll;

          Emitter.MOV_Reg_Mem_i64(rcx, rbx, bc.Args[0].Data.Addr);

          Emitter.TEST_Reg_Reg(rcx, rcx);
          loc := Emitter.Jcc_Rel32(jne);

          Emitter.MOV_Reg_Imm32(rax, i + 1);
          loc2 := Emitter.JMP_Rel32;
          AddPatch(BailoutPatches, loc2, Count);

          tgt := Emitter.CurrentPosition;
          rel := PtrInt(tgt) - PtrInt(loc) - 4;
          loc^ := rel;

          Emitter.MOV_Reg_Mem_i64(rdx, rcx, -SizeOf(SizeInt));
          // Strings store their Length where arrays store High.
          if bc.Args[0].BaseType in XprStringTypes then
            Emitter.ADD_Reg_Imm32(rdx, -1);

          case BaseIntType(bc.Args[1].BaseType) of
            xtInt32:  Emitter.MOVSXD_Reg_Mem_i32(rax, rbx, bc.Args[1].Data.Addr);
            xtUInt32: Emitter.MOV_Reg_Mem_i32(rax, rbx, bc.Args[1].Data.Addr);  // zero-extend
            else      Emitter.MOV_Reg_Mem_i64(rax, rbx, bc.Args[1].Data.Addr);
          end;

          // Unsigned compare also rejects negative indexes (empty arrays are nil, so High >= 0).
          Emitter.CMP_Reg_Reg(rax, rdx);
          loc := Emitter.Jcc_Rel32(jbe);

          Emitter.MOV_Reg_Imm32(rax, i + 1);
          loc2 := Emitter.JMP_Rel32;
          AddPatch(BailoutPatches, loc2, Count);

          tgt := Emitter.CurrentPosition;
          rel := PtrInt(tgt) - PtrInt(loc) - 4;
          loc^ := rel;
        end;

        bcFMAD64_64, bcFMAD64_32, bcFMAD32_64, bcFMAD32_32: begin
          gA := GPRAlloc.GetReg(bc.Args[2]);
          gB := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gA));
          excl := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);

          gDest := GPRAlloc.GetScratch(excl);

          if bc.Args[1].Data.i32 in [1,2,4,8] then begin
            Emitter.LEA_Reg_Mem(gDest, gA, gB, bc.Args[1].Data.i32);
          end else begin
            gC := GPRAlloc.GetScratch(excl or GPRAlloc.MaskOf(gDest));

            Emitter.IMUL_Reg_Reg_Imm32(gC, gB, bc.Args[1].Data.i32);
            Emitter.LEA_Reg_Mem(gDest, gA, gC, 1);

            GPRAlloc.ClearSlot(gC);
          end;

          if bc.Args[3].BaseType in [xtSingle, xtDouble] then begin
            reg1 := XMMAlloc.Allocate;
            if bc.Args[3].BaseType = xtSingle then Emitter.MOVSS_XMM_Mem(reg1, gDest, 0)
            else                                   Emitter.MOVSD_XMM_Mem(reg1, gDest, 0);
            XMMAlloc.SetResult(reg1, bc.Args[3]);
            GPRAlloc.ClearSlot(gDest);
          end else begin
            case BaseJITType(bc.Args[3].BaseType) of
              xtInt8:   Emitter.MOVSX_Reg_Mem_i8(gDest, gDest, 0);
              xtInt16:  Emitter.MOVSX_Reg_Mem_i16(gDest, gDest, 0);
              xtInt32:  Emitter.MOVSXD_Reg_Mem_i32(gDest, gDest, 0);
              xtUInt8:  Emitter.MOVZX_Reg_Mem_i8(gDest, gDest, 0);
              xtUInt16: Emitter.MOVZX_Reg_Mem_i16(gDest, gDest, 0);
              xtUInt32: Emitter.MOV_Reg_Mem_i32(gDest, gDest, 0);
              else      Emitter.MOV_Reg_Mem_i64(gDest, gDest, 0);
            end;
            GPRAlloc.SetResult(gDest, bc.Args[3]);
          end;
        end;

        bcDREF, bcDREF32, bcDREF64: begin
          // Args[1] is an address typed as its pointee: load all 64 bits
          ptr_arg := bc.Args[1];
          ptr_arg.BaseType := xtInt64;
          gA    := GPRAlloc.GetReg(ptr_arg);
          gDest := GPRAlloc.GetResultReg(bc.Args[0], GPRAlloc.MaskOf(gA));
          case BaseJITType(bc.Args[0].BaseType) of
            xtInt8:   Emitter.MOVSX_Reg_Mem_i8(gDest, gA, 0);
            xtInt16:  Emitter.MOVSX_Reg_Mem_i16(gDest, gA, 0);
            xtInt32:  Emitter.MOVSXD_Reg_Mem_i32(gDest, gA, 0);
            xtUInt8:  Emitter.MOVZX_Reg_Mem_i8(gDest, gA, 0);
            xtUInt16: Emitter.MOVZX_Reg_Mem_i16(gDest, gA, 0);
            xtUInt32: Emitter.MOV_Reg_Mem_i32(gDest, gA, 0);
            else      Emitter.MOV_Reg_Mem_i64(gDest, gA, 0);
          end;
          GPRAlloc.SetResult(gDest, bc.Args[0]);
        end;

      //bcADDR:   PPointer(MEMBASE_0)^ := MEMBASE_1;
        bcADDR: begin
          gDest := GPRAlloc.GetScratch();
          // gDest := addr + rbx
          Emitter.MOV_Reg_Imm64(gDest, bc.Args[1].Data.Addr);
          Emitter.ADD_Reg_Reg(gDest, rbx);
          // spill: left := addr
          Emitter.MOV_Mem_Reg_i64(rbx, bc.Args[0].Data.Addr, gDest);
          // the destination is typed as the pointee; the register holds a pointer
          ptr_arg := bc.Args[0];
          ptr_arg.BaseType := xtInt64;
          GPRAlloc.SetResult(gDest, ptr_arg);
        end;

      else
        begin
          Exit(nil);
        end;
      end;
    end

    // =======================================================================
    // FLOAT INSTRUCTIONS
    // =======================================================================
    else if arg_type in [xtSingle, xtDouble] then
    begin
      case code of

        bcMOVF32_f32, bcMOVF64_f64: begin
          reg1 := XMMAlloc.GetReg(bc.Args[1]);
          XMMAlloc.SetResult(reg1, bc.Args[0]);
        end;

        bcSTOREF32_f32, bcSTOREF64_f64,
        bcSTOREF32_f64, bcSTOREF64_f32:
        begin
          // tricky, writing a piece to a memory that may be held in a regiester
          // we have to spill first
          if not(IsSafe_ArrayStore()) then
          begin
            GPRAlloc.SpillAll;
            XMMAlloc.SpillAllDirty;
          end;

          // only now can we write it
          ptr_arg   := bc.Args[0];
          val_arg   := bc.Args[1];
          val_type  := BaseJITType(val_arg.BaseType);
          dest_type := BaseJITType(ptr_arg.BaseType);
          ptr_arg.BaseType := xtInt64;

          gA := GPRAlloc.GetReg(ptr_arg);

          ptr_arg.BaseType := dest_type;
          reg1 := XMMAlloc.GetReg(val_arg);
          if val_type <> dest_type then begin
            //reg2 := XMMAlloc.Allocate;
            reg2 := XMMAlloc.GetFreeScratch(False, [reg1]);
            if dest_type = xtSingle then Emitter.CVTSD2SS_XMM_XMM(reg2, reg1)
            else                         Emitter.CVTSS2SD_XMM_XMM(reg2, reg1);
            Emitter.Store_Float_Result_To_Addr(ptr_arg, reg2, gA);
          end else
            Emitter.Store_Float_Result_To_Addr(ptr_arg, reg1, gA);

          // followed by full register invalidation
          if not(IsSafe_ArrayStore()) then
          begin
            GPRAlloc.InvalidateAllIncludingVIP;
            XMMAlloc.InvalidateAllIncludingVIP;
          end;
        end;

        bcSTORE, // float := small ints
        bcSTOREF32_i32, bcSTOREF32_u32, bcSTOREF32_i64, bcSTOREF32_u64,
        bcSTOREF64_i32, bcSTOREF64_u32, bcSTOREF64_i64, bcSTOREF64_u64:
        begin
          // tricky, writing a piece to a memory that may be held in a regiester
          // we have to spill first
          if not(IsSafe_ArrayStore()) then
          begin
            GPRAlloc.SpillAll;
            XMMAlloc.SpillAllDirty;
          end;

          // only now can we write it
          ptr_arg   := bc.Args[0];
          val_arg   := bc.Args[1];
          dest_type := BaseJITType(ptr_arg.BaseType);

          ptr_arg.BaseType := xtInt64;
          gA := GPRAlloc.GetReg(ptr_arg);
          gB := GPRAlloc.GetReg(val_arg, GPRAlloc.MaskOf(gA));

          ptr_arg.BaseType := dest_type;
          reg1 := XMMAlloc.Allocate;
          if BaseJITType(val_arg.BaseType) = xtUInt64 then
          begin
            gC    := GPRAlloc.GetScratch(GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB));
            gDest := GPRAlloc.GetScratch(GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB) or GPRAlloc.MaskOf(gC));
            Emitter.CVTU64_XMM_Reg(reg1, gB, gC, gDest, dest_type = xtSingle);
          end
          else if dest_type = xtSingle then Emitter.CVTSI2SS_XMM_Reg64(reg1, gB)
          else                              Emitter.CVTSI2SD_XMM_Reg(reg1, gB);
          Emitter.Store_Float_Result_To_Addr(ptr_arg, reg1, gA);

          // followed by full register invalidation
          if not(IsSafe_ArrayStore()) then
          begin
            GPRAlloc.InvalidateAllIncludingVIP;
            XMMAlloc.InvalidateAllIncludingVIP;
          end;
        end;

        bcMOVF32_f64, bcMOVF64_f32: begin
          reg1 := XMMAlloc.GetReg(bc.Args[1]);
          //reg2 := XMMAlloc.Allocate;
          reg2 := XMMAlloc.GetFreeScratch(False, [reg1]);
          if BaseJITType(bc.Args[0].BaseType) = xtSingle then
            Emitter.CVTSD2SS_XMM_XMM(reg2, reg1)
          else
            Emitter.CVTSS2SD_XMM_XMM(reg2, reg1);
          XMMAlloc.SetResult(reg2, bc.Args[0]);
        end;

        bcMOV, // Mixed F := small int
        bcMOVF32_i32, bcMOVF32_u32, bcMOVF32_i64, bcMOVF32_u64,
        bcMOVF64_i32, bcMOVF64_u32, bcMOVF64_i64, bcMOVF64_u64: begin
          gA := GPRAlloc.GetReg(bc.Args[1]);
          reg1 := XMMAlloc.Allocate;
          if BaseJITType(bc.Args[1].BaseType) = xtUInt64 then
          begin
            gB := GPRAlloc.GetScratch(GPRAlloc.MaskOf(gA));
            gC := GPRAlloc.GetScratch(GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB));
            Emitter.CVTU64_XMM_Reg(reg1, gA, gB, gC, arg_type = xtSingle);
          end
          else if arg_type = xtSingle then Emitter.CVTSI2SS_XMM_Reg64(reg1, gA)
          else                             Emitter.CVTSI2SD_XMM_Reg(reg1, gA);
          XMMAlloc.SetResult(reg1, bc.Args[0]);
        end;

        bcEQ..bcLTE, bcEQ_f32..bcLTE_f64:
        begin
          reg1 := XMMAlloc.GetReg(bc.Args[0]);
          reg2 := XMMAlloc.GetReg(bc.Args[1], [reg1]);

          // An unordered compare (NaN) sets ZF, PF and CF. seta/setae are
          // False then, so < and <= swap the operands and use those; = and
          // <> also test PF.
          if code in [bcLT, bcLT_f32, bcLT_f64, bcLTE, bcLTE_f32, bcLTE_f64] then
          begin
            if arg_type = xtSingle then Emitter.UCOMISS_XMM_XMM(reg2, reg1)
            else                        Emitter.UCOMISD_XMM_XMM(reg2, reg1);
          end else
          begin
            if arg_type = xtSingle then Emitter.UCOMISS_XMM_XMM(reg1, reg2)
            else                        Emitter.UCOMISD_XMM_XMM(reg1, reg2);
          end;

          gDest := GPRAlloc.GetResultReg(bc.Args[2], 0);

          case code of
            bcEQ, bcEQ_f32, bcEQ_f64, bcNE, bcNE_f32, bcNE_f64:
            begin
              gC := GPRAlloc.GetScratch(GPRAlloc.MaskOf(gDest));
              if code in [bcEQ, bcEQ_f32, bcEQ_f64] then
              begin
                Emitter.SETcc(sete,  gDest);
                Emitter.SETcc(setnp, gC);
                Emitter.MOVZX_Reg_Reg_u8(gDest);
                Emitter.MOVZX_Reg_Reg_u8(gC);
                Emitter.AND_Reg_Reg(gDest, gC);
              end else
              begin
                Emitter.SETcc(setne, gDest);
                Emitter.SETcc(setp,  gC);
                Emitter.MOVZX_Reg_Reg_u8(gDest);
                Emitter.MOVZX_Reg_Reg_u8(gC);
                Emitter.OR_Reg_Reg(gDest, gC);
              end;
            end;
            bcLT, bcLT_f32, bcLT_f64:    Emitter.SETcc(seta,  gDest);
            bcGT, bcGT_f32, bcGT_f64:    Emitter.SETcc(seta,  gDest);
            bcLTE, bcLTE_f32, bcLTE_f64: Emitter.SETcc(setae, gDest);
            bcGTE, bcGTE_f32, bcGTE_f64: Emitter.SETcc(setae, gDest);
          end;
          Emitter.MOVZX_Reg_Reg_u8(gDest);
          GPRAlloc.SetResult(gDest, bc.Args[2]);
        end;

        bcADD, bcSUB, bcMUL, bcDIV,
        bcADD_f32, bcADD_f64, bcSUB_f32, bcSUB_f64,
        bcMUL_f32, bcMUL_f64, bcDIV_f32, bcDIV_f64: begin
          reg1 := XMMAlloc.GetReg(bc.Args[0]);
          reg2 := XMMAlloc.GetReg(bc.Args[1], [reg1]);

          if (bc.Args[0].Pos = mpLocal) and
             (bc.Args[0].Data.Addr <> bc.Args[2].Data.Addr) then begin
            reg3 := XMMAlloc.GetFreeScratch(False, [reg1, reg2]);
            if arg_type = xtSingle then Emitter.MOVSS_XMM_XMM(reg3, reg1)
            else                        Emitter.MOVSD_XMM_XMM(reg3, reg1);
            reg1 := reg3;
          end;
          case code of
            bcADD, bcADD_f32, bcADD_f64: Emitter.ADDSX_XMM_XMM(reg1, reg2, arg_type);
            bcSUB, bcSUB_f32, bcSUB_f64: Emitter.SUBSX_XMM_XMM(reg1, reg2, arg_type);
            bcMUL, bcMUL_f32, bcMUL_f64: Emitter.MULSX_XMM_XMM(reg1, reg2, arg_type);
            bcDIV, bcDIV_f32, bcDIV_f64: Emitter.DIVSX_XMM_XMM(reg1, reg2, arg_type);
          end;
          XMMAlloc.SetResult(reg1, bc.Args[2]);
          XMMAlloc.ClearAllConst;
        end;

        bcDREF32, bcDREF64:
        begin
          ptr_arg := bc.Args[1];
          ptr_arg.BaseType := xtInt64;
          gA := GPRAlloc.GetReg(ptr_arg);
          reg1 := XMMAlloc.Allocate;
          if code = bcDREF32 then Emitter.MOVSS_XMM_Mem(reg1, gA, 0)
          else                    Emitter.MOVSD_XMM_Mem(reg1, gA, 0);
          XMMAlloc.SetResult(reg1, bc.Args[0]);
        end;

        bcADDR: begin
          gDest := GPRAlloc.GetScratch(0);
          Emitter.MOV_Reg_Imm64(gDest, bc.Args[1].Data.Addr);
          Emitter.ADD_Reg_Reg(gDest, rbx);
          Emitter.MOV_Mem_Reg_i64(rbx, bc.Args[0].Data.Addr, gDest);
          // the destination is typed as the pointee; the register holds a pointer
          ptr_arg := bc.Args[0];
          ptr_arg.BaseType := xtInt64;
          GPRAlloc.SetResult(gDest, ptr_arg);
        end;

      else
        begin
          Exit(nil);
        end;
      end;
    end
    else begin
      Exit(nil);
    end;

    if standIns > 0 then
      StoreGlobal();
  end;

  // Write back what the fall-through path left in registers. This must come
  // before SuccessLabel: a JZ/JNZ/RELJMP that exits the block has already
  // spilled its own state, and its registers hold other values than the
  // fall-through path's, so spilling the fall-through's slots on that path
  // would store garbage (e.g. a compare result) into the variables.
  GPRAlloc.SpillAll;
  XMMAlloc.SpillAllDirty;

  // regular JZ/RELJMP successful cases land here
  SuccessLabel := Emitter.CurrentPosition;
  Emitter.XOR_Reg_Reg(rax, rax);     // return 0, AFTER spill (spill uses rax)

  // All bailout JMPs converge here
  Labels[Count] := Emitter.CurrentPosition;
  for patch in BailoutPatches do
  begin
    tgt := Labels[Count];
    rel := PtrInt(tgt) - PtrInt(patch.PatchLocation) - 4;
    patch.PatchLocation^ := rel;
  end;

  Emitter.Epilogue;   // now safe: no pop rax, just add rsp, 8 + ret

  // Case jump tables: each slot jumps straight to where its RELJMP goes
  for j := 0 to High(CaseTables) do
  begin
    // the targets first: an exit is code of its own (see JumpTarget)
    i := CaseTables[j].At;
    SetLength(CaseTargets, Int32((CodeList+i)^.Args[2].Data.Arg));
    for k := 0 to Int32((CodeList+i)^.Args[2].Data.Arg) - 1 do
    begin
      slot := i + 1 + k;
      if (slot >= Count) or ((CodeList+slot)^.Code <> bcRELJMP) then
      begin
        JitFailAt := i;
        Exit(nil);
      end;
      slot := slot + (CodeList+slot)^.Args[0].Data.i32 + 1;
      if slot < 0 then
      begin
        JitFailAt := i;
        Exit(nil);
      end;
      CaseTargets[k] := JumpTarget(slot);
    end;
    while (PtrUInt(Emitter.CurrentPosition) and 3) <> 0 do
      Emitter.NOP;
    tbl := Emitter.CurrentPosition;
    CaseTables[j].Lea^ := Int32(PtrInt(tbl) - PtrInt(CaseTables[j].Lea) - 4);
    for k := 0 to High(CaseTargets) do
    begin
      tgt := CaseTargets[k];
      Emitter.WriteBytes([0, 0, 0, 0]);
      PInt32(Emitter.CurrentPosition - 4)^ := Int32(PtrInt(tgt) - PtrInt(tbl));
    end;
  end;

  // Regular patches — use SuccessLabel when exiting the block
  for j := 0 to High(Patches) do begin
    patch := Patches[j];
    if patch.TargetBCIndex < 0 then begin
      JitFailAt := patch.AtBCIndex;
      Exit(nil);
    end;
    tgt  := JumpTarget(patch.TargetBCIndex);
    jend := PByte(patch.PatchLocation) + 4;
    rel  := PtrInt(tgt) - PtrInt(jend);
    patch.PatchLocation^ := Int32(rel);
  end;

  TotalSize := Emitter.CurrentPosition - ExecMem;
  KeepCode(TotalSize);
  if hasCalls then
    Self.JitHasCalls := True;
  Result := ExecMem;
end;
