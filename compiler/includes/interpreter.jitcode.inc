{$I interpreter.jitcode_emitjit.inc}

const
  MIN_JIT_OPCODE_COUNT = 2;

// A native body's code is done: the passes skip it, to its RET_RAISE
// (see CompileNativeBodies).
function NativeBodyEnd(const Instr: TBytecodeInstruction): Int32; inline;
begin
  if (Instr.Code = bcNEWFRAME) and (Instr.Args[2].Pos = mpImm) then
    Result := Instr.Args[2].Data.Addr
  else
    Result := -1;
end;


//----------------------------------------------------------------------------
// The memory for the JIT's code. The blocks lie one after another in large
// chunks: with a mapping (so a page) each, thousands of small blocks would
// all start in the same few lines of the instruction cache. A chunk can be
// written until SealCode, and executed after it.
//----------------------------------------------------------------------------
const
  CODE_CHUNK_SIZE = 1024 * 1024;

// Room for a block of up to MaxSize bytes. The room is taken when KeepCode
// says how much of it was used, a block that is given up needs nothing.
function TInterpreter.NewCode(MaxSize: SizeInt): Pointer;
var
  n: Int32;
  size: SizeInt;
begin
  n := High(CodeChunks);
  if (n < 0) or (CodeChunks[n].Size - CodeChunks[n].Used < MaxSize) then
  begin
    size := Max(CODE_CHUNK_SIZE, MaxSize);
    Result := AllocateExecutableMemory(size);
    if Result = nil then Exit;
    Inc(n);
    SetLength(CodeChunks, n + 1);
    CodeChunks[n].Base := Result;
    CodeChunks[n].Size := size;
    CodeChunks[n].Used := 0;
  end;
  Result := CodeChunks[n].Base + CodeChunks[n].Used;
end;

procedure TInterpreter.KeepCode(CodeSize: SizeInt);
begin
  with CodeChunks[High(CodeChunks)] do
    Used := Min((Used + CodeSize + 15) and not SizeInt(15), Size);
end;

procedure TInterpreter.SealCode();
var n: Int32;
begin
  for n := 0 to High(CodeChunks) do
    SetMemoryExecutable(CodeChunks[n].Base, CodeChunks[n].Size);
end;

// Around building the JIT: what it leaves on the heap belongs to the code, not
// to the script (see TExpress.Run). What only the build needs goes.
procedure TInterpreter.BeginJIT();
begin
  JitHeapUsed := -SizeInt(GetFPCHeapStatus().CurrHeapUsed);
end;

procedure TInterpreter.EndJIT();
begin
  NativeCallOK := nil;
  FnIndex    := nil;
  GlobalSlot := nil;
  HostCall   := nil;
  TryNode    := nil;
  TryNodes   := nil;
  ForceHost  := nil;
  AliasOf    := nil;
  Aliases    := nil;
  JitHeapUsed := JitHeapUsed + SizeInt(GetFPCHeapStatus().CurrHeapUsed);
end;

procedure TInterpreter.FreeJIT(var BC: TBytecode);
var i: Int32;
begin
  for i := 0 to BC.Code.High do
    if BC.Code.Data[i].Code in [bcSUPER, bcJIT] then
      BC.Code.Data[i].Args[4].Data.Addr := 0;
  {$IFNDEF EXPRESS}
  if not IsThread then
  begin
    RetractFaults();
    for i := 0 to High(JitOps) do
      FreeMem(JitOps[i]);
    JitOps     := nil;
    JitOpCount := 0;
    JitOpsKept := 0;
  end;
  {$ENDIF}
  for i := 0 to High(CodeChunks) do
    FreeExecutableMemory(CodeChunks[i].Base, 0);
  CodeChunks := nil;
  JitEntries := nil;
end;

//----------------------------------------------------------------------------
// Opcodes/bytecodes that can be merged into a single super-instruction block.
// None of these may rely on methods that cannot be inlined.
//----------------------------------------------------------------------------
function CanJITSuper(Arg: TBytecodeInstruction): Boolean;
var
  code: Int32;
  isBinary, isSlowBinary: Boolean;
begin
  // We are gonna limit this to PURE local variables. mpImm is irrelevant here, not actual
  // variable data stored in there, just possible "extra" stuff for example for FMA
  for code := 0 to Arg.nArgs - 1 do
    if not (Arg.Args[code].Pos in [mpLocal, mpConst, mpImm]) then
      Exit(False);

  for code := 2 to Arg.nArgs - 1 do
    if not (Arg.Args[code].Pos in [mpLocal, mpImm]) then
      Exit(False);

  // The templates take a frame offset as unsigned. It is negative where the
  // base of a static array from 5, say, lies before the frame.
  for code := 0 to Arg.nArgs - 1 do
    if (Arg.Args[code].Pos = mpLocal) and (Arg.Args[code].Data.Addr < 0) then
      Exit(False);

  code := Ord(Arg.Code);
  
  // Typed binary math
  isBinary     := InRange(code, Ord(bcADD_i32), Ord(bcSAR_u64));
  
  // Generic math
  isSlowBinary := Arg.Code in [bcADD..bcSAR];

  Result := isBinary and (not isSlowBinary);
  Result := Result or InRange(code, Ord(bcMOV8  ), Ord(bcMOVF64_f64  ));
  // generic bcSTORE has no super snippet (lbSTORE is an empty label), so only
  // the typed stores qualify
  Result := Result or InRange(code, Ord(bcSTORE8), Ord(bcSTOREF64_f64));
  Result := Result or (InRange(code, Ord(bcADDR), Ord(bcFMA_u64)));

  // uspecified deref uses Move-function, so that's a no-go
  Result := Result and (Arg.Code <> bcDREF);
  
  // power and modulo for floats use external math functions, a no-go
  Result := Result and not((Arg.Code in [bcPOW, bcMOD]) and (Arg.Args[2].BaseType in XprFloatTypes));
  Result := Result and not(Arg.Code in [bcPOW_f32, bcPOW_f64, bcMOD_f32, bcMOD_f64]);

  {$IFDEF CPU32}
  if Result and (isBinary or isSlowBinary) and (Arg.Args[2].BaseType in XprOrdinalTypes)
     and (XprTypeSize[Arg.Args[0].BaseType] > SizeOf(SizeInt)) then
    Result := False;
  // these check for -1 first (see Div32)
  if Arg.Code in [bcDIV_i32, bcMOD_i32] then
    Result := False;
  {$ENDIF}
end;

function CanJIT_x86_64(Arg: TBytecodeInstruction; AllowJumps: Boolean): Boolean;
var
  code: Int32;
  isBinary, isSlowBinary: Boolean;
begin
  if Arg.Code = bcUNIQUE_LIT then
    Exit(XprStrLayoutOK and (Arg.Args[0].Pos = mpLocal) and (Arg.Args[1].Pos = mpImm));

  if Arg.Code = bcBCHK then
  begin
    Result := (Arg.Args[0].Pos = mpLocal) and (Arg.Args[1].Pos = mpLocal) and
              (BaseIntType(Arg.Args[1].BaseType) in [xtInt32, xtInt64, xtUInt32, xtUInt64]);
    Exit;
  end;

  // DEFENSIVE JIT SANDBOXING, no globals, no externals, nothing special.
  for code := 0 to Arg.nArgs - 1 do
    if not (Arg.Args[code].Pos in [mpLocal, mpConst, mpImm]) then
      Exit(False);

  case Arg.Code of
    bcJNIL:
      Exit(AllowJumps and (Arg.Args[0].Pos = mpLocal));
    bcFILL:
      Exit((Arg.Args[0].Pos = mpLocal) and InRange(Arg.Args[1].Data.Addr, 1, High(Int32)));
    {$IFNDEF EXPRESS} // these call the host (see JitIncRef)
    bcINCLOCK, bcDECLOCK:
      Exit((Arg.Args[0].Pos = mpLocal) and (Arg.Args[0].BaseType in XprRefcountedTypes));
    bcREFCNT:
      Exit((Arg.Args[0].Pos = mpLocal) and (Arg.Args[1].Pos in [mpLocal, mpConst]) and
           (Arg.Args[0].BaseType in XprRefcountedTypes));
    {$ENDIF}
  end;

  code := Ord(Arg.Code);
  
  // Typed binary math
  isBinary     := InRange(code, Ord(bcADD_i32), Ord(bcSAR_u64));
  
  // Generic math
  isSlowBinary := Arg.Code in [bcADD..bcSAR];

  Result := isBinary or isSlowBinary;
  Result := Result or (Arg.Code = bcMOV)   or InRange(code, Ord(bcMOV8  ), Ord(bcMOVF64_f64  ));
  Result := Result or (Arg.Code = bcSTORE) or InRange(code, Ord(bcSTORE8), Ord(bcSTOREF64_f64));
  Result := Result or (InRange(code, Ord(bcADDR), Ord(bcFMA_u64)));

  // uspecified deref uses Move-function, so that's a no-go
  // a record copied into a local (see EmitJITBlock), up to 64 bytes
  if (Arg.Code = bcDREF) and not(Arg.Args[2].Data.Addr in [1,2,4,8]) and
     not ((Arg.Args[0].Pos = mpLocal) and InRange(Arg.Args[2].Data.Addr, 1, 64)) then
     Exit(False);
  
  // power and modulo for floats use external math functions, a no-go
  Result := Result and not((Arg.Code in [bcPOW, bcMOD]) and (Arg.Args[2].BaseType in XprFloatTypes));
  Result := Result and not(Arg.Code in [bcPOW_f32, bcPOW_f64, bcMOD_f32, bcMOD_f64]);

  // branching; a RET inside a trace exits the block (see EmitJITBlock), so
  // a function with early returns can still be one whole-body trace
  if AllowJumps then
    Result := Result or (Arg.Code = bcJZ) or (Arg.Code = bcJNZ)
                     or (Arg.Code = bcRELJMP) or (Arg.Code = bcRET);

  // a case jump table (an indirect jump), its low end and slot count must
  // fit an imm32
  if AllowJumps and (Arg.Code in [bcJTABLE, bcJTABLE32]) then
    Result := (Arg.Args[0].Pos in [mpLocal, mpConst]) and
              (Arg.Args[1].Data.Arg > Low(Int32)) and (Arg.Args[1].Data.Arg < High(Int32)) and
              (Arg.Args[2].Data.Arg > 0) and (Arg.Args[2].Data.Arg < High(Int32));
end;

//----------------------------------------------------------------------------
// Copies exactly Count opcode native-code blocks into a fresh executable
// allocation and appends a RET.
// TotalSize returns the number of bytes written.
//----------------------------------------------------------------------------
function TInterpreter.EmitCodeBlock(CodeList: PBytecodeInstruction;
                                    Translation: TTranslateArray;
                                    Count: Int32;
                                var TotalSize: SizeInt): Pointer;
const
  // Sentinels baked into JIT template bodies via JITBASE_N defines.
  // < $80000000: safe as sign-extended imm32 on x86-64.
  // Distinct from each other and from any realistic frame offset.
  JIT_SENTINEL: array[0..3] of UInt32 = (JIT_OFF0, JIT_OFF1, JIT_OFF2, JIT_OFF3);

  JIT_CONST_SENTINEL: array[0..1] of UInt32 = (JIT_CONST0, JIT_CONST1);

var
  offset  : NativeUInt;
  dataPtrs: array of record start_, stop_: Pointer; end;
  j       : Integer;
  code    : EBytecode;
  ExecMem : Pointer;
  RetInstructionSize: Byte;
  raw: TByteArray; k: Int32;

  procedure PatchSentinels(Block: PByte; Size: NativeUInt; const Instr: TBytecodeInstruction;
                           const Sentinels: array of UInt32);
  var
    p: PByte;
    v, patched: UInt32;
    s: Integer;
  begin
    if Size < SizeOf(UInt32) then Exit;
    p := Block;
    while NativeUInt(p) <= NativeUInt(Block) + Size - SizeOf(UInt32) do
    begin
      Move(p^, v, SizeOf(UInt32));
      for s := 0 to High(Sentinels) do
        // 32-bit moves 8 bytes in two halves: the second is 4 past the sentinel
        if (v = Sentinels[s]) {$IFDEF CPU32}or (v = Sentinels[s] + 4){$ENDIF} then
        begin
          patched := UInt32(Instr.Args[s].Data.Addr) + (v - Sentinels[s]);
          Move(patched, p^, SizeOf(UInt32));
          Break;
        end
        {$IFDEF CPU32}
        // FPC may add the sentinel by subtracting its negative (at -O1)
        else if v = UInt32(-Int64(Sentinels[s])) then
        begin
          patched := UInt32(-Int64(Instr.Args[s].Data.Addr));
          Move(patched, p^, SizeOf(UInt32));
          Break;
        end
        {$ENDIF};
      Inc(p);
    end;
  end;

var
  SnipSize: NativeUInt;
  IsArg0Const, IsArg1Const: Boolean;
  Entry: TTranslateArray;
  Instr: TBytecodeInstruction;
begin
  {$IFDEF CPUAARCH64}
  RetInstructionSize := 4;
  {$ELSE}
  RetInstructionSize := 1;
  {$ENDIF}

  // 1) Build (start, stop) table and total size
  SetLength(dataPtrs, Count);
  TotalSize := RetInstructionSize;
  for j := 0 to Count - 1 do
  begin
    Instr := (CodeList + j)^;
    code  := Instr.Code;

    IsArg0Const := Instr.Args[0].Pos = mpConst;
    IsArg1Const := Instr.Args[1].Pos = mpConst;

    if (not IsArg0Const) and (not IsArg1Const) then
      Entry := JumpTable
    else if (not IsArg0Const) and IsArg1Const then
      Entry := JumpTable_LC
    else if IsArg0Const and (not IsArg1Const) then
      Entry := JumpTable_CL
    else
      Exit(nil);

    dataPtrs[j].start_ := Pointer(Entry[code]);
    dataPtrs[j].stop_  := Pointer(Entry[EBytecode(Ord(code) + 1)]);
    Inc(TotalSize, NativeUInt(dataPtrs[j].stop_) - NativeUInt(dataPtrs[j].start_));
  end;

  // 2) Allocate writable memory
  ExecMem := NewCode(TotalSize);
  if ExecMem = nil then
  begin
    {$IFDEF VERBOSE}
    WriteLn('EmitCodeBlock: SUPER allocation has failed');
    {$ENDIF}
    Exit(nil);
  end;

  // 3) Copy each snippet then immediately patch its sentinels
  offset := 0;
  for j := 0 to Count - 1 do
  begin
    SnipSize := NativeUInt(dataPtrs[j].stop_) - NativeUInt(dataPtrs[j].start_);

    Move(dataPtrs[j].start_^, Pointer(NativeUInt(ExecMem) + offset)^, SnipSize);

    PatchSentinels(PByte(NativeUInt(ExecMem) + offset), SnipSize, (CodeList + j)^, JIT_SENTINEL);
    PatchSentinels(PByte(NativeUInt(ExecMem) + offset), SnipSize, (CodeList + j)^, JIT_CONST_SENTINEL);

    {$IFDEF VERBOSE_EX}
    code := (CodeList + j)^.Code;
    SetLength(raw, SnipSize);
    Move(Pointer(NativeUInt(ExecMem) + offset)^, raw[0], SnipSize);
    Write('Copy+Patch: ', code, ' = (');
    for k := 0 to Length(raw) - 1 do Write(IntToHex(raw[k], 2), '');
    WriteLn(')');
    {$ENDIF}

    Inc(offset, SnipSize);
  end;

  // 4) Append final RET
  {$IFDEF CPUAARCH64}
  PDWord(NativeUInt(ExecMem) + offset)^ := $D65F03C0;
  {$ELSE}
  PByte(NativeUInt(ExecMem) + offset)^  := $C3;
  {$ENDIF}
  Inc(offset, RetInstructionSize);

  // 5) It becomes executable with the others (see SealCode)
  KeepCode(offset);
  Result := ExecMem;
end;

procedure TInterpreter.GenerateSuperInstructions(var BC: TBytecode; Translation: TTranslateArray);
var
  i, k, n, h: Int32;
  total: SizeInt;
  execMem: Pointer;
  boundries: array of Boolean;

  procedure AddBoundary(at: PtrInt);
  begin
    if (at >= 0) and (at < Length(boundries)) then boundries[at] := True;
  end;

  function isBoundary(test: Int32): Boolean;
  begin
    Result := (test < Length(boundries)) and boundries[test];
  end;

begin
  // IMPORTANT, PRECOMUTE ALL LANDINGSITES FOR EXISTING RELJMP
  // MARK THEM SO THAT WE NEVER CROSS A BASIC BLOCK
  SetLength(boundries, BC.Code.Size);
  for i:=0 to High(boundries) do boundries[i] := False;
  for i:=0 to BC.Code.High do
    if BC.Code.Data[i].Code = bcRELJMP then
      AddBoundary(i+BC.Code.Data[i].Args[0].Data.Arg)
    else if BC.Code.Data[i].Code in [bcJZ, bcJNZ] then
      AddBoundary(i+BC.Code.Data[i].Args[1].Data.Arg);

  i := 0;
  while i <= BC.Code.High do
  begin
    if NativeBodyEnd(BC.Code.Data[i]) >= 0 then
    begin
      i := NativeBodyEnd(BC.Code.Data[i]);
      Continue;
    end;

    if CanJITSuper(BC.Code.Data[i]) and (BC.Settings.Data[i].JIT in [1, 2, 3]) then
    begin
      n := i;

      // Find how many eligible opcodes follow
      while (i <= BC.Code.High) and CanJITSuper(BC.Code.Data[i]) and
            (BC.Settings.Data[i].JIT in [1, 2, 3]) do
      begin
        if isBoundary(i) then
        begin
          Inc(i);
          Break;
        end;
        Inc(i);
      end;

      // Only generate a super-instruction if 2 or more instructions can be merged
      if (i - n >= 1) then
      begin
        execMem := EmitCodeBlock(@BC.Code.Data[n], Translation, i - n, total);
        if execMem = nil then
        begin
          {$IFDEF VERBOSE}WriteLn('BAILED ON: ', n, ' -> ', i-1);{$ENDIF}
          continue;
        end;
        {$IFDEF VERBOSE}WriteLn('SUPER INSTRCTIONS FROM: ', n, ' -> ', i-1);{$ENDIF}
        BC.Code.Data[n].Code              := bcSUPER;
        BC.Code.Data[n].Args[4].Data.Addr := NativeInt(execMem);
        BC.Code.Data[n].nArgs             := 4;
        // We sneak a trace start marker into the pre bcJZ if there is one
        // This is used for hotloop promotation test.
        if BC.Code.Data[i].Code = bcJZ then
          BC.Code.Data[i].Args[4].Data.Addr := n;
      end;
    end else
      Inc(i);
  end;
end;

// The compiler's own helpers follow the program: compiled when any of it is,
// so a program that never asks for the JIT does not pay for building it.
procedure TInterpreter.ResolveAutoJIT(var BC: TBytecode);
var
  i: Int32;
  level: Int8;
begin
  level := 0;
  for i := 0 to BC.Settings.High do
    if BC.Settings.Data[i].JIT in [2, 3] then
    begin
      level := 2;
      Break;
    end;
  for i := 0 to BC.Settings.High do
    if BC.Settings.Data[i].JIT = JIT_AUTO then
      BC.Settings.Data[i].JIT := level;
end;

//----------------------------------------------------------------------------
// Globals in compiled code. A block keeps locals in registers, by their place
// in the frame. A global can change under it by any call or pointer, so it is
// loaded anew by each instruction that reads it, and written at once. The
// instruction itself then works on a stand-in local (LoadGlobals and
// StoreGlobal in EmitJITBlock), and the frames of the functions that need
// them get room for those here.
//   GlobalSlot[i] = the stand-ins' place in the frame of instruction i
//   0: none, as in top level code. There the globals are the locals, and one
//      variable would be known under two names.
//----------------------------------------------------------------------------
procedure TInterpreter.FindGlobalSlots(var BC: TBytecode);
var
  i, k, frame: Int32;
begin
  SetLength(GlobalSlot, BC.Code.Size);
  frame := -1;
  for i := 0 to BC.Code.High do
  begin
    GlobalSlot[i] := 0;
    case BC.Code.Data[i].Code of
      bcNEWFRAME:  frame := i;
      bcRET_RAISE: frame := -1;
      else
        if (frame >= 0) and (BC.Settings.Data[i].JIT in [2, 3]) and
           HasGlobals(BC.Code.Data[i]) and GlobalsReplaceable(BC.Code.Data[i]) then
          GlobalSlot[i] := (BC.Code.Data[frame].Args[0].Data.Addr + 7) and not 7;
    end;
  end;

  // the frames grow only now: all of a function's instructions share the room
  frame := -1;
  k := 0;
  for i := 0 to BC.Code.High do
    if BC.Code.Data[i].Code = bcNEWFRAME then
      frame := i
    else if (GlobalSlot[i] > 0) and (frame <> k) then
    begin
      BC.Code.Data[frame].Args[0].Data.Addr := GlobalSlot[i] + MAX_GLOBAL_OPERANDS * SizeOf(Pointer);
      k := frame;
    end;
end;

//----------------------------------------------------------------------------
// Native routines (bcINVOKEX) that compiled code calls itself: the ones
// XprIsJITCallable knows, when the pushes of the arguments and the call can
// be compiled as one group. The pushes then emit nothing, and the call reads
// the operands of its pushes (see EmitHostCall). For that nothing between
// the first push and the call may jump, be jumped to, bail out, or change
// what a push refers to. A call whose result is another's argument is a
// group inside a group.
//   HostCall[push] = index of the call + 1
//   HostCall[call] = -(index of its first push + 1)
//   0: not in a group, left to the interpreter
//----------------------------------------------------------------------------
const
  HOST_CALL_MAX_ARGS = 8;   // the result slot included
  HOST_CALL_MAX_SPAN = 64;  // instructions searched back for the pushes

procedure TInterpreter.FindHostCalls(var BC: TBytecode);
var
  i, j, m, a, n, need: Int32;
  IsTarget: array of Boolean;
  Pushes: array[0..HOST_CALL_MAX_ARGS-1] of Int32;
  instr: PBytecodeInstruction;
  ok, inner: Boolean;

  procedure Mark(t: PtrInt);
  begin
    if (t >= 0) and (t <= High(IsTarget)) then IsTarget[t] := True;
  end;

  // does instruction m touch the local (8 bytes) at Loc?
  function Touches(m: Int32; Loc: PtrInt): Boolean;
  var a: Int32; p: PBytecodeInstruction;
  begin
    p := @BC.Code.Data[m];
    for a := 0 to p^.nArgs - 1 do
      if (p^.Args[a].Pos = mpLocal) and (Abs(p^.Args[a].Data.Addr - Loc) < 64) then
        Exit(True);
    Result := False;
  end;

begin
  HostCall := nil;
  {$IFNDEF EXPRESS}
  SetLength(HostCall, BC.Code.Size);
  SetLength(IsTarget, BC.Code.Size + 1);
  for i := 0 to High(HostCall) do HostCall[i] := 0;
  for i := 0 to High(IsTarget) do IsTarget[i] := False;
  for i := 0 to BC.Code.High do
  begin
    instr := @BC.Code.Data[i];
    case instr^.Code of
      bcRELJMP:             Mark(i + instr^.Args[0].Data.i32 + 1);
      bcJZ, bcJNZ, bcJNIL:  Mark(i + instr^.Args[1].Data.i32 + 1);
      bcJMP, bcIncTry:      Mark(instr^.Args[0].Data.i32);
    end;
  end;

  for i := 0 to BC.Code.High do
  begin
    instr := @BC.Code.Data[i];
    if (instr^.Code <> bcINVOKEX) or not (BC.Settings.Data[i].JIT in [2, 3]) then Continue;
    need := instr^.Args[1].Data.u16;
    if (need < 1) or (need > HOST_CALL_MAX_ARGS) or
       not XprIsJITCallable(Pointer(instr^.Args[0].Data.Addr)) then Continue;

    // the pushes, nearest = last pushed
    ok := True;
    n  := 0;
    j  := i;
    while ok and (n < need) do
    begin
      Dec(j);
      if (j < 0) or (i - j > HOST_CALL_MAX_SPAN) or not (BC.Settings.Data[j].JIT in [2, 3]) then
        ok := False
      else
        case BC.Code.Data[j].Code of
          bcPUSH, bcPUSHREF:
            begin
              ok := (BC.Code.Data[j].Args[0].Pos = mpLocal) or
                    ((BC.Code.Data[j].Code = bcPUSH) and (BC.Code.Data[j].Args[0].Pos in [mpConst, mpGlobal]));
              Inc(n);
              Pushes[need - n] := j;
            end;
          bcINVOKEX:
            if HostCall[j] < 0 then j := -HostCall[j] - 1  // step over the inner group
            else ok := False;
          else
            ok := CanTraceOp(BC, j, False) and not ForceHost[j] and
                  (JIT_HOST_OPS or not JitCanBail(BC.Code.Data[j], MemBases[mpConst]));
        end;
    end;
    for m := j + 1 to i do
      if ok and IsTarget[m] then ok := False;

    // a PUSHREF pushes the pointer its operand holds then: it must still
    // hold it at the call
    for a := 0 to need - 1 do
      if ok and (BC.Code.Data[Pushes[a]].Code = bcPUSHREF) then
        for m := Pushes[a] + 1 to i - 1 do
        begin
          inner := (HostCall[m] <> 0) or not (BC.Code.Data[m].Code in [bcPUSH, bcPUSHREF]);
          if inner and Touches(m, BC.Code.Data[Pushes[a]].Args[0].Data.Addr) then
            ok := False;
        end;
    if not ok then Continue;

    for a := 0 to need - 1 do HostCall[Pushes[a]] := i + 1;
    HostCall[i] := -(j + 1);
  end;
  {$ENDIF}
end;

// Something in a group could not be compiled: its pushes push after all
procedure TInterpreter.DropHostCalls(At: Int32);
var m, k, call: Int32;
begin
  for call := At to Min(At + 2*HOST_CALL_MAX_SPAN, High(HostCall)) do
    if (HostCall[call] < 0) and (-HostCall[call] - 1 <= At) then
    begin
      m := -HostCall[call] - 1;
      for k := m to call - 1 do
        if HostCall[k] = call + 1 then HostCall[k] := 0;
      HostCall[call] := 0;
    end;
end;

//----------------------------------------------------------------------------
// The locals of each function that pointers may point at, as their address
// is taken somewhere in it (bcADDR). A block must not keep those in registers
// where the pointer is followed (see SpillAliased in EmitJITBlock).
//   AliasOf[i]: index in Aliases of the function instruction i is in, or -1
// The compiler may tell how far the pointer reaches (Args[2]: a size, from
// Args[3] bytes past the address, as the base of an array from 5 lies before
// it). A pointer to a record without that counts for the rest of the frame.
//----------------------------------------------------------------------------
procedure TInterpreter.FindAliases(var BC: TBytecode);
var
  i, top, n: Int32;
  Open: array of Int32;   // the functions around instruction i, as indices in Aliases
  instr: PBytecodeInstruction;

  procedure Add(Fn: Int32; const Instr: TBytecodeInstruction);
  var k: Int32; lo, hi: PtrInt;
  begin
    lo := Instr.Args[1].Data.Addr;
    if (Instr.nArgs > 3) and (Instr.Args[3].Pos = mpImm) then Inc(lo, Instr.Args[3].Data.Arg);
    if (Instr.nArgs > 2) and (Instr.Args[2].Pos = mpImm) then
      hi := lo + Max(8, Instr.Args[2].Data.Arg)
    else if BaseJITType(Instr.Args[1].BaseType) <> xtUnknown then
      hi := lo + 8
    else
      hi := High(PtrInt) div 2;
    for k := 0 to High(Aliases[Fn]) do
      if (Aliases[Fn][k].Lo <= lo) and (Aliases[Fn][k].Hi >= hi) then Exit;
    SetLength(Aliases[Fn], Length(Aliases[Fn]) + 1);
    Aliases[Fn][High(Aliases[Fn])].Lo := lo;
    Aliases[Fn][High(Aliases[Fn])].Hi := hi;
  end;

begin
  SetLength(AliasOf, BC.Code.Size);
  SetLength(Aliases, 1);  // 0: the top level, whose locals are the globals
  Aliases[0] := nil;
  n   := 1;
  top := 0;
  SetLength(Open, 16);
  Open[0] := 0;
  for i := 0 to BC.Code.High do
  begin
    instr := @BC.Code.Data[i];
    if instr^.Code = bcNEWFRAME then
    begin
      Inc(top);
      if top > High(Open) then SetLength(Open, top * 2);
      if n > High(Aliases) then SetLength(Aliases, n * 2 + 16);
      Open[top]  := n;
      Aliases[n] := nil;
      Inc(n);
    end;
    AliasOf[i] := Open[top];
    if instr^.Code = bcADDR then
      if instr^.Args[1].Pos = mpGlobal then
        Add(0, instr^)
      else if instr^.Args[1].Pos = mpLocal then
        Add(Open[top], instr^);
    if (instr^.Code = bcRET_RAISE) and (top > 0) then Dec(top);
  end;
end;

// Can instruction Idx be in a block, as code of the JIT's (Host = hoNone) or
// run by the host?
function TInterpreter.JitOp(var BC: TBytecode; Idx: Int32; Jumps: Boolean; out Host: EHostOp): Boolean;
var
  Code: EBytecode;
  frame: Int32;
begin
  Host := hoNone;
  Code := BC.Code.Data[Idx].Code;
  if Code in [bcCALL, bcINVOKE, bcINVOKE_VIRTUAL] then
  begin
    if (Idx < Length(NativeCallOK)) and NativeCallOK[Idx] then Exit(True);
    frame := -1;
    if (Code <> bcINVOKE_VIRTUAL) and (BC.Code.Data[Idx].Args[0].Pos = mpGlobal) then
      frame := NativeCalleeFrame(BC, BC.Code.Data[Idx].Args[0].Data.Addr);
    if HostCallsOK or ((frame >= 0) and (BC.Settings.Data[frame].JIT in [2, 3])) then
      Host := HostOpOf(BC.Code.Data[Idx]);
    Exit(Host <> hoNone);
  end;
  if not ((Idx < Length(ForceHost)) and ForceHost[Idx]) and CanTraceOp(BC, Idx, Jumps) then
    Exit(True);
  Host   := HostOpOf(BC.Code.Data[Idx]);
  Result := Host <> hoNone;
end;

//----------------------------------------------------------------------------
// Which try is each instruction of a native body in? The interpreter keeps
// the open ones on its TryStack, compiled code has to know. Follows every
// path from Start to Stop. False if two paths to one place disagree.
//   TryNode[i]: index in TryNodes of the innermost try, -1: none
//----------------------------------------------------------------------------
function TInterpreter.FindTryNodes(var BC: TBytecode; Start, Stop: Int32): Boolean;
const
  NOT_SEEN = -2;
var
  Work: array of Int32;
  nWork, i, k, node: Int32;
  instr: PBytecodeInstruction;
  ok: Boolean;

  procedure Reach(At, Node: Int32);
  begin
    if (At < Start) or (At > Stop) then
      ok := False
    else if TryNode[At] = NOT_SEEN then
    begin
      TryNode[At] := Node;
      if nWork >= Length(Work) then SetLength(Work, nWork * 2 + 32);
      Work[nWork] := At;
      Inc(nWork);
    end
    else if TryNode[At] <> Node then
      ok := False;
  end;

begin
  ok := False;
  for i := Start to Stop do
    if BC.Code.Data[i].Code = bcIncTry then ok := True;
  for i := Start to Stop do TryNode[i] := -1;
  if not ok then Exit(True);

  for i := Start to Stop do TryNode[i] := NOT_SEEN;
  nWork := 0;
  Reach(Start, -1);
  while ok and (nWork > 0) do
  begin
    Dec(nWork);
    i     := Work[nWork];
    node  := TryNode[i];
    instr := @BC.Code.Data[i];
    case instr^.Code of
      bcRET, bcRAISE: ;
      bcRET_RAISE:
        if node <> -1 then ok := False;
      bcRELJMP:
        Reach(i + instr^.Args[0].Data.i32 + 1, node);
      bcJZ, bcJNZ, bcJNIL:
        begin
          Reach(i + 1, node);
          Reach(i + instr^.Args[1].Data.i32 + 1, node);
        end;
      bcJTABLE, bcJTABLE32:
        for k := i + 1 to i + 1 + instr^.Args[2].Data.i32 do
          Reach(k, node);
      bcIncTry:
        begin
          SetLength(TryNodes, Length(TryNodes) + 1);
          with TryNodes[High(TryNodes)] do
          begin
            Parent    := node;
            Handler   := instr^.Args[0].Data.i32;
            IsFinally := (instr^.nArgs > 1) and (instr^.Args[1].Data.Arg = 1);
            if node >= 0 then Depth := TryNodes[node].Depth + 1 else Depth := 1;
          end;
          Reach(instr^.Args[0].Data.i32, node);
          Reach(i + 1, High(TryNodes));
        end;
      bcDecTry:
        if node < 0 then ok := False
        else             Reach(i + 1, TryNodes[node].Parent);
      else
        Reach(i + 1, node);
    end;
  end;
  for i := Start to Stop do
    if TryNode[i] = NOT_SEEN then TryNode[i] := -1;
  Result := ok;
end;

// An instruction the JIT itself compiles, or one that belongs to a call of a
// native routine.
function TInterpreter.CanTraceOp(var BC: TBytecode; Idx: Int32; Jumps: Boolean): Boolean;
var
  instr: TBytecodeInstruction;
  a: Int32;
begin
  if BC.Code.Data[Idx].Code in [bcPUSH, bcPUSHREF, bcINVOKEX] then
    Result := (Idx < Length(HostCall)) and (HostCall[Idx] <> 0)
  else if (Idx < Length(GlobalSlot)) and (GlobalSlot[Idx] > 0) then
  begin
    // judged as it is with the stand-ins
    instr := BC.Code.Data[Idx];
    for a := 0 to instr.nArgs - 1 do
      if instr.Args[a].Pos = mpGlobal then instr.Args[a].Pos := mpLocal;
    Result := CanJIT_x86_64(instr, Jumps);
  end else
    Result := CanJIT_x86_64(BC.Code.Data[Idx], Jumps);
end;

//----------------------------------------------------------------------------
// Native bodies: functions whose whole body is one JIT block that never
// leaves for the interpreter, so it can be run from other JIT code as a plain
// native call (see EmitNativeCall), with no interpreter frame. Such a body:
//   - is NEWFRAME, POP/POPHs to locals, then the body with its RET_RAISE
//   - is at JIT level 2 or 3, has only ops that the JIT compiles or the host
//     can run for it (see JitOp), and jumps that stay inside it
//   - opens and closes its try blocks the same way on every path
// A bcCALL or bcINVOKE through a function global that the script never
// assigns or takes the address of goes straight to the other body. Any other
// call finds its target when it is made (see JitPrepareCall).
//
// A call into a function that is not compiled runs an interpreter inside the
// compiled code, which is slower than to interpret both. So a body has no
// calls to a function that the script turned the JIT off or low for, and none
// whose target is unknown when there is any such function (HostCallsOK).
// Without host calls at all (JIT_HOST_OPS) a body calls other bodies only.
// That makes it a fixpoint: a body is dropped when a body it calls is.
//
// The body's bcNEWFRAME is tagged as in a whole-body trace (Args[1] holds
// the code, which is also the cell native calls go through), and also
//   Args[2] (mpImm): the index of the RET_RAISE, where the other passes
//                    resume scanning
//   Args[3] (mpImm): set when the body needs JitCtx. The callees' frames go
//                    after its own, so it must also run on the VM stack (the
//                    FFI binders check this).
//   RefArgs:         JIT_IS_BODY, JIT_HAS_STUB
//----------------------------------------------------------------------------
procedure TInterpreter.CompileNativeBodies(var BC: TBytecode);
type
  TNativeBody = record
    NewFrame, Start, Stop: Int32;
    FrameSize: SizeInt;
    TryBase: PtrInt;
    Live, UsesCtx: Boolean;
    Code: Pointer;
  end;
var
  Bodies: array of TNativeBody;
  Escaped: array of PtrInt;  // global locations used other than as a callee (sorted, unique)
  nEscaped: Int32;
  BodyOf: array of Int32;    // the body whose bcNEWFRAME is at a code index, or -1
  InFunction: array of Boolean;
  f, i, j, k, n, p, nf, b: Int32;
  h: EHostOp;
  instr: PBytecodeInstruction;
  ok, changed, failed: Boolean;

  function BodyAt(NewFrame: Int32): Int32;
  begin
    if (NewFrame < 0) or (NewFrame > High(BodyOf)) then Exit(-1);
    Result := BodyOf[NewFrame];
  end;

  // is a location within a pointer's size of Loc escaped? (binary search)
  function IsEscaped(Loc: PtrInt): Boolean;
  var lo, hi, mid: Int32;
  begin
    // the first entry > Loc - SizeOf(Pointer)
    lo := 0; hi := nEscaped;
    while lo < hi do
    begin
      mid := (lo + hi) div 2;
      if Escaped[mid] <= Loc - SizeOf(Pointer) then lo := mid + 1 else hi := mid;
    end;
    Result := (lo < nEscaped) and (Escaped[lo] < Loc + SizeOf(Pointer));
  end;

  procedure Escape(Loc: PtrInt);
  begin
    if nEscaped >= Length(Escaped) then
      SetLength(Escaped, 2 * nEscaped + 64);
    Escaped[nEscaped] := Loc;
    Inc(nEscaped);
  end;

  procedure SortEscaped();
  var
    k, w: Int32;
    procedure QSort(L, R: Int32);
    var a, b: Int32; piv, t: PtrInt;
    begin
      while L < R do
      begin
        a := L; b := R; piv := Escaped[(L + R) div 2];
        repeat
          while Escaped[a] < piv do Inc(a);
          while Escaped[b] > piv do Dec(b);
          if a <= b then
          begin
            t := Escaped[a]; Escaped[a] := Escaped[b]; Escaped[b] := t;
            Inc(a); Dec(b);
          end;
        until a > b;
        if b - L < R - a then begin QSort(L, b); L := a; end
        else begin QSort(a, R); R := b; end;
      end;
    end;
  begin
    if nEscaped < 2 then Exit;
    QSort(0, nEscaped - 1);
    w := 1;
    for k := 1 to nEscaped - 1 do
      if Escaped[k] <> Escaped[w - 1] then
      begin
        Escaped[w] := Escaped[k];
        Inc(w);
      end;
    nEscaped := w;
  end;

  // the body a bcCALL runs natively, or -1
  function CallTarget(const call: TBytecodeInstruction): Int32;
  var cf, cp, a: Int32;
  begin
    Result := -1;
    if (call.Args[0].Pos <> mpGlobal) or IsEscaped(call.Args[0].Data.Addr) then Exit;
    cf := NativeCalleeFrame(BC, call.Args[0].Data.Addr);
    if cf < 0 then Exit;
    // the global must hold that function now, as it will from here on
    if PPtrInt(MemBases[mpGlobal] + call.Args[0].Data.Addr)^ <> cf - 1 then Exit;
    cp := BodyAt(cf);
    if (cp < 0) or not Bodies[cp].Live then Exit;
    if call.Code = bcINVOKE then Exit(cp); // the arguments are on the ArgStack
    if Bodies[cp].Start - cf - 1 <> call.nArgs - 1 then Exit;
    for a := 1 to call.nArgs - 1 do
      if call.RefArgs and (1 shl a) <> 0 then
      begin
        if call.Args[a].Pos <> mpLocal then Exit;
      end
      else if not (call.Args[a].Pos in [mpLocal, mpConst, mpGlobal]) then Exit;
    Result := cp;
  end;

  function JumpStaysIn(idx, Start, Stop: Int32): Boolean;
  var t: Int32;
  begin
    case BC.Code.Data[idx].Code of
      bcJZ, bcJNZ, bcJNIL: t := idx + BC.Code.Data[idx].Args[1].Data.i32 + 1;
      bcRELJMP:    t := idx + BC.Code.Data[idx].Args[0].Data.i32 + 1;
      else Exit(True);
    end;
    Result := (t >= Start) and (t < Stop) or (JIT_HOST_OPS and (t = Stop));
  end;

  procedure FindNativeCalls();
  var k: Int32;
  begin
    for k := 0 to BC.Code.High do
      NativeCallOK[k] := (BC.Code.Data[k].Code in [bcCALL, bcINVOKE]) and (BC.Settings.Data[k].JIT in [2, 3]) and
                         (CallTarget(BC.Code.Data[k]) >= 0);
  end;

  // Compiles a body. What turns out to have no code is left to the host.
  function CompileBody(var Body: TNativeBody): Boolean;
  var
    at, len: Int32;
    size: SizeInt;
  begin
    len := Body.Stop - Body.Start;
    if JIT_HOST_OPS then Inc(len); // with its RET_RAISE
    repeat
      JitTryBase := Body.TryBase;
      Body.Code  := EmitJITBlock(@BC.Code.Data[Body.Start], len, size, @BC.Settings.Data[Body.Start], True,
                                 Body.FrameSize, @BC);
      Result := Body.Code <> nil;
      if Result then Break;
      at := Body.Start + JitFailAt;
      if ForceHost[at] or (HostOpOf(BC.Code.Data[at]) = hoNone) or
         (BC.Code.Data[at].Code in [bcCALL, bcINVOKE]) then Break;
      ForceHost[at] := True;
      DropHostCalls(at);
    until False;
    Body.UsesCtx := JitUsesCtx;
  end;

begin
  Bodies := nil;
  Escaped := nil;
  // compiled code has its address: it stays this long
  SetLength(JitEntries, BC.Code.Size);
  for i := 0 to High(JitEntries) do JitEntries[i] := nil;
  nEscaped := 0;
  NativeCallOK := nil;
  if (MemBases[mpGlobal] = nil) or (Length(BC.FunctionTable) = 0) then Exit;
  SetLength(NativeCallOK, BC.Code.Size);
  for i := 0 to High(NativeCallOK) do NativeCallOK[i] := False;
  SetLength(TryNode, BC.Code.Size);
  for i := 0 to High(TryNode) do TryNode[i] := -1;
  TryNodes := nil;

  // 1. candidates, by shape
  SetLength(InFunction, BC.Code.Size);
  SetLength(BodyOf, BC.Code.Size);
  for i := 0 to High(BodyOf) do BodyOf[i] := -1;
  for f := 0 to High(BC.FunctionTable) do
  begin
    nf := BC.FunctionTable[f].CodeLocation + 1;
    if (nf > BC.Code.High) or (BC.Code.Data[nf].Code <> bcNEWFRAME) then Continue;
    if BodyAt(nf) >= 0 then Continue;

    p := nf + 1;
    ok := True;
    while ok and (p <= BC.Code.High) and (BC.Code.Data[p].Code in [bcPOP, bcPOPH]) do
    begin
      instr := @BC.Code.Data[p];
      if instr^.Code = bcPOP then
        ok := (instr^.Args[1].Pos = mpLocal) and
              (JIT_HOST_OPS or (instr^.Args[0].Data.Addr in [1, 2, 4, 8]))
      else
        ok := instr^.Args[0].Pos = mpLocal;
      Inc(p);
    end;
    if (not ok) or ((p - nf - 1 > 4) and not JIT_HOST_OPS) then Continue;

    // the body runs to the function's RET_RAISE
    i := p;
    while (i <= BC.Code.High) and not (BC.Code.Data[i].Code in [bcRET_RAISE, bcNEWFRAME]) do
      Inc(i);
    if (i > BC.Code.High) or (BC.Code.Data[i].Code <> bcRET_RAISE) then Continue;
    for j := nf to i do InFunction[j] := True;
    // (what a body returns with is found from its RET, which the bcJIT would hide)
    if (i - p < MIN_JIT_OPCODE_COUNT) or (BC.Code.Data[p].Code = bcRET) then Continue;
    if not JIT_HOST_OPS and (BC.Code.Data[i - 1].Code <> bcRET) then Continue;

    for j := p to i - 1 do
    begin
      instr := @BC.Code.Data[j];
      if not (BC.Settings.Data[j].JIT in [2, 3]) then ok := False
      else if instr^.Code in [bcCALL, bcINVOKE] then
        ok := JIT_HOST_OPS or (instr^.Code = bcCALL)
      // freeing an object runs through all it holds: not on the JIT stack
      else if not JIT_HOST_OPS and (instr^.Code in [bcDECLOCK, bcREFCNT]) and
              (instr^.Args[0].BaseType = xtClass) then ok := False
      else
        ok := JitOp(BC, j, True, h) and JumpStaysIn(j, p, i) and
              (JIT_HOST_OPS or not JitCanBail(instr^, MemBases[mpConst]));
      if not ok then Break;
    end;
    if not ok or not FindTryNodes(BC, p, i) then Continue;

    // room in the frame for what its tries keep (see TrySlot)
    k := (BC.Code.Data[nf].Args[0].Data.Addr + 7) and not 7;
    n := 0;
    for j := p to i do
      if TryNode[j] >= 0 then n := Max(n, TryNodes[TryNode[j]].Depth);
    if n > 0 then BC.Code.Data[nf].Args[0].Data.Addr := k + n * SizeOf(Pointer);

    BC.Code.Data[nf].RefArgs := 0;
    for j := p to i do
      if BC.Code.Data[j].Code in [bcCALL, bcINVOKE, bcINVOKE_VIRTUAL] then
        BC.Code.Data[nf].RefArgs := JIT_HAS_STUB;

    SetLength(Bodies, Length(Bodies) + 1);
    with Bodies[High(Bodies)] do
    begin
      NewFrame  := nf;
      Start     := p;
      Stop      := i;
      FrameSize := BC.Code.Data[nf].Args[0].Data.Addr;
      Live      := True;
      UsesCtx   := False;
      TryBase   := k;
      Code      := nil;
    end;
    BodyOf[nf] := High(Bodies);
  end;
  if Length(Bodies) = 0 then Exit;

  // 2. globals a call may not trust: any use but as a callee, in function
  //    code as mpGlobal, at the top level (where globals are locals) as both
  for i := 0 to BC.Code.High do
  begin
    instr := @BC.Code.Data[i];
    for j := 0 to instr^.nArgs - 1 do
      if (instr^.Args[j].Pos = mpGlobal) or ((instr^.Args[j].Pos = mpLocal) and not InFunction[i]) then
        if not ((j = 0) and (instr^.Args[j].Pos = mpGlobal) and (instr^.Code in [bcCALL, bcINVOKE])) then
          Escape(instr^.Args[j].Data.Addr);
  end;
  SortEscaped();

  // 3. fixpoint over the calls, compile, and again if a body did not compile
  repeat
    repeat
      FindNativeCalls();
      changed := False;
      for b := 0 to High(Bodies) do
        if Bodies[b].Live then
          for j := Bodies[b].Start to Bodies[b].Stop - 1 do
            if (BC.Code.Data[j].Code in [bcCALL, bcINVOKE]) and not JitOp(BC, j, True, h) then
            begin
              Bodies[b].Live := False;
              changed := True;
              Break;
            end;
    until not changed;

    failed := False;
    for b := 0 to High(Bodies) do
      if Bodies[b].Live and not CompileBody(Bodies[b]) then
      begin
        {$IFDEF VERBOSE}WriteLn('INFO (JIT x64): native body ', Bodies[b].Start, '..', Bodies[b].Stop-1, ' did not compile');{$ENDIF}
        Bodies[b].Live := False;
        failed := True;
      end;
  until not failed;

  // 4. tag them (the code they call through is only filled in here)
  for b := 0 to High(Bodies) do
    if Bodies[b].Live then
    begin
      {$IFDEF VERBOSE}WriteLn('SUCCESS (JIT x64): native body ', Bodies[b].Start, '..', Bodies[b].Stop-1);{$ENDIF}
      instr := @BC.Code.Data[Bodies[b].Start];
      instr^.Code              := bcJIT;
      instr^.Args[4].Data.Addr := NativeInt(Bodies[b].Code);
      // the length goes in Args[3]: nArgs is a byte, and a body or trace of
      // 256+ instructions wrapped, so the interpreter resumed inside it (a
      // length of exactly 256 stepped back onto the bcJIT: a silent hang)
      instr^.Args[3].Data.Addr := Bodies[b].Stop - Bodies[b].Start;
      instr^.nArgs             := 5;

      instr := @BC.Code.Data[Bodies[b].NewFrame];
      instr^.Args[1].Data.Addr := NativeInt(Bodies[b].Code);
      instr^.Args[1].Pos       := mpImm;
      instr^.Args[2].Data.Addr := Bodies[b].Stop;
      instr^.Args[2].Pos       := mpImm;
      instr^.RefArgs           := instr^.RefArgs or JIT_IS_BODY;
      if Bodies[b].UsesCtx then
        instr^.Args[3].Pos := mpImm;
      EmitDynamicEntry(BC, Bodies[b].NewFrame);
    end;
end;

procedure TInterpreter.x86_64_Compile(var BC: TBytecode; AllowJumps: Boolean);
var
  i, trace_start, targetIdx, trace_len, k: Integer;
  loopDepth, totalSize: SizeInt;
  execMem: Pointer;
  ValidRelJmpLocations: specialize TArrayList<PtrUInt>;
  LoopEnd: array of Int32;       // see FindLoops
  CaseJumps: array of Boolean;   // RELJMPs that belong to a jump table
  current_instr: TBytecodeInstruction;
  found: Boolean;
var
  searchIdx, newFrameIdx, failAt: Int32;
  isWholeBody: Boolean;

  // The host's instructions join in loops only: a call to the host costs about
  // what it takes the interpreter to run them.
  function CanTrace(idx: Int32; Jumps: Boolean): Boolean;
  var h: EHostOp;
  begin
    Result := JitOp(BC, idx, Jumps, h) and
              ((h = hoNone) or
               (AllowJumps and (h <> hoReraise) and (BC.Settings.Data[idx].LoopDepth > 0)));
  end;

  // Where a trace that can have Len instructions should end: not inside a
  // native routine's group, and not in a loop it runs into. Such a loop goes
  // on in the interpreter from its second round, so it gets its own trace.
  function CutTrace(Len: Int32): Int32;
  var m, last: Int32;
  begin
    Result := Len;
    repeat
      last := Result;
      for m := trace_start to trace_start + last - 1 do
        if ((m < Length(HostCall)) and (HostCall[m] > trace_start + last)) or
           ((m > trace_start) and (m < Length(LoopEnd)) and (LoopEnd[m] >= trace_start + last)) then
        begin
          Result := m - trace_start;
          Break;
        end;
    until Result = last;
  end;

  // LoopEnd[m]: the last instruction that jumps back to m, or -1
  procedure FindLoops();
  var m, t: Int32;
  begin
    SetLength(LoopEnd, BC.Code.Size + 1);
    for m := 0 to High(LoopEnd) do LoopEnd[m] := -1;
    for m := 0 to BC.Code.High do
    begin
      case BC.Code.Data[m].Code of
        bcRELJMP:            t := m + BC.Code.Data[m].Args[0].Data.i32 + 1;
        bcJZ, bcJNZ, bcJNIL: t := m + BC.Code.Data[m].Args[1].Data.i32 + 1;
        else Continue;
      end;
      if (t >= 0) and (t <= m) then LoopEnd[t] := m;
    end;
  end;

  // the RELJMPs of the jump table at idx: its slots, and at each slot's
  // target the jump right before it that leaves the previous body for the
  // end (or past it)
  procedure AddCaseJumps(idx: Int32);
  var m, last, t, maxT: Int32;
  begin
    last := idx + 1 + BC.Code.Data[idx].Args[2].Data.Arg;
    if last > BC.Code.High then Exit;
    maxT := -1;
    for m := idx + 1 to last do
    begin
      if BC.Code.Data[m].Code <> bcRELJMP then Exit;
      CaseJumps[m] := True;
      t := m + BC.Code.Data[m].Args[0].Data.i32 + 1;
      if t > maxT then maxT := t;
    end;
    for m := idx + 1 to last do
    begin
      t := m + BC.Code.Data[m].Args[0].Data.i32 + 1;
      if (t - 1 > last) and (t - 1 <= BC.Code.High) and (BC.Code.Data[t - 1].Code = bcRELJMP) and
         (t - 1 + BC.Code.Data[t - 1].Args[0].Data.i32 + 1 >= maxT) then
        CaseJumps[t - 1] := True;
    end;
  end;
begin
  if AllowJumps then
  begin
    BuildFunctionIndex(BC);
    FindAliases(BC);
    // `ref x` of a global loads its address, a constant here (EmitGlobalAddr)
    if MemBases[mpGlobal] <> nil then
      for i := 0 to BC.Code.High do
        if (BC.Code.Data[i].Code = bcLOAD_GLOBAL) and (BC.Settings.Data[i].JIT in [2, 3]) then
        begin
          BC.Code.Data[i].Code        := bcADDR;
          BC.Code.Data[i].Args[1].Pos := mpGlobal;
        end;
    FindGlobalSlots(BC);
    SetLength(ForceHost, BC.Code.Size);
    for i := 0 to High(ForceHost) do ForceHost[i] := False;
    HostCallsOK := JIT_HOST_OPS;
    found := False;
    for i := 0 to BC.Code.High do
      if BC.Settings.Data[i].JIT in [2, 3] then
        found := True
      else if BC.Code.Data[i].Code = bcNEWFRAME then
        HostCallsOK := False;
    if found then BuildJitThunks();
    FindHostCalls(BC);
    CompileNativeBodies(BC);
    FindLoops();
    SetLength(CaseJumps, BC.Code.Size);
    for i := 0 to High(CaseJumps) do CaseJumps[i] := False;
  end;

  i := 0;

  while i <= BC.Code.High do
  begin
    if NativeBodyEnd(BC.Code.Data[i]) >= 0 then
    begin
      i := NativeBodyEnd(BC.Code.Data[i]);
      Continue;
    end;

    if CanTrace(i, False) and
       (BC.Settings.Data[i].JIT in [2, 3]) and
       (JIT_HOST_OPS or (BC.Code.Data[i].Code <> bcBCHK)) then
    begin

      trace_start := i;
      ValidRelJmpLocations.Init([]);
      loopDepth := 0;

      // Find the end of the trace
      while (i <= BC.Code.High) and
            CanTrace(i, AllowJumps) and
            (BC.Settings.Data[i].JIT in [2, 3]) do
      begin
        current_instr := BC.Code.Data[i];
        if not AllowJumps then
        begin
          Inc(i);
          Continue;
        end;

        // 1. Conditional jump — record where its RELJMP counterpart should be
        if current_instr.Code in [bcJZ, bcJNZ, bcJNIL] then
        begin
          targetIdx := i + current_instr.Args[1].Data.i32;
          ValidRelJmpLocations.Add(targetIdx);

          // Heuristic: detect a loop
          if (targetIdx > 0) and (targetIdx <= BC.Code.High) and (BC.Code.Data[targetIdx].Code = bcRELJMP) and
             (BC.Code.Data[targetIdx].Args[0].Data.i32 < 0) then
            Inc(loopDepth);
        end;

        // A case jump table: its slots, and the jumps that end its bodies,
        // join the trace without counting as loop edges
        if current_instr.Code in [bcJTABLE, bcJTABLE32] then
          AddCaseJumps(i);

        // 2. RELJMP — forward (an else, a break) it stays in the trace or
        //    leaves it; back, only continue the trace if we expected it
        if (current_instr.Code = bcRELJMP) and
           (CaseJumps[i] or (current_instr.Args[0].Data.i32 >= 0)) then
        begin
          Inc(i);
          Continue;
        end;
        if current_instr.Code = bcRELJMP then
        begin
          found := False;
          for k := 0 to ValidRelJmpLocations.High() do
            if ValidRelJmpLocations.Data[k] = i then
            begin found := True; Break; end;

          if not found then
          begin
            // a `continue`: back to a place inside the trace is fine too
            if i + current_instr.Args[0].Data.i32 + 1 < trace_start then Break;
            Inc(i);
            Continue;
          end;
          Dec(loopDepth);

          // Finished a complete loop — end the trace here to avoid
          // accidentally merging into the next loop's header
          if loopDepth = 0 then
          begin
            Inc(i, 1); // step past the RELJMP
            Break;
          end;
        end;

        Inc(i);
      end;

      trace_len := i - trace_start;
      if AllowJumps then trace_len := CutTrace(trace_len);
      i := Max(trace_start + trace_len, trace_start + 1);
      // Compile the trace. What can't be compiled ends it: try again up to there
      if trace_len >= MIN_JIT_OPCODE_COUNT then
      begin
        repeat
          execMem := EmitJITBlock(@BC.Code.Data[trace_start], trace_len, totalSize, @BC.Settings.Data[trace_start], True, -1, @BC);
          if execMem <> nil then Break;
          failAt    := trace_start + JitFailAt;
          DropHostCalls(failAt);
          if not ForceHost[failAt] and (HostOpOf(BC.Code.Data[failAt]) <> hoNone) and
             (BC.Settings.Data[failAt].LoopDepth > 0) then
          begin
            ForceHost[failAt] := True;
            if CanTrace(failAt, AllowJumps) then Continue;
          end;
          trace_len := CutTrace(JitFailAt);
        until trace_len < MIN_JIT_OPCODE_COUNT;
        i := trace_start + trace_len;

        if execMem <> nil then
        begin
          {$IFDEF VERBOSE}
          WriteLn('SUCCESS (JIT x64): trace ', trace_start, '..', i-1);
          for k := 0 to totalSize-1 do Write(IntToHex(PByte(execMem+k)^));
          WriteLn();
          {$ENDIF}
          BC.Code.Data[trace_start].Code              := bcJIT;
          BC.Code.Data[trace_start].Args[4].Data.Addr := NativeInt(execMem);
          BC.Code.Data[trace_start].Args[3].Data.Addr := trace_len; // see CompileNativeBodies
          BC.Code.Data[trace_start].nArgs             := 5;


          // ===================================================================
          // WHOLE-BODY TRACE DETECTION - Tag opcode `bcNEWFRAME` as JIT
          // ===================================================================
          isWholeBody := True;

          // 1. Check forwards: Must be bcDecTry followed by bcRET, or the
          //    trace ends in its own RET right before the function's
          //    exception exit (nothing of the body is left outside it)
          searchIdx := trace_start + trace_len;
          if (searchIdx <= BC.Code.High) and (BC.Code.Data[searchIdx].Code = bcDecTry) then
            Inc(searchIdx);

          if (searchIdx > BC.Code.High) or (BC.Code.Data[searchIdx].Code <> bcRET) then
            isWholeBody := False;

          if (not isWholeBody) and (trace_start + trace_len <= BC.Code.High) and
             (BC.Code.Data[trace_start + trace_len - 1].Code = bcRET) and
             (BC.Code.Data[trace_start + trace_len].Code = bcRET_RAISE) then
            isWholeBody := True;

          // 2. Check backwards: Must be bcIncTry, preceded by POPs, preceded by bcNEWFRAME
          if isWholeBody then
          begin
            searchIdx := trace_start - 1;
            if (searchIdx >= 0) and (BC.Code.Data[searchIdx].Code = bcIncTry) then
              Dec(searchIdx);

            while (searchIdx >= 0) and (BC.Code.Data[searchIdx].Code in [bcPOP, bcPOPH]) do
              Dec(searchIdx);

            if (searchIdx >= 0) and (BC.Code.Data[searchIdx].Code = bcNEWFRAME) then
            begin
              // SUCCESS! Store the JitBodyPtr directly in bcNEWFRAME Args[1]
              newFrameIdx := searchIdx;
              // Not one that needs the interpreter's own frame to be set up
              // for it. The interpreter goes on after a jump out of the block.
              if not JitUsesCtx then
              begin
                BC.Code.Data[newFrameIdx].Args[1].Data.Addr := NativeInt(execMem);
                BC.Code.Data[newFrameIdx].Args[1].Pos       := mpImm; // Tag it as valid
              end;
              if JitUsesCtx or JitLeaves then
                BC.Code.Data[newFrameIdx].Args[3].Pos := mpImm;
            end;
          end;
          // =================================================================
        end
        else
        begin
          {$IFDEF VERBOSE}
          WriteLn('INFO (JIT x64): bailed on trace ', trace_start, '..', i-1);
          {$ENDIF}
          i := trace_start + trace_len;
          if (i = failAt) or (trace_len = 0) then Inc(i);
        end;
      end;
    end
    else
      Inc(i);
  end;

  // the linear pass is the last to need it
  if not AllowJumps then
  begin
    NativeCallOK := nil;
    FnIndex := nil;
    HostCall := nil;
    GlobalSlot := nil;
    ForceHost := nil;
    AliasOf := nil;
    Aliases := nil;
    TryNode := nil;
    TryNodes := nil;
  end;
end;
