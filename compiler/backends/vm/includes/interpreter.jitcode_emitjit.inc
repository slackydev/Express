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

const
  // Blocks call the host for what the JIT has no code for. Not when Express
  // compiled this: the host's routines are bytecode then. A block bails out
  // to the interpreter instead.
  JIT_HOST_OPS = {$IFDEF EXPRESS}False{$ELSE}True{$ENDIF};

  NATIVE_ENTRY_STUB = 31; // bytes of the stack switch a block with calls starts with

  // RefArgs of the bcNEWFRAME of a native body (see CompileNativeBodies)
  JIT_IS_BODY  = 1;
  JIT_HAS_STUB = 2;       // it starts with that switch

  JIT_NOT_CALLED = -99;   // see EmitDynamicEntry

  NATIVE_CALL_ZERO_INLINE = 128; // bytes zeroed with plain stores, above it rep stosq
  NATIVE_CALL_COPY_INLINE = 64;  // bytes of a parameter copied with plain moves, above it rep movsb
  // Upper bounds of an instruction's code: any, one that calls the host (or
  // fills, or copies a record), a native call, a parameter of one, and what
  // an instruction can have in the cold section
  OP_CODE          = 140;
  HOST_OP_CODE     = 400;
  NATIVE_CALL_CODE = 512;
  PARAM_CODE       = 160;
  COLD_CODE        = 700;
  TRY_CODE         = 250;

{$I interpreter.jitcode_host.inc}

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
  MAX_FOLDED_OFFSET = $3FFFFFFF; // of an address, see FoldAddresses
  JIT_COPY_MAX = 128; // bytes copied with plain loads and stores

// a bcMOV or bcSTORE of a record or other plain block, which has no typed op
function IsBlockCopy(const Instr: TBytecodeInstruction): Boolean;
begin
  Result := (Instr.Code in [bcMOV, bcSTORE]) and (BaseJITType(Instr.Args[0].BaseType) = xtUnknown) and
            (Instr.Args[0].Pos = mpLocal) and (Instr.Args[1].Pos in [mpLocal, mpConst]) and
            (Instr.Args[2].Data.i32 > 0) and (Instr.Args[2].Data.i32 <= JIT_COPY_MAX);
end;

type
  // Code of a block that is rarely run, placed after the rest of it
  EColdKind = (
    ckExec,       // the host runs the instruction: it raises, or goes on at Resume
    ckDivMinusOne,
    ckRaised,     // the host has raised
    ckCallRaised, // so has a callee
    ckOverflow,   // no stack left for a call
    ckStop,       // the script was told to stop, or to wait
    ckGrowArgs,   // a push needs room
    ckNoEntry,    // a call that found no JitEntries entry
    ckDynReturn,  // one that returned less than 0: raised, or was not made
    ckOwnFrame,   // a store through a pointer into the block's own frame
    ckFault       // a bad pointer
  );

  // a variable that is in a register, and if Dirty in there only
  TColdSpill = record
    InXMM, Dirty: Boolean;
    Gpr: EReg;
    Xmm: EXMMReg;
    Local: TOperand;
  end;

  TColdCode = record
    Kind: EColdKind;
    At: Int32;             // the instruction
    Jump: PInt32;          // the jump that leads here
    Resume: PByte;
    Lo, Hi: PByte;         // ckFault: the code that may fault, ckOwnFrame: the store
    Spills: array of TColdSpill;
  end;

// What EmitJITBlock knows about a local of the block, see FoldAddresses and
// FindTemps
type
  TBlockLocal = record
    Offset: PtrInt;
    InMemory: Boolean;    // a pointer may point at it, or it is used in several ways
    IsTemp: Boolean;      // every read follows a write in the same basic block
    WrittenAt: Int32;     // the last instruction to write it so far, or -1
    LastUse: Int32;       // in the basic block that is being emitted
    // its value, valid as long as neither has been written since DefAt:
    // the local DefBase + DefDisp
    DefAt, DefBase, DefGroup: Int32;
    DefDisp: Int64;
  end;

  TBlockLocals = record
    Items: array of TBlockLocal;
    Count: Int32;
    Slots: array of Int32;  // a hash table: index in Items + 1, 0 is free
    function Find(Offset: PtrInt): Int32;
    function Add(Offset: PtrInt): Int32;
  end;

function TBlockLocals.Find(Offset: PtrInt): Int32;
var h, mask: Int32;
begin
  mask := High(Slots);
  h    := Int32(Offset and $7FFFFFFF);
  h    := (h xor (h shr 3) xor (h shr 11)) and mask;
  while Slots[h] <> 0 do
  begin
    if Items[Slots[h] - 1].Offset = Offset then Exit(Slots[h] - 1);
    h := (h + 1) and mask;
  end;
  Result := -1 - h; // where it goes
end;

function TBlockLocals.Add(Offset: PtrInt): Int32;
begin
  Result := Find(Offset);
  if Result >= 0 then Exit;
  Slots[-1 - Result] := Count + 1;
  Result := Count;
  Inc(Count);
  Items[Result].Offset    := Offset;
  Items[Result].InMemory  := False;
  Items[Result].IsTemp    := True;
  Items[Result].WrittenAt := -1;
  Items[Result].LastUse   := -1;
  Items[Result].DefAt     := -1;
end;

// The instructions whose operands are what OperandUse says, and nothing else
function HasPlainOperands(Code: EBytecode): Boolean;
begin
  case Code of
    bcJZ, bcJNZ, bcJNIL,
    bcDREF..bcDREF64, bcINC_i32..bcINC_u64, bcFMAD64_64..bcFMA_u64,
    bcADD..bcSAR_u64, bcMOV..bcMOVF64_f64, bcSTORE..bcSTOREF64_f64:
      Result := True;
    else
      Result := False;
  end;
end;

// Is the operand an address, whatever type it has?
function IsAddressOperand(Code: EBytecode; Arg: Int32): Boolean;
begin
  case Code of
    bcDREF..bcDREF64:           Result := Arg = 1;
    bcSTORE..bcSTOREF64_f64:    Result := Arg = 0;
    bcFMAD64_64..bcFMAD32_32:   Result := Arg = 2;
    bcFMA_i8..bcFMA_u64:        Result := Arg in [2, 3];
    else                        Result := False;
  end;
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
  Patches, BailoutPatches, NodePatches: TPatchList;
  Labels  : TLabelMap;
  i, j, continue_count_i: Int32;
  bc, bcAsIs   : TBytecodeInstruction; // bcAsIs: before LoadGlobals
  globalDest   : TOperand;             // the global the instruction writes, or mpUnknown
  globalStandIn: PtrInt;               // its stand-in
  standIns     : PtrInt;               // where the instruction's stand-ins are, or 0
  code    : EBytecode;
  arg_type: EExpressBaseType;
  loc: PInt32;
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
  guard       : Boolean;           // see WorthGuard
  isBody      : Boolean;           // a native body, see CompileNativeBodies
  usesCtx     : Boolean;           // calls the host in its normal course
  saveArgs    : Boolean;           // may leave arguments on the ArgStack when it raises
  Host        : array of EHostOp;
  First       : Int32;             // the block's first instruction in NativeBC, or -1
  MaxSize     : SizeInt;
  Colds       : array of TColdCode;
  ColdCount   : Int32;
  HasCase     : Boolean;           // a jump table in it
  LocalsEnd   : Int32;             // the locals a register may hold are below it
  NodeCode    : array of record Node: Int32; Code: PByte; end; // see EmitHandlers
  AliasList   : TFrameRanges;
  Overlaid    : TFrameRanges;     // see FindOverlaid
  inMemory    : TFrameRanges;
  OwnCode     : array of TBytecodeInstruction; // CodeList, from CollectLocals on
  Shown       : array of TBytecodeInstruction; // see HideTemps
  Threaded    : array of TBytecodeInstruction; // see ThreadConditions
  Locals      : TBlockLocals;
  HasTemps    : Boolean;          // see FindTemps
  CaseTables  : array of record Lea: PInt32; At: Int32; end; // jump tables to place
  CaseTargets : array of PByte;
  tbl         : PByte;
  k, slot     : Int32;
  disp        : Int32;            // see FoldAddresses
  cond        : EJccCondition;
  small       : Int32;
  scale       : Byte;
  access      : PByte;            // see MarkAccess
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

  // The jump at Loc leads to code of this kind, emitted after the block's
  function AddCold(Kind: EColdKind; Loc: PInt32): Int32;
  begin
    if ColdCount >= Length(Colds) then SetLength(Colds, ColdCount * 2 + 8);
    Colds[ColdCount].Kind   := Kind;
    Colds[ColdCount].At     := i;
    Colds[ColdCount].Jump   := Loc;
    Colds[ColdCount].Resume := nil;
    Colds[ColdCount].Spills := nil;
    Result := ColdCount;
    Inc(ColdCount);
  end;

  // Notes for cold code C what the registers hold now: all of it, or only what
  // memory does not have the value of
  procedure NoteRegisters(C: Int32; All: Boolean);
  var
    k, n: Int32;
    x: EXMMReg;
    s: TColdSpill;
    other: TOperand;
    r: EReg;
  begin
    n := 0;
    SetLength(Colds[C].Spills, GPR_POOL_HIGH + 1 + Ord(High(EXMMReg)) + 1);
    FillChar(s, SizeOf(s), 0);
    for k := 0 to GPR_POOL_HIGH do
      if GPRAlloc.CachedLocal(k, s.Gpr, s.Local) then
      begin
        s.Dirty := GPRAlloc.DirtyLocal(k, r, other);
        if not All and not s.Dirty then Continue;
        Colds[C].Spills[n] := s;
        Inc(n);
      end;
    s.InXMM := True;
    for x := Low(EXMMReg) to High(EXMMReg) do
      if XMMAlloc.CachedLocal(x, s.Local) then
      begin
        s.Dirty := XMMAlloc.DirtyLocal(x, other);
        if not All and not s.Dirty then Continue;
        s.Xmm := x;
        Colds[C].Spills[n] := s;
        Inc(n);
      end;
    SetLength(Colds[C].Spills, n);
  end;

  // The code from Start to here follows a script's pointer. The registers'
  // unsaved variables have to be written back if it is a bad one.
  procedure MarkAccess(Start: PByte);
  {$IFDEF xpr_JitFaultMap}
  var c: Int32;
  begin
    if First < 0 then Exit;
    c := AddCold(ckFault, nil);
    Colds[c].Lo := Start;
    Colds[c].Hi := Emitter.CurrentPosition;
    NoteRegisters(c, False);
  end;
  {$ELSE}
  begin
  end;
  {$ENDIF}

  // Is a check where a store goes cheaper than to write back and read again?
  // Measured, it is where the next step waits for what would be read again: a
  // loop around a `case`, as in an interpreter, with more in the registers than
  // a variable or two. Straight code runs ahead of the reads and gains nothing.
  function WorthGuard(): Boolean;
  var
    k, n: Int32;
    x: EXMMReg;
    r: EReg;
    held: TOperand;
  begin
    if (LocalsEnd = 0) or not HasCase then Exit(False);
    n := 0;
    for k := 0 to GPR_POOL_HIGH do
      if GPRAlloc.CachedLocal(k, r, held) then Inc(n);
    for x := Low(EXMMReg) to High(EXMMReg) do
      if XMMAlloc.CachedLocal(x, held) then Inc(n);
    Result := n > 2;
  end;

  // The code for a store through a pointer comes next. It may point into this
  // very frame, whether by the script's design or not: then what is in the
  // registers has to be written back before, and read again after the store.
  // That is found out when it runs, all other stores leave the registers be.
  // Returns the cold code, for EndStore.
  function GuardStore(Addr: EReg; Offset: Int32): Int32;
  begin
    Result := AddCold(ckOwnFrame, Emitter.JumpIfInFrame(Addr, Offset, LocalsEnd));
    Colds[Result].Lo := Emitter.CurrentPosition;
    NoteRegisters(Result, True);
  end;

  procedure EndStore(Cold: Int32);
  begin
    Colds[Cold].Hi     := Emitter.CurrentPosition;
    Colds[Cold].Resume := Emitter.CurrentPosition;
  end;

  // Before a read, after a write through a pointer that may point at a local
  // whose address was taken
  procedure SpillAliased();
  begin
    GPRAlloc.SpillAliased(AliasList);
    XMMAlloc.SpillAliased(AliasList);
  end;

  procedure ForgetAliased();
  begin
    GPRAlloc.ForgetAliased(AliasList);
    XMMAlloc.ForgetAliased(AliasList);
  end;

  // The bytes of the frame that operand k of bc is, if a register may hold it
  function OverlayUse(k: Int32; out Lo, Hi: PtrInt; out Float: Boolean): Boolean;
  var kind: EExpressBaseType;
  begin
    kind  := BaseJITType(bc.Args[k].BaseType);
    Lo    := bc.Args[k].Data.Addr;
    Hi    := Lo;
    Float := kind in [xtSingle, xtDouble];
    if (bc.Args[k].Pos <> mpLocal) or (Lo < 0) then Exit(False);
    // an address has the type of what it points at
    if ((k = 1) and (bc.Code in [bcDREF, bcDREF32, bcDREF64])) or
       ((k = 0) and ((bc.Code in [bcSTORE..bcSTOREF64_f64]) or (bc.Code = bcADDR))) then
    begin
      kind  := xtInt64;
      Float := False;
    end;
    Result := kind <> xtUnknown;
    if Result then Hi := Lo + XprTypeSize[kind];
  end;

  // Locals the block uses in more than one way: as a record of two Int32 and
  // as one Int64 (a cast), as a Double and as an Int64 (a variant record).
  // The registers know a variable by its offset and kind, so two of these
  // could hold different parts or ages of the same memory. They live in the
  // frame between instructions instead, see SyncOverlaid. Signedness alone
  // does not count, GPRAlloc.GetReg handles that.
  function FindOverlaid(): TFrameRanges;
  type
    TUse = record Lo, Hi: PtrInt; Float: Boolean; end;
  var
    found: array of TUse;
    n, k, at: Int32;
    group: TUse;
    differ: Boolean;

    procedure Sort(L, R: Int32);
    var a, b: Int32; mid: PtrInt; tmp: TUse;
    begin
      while L < R do
      begin
        a := L; b := R;
        mid := found[(L + R) div 2].Lo;
        while a <= b do
        begin
          while found[a].Lo < mid do Inc(a);
          while found[b].Lo > mid do Dec(b);
          if a <= b then
          begin
            tmp := found[a]; found[a] := found[b]; found[b] := tmp;
            Inc(a); Dec(b);
          end;
        end;
        if b - L < R - a then begin Sort(L, b); L := a; end
        else                  begin Sort(a, R); R := b; end;
      end;
    end;

    procedure CloseGroup();
    begin
      if not differ then Exit;
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)].Lo := group.Lo;
      Result[High(Result)].Hi := group.Hi;
    end;

  begin
    Result := nil;
    SetLength(found, Count * Length(CodeList^.Args));
    n := 0;
    for at := 0 to Count - 1 do
    begin
      bc := (CodeList + at)^;
      for k := 0 to bc.nArgs - 1 do
        if OverlayUse(k, found[n].Lo, found[n].Hi, found[n].Float) then Inc(n);
    end;
    if n < 2 then Exit;
    Sort(0, n - 1);

    group  := found[0];
    differ := False;
    for k := 1 to n - 1 do
      if found[k].Lo >= group.Hi then
      begin
        CloseGroup();
        group  := found[k];
        differ := False;
      end else
      begin
        if (found[k].Lo <> group.Lo) or (found[k].Hi <> group.Hi) or (found[k].Float <> group.Float) then
          differ := True;
        group.Hi := Max(group.Hi, found[k].Hi);
      end;
    CloseGroup();
  end;

  // Before an instruction that uses one of them: the frame has the value
  procedure SyncOverlaid();
  var
    k: Int32;
    lo, hi: PtrInt;
    float: Boolean;
  begin
    if Overlaid = nil then Exit;
    for k := 0 to bc.nArgs - 1 do
      if OverlayUse(k, lo, hi, float) and InFrameRanges(Overlaid, lo) then
      begin
        GPRAlloc.SpillAliased(Overlaid);
        XMMAlloc.SpillAliased(Overlaid);
        GPRAlloc.ForgetAliased(Overlaid);
        XMMAlloc.ForgetAliased(Overlaid);
        Exit;
      end;
  end;

  // A zero divisor (or -1 for signed, Low div -1) traps in idiv/div. On Win64
  // there are no unwind tables for JIT code, so the trap kills the process.
  // Zero is left to the host, which raises the error. Dividing by -1 is a
  // negation, but for the lowest Int64. Expects the operands in rax and rcx,
  // all state spilled. Returns the cold code that needs a Resume, or -1.
  function EmitDivGuard(Unsigned: Boolean): Int32;
  begin
    Emitter.TEST_Reg_Reg(rcx, rcx);
    AddCold(ckExec, Emitter.Jcc_Rel32(je));
    if Unsigned then Exit(-1);
    Emitter.CMP_Reg_Imm32(rcx, -1);
    Result := AddCold(ckDivMinusOne, Emitter.Jcc_Rel32(je));
  end;

  // Division and modulo: the operands to rax and rcx, the quotient in rax,
  // the remainder in rdx
  procedure EmitDivide(Unsigned: Boolean);
  var c: Int32;
  begin
    GPRAlloc.SpillAll;
    XMMAlloc.SpillAllDirty;
    GPRAlloc.ForceEvict(rax);
    GPRAlloc.ForceEvict(rcx);
    GPRAlloc.ForceEvict(rdx);

    Load_Int_Operand(Emitter, bc.Args[0], rax);
    Load_Int_Operand(Emitter, bc.Args[1], rcx);
    c := -1;
    if not IsSafeDivisor(bc.Args[1], MemBases[mpConst]) then
      c := EmitDivGuard(Unsigned);
    if Unsigned then
    begin
      Emitter.XOR_Reg_Reg(rdx, rdx);
      Emitter.DIV_Reg(rcx);
    end else
    begin
      Emitter.CQO;
      Emitter.IDIV_Reg(rcx);
    end;
    if c >= 0 then Colds[c].Resume := Emitter.CurrentPosition;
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
    at := First + i;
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
        Store_Int_Result_To_Addr(Emitter, globalDest, v, g);
      end
      else if XMMAlloc.Take(globalStandIn, x) then
      begin
        g := GPRAlloc.GetScratch();
        LoadAddress(g, globalDest);
        Store_Float_Result_To_Addr(Emitter, globalDest, x, g);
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
        Store_Int_Result_To_Addr(Emitter, globalDest, v, g);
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

  {$IFNDEF EXPRESS}
  // The block may be freed only with this
  function NewOp(const Instr: TBytecodeInstruction): PJitOp;
  begin
    if JitOpCount >= Length(JitOps) * JIT_OPS_CHUNK then
    begin
      SetLength(JitOps, Length(JitOps) + 1);
      JitOps[High(JitOps)] := GetMem(JIT_OPS_CHUNK * SizeOf(TJitOp));
    end;
    Result := PJitOp(JitOps[JitOpCount div JIT_OPS_CHUNK]) + JitOpCount mod JIT_OPS_CHUNK;
    Result^.Instr := Instr;
    Result^.Loc   := @NativeBC^.Code.Data[First + i]; // CodeList is gone after this
    Inc(JitOpCount);
  end;

  // Calls Func, any routine, on the thread's stack. Its arguments are in place.
  procedure CallThunk(Func: Pointer);
  begin
    Emitter.MOV_Reg_Imm64(rax, Int64(PtrInt(Func)));
    Emitter.WriteBytes([$49, $BA]);                         // mov r10, JitThunk
    Emitter.WriteBytes(@JitThunk, 8);
    Emitter.WriteBytes([$41, $FF, $D2]);                    // call r10
  end;

  // Calls a TJitHostFunc. The locals are in memory, the registers get lost.
  procedure CallHelper(Func: TJitHostFunc; Op: PJitOp);
  var size: Int32;
  begin
    size := FrameSize;
    {$IFDEF WINDOWS}
    Emitter.MOV_Reg_JitCtx(rcx);
    Emitter.MOV_Reg_Imm64(rdx, Int64(PtrInt(Op)));
    Emitter.WriteBytes([$49, $89, $D8]);                    // mov r8, rbx
    if isBody then
    begin
      Emitter.WriteBytes([$4C, $8D, $8B]);                  // lea r9, [rbx+size]
      Emitter.WriteBytes(@size, 4);
    end else
      Emitter.WriteBytes([$4C, $8B, $49, $10]);             // mov r9, [rcx+16]  JitCtx.StackTop
    Emitter.WriteBytes([$49, $89, $CB]);                    // mov r11, rcx
    {$ELSE}
    Emitter.MOV_Reg_JitCtx(rdi);
    Emitter.MOV_Reg_Imm64(rsi, Int64(PtrInt(Op)));
    Emitter.MOV_Reg_Reg(rdx, rbx);
    if isBody then
    begin
      Emitter.MOV_Reg_Reg(rcx, rbx);
      Emitter.ADD_Reg_Imm32(rcx, size);
    end else
      Emitter.MOV_Reg_Mem_i64(rcx, rdi, 16);                // JitCtx.StackTop
    Emitter.WriteBytes([$49, $89, $FB]);                    // mov r11, rdi
    {$ENDIF}
    CallThunk(Pointer(Func));
  end;

  // the same for a routine that only has to know where it is
  procedure CallLocHelper(Func: TJitLocFunc);
  begin
    CallHelper(TJitHostFunc(Func), PJitOp(@NativeBC^.Code.Data[First + i]));
  end;

  // an instruction with r11 (JitCtx) as its base, on a field of the
  // interpreter that JitCtx is in
  procedure CtxField(const Code: array of Byte; const Field);
  var d: Int32;
  begin
    d := PtrInt(@Field) - PtrInt(@Self.JitCtx);
    Emitter.WriteBytes(Code);
    Emitter.WriteBytes(@d, 4);
  end;

  procedure LoadCtxR11();
  begin
    Emitter.WriteBytes([$4C, $8B, $9C, $24, Byte(JIT_CTX_SLOT), 0, 0, 0]);
  end;

  // the innermost try around this instruction, -1: none in this block
  function NodeAt(Idx: Int32): Int32;
  begin
    if isBody then Result := TryNode[First + Idx] else Result := -1;
  end;

  // The jump at Loc goes to the handler of Node
  procedure JumpToNode(Loc: PInt32; Node: Int32);
  begin
    AddPatch(NodePatches, Loc, Node);
  end;

  // PUSH and PUSHREF, as TArgStack.Push. Changes r8 to r11 only.
  procedure EmitPush(const Op: TOperand; IsRef: Boolean);
  var
    retry: PByte;
    addr: Int64;
    d: Int32;
    ptr: TOperand;
    g: EReg;
  begin
    g := rax;
    if IsRef and (Op.Pos = mpLocal) then
    begin
      ptr := Op;
      ptr.BaseType := xtInt64;
      g := GPRAlloc.GetReg(ptr);
    end;
    retry := Emitter.CurrentPosition;
    LoadCtxR11();
    CtxField([$4D, $8B, $93], ArgStack.Count);              // mov r10, Count
    CtxField([$4D, $3B, $93], ArgStack.Capacity);           // cmp r10, Capacity
    d := AddCold(ckGrowArgs, Emitter.Jcc_Rel32(jae));
    Colds[d].Resume := retry;
    CtxField([$4D, $8B, $8B], ArgStack.Data);               // mov r9, Data
    if Op.Pos = mpLocal then
    begin
      if IsRef then
        Emitter.MOV_Reg_Reg(r8, g)
      else begin
        d := Op.Data.Addr;
        Emitter.WriteBytes([$4C, $8D, $83]);                // lea r8, [rbx+d]
        Emitter.WriteBytes(@d, 4);
      end;
    end else
    begin
      addr := PtrInt(MemBases[Op.Pos] + Op.Data.Addr);
      Emitter.WriteBytes([$49, $B8]);                       // mov r8, imm64
      Emitter.WriteBytes(@addr, 8);
      if IsRef then Emitter.WriteBytes([$4D, $8B, $00]);    // mov r8, [r8]
    end;
    Emitter.WriteBytes([$4F, $89, $04, $D1]);               // mov [r9+r10*8], r8
    CtxField([$49, $FF, $83], ArgStack.Count);              // inc Count
  end;

  // POP and POPH
  procedure EmitPop();
  var size: Int32; dst: PtrInt;
  begin
    size := bc.Args[0].Data.Addr;
    if (code = bcPOP) and not (size in [1, 2, 4, 8]) then
    begin
      FlushAll();
      CallHelper(@JitExecQuiet, NewOp(bc));
      ReloadAll();
      Exit;
    end;
    FlushAll();
    GPRAlloc.ForceEvict(rcx);
    LoadCtxR11();
    CtxField([$4D, $8B, $83], ArgStack.Data);               // mov r8, Data
    CtxField([$4D, $8B, $93], ArgStack.Count);              // mov r10, Count
    CtxField([$49, $FF, $8B], ArgStack.Count);              // dec Count
    Emitter.WriteBytes([$4B, $8B, $4C, $D0, $F8]);          // mov rcx, [r8+r10*8-8]
    if code = bcPOPH then
    begin
      dst  := size;
      size := SizeOf(Pointer);
    end else
    begin
      dst := bc.Args[1].Data.Addr;
      case size of
        8: Emitter.MOV_Reg_Mem_i64  (rcx, rcx, 0);
        4: Emitter.MOV_Reg_Mem_i32  (rcx, rcx, 0);
        2: Emitter.MOVZX_Reg_Mem_i16(rcx, rcx, 0);
        1: Emitter.MOVZX_Reg_Mem_i8 (rcx, rcx, 0);
      end;
    end;
    case size of
      8: Emitter.MOV_Mem_Reg_i64(rbx, dst, rcx);
      4: Emitter.MOV_Mem_Reg_i32(rbx, dst, rcx);
      2: Emitter.MOV_Mem_Reg_i16(rbx, dst, rcx);
      1: Emitter.MOV_Mem_Reg_i8 (rbx, dst, rcx);
    end;
    WroteLocals(dst, size);
  end;

  // The arguments of a native call: the frame that comes next, JitCtx
  procedure LoadCallArgs();
  const
    {$IFDEF WINDOWS}FRAME = rcx; CTX = rdx;{$ELSE}FRAME = rdi; CTX = rsi;{$ENDIF}
  begin
    Emitter.MOV_Reg_JitCtx(CTX);
    if isBody then
    begin
      Emitter.MOV_Reg_Reg(FRAME, rbx);
      Emitter.ADD_Reg_Imm32(FRAME, FrameSize);
    end else
      Emitter.MOV_Reg_Mem_i64(FRAME, CTX, 16);              // JitCtx.StackTop
  end;

  // A call whose target is not known here, or that has no native body. A
  // native body is entered through JitEntries, for anything else, an error
  // too, there is JitPrepareCall (see EmitUnknownCall).
  procedure EmitDynamicCall();
  var
    a, d, n: Int32;
    start: PByte;
  begin
    if code = bcCALL then
      for a := 1 to bc.nArgs - 1 do
        EmitPush(bc.Args[a], bc.RefArgs and (1 shl a) <> 0);

    FlushAll();
    LoadCtxR11();
    Emitter.CMP_Reg_Mem_i64(rsp, r11, 8);                   // JitCtx.NativeLimit
    AddCold(ckOverflow, Emitter.Jcc_Rel32(jb));

    n := ColdCount;
    if code = bcINVOKE_VIRTUAL then
    begin
      // what self points at: the VMT's index is three pointers before it
      CtxField([$4D, $8B, $83], ArgStack.Data);             // mov r8, Data
      CtxField([$4D, $8B, $8B], ArgStack.Count);            // mov r9, Count
      d := (bc.Args[2].Data.i32 - bc.Args[1].Data.i32) * SizeOf(Pointer);
      Emitter.WriteBytes([$4B, $8B, $84, $C8]);             // mov rax, [r8+r9*8+d]
      Emitter.WriteBytes(@d, 4);
      start := Emitter.CurrentPosition;
      Emitter.MOV_Reg_Mem_i64(rax, rax, 0);
      Emitter.TEST_Reg_Reg(rax, rax);
      AddCold(ckNoEntry, Emitter.Jcc_Rel32(je));
      Emitter.MOV_Reg_Mem_i64(rax, rax, -3 * SizeOf(Pointer));
      MarkAccess(start);
      Emitter.CMP_Reg_Imm32(rax, NativeBC^.ClassVMTs.Size);
      AddCold(ckNoEntry, Emitter.Jcc_Rel32(jae));
      Emitter.MOV_Reg_Imm64(rdx, PtrInt(@NativeBC^.ClassVMTs.Data[0]));
      Emitter.WriteBytes([$48, $8B, $14, $C2]);             // mov rdx, [rdx+rax*8]
      Emitter.MOV_Reg_Mem_i64(rax, rdx, PtrInt(@TVirtualMethodTable(nil).Methods[bc.Args[0].Data.i32]));
    end else
    begin
      if bc.Args[0].Pos = mpLocal then
        Emitter.MOV_Reg_Mem_i64(rax, rbx, bc.Args[0].Data.Addr)
      else begin
        LoadAddress(rax, bc.Args[0]);
        Emitter.MOV_Reg_Mem_i64(rax, rax, 0);
      end;
    end;
    Emitter.CMP_Reg_Imm32(rax, Length(JitEntries));
    AddCold(ckNoEntry, Emitter.Jcc_Rel32(jae));
    Emitter.MOV_Reg_Imm64(rdx, PtrInt(@JitEntries[0]));
    Emitter.WriteBytes([$48, $8B, $04, $C2]);               // mov rax, [rdx+rax*8]
    Emitter.TEST_Reg_Reg(rax, rax);
    AddCold(ckNoEntry, Emitter.Jcc_Rel32(je));

    LoadCallArgs();
    Emitter.WriteBytes([$FF, $D0]);                         // call rax
    Emitter.TEST_Reg_Reg(rax, rax);
    AddCold(ckDynReturn, Emitter.Jcc_Rel32(js));
    for a := n to ColdCount - 1 do
      if Colds[a].Kind in [ckNoEntry, ckDynReturn] then
        Colds[a].Resume := Emitter.CurrentPosition;
    ReloadAll();
  end;

  // Cold: the rest of a dynamic call that JitPrepareCall finds the target of.
  // Everything is in memory. Falls through when the call was made and returned,
  // with the flags of what it returned.
  procedure EmitUnknownCall();
  begin
    CallHelper(@JitPrepareCall, NewOp((CodeList+i)^));
    Emitter.TEST_Reg_Reg(rax, rax);
    JumpToNode(Emitter.Jcc_Rel32(je), NodeAt(i));
    LoadCallArgs();
    Emitter.WriteBytes([$FF, $D0]);                         // call rax
    Emitter.TEST_Reg_Reg(rax, rax);
  end;

  // The variables a closure captured go on the ArgStack: PushClosure
  procedure EmitPushClosure();
  var c: Int32; loop: PByte; loc, none: PInt32;
  begin
    FlushAll();
    LoadAddress(rdx, bc.Args[0]);
    Emitter.MOV_Reg_Mem_i64(rdx, rdx, 2 * SizeOf(Pointer)); // TClosureRec.Refs
    Emitter.TEST_Reg_Reg(rdx, rdx);
    none := Emitter.Jcc_Rel32(je);
    LoadCtxR11();
    Emitter.MOV_Reg_Mem_i64(rcx, rdx, -SizeOf(SizeInt));    // High
    Emitter.ADD_Reg_Imm32(rcx, 1);
    CtxField([$4D, $8B, $83], ArgStack.Data);               // mov r8, Data
    CtxField([$4D, $8B, $8B], ArgStack.Count);              // mov r9, Count
    Emitter.WriteBytes([$4F, $8D, $04, $C8]);               // lea r8, [r8+r9*8]
    Emitter.ADD_Reg_Reg(r9, rcx);
    CtxField([$4D, $3B, $8B], ArgStack.Capacity);           // cmp r9, Capacity
    c := AddCold(ckExec, Emitter.Jcc_Rel32(ja));
    CtxField([$4D, $89, $8B], ArgStack.Count);              // mov Count, r9
    loop := Emitter.CurrentPosition;
    Emitter.WriteBytes([$48, $8B, $44, $CA, $F8]);          // mov rax, [rdx+rcx*8-8]
    Emitter.WriteBytes([$49, $89, $44, $C8, $F8]);          // mov [r8+rcx*8-8], rax
    Emitter.ADD_Reg_Imm32(rcx, -1);
    loc  := Emitter.Jcc_Rel32(jne);
    loc^ := PtrInt(loop) - PtrInt(loc) - 4;
    none^ := PtrInt(Emitter.CurrentPosition) - PtrInt(none) - 4;
    Colds[c].Resume := Emitter.CurrentPosition;
    ReloadAll();
  end;

  // Where a body keeps ArgStack.Count from entering a try, or -1
  function TrySlot(Node: Int32): PtrInt;
  begin
    if saveArgs then Result := JitTryBase + (TryNodes[Node].Depth - 1) * SizeOf(Pointer)
    else             Result := -1;
  end;

  // An instruction the host runs
  procedure EmitHostOp();
  var d: Int32;
  begin
    case Host[i] of
      hoPush:
        EmitPush(bc.Args[0], code = bcPUSHREF);
      hoPop:
        EmitPop();
      hoCall:
        EmitDynamicCall();
      hoReraise:
        begin
          FlushAll();
          CallHelper(@JitReraise, NewOp(bc));
          AddPatch(BailoutPatches, Emitter.JMP_Rel32, Count);
        end;
      hoTry:
        if not isBody then
        begin
          FlushAll();
          CallHelper(@JitExecQuiet, NewOp(bc));
          ReloadAll();
        end
        // in a body the tries are known: see FindTryNodes
        else if (code = bcIncTry) and saveArgs then
        begin
          LoadCtxR11();
          CtxField([$4D, $8B, $93], ArgStack.Count);        // mov r10, Count
          Emitter.WriteBytes([$4C, $89, $93]);              // mov [rbx+d], r10
          if i + 1 < Count then d := TrySlot(NodeAt(i + 1)) else d := 0;
          Emitter.WriteBytes(@d, 4);
        end;
      hoQuiet, hoRaise:
        begin
          if code = bcNOOP then Exit;
          if code = bcPUSH_CLOSURE then
          begin
            EmitPushClosure();
            Exit;
          end;
          FlushAll();
          if Host[i] = hoQuiet then CallHelper(@JitExecQuiet, NewOp(bc))
          else                      CallHelper(@JitExec, NewOp(bc));
          if code = bcRAISE then
          begin
            JumpToNode(Emitter.JMP_Rel32, NodeAt(i));
            Exit;
          end;
          if (Host[i] = hoRaise) or (code = bcBCHK) then
          begin
            Emitter.TEST_Reg_Reg(rax, rax);
            AddCold(ckRaised, Emitter.Jcc_Rel32(js));
          end;
          ReloadAll();
        end;
    end;
  end;
  {$ENDIF}

  // The next round of a loop, all is in memory: has the script been told to stop,
  // or to wait? Every loop asks, or Pause and Stop of the host would do nothing
  // for as long as it runs.
  procedure EmitStopCheck();
  var c: Int32;
  begin
    {$IFNDEF EXPRESS}
    LoadCtxR11();
    CtxField([$41, $80, $BB], RunCode);             // cmp byte RunCode, 0
    Emitter.WriteBytes([VM_RUNNING]);
    c := AddCold(ckStop, Emitter.Jcc_Rel32(jne));
    Colds[c].Resume := Emitter.CurrentPosition;
    {$ENDIF}
  end;

  // The jump of the JZ (or the like) at instruction At, when the flags say Cond
  procedure EmitCondJump(Cond: EJccCondition; At: Int32);
  var
    target: Int32;
    stay: PInt32;
  begin
    target := At + (CodeList+At)^.Args[1].Data.i32 + 1;
    if target <= At then // repeat..until, or an `if` with a `continue`
    begin
      stay := Emitter.Jcc_Rel32(EJccCondition(Ord(Cond) xor 1));
      EmitStopCheck();
      loc   := Emitter.JMP_Rel32;
      stay^ := Int32(PtrInt(Emitter.CurrentPosition) - PtrInt(stay) - 4);
    end else
      loc := Emitter.Jcc_Rel32(Cond);
    AddPatch(Patches, loc, target);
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
    at := First + i;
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

  // INCLOCK, DECLOCK and REFCNT: calls, but not for nil. Freeing an object
  // runs through all it holds: not on the JIT's stack.
  procedure CallRefcount(Func: Pointer);
  begin
    {$IFNDEF EXPRESS}
    if (bc.Args[0].BaseType = xtClass) and (code <> bcINCLOCK) and (isBody or hasCalls) then
    begin
      LoadCtxR11();
      CallThunk(Func);
      Exit;
    end;
    {$ENDIF}
    CallHost(Func);
  end;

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
      CallRefcount(@JitArrayRefcount);
    end else
    begin
      Emitter.MOV_Reg_Mem_i64(ARG0, rbx, bc.Args[0].Data.Addr);
      Emitter.TEST_Reg_Reg(ARG0, ARG0);
      skip := Emitter.Jcc_Rel32(je);
      Emitter.MOV_Reg_Imm64(ARG1, bt);
      if code = bcINCLOCK then
        CallRefcount(@JitIncRef)
      else begin
        LoadAddress(ARG0, bc.Args[0]);
        CallRefcount(@JitDecRef);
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
    start: PByte;
  begin
    size := bc.Args[2].Data.i32;
    FlushAll();
    // rax = target, rcx = source, rdx = the bytes on their way
    if code = bcSTORE then Emitter.MOV_Reg_Mem_i64(rax, rbx, bc.Args[0].Data.Addr)
    else                   LoadAddress(rax, bc.Args[0]);
    LoadAddress(rcx, bc.Args[1]);
    start := Emitter.CurrentPosition;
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
    if code = bcSTORE then MarkAccess(start);
    ReloadAll();
  end;

  // A call to a body compiled by CompileNativeBodies, made natively: the
  // callee's frame is placed where StackPtr is (right after this frame in a
  // native body, JitCtx.StackTop in a trace), set up as EnterCall does, and
  // its code is called through its bcNEWFRAME's code pointer, so that a body
  // can call itself. Nothing is pushed on the CallStack: the callee returns,
  // or reports that it raised.
  // The arguments are bcCALL's operands. Those of a bcINVOKE are on the
  // ArgStack, for the callee's pops to take.
  //   rdx = the callee's frame throughout, rax = JitCtx, rcx = scratch
  //   r8  = the end of the ArgStack's arguments
  function EmitNativeCall(): Boolean;
  var
    nf, p, a, size, count_: Int32;
    callee, pop: PBytecodeInstruction;
    calleeSize, dst, total: SizeInt;
    src: TOperand;
    v: Int64;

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

    // rcx := the variable at [Base + Offset], or a copy of a block of Size
    // bytes there, to the callee's frame at dst
    procedure CopyArg(Base: EReg; Offset: PtrInt; Size: Int32);
    var at: Int32;
    begin
      case Size of
        8: begin Emitter.MOV_Reg_Mem_i64(rcx, Base, Offset);   Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx); end;
        4: begin Emitter.MOV_Reg_Mem_i32(rcx, Base, Offset);   Emitter.MOV_Mem_Reg_i32(rdx, dst, rcx); end;
        2: begin Emitter.MOVZX_Reg_Mem_i16(rcx, Base, Offset); Emitter.MOV_Mem_Reg_i16(rdx, dst, rcx); end;
        1: begin Emitter.MOVZX_Reg_Mem_i8(rcx, Base, Offset);  Emitter.MOV_Mem_Reg_i8 (rdx, dst, rcx); end;
        else
          if Size <= NATIVE_CALL_COPY_INLINE then
          begin
            at := 0;
            while at + 8 <= Size do
            begin
              Emitter.MOV_Reg_Mem_i64(rax, Base, Offset + at);
              Emitter.MOV_Mem_Reg_i64(rdx, dst + at, rax);
              Inc(at, 8);
            end;
            if Size - at >= 4 then
            begin
              Emitter.MOV_Reg_Mem_i32(rax, Base, Offset + at);
              Emitter.MOV_Mem_Reg_i32(rdx, dst + at, rax);
              Inc(at, 4);
            end;
            while at < Size do
            begin
              Emitter.MOVZX_Reg_Mem_i8(rax, Base, Offset + at);
              Emitter.MOV_Mem_Reg_i8(rdx, dst + at, rax);
              Inc(at);
            end;
          end else
          begin
            Emitter.MOV_Reg_Reg(rsi, Base);
            if Offset <> 0 then Emitter.ADD_Reg_Imm32(rsi, Offset);
            Emitter.MOV_Reg_Reg(rdi, rdx);
            Emitter.ADD_Reg_Imm32(rdi, dst);
            Emitter.MOV_Reg_Imm32(rcx, Size);
            Emitter.WriteBytes([$F3, $A4]);     // rep movsb
          end;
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

    // everything to memory: the arguments are read from there, and the
    // callee writes its result through a pointer into this frame
    FlushAll();

    Emitter.MOV_Reg_JitCtx(rax);
    if isBody then
    begin
      Emitter.MOV_Reg_Reg(rdx, rbx);
      Emitter.ADD_Reg_Imm32(rdx, FrameSize);
    end else
      Emitter.MOV_Reg_Mem_i64(rdx, rax, 16);  // JitCtx.StackTop

    // VM stack: the callee frame must fit, as EnterCall checks
    Emitter.MOV_Reg_Reg(rcx, rdx);
    Emitter.ADD_Reg_Imm32(rcx, total);
    Emitter.CMP_Reg_Mem_i64(rcx, rax, 0);    // JitCtx.StackEnd
    AddCold(ckOverflow, Emitter.Jcc_Rel32(ja));
    // native stack
    Emitter.CMP_Reg_Mem_i64(rsp, rax, 8);    // JitCtx.NativeLimit
    AddCold(ckOverflow, Emitter.Jcc_Rel32(jb));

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

    count_ := 0;
    while (callee + 1 + count_)^.Code in [bcPOP, bcPOPH] do Inc(count_);

    {$IFNDEF EXPRESS}
    if (code = bcINVOKE) and (count_ > 0) then
    begin
      LoadCtxR11();
      CtxField([$4D, $8B, $83], ArgStack.Data);   // mov r8, Data
      CtxField([$4D, $8B, $8B], ArgStack.Count);  // mov r9, Count
      Emitter.WriteBytes([$4F, $8D, $04, $C8]);   // lea r8, [r8+r9*8]
      CtxField([$49, $81, $AB], ArgStack.Count);  // sub Count, count_
      Emitter.WriteBytes(@count_, 4);
    end;
    {$ENDIF}

    // arguments into the callee's POP/POPH slots, last operand first
    for p := 1 to count_ do
    begin
      pop  := callee + p;
      size := pop^.Args[0].Data.Addr;
      if pop^.Code = bcPOPH then dst := pop^.Args[0].Data.Addr
      else                       dst := pop^.Args[1].Data.Addr;

      if code = bcINVOKE then
      begin
        a := -p * SizeOf(Pointer);
        Emitter.WriteBytes([$49, $8B, $88]);      // mov rcx, [r8+a]
        Emitter.WriteBytes(@a, 4);
        if pop^.Code = bcPOPH then Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx)
        else                       CopyArg(rcx, 0, size);
        Continue;
      end;

      a   := count_ - p + 1;
      src := bc.Args[a];
      if bc.RefArgs and (1 shl a) <> 0 then
      begin
        // pushed with PUSHREF: the operand holds the pointer to the argument
        if src.Pos = mpLocal then
          Emitter.MOV_Reg_Mem_i64(rcx, rbx, src.Data.Addr)
        else
        begin
          LoadAddress(rcx, src);
          Emitter.MOV_Reg_Mem_i64(rcx, rcx, 0);
        end;
        if pop^.Code = bcPOPH then Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx)
        else                       CopyArg(rcx, 0, size);
      end
      else if pop^.Code = bcPOPH then
      begin
        LoadAddress(rcx, src);
        Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx);
      end
      else if src.Pos = mpLocal then
        CopyArg(rbx, src.Data.Addr, size)
      else if (src.Pos = mpConst) and (size in [1, 2, 4, 8]) then
      begin
        case size of
          8: v := PInt64(MemBases[mpConst] + src.Data.Addr)^;
          4: v := PUInt32(MemBases[mpConst] + src.Data.Addr)^;
          2: v := PUInt16(MemBases[mpConst] + src.Data.Addr)^;
          else v := PUInt8(MemBases[mpConst] + src.Data.Addr)^;
        end;
        Emitter.MOV_Reg_Imm64(rcx, v);
        case size of
          8: Emitter.MOV_Mem_Reg_i64(rdx, dst, rcx);
          4: Emitter.MOV_Mem_Reg_i32(rdx, dst, rcx);
          2: Emitter.MOV_Mem_Reg_i16(rdx, dst, rcx);
          1: Emitter.MOV_Mem_Reg_i8 (rdx, dst, rcx);
        end;
      end else
      begin
        LoadAddress(rcx, src);
        CopyArg(rcx, 0, size);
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
    if callee^.RefArgs and JIT_HAS_STUB <> 0 then
    begin
      // already on the JIT stack: go past the callee's stack switch
      Emitter.MOV_Reg_Mem_i64(rax, rax, 0);
      Emitter.ADD_Reg_Imm32(rax, NATIVE_ENTRY_STUB);
      Emitter.WriteBytes([$FF, $D0]);           // call rax
    end else
      Emitter.CALL_RegAddr(rax);

    // returned (0, or the index of the RET it left at), or raised
    Emitter.TEST_Reg_Reg(rax, rax);
    AddCold(ckCallRaised, Emitter.Jcc_Rel32(js));

    // the callee wrote into this frame (its result), and the VIPs' registers were used
    // for the call: reload what the registers are expected to hold
    ReloadAll();
    Result := True;
  end;

  // An upper bound of the block's code
  function CodeBound(): SizeInt;
  var
    m, n: Int32;
    p: PBytecodeInstruction;
  begin
    Result := 512;
    for m := 0 to Count - 1 do
    begin
      p := CodeList + m;
      Inc(Result, OP_CODE + COLD_CODE);
      case p^.Code of
        bcJZ, bcJNZ, bcJNIL, bcRELJMP: Inc(Result, 50); // the exits of JumpTarget, a check for a stop
        bcIncTry: Inc(Result, TRY_CODE);
        bcCALL, bcINVOKE, bcINVOKE_VIRTUAL:
          begin
            // depends on the parameters, not on the frame (see EmitFill)
            Inc(Result, NATIVE_CALL_CODE + p^.nArgs * PARAM_CODE);
            if (p^.Code = bcINVOKE) and (p^.Args[0].Pos = mpGlobal) then
            begin
              n := NativeCalleeFrame(NativeBC^, p^.Args[0].Data.Addr);
              while (n >= 0) and (NativeBC^.Code.Data[n + 1].Code in [bcPOP, bcPOPH]) do
              begin
                Inc(Result, PARAM_CODE);
                Inc(n);
              end;
            end;
          end;
      end;
      if (Host[m] <> hoNone) or IsBlockCopy(p^) or HasGlobals(p^) or
         (p^.Code in [bcINVOKEX, bcINCLOCK, bcDECLOCK, bcREFCNT, bcFILL]) then
        Inc(Result, HOST_OP_CODE);
    end;
  end;

  // The code for what the hot code jumps away to (see EColdKind)
  procedure EmitColdCode();
  var
    c, k, node: Int32;
    ok, raised: PInt32;
    lowest: Int64;
    {$IFNDEF EXPRESS}
    op: TBytecodeInstruction;
    {$ENDIF}

    procedure Here(Loc: PInt32);
    begin
      Loc^ := PtrInt(Emitter.CurrentPosition) - PtrInt(Loc) - 4;
    end;

    procedure JumpBack(Target: PByte);
    var loc: PInt32;
    begin
      loc  := Emitter.JMP_Rel32;
      loc^ := PtrInt(Target) - PtrInt(loc) - 4;
    end;

    procedure WriteBack(const Cold: TColdCode);
    var n: Int32;
    begin
      for n := 0 to High(Cold.Spills) do
        if Cold.Spills[n].Dirty then
          with Cold.Spills[n] do
            if InXMM then Store_Float_Result(Emitter, Local, Xmm)
            else          Store_Int_Result(Emitter, Local, Gpr);
    end;

    // leave the block: the interpreter runs this instruction
    procedure BailOut();
    begin
      Emitter.MOV_Reg_Imm32(rax, i + 1);
      JumpBack(Labels[Count]);
    end;

  begin
    for c := 0 to ColdCount - 1 do
    begin
      i := Colds[c].At;
      {$IFNDEF EXPRESS}
      node := NodeAt(i);
      {$ENDIF}
      if Colds[c].Jump <> nil then Here(Colds[c].Jump);

      if Colds[c].Kind = ckOwnFrame then
      begin
        WriteBack(Colds[c]);
        Emitter.WriteBytes(Colds[c].Lo, PtrUInt(Colds[c].Hi) - PtrUInt(Colds[c].Lo));
        for k := 0 to High(Colds[c].Spills) do
          with Colds[c].Spills[k] do
            if InXMM then Load_Float_Operand(Emitter, Local, Xmm)
            else          Load_Int_Operand(Emitter, Local, Gpr);
        JumpBack(Colds[c].Resume);
        Continue;
      end;

      if Colds[c].Kind = ckDivMinusOne then
      begin
        ok := nil;
        if BaseJITType((CodeList+i)^.Args[0].BaseType) = xtInt64 then
        begin
          lowest := Low(Int64);
          Emitter.MOV_Reg_Imm64(rdx, lowest);
          Emitter.CMP_Reg_Reg(rax, rdx);
          ok := Emitter.Jcc_Rel32(je);
        end;
        Emitter.NEG_Reg(rax);
        Emitter.XOR_Reg_Reg(rdx, rdx);
        JumpBack(Colds[c].Resume);
        if ok = nil then Continue;
        Here(ok);
        Colds[c].Kind   := ckExec;
        Colds[c].Resume := nil;
      end;

      {$IFDEF EXPRESS}
      case Colds[c].Kind of
        ckExec:       BailOut();
        ckCallRaised: JumpBack(Labels[Count]);
        ckOverflow:
          begin
            Emitter.MOV_Reg_Imm64(rax, JIT_STACK_OVERFLOW);
            JumpBack(Labels[Count]);
          end;
      end;
      {$ELSE}
      case Colds[c].Kind of
        ckGrowArgs:
          begin
            Emitter.WriteBytes([$49, $BA]);                 // mov r10, JitGrowThunk
            Emitter.WriteBytes(@JitGrowThunk, 8);
            Emitter.WriteBytes([$41, $FF, $D2]);            // call r10
            JumpBack(Colds[c].Resume);
            Continue;
          end;
        ckExec:
          begin
            // The FFI runs simple blocks without a JitCtx, and can go on in
            // the interpreter
            Emitter.MOV_Reg_JitCtx(rax);
            Emitter.TEST_Reg_Reg(rax, rax);
            ok := Emitter.Jcc_Rel32(jne);
            BailOut();
            Here(ok);
            CallHelper(@JitExec, NewOp((CodeList+i)^));
            if Colds[c].Resume <> nil then
            begin
              Emitter.TEST_Reg_Reg(rax, rax);
              JumpToNode(Emitter.Jcc_Rel32(js), node);
              ReloadAll();
              JumpBack(Colds[c].Resume);
              Continue;
            end;
          end;
        ckStop:
          begin
            CallHelper(@JitStop, NewOp((CodeList+i)^));
            Emitter.TEST_Reg_Reg(rax, rax);
            JumpToNode(Emitter.Jcc_Rel32(js), node);
            ReloadAll();
            JumpBack(Colds[c].Resume);
            Continue;
          end;
        ckCallRaised:
          CallLocHelper(@JitCallRaised);
        ckNoEntry:
          begin
            EmitUnknownCall();
            ok := Emitter.Jcc_Rel32(js);
            ReloadAll();
            JumpBack(Colds[c].Resume);
            Here(ok);
            CallLocHelper(@JitCallRaised);
          end;
        ckDynReturn:
          begin
            Emitter.CMP_Reg_Imm32(rax, JIT_NOT_CALLED);
            ok := Emitter.Jcc_Rel32(jne);
            EmitUnknownCall();
            raised := Emitter.Jcc_Rel32(js);
            ReloadAll();
            JumpBack(Colds[c].Resume);
            Here(ok);
            Here(raised);
            CallLocHelper(@JitCallRaised);
          end;
        ckOverflow:
          CallLocHelper(@JitOverflow);
        ckFault:
          begin
            Colds[c].Resume := Emitter.CurrentPosition;
            WriteBack(Colds[c]);
            // without a JitCtx it is the FFI's to handle: fault again, here
            Emitter.MOV_Reg_JitCtx(rax);
            Emitter.TEST_Reg_Reg(rax, rax);
            ok := Emitter.Jcc_Rel32(jne);
            Emitter.MOV_Reg_Mem_i64(rax, rax, 0);
            Here(ok);
            CallLocHelper(@JitFaulted);
          end;
      end;
      JumpToNode(Emitter.JMP_Rel32, node);
      {$ENDIF}
    end;
  end;

  // The jumps to handlers: what the interpreter does between a raise and the
  // handler. Without a handler here the block returns JIT_RAISED.
  procedure EmitHandlers();
  {$IFNDEF EXPRESS}
  var
    n, k, node, at: Int32;
    entry: TBytecodeInstruction;
    loc: PInt32;
  begin
    n := 0;
    while n <= High(NodePatches) do
    begin
      node := NodePatches[n].TargetBCIndex;
      tgt := nil;
      for k := 0 to High(NodeCode) do
        if NodeCode[k].Node = node then tgt := NodeCode[k].Code;

      if tgt = nil then
      begin
        tgt := Emitter.CurrentPosition;
        SetLength(NodeCode, Length(NodeCode) + 1);
        NodeCode[High(NodeCode)].Node := node;
        NodeCode[High(NodeCode)].Code := tgt;
        if node < 0 then
        begin
          Emitter.MOV_Reg_Imm64(rax, JIT_RAISED);
          loc  := Emitter.JMP_Rel32;
          loc^ := PtrInt(Labels[Count]) - PtrInt(loc) - 4;
        end else
        begin
          at := TryNodes[node].Handler;
          FillChar(entry, SizeOf(entry), 0);
          entry.Args[0].Data.Addr := TrySlot(node);
          entry.Args[1].Data.Arg  := Ord(TryNodes[node].IsFinally);
          entry.Args[2].Data.Arg  := Ord(NativeBC^.Code.Data[at].Code = bcGET_EXCEPTION);
          i := at - First;
          CallHelper(@JitEnterHandler, NewOp(entry));
          Emitter.TEST_Reg_Reg(rax, rax);
          JumpToNode(Emitter.Jcc_Rel32(js), TryNodes[node].Parent);
          ReloadAll();
          loc  := Emitter.JMP_Rel32;
          loc^ := PtrInt(Labels[at - First]) - PtrInt(loc) - 4;
        end;
      end;
      NodePatches[n].PatchLocation^ := PtrInt(tgt) - PtrInt(NodePatches[n].PatchLocation) - 4;
      Inc(n);
    end;
  end;
  {$ELSE}
  begin
  end;
  {$ENDIF}

  procedure MarkSpill(At: PtrInt);
  begin
    if (At >= 0) and (At <= Count) then SpillAt[At] := True;
  end;

  // Does a basic block start here?
  function StartsBlock(At: Int32): Boolean;
  begin
    Result := (At = 0) or SpillAt[At] or LoopHeaders[At] or
              ((CodeList+At-1)^.Code in [bcJZ, bcJNZ, bcJNIL, bcRELJMP, bcJTABLE, bcJTABLE32, bcRET]);
  end;

  function IsPlain(At: Int32): Boolean;
  begin
    Result := (Host[At] = hoNone) and HasPlainOperands((CodeList+At)^.Code);
  end;

  // Copies the block's code, to change it, and lists its locals
  procedure CollectLocals();
  var at, k, n, size: Int32;
  begin
    SetLength(OwnCode, Count);
    n := 0;
    for at := 0 to Count - 1 do
    begin
      OwnCode[at] := (CodeList+at)^;
      Inc(n, OwnCode[at].nArgs);
      // where FoldAddresses puts an offset
      if OwnCode[at].Code in [bcDREF, bcDREF32, bcDREF64, bcSTORE..bcSTOREF64_f64] then
        OwnCode[at].Args[3].Data.Arg := 0
      else if OwnCode[at].Code in [bcFMAD64_64..bcFMA_u64] then
        OwnCode[at].Args[4].Data.Arg := 0;
    end;
    CodeList := @OwnCode[0];

    size := 16;
    while size < 2 * n do size := size * 2;
    SetLength(Locals.Slots, size);
    for k := 0 to size - 1 do Locals.Slots[k] := 0;
    SetLength(Locals.Items, n);
    Locals.Count := 0;
    for at := 0 to Count - 1 do
      for k := 0 to Min(OwnCode[at].nArgs, Length(OwnCode[at].Args)) - 1 do
        if OwnCode[at].Args[k].Pos = mpLocal then
          Locals.Add(OwnCode[at].Args[k].Data.Addr);
    for k := 0 to Locals.Count - 1 do
      Locals.Items[k].InMemory := (Locals.Items[k].Offset < 0) or InFrameRanges(inMemory, Locals.Items[k].Offset);
  end;

  // `P^.A[1].B` is a chain of additions of constants to P, and a load from
  // where that ends. Each of them is made relative to the start of the chain,
  // which leaves the ones in between without a use (see FindTemps).
  procedure FoldAddresses();
  var
    at, k, t, base, group: Int32;
    disp, value: Int64;
    fixed: Boolean;
    p: PBytecodeInstruction;

    function Is64(const Op: TOperand): Boolean;
    begin
      Result := BaseJITType(Op.BaseType) in [xtInt64, xtUInt64];
    end;

    // Is Op a local with a value that is known as base + disp?
    function Known(const Op: TOperand): Boolean;
    begin
      Result := False;
      if Op.Pos <> mpLocal then Exit;
      t := Locals.Find(Op.Data.Addr);
      if (Locals.Items[t].DefAt < 0) or (Locals.Items[t].DefBase < 0) or (Locals.Items[t].DefGroup <> group) or
         (Locals.Items[t].WrittenAt <> Locals.Items[t].DefAt) then Exit;
      base := Locals.Items[t].DefBase;
      disp := Locals.Items[t].DefDisp;
      Result := Locals.Items[base].WrittenAt <= Locals.Items[t].DefAt;
    end;

    // Is Op a constant, or a local that is known to hold one?
    function Fixed64(const Op: TOperand; out V: Int64): Boolean;
    var q: Int32;
    begin
      V := 0;
      if not Is64(Op) then Exit(False);
      if Op.Pos = mpConst then
      begin
        V := PInt64(MemBases[mpConst] + Op.Data.Addr)^;
        Exit(True);
      end;
      if Op.Pos <> mpLocal then Exit(False);
      q := Locals.Find(Op.Data.Addr);
      Result := (Locals.Items[q].DefAt >= 0) and (Locals.Items[q].DefBase < 0) and
                (Locals.Items[q].DefGroup = group) and (Locals.Items[q].WrittenAt = Locals.Items[q].DefAt);
      if Result then V := Locals.Items[q].DefDisp;
    end;

  begin
    group := 0;
    for at := 0 to Count - 1 do
    begin
      if StartsBlock(at) then Inc(group);
      p := @OwnCode[at];
      // a call, say, may write any of them
      if not IsPlain(at) then
      begin
        Inc(group);
        Continue;
      end;

      case p^.Code of
        bcDREF, bcDREF32, bcDREF64:
          if (BaseJITType(p^.Args[0].BaseType) <> xtUnknown) and Known(p^.Args[1]) then
          begin
            p^.Args[1].Data.Addr := Locals.Items[base].Offset;
            p^.Args[3].Data.Arg  := disp;
          end;
        bcSTORE..bcSTOREF64_f64:
          if (BaseJITType(p^.Args[0].BaseType) <> xtUnknown) and Known(p^.Args[0]) then
          begin
            p^.Args[0].Data.Addr := Locals.Items[base].Offset;
            p^.Args[3].Data.Arg  := disp;
          end;
        bcFMAD64_64..bcFMA_u64:
          if Known(p^.Args[2]) then
          begin
            p^.Args[2].Data.Addr := Locals.Items[base].Offset;
            p^.Args[4].Data.Arg  := disp;
          end;
      end;

      base  := -1;
      fixed := False;
      // `Inc(P)`: 1 * SizeOf(P^)
      if (p^.Code = bcMUL_i64) and (p^.Args[0].Pos = mpConst) and (p^.Args[1].Pos = mpConst) and
         (p^.Args[2].Pos = mpLocal) and Is64(p^.Args[2]) and Fixed64(p^.Args[0], disp) and Fixed64(p^.Args[1], value) and
         (Abs(disp) <= MAX_FOLDED_OFFSET) and (Abs(value) <= MAX_FOLDED_OFFSET) then
      begin
        disp  := disp * value;
        fixed := True;
      end;

      if (p^.Code = bcADD_i64) and (p^.Args[0].Pos = mpLocal) and (p^.Args[2].Pos = mpLocal) and
         Is64(p^.Args[0]) and Is64(p^.Args[2]) and Fixed64(p^.Args[1], value) then
      begin
        if not Known(p^.Args[0]) then
        begin
          base := Locals.Find(p^.Args[0].Data.Addr);
          disp := 0;
        end;
        if Abs(value) <= MAX_FOLDED_OFFSET then disp := disp + value
        else                                    disp := High(Int64);
        if (disp >= -MAX_FOLDED_OFFSET) and (disp <= MAX_FOLDED_OFFSET) then
        begin
          p^.Args[0].Data.Addr := Locals.Items[base].Offset;
          p^.Args[1].Pos       := mpImm;
          p^.Args[1].Data.Arg  := disp;
        end else
          base := -1;
      end;

      for k := 0 to p^.nArgs - 1 do
        if (p^.Args[k].Pos = mpLocal) and (OperandUse(p^.Code, k) <> ouRead) then
          Locals.Items[Locals.Find(p^.Args[k].Data.Addr)].WrittenAt := at;

      if fixed then
      begin
        t := Locals.Find(p^.Args[2].Data.Addr);
        if not Locals.Items[t].InMemory then
        begin
          Locals.Items[t].DefAt    := at;
          Locals.Items[t].DefBase  := -1;
          Locals.Items[t].DefDisp  := disp;
          Locals.Items[t].DefGroup := group;
        end;
      end
      else if base >= 0 then
      begin
        t := Locals.Find(p^.Args[2].Data.Addr);
        if (t <> base) and not Locals.Items[t].InMemory and not Locals.Items[base].InMemory then
        begin
          Locals.Items[t].DefAt    := at;
          Locals.Items[t].DefBase  := base;
          Locals.Items[t].DefDisp  := disp;
          Locals.Items[t].DefGroup := group;
        end;
      end;
    end;
  end;

  function IsInt64Local(const Op: TOperand): Boolean;
  begin
    Result := (Op.Pos = mpLocal) and (BaseJITType(Op.BaseType) in [xtInt64, xtUInt64]);
  end;

  // A temporary holds nothing anyone reads once the basic block is past its
  // last use of it, so it need not be written back to the frame then. In a
  // whole function only: the interpreter may go on with what a trace leaves.
  procedure FindTemps();
  var
    at, k, t, block, from: Int32;
    disp: Int64;
    unknownFrom: PtrInt;
    p: PBytecodeInstruction;
    Written: array of Int32;   // the basic block that last wrote each local
    Reads: array of Int32;     // how many operands read each local

    procedure NotTemps(Lo, Size: PtrInt);
    var q: Int32; o: PtrInt;
    begin
      if Size > 64 then
      begin
        for q := 0 to Locals.Count - 1 do
          if (Locals.Items[q].Offset + 8 > Lo) and (Locals.Items[q].Offset < Lo + Size) then
            Locals.Items[q].IsTemp := False;
        Exit;
      end;
      o := Lo - 7;
      while o < Lo + Size do
      begin
        q := Locals.Find(o);
        if q >= 0 then Locals.Items[q].IsTemp := False;
        Inc(o);
      end;
    end;

    // How much of the frame operand k may stand for, -1: not known
    function OperandSize(k: Int32): PtrInt;
    var nf, n: Int32; pop: PBytecodeInstruction;
    begin
      Result := XprTypeSize[p^.Args[k].BaseType];
      case p^.Code of
        bcPUSHREF, bcPOPH, bcADDR: Result := SizeOf(Pointer); // (what ADDR points at is in inMemory)
        bcFILL:   Result := p^.Args[1].Data.Addr;
        bcPOP:    Result := p^.Args[0].Data.Addr;
        bcDREF:   if k = 0 then Result := p^.Args[2].Data.Addr;
        bcMOV, bcSTORE:
          if Result < 0 then Result := p^.Args[2].Data.i32;
        bcCALL:
          if (p^.RefArgs and (1 shl k)) <> 0 then
            Result := SizeOf(Pointer)
          else if (Result < 0) and (k > 0) and (p^.Args[0].Pos = mpGlobal) then
          begin
            nf := NativeCalleeFrame(NativeBC^, p^.Args[0].Data.Addr);
            if nf < 0 then Exit;
            n := 0;
            while NativeBC^.Code.Data[nf + 1 + n].Code in [bcPOP, bcPOPH] do Inc(n);
            if (k > n) then Exit;
            pop := @NativeBC^.Code.Data[nf + n - k + 1];
            // by reference: the callee writes to it
            if pop^.Code = bcPOP then Result := pop^.Args[0].Data.Addr
            else if pop^.nArgs > 1 then Result := Max(8, pop^.Args[1].Data.Addr);
          end;
      end;
    end;

  begin
    SetLength(Written, Locals.Count);
    SetLength(Reads, Locals.Count);
    for t := 0 to Locals.Count - 1 do
    begin
      Written[t] := -1;
      Reads[t]   := 0;
      if Locals.Items[t].InMemory then Locals.Items[t].IsTemp := False;
    end;

    unknownFrom := High(PtrInt);
    block := 0;
    for at := 0 to Count - 1 do
    begin
      if StartsBlock(at) then Inc(block);
      p := @OwnCode[at];
      if p^.Code = bcPUSH_FP then unknownFrom := Low(PtrInt); // all of the frame
      for k := 0 to Min(p^.nArgs, Length(p^.Args)) - 1 do
      begin
        if p^.Args[k].Pos <> mpLocal then Continue;
        if not IsPlain(at) or
           ((BaseJITType(p^.Args[k].BaseType) = xtUnknown) and not IsAddressOperand(p^.Code, k)) then
        begin
          if OperandSize(k) >= 0 then
            NotTemps(p^.Args[k].Data.Addr, OperandSize(k))
          else
            unknownFrom := Min(unknownFrom, p^.Args[k].Data.Addr);
        end
        else if OperandUse(p^.Code, k) <> ouWrite then
        begin
          t := Locals.Find(p^.Args[k].Data.Addr);
          Inc(Reads[t]);
          if Written[t] <> block then Locals.Items[t].IsTemp := False;
        end;
      end;
      if IsPlain(at) then
        for k := 0 to p^.nArgs - 1 do
          if (p^.Args[k].Pos = mpLocal) and (OperandUse(p^.Code, k) = ouWrite) then
            Written[Locals.Find(p^.Args[k].Data.Addr)] := block;
    end;
    if unknownFrom < High(PtrInt) then
      for t := 0 to Locals.Count - 1 do
        if Locals.Items[t].Offset >= unknownFrom - 7 then Locals.Items[t].IsTemp := False;

    // One that is written and never read may be the header of a static array,
    // which is reached through the address of the items after it. Not so what
    // FoldAddresses left without a use.
    for t := 0 to Locals.Count - 1 do
      if (Reads[t] = 0) and (Locals.Items[t].DefAt < 0) then Locals.Items[t].IsTemp := False;

    // the additions FoldAddresses left without a use
    for at := 0 to Count - 1 do
    begin
      p := @OwnCode[at];
      if IsPlain(at) and (((p^.Code = bcADD_i64) and (p^.Args[1].Pos = mpImm)) or
                          ((p^.Code = bcMUL_i64) and (p^.Args[0].Pos = mpConst) and (p^.Args[1].Pos = mpConst))) then
      begin
        t := Locals.Find(p^.Args[2].Data.Addr);
        if Locals.Items[t].IsTemp and (Reads[t] = 0) then
        begin
          p^.Code := bcNOOP;
          p^.nArgs := 0;
        end;
      end;
    end;

    // `(P + N)^` and `P[N]`: an addition, or the address of an item, for the
    // sake of the load right after it is part of the address there
    for at := 0 to Count - 2 do
    begin
      p := @OwnCode[at];
      if not IsPlain(at) then Continue;
      if p^.Code = bcADD_i64 then
        k := 2
      else if p^.Code in [bcFMA_i8..bcFMA_u64] then
        k := 3
      else
        Continue;
      if p^.Args[k].Pos <> mpLocal then Continue;
      if (k = 2) and not (IsInt64Local(p^.Args[0]) and IsInt64Local(p^.Args[1])) then Continue;
      if (k = 3) and ((p^.Args[2].Pos <> mpLocal) or (p^.Args[1].Pos <> mpImm)) then Continue;
      t := Locals.Find(p^.Args[k].Data.Addr);
      if not Locals.Items[t].IsTemp or (Reads[t] <> 1) then Continue;

      k := at + 1;
      while (k < Count - 1) and (OwnCode[k].Code = bcNOOP) and not StartsBlock(k) do Inc(k);
      if StartsBlock(k) or not IsPlain(k) then Continue;
      if not (OwnCode[k].Code in [bcDREF, bcDREF32, bcDREF64]) or (OwnCode[k].Args[1].Pos <> mpLocal) or
         (OwnCode[k].Args[1].Data.Addr <> Locals.Items[t].Offset) or (OwnCode[k].Args[0].Pos <> mpLocal) or
         (BaseJITType(OwnCode[k].Args[0].BaseType) = xtUnknown) then Continue;

      disp := OwnCode[k].Args[3].Data.Arg;
      if p^.Code <> bcADD_i64 then
      begin
        disp := disp + p^.Args[4].Data.Arg;
        if (disp < -MAX_FOLDED_OFFSET) or (disp > MAX_FOLDED_OFFSET) then Continue;
      end;
      OwnCode[k].Args[4].Data.Arg := disp;
      OwnCode[k].Args[3]          := OwnCode[k].Args[0];
      if p^.Code = bcADD_i64 then
      begin
        OwnCode[k].Args[2]          := p^.Args[0];
        OwnCode[k].Args[1].Pos      := mpImm;
        OwnCode[k].Args[1].Data.Arg := 1;
        OwnCode[k].Args[0]          := p^.Args[1];
      end else
      begin
        OwnCode[k].Args[2] := p^.Args[2];
        OwnCode[k].Args[1] := p^.Args[1];
        OwnCode[k].Args[0] := p^.Args[0];
      end;
      OwnCode[k].Code  := bcFMAD64_64;
      OwnCode[k].nArgs := 4;
      p^.Code  := bcNOOP;
      p^.nArgs := 0;
    end;
  end;

  // At the start of a basic block: where each temporary is used last in it
  procedure FindLastUses(At: Int32);
  var k, t: Int32;
  begin
    repeat
      if IsPlain(At) then
        for k := 0 to OwnCode[At].nArgs - 1 do
          if OwnCode[At].Args[k].Pos = mpLocal then
          begin
            t := Locals.Find(OwnCode[At].Args[k].Data.Addr);
            Locals.Items[t].LastUse := At;
          end;
      Inc(At);
    until (At >= Count) or StartsBlock(At);
  end;

  // Forgets the temporaries whose last use was before At
  procedure DropTemps(At: Int32);
  var k, t: Int32; offset: Int64; x: EXMMReg; held: TOperand;
  begin
    if not HasTemps then Exit;
    for k := 0 to GPR_POOL_HIGH do
      if GPRAlloc.HeldLocal(k, offset) then
      begin
        t := Locals.Find(offset);
        if (t >= 0) and Locals.Items[t].IsTemp and (Locals.Items[t].LastUse < At) then
          GPRAlloc.Drop(k);
      end;
    for x := Low(EXMMReg) to High(EXMMReg) do
      if not XMMAlloc.IsVIPReg(x) and XMMAlloc.CachedLocal(x, held) then
      begin
        t := Locals.Find(held.Data.Addr);
        if (t >= 0) and Locals.Items[t].IsTemp and (Locals.Items[t].LastUse < At) then
          XMMAlloc.Drop(x);
      end;
  end;

  // The block's code as XMMAlloc is to see it when it picks the variables that
  // have a register throughout: a temporary has no use for one
  procedure HideTemps();
  var at, k, t: Int32;
  begin
    SetLength(Shown, Count);
    for at := 0 to Count - 1 do
    begin
      Shown[at] := OwnCode[at];
      for k := 0 to Min(Shown[at].nArgs, Length(Shown[at].Args)) - 1 do
        if (Shown[at].Args[k].Pos = mpLocal) and (BaseJITType(Shown[at].Args[k].BaseType) in [xtSingle, xtDouble]) then
        begin
          t := Locals.Find(Shown[at].Args[k].Data.Addr);
          if (t >= 0) and Locals.Items[t].IsTemp then Shown[at].Args[k].Pos := mpUnknown;
        end;
    end;
  end;

  // Reg holds operand Arg of the current instruction: may it be overwritten?
  function ReleaseFloat(const Arg: TOperand; Reg: EXMMReg): Boolean;
  var t: Int32; held: TOperand;
  begin
    Result := False;
    if not HasTemps or (Arg.Pos <> mpLocal) or XMMAlloc.IsVIPReg(Reg) then Exit;
    if not XMMAlloc.CachedLocal(Reg, held) or (held.Data.Addr <> Arg.Data.Addr) then Exit;
    t := Locals.Find(Arg.Data.Addr);
    if (t < 0) or not Locals.Items[t].IsTemp or (Locals.Items[t].LastUse > i) then Exit;
    XMMAlloc.Drop(Reg);
    Result := True;
  end;

  // Reg holds operand Arg of the current instruction. If that is a temporary
  // nobody needs after it, the register is free for the result: it is taken
  // out of Excl.
  function Release(const Arg: TOperand; Reg: EReg; var Excl: Byte): Boolean;
  var k, t: Int32; offset: Int64;
  begin
    Result := False;
    if not HasTemps or (Arg.Pos <> mpLocal) then Exit;
    k := 0;
    while (k <= GPR_POOL_HIGH) and (GPRAlloc.MaskOf(Reg) <> 1 shl k) do Inc(k);
    if (k > GPR_POOL_HIGH) or not GPRAlloc.HeldLocal(k, offset) or (offset <> Arg.Data.Addr) then Exit;
    t := Locals.Find(offset);
    if (t < 0) or not Locals.Items[t].IsTemp or (Locals.Items[t].LastUse > i) then Exit;
    GPRAlloc.Drop(k);
    Excl   := Excl and not GPRAlloc.MaskOf(Reg);
    Result := True;
  end;

  // `A and B` as a condition stores A in a flag that the end of the condition
  // tests again. Moves each comparison next to its jump, as the flag itself,
  // and sends the jump where the second test would.
  procedure ThreadConditions();
  var
    at, k, t, n: Int32;
    IsTarget: array of Boolean;
    moved: TBytecodeInstruction;

    function SameLocal(const A, B: TOperand): Boolean;
    begin
      Result := (A.Pos = mpLocal) and (B.Pos = mpLocal) and (A.Data.Addr = B.Data.Addr);
    end;

    function UsesOf(Addr: PtrInt): Int32;
    var m, a: Int32;
    begin
      Result := 0;
      for m := 0 to Count - 1 do
        for a := 0 to Min(Threaded[m].nArgs, Length(Threaded[m].Args)) - 1 do
          if (Threaded[m].Args[a].Pos = mpLocal) and (Abs(Threaded[m].Args[a].Data.Addr - Addr) < 8) then
            Inc(Result);
    end;

  begin
    SetLength(Threaded, Count);
    SetLength(IsTarget, Count + 1);
    for at := 0 to Count do IsTarget[at] := False;
    for at := 0 to Count - 1 do
    begin
      Threaded[at] := (CodeList+at)^;
      t := -1;
      case Threaded[at].Code of
        bcJZ, bcJNZ, bcJNIL: t := at + Threaded[at].Args[1].Data.i32 + 1;
        bcRELJMP:            t := at + Threaded[at].Args[0].Data.i32 + 1;
        bcIncTry:            t := Threaded[at].Args[0].Data.i32 - First;
      end;
      if (t >= 0) and (t <= Count) then IsTarget[t] := True;
    end;
    CodeList := @Threaded[0];

    for at := 1 to Count - 2 do
      if (Threaded[at].Code = bcMOV8) and (Threaded[at + 1].Code in [bcJZ, bcJNZ]) and
         (Threaded[at - 1].Code in [bcEQ..bcLTE, bcEQ_i32..bcLTE_f64]) and
         (Host[at - 1] = hoNone) and (Host[at] = hoNone) and (Host[at + 1] = hoNone) and
         not IsTarget[at] and not IsTarget[at + 1] and
         SameLocal(Threaded[at - 1].Args[2], Threaded[at].Args[1]) and
         SameLocal(Threaded[at].Args[0], Threaded[at + 1].Args[0]) and
         (Threaded[at].Args[0].BaseType = Threaded[at - 1].Args[2].BaseType) and
         not HasGlobals(Threaded[at - 1]) and // (GlobalSlot goes by the instruction's index)
         not InFrameRanges(AliasList, Threaded[at].Args[1].Data.Addr) and
         (UsesOf(Threaded[at].Args[1].Data.Addr) = 2) then
      begin
        moved              := Threaded[at - 1];
        moved.Args[2]      := Threaded[at].Args[0];
        Threaded[at]       := moved;
        Threaded[at - 1].Code  := bcNOOP;
        Threaded[at - 1].nArgs := 0;
      end;

    for at := 0 to Count - 1 do
      if (Threaded[at].Code in [bcJZ, bcJNZ]) and (Threaded[at].Args[0].Pos = mpLocal) then
        for n := 1 to 16 do
        begin
          t := at + Threaded[at].Args[1].Data.i32 + 1;
          if (t < 0) or (t >= Count) or (t = at) or not (Threaded[t].Code in [bcJZ, bcJNZ]) or
             not SameLocal(Threaded[t].Args[0], Threaded[at].Args[0]) or
             (Threaded[t].Args[0].BaseType <> Threaded[at].Args[0].BaseType) then Break;
          if Threaded[t].Code = Threaded[at].Code then k := t + Threaded[t].Args[1].Data.i32 + 1
          else                                         k := t + 1;
          if (k < 0) or (k >= Count) then Break;
          Threaded[at].Args[1].Data.i32 := k - at - 1;
        end;
  end;

  // An integer constant that fits an instruction
  function SmallConst(const Arg: TOperand; out Value: Int32): Boolean;
  var v: Int64; p: PByte;
  begin
    Value := 0;
    if Arg.Pos <> mpConst then Exit(False);
    p := MemBases[mpConst] + Arg.Data.Addr;
    case BaseJITType(Arg.BaseType) of
      xtInt8:   v := PInt8(p)^;
      xtInt16:  v := PInt16(p)^;
      xtInt32:  v := PInt32(p)^;
      xtInt64:  v := PInt64(p)^;
      xtUInt8:  v := PUInt8(p)^;
      xtUInt16: v := PUInt16(p)^;
      xtUInt32: v := PUInt32(p)^;
      else      Exit(False);
    end;
    Result := (v >= -MAX_FOLDED_OFFSET) and (v <= MAX_FOLDED_OFFSET);
    if Result then Value := Int32(v);
  end;

  // The current comparison is made for the jump right after it, and nothing else
  function ForNextJump(): Boolean;
  var t: Int32;
  begin
    Result := False;
    if not HasTemps or not CanJMP or (i + 1 >= Count) or (bc.Args[2].Pos <> mpLocal) or
       (standIns <> 0) or (globalDest.Pos <> mpUnknown) or StartsBlock(i + 1) or (Host[i + 1] <> hoNone) then Exit;
    if not (OwnCode[i + 1].Code in [bcJZ, bcJNZ]) or (OwnCode[i + 1].Args[0].Pos <> mpLocal) or
       (OwnCode[i + 1].Args[0].Data.Addr <> bc.Args[2].Data.Addr) then Exit;
    t := Locals.Find(bc.Args[2].Data.Addr);
    Result := (t >= 0) and Locals.Items[t].IsTemp and (Locals.Items[t].LastUse = i + 1);
  end;

  // The condition a comparison is true on
  function ConditionOf(Code: EBytecode; Unsigned: Boolean): EJccCondition;
  begin
    case Code of
      bcEQ, bcEQ_i32..bcEQ_f64: Result := je;
      bcNE, bcNE_i32..bcNE_f64: Result := jne;
      bcLT, bcLT_i32..bcLT_f64:    if Unsigned then Result := jb  else Result := jl;
      bcGT, bcGT_i32..bcGT_f64:    if Unsigned then Result := ja  else Result := jg;
      bcLTE, bcLTE_i32..bcLTE_f64: if Unsigned then Result := jbe else Result := jle;
      else                         if Unsigned then Result := jae else Result := jge;
    end;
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
      if (First < 0) or not (NativeBC^.Code.Data[First + Target].Code in [bcRET, bcDecTry]) then
        JitLeaves := True;
      Result := Emitter.CurrentPosition;
      Emitter.MOV_Reg_Imm32(rax, Target + 1);
      exitJmp  := Emitter.JMP_Rel32;
      exitJmp^ := Int32(PtrInt(Labels[Count]) - PtrInt(exitJmp) - 4);
    end;
  end;

begin
  JitFailAt  := 0;
  JitLeaves  := False;
  JitOpCount := JitOpsKept; // a block given up on leaves its own

  // A bail-out resumes the interpreter at the failing instruction. The first
  // instruction of a trace is overwritten by bcJIT, so resuming there would
  // re-enter this block forever: leave such a trace to the interpreter.
  if (Count > 0) and not JIT_HOST_OPS and JitCanBail(CodeList^, MemBases[mpConst]) then
    Exit(nil);

  isBody    := FrameSize >= 0;
  First     := -1;
  AliasList := nil;
  if NativeBC <> nil then
  begin
    First := (PtrUInt(CodeList) - PtrUInt(@NativeBC^.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    if AliasOf[First] >= 0 then AliasList := Aliases[AliasOf[First]];
  end;
  hasCalls := False;
  usesCtx  := JIT_HOST_OPS and (Count > 0) and JitCanBail(CodeList^, MemBases[mpConst]);
  saveArgs := False;
  SetLength(Host, Count);
  for i := 0 to Count-1 do
  begin
    Host[i] := hoNone;
    if NativeBC <> nil then
      JitOp(NativeBC^, First + i, True, Host[i]);
    code := (CodeList+i)^.Code;
    if code in [bcCALL, bcINVOKE, bcINVOKE_VIRTUAL] then hasCalls := True;
    if not (Host[i] in [hoNone, hoReraise]) then usesCtx := True; 
    if Host[i] in [hoPush, hoCall, hoRaise] then saveArgs := True;
    if isBody and (code in [bcDECLOCK, bcREFCNT]) and ((CodeList+i)^.Args[0].BaseType = xtClass) then
      usesCtx := True;
    {$IFNDEF EXPRESS}
    // a loop: EmitStopCheck
    if (code = bcRELJMP) and ((CodeList+i)^.Args[0].Data.i32 < 0) or
       (code in [bcJZ, bcJNZ, bcJNIL]) and ((CodeList+i)^.Args[1].Data.i32 < 0) then
      usesCtx := True;
    {$ENDIF}
  end;
  usesCtx    := usesCtx or hasCalls;
  saveArgs   := saveArgs or hasCalls;
  JitUsesCtx := usesCtx;

  if isBody and (First >= 0) then ThreadConditions();

  MaxSize := CodeBound();
  ExecMem := NewCode(MaxSize);
  CaseTables := nil;
  if ExecMem = nil then Exit(nil);
  ColdCount   := 0;
  NodePatches := nil;
  NodeCode    := nil;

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
      else if not isBody then
        MarkSpill(i);
    end
    // any other jump (a break, say): its target is entered with nothing in
    // the registers, like the targets above
    else if bc.Code = bcRELJMP then
      MarkSpill(i + bc.Args[0].Data.i32 + 1)
    else if isBody and (bc.Code = bcIncTry) then
      MarkSpill(bc.Args[0].Data.i32 - First);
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
  // JitCtx.HostStack is the way back for calls to the host.
  if hasCalls then
  begin
    {$IFDEF WINDOWS}
    Emitter.WriteBytes([$48, $8B, $42, $18]);   // mov rax, [rdx+24]  JitCtx.AltStackTop
    Emitter.WriteBytes([$FF, $72, $28]);        // push [rdx+40]      JitCtx.HostStack
    Emitter.WriteBytes([$52]);                  // push rdx
    Emitter.WriteBytes([$48, $89, $62, $28]);   // mov [rdx+40], rsp
    {$ELSE}
    Emitter.WriteBytes([$48, $8B, $46, $18]);   // mov rax, [rsi+24]  JitCtx.AltStackTop
    Emitter.WriteBytes([$FF, $76, $28]);        // push [rsi+40]      JitCtx.HostStack
    Emitter.WriteBytes([$56]);                  // push rsi
    Emitter.WriteBytes([$48, $89, $66, $28]);   // mov [rsi+40], rsp
    {$ENDIF}
    Emitter.WriteBytes([$48, $89, $60, $F0]);   // mov [rax-16], rsp
    Emitter.WriteBytes([$48, $8D, $60, $F0]);   // lea rsp, [rax-16]
    Emitter.WriteBytes([$E8, $06, 0, 0, 0]);    // call body (past the next five)
    Emitter.WriteBytes([$5C]);                  // pop rsp: back on the caller's stack
    Emitter.WriteBytes([$5A]);                  // pop rdx            JitCtx
    Emitter.WriteBytes([$8F, $42, $28]);        // pop [rdx+40]
    Emitter.WriteBytes([$C3]);                  // ret
    Assert(Emitter.CurrentPosition - ExecMem = NATIVE_ENTRY_STUB);
  end;

  Emitter.Preamble;

  // none of these gets a register for the whole block
  Overlaid := FindOverlaid();
  inMemory := Copy(AliasList);
  SetLength(inMemory, Length(AliasList) + Length(Overlaid));
  for i := 0 to High(Overlaid) do
    inMemory[Length(AliasList) + i] := Overlaid[i];

  HasTemps  := False;
  LocalsEnd := 0;
  HasCase   := False;
  if First >= 0 then
  begin
    CollectLocals();
    for i := 0 to Count - 1 do
      if OwnCode[i].Code in [bcJTABLE, bcJTABLE32] then HasCase := True;
    for i := 0 to Locals.Count - 1 do
      if Locals.Items[i].Offset < MAX_FOLDED_OFFSET then
        LocalsEnd := Max(LocalsEnd, Int32(Locals.Items[i].Offset) + SizeOf(Int64));
    FoldAddresses();
    if isBody then
    begin
      FindTemps();
      HasTemps := True;
    end;
  end;

  XMMAlloc.Init(@Emitter);
  XMMAlloc.InvalidateAll;
  if HasTemps then
  begin
    HideTemps();
    XMMAlloc.AnalyzeTrace(@Shown[0], Count, Settings, inMemory);
    SetLength(Shown, 0);
  end else
    XMMAlloc.AnalyzeTrace(CodeList, Count, Settings, inMemory);

  GPRAlloc.Init(@Emitter);
  GPRAlloc.InvalidateAll;
  GPRAlloc.AnalyzeTrace(CodeList, Count, Settings, inMemory);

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
    if HasTemps then
    begin
      if StartsBlock(i) then FindLastUses(i);
      DropTemps(i);
      if (code = bcNOOP) and (Host[i] = hoNone) then Continue;
    end;
    standIns := 0;
    globalDest.Pos := mpUnknown;
    {$IFNDEF EXPRESS}
    if Host[i] <> hoNone then
    begin
      EmitHostOp();
      Continue;
    end;
    {$ENDIF}
    LoadGlobals();
    SyncOverlaid();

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
      access := Emitter.CurrentPosition;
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
      MarkAccess(access);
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
    else if code in [bcCALL, bcINVOKE] then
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
      // rsi, rdi, r14 and r15 are VIPs: only rax, rcx, after everything is written back
      GPRAlloc.RestoreVIPs;
      gA   := GPRAlloc.GetReg(bc.Args[0]);
      excl := 0;
      Release(bc.Args[0], gA, excl);
      GPRAlloc.SpillAll;
      XMMAlloc.SpillAllDirty;
      if gA <> rax then Emitter.MOV_Reg_Reg(rax, gA);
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
          DropTemps(i + 1);
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          if bc.Args[0].BaseType = xtBool then Emitter.TEST_Reg8_Reg8(gA)
          else                                 Emitter.TEST_Reg_Reg(gA, gA);
          //Emitter.TEST_Reg_Reg(gA, gA);
          EmitCondJump(je, i);
        end;
        bcJNZ: begin
          GPRAlloc.RestoreVIPs;
          gA := GPRAlloc.GetReg(bc.Args[0]);
          DropTemps(i + 1);
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          if bc.Args[0].BaseType = xtBool then Emitter.TEST_Reg8_Reg8(gA)
          else                                 Emitter.TEST_Reg_Reg(gA, gA);
          EmitCondJump(jne, i);
        end;
        bcJNIL: begin
          GPRAlloc.RestoreVIPs;
          ptr_arg := bc.Args[0];
          ptr_arg.BaseType := xtInt64;
          gA := GPRAlloc.GetReg(ptr_arg);
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          Emitter.TEST_Reg_Reg(gA, gA);
          EmitCondJump(je, i);
        end;
        bcRELJMP: begin
          GPRAlloc.RestoreVIPs;
          GPRAlloc.SpillAll;
          XMMAlloc.SpillAllDirty;
          if bc.Args[0].Data.i32 < 0 then EmitStopCheck();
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
          excl  := GPRAlloc.MaskOf(gA);
          if Release(bc.Args[1], gA, excl) then
            gDest := gA
          else
            gDest := GPRAlloc.GetResultReg(bc.Args[0], excl);
          if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
          GPRAlloc.SetResult(gDest, bc.Args[0]);
        end;

        bcSTORE, bcSTORE8..bcSTOREZX64_32:
        begin
          // Args[0] holds an address but carries
          // the pointee's type (ref vars, inlined ref params): load it as a
          // full pointer, and use its type only for the width of the store.
          ptr_arg := bc.Args[0];
          ptr_arg.BaseType := xtInt64;
          gA := GPRAlloc.GetReg(ptr_arg);
          gB := GPRAlloc.GetReg(bc.Args[1], GPRAlloc.MaskOf(gA));

          // tricky, writing a piece to a memory that may be held in a regiester
          // we have to spill first, all but what is not needed after this
          Release(ptr_arg, gA, excl);
          Release(bc.Args[1], gB, excl);
          k := -1;
          guard := not IsSafe_ArrayStore() and WorthGuard();
          if IsSafe_ArrayStore() or guard then
          begin
            SpillAliased();
            if guard then k := GuardStore(gA, bc.Args[3].Data.i32);
          end else
          begin
            GPRAlloc.SpillAll;
            XMMAlloc.SpillAllDirty;
          end;

          // only now can we write it
          access := Emitter.CurrentPosition;
          Store_Int_Result_To_Addr(Emitter, bc.Args[0], gB, gA, bc.Args[3].Data.i32);
          MarkAccess(access);
          if k >= 0 then EndStore(k);

          // followed by full register invalidation
          if not(IsSafe_ArrayStore()) and (k < 0) then
          begin
            GPRAlloc.InvalidateAllIncludingVIP;
            XMMAlloc.InvalidateAllIncludingVIP;
          end else
            ForgetAliased();
        end;

        bcEQ..bcLTE, bcEQ_i32..bcLTE_u64:
        begin
          if ForNextJump() then GPRAlloc.RestoreVIPs;
          gA   := GPRAlloc.GetReg(bc.Args[0]);
          excl := GPRAlloc.MaskOf(gA);
          if SmallConst(bc.Args[1], small) then
            Emitter.CMP_Reg_Imm32(gA, small)
          else begin
            gB   := GPRAlloc.GetReg(bc.Args[1], excl);
            excl := excl or GPRAlloc.MaskOf(gB);
            Emitter.CMP_Reg_Reg(gA, gB);
          end;

          if ForNextJump() then
          begin
            // the jump goes by the flags. Writing back does not change them.
            DropTemps(i + 2);
            GPRAlloc.SpillAll;
            XMMAlloc.SpillAllDirty;
            cond := ConditionOf(code, IsUnsigned(arg_type));
            if OwnCode[i + 1].Code = bcJZ then cond := EJccCondition(Ord(cond) xor 1);
            EmitCondJump(cond, i + 1);
            Labels[i + 1]    := Emitter.CurrentPosition;
            continue_count_i := 1;
            Continue;
          end;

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
          if bc.Args[1].Pos = mpImm then small := bc.Args[1].Data.i32; // from FoldAddresses
          if (bc.Args[1].Pos = mpImm) or SmallConst(bc.Args[1], small) then begin
            gA := GPRAlloc.GetReg(bc.Args[0]);
            if DestIsA(bc) then
            begin
              Emitter.ADD_Reg_Imm32(gA, small);
              GPRAlloc.SetResult(gA, bc.Args[2]);
            end else
            begin
              excl := GPRAlloc.MaskOf(gA);
              Release(bc.Args[0], gA, excl);
              gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
              Emitter.LEA_Reg_Disp(gDest, gA, small);
              GPRAlloc.SetResult(gDest, bc.Args[2]);
            end;
          end else if DestIsA(bc) then begin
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
            if Release(bc.Args[0], gA, excl) then gDest := gA
            else gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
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
            if Release(bc.Args[0], gA, excl) then gDest := gA
            else gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.SUB_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcMUL, bcMUL_i32, bcMUL_u32, bcMUL_i64, bcMUL_u64: begin
          if SmallConst(bc.Args[1], small) then begin
            gA    := GPRAlloc.GetReg(bc.Args[0]);
            excl  := GPRAlloc.MaskOf(gA);
            if DestIsA(bc) or Release(bc.Args[0], gA, excl) then gDest := gA
            else gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            Emitter.IMUL_Reg_Reg_Imm32(gDest, gA, small);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end else if DestIsA(bc) then begin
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
            if Release(bc.Args[0], gA, excl) then gDest := gA
            else gDest := GPRAlloc.GetResultReg(bc.Args[2], excl);
            if gDest <> gA then Emitter.MOV_Reg_Reg(gDest, gA);
            Emitter.IMUL_Reg_Reg(gDest, gB);
            GPRAlloc.SetResult(gDest, bc.Args[2]);
          end;
        end;

        bcDIV, bcDIV_i32, bcDIV_u32, bcDIV_i64, bcDIV_u64: begin
          EmitDivide(IsUnsigned(arg_type));
          GPRAlloc.SetResult(rax, bc.Args[2]);
        end;

        bcMOD, bcMOD_i32, bcMOD_u32, bcMOD_i64, bcMOD_u64: begin
          EmitDivide(IsUnsigned(arg_type));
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
            Load_Int_Operand(Emitter, bc.Args[1], rcx)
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
          disp := bc.Args[4].Data.i32;
          gA := GPRAlloc.GetReg(bc.Args[2]);
          gB := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gA));

          excl := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);

          gDest := GPRAlloc.GetResultReg(bc.Args[3], excl);

          if bc.Args[1].Data.i32 in [1,2,4,8] then begin
            Emitter.LEA_Indexed(gDest, gA, gB, bc.Args[1].Data.i32, disp);
          end else if (gDest <> gA) and (gDest <> gB) then begin
            // compute straight into the destination: no fourth register
            Emitter.IMUL_Reg_Reg_Imm32(gDest, gB, bc.Args[1].Data.i32);
            Emitter.ADD_Reg_Reg(gDest, gA);
            if disp <> 0 then Emitter.ADD_Reg_Imm32(gDest, disp);
          end else begin
            gC := GPRAlloc.GetScratch(excl or GPRAlloc.MaskOf(gDest));

            Emitter.IMUL_Reg_Reg_Imm32(gC, gB, bc.Args[1].Data.i32);
            Emitter.ADD_Reg_Reg(gC, gA);
            if disp <> 0 then Emitter.ADD_Reg_Imm32(gC, disp);
            Emitter.MOV_Reg_Reg(gDest, gC);

            GPRAlloc.ClearSlot(gC);
          end;

          GPRAlloc.SetResult(gDest, bc.Args[3]);
        end;

        bcUNIQUE_LIT:
        begin
          // The copy itself is left to the host: only a constant is copied,
          // and the copy is an ordinary string from then on.
          GPRAlloc.SpillAll;
          GPRAlloc.InvalidateAll;
          XMMAlloc.SpillAllDirty;
          XMMAlloc.InvalidateAll;

          Emitter.MOV_Reg_Mem_i64(rcx, rbx, bc.Args[0].Data.Addr);
          if bc.Args[1].Data.Arg <> 0 then
          begin
            access := Emitter.CurrentPosition;
            Emitter.MOV_Reg_Mem_i64(rcx, rcx, 0);
            MarkAccess(access);
          end;

          Emitter.TEST_Reg_Reg(rcx, rcx);
          loc := Emitter.Jcc_Rel32(je);
          // constant strings (Ref < 0) are the ones to copy
          Emitter.MOVSXD_Reg_Mem_i32(rdx, rcx, -XPR_STRREF_SIGN_OFF);
          Emitter.CMP_Reg_Imm32(rdx, 0);
          k := AddCold(ckExec, Emitter.Jcc_Rel32(jl));

          tgt := Emitter.CurrentPosition;
          loc^ := PtrInt(tgt) - PtrInt(loc) - 4;
          if JIT_HOST_OPS then Colds[k].Resume := tgt;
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
          AddCold(ckExec, Emitter.Jcc_Rel32(je)); // the host raises the error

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
          AddCold(ckExec, Emitter.Jcc_Rel32(ja));
        end;

        bcFMAD64_64, bcFMAD64_32, bcFMAD32_64, bcFMAD32_32: begin
          ptr_arg := bc.Args[2]; // an address, whatever its type
          ptr_arg.BaseType := xtInt64;
          gA   := GPRAlloc.GetReg(ptr_arg);
          gB   := GPRAlloc.GetReg(bc.Args[0], GPRAlloc.MaskOf(gA));
          excl := GPRAlloc.MaskOf(gA) or GPRAlloc.MaskOf(gB);

          disp  := bc.Args[4].Data.i32;
          gC    := gB;
          scale := 1;
          if bc.Args[1].Data.i32 in [1,2,4,8] then
            scale := bc.Args[1].Data.i32
          else begin
            gC := GPRAlloc.GetScratch(excl);
            Emitter.IMUL_Reg_Reg_Imm32(gC, gB, bc.Args[1].Data.i32);
            excl := excl or GPRAlloc.MaskOf(gC);
          end;

          SpillAliased();
          if bc.Args[3].BaseType in [xtSingle, xtDouble] then begin
            reg1   := XMMAlloc.Allocate;
            access := Emitter.CurrentPosition;
            Emitter.Load_Float_Indexed(bc.Args[3].BaseType, reg1, gA, gC, scale, disp);
            MarkAccess(access);
            XMMAlloc.SetResult(reg1, bc.Args[3]);
          end else begin
            if gC <> gB then gDest := gC
            else begin
              Release(ptr_arg, gA, excl);
              Release(bc.Args[0], gB, excl);
              gDest := GPRAlloc.GetResultReg(bc.Args[3], excl);
            end;
            access := Emitter.CurrentPosition;
            Emitter.Load_Int_Indexed(bc.Args[3].BaseType, gDest, gA, gC, scale, disp);
            MarkAccess(access);
            GPRAlloc.SetResult(gDest, bc.Args[3], True);
          end;
        end;

        bcDREF, bcDREF32, bcDREF64: begin
          // Args[1] is an address typed as its pointee: load all 64 bits
          ptr_arg := bc.Args[1];
          ptr_arg.BaseType := xtInt64;
          gA    := GPRAlloc.GetReg(ptr_arg);
          excl  := GPRAlloc.MaskOf(gA);
          Release(ptr_arg, gA, excl);
          gDest := GPRAlloc.GetResultReg(bc.Args[0], excl);
          SpillAliased();
          disp   := bc.Args[3].Data.i32;
          access := Emitter.CurrentPosition;
          case BaseJITType(bc.Args[0].BaseType) of
            xtInt8:   Emitter.MOVSX_Reg_Mem_i8(gDest, gA, disp);
            xtInt16:  Emitter.MOVSX_Reg_Mem_i16(gDest, gA, disp);
            xtInt32:  Emitter.MOVSXD_Reg_Mem_i32(gDest, gA, disp);
            xtUInt8:  Emitter.MOVZX_Reg_Mem_i8(gDest, gA, disp);
            xtUInt16: Emitter.MOVZX_Reg_Mem_i16(gDest, gA, disp);
            xtUInt32: Emitter.MOV_Reg_Mem_i32(gDest, gA, disp);
            else      Emitter.MOV_Reg_Mem_i64(gDest, gA, disp);
          end;
          MarkAccess(access);
          GPRAlloc.SetResult(gDest, bc.Args[0], True);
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
          guard := not IsSafe_ArrayStore() and WorthGuard();
          if not IsSafe_ArrayStore() and not guard then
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
          Release(ptr_arg, gA, excl);

          ptr_arg.BaseType := dest_type;
          reg1 := XMMAlloc.GetReg(val_arg);
          ReleaseFloat(val_arg, reg1);
          if val_type <> dest_type then begin
            //reg2 := XMMAlloc.Allocate;
            reg2 := XMMAlloc.GetFreeScratch(False, [reg1]);
            if dest_type = xtSingle then Emitter.CVTSD2SS_XMM_XMM(reg2, reg1)
            else                         Emitter.CVTSS2SD_XMM_XMM(reg2, reg1);
            reg1 := reg2;
          end;

          k := -1;
          if IsSafe_ArrayStore() or guard then SpillAliased();
          if guard then k := GuardStore(gA, bc.Args[3].Data.i32);
          access := Emitter.CurrentPosition;
          Store_Float_Result_To_Addr(Emitter, ptr_arg, reg1, gA, bc.Args[3].Data.i32);
          MarkAccess(access);
          if k >= 0 then EndStore(k);

          // followed by full register invalidation
          if not(IsSafe_ArrayStore()) and (k < 0) then
          begin
            GPRAlloc.InvalidateAllIncludingVIP;
            XMMAlloc.InvalidateAllIncludingVIP;
          end else
            ForgetAliased();
        end;

        bcSTORE, // float := small ints
        bcSTOREF32_i32, bcSTOREF32_u32, bcSTOREF32_i64, bcSTOREF32_u64,
        bcSTOREF64_i32, bcSTOREF64_u32, bcSTOREF64_i64, bcSTOREF64_u64:
        begin
          // tricky, writing a piece to a memory that may be held in a regiester
          // we have to spill first
          guard := not IsSafe_ArrayStore() and WorthGuard();
          if not IsSafe_ArrayStore() and not guard then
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
          k := -1;
          if IsSafe_ArrayStore() or guard then SpillAliased();
          if guard then k := GuardStore(gA, bc.Args[3].Data.i32);
          access := Emitter.CurrentPosition;
          Store_Float_Result_To_Addr(Emitter, ptr_arg, reg1, gA, bc.Args[3].Data.i32);
          MarkAccess(access);
          if k >= 0 then EndStore(k);

          // followed by full register invalidation
          if not(IsSafe_ArrayStore()) and (k < 0) then
          begin
            GPRAlloc.InvalidateAllIncludingVIP;
            XMMAlloc.InvalidateAllIncludingVIP;
          end else
            ForgetAliased();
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
             (bc.Args[0].Data.Addr <> bc.Args[2].Data.Addr) and
             ((reg1 = reg2) or not ReleaseFloat(bc.Args[0], reg1)) then begin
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
          SpillAliased();
          access := Emitter.CurrentPosition;
          if code = bcDREF32 then Emitter.MOVSS_XMM_Mem(reg1, gA, bc.Args[3].Data.i32)
          else                    Emitter.MOVSD_XMM_Mem(reg1, gA, bc.Args[3].Data.i32);
          MarkAccess(access);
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

  EmitColdCode();
  EmitHandlers();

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
  if TotalSize > MaxSize then
    raise RuntimeError.CreateFmt('JIT: a block of %d bytes does not fit in %d', [TotalSize, MaxSize]);
  for j := 0 to ColdCount - 1 do
    if Colds[j].Kind = ckFault then
    begin
      if JitFaultCount >= Length(JitFaults) then SetLength(JitFaults, JitFaultCount * 2 + 64);
      JitFaults[JitFaultCount].Lo   := Colds[j].Lo;
      JitFaults[JitFaultCount].Hi   := Colds[j].Hi;
      JitFaults[JitFaultCount].Code := Colds[j].Resume;
      Inc(JitFaultCount);
    end;
  KeepCode(TotalSize);
  JitOpsKept := JitOpCount;
  if hasCalls then
    Self.JitHasCalls := True;
  Result := ExecMem;
end;
