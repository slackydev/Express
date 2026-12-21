unit xpr.FrameInit;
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
  Which part of a function's frame must be zero when it is entered?

  A new frame holds whatever the last call left there. The tree sets most
  variables before they are used, but not all: a managed local that a branch
  skips is still released at the end of the function, and by the exception
  handler if something raises early. Those must read as nil.

  For every function this follows each path through its intermediate code and
  collects the variables that may be read before they are written. Two ranges
  that cover them, split at the widest gap, go into the function's NEWFRAME
  (Args[3] and Args[4], see PackFrameZero); a call zeroes those only, and
  often there are none.

  Everything errs towards zeroing:
    * an operand is a read, unless the opcode is known below to write it;
    * only a write of the whole variable counts, not one of a record field;
    * taking a variable's address, or pushing it, is a read of all of it;
    * a function that can't be followed gets its whole frame zeroed.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types, xpr.Bytecode, xpr.Intermediate;

procedure ResolveFrameInit(var IR: TIntermediateCode);

implementation

const
  WORD_BITS  = 32;
  ALIGN_SIZE = 8;  // ranges start and end on multiples of this

type
  TInt32Array  = array of Int32;
  TUInt32Array = array of UInt32;
  TInt64Array  = array of Int64;

  TFrameAnalysis = record
    Vars: TFrameVarArray;
    nVars, nWords, nSegs: Int32;
    HasStatics: Boolean;

    // The frame cut at every variable's start and end: segment s is
    // [SegAddr[s], SegAddr[s+1]), covered by the variables
    // SegVars[SegStart[s] .. SegStart[s+1]-1], and must be zero if SegZero[s].
    // (Not slot by slot: a local static array can be many megabytes.)
    SegAddr: TInt64Array;
    SegStart, SegVars: TInt32Array;
    SegZero: array of Boolean;

    // Which variables are written for sure: the state being followed, and the
    // one each block starts with (block b at b * nWords)
    Cur, BlockState: TUInt32Array;

    GiveUp: Boolean;
  end;

function MinI64(a, b: Int64): Int64;
begin
  if a < b then Result := a else Result := b;
end;

function IsInit(var A: TFrameAnalysis; v: Int32): Boolean;
begin
  Result := (A.Cur[v div WORD_BITS] and (UInt32(1) shl (v mod WORD_BITS))) <> 0;
end;

// The segment Addr lies in, or -1 outside of the frame
function SegmentAt(var A: TFrameAnalysis; Addr: Int64): Int32;
var
  lo, hi, mid: Int32;
begin
  if (Addr < 0) or (Addr >= A.SegAddr[A.nSegs]) then Exit(-1);
  lo := 0;
  hi := A.nSegs - 1;
  while lo < hi do
  begin
    mid := (lo + hi + 1) div 2;
    if A.SegAddr[mid] <= Addr then lo := mid else hi := mid - 1;
  end;
  Result := lo;
end;

// Every segment that [Addr, Addr + Size) touches
procedure NeedZero(var A: TFrameAnalysis; Addr, Size: Int64);
var s: Int32;
begin
  s := SegmentAt(A, Addr);
  while (s >= 0) and (s < A.nSegs) and (A.SegAddr[s] < Addr + Size) do
  begin
    A.SegZero[s] := True;
    s := s + 1;
  end;
end;

procedure SortAddrs(var L: TInt64Array; n: Int32);
var
  gap, i, j: Int32;
  t: Int64;
begin
  gap := n div 2;
  while gap > 0 do
  begin
    for i := gap to n - 1 do
    begin
      t := L[i];
      j := i;
      while j >= gap do
      begin
        if L[j - gap] <= t then Break;
        L[j] := L[j - gap];
        j := j - gap;
      end;
      L[j] := t;
    end;
    gap := gap div 2;
  end;
end;

procedure BuildSegments(var A: TFrameAnalysis; Whole: Int64);
var
  v, s, n, total: Int32;
begin
  SetLength(A.SegAddr, 2 * A.nVars + 2);
  n := 0;
  A.SegAddr[n] := 0;     n := n + 1;
  A.SegAddr[n] := Whole; n := n + 1;
  for v := 0 to A.nVars - 1 do
  begin
    // a variable of a function compiled in between may lie past this frame
    if A.Vars[v].Addr + A.Vars[v].Size > Whole then Continue;
    A.SegAddr[n] := A.Vars[v].Addr;                  n := n + 1;
    A.SegAddr[n] := A.Vars[v].Addr + A.Vars[v].Size; n := n + 1;
  end;
  SortAddrs(A.SegAddr, n);
  A.nSegs := 0;
  for s := 1 to n - 1 do
    if A.SegAddr[s] <> A.SegAddr[A.nSegs] then
    begin
      A.nSegs := A.nSegs + 1;
      A.SegAddr[A.nSegs] := A.SegAddr[s];
    end;

  SetLength(A.SegZero, A.nSegs);
  SetLength(A.SegStart, A.nSegs + 2);
  for s := 0 to A.nSegs - 1 do A.SegZero[s] := False;
  for s := 0 to A.nSegs + 1 do A.SegStart[s] := 0;

  for v := 0 to A.nVars - 1 do
  begin
    if A.Vars[v].Addr + A.Vars[v].Size > Whole then Continue;
    s := SegmentAt(A, A.Vars[v].Addr);
    while (s < A.nSegs) and (A.SegAddr[s] < A.Vars[v].Addr + A.Vars[v].Size) do
    begin
      A.SegStart[s] := A.SegStart[s] + 1;
      s := s + 1;
    end;
  end;

  // counts to start positions, filled from the back
  total := 0;
  for s := 0 to A.nSegs + 1 do
  begin
    total := total + A.SegStart[s];
    A.SegStart[s] := total;
  end;
  SetLength(A.SegVars, total + 1);

  for v := A.nVars - 1 downto 0 do
  begin
    if A.Vars[v].Addr + A.Vars[v].Size > Whole then Continue;
    s := SegmentAt(A, A.Vars[v].Addr);
    while (s < A.nSegs) and (A.SegAddr[s] < A.Vars[v].Addr + A.Vars[v].Size) do
    begin
      n := A.SegStart[s] - 1;
      A.SegStart[s] := n;
      A.SegVars[n]  := v;
      s := s + 1;
    end;
  end;
end;

// Size bytes at Addr are read (Size <= 0: the whole variable there)
procedure ReadAt(var A: TFrameAnalysis; Addr, Size: Int64);
var
  s, i, v: Int32;
  Limit, CoveredTo: Int64;
begin
  s := SegmentAt(A, Addr);
  if s < 0 then
  begin
    A.GiveUp := True;
    Exit;
  end;

  if Size <= 0 then Limit := Addr + 1 else Limit := Addr + Size;
  CoveredTo := -1;

  while (s < A.nSegs) and (A.SegAddr[s] < Limit) do
  begin
    for i := A.SegStart[s] to A.SegStart[s + 1] - 1 do
    begin
      v := A.SegVars[i];
      if (A.Vars[v].Addr <= Addr) and (A.Vars[v].Addr + A.Vars[v].Size > CoveredTo) then
        CoveredTo := A.Vars[v].Addr + A.Vars[v].Size;
      if not IsInit(A, v) then
        NeedZero(A, A.Vars[v].Addr, A.Vars[v].Size);
    end;
    s := s + 1;
  end;

  // no variable here: something this does not know about
  if CoveredTo < 0 then
    A.GiveUp := True
  // read past the variable's end: nothing ever writes the bytes after it
  else if Limit > CoveredTo then
    NeedZero(A, Addr, Limit - Addr);
end;

procedure WriteAt(var A: TFrameAnalysis; Addr, Size: Int64);
var
  s, i, v: Int32;
begin
  s := SegmentAt(A, Addr);
  while (s >= 0) and (s < A.nSegs) and (A.SegAddr[s] < Addr + Size) do
  begin
    for i := A.SegStart[s] to A.SegStart[s + 1] - 1 do
    begin
      v := A.SegVars[i];
      if (A.Vars[v].Addr >= Addr) and (A.Vars[v].Addr + A.Vars[v].Size <= Addr + Size) then
        A.Cur[v div WORD_BITS] := A.Cur[v div WORD_BITS] or (UInt32(1) shl (v mod WORD_BITS));
    end;
    s := s + 1;
  end;
end;

// The operand Instr writes and how many bytes of it, or -1. Matches what the
// emitter's Specialize* functions pick and the interpreter then does.
function WrittenOperand(const Instr: TInstruction; out Size: Int64): Int32;
var
  Dst, Src: Int64;
begin
  Result := -1;
  Size := 0;
  case Instr.Code of
    icPOP:
      begin
        Result := 1;
        Size := Instr.Args[0].Addr;
      end;

    icPOPH, icADDR, icLOAD_GLOBAL, icCOPY_GLOBAL:
      begin
        Result := 0;
        Size := SizeOf(Pointer);
      end;

    icFILL:
      begin
        Result := 0;
        Size := Instr.Args[1].Addr;
      end;

    icFMA:
      begin
        Result := 3;
        Size := SizeOf(Pointer);
      end;

    icIS:
      begin
        Result := 0;
        Size := 1;
      end;

    icDREF:
      begin
        Result := 0;
        Size := XprTypeSize[Instr.Args[0].BaseType];
        if (Size <> 4) and (Size <> 8) then Size := Instr.Args[2].Addr;
      end;

    icMOV:
      begin
        Dst := XprTypeSize[Instr.Args[0].BaseType];
        Src := XprTypeSize[Instr.Args[1].BaseType];
        // a string literal or a char is stored refcounted: that releases
        // the old value, so the destination is read
        if (Instr.Args[0].BaseType in XprStringTypes) and
           ((Instr.Args[1].Pos = mpConst) or not (Instr.Args[1].BaseType in XprPointerTypes)) then
          Exit;
        Result := 0;
        if (Dst > 0) and (Src > 0) then
          Size := Dst
        else if (Instr.nArgs > 2) and (Instr.Args[2].Pos = mpImm) then
          Size := Instr.Args[2].Addr;
      end;

    icEQ, icGTE, icGT, icLT, icLTE, icNEQ:
      begin
        Result := 2;
        Size := 1;
      end;

    icADD, icSUB, icMUL, icDIV, icMOD, icPOW,
    icBND, icBOR, icSHL, icSHR, icXOR, icSAR:
      begin
        if Instr.Args[2].BaseType in XprStringTypes then Exit; // refcounted, as above
        Result := 2;
        Size := MinI64(XprTypeSize[Instr.Args[0].BaseType], XprTypeSize[Instr.Args[2].BaseType]);
      end;
  end;

  if (Result >= 0) and ((Result >= Instr.nArgs) or (Instr.Args[Result].Pos <> mpLocal)) then
    Result := -1;
end;

procedure ApplyWrites(var A: TFrameAnalysis; const Instr: TInstruction);
var
  k: Int32;
  Size: Int64;
begin
  k := WrittenOperand(Instr, Size);
  if k >= 0 then WriteAt(A, Instr.Args[k].Addr, Size);
end;

// The address of a static array may be biased by its low bound (see
// StaticBasePtr), and so point outside of the array or into another variable:
// any address taken counts for every static array of the function.
procedure ReadAddr(var A: TFrameAnalysis; const Instr: TInstruction);
var
  v, s: Int32;
  Addr: Int64;
  Known, SetsBaseWord: Boolean;
begin
  Addr := Instr.Args[1].Addr;
  if not A.HasStatics then
  begin
    ReadAt(A, Addr, 0);
    Exit;
  end;

  SetsBaseWord := False;
  if Instr.Args[0].Pos = mpLocal then
    for v := 0 to A.nVars - 1 do
      if (A.Vars[v].Kind = fvStatic) and (A.Vars[v].Addr - XPR_STATIC_HEADER = Instr.Args[0].Addr) then
        SetsBaseWord := True;

  for v := 0 to A.nVars - 1 do
    if A.Vars[v].Kind = fvStatic then
    begin
      ReadAt(A, A.Vars[v].Addr, A.Vars[v].Size);
      // viewed as a dynamic array: its refcount and length are read too
      if (A.Vars[v].Addr = Addr) and not SetsBaseWord then
        ReadAt(A, Addr - 2 * SizeOf(SizeInt), 2 * SizeOf(SizeInt));
    end;

  s := SegmentAt(A, Addr);
  Known := (s >= 0) and (A.SegStart[s + 1] > A.SegStart[s]);
  if Known then ReadAt(A, Addr, 0);
end;

procedure CollectReads(var A: TFrameAnalysis; const Instr: TInstruction);
var
  k, w: Int32;
  Size: Int64;
begin
  case Instr.Code of
    icNOOP, icPASS, icERROR: Exit;
    icPUSH_FP:
      begin
        A.GiveUp := True; // the whole frame is handed out
        Exit;
      end;
    icADDR:
      begin
        if Instr.Args[1].Pos = mpLocal then ReadAddr(A, Instr);
        if (Instr.Args[0].Pos = mpLocal) and (WrittenOperand(Instr, Size) < 0) then
          ReadAt(A, Instr.Args[0].Addr, 0);
        Exit;
      end;
  end;

  w := WrittenOperand(Instr, Size);
  for k := 0 to Instr.nArgs - 1 do
  begin
    if k > High(Instr.Args) then Break;
    if (k = w) or (Instr.Args[k].Pos <> mpLocal) then Continue;
    // the second operand is an address among the globals
    if (k = 1) and (Instr.Code in [icLOAD_GLOBAL, icCOPY_GLOBAL]) then Continue;

    case Instr.Code of
      // the operand holds a pointer, whatever type it points to
      icPUSHREF, icMOVH, icDREF:
        if (Instr.Code = icMOVH) and (k = 1) then
        begin
          Size := XprTypeSize[Instr.Args[1].BaseType];
          if (Instr.nArgs > 2) and (Instr.Args[2].Pos = mpImm) and (Instr.Args[2].Addr > Size) then
            Size := Instr.Args[2].Addr;
          ReadAt(A, Instr.Args[k].Addr, Size);
        end else
          ReadAt(A, Instr.Args[k].Addr, SizeOf(Pointer));

      icMOV:
        begin
          Size := XprTypeSize[Instr.Args[k].BaseType];
          if (Size <= 0) and (Instr.nArgs > 2) and (Instr.Args[2].Pos = mpImm) then
            Size := Instr.Args[2].Addr;
          ReadAt(A, Instr.Args[k].Addr, Size);
        end;

      icJTABLE: // a subject that is not an Int32 was widened
        if Instr.Args[k].BaseType = xtInt32 then ReadAt(A, Instr.Args[k].Addr, 4)
        else                                     ReadAt(A, Instr.Args[k].Addr, 8);

      // these take the variable's address
      icPUSH, icPUSH_CLOSURE, icCREATE_CALLBACK, icSPAWN:
        ReadAt(A, Instr.Args[k].Addr, 0);
    else
      ReadAt(A, Instr.Args[k].Addr, XprTypeSize[Instr.Args[k].BaseType]);
    end;
  end;
end;

procedure ResolveFrameInit(var IR: TIntermediateCode);
var
  A: TFrameAnalysis;
  Seen: TInt32Array;     // the function (its NEWFRAME) an instruction was last reached from
  BlockOf: TInt32Array;  // the block starting here, valid where Seen matches; -1 none
  Blocks: TInt32Array;   // block -> its first instruction
  Entered: array of Boolean; // block has a state
  Queued: array of Boolean;
  Work: TInt32Array;
  nBlocks, nWork, CodeSize: Int32;

  procedure PushWork(x: Int32);
  begin
    if nWork = Length(Work) then SetLength(Work, 2 * nWork + 64);
    Work[nWork] := x;
    nWork := nWork + 1;
  end;

  // Where Instr at i may continue. A jump resumes after the instruction it
  // names; an absolute one counts for that instruction as well, as in FuseCalls.
  procedure Successors(i: Int32; out T1, T2: Int32; out Falls: Boolean);
  begin
    T1 := -1;
    T2 := -1;
    Falls := True;
    case IR.Code.Data[i].Code of
      icJMP:
        begin
          T1 := IR.Code.Data[i].Args[0].Arg;
          T2 := T1 + 1;
          Falls := False;
        end;
      icIncTry:
        begin
          T1 := IR.Code.Data[i].Args[0].Arg;
          T2 := T1 + 1;
        end;
      icRELJMP, icJBREAK, icJCONT, icJFUNC:
        begin
          T1 := i + IR.Code.Data[i].Args[0].Arg + 1;
          Falls := False;
        end;
      icJZ, icJNZ, icJNIL:
        T1 := i + IR.Code.Data[i].Args[1].Arg + 1;
      icRET, icRET_RAISE, icRAISE:
        Falls := False;
    end;
  end;

  // The jump table's entries follow it, one RELJMP each
  function TableSize(i: Int32): Int32;
  begin
    Result := 0;
    if IR.Code.Data[i].Code = icJTABLE then Result := IR.Code.Data[i].Args[2].Arg + 1;
  end;

  // Finds the code the function at NF reaches and where its blocks start
  procedure FindBlocks(NF: Int32);
  var
    i, k, T1, T2: Int32;
    Falls: Boolean;

    procedure Leader(x: Int32);
    begin
      if (x <= NF) or (x >= CodeSize) then
      begin
        A.GiveUp := True;
        Exit;
      end;
      if Seen[x] <> NF then
      begin
        Seen[x] := NF;
        BlockOf[x] := -1;
        PushWork(x);
      end;
      if BlockOf[x] < 0 then
      begin
        if nBlocks = Length(Blocks) then SetLength(Blocks, 2 * nBlocks + 64);
        Blocks[nBlocks] := x;
        BlockOf[x] := nBlocks;
        nBlocks := nBlocks + 1;
      end;
    end;

  begin
    nBlocks := 0;
    nWork := 0;
    Leader(NF + 1);
    while (nWork > 0) and not A.GiveUp do
    begin
      nWork := nWork - 1;
      i := Work[nWork];
      while True do
      begin
        if IR.Code.Data[i].Code = icNEWFRAME then
        begin
          A.GiveUp := True; // ran into another function
          Exit;
        end;
        Successors(i, T1, T2, Falls);
        if T1 >= 0 then Leader(T1);
        if T2 >= 0 then Leader(T2);
        for k := 1 to TableSize(i) do Leader(i + k);
        if A.GiveUp or not Falls then Break;
        i := i + 1;
        if i >= CodeSize then
        begin
          A.GiveUp := True;
          Exit;
        end;
        if Seen[i] = NF then Break;
        Seen[i] := NF;
        BlockOf[i] := -1;
      end;
    end;
  end;

  // Control reaches instruction x in state A.Cur
  procedure Enter(x: Int32);
  var
    b, w, base: Int32;
    n: UInt32;
    Changed: Boolean;
  begin
    b := BlockOf[x];
    base := b * A.nWords;
    Changed := not Entered[b];
    for w := 0 to A.nWords - 1 do
    begin
      n := A.Cur[w];
      if Entered[b] then
      begin
        n := n and A.BlockState[base + w];
        if n <> A.BlockState[base + w] then Changed := True;
      end;
      A.BlockState[base + w] := n;
    end;
    Entered[b] := True;
    if Changed and not Queued[b] then
    begin
      Queued[b] := True;
      PushWork(b);
    end;
  end;

  // Runs through block b from the state it starts with
  procedure RunBlock(b: Int32; Collect: Boolean);
  var
    i, k, w, T1, T2: Int32;
    Falls: Boolean;
  begin
    for w := 0 to A.nWords - 1 do
      A.Cur[w] := A.BlockState[b * A.nWords + w];

    i := Blocks[b];
    while True do
    begin
      if Collect then CollectReads(A, IR.Code.Data[i]);
      ApplyWrites(A, IR.Code.Data[i]);
      Successors(i, T1, T2, Falls);
      if not Collect then
      begin
        // a handler can run from anywhere inside its try. What is written at
        // the IncTry is still written there, so that is the state it gets.
        if T1 >= 0 then Enter(T1);
        if T2 >= 0 then Enter(T2);
        for k := 1 to TableSize(i) do Enter(i + k);
      end;
      if not Falls then Break;
      i := i + 1;
      if BlockOf[i] >= 0 then
      begin
        if not Collect then Enter(i);
        Break;
      end;
    end;
  end;

  procedure Analyze(NF: Int32; Whole: Int64);
  var
    b, w, v: Int32;
  begin
    A.nVars := Length(A.Vars);
    A.HasStatics := False;
    for v := 0 to A.nVars - 1 do
      if A.Vars[v].Kind = fvStatic then A.HasStatics := True;

    FindBlocks(NF);
    if A.GiveUp then Exit;
    BuildSegments(A, Whole);

    A.nWords := (A.nVars + WORD_BITS - 1) div WORD_BITS;
    SetLength(A.Cur, A.nWords);
    for w := 0 to A.nWords - 1 do A.Cur[w] := 0;
    if Length(A.BlockState) < nBlocks * A.nWords then
      SetLength(A.BlockState, nBlocks * A.nWords);
    if Length(Entered) < nBlocks then
    begin
      SetLength(Entered, nBlocks);
      SetLength(Queued, nBlocks);
    end;
    for b := 0 to nBlocks - 1 do
    begin
      Entered[b] := False;
      Queued[b]  := False;
    end;

    nWork := 0;
    Enter(NF + 1);
    while nWork > 0 do
    begin
      nWork := nWork - 1;
      b := Work[nWork];
      Queued[b] := False;
      RunBlock(b, False);
    end;

    for b := 0 to nBlocks - 1 do
      if Entered[b] and not A.GiveUp then RunBlock(b, True);
  end;

  // Two ranges over the segments that must be zero: split at the widest gap
  // between them, unless it is too narrow to be worth a second fill
  procedure PickRanges(Whole: Int64; out R1, R2: Int64);
  const
    MIN_GAP = 32;
  var
    s: Int32;
    First, Last, GapLo, GapHi: Int64;
  begin
    First := -1;
    Last  := 0;
    GapLo := 0;
    GapHi := 0;
    for s := 0 to A.nSegs - 1 do
      if A.SegZero[s] then
      begin
        if First < 0 then First := A.SegAddr[s]
        else if A.SegAddr[s] - Last > GapHi - GapLo then
        begin
          GapLo := Last;
          GapHi := A.SegAddr[s];
        end;
        Last := A.SegAddr[s + 1];
      end;

    R1 := 0;
    R2 := 0;
    if First < 0 then Exit;
    First := First and not Int64(ALIGN_SIZE - 1);
    GapHi := GapHi and not Int64(ALIGN_SIZE - 1);
    GapLo := (GapLo + ALIGN_SIZE - 1) and not Int64(ALIGN_SIZE - 1);
    Last  := MinI64((Last + ALIGN_SIZE - 1) and not Int64(ALIGN_SIZE - 1), Whole);
    if GapHi - GapLo >= MIN_GAP then
    begin
      R1 := PackFrameZero(First, GapLo);
      R2 := PackFrameZero(GapHi, Last);
    end else
      R1 := PackFrameZero(First, Last);
  end;

var
  i, id: Int32;
  Whole, R1, R2: Int64;
begin
  CodeSize := IR.Code.Size;
  SetLength(Seen, CodeSize);
  SetLength(BlockOf, CodeSize);
  for i := 0 to CodeSize - 1 do Seen[i] := -1;

  for i := 0 to CodeSize - 1 do
  begin
    if IR.Code.Data[i].Code <> icNEWFRAME then Continue;

    Whole := IR.Code.Data[i].Args[0].Arg + SizeOf(Pointer); // the slot after the frame is there as well
    A.GiveUp := False;

    // see TCompilerContext.NoteFrameVars
    id := IR.Code.Data[i].Args[3].Arg;
    if (id > 0) and (id <= Length(IR.FrameVars)) then
    begin
      A.Vars := IR.FrameVars[id - 1];
      Analyze(i, Whole);
    end else
      A.GiveUp := True;

    if A.GiveUp then
    begin
      R1 := PackFrameZero(0, Whole);
      R2 := 0;
    end else
      PickRanges(Whole, R1, R2);
    IR.Code.Data[i].Args[4].Arg := R1;
    IR.Code.Data[i].Args[3].Arg := R2;
  end;
  IR.FrameVars := nil;
end;

end.
