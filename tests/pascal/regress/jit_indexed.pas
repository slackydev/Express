{ Loads through a table of pointers, comparisons that a jump follows, and
  enum members as constants: what an interpreter written in Pascal is made of.
  Compiled whole by the JIT, the result has to be the same without it. }
program jit_indexed;
{$ifdef FPC}{$mode delphi}{$else}{$jit max}{$endif}
type
  {$ifndef FPC}PByte = ^Byte;{$endif}
  TPlace = (plNone, plConst, plLocal, plOther = 200);
  PPlace = ^TPlace;
  TArg = packed record Addr: Int64; Place: TPlace; Kind: Byte; end;
  TIns = packed record Args: array[0..2] of TArg; Code: Byte; end;
  PIns = ^TIns;
  TMachine = record Pad: Int64; Bases: array[0..3] of PByte; Base: PByte; end;
  PMachine = ^TMachine;
  TWide = packed record
    a: ShortInt; b: Byte; c: SmallInt; d: Word; e: Int32; f: UInt32; g: Int64; s: Single; r: Double;
  end;
  PWide = ^TWide;
  PInt64 = ^Int64; PInt32 = ^Int32; PShort = ^ShortInt;
  PSmall = ^SmallInt; PWord_ = ^Word; PUInt = ^UInt32; PDbl = ^Double; PSng = ^Single;

var
  Konst, Stack: array of Int64;
  Code: array of TIns;
  M: TMachine;
  Limit, Hits: Int64;
  Small: Byte;

procedure Put(at: Int32; op: Byte; a: Int64; pa: TPlace; b: Int64; pb: TPlace; c: Int64; pc: TPlace);
begin
  Code[at].Code := op;
  Code[at].Args[0].Addr := a; Code[at].Args[0].Place := pa;
  Code[at].Args[1].Addr := b; Code[at].Args[1].Place := pb;
  Code[at].Args[2].Addr := c; Code[at].Args[2].Place := pc;
end;

function Run(S: PMachine; pc: PIns; Rounds: Int64): Int64;
var n: Int64;
begin
  n := 0;
  while pc <> nil do
  begin
    n := n + 1;
    case pc^.Code of
      0: if pc^.Args[2].Place = plLocal then
           PInt64(S^.Base + pc^.Args[2].Addr)^ := PInt64(S^.Bases[Ord(pc^.Args[0].Place)] + pc^.Args[0].Addr)^ + PInt64(S^.Bases[Ord(pc^.Args[1].Place)] + pc^.Args[1].Addr)^
         else
           PInt64(S^.Bases[Ord(pc^.Args[2].Place)] + pc^.Args[2].Addr)^ := PInt64(S^.Bases[Ord(pc^.Args[0].Place)] + pc^.Args[0].Addr)^ + PInt64(S^.Bases[Ord(pc^.Args[1].Place)] + pc^.Args[1].Addr)^;
      1: PInt64(S^.Base + pc^.Args[2].Addr)^ := PInt64(S^.Bases[Ord(pc^.Args[0].Place)] + pc^.Args[0].Addr)^ - PInt64(S^.Bases[Ord(pc^.Args[1].Place)] + pc^.Args[1].Addr)^;
      2: if PInt64(S^.Bases[Ord(pc^.Args[0].Place)] + pc^.Args[0].Addr)^ < Rounds then
           pc := PIns(PByte(pc) - 4 * SizeOf(TIns));
      3: pc := nil;
    end;
    if pc <> nil then pc := PIns(PByte(pc) + SizeOf(TIns));
  end;
  Result := n;
end;

// every width, with an index that is not a constant, and an offset below it
function Widths(p: PByte; at: Int64): Double;
var i: Int64;
begin
  i := PShort(p + at)^;
  i := i * 3 + PByte(p + at + 1)^;
  i := i * 3 + PSmall(p + at + 2)^;
  i := i * 3 + PWord_(p + at + 4)^;
  i := i * 3 + PInt32(p + at + 6)^;
  i := i * 3 + PUInt(p + at + 10)^;
  i := i * 3 + PInt64(p + at + 14)^;
  Result := i + PSng(p + at + 22)^ + PDbl(p + at + 26)^;
  at := at + 1000;
  Result := Result + PInt64(p + at - 986)^;
end;

function Signed(a, b: Int32): Int32;
begin
  Result := 0;
  if a = b then Result := Result + 1;
  if a <> b then Result := Result + 2;
  if a < b then Result := Result + 4;
  if a > b then Result := Result + 8;
  if a <= b then Result := Result + 16;
  if a >= b then Result := Result + 32;
  if a < -1 then Result := Result + 64;
  if a > 7 then Result := Result + 128;
  if a = -2147483647 then Result := Result + 256;
end;

function Unsigned(a, b: UInt32): Int32;
begin
  Result := 0;
  if a < b then Result := Result + 4;
  if a > b then Result := Result + 8;
  if a <= b then Result := Result + 16;
  if a >= b then Result := Result + 32;
  if a > 7 then Result := Result + 128;
end;

// a global on one side
function Globals(n: Int64): Int64;
var i: Int64;
begin
  Result := 0;
  i := 0;
  while i < Limit do
  begin
    if Small = i then Hits := Hits + 1;
    if Limit > n then Result := Result + i;
    if i = 5 then begin Limit := Limit - 2; Small := 7; end;
    i := i + 1;
  end;
end;

function Same(p: TPlace): Int32;
begin
  Result := 0;
  if p = plOther then Result := 1;
  if p > plConst then Result := Result + 2;
  if (p = plNone) or (p = plLocal) then Result := Result + 4;
end;

// the comparison is also kept
function Kept(a: Int64): Int64;
var b: Boolean;
begin
  b := a > 3;
  Result := 0;
  if b then Result := 10;
  if b then Result := Result + a;
end;

var
  w: array[0..1] of TWide;
  i: Int32;
begin
  SetLength(Konst, 4); SetLength(Stack, 8); SetLength(Code, 5);
  Konst[1] := 1; Konst[2] := 7;
  M.Bases[1] := PByte(@Konst[0]); M.Bases[2] := PByte(@Stack[0]); M.Base := PByte(@Stack[0]);
  Put(0, 0, 0, plLocal, 8, plConst, 0, plLocal);
  Put(1, 0, 8, plLocal, 0, plLocal, 8, plLocal);
  Put(2, 1, 8, plLocal, 16, plConst, 16, plLocal);
  Put(3, 2, 0, plLocal, 0, plNone, 0, plNone);
  Put(4, 3, 0, plNone, 0, plNone, 0, plNone);
  WriteLn(Run(@M, @Code[0], 1), ' ', Stack[0], ' ', Stack[1], ' ', Stack[2]);
  WriteLn(Run(@M, @Code[0], 1000), ' ', Stack[0], ' ', Stack[1], ' ', Stack[2]);

  for i := 0 to 1 do
  begin
    w[i].a := -5 - i; w[i].b := 250; w[i].c := -30000; w[i].d := 60000; w[i].e := -2000000000;
    w[i].f := 4000000000; w[i].g := -7000000000 + i; w[i].s := 0.5; w[i].r := 0.25;
  end;
  WriteLn(Widths(PByte(@w[0]), 0):0:4, ' ', Widths(PByte(@w[0]), SizeOf(TWide)):0:4);

  WriteLn(Signed(1, 2), ' ', Signed(2, 1), ' ', Signed(-3, -3), ' ', Signed(-2147483647, 9), ' ', Signed(8, -8));
  WriteLn(Unsigned(1, 2), ' ', Unsigned(4000000000, 1), ' ', Unsigned(5, 4000000000), ' ', Unsigned(9, 9));
  Limit := 20; Hits := 0; Small := 3;
  WriteLn(Globals(18), ' ', Limit, ' ', Hits);
  WriteLn(Same(plNone), ' ', Same(plConst), ' ', Same(plLocal), ' ', Same(plOther));
  WriteLn(Kept(3), ' ', Kept(4));
end.
