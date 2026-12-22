{ What the end of an interpreter's loop and its simplest opcodes are made of:
  Inc of a pointer to a record, a table lookup by a byte at an offset, an if
  without else, floats that are held for a moment only, and a call that returns
  a record. Compiled whole by the JIT, the result has to be the same without it. }
program jit_small_steps;
{$ifdef FPC}{$mode delphi}{$else}{$jit max}{$endif}
type
  {$ifndef FPC}PByte = ^Byte;{$endif}
  PInt64 = ^Int64; PDbl = ^Double; PSng = ^Single; PBool = ^Boolean;
  TOdd = packed record Code: Byte; A, B, C: Int64; Rest: array[0..27] of Byte; end; // 53 bytes
  POdd = ^TOdd;
  TBig = record X, Y, Z: Int64; F: Double; end;
  TMachine = record Bases: array[0..3] of PByte; Last: POdd; Flag: Int64; end;
  PMachine = ^TMachine;

var
  Code: array of TOdd;
  Data: array of Int64;
  Flt: array of Double;
  Sng: array of Single;
  M: TMachine;
  i: Int32;

function Big(a: Int64; f: Double): TBig;
begin
  Result.X := a; Result.Y := a * 2; Result.Z := a * 3; Result.F := f;
end;

procedure Grow(var b: TBig; by: Int64);
begin
  b.X := b.X + by; b.Z := b.Z - by;
end;

// Inc(pc) by a constant, stored through a pointer too, and jumps between
function Walk(S: PMachine; pc: POdd; Last: POdd): Int64;
var n, t: Int64; r: TBig;
begin
  n := 0;
  while pc <> Last do
  begin
    case pc^.Code of
      0: n := n + pc^.A * 7 - pc^.B * 1000;
      1: if pc^.A < pc^.B then n := n + 1;
      2: begin
           if pc^.A > pc^.B then n := n + 10;
           if n > 1000000 then n := n - 1000000;
         end;
      3: begin r := Big(pc^.C, 0.5); Grow(r, n); n := r.X + r.Y + r.Z; end;
      4: Inc(pc);
      5: begin t := pc^.C; if t <> 0 then begin Inc(pc, 2); Dec(pc); end; n := n + t; end;
    end;
    Inc(pc);
    S^.Last := pc;
  end;
  Result := n;
end;

// the first field of a record of pointers, by a byte, with offsets on both sides
function Look(S: PMachine; p: PByte; Count: Int64): Int64;
var k: Int64;
begin
  Result := 0;
  k := 0;
  while k < Count do
  begin
    Result := Result + PInt64(S^.Bases[p^] + 8)^;
    Result := Result * 3 + PInt64(S^.Bases[PByte(p + 1)^] + k * 8)^;
    Result := Result and $FFFFFFFFFF;
    k := k + 1;
  end;
end;

// one Boolean result, stored and tested, or only tested
function Tests(a, b: Int64; f, g: Double): Int64;
var c: Boolean; n: Int64;
begin
  n := 0;
  if a < b then n := n + 1;
  if f < g then n := n + 2;
  c := a = b;
  if c then n := n + 4;
  if c then n := n + 8;
  if not (a > b) then n := n + 16;
  if (a < b) and (f > g) then n := n + 32;
  if (a < b) or (f > g) then n := n + 64;
  Result := n;
end;

// float operands: the same one twice, the destination as an operand, both widths
function Floats(p: PDbl; q: PSng; Rounds: Int64): Double;
var a, b, c: Double; s: Single; n: Int64;
begin
  a := 1.5; b := 0.25; c := 0; s := 2.0;
  n := 0;
  while n < Rounds do
  begin
    PDbl(PByte(p) + 8)^ := p^ + PDbl(PByte(p) + 16)^;
    PDbl(PByte(p) + 16)^ := p^ * p^;
    p^ := (p^ + a) * (p^ + a) / (b + p^ * p^ + 1.0);
    a := a * 0.5 + p^;
    b := a - b;
    b := b * b;
    s := s * 0.5 + q^;
    PSng(PByte(q) + 4)^ := s + s;
    q^ := PSng(PByte(q) + 4)^ - s * 1.5;
    c := c + s + p^;
    if c > 100.0 then c := c - 100.0;
    if b > 50.0 then b := 0.5;
    n := n + 1;
  end;
  Result := a + b + c + s;
end;

var
  bytes: array[0..3] of Byte;
  f, g: Double;
  r: Int64;
begin
  SetLength(Code, 64); SetLength(Data, 64); SetLength(Flt, 4); SetLength(Sng, 4);
  WriteLn(SizeOf(TOdd));
  for i := 0 to 63 do
  begin
    Code[i].Code := (i * 5) mod 6;
    Code[i].A := (i * 37) mod 23; Code[i].B := (i * 11) mod 19; Code[i].C := i mod 5;
    Data[i] := i * 1001 - 5000;
  end;
  for i := 60 to 63 do Code[i].Code := 0;
  M.Flag := 77;
  for i := 0 to 3 do M.Bases[i] := PByte(@Data[i * 8]);
  r := 0;
  for i := 1 to 200 do r := (r + Walk(@M, @Code[i mod 3], @Code[62])) mod 1000003;
  WriteLn(r, ' ', Ord(M.Last = POdd(@Code[62])), ' ', M.Flag);

  for i := 0 to 3 do bytes[i] := (i * 3 + 1) mod 4;
  for i := 0 to 2 do WriteLn(Look(@M, @bytes[i], 30));

  WriteLn(Tests(1, 2, 1.0, 2.0), ' ', Tests(2, 2, 2.0, 2.0), ' ', Tests(3, 2, 1.0, 2.0), ' ', Tests(-1, 2, 3.0, 2.0));
  f := 0; f := f / (f + 1.0);
  WriteLn(Tests(0, 0, f, -f));

  Flt[0] := 0.75; Flt[1] := 2.0; Flt[2] := -1.0; Flt[3] := 9.0;
  Sng[0] := 0.5; Sng[1] := 1.0; Sng[2] := 3.0; Sng[3] := 4.0;
  g := Floats(@Flt[0], @Sng[0], 500);
  WriteLn(Round(g * 1000000), ' ', Round(Flt[0] * 1000000), ' ', Round(Flt[1] * 1000000), ' ', Round(Flt[2] * 1000000), ' ', Round(Flt[3]));
  WriteLn(Round(Sng[0] * 100000), ' ', Round(Sng[1] * 100000), ' ', Round(Sng[2]), ' ', Round(Sng[3]));
end.
