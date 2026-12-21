program pointer_arith_specialize;
{$mode objfpc}
// Typed pointers step by items: p + n, p - n, Inc and Dec, (p + n)^.
// A specialize declared in one routine does not leak into the next.
type
  TRec = record a, b: Int64; c: Byte; end;
  PRec = ^TRec;
  PInt64 = ^Int64;
  generic TBox<T> = class
    Value: T;
  end;

procedure UseA;
type TIntBox = specialize TBox<Int32>;
var b: TIntBox;
begin
  b := TIntBox.Create; b.Value := 7; WriteLn(b.Value); b.Free;
end;

procedure UseB;
type TIntBox = specialize TBox<Int32>;
var b: TIntBox;
begin
  b := TIntBox.Create; b.Value := 8; WriteLn(b.Value); b.Free;
end;

var
  ints: array of Int64;
  recs: array of TRec;
  p: PInt64;
  r: PRec;
  n: Integer;
begin
  SetLength(ints, 5);
  for n := 0 to 4 do ints[n] := (n + 1) * 10;
  p := @ints[0];
  WriteLn((p + 2)^, ' ', (p + 4)^);
  Inc(p); WriteLn(p^);
  Inc(p, 2); WriteLn(p^);
  Dec(p); WriteLn(p^);
  n := 1;
  p := p - n; WriteLn(p^);

  SetLength(recs, 3);
  for n := 0 to 2 do recs[n].b := n + 100;
  r := @recs[0];
  Inc(r); WriteLn(r^.b);
  WriteLn((r + 1)^.b);
  WriteLn((PtrUInt(r + 1) - PtrUInt(@recs[0])) div SizeOf(TRec));

  UseA;
  UseB;
end.
