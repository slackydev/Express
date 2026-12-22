{$jit max}
// One place in the frame used in two ways: a cast of a small record to an
// integer, the arms of a variant record. Each must see what the other wrote.
type
  TWords  = packed record lo, hi: UInt16; end;
  TPoint  = record x, y: Int32; end;
  TValue  = record
    case Kind: Int32 of
      0: (i: Int64);
      1: (d: Double);
  end;

procedure Run();
var
  w: TWords;
  a, b: TPoint;
  v: TValue;
  n: Int32;
  sum: Int64;
begin
  w.lo := 10000;
  w.hi := 100;
  WriteLn(UInt32(w) = UInt32(6563600));

  a.x := 9; a.y := 9;
  b.x := 9; b.y := 9;
  WriteLn(UInt64(a) = UInt64(b));
  b.y := 10;
  WriteLn(UInt64(a) = UInt64(b));

  v.d := 1.0;
  WriteLn(v.i = $3FF0000000000000);
  v.i := $4000000000000000;
  WriteLn(v.d = 2.0);

  sum := 0;
  for n := 1 to 1000 do
  begin
    a.x := n;
    a.y := 1;
    sum := sum + Int64(a);
    v.d := n;
    if v.i > $4000000000000000 then sum := sum + 1;
  end;
  WriteLn(sum);
end;

begin
  Run();
end.
