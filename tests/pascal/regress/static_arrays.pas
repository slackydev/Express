type
  EColor = (cRed, cGreen, cBlue);
  TVec = array[0..2] of Double;
  TRec = record
    v: TVec;
    n: Int32;
  end;
  TPoint = record x, y: Int32; end;

function Counter: Int32;
begin
  Result := 42;
end;

var
  a: array[1..5] of Int32;
  g: array[-1..3] of string = ['3', '4', '5', '6', '7'];
  c: array[EColor] of Int32;
  m: array[1..2, 0..2] of Int32;
  r: TRec;
  b: array[1..5] of Int32;
  pts: array of TPoint = [[1, 2], [3, 4]];
  i: Int32;
begin
  for i := Low(a) to High(a) do a[i] := i * 10;
  WriteLn(a, ' ', Length(a), ' ', Low(a), ' ', High(a));
  WriteLn(g[-1], g[3]);
  c[cGreen] := 7; WriteLn(c);
  m[2, 1] := 5; m[1][2] := 4; WriteLn(m);
  r.v[2] := 1.5; WriteLn(r.v);
  b := a; b[1] := 99; WriteLn(a[1], ' ', b[1]);
  WriteLn(pts, ' ', Counter, ' ', Pred(5), ' ', Succ(5));
end.
