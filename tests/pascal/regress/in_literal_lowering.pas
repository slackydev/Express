program in_literal_lowering;
// x in [literal items] is lowered to compares; x is evaluated once
type E = (e0, e1, e2, e3, e4, e5);
var i, n, m, calls: Int32; c: Char; arr: array of E;
function F(k: Int32): E; begin Inc(calls); Result := E(k mod 6); end;
begin
  n := 0; m := 0; calls := 0;
  for i := 0 to 11 do
  begin
    if F(i) in [e0, e4] then Inc(n);
    if not (F(i) in [e0, e4]) then Inc(m);
  end;
  WriteLn(n, ' ', m, ' ', calls);
  c := 'q';
  if c in ['a', 'q', 'z'] then WriteLn('char ok');
  if 7 in [1, 2, 3] then WriteLn('bad') else WriteLn('int ok');
  SetLength(arr, 2); arr[0] := e2; arr[1] := e3;
  if e3 in arr then WriteLn('arr ok');
end.
