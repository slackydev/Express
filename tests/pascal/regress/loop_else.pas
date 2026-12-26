// an else after a loop, with, case is the else of the if around it
program fe;{$mode objfpc}
var i: Integer; b: Boolean;
procedure T(A, O: Boolean);
var i, j: Integer;
begin
  if A then
    for i := 0 to 1 do Write('x', i, ' ')
  else if O then begin Write('over ') end
  else begin Write('add ') end;
  if A then begin while i < 0 do Inc(i) end else Write('w ');
  if A then with TObject.Create do Free else Write('v ');
  if A then for i := 0 to 1 do if O then Write('t ') else Write('f ') else Write('o ');
  if A then repeat until True else Write('r ');
  if A then case O of True: Write('c'); end else Write('k ');
  if A then try Write(1) finally end else Write(2);
  WriteLn;
  for i := 0 to 1 do if A then case i of 0: if O then for j := 1 to 2 do Write(5) else Write(6); else Write(7) end;
end;
begin T(False, False); T(False, True); T(True, False); T(True, True); end.
