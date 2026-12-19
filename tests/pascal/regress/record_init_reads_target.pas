// t := [t.y + 1, t.x + 1] lost the first field (a peephole retargeted the wrong instruction)
type TPoint = record x, y: Int32; end;
var t, u: TPoint;
begin
  t := [7, 3];
  u := [t.y + 1, t.x + 1];
  WriteLn(u);
  t := [t.y, t.x];
  WriteLn(t);
end.
