// [x, y] next to a record is that record; indexing a call that returns an array of records
type TPoint = record X, Y: Int32; end; TPointArray = array of TPoint;
function Points(X, Y: Integer): TPointArray; begin Result := [[X, Y], [Y, X]]; end;
var p: TPointArray; q: TPoint; i: Int32;
begin
  i := 3;
  p += [i, i];
  q := [1, 2];
  WriteLn(p, ' ', q = [1, 2], ' ', q <> [2, 2]);
  WriteLn(Points(5, 6)[1], ' ', Points(5, 6)[0].Y);
  WriteLn(Contains(2, [1, 2]), ' ', IndexOf(6, [5, 6]), ' ', InRange(5, 1, 9));
end.
