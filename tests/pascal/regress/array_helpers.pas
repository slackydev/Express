// array helpers (core, also in Express) and record order operators
type
  TPoint = record X, Y: Int32; end;
  TPointArray = array of TPoint;

operator < (l, r: TPoint): Boolean;
begin
  Result := (l.X < r.X) and (l.Y < r.Y);
end;

operator + (l, r: TPoint): TPoint;
begin
  Result.X := l.X + r.X;
  Result.Y := l.Y + r.Y;
end;

operator / (l: TPoint; r: Double): TPoint;
begin
  Result.X := Round(l.X / r);
  Result.Y := Round(l.Y / r);
end;

var
  a: array of Int32 = [1, 2, -1, 2, 0, 20];
  p: TPointArray = [[3, 3], [1, 1], [5, 5], [7, 7]];
  s: string = '12345';
begin
  WriteLn(a.First, ' ', a.Last, ' ', a.Mode, ' ', a.IsEmpty);
  WriteLn(a.IndicesOf(2), ' ', a.Unique(), ' ', a.CopyRange(1, 3));
  WriteLn(a.Slice(0, 6, 2), ' ', a.Difference([2, 0]));
  WriteLn(a.Delete(1), ' ', a);
  a.DeleteRange(0, 1);
  WriteLn(a);
  WriteLn(p.Min(), ' ', ArraySum(p), ' ', ArrayMedian(p));
  WriteLn(ArrayMean([1, 2, 3, 4]), ' ', ArrayMedian([1, 2, 3, 4]));
  Delete(s, 1, 2);
  WriteLn(s);
  Insert('ab', s, 1);
  WriteLn(s);
end.
