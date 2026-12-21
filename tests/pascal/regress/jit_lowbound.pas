{ A static array from 50 as an argument: its base lies before the frame, and the
  superinstructions took that offset as unsigned. }
{$jit low}
{$assertions on}
type TPoint = record X,Y:Integer; end;
function Find(x: TPoint; arr: array[50..53] of TPoint): Integer;
var i: Integer;
begin
  Result := 0;
  for i := 50 to 53 do if arr[i].X = x.X then Result := Result + i;
end;
var s: array[50..53] of TPoint; p: TPoint;
begin
  p.X := 1; s[51].X := 1; s[53].X := 1;
  Assert(Find(p, s) = 104);
end.
