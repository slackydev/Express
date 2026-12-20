// a += x on an array appends in place (linear); a += [..] concatenates;
// points += [x, y] appends one record; strings still concatenate
type TPoint = record X, Y: Int32; end;

function Gen(n: Int32): array of Int32;
var i: Int32;
begin
  for i := 1 to n do Result += i;
end;

var
  a, b: array of Int32;
  p: array of TPoint;
  s: string;
begin
  a := Gen(100000);
  WriteLn(Length(a), ' ', a[High(a)]);
  a := [1];
  b := a;
  a += 2;
  a += [3, 4];
  WriteLn(a, ' ', b);
  p += [5, 6];
  p += [[7, 8], [9, 10]];
  WriteLn(p);
  s := 'ab';
  s += 'cd';
  WriteLn(s);
end.
