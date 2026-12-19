var a: array of array of Int32;
begin
  SetLength(a, 2); SetLength(a[1], 3);
  a[1, 2] := 5; a[1][1] := 4;
  WriteLn(a[1,2], a[1][1], a);
end.
