// Oxygene style inline var, statements between declarations, Copy and FillMem
var total: Int32 = 0;

procedure Add(n: Int32);
begin
  var doubled := n * 2;
  total := total + doubled;
end;

Add(3);
Add(4);

var buf: array[0..7] of Byte;
begin
  WriteLn(total);
  WriteLn(Copy('abcdef', 1, 3));
  WriteLn(Copy('abcdef', 4));
  FillMem(buf, 8, 7);
  WriteLn(buf[0] + buf[7]);
  WriteLn(IntToHex(255, 4));
end.
