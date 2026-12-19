type TSmall = 0..64; TMoney = type Double;
var x: Int32; s: TSmall; m: TMoney;
begin
  x := 5; s := 7; m := 2.5;
  WriteLn(x in [1, 3..6], ' ', x in [1, 6..9], ' ', s, ' ', m);
  WriteLn(High(Int32), ' ', Low(Int8), ' ', High(UInt64), ' ', Low(Int64), ' ', High(Byte));
end.
