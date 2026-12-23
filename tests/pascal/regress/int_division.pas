program IntDivision;
{ outside `$mode lape` `/` and `div` are one operator, as in Oxygene }
const
  K = 7 / 2;
var
  i: Int32;
  a: array[0..K] of Int32;
  d: Double;
begin
  i := 7;
  WriteLn(i / 2, ' ', i div 2, ' ', K, ' ', Length(a), ' ', -i / 2);
  i := i / 2;
  d := 7;
  WriteLn(i, ' ', d / 2, ' ', i / 2.0);
end.
