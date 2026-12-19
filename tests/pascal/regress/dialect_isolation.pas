// An Express unit included from Pascal keeps Express semantics
{$I tests/pascal/regress/dialect_unit.xpr}
var i: Int32;
begin
  i := 5;
  WriteLn(not i);
  ExpressNot(i);
end.
