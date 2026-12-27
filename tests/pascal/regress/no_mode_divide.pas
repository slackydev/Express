{ With no mode set, `/` divides two integers as integers }
program no_mode_divide;
var
  a, b: Integer;
begin
  a := 7; b := 2;
  WriteLn(a / b, ' ', a div b, ' ', 1 / 3);
  WriteLn(Double(a) / b:0:2, ' ', a / 2.0:0:2);
end.
