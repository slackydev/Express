{ With a mode set, `/` of two integers is a floating point number, as in FPC }
program mode_divide;
{$mode objfpc}{$H+}
const
  THIRD = 1 / 3;
  HALVES: array[0..1] of Double = (1 / 2, 3 / 2);
  WHOLE = 7 div 2;
type
  TBuf = array[0..WHOLE] of Byte;

function Ratio(a, b: Integer): Double;
begin
  Result := a / b;
end;

procedure Which(x: Double); overload;
begin
  WriteLn('Double ', x:0:3);
end;

procedure Which(x: Int64); overload;
begin
  WriteLn('Int64 ', x);
end;

var
  a, b, i: Integer;
  big: Int64;
  c: Byte;
  s, d: Double;
begin
  a := 7; b := 2; c := 200; big := 9000000000;
  WriteLn(THIRD:0:4, ' ', HALVES[0]:0:2, ' ', HALVES[1]:0:2, ' ', SizeOf(TBuf));
  WriteLn(a / b:0:3, ' ', a div b, ' ', a mod b, ' ', -a / b:0:3, ' ', -a div b);
  WriteLn(Ratio(1, 8):0:3, ' ', big / 7:0:3, ' ', c / 3:0:3);
  WriteLn(Trunc(a / b), ' ', Round(a / b), ' ', a / b * 2:0:1, ' ', 2 * a / 4:0:2);
  Which(a / b);
  Which(6 / 2);
  Which(a div b);
  s := 0;
  for i := 1 to 10 do s := s + 1 / i;
  WriteLn(s:0:6);
  d := 9; d := d / 2;
  WriteLn(d:0:2, ' ', Ord(a / b > 3), ' ', Ord(a / b = 3.5));
  WriteLn(100 / (a + 1):0:2, ' ', a / d:0:4);
end.
