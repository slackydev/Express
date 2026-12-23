{$mode lape}
program RealDivision;
{ under Lape's mode `/` of two integers is a floating point number, `div` stays whole }
type
  TRec = record X: Int32; end;

operator / (l: TRec; r: Int32): Int32;
begin
  Result := l.X div r;
end;

procedure F(x: Int32); overload;
begin
  WriteLn('int');
end;

procedure F(x: Double); overload;
begin
  WriteLn('double');
end;

function Mean(const a: array of Int32): Double;
var i, sum: Int32;
begin
  sum := 0;
  for i := 0 to High(a) do sum := sum + a[i];
  Result := sum / Length(a);
end;

const
  K = 7 / 2;
  Whole = 7 div 2;
var
  i: Int32; b: Byte; q: Int64; s: Single; d: Double;
  r: TRec;
  fixed: array[0..Whole] of Int32;
  sum: Double;
begin
  i := 7; b := 2; q := 9;
  WriteLn(i / b, ' ', q / b, ' ', b / i > 0.28, ' ', K, ' ', -i / 2, ' ', i / 2 * 2, ' ', 1 / 4);
  WriteLn(i div b, ' ', q div 2, ' ', Whole, ' ', Length(fixed), ' ', i mod 2);
  s := i / 2; d := Sqr(3) / 2;
  WriteLn(s, ' ', d, ' ', Max(i, b) / 2, ' ', Round(i / 4), ' ', Trunc(q / 2));
  F(i / 2);
  F(i div 2);
  if i / 2 > 3 then WriteLn('more than 3');
  WriteLn(Mean([1, 2, 4, 7]));
  r.X := 7;
  WriteLn(r / 2);
  sum := 0;
  for i := 1 to 1000 do sum := sum + i / 4 + i div 4;
  WriteLn(sum);
end.
