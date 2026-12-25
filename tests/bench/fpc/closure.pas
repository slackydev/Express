program closure; {$mode objfpc}{$H+}{$modeswitch nestedprocvars}
uses SysUtils, btimer;
// a nested function takes the variables of the one around it along, as a lambda does
type TF = function(x: Int64): Int64 is nested;
function apply(f: TF; n: Int64): Int64;
var acc,i: Int64;
begin
  acc := 0;
  for i := 0 to n-1 do acc += f(i);
  Result := acc;
end;
procedure main;
var k,r: Int64; t: Double;
  function f(x: Int64): Int64; begin Result := (x*k) and 1023; end;
begin
  k := 7; t := MarkTime; r := apply(@f, 10000000);
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', r);
end;
begin main; end.
