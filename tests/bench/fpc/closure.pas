program closure; {$mode objfpc}{$H+}
uses SysUtils, btimer;
type TF = function(x: Int64): Int64;
var k: Int64;
function f(x: Int64): Int64; begin Result := (x*k) and 1023; end;
function apply(fn: TF; n: Int64): Int64; var i: Int64; begin Result := 0; for i := 0 to n-1 do Result += fn(i); end;
var t: Double; r: Int64;
begin k := 7; t := MarkTime; r := apply(@f, 10000000); WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', r); end.
