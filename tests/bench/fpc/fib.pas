program fib; {$mode objfpc}{$H+}
uses SysUtils, btimer;
function fib(n: Int64): Int64; begin if n < 2 then exit(n); Result := fib(n-1)+fib(n-2); end;
var t: Double; r: Int64;
begin t := MarkTime; r := fib(32); WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', r); end.
