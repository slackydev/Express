program sieve; {$mode objfpc}{$H+}
uses SysUtils, btimer;
procedure main;
var n,i,j,count: Int64; flags: array of Int8; t: Double;
begin
  n := 20000000; SetLength(flags, n+1); t := MarkTime; count := 0;
  i := 2;
  while i <= n do begin
    if flags[i] = 0 then begin Inc(count); j := i*i; while j <= n do begin flags[j] := 1; j += i; end; end;
    Inc(i);
  end;
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', count);
end;
begin main; end.
