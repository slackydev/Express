program append; {$mode objfpc}{$H+}
uses SysUtils, btimer;
var a: array of Int64; n,cap,i,s: Int64; t: Double;
begin
  t := MarkTime; n := 0; cap := 0;
  for i := 0 to 1000000-1 do begin
    if n = cap then begin if cap = 0 then cap := 4 else cap := cap*2; SetLength(a, cap); end;
    a[n] := i xor 12345; Inc(n);
  end;
  s := 0; for i := 0 to n-1 do s += a[i];
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', s);
end.
