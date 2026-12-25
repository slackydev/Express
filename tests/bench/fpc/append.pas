program append; {$mode objfpc}{$H+}
uses SysUtils, btimer;
procedure main;
var a: array of Int64; n,i,s: Int64; t: Double;
begin
  t := MarkTime; n := 0;
  for i := 0 to 1000000-1 do begin
    SetLength(a, n + 1); // as a += item does: one longer, no spare room
    a[n] := i xor 12345; Inc(n);
  end;
  s := 0; for i := 0 to n-1 do s += a[i];
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', s);
end;
begin main; end.
