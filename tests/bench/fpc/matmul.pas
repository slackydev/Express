program matmul; {$mode objfpc}{$H+}{$minfpconstprec 64}
uses SysUtils, btimer;
procedure main;
var n,i,j,k: Int64; a,b,c: array of Double; aik,s: Double; t: Double;
begin
  n := 300; SetLength(a,n*n); SetLength(b,n*n); SetLength(c,n*n);
  for i := 0 to n*n-1 do begin a[i] := (i mod 17)*0.5; b[i] := (i mod 13)*0.25; end;
  t := MarkTime;
  for i := 0 to n-1 do for k := 0 to n-1 do begin
    aik := a[i*n+k];
    for j := 0 to n-1 do c[i*n+j] := c[i*n+j] + aik*b[k*n+j];
  end;
  s := 0; for i := 0 to n*n-1 do s := s + c[i];
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', s:0:1);
end;
begin main; end.
