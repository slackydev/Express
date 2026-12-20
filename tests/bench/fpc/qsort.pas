program qsort; {$mode objfpc}{$H+}
uses SysUtils, btimer;
type TA = array of Int64;
procedure qs(var a: TA; lo, hi: Int64);
var i,j,p,tmp: Int64;
begin
  i := lo; j := hi; p := a[(lo+hi) shr 1];
  while i <= j do begin
    while a[i] < p do Inc(i);
    while a[j] > p do Dec(j);
    if i <= j then begin tmp := a[i]; a[i] := a[j]; a[j] := tmp; Inc(i); Dec(j); end;
  end;
  if lo < j then qs(a,lo,j);
  if i < hi then qs(a,i,hi);
end;
var a: TA; n,s,i: Int64; t: Double;
begin
  n := 2000000; SetLength(a,n); s := 12345;
  for i := 0 to n-1 do begin s := (s*1103515245+12345) and 2147483647; a[i] := s mod 1000000; end;
  t := MarkTime; qs(a,0,n-1);
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', a[0]+a[n shr 1]*3+a[n-1]*7);
end.
