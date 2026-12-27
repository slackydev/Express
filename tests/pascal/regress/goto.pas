// goto and labels, out of loops and try blocks
{$mode objfpc}{$H+}{$goto on}
uses SysUtils;
label 10, Done;
var i, n: Integer;
function F(N: Integer): string;
label Start, Leave;
var s: string; k: Integer;
begin
  k := 0; s := '';
Start:
  try
    Inc(k); s := s + 'x' + IntToStr(k);
    if k < N then raise Exception.Create('no');
    s := s + 'ok';
    if k > 5 then goto Leave;
  except
    on E: Exception do begin s := s + '!'; goto Start; end;
  end;
  s := s + ' end';
Leave:
  Result := s;
end;
function G(N: Integer): Integer;
label Again, Out1;
var i, j: Integer;
begin
  Result := 0;
Again:
  for i := 0 to 9 do
    for j := 0 to 9 do
    begin
      Inc(Result);
      try
        if i * j = N then goto Out1;
        if Result > 500 then begin N := 0; Result := 0; goto Again; end;
      finally
        Inc(Result, 1000);
        if Result > 100000 then Result := 7;
      end;
    end;
Out1:
end;
begin
  for i := 1 to 3 do writeln(F(i * 2));
  writeln(G(6)); writeln(G(11));
  n := 0;
10: Inc(n);
  if n < 5 then goto 10;
  writeln(n);
  while True do begin Inc(n); if n > 1000000 then goto Done; end;
Done: writeln(n); writeln(ExceptObject = nil);
end.
