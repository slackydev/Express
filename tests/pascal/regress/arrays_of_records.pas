// dynamic arrays of records with strings
{$mode objfpc}{$H+}
type TD = record Name, Value: string; end; TA = array of TD; TR = record C: Integer; F: TA; end;
var r: TR; x: TD;
procedure Err(const a: array of const); begin writeln('E', Length(a)); end;
function Get(const s: TR; I: Integer): TD; begin if I >= 5 then Err([I, Low(s.F), High(s.F)]); Result := s.F[I]; end;
begin SetLength(r.F, 4); r.F[0].Name := 'abc'; r.F[1].Name := 'def'; x := Get(r, 1); writeln(x.Name); if Get(r, 0).Name = 'abc' then writeln('y'); writeln(Get(r, 0).Name); end.
