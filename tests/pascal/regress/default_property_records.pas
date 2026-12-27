// a default property that returns a record
{$mode objfpc}{$H+}{$modeswitch advancedrecords}
type TD = record Name, Value: string; end; 
 TB = record private FCount: Integer; FItems: array of TD; function getItem(I: Integer): TD; public procedure Add(It: TD); end;
procedure Err(const a: array of Integer); begin writeln('err'); end;
function TB.getItem(I: Integer): TD; begin if I > 5 then Err([I, High(FItems)]); Result := FItems[I]; end;
procedure TB.Add(It: TD); begin SetLength(FItems, 4); FItems[FCount] := It; Inc(FCount); end;
type TX = class F: TB; end;
var x: TX;  d: TD; b: TB;
begin x := TX.Create; D.Name := 'n'; x.F.Add(d); D.Name := 'q'; x.F.Add(d); writeln(x.F.getItem(1).Name);writeln(x.F.getItem(0).Name); if x.F.getItem(0).Name = 'n' then writeln('y'); 
b.Add(d); writeln(b.getItem(0).Name);
end.
