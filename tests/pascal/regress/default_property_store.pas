// a field written on a record a property returns
{$mode objfpc}{$H+}{$modeswitch advancedrecords}
type TA = array of string; TR = record FCount: Integer; FItems: TA; end; TD = record Name: string; end; TDA = array of TD;
TX = class F: TR; G: TDA; function H(n: string): Boolean; end;
procedure Err(const a: array of Integer); begin writeln('err'); end;
function Get(const F: TR; I: Integer): string; begin if I > 5 then Err([I, Low(F.FItems), High(F.FItems)]); Result := F.FItems[I]; end;
function GetD(const F: TDA; I: Integer): TD; begin if I > 5 then Err([I, Low(F), High(F)]); Result := F[I]; end;
function TX.H(n: string): Boolean; var i: Integer; begin for i := 0 to F.FCount - 1 do if Get(F, i) = n then Exit(True); Result := False; end;
var x: TX; i: Integer;
begin x := TX.Create; SetLength(x.F.FItems, 4); x.F.FItems[0] := 'abc'; x.F.FItems[1] := 'def'; x.F.FCount := 2; writeln(x.H('def')); writeln(x.H('dex')); 
SetLength(x.G, 2); x.G[1].Name := 'def'; for i := 0 to 1 do if GetD(x.G, i).Name = 'def' then writeln('z'); end.
