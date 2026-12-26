// properties without a reader
{$mode objfpc}
type TB = class; TA = class private F: Integer; FB: TB; procedure SetF(V: Integer); virtual; public property Off: Integer write SetF; property G: Integer write F; procedure P; end;
 TB = class L: array of TA; end;
procedure TA.SetF(V: Integer); begin F := V; end;
procedure TA.P; begin Off := 9; Self.Off := F + 1; G := F * 2; writeln(F); end;
var a: TA; b: TB; i: Integer;
begin a := TA.Create; a.Off := 3; a.P; b := TB.Create; SetLength(b.L, 2); b.L[0] := a; i := 1; b.L[i - 1].Off := 5; writeln(a.F); b.L[i-1].G := 4; writeln(a.F); with a do Off := 6; writeln(a.F); end.
