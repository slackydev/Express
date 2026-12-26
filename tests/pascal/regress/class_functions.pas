// virtual class functions, called on the class and bare
program ce;{$mode objfpc}
type TB = class class function E(N: TB): Boolean; virtual; function G: Boolean; end;
class function TB.E(N: TB): Boolean; begin Result := N = nil end;
function TB.G: Boolean; begin Result := E(Self) and not E(nil) end;
begin WriteLn(TB.E(nil), TB.Create.G); if not TB.E(nil) then WriteLn(1) end.
