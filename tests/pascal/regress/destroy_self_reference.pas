// Self stored and let go of in Destroy
program re;{$mode objfpc}{$modeswitch advancedrecords}
type
  TB=class; TS=class; 
  TVP = record K: Integer; case M: Integer of 1: (S: TS); 2: (G: TB) end;
  TB = class destructor Destroy; override; end;
  TS = class(TB) end;
var c: Integer; mode: Integer; n: TVP;
function Mk(A: TB): TVP; begin Result := n; if mode=1 then Result.G := A as TB; if mode = 2 then Result.G := A; end;
procedure Use(v: TVP); begin if v.K = 9 then Halt end;
destructor TB.Destroy; begin Inc(c); if c > 4 then Halt; WriteLn('D', mode); 
 case mode of 0,1,2: Use(Mk(Self)); 3: Use(n); 5: if Self is TS then WriteLn; 6: if (Self as TB) = nil then WriteLn; end; inherited; end;
begin mode := 4; TB.Create.Free;
 for mode := 0 to 6 do begin c := 0; TB.Create.Free; end end.
