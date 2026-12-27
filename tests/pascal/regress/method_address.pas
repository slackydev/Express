// class and object methods of one name; @Method
program me;{$mode objfpc}
type TM = procedure of object;
 TB = class procedure Sync(m: TM); overload; class procedure Sync(t: TB; m: TM); overload; end;
 TW = class(TB) N: Integer; procedure Tell; procedure Go; end;
procedure TB.Sync(m: TM); begin m() end;
class procedure TB.Sync(t: TB; m: TM); begin m() end;
procedure TW.Tell; begin WriteLn('tell ', N) end;
procedure TW.Go; var q: TM; begin N := 4; q := @Tell; q(); Sync(@Tell); Sync(Self, @Tell); Sync(@Self.Tell) end;
begin with TW.Create do Go; TB.Sync(nil, @TW.Create.Tell); end.
