// class and object methods of one name, from another unit
program mev;{$mode objfpc} uses RegressMethods;
type  TW = class(TB) N: Integer; procedure Tell; procedure Go; end;
procedure TW.Tell; begin WriteLn('tell ', N) end;
procedure TW.Go; var q: TM; begin N := 4; q := @Tell; q(); Sync(@Tell); Sync(Self, @Tell); Sync(@Self.Tell) end;
begin with TW.Create do Go end.
