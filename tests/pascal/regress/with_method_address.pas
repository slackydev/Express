// @Method of Self or of the subject inside with
program wt;{$mode objfpc}
type TM = procedure of object;
 TB = class F: TM; procedure Run(m: TM); end;
 TW = class N: Integer; b: TB; procedure Tell; procedure Go; end;
procedure TB.Run(m: TM); begin m() end;
procedure TW.Tell; begin WriteLn('tell ', N) end;
procedure TW.Go; begin N := 4; b := TB.Create; with b do begin F := @Tell; F(); Run(@Tell); end; with Self do b.Run(@Tell); with Self do begin b.F := @Tell; b.F() end end;
begin TW.Create.Go; end.
