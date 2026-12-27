// a field named as a routine of the compiler
{$mode objfpc}{$H+}
type TR = record VD: Integer; Default: Integer; end; TA = class public X, Right: Integer; end;
 TL = class private function GetI(i: Integer): TR; public property Items[i: Integer]: TR read GetI; default; end;
function TL.GetI(i: Integer): TR; begin Result.VD := i; Result.Default := i * 2; end;
var r: TR; F: TL; V: Integer;
begin r.VD := 1; r.Default := 7; F := TL.Create;
with r do begin V := Default; writeln(V); end;
with r, TA.Create do begin Right := Default; writeln(Right, ' ', VD); end;
with F[4], TA.Create do try Right := Default; writeln(Right, ' ', VD); finally Free(); end;
writeln(F[3].Default); end.
