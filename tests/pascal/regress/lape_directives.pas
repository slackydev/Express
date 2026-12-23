{$mode lape}
// {$ifdecl} of a routine, a macro in a condition's branch that is not taken,
// and `program` behind declarations
{$define V := 5}
procedure Shown; begin WriteLn('shown'); end;
type TFoo = record X: Integer; end;
procedure TFoo.Method; begin end;
function Get(N: Integer): Integer; begin Result := N; end;
program Test;
begin
  {$ifdecl Shown} Shown(); {$else} {$macro nope} {$error no Shown} {$endif}
  {$ifdecl Get} WriteLn(Get({$macro V})); {$endif}
  {$ifdecl Method} WriteLn('wrong'); {$endif}
  {$ifdef V} WriteLn('defined'); {$else} {$macro nope} {$endif}
end.
