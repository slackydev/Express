// @ of a routine that the host has, as a function value
type G = function(x: Double): Double; H = function(x: Double): Double of object;
var p: G; 
function Ap(f: G): Double; begin Result := f(9.0); end;
function Ao(f: H): Double; begin Result := f(9.0); end;
procedure Inner;
var q: G; a: array of G;
begin
  q := @Sqrt; WriteLn(q(16.0)); q := @Sin; WriteLn(q(0.0)); WriteLn(Ap(@Sqrt)); WriteLn(Ap(@Cos) < 0); SetLength(a, 2); a[1] := @Sqrt; WriteLn(a[1](25.0));
end;
begin
 Inner; p := @Sqrt; WriteLn(p(4.0)); WriteLn(Ap(@Sqrt)); WriteLn(Ao(@Sqrt)); Inner;
end.
