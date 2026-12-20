// units: interface/implementation/initialization/finalization, a unit used
// by a unit, an Express unit from Pascal, and private names kept private
program Units;
uses RegressShapes, RegressCounter;

// the same names as private ones of RegressShapes: no clash
function Sq(X: Integer): Integer;
begin
  Result := -1;
end;

var
  V: TVec;
  Calls: Integer;
begin
  WriteLn('main');
  V.X := 3;
  V.Y := 4;
  Calls := 100;
  WriteLn(LenSq(V));
  WriteLn(Sq(2), ' ', Calls, ' ', Loaded);
  WriteLn(NextCount());
  Report;
end.
