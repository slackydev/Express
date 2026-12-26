// @ of a routine whose body comes later
{$mode objfpc}
type TF = function(A: Integer): Integer; function H(A: Integer): Integer; forward; var X: TF = @H;
function H(A: Integer): Integer; begin Result := A + 1; end;
begin writeln(X(8)); end.
