// inherited in methods that are not virtual, with overloads
{$mode objfpc}{$H+}
type
  TB = class public FR: Integer; function resType: Integer; virtual; end;
  TC = class(TB) public function resType: Integer; override; end;
function TB.resType: Integer; begin Result := FR; end;
function TC.resType: Integer;
  function Ev: Integer; begin Result := 3; end;
begin
  if FR = 0 then try Result := Ev(); if Result = 2 then Exit(5); finally FR := Result; end;
  Result := inherited resType();
end;
begin writeln(TC.Create.resType()); end.
