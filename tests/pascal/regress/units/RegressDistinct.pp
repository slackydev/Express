unit RegressDistinct;
{$mode objfpc}
interface
type
  TDPoint  = record X, Y: Integer; end;
  TDPoints = array of TDPoint;
function TDPoints.Who: string;
implementation
function TDPoints.Who: string;
begin
  Result := 'points';
end;
end.
