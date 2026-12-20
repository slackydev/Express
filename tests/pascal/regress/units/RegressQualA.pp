unit RegressQualA;

interface

type
  TPoint = record
    X, Y: Integer;
  end;

var
  Tag: string;

function Who: string;
function Origin: TPoint;

implementation

function Who: string;
begin
  Result := 'A';
end;

function Origin: TPoint;
begin
  Result.X := 1;
  Result.Y := 2;
end;

initialization
  Tag := 'tag A';
  WriteLn('RegressQualA: initialization');
end.
