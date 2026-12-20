unit RegressQualB;

interface

uses RegressQualA;

var
  Tag: string;

function Who: string;
function Both: string;

implementation

function Who: string;
begin
  Result := 'B';
end;

// its own Who hides A's, A's stays reachable by the unit's name
function Both: string;
begin
  Result := Who + RegressQualA.Who + ' ' + RegressQualB.Who;
end;

initialization
  Tag := 'tag B';
  WriteLn('RegressQualB: initialization');
end.
