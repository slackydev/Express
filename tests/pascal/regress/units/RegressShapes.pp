unit RegressShapes;

interface

type
  TVec = record
    X, Y: Integer;
  end;

var
  Loaded: Integer;

function LenSq(const V: TVec): Integer;
procedure Report;

implementation

uses RegressCounter;

var
  Calls: Integer;

function Sq(X: Integer): Integer;
begin
  Result := X * X;
end;

function LenSq(const V: TVec): Integer;
begin
  Inc(Calls);
  Result := Sq(V.X) + Sq(V.Y);
end;

procedure Report;
begin
  WriteLn('RegressShapes: ', Calls, ' calls, counter at ', NextCount());
end;

initialization
  Loaded := Loaded + 1;
  WriteLn('RegressShapes: initialization');

finalization
  WriteLn('RegressShapes: finalization');
end.
