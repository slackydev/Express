unit RegressCycB;
{$mode objfpc}
interface
uses RegressCycA;
var Sizes: TKinds;
function Counted: Int32;
function Pick(N: Int32 = 2): TKind;
implementation
function Counted: Int32;
var K: TKind;
begin
  Result := 0;
  for K := Low(TKind) to High(TKind) do
    Result += Sizes[K];
end;
function Pick(N: Int32): TKind;   // the default comes from the interface
begin
  Result := TKind(N);
end;
end.
