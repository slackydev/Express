unit RegressCycA;
// used by RegressCycB's interface, and uses RegressCycB in its implementation
{$mode objfpc}
interface
type
  TKind = (kOne, kTwo, kThree);
  TKinds = array [TKind] of Int32;
function KindName(K: TKind): string;
function Twice: Int32;
implementation
uses RegressCycB;
function KindName(K: TKind): string;
begin
  WriteStr(Result, K);
end;
function Twice: Int32;
begin
  Result := Counted * 2;   // RegressCycB's, called without parentheses
end;
end.
