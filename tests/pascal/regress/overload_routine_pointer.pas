// A routine or an address for a Pointer or a number: the Pointer is meant.
// A routine of one's own named as a built-in one is used for a fixed array
program overload_routine_pointer; {$mode objfpc}
type
  TF = procedure(const a: Pointer);
  TFs = array[0..2] of TF;
  TFixed = array[0..3] of Integer;
function N(P: Pointer; s: string = ''): Integer; overload; begin Result := 1; end;
function N(C: PtrUInt; s: string = ''): Integer; overload; begin Result := 2; end;
procedure P1(const a: Pointer); begin end;
procedure Clear(var X: TFixed); begin X[0] := 7; end;
function Len(const X: TFixed): Integer; begin Result := 99; end;
var X: TFs; f: TF; i: Integer; a: TFixed;
begin
  i := 1; X[1] := @P1; f := @P1;
  WriteLn(N(X[i]), N(f), N(@P1), N(@i), N(nil), N(5), N(PtrUInt(i)));
  Clear(a); WriteLn(a[0], ' ', Len(a), ' ', Length(a));
end.
