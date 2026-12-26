// nested types of a generic class
{$mode objfpc}
type generic TS<T> = class public type TArr = array of T; class procedure Q(var A: TArr; B: Boolean); end;
class procedure TS.Q(var A: TArr; B: Boolean); begin A[0] := 9; end;
procedure R(p: Pointer);
type S = specialize TS<Integer>;
type PB = ^Boolean;
var b: Boolean;
begin b := True; S.Q(S.TArr(p^), PB(@b)^); end;
type SI = specialize TS<Integer>; var a: SI.TArr;
begin SetLength(a, 2); R(@a); writeln(a[0]); end.
