// class methods of a generic class
{$mode objfpc}
type
  generic TS<T> = class
  public type TArr = array of T;
  private F: T;
  protected
    class function Best(const A: TArr; N: Integer): T;
  public
    class function Biggest(const A: TArr): T;
    class procedure Fill(var A: TArr; V: T);
    constructor Create(const A: TArr);
    function Get: T;
  end;
class function TS.Best(const A: TArr; N: Integer): T;
var i: Integer;
begin
  Result := A[0];
  for i := 1 to N - 1 do if A[i] > Result then Result := A[i];
end;
class function TS.Biggest(const A: TArr): T;
begin Result := Best(A, Length(A)); end;
class procedure TS.Fill(var A: TArr; V: T);
var i: Integer;
begin for i := 0 to High(A) do A[i] := V; end;
constructor TS.Create(const A: TArr);
begin F := Biggest(A); end;
function TS.Get: T; begin Result := F; end;
type TI = specialize TS<Integer>; TD = specialize TS<Double>;
procedure P;
type S = specialize TS<string>;
var a: S.TArr;
begin a := S.TArr.Create('b', 'q', 'c'); writeln(S.Biggest(a)); S.Fill(a, 'z'); writeln(a[2]); end;
var a: TI.TArr; d: TD.TArr; o: TI;
begin
  a := TI.TArr.Create(3, 9, 4); writeln(TI.Biggest(a));
  d := TD.TArr.Create(3.5, 9.25); writeln(TD.Biggest(d):0:2);
  o := TI.Create(a); writeln(o.Get); o.Free; P;
end.
