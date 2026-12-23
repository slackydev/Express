// {$explicitself on}: in a method of a type only Self.X is what Self has, so
// Max(a, b) is the routine. A class of the program has its fields bare still.
{$mode lape}
{$explicitself on}
type
  TA = record q: Int32; end;
  TM = array of array of Single;
  TC = class v: Int32; function Get: Int32; end;
var q: Int32 = 5;
function TA.Max: Int32; begin Result := 77; end;
function TA.Inc(n: Int32): Int32; begin Result := Self.q + n; end;
function TA.Foo(a, b: Int32): Int32;
  function Inner: Int32; begin Result := Max(a, 1) + Self.q; end;
begin
  Inc(a);
  Result := Max(a, b) * 100 + Self.Max + q + Self.Inc(1) + Inner();
end;
function TM.Max: Single; begin Result := 77; end;
function TM.Foo(a, b: Int32): Int32; begin Result := Max(a, b); end;
function TC.Get: Int32; begin Result := v + 1; end;
{$explicitself off}
function TA.Bar: Int32; begin Result := q + Max; end;
var
  t: TA;
  m: TM;
  c: TC;
begin
  t.q := 1000;
  WriteLn(t.Foo(2, 1), ' ', t.Bar, ' ', m.Foo(1, 2));
  c := new TC();
  c.v := 1;
  WriteLn(c.Get());
end.
