{$mode lape}
// {$mode lape}: a method goes by the name of the type it was declared for, and
// `type X = type Y` is a type of its own that has the methods of Y too.
type
  TP     = record X, Y: Int32; end;
  TPA    = array of TP;
  TPoly  = type TPA;
  TPoly2 = array of TP;
  TBase  = type Pointer;
  TMid   = type TBase;
  TOther = type TBase;
  TNum   = type Double;
  THandle = type UInt64;
var
  G: Int32;

function TPoly.Contains(P: TP): Boolean; begin Result := False; end;
function TPoly.Foo: Int32;  begin Result := 1; end;
function TPA.Foo: Int32;    begin Result := 2; end;
function TPoly2.Foo: Int32; begin Result := 3; end;

function TBase.N: String;   begin Result := 'B'; end;
function TOther.N: String;  begin Result := 'O'; end;
function TMid.K: String;    begin Result := 'MK'; end;
function TOther.K: String;  begin Result := 'OK'; end;
function TNum.K: String;    begin Result := 'NK'; end;
function Double.K: String;  begin Result := 'DK'; end;
function THandle.K: String; begin Result := 'HK'; end;

property TMid.Col: Int32; begin Result := G + PtrUInt(Pointer(Self)) mod 2; end;
property TMid.Col(V: Int32); begin WriteLn(PtrUInt(Pointer(Self))); G := V; end;

var
  a: TPA; b: TPoly; c: TPoly2;
  m: TMid; o: TOther; p: TBase; d: TNum; e: Double; h: THandle; u: UInt64;
begin
  SetLength(a, 1);
  WriteLn(a.Foo(), ' ', b.Foo(), ' ', c.Foo());
  b := TPoly(a);
  WriteLn(a.Contains(a[0]), ' ', b.Contains(a[0]));
  WriteLn(b.Unique());
  a := b; b := a;

  WriteLn(m.N, ' ', m.K, ' ', o.N, ' ', o.K, ' ', p.N, ' ', d.K, ' ', e.K, ' ', h.K);
  d := 5; e := d + 1; d := e; WriteLn(d, ' ', e);
  h := 5; u := h; h := u + 1; WriteLn(h, ' ', u, ' ', h = u);
  p := m; m := TMid(p); WriteLn(p = m, ' ', m = nil);
  m := TMid(Pointer(4)); m.Col := 5; WriteLn(m.Col);
end.
