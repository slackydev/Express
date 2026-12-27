// with on a record in a field of an object works on that field, and so does an
// assignment to a pointer's memory seen as a record
program with_record_field; {$mode objfpc}
type
  TPos = record Line, Col: Integer; Name: string; end;
  TOuter = record A: Integer; P: TPos; end;
  TT = class
    P: TPos; O: TOuter; List: array of TOuter;
    procedure Bare; procedure ViaSelf; procedure Deep;
    function Give: TPos;
    property Prop: TPos read Give;
  end;
  PPos = ^TPos;
procedure TT.Bare; begin with P do begin Line := 1; Col := 2; Name := 'bare'; end; end;
procedure TT.ViaSelf; begin with Self.P do Inc(Line, 10); end;
procedure TT.Deep; begin with O.P do Line := 7; with O do begin A := 8; with P do Col := 9; end; end;
function TT.Give: TPos; begin Result := P; end;
var t: TT; g: TOuter; a, b, c: TMethod; q: Pointer; r: TPos;
begin
  t := TT.Create;
  t.Bare; t.ViaSelf; t.Deep;
  WriteLn(t.P.Line, ' ', t.P.Col, ' ', t.P.Name, ' ', t.O.A, t.O.P.Line, t.O.P.Col);
  with t.P do Line := 3;
  with t.Prop do WriteLn(Line, ' ', Name);
  SetLength(t.List, 2);
  with t.List[1].P do Line := 4;
  with g.P do Line := 5;
  WriteLn(t.P.Line, t.List[1].P.Line, g.P.Line);

  a.Code := Pointer(5); a.Data := Pointer(6);
  q := @b; TMethod(q^) := a;
  q := @a; c := TMethod(q^);
  WriteLn(PtrUInt(b.Code), PtrUInt(b.Data), PtrUInt(c.Code), PtrUInt(c.Data));
  q := @r; TPos(q^) := t.P; TPos(q^).Col := 12;
  with TPos(q^) do Line := 11;
  WriteLn(r.Line, ' ', r.Col, ' ', r.Name);
end.
