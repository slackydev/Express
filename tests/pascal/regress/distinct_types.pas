// type TPolygon = type TPoints: the two have their own methods and overloads
program distinct_types;
{$mode objfpc}
uses RegressDistinct;
type
  TPolygon = type TDPoints;
  TMeters  = type Double;
  TPlain   = array of Integer;
  TOther   = type TPlain;
  TCaption = type string;

function TPolygon.Who: string; begin Result := 'polygon'; end;
function TOther.Who: string;   begin Result := 'other'; end;
function TPlain.Who: string;   begin Result := 'plain'; end;

procedure Show(x: Double); overload;  begin WriteLn('double'); end;
procedure Show(x: TMeters); overload; begin WriteLn('meters'); end;

var
  a: TDPoints; b: TPolygon; p: TPlain; o: TOther;
  m: TMeters; d: Double; c: TCaption;
begin
  WriteLn(a.Who(), ' ', b.Who(), ' ', p.Who(), ' ', o.Who());
  a := b; b := a; o := p;
  SetLength(o, 2);
  WriteLn(Length(o));
  m := 1; d := 2;
  Show(m); Show(d); Show(m + d);
  c := 'hey'; c := c + 'x';
  WriteLn(c, ' ', Length(c));
end.
