// variant records with a tag
{$mode objfpc}
type TV = record a: Boolean; case b: Byte of 0: (x: Int64); 1: (y: Integer; z: Pointer); end;
  TW = record q: Integer; v: TV; s: string; end;
const V: TV = (a: True; b: 3; y: 77); W: TW = (q: 0; v: (a: True; b: 1; x: 5)); W2: array[0..1] of TW = ((q: 1; v: (a: False; b: 1; x: 5); s: #97), (q: 4));
begin writeln(v.a, v.b, v.y, ' ', w.q, w.v.x, w.s, '|', w2[0].s, w2[1].s, w2[1].q); end.
