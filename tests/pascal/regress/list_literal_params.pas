// A list literal takes its type from the parameter or variable it goes to:
// arrays of the parameter's item type, records from their fields, ranges.
type
  TPoint = record x, y: Int32; end;
  TBox = record x1, y1, x2, y2: Int32; end;

procedure Test(a: array of Int32); begin WriteLn('ints ', Length(a), ' ', a); end;
procedure Test(a: array of String); overload; begin WriteLn('strs ', Length(a)); end;
procedure Test(p: TPoint); overload; begin WriteLn('point ', p.x, ',', p.y); end;
procedure Test(b: TBox); overload; begin WriteLn('box ', b.x2); end;
procedure OnlyPoint(p: TPoint); begin WriteLn('point ', p.x, ',', p.y); end;
procedure Nested(a: array of array of Int32); begin WriteLn(a); end;
procedure Byref(constref a: array of Int32); begin WriteLn(a); end;

var
  x: array of Integer = [1..3, 9];
begin
  Test([1, 2]);
  Test(['a', 'b', 'c']);
  OnlyPoint([4, 5]);
  Test([]);
  Nested([[1], [2, 3]]);
  Byref([5..7]);
  WriteLn(x);
end.
