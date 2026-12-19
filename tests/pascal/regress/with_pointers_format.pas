// with on an element or p^ writes through; Inc on a typed pointer steps one element;
// a generic call inside with gets its own argument; Format(fmt, [..])
type R = record a, b: Double; end; PR = ^R;
var x: array[1..2] of R = [[1, 2], [3, 4]]; p: PR; i: Int32;
begin
  p := @x[1];
  with p^ do a := a + 10;
  with x[2] do b := Sqr(b);
  p := @x[low(x)];
  for i := low(x) to high(x) do begin with p^ do b := b + 1; Inc(p); end;
  WriteLn(x);
  WriteLn(Format('%.3f|%d', [ArcSin(1.0), 42]));
end.
