// Pascal sets: set of an enum, an int subrange, chars; literals with ranges;
// + - * = <> <= >= in; Include/Exclude; Length; for-in; printing.
type
  TColor = (Red, Green, Blue, Black);
  TColors = set of TColor;
  TSmall = set of 1..200;
  TLetters = set of 'a'..'z';

var
  c: TColors;
  s: TSmall;
  l: TLetters;
  col: TColor;
  i: Int32;
begin
  c := [Red, Blue..Black];
  WriteLn(c, ' ', Length(c));
  c := c - [Blue];
  c := c + Green;
  WriteLn(c, ' ', Green in c, ' ', Blue in c);
  WriteLn(c * [Green, Blue], ' ', [Red] <= c, ' ', c >= [Blue], ' ', c = [Red, Green, Black]);
  Include(c, Blue);
  Exclude(c, Red);
  for col in c do Write(col, ' ');
  WriteLn();

  s := [];
  s := s + [5..8, 150];
  WriteLn(s, ' ', Length(s), ' ', 7 in s, ' ', 9 in s);
  for i in s do Write(i, ' ');
  WriteLn();
  WriteLn(s <> [5..8, 150]);

  l := ['b'..'d', 'x'];
  WriteLn('c' in l, ' ', 'e' in l, ' ', Length(l));
end.
