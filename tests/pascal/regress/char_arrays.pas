// arrays of Char as text
{$mode objfpc}{$H+}
uses SysUtils;
const k: array[0..3] of Char = 'abcd'; k2: array[1..5] of Char = 'xy';
var b: array[0..9] of Char; s: string; c: array[1..4] of Char; p: PChar;
function L(p: PChar): Integer; begin Result := StrLen(p); end;
begin
  b := 'Az09'; s := b; writeln(s, Length(s)); writeln(b); c := 'wxyz'; writeln(c); s := 'q' + c; writeln(s);
  writeln(b = 'Az09', c = 'wxyz'); p := b; writeln(p, L(b), L(@b[0])); p := @b; writeln(p); s := string(c); writeln(s, k, Length(k2));
  writeln(StrPas(b)); writeln(UpperCase(c));
end.
