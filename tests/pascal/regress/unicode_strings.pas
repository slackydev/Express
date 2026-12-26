// UnicodeString: Insert, Delete, Pos, UniqueString
{$mode objfpc}{$H+}{$zerobasedstrings off}
var u, v: UnicodeString; s: string; w: WideChar;
begin u := 'abcd'; v := 'bc'; UniqueString(u); Insert(v, u, 2); writeln(u); w := 'z'; Insert(w, u, 1); writeln(u); Insert('q', u, 3); writeln(u); Delete(u, 1, 2); writeln(u, Pos(v, u), Copy(u, 2, 2), Length(u), UpCase(w), Pos('d', u)); s := 'hello'; Insert('X', s, 2); Insert('YZ', s, 1); writeln(s, Pos('l', s), Pos('lo', s)); writeln(Concat(u, v)); end.
