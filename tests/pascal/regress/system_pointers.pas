// pointers to records and fields
{$mode objfpc}{$H+}
type TP = ^TS; TS = record a, b: Integer; end;
  TT = class FA, B: Integer; function G: Pointer; procedure S(p: Pointer); end;
function TT.G: Pointer; begin GetMem(TP(Result), SizeOf(TS)); with TP(Result)^ do begin a := FA; b := 3; end; end;
procedure TT.S(p: Pointer); begin with TP(p)^ do begin FA := a + b; end; end;
var s: string; i: Integer; w: Word; d: Double; c: Integer; t: TT; b: Byte; q: Int64;
begin
  Str(5, s); writeln(s); Str(5:4, s); writeln(s,'|'); Str(2.5:0:2, s); writeln(s); Val('12', i, c); writeln(i, ' ', c); Val('1x', i, c); writeln(i, ' ', c);
  Val('$ff', w, c); writeln(w, ' ', c); Val('300', b, c); writeln(b, ' ', c > 0); Val('2.5e1', d, c); writeln(d:0:2, c); Val('-9', q); writeln(q);Val('', i, c); writeln(i, ' ', c);
  Val('2.5x', d, c); writeln(d:0:2, c);
  writeln(Concat('a', 'bc', 'd'), Pos('b', 'abc'), Pos('x', 'abc'), UpCase('q'), Pos('b', 'abcb', 3)); UniqueString(s); Initialize(s); writeln('[', s, ']'); s := 'q'; Finalize(s);
  writeln({$I %LINE%});
  t := TT.Create; t.FA := 6; t.S(t.G); writeln(t.FA); 
end.
