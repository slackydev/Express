// Char assigned to a string in a declaration
function FuncA(a: UInt8): AnsiChar;
begin
  Result := AnsiChar(a);
end;
var
  s: string := FuncA(95);
begin
  WriteLn(s);
end.
