{$DEFINE FOO}
const TWO = 2;
var Bar = False;
begin
  {$IFDEF FOO}WriteLn('foo');{$ELSE}WriteLn('no foo');{$ENDIF}
  {$IFDECL Bar}
    {$IFDEF NOPE}WriteLn('wrong');{$ELSE}WriteLn('bar declared');{$ENDIF}
  {$ELSE}
    WriteLn('wrong');
  {$ENDIF}
  {$IFDECL Baz}WriteLn('wrong');{$ELSE}WriteLn('no baz');{$ENDIF}
  {$IF defined(Lape) and (TWO * 2 = 4) and (SizeOf(Int32) = 4) and ("a" + "b" = "ab")}
  WriteLn('expr');
  {$ELSE}
  WriteLn('wrong');
  {$ENDIF}
end.
