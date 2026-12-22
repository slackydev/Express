program hello3;
{$zerobasedstrings off}
uses xpr.Dictionary, xpr.Express;
procedure T(const src: string);
var X: TExpress;
begin
  WriteLn('--- ', src);
  X := TExpress.Create();
  X.Compile(src, '__main__');
  X.Run();
  X.Free;
end;
begin
  T('print 7');
  T('print ''hi''');
  T('var x := 5' + #10 + 'print x');
  T('var x: Int32 := 5' + #10 + 'print x + 1');
  T('print 1.5');
end.
