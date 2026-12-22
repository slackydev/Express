program hello_quicksort;
// The self-compiled Express compiles and runs examples/Quicksort.xpr
// (strings and arrays through its own refcounting: printing the array).
{$zerobasedstrings off}
uses xpr.Dictionary, xpr.Express;
var X: TExpress;
begin
  X := TExpress.Create();
  X.CompileFile('examples/Quicksort.xpr');
  WriteLn('guest: compiled');
  X.Run();
  WriteLn('guest: done');
  X.Free;
end.
