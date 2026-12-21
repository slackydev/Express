program hello;
{$zerobasedstrings off}
// Express compiled by Express: this program, compiled by cprobe with RUN=1,
// builds Express's compiler and has it compile and run a tiny script.
uses xpr.Dictionary, xpr.Express;
var X: TExpress;
begin
  WriteLn('host: start');
  X := TExpress.Create();
  WriteLn('host: created');
  X.Compile('print 1 + 2', '__main__');
  WriteLn('host: compiled');
  X.Run();
  WriteLn('host: done');
end.
