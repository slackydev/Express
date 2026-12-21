program hello_ffi;
{$zerobasedstrings off}
// FFI in Express compiled by Express: the compiled TExpress runs a script
// that calls C's labs through @native. (libc.so.6: Linux; on Windows use
// msvcrt.dll.)
uses xpr.Dictionary, xpr.Express;
var X: TExpress;
begin
  X := TExpress.Create();
  {$IFDEF WINDOWS}
  X.Compile('@native(''msvcrt.dll::labs'')' + #10 + 'func labs(x: Int32): Int32' + #10 + 'print labs(-42)', '__main__');
  {$ELSE}
  X.Compile('@native(''libc.so.6::labs'')' + #10 + 'func labs(x: Int64): Int64' + #10 + 'print labs(-42)', '__main__');
  {$ENDIF}
  X.Run();
  X.Free();
end.
