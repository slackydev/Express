program hello_jit;
{$zerobasedstrings off}
// The native JIT in Express compiled by Express: the compiled TExpress
// compiles a script under {$jit max}, writes its loop as x86-64 code to
// memory from mmap (VirtualAlloc on Windows, through the FFI) and runs it.
uses xpr.Dictionary, xpr.Express;
var X: TExpress;
begin
  X := TExpress.Create();
  X.Compile(
    '{$jit max}' + #10 +
    'var s: Int64 := 0' + #10 +
    'for(var i:=0; i<1000000; i+=1) do' + #10 +
    '  s += i * 3 + (i and 7)' + #10 +
    'print s', '__main__');
  X.Run();
  X.Free();
end.
