program cprobe;
(*
  Compiles Express's own source with Express's Pascal frontend, without running
  it (RUN=1 runs it too). Each argument is compiled on its own; the result is
  COMPILE-OK <file> or COMPILE-EXC <file> :: <error>. BT=1 adds the host's
  backtrace. Run it from the repository root: the search paths are relative.
*)
{$i header.inc}
uses {$IFDEF UNIX}cthreads,{$ENDIF} SysUtils, Classes, xpr.Utils, xpr.Types, xpr.Express, xpr.PascalTokenizer;
const Dirs: array[0..7] of string = ('compiler', 'compiler/imports', 'compiler/backends/vm', 'compiler/backends/vm/includes', 'compiler/backends/x64', 'compiler/backends/native_x64', 'compiler/ffi', 'compiler/extra');
var Script: TExpress; i, k: Integer;
begin
  PascalIncludePaths := ['compiler', 'compiler/imports', 'compiler/backends/vm', 'compiler/backends/vm/includes', 'compiler/backends/x64', 'compiler/backends/native_x64', 'compiler/ffi', 'compiler/extra'];
  for i := 1 to ParamCount do
  begin
    Script := TExpress.Create();
    // (a for-in over a literal [..] of strings cuts them to the first's length in FPC 3.2)
    for k := 0 to High(Dirs) do
      Script.Context.LibrarySearchPaths.Add(ExpandFileName(Dirs[k]));
    try
      Script.CompileFile(ParamStr(i));
      WriteLn('COMPILE-OK ', ParamStr(i));
      if GetEnvironmentVariable('DUMP') <> '' then WriteLn(Script.Context.Intermediate.ToString());
      if GetEnvironmentVariable('RUN') = '1' then Script.Run();
    except
      on E: Exception do begin WriteLn('COMPILE-EXC ', ParamStr(i), ' :: ', E.ClassName, ': ', E.Message); if GetEnvironmentVariable('BT')='1' then DumpExceptionBackTrace(Output); end;
    end;
    Script.Free;
  end;
end.
