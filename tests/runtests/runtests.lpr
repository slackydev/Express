program runtests;

{$i header.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils,
  xpr.Utils,
  xpr.Types,
  xpr.Express;

procedure RunScript(const FileName: string);
var
  Script: TExpress;
begin
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.CompileFile(FileName);
  WriteLn(Script.BC.ToString());
  try
    Script.Run();
  except
    on E: Exception do
    begin
      WriteLn(E.ToString);
      DumpExceptionBacktrace(Output);
      ExitCode := 1;
    end;
  end;
  Script.Free();
end;

begin
  FormatSettings.DecimalSeparator := '.';
  FormatSettings.ThousandSeparator := ',';

  RunScript('../run_tests.xpr');
  // by itself: it is compiled differently in a program with the JIT off somewhere
  RunScript('../test_jit_whole.xpr');
end.
