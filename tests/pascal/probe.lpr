program probe;
// Minimal host for tests/pascal/lape_conformance.sh: compiles and runs one file.
// Build: fpc -Mobjfpc -Sh -Fu<compiler dirs> -Fi<compiler dirs> tests/pascal/probe.lpr
{$i header.inc}
uses {$IFDEF UNIX}cthreads,{$ENDIF} SysUtils, xpr.Utils, xpr.Types, xpr.Express;
var Script: TExpress;
begin
  FormatSettings.DecimalSeparator := '.';
  FormatSettings.ThousandSeparator := ',';
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add(IncludeTrailingPathDelimiter(GetCurrentDir));
  try
    Script.CompileFile(ParamStr(1));
    Script.Run();
  except
    on E: Exception do begin WriteLn('EXC: ', E.ClassName, ': ', E.Message); ExitCode := 1; end;
  end;
  Script.Free();
end.
