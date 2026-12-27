program parseprobe;
// Parse-only host: runs the Pascal frontend over each file given and prints
// PARSE-OK or PARSE-EXC with the first error. Nothing is compiled or run.
// Used to track how much of Express's own source the frontend can read:
//   for f in $(find compiler -name '*.pas'); do parseprobe $f; done
// Run from the repository root (the system units and the include paths below
// are relative to it).
// Build: fpc -Mobjfpc -Sh -Fu<compiler dirs> -Fi<compiler dirs> tests/pascal/parseprobe.lpr
{$i header.inc}
uses {$IFDEF UNIX}cthreads,{$ENDIF} SysUtils, Classes, xpr.Utils, xpr.Types, xpr.Tokenizer, xpr.Tree,
  xpr.CompilerContext, xpr.Express, xpr.PascalTokenizer, xpr.PascalParser, xpr.Import.System;
var
  Script: TExpress;
  Tokens: TTokenizer;
  i: Integer;
  Source: TStringList;
begin
  // FPC's -Fi for the compiler's own sources
  PascalIncludePaths := ['compiler', 'compiler/imports', 'compiler/backends/vm', 'compiler/backends/vm/includes',
                         'compiler/backends/x64', 'compiler/backends/native_x64', 'compiler/ffi', 'compiler/extra'];
  for i := 1 to ParamCount do
  begin
    Script := TExpress.Create();
    Source := TStringList.Create();
    try
      try
        Source.LoadFromFile(ParamStr(i));
        Script.Context.MainFileContents := Source.Text;
        Script.Context.MainFileName := ParamStr(i);
        ImportPascalCompatModules(Script.Context);
        Tokens := TokenizePascal(ParamStr(i), Source.Text);
        ParsePascal(Tokens, Script.Context);
        WriteLn('PARSE-OK ', ParamStr(i));
      except
        on E: Exception do
          WriteLn('PARSE-EXC ', ParamStr(i), ' :: ', E.ClassName, ': ', E.Message);
      end;
    finally
      Source.Free();
      Script.Free();
    end;
  end;
end.
