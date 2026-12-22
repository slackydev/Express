program runtests;

{$i header.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils,
  xpr.Utils,
  xpr.Types,
  xpr.Express,
  testunitcache;

// CacheDir: where compiled units are kept, '' to compile all from source
procedure RunScripts(const CacheDir: string; Listing: Boolean);
var
  Script: TExpress;
begin
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.UnitCacheDir := CacheDir;
  Script.CompileFile('../run_tests.xpr');
  if Listing then
    WriteLn(Script.BC.ToString());
  if CacheDir <> '' then
    WriteLn('Units compiled: ', Script.UnitCache.Built, ', read from their files: ', Script.UnitCache.Loaded);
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

const
  CACHE_DIR = 'unit-cache';
begin
  FormatSettings.DecimalSeparator := '.';
  FormatSettings.ThousandSeparator := ',';

  RunScripts('', True);

  // the same with precompiled units: made, then read
  WriteLn('---- Unit files -----------------------------------------------');
  if RunUnitCacheTests() > 0 then
    ExitCode := 1;
  RunScripts(CACHE_DIR, False);
  RunScripts(CACHE_DIR, False);
end.
