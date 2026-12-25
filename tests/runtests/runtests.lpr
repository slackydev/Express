program runtests;
{
  runtests [part ..]: all parts, or only those named. Each is a process of its own
  under all.sh, so that they run side by side.
}

{$i header.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils,
  xpr.Utils,
  xpr.Types,
  xpr.Express,
  testunitcache,
  testhost,
  testffi,
  testselfhost,
  testlape;

// CacheDir: where compiled units are kept, '' to compile all from source. Those
// runs are not optimized: they have the same LLVM IR (testunitcache compares it)
procedure RunScript(const FileName: string; const CacheDir: string = '');
var
  Script: TExpress;
begin
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.UnitCacheDir := CacheDir;
  if CacheDir <> '' then Script.OptimizeLevel := 0;
  Script.CompileFile(FileName);
  if CacheDir <> '' then
    WriteLn('Units compiled: ', Script.UnitCache.Built, ', read from their files: ', Script.UnitCache.Loaded);
  try
    Script.Run();
    if Script.UnhandledError() then ExitCode := 1;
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

// Whether this part is to run
function Part(const Name, Title: string): Boolean;
var i: Int32;
begin
  Result := ParamCount() = 0;
  for i := 1 to ParamCount() do
    if ParamStr(i) = Name then Result := True;
  if Result then WriteLn('---- ', Title, ' ', StringOfChar('-', 60 - Length(Title)));
end;

procedure Failures(Count: Int32);
begin
  if Count > 0 then ExitCode := 1;
end;

const
  CACHE_DIR = 'unit-cache';
var
  i: Int32;
begin
  FormatSettings.DecimalSeparator := '.';
  FormatSettings.ThousandSeparator := ',';

  if Part('scripts', 'Scripts') then
  begin
    RunScript('../run_tests.xpr');
    RunScript('../test_ordchr.xpr');
    // by itself: it hides names of the system library
    RunScript('../test_system_namespace.xpr');
  end;

  if Part('host', 'Under a host')                     then Failures(RunHostTests());
  if Part('ffi',  'Native functions and callbacks')   then Failures(RunFFITests());
  if Part('lape', 'Under a host written for Lape')    then Failures(RunLapeTests());
  if Part('self', 'Express compiled by Express')      then Failures(RunSelfHostTests());
  if Part('unit', 'Unit files')                       then Failures(RunUnitCacheTests());

  // the scripts with precompiled units: made, then read
  if Part('cache', 'Scripts with unit files') then
    for i := 1 to 2 do
    begin
      RunScript('../run_tests.xpr', CACHE_DIR);
      RunScript('../units/import_system_namespace.xpr', CACHE_DIR);
    end;
end.
