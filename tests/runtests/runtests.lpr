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
  testunitcache,
  testffi,
  testwaits,
  testui,
  testselfhost,
  testlape;

// CacheDir: where compiled units are kept, '' to compile all from source
procedure RunScript(const FileName: string; const CacheDir: string = '');
var
  Script: TExpress;
begin
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.UnitCacheDir := CacheDir;
  Script.CompileFile(FileName);
  if CacheDir = '' then
    WriteLn(Script.BC.ToString())
  else
    WriteLn('Units compiled: ', Script.UnitCache.Built, ', read from their files: ', Script.UnitCache.Loaded);
  try
    Script.Run();
    if Script.VM.UnhandledError then ExitCode := 1;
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
var
  i: Int32;
begin
  FormatSettings.DecimalSeparator := '.';
  FormatSettings.ThousandSeparator := ',';

  RunScript('../run_tests.xpr');
  // by itself: it is compiled differently in a program with the JIT off somewhere
  RunScript('../test_jit_whole.xpr');
  RunScript('../test_ordchr.xpr');
  // by itself: it hides names of the system library
  RunScript('../test_system_namespace.xpr');

  WriteLn('---- Native functions and callbacks ----------------------------');
  if RunFFITests() > 0 then
    ExitCode := 1;

  WriteLn('---- Waits and Stop --------------------------------------------');
  if RunWaitTests() > 0 then
    ExitCode := 1;

  WriteLn('---- Windows --------------------------------------------------');
  if RunUITests() > 0 then
    ExitCode := 1;

  WriteLn('---- Under a host written for Lape -----------------------------');
  if RunLapeTests() > 0 then
    ExitCode := 1;

  WriteLn('---- Express compiled by Express ------------------------------');
  if RunSelfHostTests() > 0 then
    ExitCode := 1;

  // the same with precompiled units: made, then read
  WriteLn('---- Unit files -----------------------------------------------');
  if RunUnitCacheTests() > 0 then
    ExitCode := 1;
  for i := 1 to 2 do
  begin
    RunScript('../run_tests.xpr', CACHE_DIR);
    RunScript('../units/import_jit_whole.xpr', CACHE_DIR);
    RunScript('../units/import_system_namespace.xpr', CACHE_DIR);
  end;
end.
