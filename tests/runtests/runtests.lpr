program runtests;

{$i header.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils,
  Math,
  xpr.Utils,
  xpr.Types,
  xpr.Bytecode,
  xpr.Express,
  testunitcache,
  testffi,
  testhost,
  testwaits,
  testui,
  testselfhost,
  testnative,
  testlape;

// The bytecode of the test that failed: of the file, not one of the system
// library, that is nearest to where the error was raised
procedure PrintBytecode(Script: TExpress);
var
  i, pc: PtrInt;
  Doc, Failed: string;
begin
  Failed := '';
  for i := 0 to Min(Script.VM.ErrorTraceCount, Length(Script.VM.ErrorTrace)) - 1 do
  begin
    pc := (PtrUInt(Script.VM.ErrorTrace[i]) - PtrUInt(@Script.BC.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    if (pc < 0) or (pc > Script.BC.Docpos.High) then Continue;
    Doc := Script.BC.Docpos.Data[pc].Document;
    if Pos('/system/', '/' + StringReplace(Doc, '\', '/', [rfReplaceAll])) > 0 then Continue;
    Failed := Doc;
    Break;
  end;
  if Failed = '' then Exit;
  WriteLn('---- Bytecode of ', Failed, ', which failed ----');
  WriteLn(Script.BC.ToString(False, Failed));
end;

// CacheDir: where compiled units are kept, '' to compile all from source
procedure RunScript(const FileName: string; const CacheDir: string = '');
var
  Script: TExpress;
begin
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.UnitCacheDir := CacheDir;
  Script.CompileFile(FileName);
  if CacheDir <> '' then
    WriteLn('Units compiled: ', Script.UnitCache.Built, ', read from their files: ', Script.UnitCache.Loaded);
  try
    Script.Run();
    if Script.VM.UnhandledError then
    begin
      ExitCode := 1;
      PrintBytecode(Script);
    end;
  except
    on E: Exception do
    begin
      WriteLn(E.ToString);
      DumpExceptionBacktrace(Output);
      ExitCode := 1;
      PrintBytecode(Script);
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

  // for testnative, which compares with what this writes
  if ParamCount = 1 then
  begin
    RunScript(ParamStr(1));
    Exit;
  end;

  RunScript('../run_tests.xpr');
  // by itself: it is compiled differently in a program with the JIT off somewhere
  RunScript('../test_jit_whole.xpr');
  RunScript('../test_ordchr.xpr');
  // by itself: it hides names of the system library
  RunScript('../test_system_namespace.xpr');
  // by itself: methods go by the names of types where a unit is in Lape mode
  RunScript('../test_lape_unit.xpr');

  WriteLn('---- Native functions and callbacks ----------------------------');
  if RunFFITests() > 0 then
    ExitCode := 1;

  WriteLn('---- The VM without a run --------------------------------------');
  if RunHostTests() > 0 then
    ExitCode := 1;

  WriteLn('---- Executables ----------------------------------------------');
  if RunNativeTests() > 0 then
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
    RunScript('../units/import_lape_unit.xpr', CACHE_DIR);
  end;
end.
