program Main;

{$IFDEF WINDOWS}
  {$APPTYPE CONSOLE}
{$ENDIF}

{$i header.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils, Variants,
  xpr.Utils,
  xpr.Types,
  xpr.Express,
  xpr.MainThread,
  xpr.nativebench,
  xpr.PascalTokenizer,
  xpr.Intermediate,
  {$IFDEF CPUX86_64}
  xpr.Native.Build,
  {$ENDIF}
  xpr.Bytecode
  {$IFDEF WINDOWS}
  ,Windows  // UTF-8
  {$ENDIF};

const
  TrackMemoryAllocCount = True;

var
  // extra unit search paths given on the command line (-u <dir>)
  SearchPaths: array of string;
  // where compiled units are kept (--unit-cache=<dir>)
  UnitCacheDir: string = '';
  // write the unit there instead of running a script (--export=<dir>)
  ExportDir: string = '';
  // make this executable of the script instead of running it (--build=<file>)
  BuildFile: string = '';
  // .. with this icon (--icon=<file.ico>)
  IconFile: string = '';

  MemTracking: record
    Enabled: Boolean;
    Count: Int64;
    MemManager: TMemoryManager;
    DefaultMemManager: TMemoryManager;
  end;

function MyAllocMem(Size:ptruint):Pointer;
begin
  if MemTracking.Enabled then
    Inc(MemTracking.Count);
  Result := MemTracking.DefaultMemManager.AllocMem(Size);
end;

function MyGetMem(Size:ptruint):Pointer;
begin
  if MemTracking.Enabled then
    Inc(MemTracking.Count);
  Result := MemTracking.DefaultMemManager.GetMem(Size);
end;

var
  ScriptArg: string = '';
  QuietMode: Boolean = False;
  PascalMode: Boolean = False;

function ScriptFile(const Default: string): string;
begin
  if ScriptArg <> '' then Result := ScriptArg else Result := Default;
end;

procedure AddSearchPaths(Script: TExpress);
var i: Int32;
begin
  Script.UnitCacheDir := UnitCacheDir;
  for i := 0 to High(SearchPaths) do
    Script.Context.LibrarySearchPaths.Add(SearchPaths[i]);
  // last, the folder of this executable: system/ is found from anywhere
  // when the host sits in the repository root
  Script.Context.LibrarySearchPaths.Add(ExtractFilePath(ExpandFileName(ParamStr(0))));

  // these are added here for now to test selfhosting readyness
  Script.Context.LibrarySearchPaths.Add('compiler/');
  Script.Context.LibrarySearchPaths.Add('compiler/imports');
  Script.Context.LibrarySearchPaths.Add('compiler/ffi');
  Script.Context.LibrarySearchPaths.Add('compiler/extra');
  Script.Context.LibrarySearchPaths.Add('compiler/backends/vm');
  Script.Context.LibrarySearchPaths.Add('compiler/backends/vm/includes');
  Script.Context.LibrarySearchPaths.Add('compiler/backends/x64');
  Script.Context.LibrarySearchPaths.Add('compiler/backends/native_x64');
end;

procedure RunScript(const AFileName: string);
var
  Script: TExpress;
  exec_t: Double;
  Resultvar: Variant;
  StartHeapUsed: SizeInt;
begin
  WriteFancy('--- Running Script: %s ---', [AFileName]);
  StartHeapUsed := GetFPCHeapStatus().CurrHeapUsed;
  WriteLn('Program use so far: ', (GetFPCHeapStatus().CurrHeapUsed - StartHeapUsed) div 1024,' KB');

  Script := TExpress.Create;
  AddSearchPaths(Script);

  // --- COMPILATION ---
  WriteFancy('Compiling...');

  MemTracking.Enabled := True;
  MemTracking.Count := 0;
  Script.CompileFile(AFileName);
  MemTracking.Enabled := False;

  //WriteFancy(Script.BC.ToString(True));

  // After compiling, read the stats from the properties.
  WriteFancy('Parsed source in %.3f ms', [Script.ParseTimeMs]);
  WriteFancy('Compiled AST in %.3f ms', [Script.ASTCompileTimeMs]);
  WriteFancy('Emitted Bytecode in %.3f ms', [Script.BytecodeEmitTimeMs]);
  WriteFancy('Total compile time: %.3f ms', [Script.TotalCompileTimeMs]);
  WriteFancy('Memory used for compilation: %.4f MB', [Script.CompileMemoryUsedMb]);
  if TrackMemoryAllocCount then
    WriteFancy('Memory allocation calls for complilation: %d', [MemTracking.Count]);

  WriteLn;

  // --- EXECUTION ---
  WriteLn('Executing...');

  MemTracking.Count := 0;
  MemTracking.Enabled := True;

  exec_t := MarkTime();
  Script.Run();
  exec_t := MarkTime() - exec_t;

  MemTracking.Enabled := True;

  WriteFancy('Executed in %.3f ms', [exec_t]);
  WriteFancy('Memory spilled in execution: %d bytes', [Script.MemorySpilled]);
  WriteFancy('Memory held with the JIT code: %d KB', [Script.JitMemoryUsed div 1024]);
  if TrackMemoryAllocCount then
    WriteFancy('Memory allocation calls in execution: %d', [MemTracking.Count]);

  // --- Example of getting a result back ---
  //resultVar := Script.GetVar('t');
  //if not VarIsNull(resultVar) then
  //  WriteFancy('Script returned ''t'': %s ms', [string(resultVar)]);
  Script.Free;

  WriteLn('Program holds: ', (GetFPCHeapStatus().CurrHeapUsed - StartHeapUsed) div 1024,' KB [note may be FPC that retians - inaccurate]');
  WriteLn();
  WriteLn('Native: ');
  //XprNativeBenchmark.ShellSort();
  //XprNativeBenchmark.SplitTPA();
  //XprNativeBenchmark.Pidigits();
  //XprNativeBenchmark.DotProduct();
  //XprNativeBenchmark.Scimark();
end;

procedure ExportUnit();
var
  Script: TExpress;
  Written: string;
begin
  Script := TExpress.Create;
  try
    AddSearchPaths(Script);
    Written := Script.ExportUnit(ScriptArg, ExportDir);
    WriteLn('Exported ', Written);
  except
    on E: Exception do
    begin
      WriteLn('Cannot export: ', E.Message);
      ExitCode := 1;
    end;
  end;
  Script.Free;
end;

procedure BuildScript();
{$IFDEF CPUX86_64}
var
  Script: TExpress;
  IR: TIntermediateCode;
begin
  Script := TExpress.Create;
  try
    AddSearchPaths(Script);
    Script.CompileFileToIR(ScriptArg);
    IR := Script.IR;
    if IconFile = '' then IconFile := Script.Context.AppIcon;
    BuildExecutable(IR, FindStub(), BuildFile, Script.Context.AppType, IconFile);
    WriteLn('Built ', BuildFile);
  except
    on E: Exception do
    begin
      WriteLn('Cannot build: ', E.Message);
      ExitCode := 1;
    end;
  end;
  Script.Free;
end;
{$ELSE}
begin
  WriteLn('Cannot build: this needs the 64-bit x86 version');
  ExitCode := 1;
end;
{$ENDIF}

procedure RunPascalScript();
var
  Script: TExpress;
begin
  Script := TExpress.Create;
  AddSearchPaths(Script);

  Writeln('[Executing]');
  try
    try
      Script.RunFile(ScriptFile('tests/pascal-test.pas'));
    except on E:Exception do
      WriteLn(E.Message);
    end;
  finally
    Script.Free;
  end;

  Writeln('[Execution success]');
  ReadLn;
end;

procedure RunTests();
begin
  WriteFancy('Express Host ' + {$I %Date%} + ' ' + {$I %Time%});
  WriteFancy('-----------------------------------');

  RunScript(ScriptFile('tests/run_tests.xpr'));

  WriteFancy('');
  WriteFancy('Press enter to exit...');
  ReadLn;
end;

// Only what the script writes, each line as soon as it is written, also into a
// pipe: for programs that run scripts and show what they say
procedure RunQuiet();
var
  Script: TExpress;
begin
  TTextRec(Output).FlushFunc := TTextRec(Output).InOutFunc;
  Script := TExpress.Create;
  AddSearchPaths(Script);
  try
    Script.CompileFile(ScriptArg);
    Script.Run();
  except
    on E: Exception do
    begin
      WriteLn(E.Message);
      ExitCode := 1;
    end;
  end;
  Script.Free;
end;

procedure AddSearchPathList(const List: string);
var Dir: string;
begin
  // several at once: -u "lib;units" (':' between them works too on Unix)
  for Dir in List.Split([';' {$IFDEF UNIX}, ':'{$ENDIF}]) do
    if Dir <> '' then
    begin
      SetLength(SearchPaths, Length(SearchPaths) + 1);
      SearchPaths[High(SearchPaths)] := ExpandFileName(Dir);
    end;
end;

procedure Usage();
begin
  WriteLn('usage: main [options] [script]');
  WriteLn('  -u <dir>, -u<dir>, -Fu<dir>, --unit-path=<dir>');
  WriteLn('             also look for imported units / `uses` units in <dir>;');
  WriteLn('             repeat it, or give several separated by ''', PathSeparator, '''');
  WriteLn('  -d<name>   define <name> for {$IFDEF} in Pascal source (-dFPC for source written for FPC)');
  WriteLn('  --unit-cache=<dir>');
  WriteLn('             keep imported units compiled in <dir>, and read them from there');
  WriteLn('             for as long as their source stays the same');
  WriteLn('  --export=<dir>');
  WriteLn('             write the unit given in place of a script to <dir>, as one .xpu');
  WriteLn('             file that programs can import without its source');
  WriteLn('  --build=<file>');
  WriteLn('             make an executable of the script, for the system this runs on.');
  WriteLn('             EXECUTABLE is defined in it');
  WriteLn('  --icon=<file.ico>');
  WriteLn('             the icon of that executable, on Windows');
  WriteLn('  -p         run as the Pascal test (default script tests/pascal-test.pas)');
  WriteLn('  -q         only show what the script writes, without waiting for Enter at the end');
  WriteLn('  -h         this text');
  WriteLn('With no script, tests/run_tests.xpr runs.');
end;

// [options] [script]: options may come before or after the script
function ParseCommandLine(): Boolean;
var
  i: Int32;
  Arg: string;
begin
  Result := True;
  i := 1;
  while i <= ParamCount() do
  begin
    Arg := ParamStr(i);
    if (Arg = '-u') or (Arg = '--unit-path') then
    begin
      Inc(i);
      if i > ParamCount() then
      begin
        WriteLn('missing directory after ', Arg);
        Exit(False);
      end;
      AddSearchPathList(ParamStr(i));
    end
    else if Arg.StartsWith('--unit-path=') then
      AddSearchPathList(Copy(Arg, Length('--unit-path=') + 1, MaxInt))
    else if Arg.StartsWith('--unit-cache=') then
      UnitCacheDir := Copy(Arg, Length('--unit-cache=') + 1, MaxInt)
    else if Arg.StartsWith('--export=') then
      ExportDir := Copy(Arg, Length('--export=') + 1, MaxInt)
    else if Arg.StartsWith('--build=') then
    begin
      BuildFile := Copy(Arg, Length('--build=') + 1, MaxInt);
      SetLength(PascalDefines, Length(PascalDefines) + 1);
      PascalDefines[High(PascalDefines)] := 'EXECUTABLE';
    end
    else if Arg.StartsWith('--icon=') then
      IconFile := Copy(Arg, Length('--icon=') + 1, MaxInt)
    else if Arg.StartsWith('-Fu') then
      AddSearchPathList(Copy(Arg, 4, MaxInt))
    else if Arg.StartsWith('-u') then
      AddSearchPathList(Copy(Arg, 3, MaxInt))
    else if Arg.StartsWith('-d') and (Length(Arg) > 2) then
    begin
      SetLength(PascalDefines, Length(PascalDefines) + 1);
      PascalDefines[High(PascalDefines)] := Copy(Arg, 3, MaxInt);
    end
    else if Arg = '-p' then
      PascalMode := True
    else if (Arg = '-q') or (Arg = '--quiet') then
      QuietMode := True
    else if (Arg = '-h') or (Arg = '--help') then
    begin
      Usage();
      Exit(False);
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      WriteLn('unknown option ', Arg);
      Usage();
      Exit(False);
    end
    else
      ScriptArg := Arg;
    Inc(i);
  end;
end;

(*
  Example of running functions.

  Running methods directly can be as useful as reading variable states in the
  middle of a script-run.

  This is not a threaded example, to do so under a new thread when we already
  have an instance of express VM running we copy it's state and call:

    Method := Script.GetMethod('FooBar');
    VM     := NewForThread.NewForThread(Script.VM, Method, Script.BC.Code.Size);
    VM.CallFunction(Script.BC, Method, [@MyRes, @MyVar1, @MyVar2])
*)
procedure RunFunction();
var
  Script: TExpress;

  MyVar1: Int64 = 20;
  MyVar2: Int64 = 10;
  MyRes:  Int64 = 5;
begin
  Script := TExpress.Create;
  try
    Script.Compile(
      'func MulFunc(x,y:int): int' + LineEnding +
      '  return x*y              ' + LineEnding +

      'func DivFunc(x,y:int): int' + LineEnding +
      '  return x/y              ' + LineEnding +

      'func Increase(ref x:int)' + LineEnding +
      '  x += 1                ' + LineEnding
    );
    Script.SetupVM();
    WriteFancy(Script.BC.ToString(True));

    if Script.Call('MulFunc', [@MyRes, @MyVar1, @MyVar2]) then
      WriteLn('Result = ', MyRes);

    if Script.Call('DivFunc', [@MyRes, @MyVar1, @MyVar2]) then
      WriteLn('Result = ', MyRes);

    if Script.Call('Increase', [@MyRes]) then
      WriteLn('Result = ', MyRes);
  finally
    Script.Free;
  end;
end;

procedure Work();
begin
  if ExportDir <> '' then
    ExportUnit()
  else if (BuildFile <> '') and (ScriptArg <> '') then
    BuildScript()
  else if QuietMode and (ScriptArg <> '') then
    RunQuiet()
  else if PascalMode then
    RunPascalScript()
  else
    RunTests();
end;

begin
  if TrackMemoryAllocCount then
  begin
    MemTracking.Count := 0;
    MemTracking.Enabled := False;
    GetMemoryManager(MemTracking.DefaultMemManager);
    MemTracking.MemManager := MemTracking.DefaultMemManager;
    MemTracking.MemManager.AllocMem := @MyAllocMem;
    MemTracking.MemManager.GetMem := @MyGetMem;
    SetMemoryManager(MemTracking.MemManager);
  end;

  {$IFDEF WINDOWS}
  SetConsoleOutputCP(CP_WINUNICODE);  // UTF-8
  {$ENDIF}

  FormatSettings.DecimalSeparator := '.';
  FormatSettings.ThousandSeparator := ',';

  //RunFunction();

  if not ParseCommandLine() then
  begin
    ExitCode := 1;
    Exit;
  end;

  // macOS has windows on the main thread only: it is kept free for them
  // (-dBESIDE_MAIN_THREAD does the same elsewhere, to try it)
  {$IF defined(DARWIN) or defined(BESIDE_MAIN_THREAD)}
  RunBesideMainThread(@Work);
  {$ELSE}
  Work();
  {$ENDIF}
end.
