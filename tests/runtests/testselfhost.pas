unit testselfhost;
// Express compiled by Express (tests/selfhost/hello.pas) has it compile and run
// examples/pi.xpr (a shorter one on hosts without native code). All of what that takes must be given back: a reference
// counted once too often anywhere in the compiler shows up here.
{$i header.inc}

interface

// How many checks failed
function RunSelfHostTests(): Int32;

implementation

uses
  SysUtils, xpr.Utils, xpr.Types, xpr.Express, xpr.PascalTokenizer;

const
  HELLO = 'tests/selfhost/hello.pas';

  // The script's own memory after the run. It is 0 as of now; one compiler
  // that is not let go of is megabytes.
  MAX_SPILLED = 16 * 1024;

  // What is kept with the compiled code. About 6 MB of it at JIT max.
  MAX_JIT = 20 * 1024 * 1024;

  SourceDirs: array[0..6] of string = (
    'compiler', 'compiler/imports', 'compiler/backends/vm', 'compiler/backends/vm/includes',
    'compiler/backends/x64',
    'compiler/ffi', 'compiler/extra'
  );

function RunHello(const Jit: string): Boolean;
var
  Script: TExpress;
  Code: string;
  i: Int32;
begin
  Result := False;
  Code := StringReplace(LoadFileContents(HELLO), '{$jit max}', '{$jit ' + Jit + '}', []);
  if Pos('{$jit ' + Jit + '}', Code) = 0 then
  begin
    WriteLn('FAILED: no {$jit max} to replace in ' + HELLO);
    Exit;
  end;

  {$IF DEFINED(xpr_DisableJIT) or not DEFINED(CPUX86_64)}
  // pi.xpr takes minutes without native code
  Code := StringReplace(Code, 'examples/pi.xpr', 'examples/expressions.xpr', []);
  {$ENDIF}

  Script := TExpress.Create();
  try
    for i := 0 to High(SourceDirs) do
      Script.Context.LibrarySearchPaths.Add(ExpandFileName(SourceDirs[i]));
    try
      Script.Compile(Code, HELLO, xlPascal);
      Script.Run();
      Result := (not Script.VM.UnhandledError) and
                (Script.MemorySpilled <= MAX_SPILLED) and (Script.JitMemoryUsed <= MAX_JIT);
    except
      on E: Exception do WriteLn(E.ToString);
    end;
    if Result then Write('passed') else Write('FAILED');
    WriteLn(': self-host with jit ', Jit, ', ', Script.MemorySpilled, ' bytes spilled, ',
            Script.JitMemoryUsed div 1024, ' KB with the JIT code');
  finally
    Script.Free();
  end;
end;

function RunSelfHostTests(): Int32;
var
  OldDir: string;
  OldPaths: TStringArray;
begin
  Result   := 0;
  OldDir   := GetCurrentDir();
  OldPaths := PascalIncludePaths;
  SetCurrentDir('../../'); // the paths in it are from there
  PascalIncludePaths := ['compiler', 'compiler/imports', 'compiler/backends/vm', 'compiler/backends/vm/includes',
                         'compiler/backends/x64', 'compiler/ffi', 'compiler/extra'];
  try
    if not RunHello('off') then Inc(Result);
    if not RunHello('max') then Inc(Result);
  finally
    PascalIncludePaths := OldPaths;
    SetCurrentDir(OldDir);
  end;
end;

end.
