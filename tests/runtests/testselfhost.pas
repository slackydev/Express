unit testselfhost;
// Express compiled by Express (tests/selfhost/hello.pas) has it compile and run
// examples/pi.xpr: machine code made by machine code that was made here. All of
// what that takes must be given back: a reference counted once too often anywhere
// in the compiler shows up here.
{$i header.inc}

interface

// How many checks failed
function RunSelfHostTests(): Int32;

implementation

uses
  SysUtils, xpr.Utils, xpr.Types, xpr.Express, xpr.PascalTokenizer;

const
  HELLO = 'tests/selfhost/hello.pas';

  // The script's own memory after the run; one compiler that is not let go of
  // is megabytes.
  MAX_SPILLED = 64 * 1024;

  SourceDirs: array[0..3] of string = (
    'compiler', 'compiler/imports', 'compiler/extra', 'tests/selfhost/rtl'
  );

function RunHello(): Boolean;
var
  Script: TExpress;
  i: Int32;
begin
  Result := False;
  Script := TExpress.Create();
  // to optimize all of the compiler takes minutes on one thread, and says nothing
  // about what is given back. (When Express is built it is optimized)
  Script.OptimizeLevel := 0;
  try
    for i := 0 to High(SourceDirs) do
      Script.Context.LibrarySearchPaths.Add(ExpandFileName(SourceDirs[i]));
    try
      Script.CompileFile(HELLO);
      Script.Run();
      Result := (not Script.UnhandledError()) and (Script.MemorySpilled <= MAX_SPILLED);
    except
      on E: Exception do WriteLn(E.ToString);
    end;
    if Result then Write('passed') else Write('FAILED');
    WriteLn(': self-host, ', Script.MemorySpilled, ' bytes spilled');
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
  PascalIncludePaths := ['compiler', 'compiler/imports', 'compiler/extra'];
  try
    if not RunHello() then Inc(Result);
  finally
    PascalIncludePaths := OldPaths;
    SetCurrentDir(OldDir);
  end;
end;

end.
