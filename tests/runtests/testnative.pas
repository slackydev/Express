unit testnative;
// Scripts built as executables (compiler/backends/native_x64) have to write the
// same and end the same as when the VM runs them.
{$i header.inc}

interface

// How many checks failed
function RunNativeTests(): Int32;

implementation

{$IF DEFINED(CPUX86_64) and (DEFINED(LINUX) or DEFINED(WINDOWS))}
uses
  {$IFDEF WINDOWS}Windows,{$ENDIF} SysUtils, Classes, Process, xpr.Utils, xpr.Types, xpr.Intermediate, xpr.Express, xpr.Native.Build;

const
  EXE_FILE    = 'native-test.exe';
  SCRIPT_FILE = 'native-test.xpr';
  STUB_DIR    = '../../compiler/backends/native_x64/bin/';

  // One is part of another test and does not compile by itself, one runs until
  // its host stops it, and one has its host run another script
  LEFT_OUT: array[0..2] of string = ('test_genericfunc', 'test_softstop', 'test_ui_program');
  // They write how fast something was, or threads write in no order
  VARYING: array[0..4] of string = ('test_inline', 'test_sort', 'test_thread', 'test_threadlib', 'test_ui_window');
  // These need the libraries that draw, and one a screen: see testui
  DRAWING: array[0..3] of string = ('test_ui_canvas', 'test_ui_parts', 'test_ui_widget', 'test_ui_window');

procedure Build(const FileName: string);
var
  Script: TExpress;
  IR: TIntermediateCode;
begin
  Script := TExpress.Create();
  try
    Script.Context.LibrarySearchPaths.Add('../../');
    Script.CompileFileToIR(FileName);
    IR := Script.IR;
    BuildExecutable(IR, STUB_DIR + STUB_NAME, EXE_FILE, Script.Context.AppType, Script.Context.AppIcon);
  finally
    Script.Free();
  end;
end;

function RunFile(const FileName, Argument: string; Options: TProcessOptions; out Output: string): Int32;
var
  Arguments: array of string;
begin
  Arguments := [];
  if Argument <> '' then Arguments := [Argument];
  if RunCommandInDir('', ExpandFileName(FileName), Arguments, Output, Result, Options) <> 0 then
    Result := -1
  else if (Result and $FF) = 0 then
    Result := Result shr 8; // as Unix has it: the lowest byte is the signal that ended it
end;

// This program runs a script in the VM when it is given one
function SameAsVM(const FileName: string; CompareOutput: Boolean): Boolean;
var
  Want, Got: string;
  WantCode, GotCode: Int32;
begin
  Result := False;
  try
    Build(FileName);
    WantCode := RunFile(ParamStr(0), FileName, [], Want);
    GotCode  := RunFile(EXE_FILE, '', [], Got);
    Result := (WantCode = GotCode) and ((Want = Got) or not CompareOutput);
    if not Result then
    begin
      WriteLn('---- The VM ended with ', WantCode, ' and wrote');
      WriteLn(Want);
      WriteLn('---- The executable ended with ', GotCode, ' and wrote');
      WriteLn(Got);
    end;
  except
    on E: Exception do WriteLn(E.Message);
  end;
end;

// An error nobody handles: what was written before it is there, then the
// error with the places it came through
function UnhandledError(): Boolean;
var
  Code: TStringList;
  Output: string;
  ExitStatus: Int32;
begin
  Result := False;
  Code := TStringList.Create();
  try
    Code.Text := 'func Inner(n: Int)' + LineEnding +
                 '  if n = 3 then raise new Exception("three")' + LineEnding +
                 'print "before"' + LineEnding +
                 'Inner(3)' + LineEnding +
                 'print "after"' + LineEnding;
    Code.SaveToFile(SCRIPT_FILE);
    try
      Build(SCRIPT_FILE);
      ExitStatus := RunFile(EXE_FILE, '', [poStderrToOutPut], Output);
      Result := (ExitStatus = 1) and (Pos('before', Output) = 1) and
                (Pos('Exception: three', Output) > 0) and (Pos('Inner (', Output) > 0) and
                (Pos(SCRIPT_FILE + ':4:', Output) > 0) and (Pos('after', Output) = 0);
      if not Result then WriteLn('It ended with ', ExitStatus, ' and wrote', LineEnding, Output);
    except
      on E: Exception do WriteLn(E.Message);
    end;
  finally
    Code.Free();
    SysUtils.DeleteFile(SCRIPT_FILE);
  end;
end;

{$IFDEF WINDOWS}
// Is a console opened for a program that starts with these lines?
function HasConsole(const Source: string): Boolean;
var
  Code: TStringList;
  Exe: TMemoryStream;
begin
  Code := TStringList.Create();
  Exe  := TMemoryStream.Create();
  try
    Code.Text := Source;
    Code.SaveToFile(SCRIPT_FILE);
    Build(SCRIPT_FILE);
    Exe.LoadFromFile(EXE_FILE);
    // the subsystem in the PE header: 3 is a console program, 2 is not
    Result := PWord(Exe.Memory + PInt32(Exe.Memory + $3C)^ + 92)^ = 3;
  finally
    Exe.Free();
    Code.Free();
    SysUtils.DeleteFile(SCRIPT_FILE);
  end;
end;

function RightConsole(): Boolean;
const UI = 'import "system/ui.xpr" as *' + LineEnding + 'Window("", 9, 9)';
begin
  Result := False;
  try
    Result := HasConsole('print 1') and not HasConsole(UI) and
              HasConsole('{$apptype console}' + LineEnding + UI) and
              not HasConsole('{$apptype gui}' + LineEnding + 'print 1');
  except
    on E: Exception do WriteLn(E.Message);
  end;
end;

// An icon goes into the file, and the program still runs
function HasIcon(): Boolean;
const
  ICON_FILE = 'native test.ico';
  // one picture of 4 bytes, which starts at 22
  ICON: array[0..25] of Byte = (0,0, 1,0, 1,0, 16,16,0,0, 1,0, 32,0, 4,0,0,0, 22,0,0,0, 1,2,3,4);
var
  Code: TStringList;
  Data: TMemoryStream;
  Module: THandle;
  Output: string;
begin
  Result := False;
  Code := TStringList.Create();
  Data := TMemoryStream.Create();
  try
    try
      Data.WriteBuffer(ICON, SizeOf(ICON));
      Data.SaveToFile(ICON_FILE);
      Code.Text := '{$appicon "' + ICON_FILE + '"}' + LineEnding + 'print "it runs"';
      Code.SaveToFile(SCRIPT_FILE);
      Build(SCRIPT_FILE);
      Module := LoadLibraryExW(EXE_FILE, 0, LOAD_LIBRARY_AS_DATAFILE);
      Result := (FindResourceW(Module, PWideChar(1), PWideChar(RT_GROUP_ICON)) <> 0) and
                (SizeOfResource(Module, FindResourceW(Module, PWideChar(1), PWideChar(RT_ICON))) = 4);
      FreeLibrary(Module);
      Result := (RunFile(EXE_FILE, '', [], Output) = 0) and (Pos('it runs', Output) = 1) and Result;
    except
      on E: Exception do WriteLn(E.Message);
    end;
  finally
    Data.Free();
    Code.Free();
    SysUtils.DeleteFile(SCRIPT_FILE);
    SysUtils.DeleteFile(ICON_FILE);
  end;
end;
{$ENDIF}

function IsIn(const Name: string; const List: array of string): Boolean;
var i: Int32;
begin
  for i := 0 to High(List) do
    if Name = List[i] then Exit(True);
  Result := False;
end;

function RunNativeTests(): Int32;
var
  Found: TSearchRec;
  Files: TStringList;
  Name: string;
  i: Int32;

  procedure Check(Passed: Boolean; const What: string);
  begin
    if Passed then
      WriteLn('passed: ', What)
    else
    begin
      WriteLn('FAILED: ', What);
      Inc(Result);
    end;
  end;

begin
  Result := 0;
  if not FileExists(STUB_DIR + STUB_NAME) then
  begin
    WriteLn('FAILED: compile compiler/backends/native_x64/xprstub.lpi first');
    Exit(1);
  end;

  Files := TStringList.Create();
  try
    if FindFirst('../test_*.xpr', faAnyFile, Found) = 0 then
    repeat
      Name := ChangeFileExt(Found.Name, '');
      if IsIn(Name, LEFT_OUT) then Continue;
      if IsIn(Name, DRAWING) and (GetEnvironmentVariable('EXPRESS_UI_TESTS') <> '1') then Continue;
      Files.Add(Name);
    until FindNext(Found) <> 0;
    FindClose(Found);
    Files.Sort();
    for i := 0 to Files.Count - 1 do
      Check(SameAsVM('../' + Files[i] + '.xpr', not IsIn(Files[i], VARYING)), Files[i]);
    Check(UnhandledError(), 'an error nobody handles');
    {$IFDEF WINDOWS}
    Check(RightConsole(), 'a console only for those that want one');
    Check(HasIcon(), 'an icon');
    {$ENDIF}
  finally
    Files.Free();
    SysUtils.DeleteFile(EXE_FILE);
  end;
end;
{$ELSE}
function RunNativeTests(): Int32;
begin
  WriteLn('skipped: executables are for 64-bit x86 so far');
  Result := 0;
end;
{$ENDIF}

end.
