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
  SysUtils, Classes, Process, xpr.Utils, xpr.Types, xpr.Intermediate, xpr.Express, xpr.Native.Build;

const
  EXE_FILE    = 'native-test.exe';
  SCRIPT_FILE = 'native-test.xpr';
  STUB_DIR    = '../../compiler/backends/native_x64/bin/';

  // What the backend can not build yet: threads, callbacks and library calls.
  // (test_genericfunc is part of another test and does not compile by itself.)
  NOT_YET: array[0..13] of string = (
    'test_atomics', 'test_callback_errors', 'test_callbacks', 'test_genericfunc',
    'test_signal', 'test_softstop', 'test_sort', 'test_static_array', 'test_thread', 'test_threadlib',
    'test_ui_canvas', 'test_ui_parts', 'test_ui_widget', 'test_ui_window'
  );
  // It writes how long it took
  TIMED = 'test_inline';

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
    BuildExecutable(IR, STUB_DIR + STUB_NAME, EXE_FILE);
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
    DeleteFile(SCRIPT_FILE);
  end;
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
      for i := 0 to High(NOT_YET) do
        if Name = NOT_YET[i] then Name := '';
      if Name <> '' then Files.Add(Name);
    until FindNext(Found) <> 0;
    FindClose(Found);
    Files.Sort();
    for i := 0 to Files.Count - 1 do
      Check(SameAsVM('../' + Files[i] + '.xpr', Files[i] <> TIMED), Files[i]);
    Check(UnhandledError(), 'an error nobody handles');
  finally
    Files.Free();
    DeleteFile(EXE_FILE);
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
