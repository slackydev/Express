unit testui;
// The toolkit for windows (system/ui.xpr): what it draws, its loop, and Stop of
// the host while a window is idle.
//
// They need the libraries that the layer of the system is made of, and those
// with windows a screen. Without them they are left out, which is an error with
// EXPRESS_UI_TESTS=1 in the environment.

{$i header.inc}

interface

// How many checks failed
function RunUITests(): Int32;

implementation

uses
  SysUtils, Classes, dynlibs, xpr.Types, xpr.Express, xpr.MainThread;

type
  TStopper = class(TThread)
    Script: TExpress;
    procedure Execute(); override;
  end;

  TCase = record Name, Code: string; end;

const
  {$IF defined(LINUX)}
  LIBS: array[0..4] of string = ('libX11.so.6', 'libcairo.so.2', 'libpango-1.0.so.0', 'libpangocairo-1.0.so.0', 'libgobject-2.0.so.0');
  {$ENDIF}

  LIMIT = 10000; // ms, for a machine that is busy: they take 500

  STOPS: array[0..3] of TCase = (
    (Name: 'an idle window in Run'; Code:
      'win.Run()'),
    (Name: 'an idle window beside the main body'; Code:
      'win.Start()' + LineEnding +
      'win.Wait()'),
    (Name: 'a main body that calculates beside a window'; Code:
      'win.Start()' + LineEnding +
      'var n := 0' + LineEnding +
      'while True do n += 1'),
    (Name: 'a window in a handler of another one'; Code:
      'win.After(1, lambda()' + LineEnding +
      '  Window(''Second'', 100, 100).Run())' + LineEnding +
      'win.Run()')
  );

type
  TJob = record
    FileName, Code: string;
    Stops: Boolean;
    Error: string;
    State: Int32;
  end;

var
  Job: TJob;
  Running: Int32; // set by the script

// The first statement of the script tells that it runs. Before that the JIT takes its
// time, which is longer on a slow machine
procedure TStopper.Execute();
var
  From: QWord;
begin
  From := GetTickCount64();
  while (Running = 0) and (GetTickCount64() - From < LIMIT) do Sleep(5);
  Sleep(500);
  Script.Stop();
end;

procedure RunJob();
var
  Script: TExpress;
  Stopper: TStopper;
begin
  Job.Error := '';
  Job.State := -1;
  Stopper := nil;
  Script := TExpress.Create();
  try
    Script.Context.LibrarySearchPaths.Add('../../');
    if Job.FileName <> '' then
      Script.CompileFile(Job.FileName)
    else
      Script.Compile(Job.Code, 'ui');
    if Job.Stops then
    begin
      Stopper := TStopper.Create(True);
      Stopper.Script := Script;
      Stopper.Start();
    end;
    Script.Run();
    if Script.VM.UnhandledError then Job.Error := 'it ended with an exception'
    else if Job.Stops then           Job.State := Script.GetVar('state');
  except
    on E: Exception do Job.Error := E.Message;
  end;
  if Stopper <> nil then
  begin
    Stopper.WaitFor();
    Stopper.Free();
  end;
  Script.Free();
end;

// As a host does that has windows: on macOS the main thread is kept for them
procedure Run();
begin
  {$IFDEF DARWIN}
  RunBesideMainThread(@RunJob);
  {$ELSE}
  RunJob();
  {$ENDIF}
end;

function Missing(): string;
{$IF defined(LINUX)}
var
  Name: string;
  Handle: TLibHandle;
begin
  Result := '';
  for Name in LIBS do
  begin
    Handle := LoadLibrary(Name);
    if Handle = NilHandle then Exit(Name);
    UnloadLibrary(Handle);
  end;
end;
{$ELSE}
begin
  Result := '';
end;
{$ENDIF}

function RunUITests(): Int32;

  procedure Skip(const What, Why: string);
  begin
    if GetEnvironmentVariable('EXPRESS_UI_TESTS') = '1' then
    begin
      WriteLn('FAIL ', What, ': there is no ', Why);
      Inc(Result);
    end
    else
      WriteLn('left out: ', What, ', there is no ', Why);
  end;

  procedure RunFile(const FileName: string);
  begin
    Job := Default(TJob);
    Job.FileName := '../' + FileName;
    Run();
    if Job.Error = '' then Exit;
    WriteLn('FAIL ', FileName, ': ', Job.Error);
    Inc(Result);
  end;

var
  i: Int32;
  Start: QWord;
begin
  Result := 0;
  if Missing() <> '' then
  begin
    Skip('all of it', Missing());
    Exit;
  end;
  RunFile('test_ui_canvas.xpr');
  RunFile('test_ui_document.xpr');
  RunFile('test_ui_widget.xpr');
  RunFile('test_ui_parts.xpr');
  {$IFDEF LINUX}
  if GetEnvironmentVariable('DISPLAY') = '' then
  begin
    Skip('windows', 'display');
    Exit;
  end;
  {$ENDIF}
  RunFile('test_ui_window.xpr');
  RunFile('test_ui_program.xpr');

  for i := 0 to High(STOPS) do
  begin
    Job.FileName := '';
    Job.Stops    := True;
    Job.Code := '{$hints off}' + LineEnding +
                'import ''system/ui.xpr'' as *' + LineEnding +
                'var state: Int32 = 1' + LineEnding +
                'var running: ^Int32 := Pointer(PtrInt(' + IntToStr(PtrInt(@Running)) + '))' + LineEnding +
                'running^ := 1' + LineEnding +
                'var win := Window(''Stop'', 200, 100)' + LineEnding +
                STOPS[i].Code + LineEnding +
                'state := 2'; // the script ends before this
    Running := 0;
    Start := GetTickCount64();
    Run();
    if (Job.Error = '') and (Job.State = 1) and (GetTickCount64() - Start < 2 * LIMIT) then
      WriteLn('ok   stop: ', STOPS[i].Name)
    else
    begin
      WriteLn('FAIL stop: ', STOPS[i].Name, ', state ', Job.State, ' in ', GetTickCount64() - Start, ' ms. ', Job.Error);
      Inc(Result);
    end;
  end;
end;

end.
