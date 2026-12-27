unit testwaits;
// Stop of the host reaches a script that waits: for a signal, for time, or for
// a thread of its own that does. And Pause and Stop reach every loop.

{$i header.inc}

interface

// How many checks failed
function RunWaitTests(): Int32;

implementation

uses
  SysUtils, Classes, xpr.Types, xpr.Express, xpr.MainThread;

type
  TStopper = class(TThread)
    Script: TExpress;
    procedure Execute(); override;
  end;

  TCase = record Name, Code: string; end;

const
  LIMIT = 10000; // ms, for a machine that is busy: they take 150

  CASES: array[0..4] of TCase = (
    (Name: 'a signal that never comes'; Code:
      'new TSignal().Wait()'),
    (Name: 'a signal with a limit, in a loop'; Code:
      'var s := new TSignal()' + LineEnding +
      'while True do s.Wait(60000)'),
    (Name: 'time'; Code:
      'while True do Sleep(60000)'),
    (Name: 'a thread that waits'; Code:
      'ThreadJoin(ThreadSpawn(lambda()' + LineEnding +
      '  new TSignal().Wait()))' + LineEnding +
      'while True do Sleep(60000)'),
    // how a thread that sleeps in native code is woken: another one waits
    // here for the stop, and what follows without a loop still runs
    (Name: 'a thread that watches for it'; Code:
      'var never: array[0..1] of Int32' + LineEnding +
      'func Watch()' + LineEnding +
      '  ref state, never' + LineEnding +
      '  if __signal_wait(addr(never), -1) < 0 then state += 10' + LineEnding +
      'ThreadJoin(ThreadSpawn(Watch))' + LineEnding +
      'while True do Sleep(60000)')
  );
  WANT: array[0..4] of Int32 = (1, 1, 1, 1, 11);

procedure TStopper.Execute();
begin
  Sleep(150);
  Script.Stop();
end;

// What a script asks for the main thread runs there, and the script waits
const
  MAIN_JOBS =
    'import ''system/threading.xpr'' as *' + LineEnding +
    'var here := GetThreadID()' + LineEnding +
    'var there := here' + LineEnding +
    'var count: Int32 = 0' + LineEnding +
    'var caught: Int32 = 0' + LineEnding +
    'func Ask()' + LineEnding +
    '  ref there, count' + LineEnding +
    '  for(var i := 0; i < 50; i += 1) do' + LineEnding +
    '    var add := 1' + LineEnding +
    '    RunOnMainThread(lambda()' + LineEnding +
    '      there := GetThreadID()' + LineEnding +
    '      count += add)' + LineEnding +
    'Ask()' + LineEnding +
    'var moved: Int32 = 0' + LineEnding +
    'if here != there then moved := 1' + LineEnding +
    'ThreadJoin(ThreadSpawn(Ask))' + LineEnding +
    'try' + LineEnding +
    '  RunOnMainThread(lambda()' + LineEnding +
    '    raise new Exception("from there"))' + LineEnding +
    'except on E: Exception do' + LineEnding +
    '  if E.Message = "from there" then caught := 1';

  // a thread sleeps in native code, and the cycles of this one are collected
  SLEEP_IN_C =
    {$IF defined(WINDOWS)}
    '@native(''kernel32.dll::Sleep'')' + LineEnding + '@waits' + LineEnding +
    'func NativeSleep(t: UInt32); stdcall' + LineEnding +
    'const LONG := 1000' + LineEnding +
    {$ELSE}
    '@native(''' + {$IFDEF DARWIN}'/usr/lib/libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF} + '::usleep'')' + LineEnding + '@waits' + LineEnding +
    'func NativeSleep(t: UInt32): Int32; cdecl' + LineEnding +
    'const LONG := 1000000' + LineEnding +
    {$ENDIF}
    'type TNode = class' + LineEnding +
    '  var other: TNode' + LineEnding +
    '  var data: array of Int' + LineEnding +
    'func Cycle(data: array of Int)' + LineEnding +
    '  var a := new TNode()' + LineEnding +
    '  a.other := new TNode()' + LineEnding +
    '  a.other.other := a' + LineEnding +
    '  a.data := data' + LineEnding +
    'var data: array of Int = [1]' + LineEnding +
    'var t := ThreadSpawn(lambda()' + LineEnding +
    '  NativeSleep(LONG))' + LineEnding +
    'Sleep(100)' + LineEnding +
    'for(var i := 0; i < 20000; i += 1) do Cycle(data)' + LineEnding +
    'var collected: Int32 = 0' + LineEnding +
    'if data._refcnt() < 10000 then collected := 1' + LineEnding +
    'ThreadJoin(t)';

var
  JobResult: string;

procedure RunMainJobs();
var Script: TExpress;
begin
  JobResult := '';
  Script := TExpress.Create();
  try
    Script.Context.LibrarySearchPaths.Add('../../');
    Script.Compile('{$hints off}' + LineEnding + MAIN_JOBS, 'mainjobs');
    Script.Run();
    JobResult := Format('%d %d %d', [Int32(Script.GetVar('count')), Int32(Script.GetVar('caught')), Int32(Script.GetVar('moved'))]);
  except
    on E: Exception do JobResult := E.Message;
  end;
  Script.Free();
end;

function CollectsWhileInC(): Boolean;
var Script: TExpress;
begin
  Result := False;
  Script := TExpress.Create();
  try
    Script.Context.LibrarySearchPaths.Add('../../');
    Script.Compile('{$hints off}' + LineEnding + SLEEP_IN_C, 'sleepinc');
    Script.Run();
    Result := Script.GetVar('collected') = 1;
  except
    on E: Exception do WriteLn(E.Message);
  end;
  Script.Free();
end;

procedure RaiseBeside();
begin
  raise Exception.Create('beside');
end;

function RunMainThreadTests(): Int32;

  procedure Check(const What, Want: string);
  begin
    if JobResult = Want then
      WriteLn('ok   main thread: ', What)
    else
    begin
      WriteLn('FAIL main thread: ', What, ': ', JobResult, ', not ', Want);
      Inc(Result);
    end;
  end;

begin
  Result := 0;
  RunBesideMainThread(@RunMainJobs);
  Check('jobs of a script beside it', '100 1 1');
  RunMainJobs();
  Check('without a loop they run where they are', '100 1 0');
  JobResult := '';
  try
    RunBesideMainThread(@RaiseBeside);
  except
    on E: Exception do JobResult := E.Message;
  end;
  Check('an exception comes back', 'beside');
end;

type
  TRunner = class(TThread)
    Script: TExpress;
    procedure Execute(); override;
  end;

procedure TRunner.Execute();
begin
  try
    Script.Run();
  except
    on E: Exception do WriteLn(E.Message);
  end;
end;

// Loops that never end, with nothing in them that would look for a stop. All
// of them count in n.
function RunLoopTests(): Int32;
const
  LOOPS: array[0..4] of TCase = (
    (Name: 'while'; Code:
      'while True do n += 1'),
    (Name: 'repeat'; Code:
      'repeat' + LineEnding +
      '  n += 1' + LineEnding +
      'until n < 0'),
    (Name: 'continue'; Code:
      'func Work()' + LineEnding +
      '  ref n' + LineEnding +
      '  var x := 0' + LineEnding +
      '  repeat' + LineEnding +
      '    x += 1' + LineEnding +
      '    if x % 7 != 0 then continue' + LineEnding +
      '    n := x' + LineEnding +
      '  until x < 0' + LineEnding +
      'Work()'),
    // (the main program ends, its thread does not)
    (Name: 'a thread'; Code:
      'func Work()' + LineEnding +
      '  ref n' + LineEnding +
      '  while True do n += 1' + LineEnding +
      'ThreadSpawn(Work)'),
    (Name: 'a thread of a thread'; Code:
      'func Work()' + LineEnding +
      '  ref n' + LineEnding +
      '  while True do n += 1' + LineEnding +
      'func Outer()' + LineEnding +
      '  ThreadSpawn(Work)' + LineEnding +
      '  while True do Sleep(10)' + LineEnding +
      'ThreadSpawn(Outer)' + LineEnding +
      'while True do Sleep(10)')
  );
var
  Script: TExpress;

  // Does n come to be more than Old in time?
  function Counts(Old: Int64): Boolean;
  var Start: QWord;
  begin
    Start := GetTickCount64();
    while (Script.GetVar('n') <= Old) and (GetTickCount64() - Start < LIMIT) do Sleep(1);
    Result := Script.GetVar('n') > Old;
  end;

  function Ends(Runner: TRunner): Boolean;
  var Start: QWord;
  begin
    Start := GetTickCount64();
    while (not Runner.Finished) and (GetTickCount64() - Start < LIMIT) do Sleep(1);
    Result := Runner.Finished;
  end;

var
  i: Int32;
  Old: Int64;
  JIT, Error: string;
  Runner: TRunner;
begin
  Result := 0;
  for JIT in ['off', 'low', 'on', 'max'] do
    for i := 0 to High(LOOPS) do
    begin
      Script := TExpress.Create();
      Script.Context.LibrarySearchPaths.Add('../../');
      Script.Compile('{$jit ' + JIT + '}{$hints off}' + LineEnding + 'import ''system/threading.xpr'' as *' + LineEnding +
                     'var n: Int' + LineEnding + LOOPS[i].Code, 'loops');
      Runner := TRunner.Create(True);
      Runner.Script := Script;
      Runner.Start();
      Sleep(100); // it makes the VM that n is in

      Error := '';
      if not Counts(0) then Error := 'does not run';
      Script.Pause();
      Sleep(30);
      Old := Script.GetVar('n');
      Sleep(50);
      if Script.GetVar('n') <> Old then Error := 'runs on when paused';
      Script.Resume();
      if not Counts(Old) then Error := 'does not go on';
      // every other time while it is paused
      if i and 1 = 0 then Script.Pause();
      Script.Stop();
      if not Ends(Runner) then
      begin
        WriteLn('FAIL loop: ', LOOPS[i].Name, ', JIT ', JIT, ': does not stop');
        Inc(Result);
        Continue; // it cannot be freed
      end;
      Runner.Free();
      Script.Free(); // waits for the threads
      if Error = '' then
        WriteLn('ok   loop: ', LOOPS[i].Name, ', JIT ', JIT)
      else
      begin
        WriteLn('FAIL loop: ', LOOPS[i].Name, ', JIT ', JIT, ': ', Error);
        Inc(Result);
      end;
    end;

  // freed without a stop, and its thread cleans up
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.Compile('{$hints off}' + LineEnding + 'import ''system/threading.xpr'' as *' + LineEnding +
                 'var n: Int' + LineEnding +
                 'func Work()' + LineEnding +
                 '  ref n' + LineEnding +
                 '  try' + LineEnding +
                 '    while True do n += 1' + LineEnding +
                 '  finally' + LineEnding +
                 '    print "cleaned up"' + LineEnding +
                 'ThreadSpawn(Work)', 'loops');
  Script.Run();
  if Counts(0) then
    WriteLn('ok   loop: a thread of a program that is over')
  else
    Inc(Result);
  Script.Free();
end;

function RunWaitTests(): Int32;
var
  i, State: Int32;
  JIT: string;
  Start: QWord;
  Script: TExpress;
  Stopper: TStopper;
begin
  Result := RunMainThreadTests() + RunLoopTests();
  if CollectsWhileInC() then
    WriteLn('ok   collects while a thread is in a @waits function')
  else
  begin
    WriteLn('FAIL collects while a thread is in a @waits function');
    Inc(Result);
  end;
  for JIT in ['off', 'max'] do
    for i := 0 to High(CASES) do
    begin
      Script := TExpress.Create();
      Script.Context.LibrarySearchPaths.Add('../../');
      Stopper := TStopper.Create(True);
      Stopper.Script := Script;
      State := -1;
      Start := GetTickCount64();
      try
        Script.Compile('{$jit ' + JIT + '}{$hints off}' + LineEnding + 'import ''system/threading.xpr'' as *' + LineEnding +
                       'var state: Int32 = 1' + LineEnding + CASES[i].Code + LineEnding +
                       // the stop is where it waits: nothing after that runs
                       'for(var i := 0; i < 2; i += 1) do state += 100', 'waits');
        Stopper.Start();
        Script.Run();
        State := Script.GetVar('state');
      except
        on E: Exception do WriteLn(E.Message);
      end;
      Stopper.WaitFor();
      if (State = WANT[i]) and (GetTickCount64() - Start < LIMIT) then
        WriteLn('ok   stop: ', CASES[i].Name, ', JIT ', JIT)
      else
      begin
        WriteLn('FAIL stop: ', CASES[i].Name, ', state ', State, ' in ', GetTickCount64() - Start, ' ms');
        Inc(Result);
      end;
      Stopper.Free();
      Script.Free();
    end;
end;

end.
