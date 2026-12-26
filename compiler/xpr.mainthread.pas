unit xpr.MainThread;
{
  Work that only the main thread of the program may do: on macOS that is
  everything with windows. So a host runs its scripts beside it there
  (RunBesideMainThread), and the main thread takes what they ask it to do
  (RunOnMainThread in system/threading.xpr).

  A host with a loop of its own on the main thread sets OnMainThread instead.
}
{$I header.inc}

interface

uses SysUtils;

type
  TMainThreadJob = procedure(); cdecl;
  // Has to run Job on the main thread, and to return when it is done
  TMainThreadHook = procedure(Job: TMainThreadJob);

var
  OnMainThread: TMainThreadHook = nil;

// Runs Proc in a thread of its own, and the jobs of RunOnMainThread in this
// one, the main thread. Returns when Proc is over. What Proc raises is raised
// here.
procedure RunBesideMainThread(Proc: TProcedure);

// Runs Job on the main thread and waits for it. When nobody takes work there,
// Job runs in the calling thread.
procedure RunOnMainThread(Job: TMainThreadJob);

implementation

uses xpr.Cycles;

{$IFDEF EXPRESS}
procedure RunBesideMainThread(Proc: TProcedure);
begin
  Proc();
end;

procedure RunOnMainThread(Job: TMainThreadJob);
begin
  Job();
end;
{$ELSE}
const
  // as much as the main thread of a program has
  STACK_SIZE = 8 * 1024 * 1024;

type
  PQueuedJob = ^TQueuedJob;
  TQueuedJob = record
    Job:  TMainThreadJob;
    Done: PRTLEvent;
    Next: PQueuedJob;
  end;

var
  Lock:    TRTLCriticalSection; // over the variables below
  Queue:   PQueuedJob = nil;    // first in, first out
  Taking:  Boolean = False;     // the main thread takes jobs
  Loop:    TThreadID;           // that one
  Main:    TThreadID;           // of the program, which loaded this unit
  Wake:    PRTLEvent;           // a job, or the end of Proc
  Error:   TObject;

function Beside(Proc: Pointer): PtrInt;
begin
  Result := 0;
  try
    TProcedure(Proc)();
  except
    Error := TObject(AcquireExceptionObject());
  end;
  EnterCriticalSection(Lock);
  Taking := False;
  RTLEventSetEvent(Wake);
  LeaveCriticalSection(Lock);
end;

procedure RunBesideMainThread(Proc: TProcedure);
var
  Thread, ID: TThreadID;
  J: PQueuedJob;
  Over: Boolean;
  E: TObject;
begin
  Wake   := RTLEventCreate();
  Error  := nil;
  Loop   := GetCurrentThreadId();
  Taking := True;
  Thread := BeginThread(@Beside, Pointer(Proc), ID, STACK_SIZE);
  repeat
    RTLEventWaitFor(Wake);
    repeat
      EnterCriticalSection(Lock);
      J := Queue;
      if J <> nil then Queue := J^.Next;
      Over := (J = nil) and not Taking;
      LeaveCriticalSection(Lock);
      if J <> nil then
      begin
        J^.Job();
        RTLEventSetEvent(J^.Done);
      end;
    until J = nil;
  until Over;
  WaitForThreadTerminate(Thread, 0);
  CloseThread(Thread);
  RTLEventDestroy(Wake);
  E     := Error;
  Error := nil;
  if E <> nil then raise E;
end;

procedure RunOnMainThread(Job: TMainThreadJob);
var
  J: TQueuedJob;
  P: ^PQueuedJob;
  Outside: Int32;
begin
  J := Default(TQueuedJob);
  J.Job := Job;
  EnterCriticalSection(Lock);
  if Taking and (GetCurrentThreadId() <> Loop) then
  begin
    J.Done := RTLEventCreate();
    P := @Queue;
    while P^ <> nil do P := @P^^.Next;
    P^ := @J;
    RTLEventSetEvent(Wake);
  end;
  LeaveCriticalSection(Lock);

  // (outside of the VM: the job may collect cycles, as in any other wait)
  if J.Done <> nil then
  begin
    Outside := XprStepOut();
    RTLEventWaitFor(J.Done);
    XprStepIn(Outside);
    RTLEventDestroy(J.Done);
  end
  else if Assigned(OnMainThread) and (GetCurrentThreadId() <> Main) then
  begin
    Outside := XprStepOut();
    OnMainThread(Job);
    XprStepIn(Outside);
  end else
    Job();
end;

initialization
  InitCriticalSection(Lock);
  Main := GetCurrentThreadId();

finalization
  DoneCriticalSection(Lock);
{$ENDIF}

end.
