unit xpr.Waiting;
{
  Waits of a script's threads: for a TSignal (system/threading.xpr), for time,
  or inside native code.

  A thread that waits is outside of the VM: the cycles of the others are
  collected meanwhile (xpr.Cycles). It uses no CPU, and Stop of the host wakes
  it.
}
{$I header.inc}

interface

uses SysUtils, xpr.Types, xpr.Interpreter;

type
  // The fields of a TSignal
  TSignalState = packed record
    IsSet:  Int32;
    Manual: Int32; // stays set, and wakes all, until it is reset
  end;
  PSignalState = ^TSignalState;

const
  WAIT_STOPPED = -1; // the script has to end: the next jump back does it
  WAIT_TIMEOUT = 0;
  WAIT_DONE    = 1;

procedure SignalSet(Signal: PSignalState);
procedure SignalReset(Signal: PSignalState);

// Signal = nil only waits for the time. Milliseconds < 0: with no limit.
function SignalWait(Signal: PSignalState; Milliseconds: Int64): Int32;

// Ends the script that Interp runs, or the one thread if it is a runner of the
// host, and wakes what waits in it
procedure StopAndWake(var Interp: TInterpreter);

implementation

uses xpr.Cycles, xpr.FFI;

type
  PWaiter = ^TWaiter;
  PInterpreter = ^TInterpreter;
  TWaiter = record
    Signal: PSignalState;
    Interp: PInterpreter;
    Fired:  Boolean;
    {$IFNDEF EXPRESS}
    Wake:   PRTLEvent;
    {$ENDIF}
    Next:   PWaiter;
  end;

var
  Lock:    TRTLCriticalSection; // over the list and the states
  Waiters: PWaiter = nil;       // the one that came first is first

procedure WakeUp(W: PWaiter);
begin
  {$IFNDEF EXPRESS}
  RTLEventSetEvent(W^.Wake);
  {$ENDIF}
end;

procedure SignalSet(Signal: PSignalState);
var
  W: PWaiter;
  Woke: Boolean;
begin
  Woke := False;
  EnterCriticalSection(Lock);
  W := Waiters;
  while W <> nil do
  begin
    if (W^.Signal = Signal) and not W^.Fired then
    begin
      W^.Fired := True;
      WakeUp(W);
      Woke := True;
      if Signal^.Manual = 0 then Break;
    end;
    W := W^.Next;
  end;
  if (Signal^.Manual <> 0) or not Woke then Signal^.IsSet := 1;
  LeaveCriticalSection(Lock);
end;

procedure SignalReset(Signal: PSignalState);
begin
  EnterCriticalSection(Lock);
  Signal^.IsSet := 0;
  LeaveCriticalSection(Lock);
end;

function MustStop(Interp: PInterpreter): Boolean;
begin
  Result := (Interp <> nil) and
            (Interp^.StopRequested or ((Interp^.Root <> nil) and PInterpreter(Interp^.Root)^.StopRequested));
end;

procedure AddWaiter(W: PWaiter);
var P: ^PWaiter;
begin
  P := @Waiters;
  while P^ <> nil do P := @P^^.Next;
  P^ := W;
end;

procedure RemoveWaiter(W: PWaiter);
var P: ^PWaiter;
begin
  P := @Waiters;
  while P^ <> W do P := @P^^.Next;
  P^ := W^.Next;
end;

function SignalWait(Signal: PSignalState; Milliseconds: Int64): Int32;
var
  W: TWaiter;
  Left, Deadline: Int64;
  Outside: Int32;
  BC: Pointer;
  Over: Boolean;
begin
  W := Default(TWaiter);
  W.Signal := Signal;
  XprGetCurrentContext(Pointer(W.Interp), BC);
  Deadline := 0;
  if Milliseconds >= 0 then
  begin
    if Milliseconds > High(Int64) div 4 then Milliseconds := High(Int64) div 4;
    Deadline := Int64(GetTickCount64()) + Milliseconds;
  end;

  EnterCriticalSection(Lock);
  if (Signal <> nil) and (Signal^.IsSet <> 0) then
  begin
    if Signal^.Manual = 0 then Signal^.IsSet := 0;
    LeaveCriticalSection(Lock);
    Exit(WAIT_DONE);
  end;
  if MustStop(W.Interp) or (Milliseconds = 0) then
  begin
    LeaveCriticalSection(Lock);
    Result := WAIT_TIMEOUT;
    // (code that cleans up after a stop does not wait, and is not stopped again)
    if MustStop(W.Interp) and not W.Interp^.SoftStopPending then
    begin
      W.Interp^.RunCode := VM_SOFT_STOP;
      Result := WAIT_STOPPED;
    end;
    Exit;
  end;
  {$IFNDEF EXPRESS}
  W.Wake := RTLEventCreate();
  {$ENDIF}
  AddWaiter(@W);
  LeaveCriticalSection(Lock);

  Outside := XprStepOut();
  repeat
    Left := High(Int32);
    if Milliseconds >= 0 then
    begin
      Left := Deadline - Int64(GetTickCount64());
      if Left > High(Int32) then Left := High(Int32);
    end;
    {$IFDEF EXPRESS}
    if Left > 0 then Sleep(1);
    {$ELSE}
    if Milliseconds < 0 then
      RTLEventWaitFor(W.Wake)
    else if Left > 0 then
      RTLEventWaitFor(W.Wake, Left);
    {$ENDIF}

    EnterCriticalSection(Lock);
    Over := True;
    if W.Fired then
      Result := WAIT_DONE
    else if MustStop(W.Interp) then
    begin
      W.Interp^.RunCode := VM_SOFT_STOP;
      Result := WAIT_STOPPED;
    end
    else if (Milliseconds >= 0) and (Int64(GetTickCount64()) >= Deadline) then
      Result := WAIT_TIMEOUT
    else
      Over := False;
    if Over then RemoveWaiter(@W);
    LeaveCriticalSection(Lock);
  until Over;
  XprStepIn(Outside);
  {$IFNDEF EXPRESS}
  RTLEventDestroy(W.Wake);
  {$ENDIF}
end;

procedure StopAndWake(var Interp: TInterpreter);
var W: PWaiter;
begin
  EnterCriticalSection(Lock);
  Interp.StopRequested := True;
  Interp.RunCode := VM_SOFT_STOP;
  W := Waiters;
  while W <> nil do
  begin
    if MustStop(W^.Interp) then WakeUp(W);
    W := W^.Next;
  end;
  LeaveCriticalSection(Lock);
end;

initialization
  InitCriticalSection(Lock);

finalization
  DoneCriticalSection(Lock);

end.
