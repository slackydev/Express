unit xpr.Native.Runtime;
{
  Copyright 2026 Jarl K. Holta

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
}
{
  What a program that was compiled to an executable needs while it runs. It is
  in the executable, and has no part of the compiler or the VM.

  The program's code (xpr.native.codegen) calls the routines below through its
  slots. An exception of FPC must never leave one of them: there is nothing
  between the code's frames that could take it further. Those that can raise
  return something else than 0 instead, with the script's exception set.
}
{$I header.inc}
{$hints off}
{$R-}

interface

uses
  Classes, SysUtils, xpr.Types, xpr.Native.Image;

// Runs the program. The exit code of it: 1 when it ended with an error nobody
// handled, which is then written to the error output.
function RunProgram(var AImage: TProgramImage): Int32;

// Writes it to the error output, or in a small window if there is none
procedure ShowError(const Text: string);

implementation

uses
  Math, xpr.Errors, xpr.Objects, xpr.Cycles, xpr.ConstObject, xpr.x64, xpr.Native.Imports, xpr.Native.Callback, DynLibs
  {$IFDEF UNIX}, BaseUnix{$ENDIF}
  {$IFDEF WINDOWS}, Windows{$ENDIF};

{$I interpreter.functions.inc}

const
  MAX_TRACE  = 12;                // places shown for an error nobody caught
  ARG_STACK  = 1024 * 1024;       // arguments that may wait, of all calls
  STACK_KEPT = 256 * 1024;        // for the runtime and the system, below the script
  THREAD_STACK  = 8 * 1024 * 1024;
  FOREIGN_STACK = 512 * 1024;     // what a thread of a library is taken to have left

type
  TNativeError = record
    Current:    Pointer;        // the exception that was raised, with a reference
    TraceOf:    Pointer;
    TraceCount: Int32;          // also those there was no room for
    Trace:      array[0..MAX_TRACE - 1] of Int32; // in Image.Places
  end;

  // What a thread was given that it has to let go of at its end
  THeld = record
    P:        Pointer;
    BaseType: EExpressBaseType;
  end;

  // A thread that runs code of the program
  PNativeThread = ^TNativeThread;
  TNativeThread = record
    Context:    TNativeContext; // first: the code knows it by this address
    Args:       PPointer;
    Error:      TNativeError;
    OfCallback: TNativeError;   // while Context.CallbackFailed
    IsOut:      Boolean;        // it waits in a library, see XprStepOut
    Outside:    Int32;
    // of one that the program started
    Entry:      Pointer;
    ArgCount:   Int32;
    Values:     Pointer;        // copies of the arguments
    Held:       array of THeld;
  end;

  // What is kept in the frame of a callback while it runs: CALLBACK_STATE bytes
  PCallbackState = ^TCallbackState;
  TCallbackState = record
    IsNew:     Boolean;         // the thread is not one of the program
    WasOut:    Boolean;
    InLibrary: Int64;
    Failed:    Int64;
    Outside:   Int32;
    Error, OfCallback: TNativeError;
  end;

  // The entry: sets up the registers and calls Code
  TEnterCode = function(Context: PNativeContext; Globals, Args, Code: Pointer): Int32;

var
  {$IFDEF WINDOWS}
  IsHidden:     Boolean;        // there is no place to write to
  {$ENDIF}
  Image:        ^TProgramImage;
  Code:         PByte;
  CodeSize:     SizeInt;
  Globals:      PByte;
  Classes_:     TVMTList;
  MethodTables: array of Pointer;
  Strings:      array of AnsiString;
  WideStrings:  array of UnicodeString;
  Slots:        PPointer;
  MainThread:   PNativeThread;

threadvar
  ThisThread: PNativeThread;

procedure ReportError(T: PNativeThread); forward;

// ---------------------------------------------------------------------------
// Errors
// ---------------------------------------------------------------------------

procedure ReleaseException(T: PNativeThread; var Obj: Pointer);
begin
  if Obj = nil then Exit;
  if Obj = T^.Error.TraceOf then T^.Error.TraceOf := nil; // handled
  XprReleaseManaged(Obj, xtClass, nil, -1);
end;

// Makes the current exception a new one of the class that stands for Kind
procedure SetError(T: PNativeThread; Template: Pointer; const Message: string);
begin
  if Template = nil then Exit;
  Template := XprExceptionLike(Template, Message);
  ReleaseException(T, T^.Error.Current);
  T^.Error.Current := Template;
end;

procedure SetErrorOf(T: PNativeThread; E: Exception);
var Template: Pointer;
begin
  if E is EXprHalt then
  begin
    T^.Context.Stopping := 1;
    Exit;
  end;
  Template := T^.Context.Templates[NativeErrorKind(E)];
  if Template = nil then Template := T^.Context.Templates[nekGeneric];
  SetError(T, Template, E.Message);
end;

function CallNative(T: PNativeThread; Func: Pointer; Params: PParamArray; Res: Pointer): Int32;
begin
  Result := 0;
  try
    TExternalFunc(Func)(Params, Res);
  except
    on E: Exception do
    begin
      SetErrorOf(T, E);
      Result := 1;
    end;
  end;
end;

procedure RaiseObject(T: PNativeThread; Obj: Pointer);
begin
  if Obj <> T^.Error.Current then
  begin
    ReleaseException(T, T^.Error.Current);
    T^.Error.Current := Obj; // the reference moves here
  end
  else if Obj <> nil then // raised again: it has that reference already
    XprReleaseManaged(Obj, xtClass, nil, -1);
end;

procedure RaiseError(T: PNativeThread; What: PtrInt);
var
  Kind: ENativeErrorKind;
  Msg: string;
begin
  case ECodeError(What) of
    reDivByZero:     begin Kind := nekDivByZero;       Msg := 'Division by zero'; end;
    reNilCall:       begin Kind := nekAccessViolation; Msg := 'Access violation: call of a nil routine'; end;
    reStackOverflow: begin Kind := nekStackOverflow;   Msg := 'Stack overflow'; end;
    reBadAddress:    begin Kind := nekAccessViolation; Msg := 'Access violation'; end;
  end;
  if T^.Context.Templates[Kind] = nil then Kind := nekGeneric;
  SetError(T, T^.Context.Templates[Kind], Msg);
end;

procedure RaiseRangeError(T: PNativeThread; Template: Pointer; Index, Last: PtrInt);
begin
  if Last = -1 then SetError(T, Template, 'Out of range, array is empty!')
  else              SetError(T, Template, Format('Out of range: Index=%d for Array[0..%d]', [Index, Last]));
end;

// Self is the address of the variable that has the object
procedure RaiseVirtualError(T: PNativeThread; Self: PPointer);
var
  Msg: string;
  Kind: ENativeErrorKind;
  ID: SizeInt;
begin
  if Self^ = nil then
  begin
    Kind := nekAccessViolation;
    Msg  := 'Access violation: method call on a nil object';
  end else
  begin
    ID := PSizeInt(Self^ - 3*SizeOf(SizeInt))^;
    if ID < 0 then
    begin
      Kind := nekGeneric;
      Msg  := 'Invalid Class ID found in object: ' + IntToStr(ID);
    end else
    begin
      Kind := nekAbstract;
      Msg  := 'Abstract method called or invalid VMT';
    end;
  end;
  if T^.Context.Templates[Kind] = nil then Kind := nekGeneric;
  SetError(T, T^.Context.Templates[Kind], Msg);
end;

procedure TraceRaise(T: PNativeThread; Place: PtrInt);
begin
  if (T^.Error.Current <> nil) and (T^.Error.Current = T^.Error.TraceOf) then Exit;
  T^.Error.TraceOf    := T^.Error.Current;
  T^.Error.Trace[0]   := Place;
  T^.Error.TraceCount := 1;
end;

procedure TraceCall(T: PNativeThread; Place: PtrInt);
begin
  if T^.Error.TraceCount < MAX_TRACE then T^.Error.Trace[T^.Error.TraceCount] := Place;
  Inc(T^.Error.TraceCount);
end;

procedure GetException(T: PNativeThread; Dest: PPointer);
begin
  NoteHandled(T^.Error.Current);
  if Dest^ = T^.Error.Current then Exit;
  ReleaseException(T, Dest^);
  Dest^ := T^.Error.Current;
  if T^.Error.Current <> nil then XprIncRef(T^.Error.Current, xtClass);
end;

procedure UnsetException(T: PNativeThread);
begin
  NoteHandled(nil);
  ReleaseException(T, T^.Error.Current);
end;

// ---------------------------------------------------------------------------
// Objects
// ---------------------------------------------------------------------------

function NewObject(ID: PtrInt): Pointer;
begin
  Result := XprNewObject(Classes_.Data[ID]);
end;

procedure ReleaseObject(var P: Pointer);
begin
  FreeMem(P - 3*SizeOf(SizeInt));
  P := nil;
end;

function IsA(T: PNativeThread; Obj: Pointer; ID: Int32; out Yes: Boolean): Int32;
var Own: SizeInt;
begin
  Result := 0;
  Yes    := False;
  if Obj = nil then Exit;
  Own := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if Own >= 0 then
  begin
    Yes := XprInherits(Classes_, Own, ID);
    Exit;
  end;
  SetError(T, T^.Context.Templates[nekInvalidCast], 'Invalid class cast: a constant address is an object of no class');
  Result := 1;
end;

function IsClass(T: PNativeThread; Dest: PBoolean; Obj: Pointer; ID: PtrInt): Int32;
begin
  Result := IsA(T, Obj, ID, Dest^);
end;

function DynCast(T: PNativeThread; Dest: PPointer; Obj: Pointer; ID: PtrInt): Int32;
var Yes: Boolean;
begin
  Result := IsA(T, Obj, ID, Yes);
  if Result <> 0 then Exit;
  if (Obj = nil) or Yes then
  begin
    Dest^ := Obj;
    XprIncRef(Obj, xtClass); // produces a new reference
    Exit;
  end;
  SetError(T, T^.Context.Templates[nekInvalidCast],
    Format('Invalid class cast: cannot cast an object of class %s to %s',
      [Classes_.Data[PSizeInt(Obj - 3*SizeOf(SizeInt))^].Name, Classes_.Data[ID].Name]));
  Result := 1;
end;

procedure IncRef(P: Pointer; BaseType: PtrInt);
begin
  XprIncRef(P, EExpressBaseType(BaseType));
end;

procedure DecRef(var P: Pointer; BaseType: PtrInt);
begin
  XprDecRef(P, EExpressBaseType(BaseType));
end;

// Dest is about to be overwritten with Value
procedure ArrayRefcount(var Dest: Pointer; Value: Pointer; BaseType: PtrInt);
begin
  if Dest = Value then Exit;
  XprIncRef(Value, EExpressBaseType(BaseType)); // first: Dest may be all that keeps it
  XprDecRef(Dest, EExpressBaseType(BaseType));
end;

// ---------------------------------------------------------------------------
// Strings and memory
// ---------------------------------------------------------------------------

procedure AssignStr(var Dest: AnsiString; Value: Pointer);
begin
  Dest := AnsiString(Value);
end;

procedure AssignWide(var Dest: UnicodeString; Value: Pointer);
begin
  Dest := UnicodeString(Value);
end;

procedure AddStr(var Dest: AnsiString; const a, b: PAnsiString);
begin
  Dest := a^ + b^;
end;

procedure AddWide(var Dest: UnicodeString; const a, b: PUnicodeString);
begin
  Dest := a^ + b^;
end;

procedure CharToStr(var Dest: AnsiString; c: PtrUInt);
begin
  Dest := AnsiChar(c);
end;

procedure CharToWide(var Dest: UnicodeString; c: PtrUInt);
begin
  Dest := UnicodeChar(c);
end;

procedure UniqueLit(Dest: Pointer);
begin
  UniqueLiteralStr(Dest);
end;

procedure Print(Text: Pointer);
begin
  WriteLn(AnsiString(Text));
end;

procedure Fill(P: Pointer; Size, Value: PtrInt);
begin
  FillByte(P^, Size, Byte(Value));
end;

procedure MoveBytes(Dest, Source: Pointer; Size: PtrInt);
begin
  Move(Source^, Dest^, Size);
end;

// What the lambda at Rec has captured, as arguments. Returns the new end.
function PushClosure(Top: PPointer; Rec: Pointer): PPointer;
type
  TClosure = packed record
    Func: Pointer;
    Size: SizeInt;
    Refs: array of Pointer;
  end;
var i: SizeInt;
begin
  for i := 0 to High(TClosure(Rec^).Refs) do
  begin
    Top^ := TClosure(Rec^).Refs[i];
    Inc(Top);
  end;
  Result := Top;
end;

function ModDouble(x, y: Double): Double; begin Result := x mod y; end;
function ModSingle(x, y: Single): Single; begin Result := x mod y; end;
function PowDouble(x, y: Double): Double; begin Result := Power(x, y); end;
function PowSingle(x, y: Single): Single; begin Result := Power(x, y); end;
function PowInt(x, y: Int64): Int64;      begin Result := ipow(x, y); end;

// ---------------------------------------------------------------------------
// Threads
// ---------------------------------------------------------------------------

function NewThread(): PNativeThread;
begin
  Result := AllocMem(SizeOf(TNativeThread));
  Result^.Args := GetMem(ARG_STACK * SizeOf(Pointer));
  Result^.Context.MethodTables := @MethodTables[0];
  Result^.Context.Globals      := Globals;
  Result^.Context.ArgTop       := Result^.Args;
  if MainThread <> nil then
    Result^.Context.Templates := MainThread^.Context.Templates;
end;

// Room: how much of its stack is left
procedure StartOnThisThread(T: PNativeThread; Room: PtrUInt);
var Here: PtrUInt;
begin
  Here := PtrUInt(@Here);
  T^.Context.StackLimit := Here - Room + STACK_KEPT;
  ThisThread  := T;
  GActiveVMTs := @Classes_; // (each thread has one)
end;

procedure FreeThread(T: PNativeThread);
var i: Int32;
begin
  ReleaseException(T, T^.Error.Current);
  if T^.Context.CallbackFailed <> 0 then ReleaseException(T, T^.OfCallback.Current);
  for i := 0 to High(T^.Held) do
    XprReleaseManaged(T^.Held[i].P, T^.Held[i].BaseType, nil, -1);
  T^.Held := nil;
  FreeMem(T^.Values);
  FreeMem(T^.Args);
  FreeMem(T);
end;

function ThreadEntry(Data: Pointer): PtrInt;
var
  T: PNativeThread;
  Status: Int32;
begin
  T := PNativeThread(Data);
  XprEnterVM(True);
  StartOnThisThread(T, THREAD_STACK);
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  Status := TEnterCode(Code + Image^.Enter)(@T^.Context, Globals, T^.Args + T^.ArgCount, T^.Entry);
  if (Status <> 0) and (T^.Context.Stopping = 0) then ReportError(T);
  ThisThread := nil;
  FreeThread(T);
  XprLeaveVM();
  // Return, don't call EndThread: on Unix it detaches the thread, and the
  // program would then join a detached one
  Result := 0;
end;

// The arguments of a function are its caller's variables. A thread gets copies,
// and holds what they refer to for as long as it runs. Those that the function
// takes the address of stay the caller's.
function Spawn(T: PNativeThread; Func: PPointer; Handle: PPtrInt; Info: PtrInt): Int32;
var
  New: PNativeThread;
  Source, Value: PPointer;
  Params: array of TImageParam;
  i, Count, ByCaller: Int32;
  Size: SizeInt;
  Lambdas: PtrUInt;
  Param: TImageParam;
  ID: TThreadID;

  procedure Hold(P: Pointer; BaseType: EExpressBaseType);
  begin
    if P = nil then Exit;
    XprIncRef(P, BaseType);
    SetLength(New^.Held, Length(New^.Held) + 1);
    New^.Held[High(New^.Held)].P        := P;
    New^.Held[High(New^.Held)].BaseType := BaseType;
  end;

  // what a lambda uses, for as long as the thread runs: [code][count][refs][owner]
  procedure HoldLambda(Lambda: PPointer);
  begin
    Hold(Lambda[2], xtArray);
    Hold(Lambda[3], xtClass);
  end;

begin
  Result := 0;
  if Func^ = nil then
  begin
    RaiseError(T, Ord(reNilCall));
    Exit(1);
  end;

  ByCaller := Info and $FFFF;
  Lambdas  := PtrUInt(Info) shr 32;
  Source   := T^.Context.ArgTop - ByCaller;
  New := NewThread();
  New^.Entry := Func^;

  Count := ByCaller;
  Move(Source^, New^.Args^, ByCaller * SizeOf(Pointer));
  if Info and SPAWN_LAMBDA <> 0 then
    Count := PushClosure(New^.Args + ByCaller, Func) - New^.Args;
  New^.ArgCount := Count;

  Params := nil;
  for i := 0 to High(Image^.Signatures) do
    if Code + Image^.Signatures[i].Code = New^.Entry then
      Params := Image^.Signatures[i].Params;

  Size := 0;
  for i := 0 to Count - 1 do
    if (i <= High(Params)) and (Params[i].Size > 0) then Inc(Size, (Params[i].Size + 15) and not 15);
  New^.Values := GetMem(Size);
  Value := New^.Values;
  for i := 0 to Count - 1 do
  begin
    // (the function takes the last one first)
    if Count - 1 - i > High(Params) then Continue;
    Param := Params[Count - 1 - i];
    if Param.Size <= 0 then Continue;
    Move(New^.Args[i]^, Value^, Param.Size);
    New^.Args[i] := Value;
    if Param.BaseType in [xtAnsiString, xtUnicodeString, xtArray, xtClass] then
      Hold(Value^, Param.BaseType);
    Value := Pointer(Value) + ((Param.Size + 15) and not 15);
  end;
  for i := 0 to Min(ByCaller, 32) - 1 do
    if (Lambdas shr i) and 1 <> 0 then HoldLambda(Source[i]);
  if Info and SPAWN_LAMBDA <> 0 then HoldLambda(Func);

  InterlockedIncrement(XprVMThreads);
  ID := BeginThread(@ThreadEntry, New, ID, THREAD_STACK);
  Handle^ := PtrInt(ID);
end;

// ---------------------------------------------------------------------------
// Libraries that call back
// ---------------------------------------------------------------------------

procedure StepOut(T: PNativeThread);
begin
  T^.Outside := XprStepOut();
  T^.IsOut   := True;
end;

procedure StepIn(T: PNativeThread);
begin
  T^.IsOut := False;
  XprStepIn(T^.Outside);
end;

// The library has returned, so what a callback in it has raised can go on
procedure RaiseCallbackError(T: PNativeThread);
begin
  T^.Context.CallbackFailed := 0;
  if T^.Context.Stopping <> 0 then Exit;
  ReleaseException(T, T^.Error.Current);
  T^.Error := T^.OfCallback;
end;

// Copies an error, or only that there is none: mostly there is not, and a
// library that sorts comes by here for every two items
procedure CopyError(const Source: TNativeError; out Dest: TNativeError); inline;
begin
  if Source.Current <> nil then
    Dest := Source
  else
  begin
    Dest.Current    := nil;
    Dest.TraceOf    := nil;
    Dest.TraceCount := 0;
  end;
end;

// The thread may be one that the library has started
function EnterCallback(State: PCallbackState): PNativeThread;
begin
  Result := ThisThread;
  State^.IsNew  := Result = nil;
  State^.WasOut := State^.IsNew or Result^.IsOut;
  if State^.WasOut then XprEnterVM();
  if State^.IsNew then
  begin
    Result := NewThread();
    StartOnThisThread(Result, FOREIGN_STACK);
    SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  end;
  State^.InLibrary  := Result^.Context.InLibrary;
  State^.Failed     := Result^.Context.CallbackFailed;
  State^.Outside    := Result^.Outside;
  CopyError(Result^.Error, State^.Error);
  if State^.Failed <> 0 then State^.OfCallback := Result^.OfCallback;
  Result^.IsOut := False;
  Result^.Context.InLibrary      := 0;
  Result^.Context.CallbackFailed := 0;
  Result^.Error.Current    := nil;
  Result^.Error.TraceOf    := nil;
  Result^.Error.TraceCount := 0;
end;

// An error can not go through the library: it is kept until that returns, the
// first one if there are more. On a thread of the library's own nobody waits
// for it, and it is written.
procedure LeaveCallback(T: PNativeThread; State: PCallbackState; Status: PtrInt; Res: PInt64);
var
  Failed: TNativeError;
  Outside: Boolean;
begin
  CopyError(T^.Error, Failed);
  T^.Context.InLibrary      := State^.InLibrary;
  T^.Context.CallbackFailed := State^.Failed;
  T^.Outside    := State^.Outside;
  T^.IsOut      := State^.WasOut;
  if State^.Failed <> 0 then T^.OfCallback := State^.OfCallback;
  if Status <> 0 then
  begin
    Res^ := 0;
    if T^.Context.InLibrary = 0 then
    begin
      if T^.Context.Stopping = 0 then ReportError(T);
    end
    else if T^.Context.CallbackFailed = 0 then
    begin
      T^.Context.CallbackFailed := 1;
      T^.OfCallback := Failed;
      Failed.Current := nil;
    end;
  end;
  CopyError(State^.Error, T^.Error);
  if Failed.Current <> nil then XprReleaseManaged(Failed.Current, xtClass, nil, -1);
  Outside := State^.WasOut;
  if State^.IsNew then
  begin
    ThisThread := nil;
    FreeThread(T);
  end;
  if Outside then XprLeaveVM();
end;

function CreateCallback(Func: PPointer; Adapter: Pointer; Shared: PtrInt): Pointer;
var i: Int32;
begin
  if Shared <> 0 then
  begin
    if Func^ = nil then Exit(nil);
    // one that is a library's: C can call that itself
    for i := 0 to High(Image^.Imports) do
      if Code + Image^.Imports[i].Code = Func^ then
        Exit(Slots[Image^.Imports[i].Slot]);
  end;
  Result := NewCallback(Func, Adapter, Shared <> 0);
end;

// ---------------------------------------------------------------------------
// Bad addresses
// ---------------------------------------------------------------------------

// The code reads and writes at addresses it does not check. Where it can fail
// is in the image, with the code that goes on from there: the thread is sent
// there, instead of to FPC, which knows nothing of these frames.
// Returns nil for other code.
function FaultTarget(At: PtrUInt; out Place: Int32): Pointer;
var
  Lo, Hi, k: Int32;
begin
  Result := nil;
  if (At < PtrUInt(Code)) or (At >= PtrUInt(Code) + PtrUInt(CodeSize)) then Exit;
  Dec(At, PtrUInt(Code));
  Lo := 0;
  Hi := High(Image^.Faults);
  while Lo <= Hi do
  begin
    k := (Lo + Hi) div 2;
    if At < PtrUInt(Image^.Faults[k].First) then      Hi := k - 1
    else if At >= PtrUInt(Image^.Faults[k].Last) then Lo := k + 1
    else
    begin
      Place := Image^.Faults[k].Place;
      Exit(Code + Image^.Faults[k].Target);
    end;
  end;
end;

{$IFDEF UNIX}
var
  OldActions: array[0..64] of SigActionRec;

procedure FaultHandler(Sig: LongInt; Info: PSigInfo; Context: PSigContext); cdecl;
var
  Target: Pointer;
  Place: Int32;
begin
  Target := FaultTarget(Context^.rip, Place);
  if Target <> nil then
  begin
    Context^.rip := PtrUInt(Target);
    Context^.rax := PtrUInt(Place);
    Exit;
  end;
  if (Pointer(OldActions[Sig].sa_handler) = Pointer(SIG_DFL)) or (Pointer(OldActions[Sig].sa_handler) = Pointer(SIG_IGN)) then
    fpSigAction(Sig, @OldActions[Sig], nil) // it fails again, without us
  else
    OldActions[Sig].sa_handler(Sig, Info, Context);
end;

procedure CatchFaults();
var
  Act: SigActionRec;
  Sig: Int32;
begin
  Act := Default(SigActionRec);
  Act.sa_handler := SigActionHandler(@FaultHandler);
  Act.sa_flags   := SA_SIGINFO;
  for Sig in [SIGSEGV, SIGBUS, SIGFPE] do
    fpSigAction(Sig, @Act, @OldActions[Sig]);
end;
{$ELSE}
const
  CONTINUE_EXECUTION = -1;
  CONTINUE_SEARCH    = 0;

function AddVectoredExceptionHandler(First: LongWord; Handler: Pointer): Pointer; stdcall; external 'kernel32.dll';

function FaultHandler(Info: PExceptionPointers): LongInt; stdcall;
var
  Target: Pointer;
  Place: Int32;
begin
  Result := CONTINUE_SEARCH;
  Target := FaultTarget(Info^.ContextRecord^.Rip, Place);
  if Target = nil then Exit;
  Info^.ContextRecord^.Rip := PtrUInt(Target);
  Info^.ContextRecord^.Rax := PtrUInt(Place);
  Result := CONTINUE_EXECUTION;
end;

procedure CatchFaults();
begin
  AddVectoredExceptionHandler(1, @FaultHandler);
end;
{$ENDIF}

// ---------------------------------------------------------------------------
// Loading and running
// ---------------------------------------------------------------------------

function RuntimeAddress(What: ERuntimeCall): Pointer;
begin
  case What of
    rcCallNative:     Result := @CallNative;
    rcRaise:          Result := @RaiseObject;
    rcRaiseError:     Result := @RaiseError;
    rcRangeError:     Result := @RaiseRangeError;
    rcVirtualError:   Result := @RaiseVirtualError;
    rcDynCast:        Result := @DynCast;
    rcIsClass:        Result := @IsClass;
    rcTraceRaise:     Result := @TraceRaise;
    rcTraceCall:      Result := @TraceCall;
    rcGetException:   Result := @GetException;
    rcUnsetException: Result := @UnsetException;
    rcNewObject:      Result := @NewObject;
    rcRelease:        Result := @ReleaseObject;
    rcIncRef:         Result := @IncRef;
    rcDecRef:         Result := @DecRef;
    rcArrayRefcount:  Result := @ArrayRefcount;
    rcAssignStr:      Result := @AssignStr;
    rcAssignWide:     Result := @AssignWide;
    rcAddStr:         Result := @AddStr;
    rcAddWide:        Result := @AddWide;
    rcCharToStr:      Result := @CharToStr;
    rcCharToWide:     Result := @CharToWide;
    rcUniqueLit:      Result := @UniqueLit;
    rcPrint:          Result := @Print;
    rcFill:           Result := @Fill;
    rcMove:           Result := @MoveBytes;
    rcPushClosure:    Result := @PushClosure;
    rcSpawn:          Result := @Spawn;
    rcStepOut:        Result := @StepOut;
    rcStepIn:         Result := @StepIn;
    rcCallbackError:  Result := @RaiseCallbackError;
    rcCreateCallback: Result := @CreateCallback;
    rcEnterCallback:  Result := @EnterCallback;
    rcLeaveCallback:  Result := @LeaveCallback;
    rcModDouble:      Result := @ModDouble;
    rcModSingle:      Result := @ModSingle;
    rcPowDouble:      Result := @PowDouble;
    rcPowSingle:      Result := @PowSingle;
    rcPowInt:         Result := @PowInt;
  end;
end;

function LibraryRoutine(const Lib, Name: string): Pointer;
var Handle: TLibHandle;
begin
  Result := nil;
  Handle := system.LoadLibrary(Lib);
  if Handle <> NilHandle then Result := system.GetProcAddress(Handle, Name);
  if Result = nil then
    raise RuntimeError.CreateFmt('Could not load "%s" from "%s"', [Name, Lib]);
end;

function SlotAddress(i: Int32): Pointer;
var Head: PSizeInt;
begin
  Result := nil;
  with Image^.Slots[i] do
    case Kind of
      slRuntime: Result := RuntimeAddress(ERuntimeCall(Index));
      slNative, slNativeVar:
        begin
          Result := NativeByName(Text);
          if Result = nil then
            raise RuntimeError.Create('This program needs ' + Text + ', which its runtime does not have');
        end;
      // constants: their count says that they are not to be freed or changed
      slString:
        begin
          Strings[i] := Text;
          UniqueString(Strings[i]);
          Result := Pointer(Strings[i]);
          if Result <> nil then XprStrSetRef(Result, -1);
        end;
      slWideString:
        begin
          WideStrings[i] := UTF8Decode(Text);
          UniqueString(WideStrings[i]);
          Result := Pointer(WideStrings[i]);
          {$IFDEF UNIX}
          if Result <> nil then XprStrSetRef(Result, -1);
          {$ENDIF}
        end;
      slArrayHead:
        begin
          Head := AllocMem(3 * SizeOf(SizeInt)); // kept as long as the program runs
          Head[0] := -1;                   // refcount: not owned
          Head[1] := StrToInt64(Text) - 1; // high
          Result  := @Head[2];
        end;
      slConstObject: Result := ConstObject(StrToInt64(Text));
      slLibrary:     Result := LibraryRoutine(Copy(Text, 1, Pos(#0, Text) - 1), Copy(Text, Pos(#0, Text) + 1, MaxInt));
    end;
end;

procedure LoadCode();
var
  i, k: Int32;
  Heap: TCycleHeap; // of all classes that need one
begin
  CodeSize := Length(Image^.Code);
  Code := AllocateExecutableMemory(CodeSize + Length(Image^.Slots) * SizeOf(Pointer));
  if Code = nil then OutOfMemoryError();
  Move(Image^.Code[0], Code^, CodeSize);
  Image^.Code := nil;

  Slots := PPointer(Code + CodeSize);
  SetLength(Strings, Length(Image^.Slots));
  SetLength(WideStrings, Length(Image^.Slots));
  for i := 0 to High(Image^.Slots) do
    Slots[i] := SlotAddress(i);
  Image^.Slots := nil;
  if not SetMemoryExecutable(Code, CodeSize + (PByte(@Slots[Length(Strings)]) - PByte(Slots))) then
    raise RuntimeError.Create('The system does not let this program run its code');

  Globals := AllocMem(Image^.GlobalsSize + 64);
  for i := 0 to High(Image^.Functions) do
    PPointer(Globals + Image^.Functions[i].Address)^ := Code + Image^.Functions[i].Code;

  Heap := nil;
  Classes_.Init([]);
  SetLength(MethodTables, Length(Image^.Classes));
  for i := 0 to High(Image^.Classes) do
  begin
    Classes_.Add(Image^.Classes[i]);
    with Image^.Classes[i] do
    begin
      for k := 0 to High(Methods) do
        if Methods[k] <> -1 then Methods[k] := PtrInt(Code + Methods[k]);
      if FreeAddr <> -1 then FreeAddr := PtrInt(Code + FreeAddr);
      MethodTables[i] := @Methods[0];
      if Cycles <> nil then
      begin
        if Heap = nil then Heap := TCycleHeap.Create();
        Cycles := Heap;
      end;
    end;
  end;
end;

{$IFDEF WINDOWS}
// A program for windows has no console. What it prints goes to who started it, if
// that has a console or asked for the output, and else nowhere.
procedure FindOutput();
var Handle: THandle;

  function IsThere(Handle: THandle): Boolean;
  begin
    Result := (Handle <> 0) and (Handle <> INVALID_HANDLE_VALUE) and (GetFileType(Handle) <> FILE_TYPE_UNKNOWN);
  end;

  procedure Reopen(var F: Text);
  begin
    Assign(F, '');
    Rewrite(F);
  end;

begin
  if IsThere(StdOutputHandle) then Exit;
  Handle := INVALID_HANDLE_VALUE;
  if AttachConsole(DWORD(-1)) then // (of the process that started this one)
    Handle := CreateFileW('CONOUT$', GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);
  IsHidden := Handle = INVALID_HANDLE_VALUE;
  if IsHidden then
    Handle := CreateFileW('NUL', GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);
  // the threads that start later open theirs with these
  StdOutputHandle := Handle;
  Reopen(Output);
  Reopen(StdOut);
  if not IsThere(StdErrorHandle) then
  begin
    StdErrorHandle := Handle;
    Reopen(ErrOutput);
    Reopen(StdErr);
    TextRec(ErrOutput).Handle := Handle;
    TextRec(StdErr).Handle    := Handle;
  end;
end;
{$ENDIF}

procedure ShowError(const Text: string);
begin
  {$IFDEF WINDOWS}
  if IsHidden then
  begin
    MessageBoxW(0, PWideChar(UTF8Decode(Text)), PWideChar(UnicodeString(ExtractFileName(ParamStr(0)))), MB_OK or MB_ICONERROR);
    Exit;
  end;
  {$ENDIF}
  Flush(Output);
  WriteLn(StdErr, Text);
end;

procedure ReportError(T: PNativeThread);
var
  i: Int32;
  Text, Where: string;
  Place: TImagePlace;
begin
  if T^.Error.Current <> nil then
    Text := Classes_.Data[PSizeInt(T^.Error.Current - 3*SizeOf(SizeInt))^].Name + ': ' + PAnsiString(T^.Error.Current)^
  else
    Text := 'The program ended with an error';
  for i := 0 to Min(T^.Error.TraceCount, MAX_TRACE) - 1 do
  begin
    Place := Image^.Places[T^.Error.Trace[i]];
    Where := Image^.Names[Place.Func];
    if Where <> '' then Where += ' ';
    // (the column is kept from 0 and shown from 1)
    Where += Format('(%s:%d:%d)', [Image^.Names[Place.Document], Place.Line, Place.Column + 1]);
    if i = 0 then Text += LineEnding + 'from ' + Where
    else          Text += LineEnding + '  at ' + Where;
  end;
  if T^.Error.TraceCount > MAX_TRACE then
    Text += LineEnding + '  ... and ' + IntToStr(T^.Error.TraceCount - MAX_TRACE) + ' more calls';
  ShowError(Text);
end;

function RunProgram(var AImage: TProgramImage): Int32;
var T: PNativeThread;
begin
  Image := @AImage;
  {$IFDEF WINDOWS}
  FindOutput();
  {$ENDIF}
  LoadCode();
  T := NewThread();
  StartOnThisThread(T, StackLength);
  MainThread := T;
  CatchFaults();
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);

  XprEnterVM();
  Result := TEnterCode(Code + Image^.Enter)(@T^.Context, Globals, T^.Args, Code + Image^.Entry);
  XprLeaveVM();
  if ((Result <> 0) or (T^.Context.Failed <> 0)) and (T^.Context.Stopping = 0) then
  begin
    ReportError(T);
    Result := 1;
  end else
    Result := 0;
  Flush(Output);
end;

end.
