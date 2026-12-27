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

implementation

uses
  Math, xpr.Errors, xpr.Objects, xpr.Cycles, xpr.ConstObject, xpr.x64, xpr.Native.Imports
  {$IFDEF UNIX}, BaseUnix{$ENDIF}
  {$IFDEF WINDOWS}, Windows{$ENDIF};

{$I interpreter.functions.inc}

const
  MAX_TRACE  = 12;                // places shown for an error nobody caught
  ARG_STACK  = 1024 * 1024;       // arguments that may wait, of all calls
  STACK_KEPT = 256 * 1024;        // for the runtime and the system, below the script

type
  // A thread that runs code of the program
  PNativeThread = ^TNativeThread;
  TNativeThread = record
    Context:    TNativeContext; // first: the code knows it by this address
    Args:       PPointer;
    Current:    Pointer;        // the exception that was raised, with a reference
    Trace:      array[0..MAX_TRACE - 1] of Int32; // in Image.Places
    TraceCount: Int32;          // also those there was no room for
    TraceOf:    Pointer;
  end;

  // The entry: sets up the registers and calls Code
  TEnterCode = function(Context: PNativeContext; Globals, Args, Code: Pointer): Int32;

var
  Image:        ^TProgramImage;
  Code:         PByte;
  CodeSize:     SizeInt;
  Globals:      PByte;
  Classes_:     TVMTList;
  MethodTables: array of Pointer;
  Strings:      array of AnsiString;
  WideStrings:  array of UnicodeString;

// ---------------------------------------------------------------------------
// Errors
// ---------------------------------------------------------------------------

procedure ReleaseException(T: PNativeThread; var Obj: Pointer);
begin
  if Obj = nil then Exit;
  if Obj = T^.TraceOf then T^.TraceOf := nil; // handled
  XprReleaseManaged(Obj, xtClass, nil, -1);
end;

// Makes the current exception a new one of the class that stands for Kind
procedure SetError(T: PNativeThread; Template: Pointer; const Message: string);
begin
  if Template = nil then Exit;
  Template := XprExceptionLike(Template, Message);
  ReleaseException(T, T^.Current);
  T^.Current := Template;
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
  if Obj <> T^.Current then
  begin
    ReleaseException(T, T^.Current);
    T^.Current := Obj; // the reference moves here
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
  if (T^.Current <> nil) and (T^.Current = T^.TraceOf) then Exit;
  T^.TraceOf    := T^.Current;
  T^.Trace[0]   := Place;
  T^.TraceCount := 1;
end;

procedure TraceCall(T: PNativeThread; Place: PtrInt);
begin
  if T^.TraceCount < MAX_TRACE then T^.Trace[T^.TraceCount] := Place;
  Inc(T^.TraceCount);
end;

procedure GetException(T: PNativeThread; Dest: PPointer);
begin
  NoteHandled(T^.Current);
  if Dest^ = T^.Current then Exit;
  ReleaseException(T, Dest^);
  Dest^ := T^.Current;
  if T^.Current <> nil then XprIncRef(T^.Current, xtClass);
end;

procedure UnsetException(T: PNativeThread);
begin
  NoteHandled(nil);
  ReleaseException(T, T^.Current);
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
    rcModDouble:      Result := @ModDouble;
    rcModSingle:      Result := @ModSingle;
    rcPowDouble:      Result := @PowDouble;
    rcPowSingle:      Result := @PowSingle;
    rcPowInt:         Result := @PowInt;
  end;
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
    end;
end;

procedure LoadCode();
var
  i, k: Int32;
  Slots: PPointer;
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

procedure ReportError(T: PNativeThread);
var
  i: Int32;
  Where: string;
  Place: TImagePlace;
begin
  Flush(Output);
  if T^.Current <> nil then
    WriteLn(StdErr, Classes_.Data[PSizeInt(T^.Current - 3*SizeOf(SizeInt))^].Name, ': ', PAnsiString(T^.Current)^)
  else
    WriteLn(StdErr, 'The program ended with an error');
  for i := 0 to Min(T^.TraceCount, MAX_TRACE) - 1 do
  begin
    Place := Image^.Places[T^.Trace[i]];
    Where := Image^.Names[Place.Func];
    if Where <> '' then Where += ' ';
    // (the column is kept from 0 and shown from 1)
    Where += Format('(%s:%d:%d)', [Image^.Names[Place.Document], Place.Line, Place.Column + 1]);
    if i = 0 then WriteLn(StdErr, 'from ', Where)
    else          WriteLn(StdErr, '  at ', Where);
  end;
  if T^.TraceCount > MAX_TRACE then
    WriteLn(StdErr, '  ... and ', T^.TraceCount - MAX_TRACE, ' more calls');
end;

function RunProgram(var AImage: TProgramImage): Int32;
var
  T: PNativeThread;
  Here: PtrUInt;
begin
  Image := @AImage;
  LoadCode();
  T := AllocMem(SizeOf(TNativeThread));
  Here := PtrUInt(@Here);
  T^.Context.StackLimit   := Here - StackLength + STACK_KEPT;
  T^.Context.MethodTables := @MethodTables[0];
  T^.Args     := GetMem(ARG_STACK * SizeOf(Pointer));
  GActiveVMTs := @Classes_;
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
